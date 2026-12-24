# run_coefficient_analysis.R
# Analyze the coefficients for each justice using party20 and Katz circuits.
# Probability changes are averaged over the training and validation cases.

local({
  output_dir <- "output/reports/coefficients"
  # Do not overwrite the earlier coefficient analysis.
  stopifnot(!file.exists(output_dir))

  for (file in c("groupings.R", "R/00_prepare_data.R", "R/01_fit_models.R")) {
    source(file, local = TRUE)
  }

  manifest <- read.csv("split_assignments.csv")
  prepared <- prepare_data("jcentered_docket.csv", court_scheme = "katz_circuit",
                           split_manifest = manifest)

  models <- readRDS("output/final/models/model_objects.rds")
  encoded <- apply_grouping_specification(read_cohort("jcentered_docket.csv")$data,
                                           "party20", "katz_circuit")

  # Convert the predictor codes to labels for the tables and graphs.
  party <- setNames(party_group_key$group_name, party_group_key$group_id)
  court <- setNames(paste("Katz court group", names(katz_court_groups)), names(katz_court_groups))
  labels <- list(petitionerGroup = party, respondentGroup = party,
    caseOriginGroup = court, caseSourceGroup = court,
    certReason = setNames(c("No cert / not granted", "Federal court conflict",
      "Federal conflict and important question", "Putative conflict",
      "Federal-state conflict", "State court conflict", "Federal/state uncertainty",
      "Important or significant question", "Question presented", "No reason given",
      "Other reason"), c("1", "2", "3", "4", "5", "6", "7-9", "10", "11", "12", "13")),
    lcDispositionDirection = c("1" = "Conservative lower-court ruling",
                               "2" = "Liberal lower-court ruling"),
    issueArea = setNames(c("Criminal Procedure", "Civil Rights", "First Amendment",
      "Due Process", "Privacy", "Attorneys", "Unions", "Economic Activity",
      "Judicial Power", "Federalism", "Interstate Relations", "Federal Taxation",
      "Miscellaneous", "Private Action"), as.character(1:14)))

  # Identify the reference and other categories for each predictor.
  schema <- do.call(rbind, lapply(encoded$predictors, function(feature) {
    lev <- levels(encoded$data[[feature]])
    data.frame(feature, value = lev[-1], reference = lev[1],
               term = make.names(paste0(feature, lev[-1])),
               value_label = unname(labels[[feature]][lev[-1]]),
               reference_label = unname(labels[[feature]][lev[1]]))
  }))

  # Check that the category labels match the columns of the design matrix.
  stopifnot(!anyNA(schema$value_label), !anyNA(schema$reference_label),
            identical(schema$term, colnames(prepared$justice_sets[[1]]$x)))

  analyze <- function(set) {
    development <- set$partition != "test"
    x <- set$x[development, , drop = FALSE]
    y <- set$y[development]

    # Refit ordinary logistic regression to get standard errors and p-values.
    # LASSO coefficients are taken directly from the saved models.
    full <- fit_logistic(x, y, x)
    saved <- models[[set$justice_id]]

    # Wald tests apply to ordinary logistic regression, not LASSO.
    tests <- summary.glm(full$fit)$coefficients
    terms <- schema$term
    test_rows <- match(terms, rownames(tests))
    p_values <- tests[test_rows, "Pr(>|z|)"]
    standard_errors <- tests[test_rows, "Std. Error"]

    logistic_coef <- full$coefficients
    lasso_coef <- drop(saved$lasso$coefficients)
    names(lasso_coef) <- rownames(saved$lasso$coefficients)

    # Make sure the two models use the same encoded predictors.
    stopifnot(identical(names(logistic_coef), names(lasso_coef)))

    design <- cbind("(Intercept)" = 1, x)
    logistic_lp <- drop(design %*% logistic_coef)
    lasso_lp <- drop(design %*% lasso_coef)

    # Change one predictor value at a time, holding the others constant.
    rows <- lapply(seq_len(nrow(schema)), function(i) {
      term <- terms[i]
      group <- terms[schema$feature == schema$feature[i]]

      value <- x[, term] == 1
      reference <- rowSums(x[, group, drop = FALSE]) == 0
      value_count <- sum(value)
      reference_count <- sum(reference)
      has_support <- value_count > 0 && reference_count > 0

      # Compare the reference category to the category of interest for every case.
      effect <- function(co, lp) {
        lp_ref <- lp - drop(x[, group, drop = FALSE] %*% co[group])
        100 * mean(plogis(lp_ref + co[term]) - plogis(lp_ref))
      }

      estimable <- is.finite(p_values[i])
      logistic_change <- NA_real_
      if (estimable && has_support && isTRUE(full$fit$converged)) {
        logistic_change <- effect(logistic_coef, logistic_lp)
      }

      data.frame(
        justice_id = set$justice_id, justice_name = set$justice_name,
        schema[i, ],
        development_rows = length(y),
        value_count = value_count, reference_count = reference_count,
        value_liberal = sum(y[value] == 1), reference_liberal = sum(y[reference] == 1),
        supported = has_support,
        sparse_or_one_direction = value_count < 5 || reference_count < 5 ||
          length(unique(y[value])) < 2 || length(unique(y[reference])) < 2,
        logistic_estimable = estimable, logistic_converged = full$fit$converged,
        logistic_log_odds = if (estimable) unname(logistic_coef[term]) else NA_real_,
        logistic_odds_ratio = if (estimable) exp(unname(logistic_coef[term])) else NA_real_,
        logistic_se = standard_errors[i], logistic_p = p_values[i],
        logistic_change_pp = logistic_change,
        lasso_log_odds = unname(lasso_coef[term]), lasso_odds_ratio = exp(unname(lasso_coef[term])),
        lasso_nonzero = unname(lasso_coef[term]) != 0,
        lasso_change_pp = if (has_support) effect(lasso_coef, lasso_lp) else NA_real_,
        row.names = NULL
      )
    })

    # Count sparse and single-outcome categories.
    count_sparse <- function(group) {
      a <- cbind(reference = rowSums(x[, group, drop = FALSE]) == 0, x[, group, drop = FALSE])
      n <- colSums(a)
      liberal <- colSums(a[y == 1, , drop = FALSE])
      c(observed = sum(n > 0), sparse = sum(n > 0 & (n < 5 | liberal == 0 | liberal == n)))
    }

    sparse <- colSums(do.call(rbind, lapply(split(terms, schema$feature), count_sparse)))
    result <- do.call(rbind, rows)

    # Record estimation problems and the number of nonzero coefficients.
    logistic_prob <- plogis(logistic_lp)
    lasso_prob <- plogis(lasso_lp)

    diagnostics <- data.frame(
      justice_id = set$justice_id, justice_name = set$justice_name,
      logistic_converged = full$fit$converged,
      aliased = sum(is.na(full$fit$coefficients)),
      absent = sum(colSums(x != 0) == 0),
      logistic_extreme_warning = any(grepl("numerically 0 or 1", full$warnings)),
      logistic_extreme_fitted = sum(logistic_prob < 1e-6 | logistic_prob > 1 - 1e-6),
      lasso_extreme_fitted = sum(lasso_prob < 1e-6 | lasso_prob > 1 - 1e-6),
      available = length(terms), estimable = sum(is.finite(p_values)), significant_raw = sum(p_values < .05, na.rm = TRUE),
      logistic_nonzero = sum(logistic_coef[-1] != 0), lasso_nonzero = sum(lasso_coef[-1] != 0),
      observed_categories = sparse["observed"], sparse_categories = sparse["sparse"],
      mean_development_accuracy = mean((logistic_prob >= .5) == y)
    )

    list(effects = result, diagnostics = diagnostics)
  }

  results <- lapply(prepared$justice_sets, analyze)
  effects <- do.call(rbind, lapply(results, `[[`, "effects"))
  diagnostics <- do.call(rbind, lapply(results, `[[`, "diagnostics"))

  # Adjust the p-values for multiple comparisons.
  reliable_p <- ifelse(effects$logistic_converged, effects$logistic_p, NA_real_)
  effects$logistic_p_BH <- p.adjust(reliable_p, method = "BH")
  effects$logistic_p_BH_within_justice <- ave(reliable_p, effects$justice_id,
                                            FUN = function(p) p.adjust(p, "BH"))
  effects$logistic_significant <- !is.na(reliable_p) & reliable_p < .05
  effects$logistic_significant_BH <- !is.na(effects$logistic_p_BH) & effects$logistic_p_BH < .05

  median_or_na <- function(x) {
    if (any(is.finite(x))) median(x[is.finite(x)]) else NA_real_
  }

  justice_list <- function(d, index) paste(d$justice_name[index], collapse = "; ")

  # Summarize which category values were important across justices.
  summary <- do.call(rbind, lapply(split(effects, effects$term), function(d) {
    sig <- d$logistic_significant & is.finite(d$logistic_change_pp)
    bh <- d$logistic_significant_BH & is.finite(d$logistic_change_pp)
    selected <- d$lasso_nonzero & is.finite(d$lasso_change_pp)

    positive <- sig & d$logistic_change_pp > 0
    negative <- sig & d$logistic_change_pp < 0
    lpos <- selected & d$lasso_change_pp > 0
    lneg <- selected & d$lasso_change_pp < 0

    data.frame(
      d[1, c("feature", "value", "reference", "term", "value_label", "reference_label")],
      logistic_tested = sum(is.finite(d$logistic_change_pp)),
      logistic_significant = sum(sig), logistic_significant_BH = sum(bh),
      logistic_increase = sum(positive), logistic_decrease = sum(negative),
      logistic_median_change_pp_significant = median_or_na(d$logistic_change_pp[sig]),
      logistic_median_abs_change_pp_significant = median_or_na(abs(d$logistic_change_pp[sig])),
      logistic_increase_justices = justice_list(d, positive),
      logistic_decrease_justices = justice_list(d, negative),

      lasso_supported = sum(d$supported), lasso_selected = sum(selected),
      lasso_increase = sum(lpos), lasso_decrease = sum(lneg),
      lasso_median_change_pp_selected = median_or_na(d$lasso_change_pp[selected]),
      lasso_median_abs_change_pp_all_supported = median_or_na(abs(d$lasso_change_pp)),
      lasso_increase_justices = justice_list(d, lpos),
      lasso_decrease_justices = justice_list(d, lneg),
      row.names = NULL
    )
  }))

  summary <- summary[order(-summary$logistic_significant, -summary$lasso_selected), ]

  dir.create(output_dir, recursive = TRUE)
  write.csv(effects, file.path(output_dir, "effects_by_justice.csv"), row.names = FALSE)
  write.csv(summary, file.path(output_dir, "feature_value_summary.csv"), row.names = FALSE)
  write.csv(diagnostics, file.path(output_dir, "model_diagnostics.csv"), row.names = FALSE)

  # Generate the graphs using the saved coefficient tables.
  source("reports/plot_coefficient_effects.R", local = TRUE)
  message("Coefficient analysis saved in ", output_dir)
  print(head(summary[, c("feature", "value_label", "reference_label", "logistic_significant",
                         "logistic_significant_BH", "logistic_increase", "logistic_decrease",
                         "logistic_median_change_pp_significant", "lasso_selected",
                         "lasso_median_change_pp_selected")], 12), row.names = FALSE)
})
