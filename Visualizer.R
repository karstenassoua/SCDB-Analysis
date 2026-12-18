library(ggplot2)

fits <- justice_lgrgs
ids <- names(fits)

response <- "direction"

# Prediction and interval helpers

prepare_newdata <- function(fit, newdata) {
  for (v in names(fit$xlevels)) {
    newdata[[v]] <- factor(
      as.character(newdata[[v]]),
      levels = fit$xlevels[[v]]
    )
  }
  newdata
}

design_info <- function(fit, newdata) {
  newdata <- prepare_newdata(fit, newdata)
  X <- model.matrix(
    delete.response(terms(fit)),
    data = newdata,
    contrasts.arg = fit$contrasts
  )
  
  b <- coef(fit)
  keep <- !is.na(b)
  b <- b[keep]
  X <- X[, names(b), drop = FALSE]
  V <- vcov(fit)[names(b), names(b), drop = FALSE]
  
  p <- plogis(drop(X %*% b))
  gradient <- colMeans(X * as.numeric(p * (1 - p)))
  
  list(
    estimate = mean(p),
    gradient = gradient,
    vcov = V
  )
}

marginal_probability <- function(fit, newdata) {
  z <- design_info(fit, newdata)
  variance <- drop(t(z$gradient) %*% z$vcov %*% z$gradient)
  se <- if (is.finite(variance) && variance >= 0) sqrt(variance) else NA_real_
  
  p <- min(max(z$estimate, 1e-10), 1 - 1e-10)
  se_logit <- se / (p * (1 - p))
  
  c(
    probability = z$estimate,
    lower = plogis(qlogis(p) - 1.96 * se_logit),
    upper = plogis(qlogis(p) + 1.96 * se_logit)
  )
}

marginal_difference <- function(fit, reference_data, comparison_data) {
  a <- design_info(fit, reference_data)
  b <- design_info(fit, comparison_data)
  gradient <- b$gradient - a$gradient
  variance <- drop(t(gradient) %*% b$vcov %*% gradient)
  se <- if (is.finite(variance) && variance >= 0) sqrt(variance) else NA_real_
  difference <- b$estimate - a$estimate
  
  c(
    difference = difference,
    lower = difference - 1.96 * se,
    upper = difference + 1.96 * se
  )
}

# Sample and model table

sample_model_table <- do.call(rbind, lapply(ids, function(jid) {
  fit <- fits[[jid]]
  mf <- model.frame(fit)
  y <- model.response(mf)
  if (is.factor(y)) y <- as.integer(y) - 1L
  
  b <- coef(fit)
  
  data.frame(
    justice_id = jid,
    justice = unname(justice_names[jid]),
    votes_modeled = nobs(fit),
    liberal_vote_rate = mean(y == 1),
    converged = isTRUE(fit$converged),
    estimable_coefficients = sum(!is.na(b)),
    estimable_predictor_coefficients = sum(!is.na(b)) - 1L,
    row.names = NULL
  )
}))

View(sample_model_table)
write.csv(sample_model_table, "sample_and_model_table.csv", row.names = FALSE)

# Main effects: marginal predicted probability for every factor level

converged_fits <- fits[vapply(fits, function(fit) isTRUE(fit$converged), logical(1))]

main_effects <- do.call(rbind, lapply(names(converged_fits), function(jid) {
  fit <- converged_fits[[jid]]
  mf <- model.frame(fit)
  features <- intersect(names(fit$xlevels), names(mf))
  
  do.call(rbind, lapply(features, function(feature) {
    levels <- fit$xlevels[[feature]]
    
    do.call(rbind, lapply(levels, function(value) {
      nd <- mf
      nd[[feature]] <- factor(value, levels = levels)
      estimate <- marginal_probability(fit, nd)
      
      data.frame(
        justice_id = jid,
        justice = unname(justice_names[jid]),
        feature = feature,
        value = value,
        label = label_term(paste0(feature, value)),
        probability = 100 * estimate["probability"],
        lower = 100 * estimate["lower"],
        upper = 100 * estimate["upper"]
      )
    }))
  }))
}))

plot_main_effects <- function(jid) {
  d <- subset(main_effects, justice_id == jid)
  d$label <- factor(d$label, levels = unique(d$label))
  
  ggplot(d, aes(y = label)) +
    geom_segment(aes(x = lower, xend = upper, yend = label)) +
    geom_point(aes(x = probability)) +
    facet_wrap(~feature, scales = "free_y", ncol = 2) +
    scale_x_continuous(
      limits = c(0, 100),
      breaks = seq(0, 100, 10),
      labels = paste0(seq(0, 100, 10), "%")
    ) +
    scale_y_discrete(labels = function(x) {
      vapply(x, function(label) paste(strwrap(label, 34), collapse = "\n"),
             character(1))
    }) +
    labs(
      title = unname(justice_names[jid]),
      x = "Predicted probability of a liberal vote",
      y = NULL
    ) +
    theme_minimal(base_family = "Inter", base_size = 18) +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5),
      axis.text.y = element_text(hjust = 1, lineheight = 0.95),
      strip.text = element_text(face = "bold"),
      plot.margin = margin(5.5, 12, 5.5, 20)
    )
}

dir.create("justice_main_effect_pngs", showWarnings = FALSE)

for (jid in names(converged_fits)) {
  d <- subset(main_effects, justice_id == jid)
  ggsave(
    file.path(
      "justice_main_effect_pngs",
      paste0(gsub("[^A-Za-z0-9]+", "_", justice_names[jid]), ".png")
    ),
    plot_main_effects(jid),
    width = 18,
    height = max(9, 0.5 * nrow(d)),
    dpi = 300
  )
}

write.csv(main_effects, "main_effect_probabilities.csv", row.names = FALSE)

# Across-justice comparison, standardized to the same pooled case mix

selected_justices <- names(converged_fits)
feature_to_compare <- "lcDispositionDirection"
reference_value <- "1"
comparison_values <- "2"

selected_fits <- converged_fits[selected_justices]
common_features <- Reduce(
  intersect,
  lapply(selected_fits, function(fit) {
    all.vars(delete.response(terms(fit)))
  })
)

common_levels <- lapply(common_features, function(feature) {
  Reduce(
    intersect,
    lapply(selected_fits, function(fit) fit$xlevels[[feature]])
  )
})
names(common_levels) <- common_features

common_case_mix <- scotus_clean[, common_features, drop = FALSE]

for (feature in common_features) {
  allowed <- common_levels[[feature]]
  common_case_mix <- common_case_mix[
    as.character(common_case_mix[[feature]]) %in% allowed,
    ,
    drop = FALSE
  ]
  common_case_mix[[feature]] <- factor(
    as.character(common_case_mix[[feature]]),
    levels = allowed
  )
}

if (nrow(common_case_mix) == 0) {
  stop("No common case mix remains. Reduce selected_justices or predictors.")
}

across_justice_effects <- do.call(rbind, lapply(selected_justices, function(jid) {
  fit <- selected_fits[[jid]]
  available <- fit$xlevels[[feature_to_compare]]
  
  if (!all(c(reference_value, comparison_values) %in% available)) return(NULL)
  
  do.call(rbind, lapply(comparison_values, function(value) {
    ref_data <- common_case_mix
    comp_data <- common_case_mix
    
    ref_data[[feature_to_compare]] <- factor(
      reference_value,
      levels = available
    )
    comp_data[[feature_to_compare]] <- factor(
      value,
      levels = available
    )
    
    estimate <- marginal_difference(fit, ref_data, comp_data)
    
    data.frame(
      justice_id = jid,
      justice = unname(justice_names[jid]),
      feature = feature_to_compare,
      comparison = paste(value, "vs", reference_value),
      difference_pp = 100 * estimate["difference"],
      lower = 100 * estimate["lower"],
      upper = 100 * estimate["upper"]
    )
  }))
}))

across_justice_effects$justice <- factor(
  across_justice_effects$justice,
  levels = across_justice_effects$justice[
    order(across_justice_effects$difference_pp)
  ]
)

across_justice_plot <- ggplot(
  across_justice_effects,
  aes(x = difference_pp, y = justice)
) +
  geom_vline(xintercept = 0, linetype = 2, color = "gray40") +
  geom_segment(aes(x = lower, xend = upper, yend = justice)) +
  geom_point() +
  facet_wrap(~comparison) +
  labs(
    x = "Probability difference in liberal vote (percentage points)",
    y = NULL
  ) +
  theme_minimal(base_family = "Inter", base_size = 18) +
  theme(
    axis.text.y = element_text(hjust = 1),
    plot.margin = margin(5.5, 12, 5.5, 20)
  )

print(across_justice_plot)
ggsave(
  "across_justice_standardized_effects.png",
  across_justice_plot,
  width = 16,
  height = max(10, 0.35 * nrow(across_justice_effects)),
  dpi = 300
)
write.csv(
  across_justice_effects,
  "across_justice_standardized_effects.csv",
  row.names = FALSE
)

# Coefficient table and per-justice coefficient plots

coefficient_table <- do.call(rbind, lapply(ids, function(jid) {
  fit <- fits[[jid]]
  s <- coef(summary(fit))
  terms <- rownames(s)
  
  data.frame(
    justice_id = jid,
    justice = unname(justice_names[jid]),
    term = terms,
    estimate_log_odds = s[, "Estimate"],
    std_error = s[, "Std. Error"],
    lower = s[, "Estimate"] - 1.96 * s[, "Std. Error"],
    upper = s[, "Estimate"] + 1.96 * s[, "Std. Error"],
    p_value = s[, "Pr(>|z|)"],
    label = ifelse(
      terms == "(Intercept)",
      "Reference case",
      label_term(terms)
    )
  )
}))

View(coefficient_table)
write.csv(coefficient_table, "logistic_coefficient_table.csv", row.names = FALSE)

plot_coefficients <- function(jid) {
  d <- subset(coefficient_table, justice_id == jid)
  d <- d[order(d$estimate_log_odds), ]
  d$label <- factor(d$label, levels = d$label)
  
  ggplot(d, aes(y = label)) +
    geom_vline(xintercept = 0, linetype = 2, color = "gray40") +
    geom_segment(aes(x = lower, xend = upper, yend = label)) +
    geom_point(aes(x = estimate_log_odds)) +
    scale_y_discrete(labels = function(x) {
      vapply(x, function(label) paste(strwrap(label, 34), collapse = "\n"),
             character(1))
    }) +
    labs(
      title = unname(justice_names[jid]),
      x = "Log-odds coefficient (95% Wald interval)",
      y = NULL
    ) +
    theme_minimal(base_family = "Inter", base_size = 18) +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5),
      axis.text.y = element_text(hjust = 1, lineheight = 0.95)
    )
}

dir.create("justice_coefficient_plots", showWarnings = FALSE)

for (jid in ids) {
  d <- subset(coefficient_table, justice_id == jid)
  ggsave(
    file.path(
      "justice_coefficient_plots",
      paste0(gsub("[^A-Za-z0-9]+", "_", justice_names[jid]), ".png")
    ),
    plot_coefficients(jid),
    width = 18,
    height = max(9, 0.5 * nrow(d)),
    dpi = 300
  )
}

# Model checks and sparse-category table

raw_data <- scotus_raw[, c("justice", model_columns), drop = FALSE]

model_checks <- do.call(rbind, lapply(ids, function(jid) {
  fit <- fits[[jid]]
  raw_j <- as.character(raw_data$justice) == jid
  complete_j <- raw_j & complete.cases(raw_data[, model_columns, drop = FALSE])
  clean_j <- as.character(scotus_clean$justice) == jid
  mf <- model.frame(fit)
  y <- model.response(mf)
  if (is.factor(y)) y <- as.integer(y) - 1L
  
  fitted_values <- fitted(fit)
  extreme <- sum(fitted_values < 1e-6 | fitted_values > 1 - 1e-6)
  
  separated_terms <- NA_character_
  separation_result <- tryCatch(
    detectseparation::detect_separation(
      x = model.matrix(fit),
      y = fit$y,
      family = fit$family
    ),
    error = function(e) NULL
  )
  
  if (!is.null(separation_result)) {
    separation_coefficients <- coef(separation_result)
    separated_terms <- paste(
      names(separation_coefficients)[is.infinite(separation_coefficients)],
      collapse = ", "
    )
  }
  
  aliased <- names(coef(fit))[is.na(coef(fit))]
  
  data.frame(
    justice_id = jid,
    justice = unname(justice_names[jid]),
    converged = isTRUE(fit$converged),
    extreme_fitted_probabilities = extreme,
    separated_terms = separated_terms,
    aliased_coefficients = paste(aliased, collapse = ", "),
    raw_rows = sum(raw_j),
    rows_missing_model_data = sum(raw_j & !complete.cases(
      raw_data[, model_columns, drop = FALSE]
    )),
    complete_case_rows = sum(complete_j),
    rows_after_cleaning = sum(clean_j),
    rows_modeled = nobs(fit)
  )
}))

sparse_categories <- do.call(rbind, lapply(ids, function(jid) {
  fit <- fits[[jid]]
  mf <- model.frame(fit)
  y <- model.response(mf)
  if (is.factor(y)) y <- as.integer(y) - 1L
  factors <- names(fit$xlevels)
  
  do.call(rbind, lapply(factors, function(feature) {
    tab <- table(
      factor(mf[[feature]], levels = fit$xlevels[[feature]]),
      factor(y, levels = c(0, 1))
    )
    sparse <- rowSums(tab) < 5 | rowSums(tab == 0) > 0
    if (!any(sparse)) return(NULL)
    
    data.frame(
      justice_id = jid,
      justice = unname(justice_names[jid]),
      feature = feature,
      value = rownames(tab)[sparse],
      conservative_votes = tab[sparse, "0"],
      liberal_votes = tab[sparse, "1"],
      category_count = rowSums(tab)[sparse]
    )
  }))
}))

View(model_checks)
View(sparse_categories)
write.csv(model_checks, "model_checks.csv", row.names = FALSE)
write.csv(sparse_categories, "sparse_category_counts.csv", row.names = FALSE)