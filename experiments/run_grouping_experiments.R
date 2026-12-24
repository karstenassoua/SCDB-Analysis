# run_grouping_experiments.R
# Essentially the point here is that we compare my party20/court4 labels with Katz' party/group labels
# using the same partitions (split_assignments) as possible

experiment_results <- local({
  # Load the shared preparation, fitting and output functions
  for (file in c("groupings.R", "R/00_prepare_data.R",
                 "R/01_fit_models.R", "R/02_make_outputs.R")) {
    source(file, local = TRUE)
  }

  # There are four possible combinations of party and court groupings (it's a 2X2 comparison)
  experiment_specs <- data.frame(
    experiment = c("beta_v2", "party20_katz_circuit",
                   "katz_party_court4", "katz_party_katz_circuit"),
    party_scheme = rep(c("party20", "katz_party"), each = 2),
    court_scheme = rep(c("court4", "katz_circuit"), 2),
    stringsAsFactors = FALSE
  )

  # Outputs go to grouping_experiements
  output_root <- "output/grouping_experiments"
  split_file <- "split_assignments.csv"

  run_experiment <- function(name, party_scheme, court_scheme, split_manifest) {
    output_dir <- file.path(output_root, name)
    summary_file <- file.path(output_dir, "tables", "model_metrics_summary.csv")
    metrics_file <- file.path(output_dir, "tables", "model_metrics_by_justice.csv")

    # Skip completed experiments if they're already in the output file and leave any incomplete results untouched
    if (file.exists(summary_file) && file.exists(metrics_file)) {
      message("Preserving existing completed run: ", name)
      return(invisible(NULL))
    }
    if (file.exists(output_dir)) stop("Output already exists: ", output_dir)

    message("\nExperiment: ", name, " (", party_scheme, " + ", court_scheme, ")")
    prepared <- prepare_data(
      "jcentered_docket.csv", party_scheme, court_scheme,
      split_manifest = split_manifest
    )
    fitted <- fit_all_models(prepared, seed = 1420)

    # For these comparisons we only need the evaluation tables.
    write_outputs(prepared, fitted, output_dir, split_file, save_models = FALSE)
  }

  compare_experiments <- function(specs) {
    comparison_columns <- c(
      "partition", "model", "justices_evaluated", "nonconverged",
      "mean_accuracy", "mean_log_loss", "mean_brier_score",
      "weighted_accuracy", "weighted_log_loss", "weighted_brier_score"
    )

    # Read the results from each grouping experiment.
    read_metrics <- function(name, party, court) {
      d <- read.csv(file.path(
        output_root, name, "tables", "model_metrics_summary.csv"
      ), stringsAsFactors = FALSE)
      cbind(
        data.frame(experiment = name, party_scheme = party, court_scheme = court),
        d[, comparison_columns]
      )
    }

    combined <- do.call(rbind, lapply(seq_len(nrow(specs)), function(i) {
      read_metrics(
        specs$experiment[i], specs$party_scheme[i], specs$court_scheme[i]
      )
    }))

    # Compare each result to my original grouping, beta_v2.
    v2 <- combined[combined$experiment == "beta_v2", ]
    metrics <- comparison_columns[5:length(comparison_columns)]
    v2_match <- match(
      paste(combined$partition, combined$model),
      paste(v2$partition, v2$model)
    )

    for (metric in metrics) {
      combined[[paste0("delta_", metric, "_vs_beta_v2")]] <-
        combined[[metric]] - v2[[metric]][v2_match]
    }

    # Rank the groupings by validation log loss, not test performance.
    validation <- combined[combined$partition == "validation", ]
    validation <- validation[order(validation$model, validation$mean_log_loss), ]
    validation$validation_rank <- ave(
      validation$mean_log_loss, validation$model,
      FUN = function(x) rank(x, ties.method = "min")
    )

    list(comparison = combined, validation = validation)
  }

  split_manifest <- read.csv(split_file)

  # The same saved partition assignments are used in all four experiments.
  for (i in seq_len(nrow(experiment_specs))) {
    spec <- experiment_specs[i, ]
    run_experiment(
      spec$experiment, spec$party_scheme, spec$court_scheme, split_manifest
    )
    gc()
  }

  comparison <- compare_experiments(experiment_specs)
  comparison_dir <- file.path(output_root, "comparisons")

  # Keep the original comparison if it already exists.
  if (!file.exists(comparison_dir)) {
    dir.create(comparison_dir, recursive = TRUE)
    write.csv(comparison$comparison, file.path(comparison_dir, "grouping_comparison.csv"),
              row.names = FALSE)
    write.csv(comparison$validation, file.path(comparison_dir, "validation_ranking.csv"),
              row.names = FALSE)
  }

  message("Comparison available in ", comparison_dir)
  comparison$directory <- comparison_dir
  comparison
})
