# 02_make_outputs.R
# Plot results (primarily for capstone report)


# Create summary of mnetrics: accruacy, log loss, brier
summarize_metrics <- function(metrics) {
  # Include nonconverged logistic models in the performance comparison.
  evaluated <- metrics[metrics$status %in% c("ok", "did not converge"), ]
  combinations <- unique(metrics[, c("partition", "model")])

  do.call(rbind, lapply(seq_len(nrow(combinations)), function(i) {
    partition <- combinations$partition[i]
    model <- combinations$model[i]
    d <- evaluated[evaluated$model == model &
                   evaluated$partition == partition, , drop = FALSE]

    data.frame(
      partition = partition,
      model = model,
      justices_evaluated = nrow(d),
      nonconverged = sum(d$status == "did not converge"),

      mean_accuracy = mean(d$accuracy, na.rm = TRUE),
      sd_accuracy = sd(d$accuracy, na.rm = TRUE),
      mean_log_loss = mean(d$log_loss, na.rm = TRUE),
      mean_brier_score = mean(d$brier_score, na.rm = TRUE),


      # WEIGHTED ACCURACY: Weight by the number of votes rather than the number of justices
      # To balance out justices with a lot of votes (e.g. Thomas) with those that don't (i.e. K.B. Jackson)
      weighted_accuracy = weighted.mean(d$accuracy, d$rows, na.rm = TRUE),
      weighted_log_loss = weighted.mean(d$log_loss, d$rows, na.rm = TRUE),
      weighted_brier_score = weighted.mean(d$brier_score, d$rows, na.rm = TRUE),
      row.names = NULL
    )
  }))
}

# Write outputs to output/dir. If dir doesn't exist, make a new dir. If dir DOES exist, error (do not overwrite)
write_outputs <- function(prepared, fitted, output_dir, split_file,
                          save_models = TRUE) {
  # Do not overwrite earlier results.
  if (file.exists(output_dir)) {
    stop("Refusing to overwrite an existing run: ", output_dir)
  }

  table_dir <- file.path(output_dir, "tables")
  dir.create(table_dir, recursive = TRUE)
  summary <- summarize_metrics(fitted$metrics)

  metrics_file <- file.path(table_dir, "model_metrics_by_justice.csv")
  summary_file <- file.path(table_dir, "model_metrics_summary.csv")
  write.csv(fitted$metrics, metrics_file, row.names = FALSE)
  files <- c(metrics = metrics_file, summary = summary_file, assignments = split_file)

  # The final fit alone needs saved models and partition summaries.
  if (save_models) {
    splits_file <- file.path(table_dir, "data_split_summary.csv")
    models_file <- file.path(output_dir, "models", "model_objects.rds")
    dir.create(dirname(models_file), recursive = TRUE)
    write.csv(prepared$split_summary, splits_file, row.names = FALSE)
    saveRDS(fitted$models, models_file)
    files <- c(files, splits = splits_file, models = models_file)
  }

  write.csv(summary, summary_file, row.names = FALSE)

  list(summary = summary, files = files)
}
