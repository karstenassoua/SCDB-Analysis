# run_analysis.R
# Central file to run to reproduce the analysis from the research.,
# You only need to run this file!

analysis <- local({
  output_dir <- "output/final" # Sends everything to a new directory output in the local repo
  ### Prevent overwriting the final saved analysis. 
  if (file.exists(output_dir)) stop("Move existing output/final before rerunning.")
  source("groupings.R", local = TRUE)
  source("R/00_prepare_data.R", local = TRUE)
  source("R/01_fit_models.R", local = TRUE)
  source("R/02_make_outputs.R", local = TRUE)

  split_manifest <- read.csv("split_assignments.csv") # How to split up justices
  prepared <- prepare_data(
    "jcentered_docket.csv",
    party_scheme = "party20", court_scheme = "katz_circuit",
    split_manifest = split_manifest
  )

  # Shared interpretability constraint, selected in the depth sensitivity
  # analysis. The pruning CP is selected anew on each justice's validation set.

  # Fits all models, learns hyperparameters (but hand-picked maxdepth though)
  # Then saves outputs to output/final
  # i.e. split_assignments for example will contain a literal mapping of each justice-case to the data partition
  tree_maxdepth <- 4L
  fitted <- fit_all_models(prepared, seed = 1420, tree_maxdepth = tree_maxdepth)
  written <- write_outputs(prepared, fitted, output_dir, "split_assignments.csv")
  list(
    rows_raw = prepared$rows_raw,
    rows_clean = prepared$rows_clean,
    split_summary = prepared$split_summary,
    metrics = fitted$metrics,
    model_summary = written$summary,
    output_dir = output_dir,
    output_files = written$files
  )
})

message("Analysis complete. Results are in!! ", analysis$output_dir)
print(analysis$model_summary, row.names = FALSE)
