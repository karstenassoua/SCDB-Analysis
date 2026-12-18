# ============================================================================
# 05_decision_tree.R | Justice-specific classification trees
# Requires 00_setup.R, 01_clean.R and 02_split.R to have been run.
# ============================================================================

# Convert numeric factor codes to readable labels for tree diagrams.
label_factor <- function(x, lookup) {
  values <- as.character(x)
  labels <- unname(lookup[values])
  labels[is.na(labels)] <- values[is.na(labels)]
  factor(labels)
}

party_labels <- setNames(
  party_group_key$group_name,
  as.character(party_group_key$group_id)
)

court_labels <- setNames(
  case_court_group_key$group_name,
  as.character(case_court_group_key$group_id)
)

cert_labels <- c(
  "1" = "No cert / not granted",
  "2" = "Federal court conflict",
  "3" = "Federal conflict and important question",
  "4" = "Putative conflict",
  "5" = "Federal-state conflict",
  "6" = "State court conflict",
  "7-9" = "Federal and/or state uncertainty",
  "10" = "Important or significant question",
  "11" = "Question presented",
  "12" = "No reason given",
  "13" = "Other reason"
)

issue_labels <- c(
  "1" = "Criminal Procedure",
  "2" = "Civil Rights",
  "3" = "First Amendment",
  "4" = "Due Process",
  "5" = "Privacy",
  "6" = "Attorneys",
  "7" = "Unions",
  "8" = "Economic Activity",
  "9" = "Judicial Power",
  "10" = "Federalism",
  "11" = "Interstate Relations",
  "12" = "Federal Taxation",
  "13" = "Miscellaneous",
  "14" = "Private Action"
)

lower_court_labels <- c(
  "1" = "Conservative lower-court ruling",
  "2" = "Liberal lower-court ruling"
)

prepare_tree_data <- function(data) {
  d <- data[, model_columns, drop = FALSE]
  
  d$direction <- factor(
    as.character(d$direction),
    levels = c("0", "1"),
    labels = c("Conservative", "Liberal")
  )
  
  d$petitionerGroup <- label_factor(d$petitionerGroup, party_labels)
  d$respondentGroup <- label_factor(d$respondentGroup, party_labels)
  d$caseOriginGroup <- label_factor(d$caseOriginGroup, court_labels)
  d$caseSourceGroup <- label_factor(d$caseSourceGroup, court_labels)
  d$certReason <- label_factor(d$certReason, cert_labels)
  d$lcDispositionDirection <- label_factor(
    d$lcDispositionDirection,
    lower_court_labels
  )
  d$issueArea <- label_factor(d$issueArea, issue_labels)
  
  d
}

fit_justice_tree <- function(data) {
  d <- prepare_tree_data(data)
  
  if (length(unique(d$direction)) < 2L) {
    return(NULL)
  }
  
  full_tree <- rpart::rpart(
    direction ~ .,
    data = d,
    method = "class",
    control = rpart::rpart.control(
      cp = 0,
      minsplit = 20,
      minbucket = 7,
      maxdepth = 30,
      xval = 10
    )
  )
  
  cp_table <- full_tree$cptable
  best_row <- which.min(cp_table[, "xerror"])
  best_cp <- cp_table[best_row, "CP"]
  pruned_tree <- rpart::prune(full_tree, cp = best_cp)
  
  predictions <- predict(pruned_tree, newdata = d, type = "class")
  
  list(
    model = pruned_tree,
    cp_table = cp_table,
    diagnostics = data.frame(
      votes = nrow(d),
      cross_validated_relative_error = cp_table[best_row, "xerror"],
      selected_cp = best_cp,
      tree_splits = sum(pruned_tree$frame$var != "<leaf>"),
      training_accuracy = mean(predictions == d$direction)
    )
  )
}

justice_trees <- setNames(
  lapply(justice_dfs, fit_justice_tree),
  names(justice_dfs)
)

justice_trees <- justice_trees[
  !vapply(justice_trees, is.null, logical(1))
]

tree_diagnostics <- do.call(rbind, lapply(names(justice_trees), function(jid) {
  data.frame(
    justice_id = jid,
    justice = if (exists("justice_names")) {
      unname(justice_names[jid])
    } else {
      jid
    },
    justice_trees[[jid]]$diagnostics,
    row.names = NULL
  )
}))

print(tree_diagnostics, row.names = FALSE)
write.csv(tree_diagnostics, "decision_tree_diagnostics.csv", row.names = FALSE)
saveRDS(justice_trees, "justice_trees.rds")

output_dir <- "justice_tree_pngs"
dir.create(output_dir, showWarnings = FALSE)

for (jid in names(justice_trees)) {
  justice_name <- if (exists("justice_names")) {
    unname(justice_names[jid])
  } else {
    paste("Justice", jid)
  }
  
  file_name <- gsub("[^A-Za-z0-9]+", "_", justice_name)
  
  grDevices::png(
    file.path(output_dir, paste0(file_name, ".png")),
    width = 2400,
    height = 1800,
    res = 200
  )
  
  rpart.plot::rpart.plot(
    justice_trees[[jid]]$model,
    main = justice_name,
    type = 2,
    extra = 104,
    fallen.leaves = TRUE,
    cex = 0.8
  )
  
  grDevices::dev.off()
}