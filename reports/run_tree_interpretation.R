# run_tree_interpretation.R
# Extract the splits from the saved depth-4 trees so we can interpret them.

local({
  run_dir <- "output/final"
  saved <- readRDS(file.path(run_dir, "models", "model_objects.rds"))
  analysis_dir <- "output/reports/coefficients"

  schema <- read.csv(file.path(analysis_dir, "effects_by_justice.csv"))
  schema <- unique(schema[, c("term", "feature", "value", "value_label")])

  # Labels for the predictor families and the justices.
  feature_labels <- c(issueArea = "Issue area", lcDispositionDirection = "Lower-court direction",
    certReason = "Certiorari reason", caseOriginGroup = "Case origin", caseSourceGroup = "Case source",
    petitionerGroup = "Petitioner", respondentGroup = "Respondent")

  names_short <- setNames(c("Black", "Reed", "Frankfurter", "Douglas", "Murphy", "R. Jackson",
    "Rutledge", "Burton", "Vinson", "Clark", "Minton", "Warren", "Harlan II", "Brennan",
    "Whittaker", "Stewart", "White", "Goldberg", "Fortas", "Marshall", "Burger", "Blackmun",
    "Powell", "Rehnquist", "Stevens", "O'Connor", "Scalia", "Kennedy", "Souter", "Thomas",
    "Ginsburg", "Breyer", "Roberts", "Alito", "Sotomayor", "Kagan", "Gorsuch", "Kavanaugh",
    "Barrett", "K. B. Jackson"), names(saved))

  # rpart stores the primary split followed by competing and surrogate splits.
  # We only need the primary split to describe the decision rule.
  extract <- function(id) {
    tree <- saved[[id]]$tree$model
    frame <- tree$frame
    nodes <- as.integer(rownames(frame))
    primary <- which(frame$var != "<leaf>")

    # Some justices' trees have no splits at all.
    if (!length(primary)) return(NULL)

    offset <- 1L
    rows <- lapply(primary, function(i) {
      split <- tree$splits[offset, ]
      term <- as.character(frame$var[i])

      # All our predictors are binary, so the split should be at 0.5.
      stopifnot(rownames(tree$splits)[offset] == term, abs(split["ncat"]) == 1,
                split["index"] == .5)

      offset <<- offset + 1L + frame$ncompete[i] + frame$nsurrogate[i]

      # ncat tells us which branch corresponds to a value of 1 (yes).
      node <- nodes[i]
      yes <- 2L * node + as.integer(split["ncat"] < 0)
      no <- 2L * node + as.integer(split["ncat"] > 0)
      yes_index <- match(yes, nodes)
      no_index <- match(no, nodes)

      # Check that both children are present in the tree.
      stopifnot(!is.na(yes_index), !is.na(no_index))

      category <- schema[match(term, schema$term), ]

      data.frame(
        justice_id = id, justice = unname(names_short[id]),
        node, depth = floor(log2(node)), category, n = frame$n[i],
        node_liberal_probability = frame$yval2[i, 5],
        yes_node = yes, yes_n = frame$n[yes_index], yes_liberal_probability = frame$yval2[yes_index, 5],
        no_node = no, no_n = frame$n[no_index], no_liberal_probability = frame$yval2[no_index, 5],
        row.names = NULL
      )
    })

    do.call(rbind, rows)
  }

  splits <- do.call(rbind, lapply(names(saved), extract))

  # Count how often each predictor is used and how many justices use it.
  frequency <- function(d, level, feature, category = NA_character_) {
    justices_using <- length(unique(d$justice_id))

    data.frame(level, feature, category, total_splits = nrow(d),
               share_of_all_splits = nrow(d) / nrow(splits),
               justices_using = justices_using,
               share_of_justices = justices_using / length(saved),
               root_splits = sum(d$node == 1L))
  }

  by_feature <- do.call(rbind, lapply(names(feature_labels), function(f) {
    frequency(splits[splits$feature == f, ], "feature", unname(feature_labels[f]))
  }))

  by_category <- do.call(rbind, lapply(schema$term, function(term) {
    r <- schema[schema$term == term, ]
    frequency(splits[splits$term == term, ], "category",
              unname(feature_labels[r$feature]), r$value_label)
  }))

  by_feature <- by_feature[order(-by_feature$total_splits, -by_feature$justices_using), ]
  by_category <- by_category[order(-by_category$total_splits, -by_category$justices_using), ]

  # Keep previous interpretations intact.
  output <- file.path(run_dir, "tree_interpretation")
  stopifnot(!file.exists(output))
  dir.create(output)
  write.csv(splits, file.path(output, "primary_splits_by_justice.csv"), row.names = FALSE)
  write.csv(rbind(by_feature, by_category), file.path(output, "split_frequencies.csv"), row.names = FALSE)

  # Make the tree diagrams and the split-frequency graphs.
  source("reports/plot_decision_trees.R", local = TRUE)
  source("reports/plot_tree_splits.R", local = TRUE)
  message("Interpretation saved to ", output)
  print(by_feature, row.names = FALSE)
  print(head(by_category, 10), row.names = FALSE)
})
