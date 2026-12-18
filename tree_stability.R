library(ggplot2)

find_rpart <- function(x) {
  if (inherits(x, "rpart")) return(x)
  
  if (is.list(x)) {
    preferred <- intersect(
      c("pruned_tree", "pruned", "tree_pruned", "tree", "fit", "model"),
      names(x)
    )
    
    for (nm in preferred) {
      found <- find_rpart(x[[nm]])
      if (!is.null(found)) return(found)
    }
    
    for (i in seq_along(x)) {
      found <- find_rpart(x[[i]])
      if (!is.null(found)) return(found)
    }
  }
  
  NULL
}

tree_ids <- names(justice_trees)

if (is.null(tree_ids) || !all(tree_ids %in% names(justice_dfs))) {
  tree_ids <- if (length(justice_trees) == length(justice_dfs)) {
    names(justice_dfs)
  } else {
    as.character(seq_along(justice_trees))
  }
}

split_rows <- lapply(seq_along(justice_trees), function(i) {
  tree <- find_rpart(justice_trees[[i]])
  if (is.null(tree)) return(NULL)
  
  features <- tree$frame$var
  features <- features[features != "<leaf>"]
  if (!length(features)) return(NULL)
  
  data.frame(
    justice_id = tree_ids[i],
    feature = features
  )
})

split_data <- do.call(rbind, split_rows)

split_summary <- as.data.frame(
  table(split_data$feature),
  stringsAsFactors = FALSE
)
names(split_summary) <- c("feature", "total_splits")

justice_counts <- aggregate(
  justice_id ~ feature,
  data = unique(split_data[c("justice_id", "feature")]),
  FUN = length
)
names(justice_counts)[2] <- "justices_using_feature"

split_summary <- merge(split_summary, justice_counts, by = "feature")

top10_splits <- head(
  split_summary[
    order(-split_summary$justices_using_feature,
          -split_summary$total_splits),
  ],
  10
)

ggplot(
  top10_splits,
  aes(
    x = reorder(feature, justices_using_feature),
    y = justices_using_feature
  )
) +
  geom_col(fill = "#2686A6") +
  coord_flip() +
  labs(
    title = "Features most commonly used in justice decision trees",
    x = NULL,
    y = "Number of justice models using the feature"
  ) +
  theme_minimal()
