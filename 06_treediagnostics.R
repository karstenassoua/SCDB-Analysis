library(ggplot2)
library(scales)

# Create Decision Tree Improvement OVER Baseline 
tree_diagnostics <- read.csv("decision_tree_diagnostics.csv")
tree_diagnostics$cv_error_reduction <-
  1 - tree_diagnostics$cross_validated_relative_error

tree_diagnostics <- tree_diagnostics[
  order(tree_diagnostics$cv_error_reduction),
]

tree_diagnostics$justice <- factor(
  tree_diagnostics$justice,
  levels = tree_diagnostics$justice
)

cv_performance_plot <- ggplot(
  tree_diagnostics,
  aes(x = cv_error_reduction, y = justice)
) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  geom_point(color = "#2166AC", size = 2.5) +
  scale_x_continuous(labels = label_percent()) +
  labs(
    title = "Decision-tree improvement over the no-split baseline",
    x = "Reduction in cross-validated relative error",
    y = NULL
  ) +
  theme_minimal()

ggsave(
  "decision_tree_cv_vs_baseline.png",
  cv_performance_plot,
  width = 10,
  height = 12,
  dpi = 300,
  bg = "white"
)

# Create CV Error by Tree Size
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

ordered_ids <- tree_diagnostics$justice_id[
  order(tree_diagnostics$cross_validated_relative_error)
]

representative_ids <- unique(ordered_ids[
  c(1, ceiling(length(ordered_ids) / 2), length(ordered_ids))
])

curve_rows <- list()

if (is.null(names(justice_trees))) {
  stopifnot(length(justice_trees) == length(justice_dfs))
  names(justice_trees) <- names(justice_dfs)
}

for (jid in representative_ids) {
  tree <- find_rpart(justice_trees[[jid]])
  if (is.null(tree)) next
  
  cp <- as.data.frame(tree$cptable)
  selected <- tree_diagnostics[
    match(jid, tree_diagnostics$justice_id),
  ]
  
  curve_rows[[jid]] <- data.frame(
    justice_id = jid,
    justice = selected$justice,
    splits = cp$nsplit,
    xerror = cp$xerror,
    xstd = cp$xstd,
    selected_splits = selected$tree_splits
  )
}

complexity_data <- do.call(rbind, curve_rows)
complexity_data$lower <- pmax(
  0,
  complexity_data$xerror - complexity_data$xstd
)
complexity_data$upper <- complexity_data$xerror + complexity_data$xstd

complexity_plot <- ggplot(
  complexity_data,
  aes(x = splits, y = xerror)
) +
  geom_hline(yintercept = 1, linetype = "dotted", color = "grey50") +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.2,
    color = "grey50"
  ) +
  geom_line(color = "#2166AC") +
  geom_point(color = "#2166AC", size = 2) +
  geom_vline(
    aes(xintercept = selected_splits),
    linetype = "dashed",
    color = "#B2182B"
  ) +
  facet_wrap(~ justice, ncol = 1) +
  labs(
    title = "Cross-validated error by decision-tree size",
    x = "Number of splits",
    y = "Relative cross-validated error (xerror)"
  ) +
  theme_minimal()

ggsave(
  "decision_tree_complexity_examples.png",
  complexity_plot,
  width = 9,
  height = 10,
  dpi = 300,
  bg = "white"
)