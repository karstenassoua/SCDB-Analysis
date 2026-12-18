library(ggplot2)
library(scales)
library(rpart)

tree_diagnostics <- read.csv("decision_tree_diagnostics.csv")

tree_diagnostics <- tree_diagnostics[
  order(tree_diagnostics$cross_validated_relative_error),
]
tree_diagnostics$justice <- factor(
  tree_diagnostics$justice,
  levels = rev(tree_diagnostics$justice)
)

cv_error_plot <- ggplot(
  tree_diagnostics,
  aes(x = cross_validated_relative_error, y = justice)
) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "grey50") +
  geom_point(color = "#2166AC", size = 2.5) +
  labs(
    title = "Cross-validated decision-tree error by justice",
    subtitle = "Dashed line: root-only baseline; lower values indicate less relative error",
    x = "Cross-validated relative error (xerror)",
    y = NULL
  ) +
  theme_minimal()

ggsave(
  "decision_tree_cv_error_by_justice.png",
  cv_error_plot,
  width = 10,
  height = 12,
  dpi = 300,
  bg = "white"
)

set.seed(42)
B <- 100L
justice_ids <- names(justice_dfs)
root_features <- c(predictor_columns, "No split")
root_rows <- list()
k <- 0L

for (jid in justice_ids) {
  d <- justice_dfs[[jid]]
  d$vote <- factor(
    ifelse(d$direction == 1, "Liberal", "Conservative"),
    levels = c("Conservative", "Liberal")
  )
  
  for (b in seq_len(B)) {
    rows <- sample.int(nrow(d), nrow(d), replace = TRUE)
    boot <- d[rows, , drop = FALSE]
    
    if (length(unique(boot$vote)) < 2) next
    
    fit <- rpart(
      reformulate(predictor_columns, response = "vote"),
      data = boot,
      method = "class",
      control = rpart.control(cp = 0, xval = 0)
    )
    
    root <- as.character(fit$frame$var[1])
    if (root == "<leaf>") root <- "No split"
    
    k <- k + 1L
    root_rows[[k]] <- data.frame(
      justice_id = jid,
      root_feature = root
    )
  }
}

root_results <- do.call(rbind, root_rows)

root_counts <- as.data.frame(table(
  factor(root_results$justice_id, levels = justice_ids),
  factor(root_results$root_feature, levels = root_features)
))
names(root_counts) <- c("justice_id", "root_feature", "count")

successful_resamples <- table(root_results$justice_id)
root_counts$n_resamples <- as.integer(
  successful_resamples[root_counts$justice_id]
)
root_counts$frequency <- root_counts$count / root_counts$n_resamples

root_stability_plot <- ggplot(
  root_counts,
  aes(x = root_feature, y = justice_id, fill = frequency)
) +
  geom_tile(color = "white") +
  scale_fill_viridis_c(
    labels = label_percent(),
    name = "Root split\nfrequency"
  ) +
  labs(
    title = "Root-split stability across bootstrap resamples",
    subtitle = paste(B, "bootstrap refits per justice"),
    x = "Feature selected as the root split",
    y = "Justice ID"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.text.y = element_text(size = 7)
  )

ggsave(
  "decision_tree_root_split_stability.png",
  root_stability_plot,
  width = 12,
  height = 12,
  dpi = 300,
  bg = "white"
)