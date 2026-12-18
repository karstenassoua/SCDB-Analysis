justice_lookup <- data.frame(
  justice_id = names(justice_names),
  justice_name = unname(justice_names)
)

plot_df <- if (exists("justice_model_table")) {
  justice_model_table
} else {
  sample_model_table
}

if (!"liberal_minus_conservative" %in% names(plot_df)) {
  plot_df$liberal_minus_conservative <- 2 * plot_df$liberal_vote_rate - 1
}

plot_df$justice_name <- justice_lookup$justice_name[
  match(as.character(plot_df$justice_id), justice_lookup$justice_id)
]
plot_df$justice_name[is.na(plot_df$justice_name)] <-
  as.character(plot_df$justice_id[is.na(plot_df$justice_name)])

plot_df$model_status <- ifelse(
  !is.na(plot_df$converged) & plot_df$converged,
  "Converged",
  "Did not converge"
)

plot_df <- plot_df[order(plot_df$liberal_minus_conservative), ]
plot_df$justice_name <- factor(
  plot_df$justice_name,
  levels = plot_df$justice_name
)

voterate_plot <- ggplot(
  plot_df,
  aes(x = liberal_minus_conservative, y = justice_name, color = model_status)
) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  geom_point(size = 2.5) +
  scale_x_continuous(
    breaks = seq(-0.5, 0.5, by = 0.1),
    labels = function(x) {
      ifelse(
        x < 0,
        paste0(abs(x) * 100, "%"),
        ifelse(x > 0, paste0(x * 100, "%"), "0")
      )
    }
  ) +
  coord_cartesian(xlim = c(-0.5, 0.5)) +
  scale_color_manual(values = c(
    "Converged" = "#2686A6",
    "Did not converge" = "grey65"
  )) +
  labs(
    title = "Observed conservative-to-liberal vote balance",
    subtitle = "Distance from zero is the percentage-point surplus for that vote direction",
    x = "Conservative vote surplus  \u2190  Even  \u2192  Liberal vote surplus",
    y = NULL,
    color = NULL
  ) +
  theme_minimal()

ggsave(
  file.path(getwd(), "liberal_minus_conservative_vote_rates.png"),
  plot = voterate_plot,
  width = 10,
  height = 12,
  dpi = 300,
  bg = "white"
)