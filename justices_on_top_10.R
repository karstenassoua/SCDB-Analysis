library(dplyr)

cr <- coefficient_results

p_col <- if ("p_adjusted" %in% names(cr)) {
  "p_adjusted"
} else if ("p_BH" %in% names(cr)) {
  "p_BH"
} else {
  "p"
}

cr$significant <- !is.na(cr[[p_col]]) & cr[[p_col]] < 0.05

cr$justice_name <- unname(justice_names[as.character(cr$justice_id)])
cr$justice_name[is.na(cr$justice_name)] <-
  as.character(cr$justice_id[is.na(cr$justice_name)])

sig <- cr %>%
  filter(significant, is.finite(change_pp))

feature_value_table <- sig %>%
  group_by(feature, feature_value, reference) %>%
  summarise(
    n_significant = n_distinct(justice_id),
    increase_n = n_distinct(justice_id[change_pp > 0]),
    increase_justices = paste(
      sort(unique(justice_name[change_pp > 0])),
      collapse = "; "
    ),
    decrease_n = n_distinct(justice_id[change_pp < 0]),
    decrease_justices = paste(
      sort(unique(justice_name[change_pp < 0])),
      collapse = "; "
    ),
    median_change_pp = median(change_pp),
    .groups = "drop"
  ) %>%
  filter(n_significant >= 10) %>%
  arrange(desc(n_significant), feature, feature_value)

View(feature_value_table)
write.csv(
  feature_value_table,
  "significant_feature_values_by_direction.csv",
  row.names = FALSE
)