# ============================================================================
# 02_split.R | Create justice-specific dataframes 
# Author: Karsten Assoua
# Updated: 11/30/2026
# Input: scotus_clean and model_columns
# Output: justice_dfs, justice_splits
# ============================================================================


# Justice reference case settling
reference_case <- c(
  petitionerGroup = "16",
  respondentGroup = "16",
  caseOriginGroup = "1",
  caseSourceGroup = "2",
  certReason = "12",
  lcDispositionDirection = "1",
  issueArea = "1"
)

for (v in names(reference_case)) {
  scotus_clean[[v]] <- relevel(
    factor(scotus_clean[[v]]),
    ref = reference_case[[v]]
  )
}

# Create a separate dataframe for each justice
justice_dfs <- split(scotus_clean, scotus_clean$justice, drop = TRUE)

# Remove the justice ID from the dataframe
justice_dfs <- lapply(justice_dfs, function(justice_df) {
  justice_df[
    ,
    !names(justice_df) %in% c("justice"),
    drop = FALSE
  ]
})



# Ensure the random assignment is reproducible
# set.seed(1)

# justice_splits <- setNames(
#   lapply(names(justice_dfs), function(justice_id) {
#     d <- justice_dfs[[justice_id]]
#     n <- nrow(d)
#     d <- d[sample.int(n), , drop = FALSE]

#     n_train <- floor(0.6 * n)
#     n_validation <- floor(0.2 * n)

#     list(
#       # Data up until the training boundary -> training data
#       train = d[seq_len(n_train), , drop = FALSE],
#       validation = d[
#         # Data from there up until the validation boundary -> validation data
#         seq.int(n_train + 1L, n_train + n_validation),
#         ,
#         drop = FALSE
#       ],
#       test = d[
#         # Data from there until the end of the dataframe -> testing data
#         seq.int(n_train + n_validation + 1L, n),
#         ,
#         drop = FALSE
#       ]
#     )
#   }),
#   nm = names(justice_dfs)
# )