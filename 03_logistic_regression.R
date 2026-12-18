# ============================================================================
# 03_logistic_regression.R | Generalized logistic regression baseline model
# Author: Karsten Assoua
# Updated: 11/30/2026
# Input: justice_splits and model_columns
# Output: justice_lgrg, logistic_diagnostics
# ============================================================================

# Original glm
justice_lgrgs <- lapply(justice_dfs, function(d) {
  glm(
    direction ~ .,
    data = d[, unique(c("direction", model_columns)), drop = FALSE],
    family = binomial()
  )
})


# Original glm
# justice_lgrg <- lapply(justice_splits, function(justice_split) {
#   glm(
#     direction ~ .,
#     data = justice_split$train[, model_columns, drop = FALSE],
#     family = binomial(),
#   )
# })


# Bias-reduced
# justice_br_lgrg <- lapply(justice_splits, function(justice_split) {
#   glm(
#     direction ~ .,
#     data = justice_split$train[, model_columns, drop = FALSE],
#     family = binomial(),
#     method = brglm2::brglmFit
#   )
# })
