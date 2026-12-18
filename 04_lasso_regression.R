# ============================================================================
# 04_lasso_regression.R | Train, validate and refit justice-specific lasso
# Author: Karsten Assoua
# Updated: 2026-11-28
# Input: justice_splits and model_columns from 00-02
# Output: justice_lassos, justice_lasso_validation, justice_lasso_final,
#         lasso_diagnostics
# ============================================================================
# Three stages live here: fit training paths, choose lambda on validation,
# then refit on training + validation. This file does not evaluate the test set.
# Missing rows and random splitting belong only to 02_split.R.

# ---- 1. Convert selected factor predictors into matching matrix columns ------
# Factors become indicator columns. direction is the response and never enters
# x. Remove the formula intercept because glmnet estimates its own intercept.
# All partitions inherit the same fixed factor levels from data preparation.
make_lasso_matrix <- function(data) {
  model_data <- data[, model_columns, drop = FALSE]
  if (!all(complete.cases(model_data))) {
    stop("Missing model values reached lasso. Rerun 01_clean.R and 02_split.R.")
  }
  model.matrix(direction ~ ., data = model_data)[, -1, drop = FALSE]
}

# ---- 2. Fit a lasso path using each justice's training observations -----------
# alpha = 1 selects lasso. glmnet learns standardization from this fit's rows.
justice_lassos <- setNames(lapply(names(justice_splits), function(justice_id) {
  message("Fitting lasso path for justice ", justice_id)
  training <- justice_splits[[justice_id]]$train
  y <- training$direction
  if (!all(y %in% c(0L, 1L)) || length(unique(y)) != 2L) {
    stop("Training direction must contain both 0 and 1 for justice ", justice_id, ".")
  }
  x <- make_lasso_matrix(training)
  stopifnot(nrow(x) == length(y))
  model <- glmnet::glmnet(
    x = x, y = y, family = "binomial", alpha = 1, standardize = TRUE
  )
  if (model$jerr != 0L) {
    stop("Review the glmnet fitting warning for justice ", justice_id,
         " before selecting lambda. Status: ", model$jerr)
  }
  model
}), names(justice_splits))

# ---- 3. Choose lambda by validation log loss ---------------------------------
# Each prediction column corresponds to a lambda in the training path.
# Smaller log loss is better. Clipping prevents log(0) during this calculation.
# Validation chooses lambda only; it does not fit the training coefficients.
justice_lasso_validation <- setNames(
  lapply(names(justice_splits), function(justice_id) {
    message("Selecting lambda for justice ", justice_id)
    validation <- justice_splits[[justice_id]]$validation
    model <- justice_lassos[[justice_id]]
    x <- make_lasso_matrix(validation)
    y <- validation$direction
    if (!identical(colnames(x), rownames(model$beta))) {
      stop("Training/validation predictor columns differ for justice ", justice_id, ".")
    }
    probabilities <- predict(model, newx = x, type = "response")
    probabilities <- pmin(pmax(probabilities, 1e-15), 1 - 1e-15)
    log_loss <- colMeans(
      -(y * log(probabilities) + (1 - y) * log1p(-probabilities))
    )
    scores <- data.frame(lambda = model$lambda, log_loss = log_loss)
    list(
      best_lambda = scores$lambda[which.min(scores$log_loss)],
      scores = scores
    )
  }), names(justice_splits)
)

# ---- 4. Refit using training + validation at the selected penalty ------------
# Retain the original lambda path for stable path fitting, and store the
# selected lambda explicitly. Use s = best_lambda in coef() and predict().
justice_lasso_final <- setNames(
  lapply(names(justice_splits), function(justice_id) {
    message("Refitting selected lasso for justice ", justice_id)
    model_data <- rbind(
      justice_splits[[justice_id]]$train,
      justice_splits[[justice_id]]$validation
    )
    x <- make_lasso_matrix(model_data)
    best_lambda <- justice_lasso_validation[[justice_id]]$best_lambda
    model <- glmnet::glmnet(
      x = x, y = model_data$direction, family = "binomial", alpha = 1,
      lambda = justice_lassos[[justice_id]]$lambda, standardize = TRUE
    )
    if (model$jerr != 0L) {
      stop("Review the final glmnet fit for justice ", justice_id,
           ". Status: ", model$jerr)
    }
    list(model = model, best_lambda = best_lambda)
  }), names(justice_splits)
)

# ---- 5. Summarize selection without opening the final test set ---------------
lasso_diagnostics <- data.frame(
  justice = names(justice_lasso_final),
  training_rows = vapply(justice_splits, function(x) nrow(x$train), integer(1)),
  validation_rows = vapply(justice_splits, function(x) nrow(x$validation), integer(1)),
  best_lambda = vapply(justice_lasso_validation, function(x) x$best_lambda, numeric(1)),
  validation_log_loss = vapply(justice_lasso_validation, function(x) min(x$scores$log_loss), numeric(1)),
  final_fit_status = vapply(justice_lasso_final, function(x) x$model$jerr, integer(1))
)
print(lasso_diagnostics, row.names = FALSE)

# Inspect one justice after fitting:
#   result <- justice_lasso_final[["78"]]
#   coef(result$model, s = result$best_lambda)
#   plot(justice_lassos[["78"]], xvar = "lambda")
#   View(justice_lasso_validation[["78"]]$scores)
#
# Handoff: next implement final test predictions with make_lasso_matrix() and
# predict(result$model, newx = x_test, s = result$best_lambda, type = "response").
# Freeze model choices first. Compare against a baseline refit on the same
# training + validation rows. Report log loss, Brier score and calibration.
# No final-test metric has been calculated by this pipeline.
