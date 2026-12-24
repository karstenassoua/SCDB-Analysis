# 01_fit_models.R
# Fit and evaluate the four models separately for each justice.
# Combined legacy 01_logistic_regression.R and 02_lasso_regression.R

# Avoid taking the log of 0 when calculating log loss
clip_probability <- function(p) {
  pmin(pmax(as.numeric(p), 1e-15), 1 - 1e-15)
}

# Binary cross-entropy formula for our predicted liberal vote probabilities
log_loss <- function(y, p) {
  p <- clip_probability(p)
  mean(-(y * log(p) + (1 - y) * log1p(-p)))
}

# Calculate the three evaluation metrics for a single justice and partition: accuracy, log loss, Brier
metric_row <- function(set, model, probabilities, status = "ok",
                       selected_value = NA_real_, partition = "test") {
  # Get the actual votes from the partition we are evaluating
  index <- set$partition == partition
  y <- set$y[index]
  p <- clip_probability(probabilities)

  # Predict liberal if the probability is at least 0.5
  data.frame(
    justice_id = set$justice_id,
    justice_name = set$justice_name,
    model = model,
    partition = partition,
    rows = length(y),
    accuracy = mean((p >= 0.5) == y),
    log_loss = log_loss(y, p),
    brier_score = mean((p - y)^2),
    selected_value = selected_value,
    status = status,
    row.names = NULL
  )
}

fit_logistic <- function(x, y, newx) {
  # If a predictor value never occurs, we can't estimate a coeff anyways so leave those out of the fit
  active <- colSums(x != 0) > 0

  # Add the intercept to the training and prediction matrices
  design <- cbind("(Intercept)" = 1, x[, active, drop = FALSE])
  new_design <- cbind("(Intercept)" = 1, newx)

  # Save convergence/separation warnings (primarily for early logistic reg models)
  warnings <- character()
  fit <- withCallingHandlers(
    glm.fit(x = design, y = y, family = binomial()),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  # Put the estimated coefficients back into a vector of all possible predictors
  coefficients <- setNames(numeric(ncol(new_design)), colnames(new_design))
  coefficients[c(TRUE, active)] <- fit$coefficients

  # Send singular coefficients to 0 as well
  coefficients[!is.finite(coefficients)] <- 0

  # Use the sigmoid to get the probability of a liberal vote
  list(
    fit = fit,
    coefficients = coefficients,
    probability = plogis(drop(new_design %*% coefficients)),
    warnings = warnings
  )
}

# Evaluate logistic reg and record whether it converged
logistic_metric <- function(set, result, partition) {
  # Keep the results from nonconverged models, but mark them as such.
  metric_row(
    set, "Logistic regression", result$probability,
    status = if (isTRUE(result$fit$converged)) "ok" else "did not converge",
    partition = partition
  )
}

# Choose the pruning CP by validation log loss
select_tree_cp <- function(tree, validation_frame, y_validation) {
  # Get the possible CP values from the fully grown tree
  candidates <- unique(tree$cptable[, "CP"])

  # Prune the tree with each CP and compare its validation loss
  candidate_losses <- vapply(candidates, function(cp) {
    candidate <- rpart::prune(tree, cp = cp)
    probability <- predict(candidate, validation_frame, type = "prob")[, "1"]
    log_loss(y_validation, probability)
  }, numeric(1))

  candidates[which.min(candidate_losses)]
}

# Tune on the training and validation sets, then refit on both.
fit_one_justice <- function(set, tree_maxdepth = 30L) {
  # Get the indices for this justice's train, validation and test votes
  train <- set$partition == "train"
  validation <- set$partition == "validation"
  development <- train | validation
  test <- set$partition == "test"

  # Predictor matrices for the different partitions
  x_train <- set$x[train, , drop = FALSE]
  x_validation <- set$x[validation, , drop = FALSE]
  x_development <- set$x[development, , drop = FALSE]
  x_test <- set$x[test, , drop = FALSE]

  # Actual vote directions for fitting and validation
  y_train <- set$y[train]
  y_validation <- set$y[validation]
  y_development <- set$y[development]

  # Both liberal and conservative votes must be present for the model to fit.
  if (length(unique(y_train)) < 2L || length(unique(y_development)) < 2L) {
    stop("Training data does not contain both vote directions.")
  }

  # Keep the evaluation results separate from the fitted models
  metrics <- list()
  models <- list()

  # Historical majority-vote baseline
  # Use the proportion of historical liberal votes as the predicted probability

  baseline_probability <- mean(y_development)

  # Use training votes for validation, then training + validation votes for testing
  metrics$baseline <- rbind(
    metric_row(
      set, "Historical-rate baseline", rep(mean(y_train), sum(validation)),
      partition = "validation"
    ),
    metric_row(set, "Historical-rate baseline", rep(baseline_probability, sum(test)))
  )
  models$baseline_probability <- baseline_probability

  # Ordinary logistic regression
  # Fit once for validation and again on the combined development set for testing
  logistic_validation <- fit_logistic(x_train, y_train, x_validation)
  logistic_result <- fit_logistic(x_development, y_development, x_test)

  metrics$logistic <- rbind(
    logistic_metric(set, logistic_validation, "validation"),
    logistic_metric(set, logistic_result, "test")
  )

  # Save the coefficients and convergence status 
  models$logistic <- list(
    coefficients = logistic_result$coefficients,
    converged = isTRUE(logistic_result$fit$converged)
  )

  # LASSO logistic regression
  # Choose the lambda with the lowest validation log loss.
  path <- glmnet::glmnet(x_train, y_train, family = "binomial",
                         alpha = 1, standardize = TRUE)

  # Predict on the validation set for every lambda generated by glmnet
  validation_probability <- predict(path, newx = x_validation, type = "response")
  validation_losses <- apply(validation_probability, 2, function(p) {
    log_loss(y_validation, p)
  })

  # Find the lambda that performed best on validation
  best_index <- which.min(validation_losses)
  best_lambda <- path$lambda[best_index]

  # Refit using the selected lambda before evaluating the test set
  lasso <- glmnet::glmnet(x_development, y_development, family = "binomial",
                         alpha = 1, lambda = best_lambda, standardize = TRUE)

  # Use the final LASSO model to make predictions on the test set
  probability <- drop(predict(lasso, newx = x_test, type = "response", s = best_lambda))

  metrics$lasso <- rbind(
    metric_row(set, "LASSO regression", validation_probability[, best_index],
      selected_value = best_lambda, partition = "validation"),
    metric_row(set, "LASSO regression", probability, selected_value = best_lambda)
  )

  # Save the final coefficients and lambda for each justice
  models$lasso <- list(
    coefficients = as.matrix(stats::coef(lasso, s = best_lambda)),
    lambda = best_lambda
  )

  # Decision trees
  # Convert the encoded matrices to data frames for rpart
  train_frame <- data.frame(
    direction = factor(y_train, levels = c(0, 1)),
    x_train,
    check.names = FALSE
  )
  validation_frame <- data.frame(x_validation, check.names = FALSE)
  development_frame <- data.frame(
    direction = factor(y_development, levels = c(0, 1)),
    x_development,
    check.names = FALSE
  )
  test_frame <- data.frame(x_test, check.names = FALSE)

  # Grow the tree without CP pruning initially, using our fixed size constraints
  grow_tree <- function(data) {
    rpart::rpart(
      direction ~ ., data = data, method = "class",
      model = FALSE, x = FALSE, y = FALSE,
      control = rpart::rpart.control(
        cp = 0, minsplit = 20, minbucket = 7,
        maxdepth = tree_maxdepth, xval = 0
      )
    )
  }

  # Choose the pruning CP on the validation set
  full_train <- grow_tree(train_frame)
  best_cp <- select_tree_cp(full_train, validation_frame, y_validation)
  validation_probability <- predict(
    rpart::prune(full_train, cp = best_cp), validation_frame, type = "prob"
  )[, "1"]

  # Refit the tree and prune it with the selected CP.
  full_development <- grow_tree(development_frame)
  tree <- rpart::prune(full_development, cp = best_cp)
  probability <- predict(tree, test_frame, type = "prob")[, "1"]

  # Keep the saved tree from carrying the whole fitting environment with it
  environment(tree$terms) <- baseenv()

  metrics$tree <- rbind(
    metric_row(set, "Decision tree", validation_probability,
      selected_value = best_cp, partition = "validation"),
    metric_row(set, "Decision tree", probability, selected_value = best_cp)
  )

  # Save the pruned tree and its selected CP
  models$tree <- list(model = tree, cp = best_cp)

  list(metrics = do.call(rbind, metrics), models = models)
}

# Fit all models
fit_all_models <- function(prepared, seed = 1420, tree_maxdepth = 30L) {
  set.seed(seed)

  # Repeat the entire fitting process for every justice
  fitted <- lapply(prepared$justice_sets, function(set) {
    message("Fitting justice ", set$justice_id, " (", set$justice_name, ")")
    fit_one_justice(set, tree_maxdepth = tree_maxdepth)
  })

  # Combine the individual results into one evaluation table
  metrics <- do.call(rbind, lapply(fitted, `[[`, "metrics"))
  models <- lapply(fitted, `[[`, "models")

  # Sort the results by partition, model and justice ID
  model_order <- c(
    "Historical-rate baseline", "Logistic regression",
    "LASSO regression", "Decision tree"
  )

  metrics$model <- factor(metrics$model, levels = model_order)
  metrics <- metrics[order(metrics$partition, metrics$model, as.integer(metrics$justice_id)), ]
  metrics$model <- as.character(metrics$model)
  rownames(metrics) <- NULL

  list(metrics = metrics, models = models)
}
