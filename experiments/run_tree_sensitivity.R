# run_tree_sensitivity.R
# DISTINCT from tree plotting.  how changing each tree hyperparameter affects performance.
# Keep the other hyperparameters and the data partitions fixed.

local({
  output_dir <- "output/experiments/tree_sensitivity"
  # Do not overwrite the previous experiment.
  stopifnot(!file.exists(output_dir))

  for (file in c("groupings.R", "R/00_prepare_data.R", "R/01_fit_models.R")) {
    source(file, local = TRUE)
  }

  prepared <- prepare_data("jcentered_docket.csv", court_scheme = "katz_circuit",
                           split_manifest = read.csv("split_assignments.csv"))

  # Original rpart settings and the values to test.
  defaults <- c(maxdepth = 30, minsplit = 20, minbucket = 7)
  grids <- list(maxdepth = c(1, 2, 4, 8, 15, 30),
                minsplit = c(10, 20, 40, 80, 160),
                minbucket = c(1, 3, 7, 15, 30, 50),
                cp = c(0, .0001, .001, .003, .01, .02, .05, .1))

  evaluate <- function(set) {
    train <- set$partition == "train"
    validation <- set$partition == "validation"
    x <- data.frame(set$x, check.names = FALSE)

    train_x <- x[train, , drop = FALSE]
    validation_x <- x[validation, , drop = FALSE]
    train_y <- set$y[train]
    validation_y <- set$y[validation]

    train_frame <- data.frame(direction = factor(train_y, levels = 0:1),
                              train_x, check.names = FALSE)

    grow <- function(params) {
      rpart::rpart(direction ~ ., data = train_frame, method = "class",
        model = FALSE, x = FALSE, y = FALSE,
        control = rpart::rpart.control(cp = 0, maxdepth = params["maxdepth"],
          minsplit = params["minsplit"], minbucket = params["minbucket"], xval = 0))
    }

    # Prune the tree and measure its performance on each partition.
    score <- function(tree, parameter, value, cp) {
      tree <- rpart::prune(tree, cp = cp)
      train_prob <- predict(tree, train_x, type = "prob")[, "1"]
      validation_prob <- predict(tree, validation_x, type = "prob")[, "1"]

      data.frame(
        justice_id = set$justice_id, justice_name = set$justice_name,
        parameter, value, cp,
        train_rows = sum(train), validation_rows = sum(validation),
        train_accuracy = mean((train_prob >= .5) == train_y),
        validation_accuracy = mean((validation_prob >= .5) == validation_y),
        validation_log_loss = log_loss(validation_y, validation_prob),
        validation_brier = mean((validation_prob - validation_y)^2),
        splits = sum(tree$frame$var != "<leaf>"),
        actual_depth = max(floor(log2(as.numeric(rownames(tree$frame)))))
      )
    }

    # Use the original depth-30 tree to select CP for the growth experiments
    base <- grow(defaults)
    original_cp <- select_tree_cp(base, validation_x, validation_y)
    result <- list(score(base, "reference", NA_real_, original_cp))

    # Change one growth parameter at a time.
    for (param in names(defaults)) {
      for (value in grids[[param]]) {
        params <- defaults
        params[param] <- value
        tree <- if (value == defaults[param]) base else grow(params)
        result[[length(result) + 1L]] <- score(tree, param, value, original_cp)
      }
    }

    # CP can be varied by pruning the original tree again
    for (cp in grids$cp) {
      result[[length(result) + 1L]] <- score(base, "cp", cp, cp)
    }

    do.call(rbind, result)
  }

  metrics <- do.call(rbind, lapply(prepared$justice_sets, function(set) {
    message("Sensitivity: ", set$justice_name)
    evaluate(set)
  }))

  # Average the results across justices for each hyperparameter value
  summarize <- function(d) {
    data.frame(
      parameter = d$parameter[1], value = d$value[1], justices = nrow(d),
      mean_train_accuracy = mean(d$train_accuracy),
      mean_validation_accuracy = mean(d$validation_accuracy),
      weighted_validation_accuracy = weighted.mean(d$validation_accuracy, d$validation_rows),
      mean_validation_log_loss = mean(d$validation_log_loss),
      weighted_validation_log_loss = weighted.mean(d$validation_log_loss, d$validation_rows),
      mean_validation_brier = mean(d$validation_brier),
      mean_splits = mean(d$splits), mean_actual_depth = mean(d$actual_depth)
    )
  }

  summary <- do.call(rbind, lapply(split(metrics, paste(metrics$parameter, metrics$value)), summarize))
  summary <- summary[order(match(summary$parameter, c("reference", names(grids))), summary$value), ]

  dir.create(output_dir, recursive = TRUE)
  write.csv(summary, file.path(output_dir, "tree_sensitivity_summary.csv"), row.names = FALSE)
  write.csv(metrics, file.path(output_dir, "tree_sensitivity_by_justice.csv"), row.names = FALSE)

  # Plot accuracy and log loss for each of the four parameters
  titles <- c(maxdepth = "Maximum depth", minsplit = "Minimum split size",
              minbucket = "Minimum leaf size", cp = "Cost-complexity parameter")
  base_score <- subset(summary, parameter == "reference")

  plot_grid <- function(accuracy = TRUE) {
    filename <- if (accuracy) "tree_accuracy_sensitivity.png" else "tree_log_loss_sensitivity.png"
    png(file.path(output_dir, filename), width = 1600, height = 1260, res = 145, bg = "white")
    on.exit(dev.off())
    par(mfrow = c(2, 2), mar = c(4.2, 4.4, 3.1, 1.2), oma = c(3.1, 0, 2.4, 0))

    for (param in names(grids)) {
      d <- subset(summary, parameter == param)
      x <- seq_len(nrow(d))
      labels <- format(d$value, scientific = FALSE, trim = TRUE)

      if (accuracy) {
        ylim <- range(c(summary$mean_train_accuracy, summary$mean_validation_accuracy)) * 100
        plot(x, 100 * d$mean_train_accuracy, type = "n", xaxt = "n", ylim = ylim,
             main = titles[param], xlab = param, ylab = "Mean accuracy (%)")
        abline(h = 100 * base_score$mean_validation_accuracy, lty = 3, col = "#75899b")
        lines(x, 100 * d$mean_train_accuracy, type = "b", pch = 16, col = "#9A5B26", lwd = 2)
        lines(x, 100 * d$mean_validation_accuracy, type = "b", pch = 16, col = "#235EAC", lwd = 2)
      } else {
        ylim <- range(c(d$mean_validation_log_loss, base_score$mean_validation_log_loss))
        plot(x, d$mean_validation_log_loss, type = "b", pch = 16, xaxt = "n", ylim = ylim,
             col = "#235EAC", lwd = 2, main = titles[param], xlab = param, ylab = "Mean validation log loss")
        abline(h = base_score$mean_validation_log_loss, lty = 3, col = "#75899b")
      }
      axis(1, at = x, labels = labels, cex.axis = .83)
    }
    mtext(if (accuracy) "Decision-tree accuracy sensitivity" else "Decision-tree log-loss sensitivity",
          outer = TRUE, side = 3, font = 2, cex = 1.35, line = .4)
    mtext(if (accuracy) "Orange: training  |  Blue: validation  |  Dotted: original validation accuracy"
          else "Blue: validation  |  Dotted: original validation log loss  |  Panel-specific y scales",
          outer = TRUE, side = 1, line = 1.55, cex = .82)
  }

  plot_grid(TRUE)
  plot_grid(FALSE)
  message("Tree sensitivity results saved to ", output_dir)
  print(summary[, c("parameter", "value", "mean_train_accuracy", "mean_validation_accuracy",
                   "mean_validation_log_loss", "mean_splits")], row.names = FALSE)
})
