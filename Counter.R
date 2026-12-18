fits <- justice_lgrgs
ids <- names(fits)
if (is.null(ids)) ids <- as.character(seq_along(fits))

rows <- list()
k <- 0L

for (i in seq_along(fits)) {
  fit <- fits[[i]]
  if (!isTRUE(fit$converged)) next
  
  sm <- coef(summary(fit))
  mm <- model.matrix(fit)
  term_index <- attr(mm, "assign")[match(rownames(sm), colnames(mm))]
  keep <- !is.na(term_index) & term_index > 0
  sm <- sm[keep, , drop = FALSE]
  term_index <- term_index[keep]
  terms <- attr(terms(fit), "term.labels")
  mf <- model.frame(fit)
  
  for (j in seq_len(nrow(sm))) {
    feature <- terms[term_index[j]]
    coef_name <- rownames(sm)[j]
    value <- "per one-unit increase"
    reference <- NA_character_
    change_pp <- NA_real_
    
    if (feature %in% names(fit$xlevels)) {
      lev <- fit$xlevels[[feature]]
      reference <- lev[1]
      value <- sub(paste0("^", feature), "", coef_name)
      
      if (value %in% lev[-1]) {
        nd0 <- nd1 <- mf
        nd0[[feature]] <- factor(reference, levels = lev)
        nd1[[feature]] <- factor(value, levels = lev)
        
        change_pp <- 100 * mean(
          predict(fit, newdata = nd1, type = "response") -
            predict(fit, newdata = nd0, type = "response")
        )
      }
    } else if (feature %in% names(mf) && is.numeric(mf[[feature]])) {
      x <- mf[[feature]]
      
      if (length(unique(x)) == 2) {
        vals <- sort(unique(x))
        reference <- as.character(vals[1])
        value <- paste(vals[2], "vs", vals[1])
        
        nd0 <- nd1 <- mf
        nd0[[feature]] <- vals[1]
        nd1[[feature]] <- vals[2]
        
        change_pp <- 100 * mean(
          predict(fit, newdata = nd1, type = "response") -
            predict(fit, newdata = nd0, type = "response")
        )
      } else {
        beta <- coef(fit)[coef_name]
        p_hat <- predict(fit, type = "response")
        change_pp <- 100 * mean(beta * p_hat * (1 - p_hat))
      }
    }
    
    k <- k + 1L
    rows[[k]] <- data.frame(
      justice_id = ids[i],
      feature = feature,
      feature_value = value,
      reference = reference,
      estimate_log_odds = sm[j, "Estimate"],
      std_error = sm[j, "Std. Error"],
      p = sm[j, "Pr(>|z|)"],
      change_pp = change_pp
    )
  }
}

coefficient_results <- do.call(rbind, rows)
coefficient_results$p_BH <- p.adjust(coefficient_results$p, method = "BH")
coefficient_results$significant <- coefficient_results$p_BH < 0.05

key <- with(
  coefficient_results,
  paste(feature, feature_value, ifelse(is.na(reference), "", reference), sep = "|")
)

top10 <- do.call(rbind, lapply(split(coefficient_results, key), function(x) {
  s <- x[x$significant & is.finite(x$change_pp), ]
  if (!nrow(s)) return(NULL)
  
  data.frame(
    feature = x$feature[1],
    feature_value = x$feature_value[1],
    reference = x$reference[1],
    models_tested = length(unique(x$justice_id)),
    models_significant = length(unique(s$justice_id)),
    share_significant = length(unique(s$justice_id)) /
      length(unique(x$justice_id)),
    median_change_pp = median(s$change_pp),
    min_change_pp = min(s$change_pp),
    max_change_pp = max(s$change_pp),
    justices = paste(unique(s$justice_id), collapse = ", ")
  )
}))

top10 <- head(
  top10[order(-top10$models_significant, -abs(top10$median_change_pp)), ],
  10
)

View(coefficient_results)
View(top10)

write.csv(coefficient_results, "coefficient_results_by_justice.csv", row.names = FALSE)
write.csv(top10, "top_10_significant_feature_values.csv", row.names = FALSE)