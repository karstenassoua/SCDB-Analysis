library(ggplot2)

contrasts <- data.frame(
  feature = c(
    "lcDispositionDirection",
    "issueArea", "issueArea", "issueArea", "issueArea",
    "issueArea", "issueArea", "respondentGroup",
    "respondentGroup", "issueArea"
  ),
  value = c("2", "12", "2", "8", "9", "10", "4", "1", "7", "3"),
  reference = c("1", "1", "1", "1", "1", "1", "1", "16", "16", "1"),
  label = c(
    "Liberal lower-court ruling vs conservative",
    "Federal Taxation vs Criminal Procedure",
    "Civil Rights vs Criminal Procedure",
    "Economic Activity vs Criminal Procedure",
    "Judicial Power vs Criminal Procedure",
    "Federalism vs Criminal Procedure",
    "Due Process vs Criminal Procedure",
    "Respondent group 1 vs 16",
    "Respondent group 7 vs 16",
    "First Amendment vs Criminal Procedure"
  ),
  stringsAsFactors = FALSE
)

effect_rows <- list()
k <- 0L

for (jid in names(justice_lgrgs)) {
  fit <- justice_lgrgs[[jid]]
  mf <- model.frame(fit)
  
  for (i in seq_len(nrow(contrasts))) {
    f <- contrasts$feature[i]
    value <- contrasts$value[i]
    reference <- contrasts$reference[i]
    
    change_pp <- NA_real_
    status <- if (isTRUE(fit$converged)) "Converged" else "Did not converge"
    
    if (f %in% names(mf) && is.factor(mf[[f]])) {
      observed <- as.character(mf[[f]])
      
      if (value %in% observed && reference %in% observed) {
        nd_value <- nd_reference <- mf
        lev <- levels(mf[[f]])
        nd_value[[f]] <- factor(value, levels = lev)
        nd_reference[[f]] <- factor(reference, levels = lev)
        
        p_value <- tryCatch(
          suppressWarnings(predict(fit, newdata = nd_value, type = "response")),
          error = function(e) rep(NA_real_, nrow(mf))
        )
        p_reference <- tryCatch(
          suppressWarnings(predict(fit, newdata = nd_reference, type = "response")),
          error = function(e) rep(NA_real_, nrow(mf))
        )
        
        if (all(is.finite(p_value)) && all(is.finite(p_reference))) {
          change_pp <- 100 * mean(p_value - p_reference)
        } else {
          status <- "Not estimable"
        }
      } else {
        status <- "Category absent"
      }
    } else {
      status <- "Feature unavailable"
    }
    
    k <- k + 1L
    effect_rows[[k]] <- data.frame(
      justice_id = jid,
      feature = f,
      value = value,
      reference = reference,
      contrast = contrasts$label[i],
      change_pp = change_pp,
      status = status
    )
  }
}

justice_effects <- do.call(rbind, effect_rows)

justice_effects$justice <- unname(
  justice_names[as.character(justice_effects$justice_id)]
)
justice_effects$justice[
  is.na(justice_effects$justice)
] <- justice_effects$justice_id[
  is.na(justice_effects$justice)
]

output_dir <- "justice_feature_effect_pngs"
dir.create(output_dir, showWarnings = FALSE)

for (i in seq_len(nrow(contrasts))) {
  d <- justice_effects[
    justice_effects$feature == contrasts$feature[i] &
      justice_effects$value == contrasts$value[i] &
      justice_effects$reference == contrasts$reference[i],
  ]
  
  d <- d[order(d$change_pp, na.last = TRUE), ]
  d$justice <- factor(d$justice, levels = d$justice)
  
  p <- ggplot(d, aes(x = change_pp, y = justice, color = status)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
    geom_point(size = 2.5, na.rm = TRUE) +
    scale_color_manual(values = c(
      "Converged" = "#2166AC",
      "Did not converge" = "grey65",
      "Not estimable" = "#B2182B",
      "Category absent" = "grey80",
      "Feature unavailable" = "grey80"
    )) +
    labs(
      title = contrasts$label[i],
      subtitle = "Average change in predicted liberal-vote probability",
      x = "Change in probability, percentage points",
      y = NULL,
      color = NULL
    ) +
    theme_minimal()
  
  file_name <- paste(
    contrasts$feature[i],
    contrasts$value[i],
    "vs",
    contrasts$reference[i],
    sep = "_"
  )
  
  ggsave(
    file.path(output_dir, paste0(file_name, ".png")),
    p,
    width = 11,
    height = 10,
    dpi = 300,
    bg = "white"
  )
}