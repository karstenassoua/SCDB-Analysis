# plot_coefficient_effects.R
# Show how predictor values change the estimated probability of a liberal vote.

output_dir <- "output/reports/coefficients"
effects <- read.csv(file.path(output_dir, "effects_by_justice.csv"))

# SCDB name to initials and surname
justice_names <- c(HLBlack = "H.L. Black", SFReed = "S.F. Reed",
  FFrankfurter = "F. Frankfurter", WODouglas = "W.O. Douglas",
  FMurphy = "F. Murphy", RHJackson = "R.H. Jackson", WBRutledge = "W.B. Rutledge",
  HHBurton = "H.H. Burton", FMVinson = "F.M. Vinson", TCClark = "T.C. Clark",
  SMinton = "S. Minton", EWarren = "E. Warren", JHarlan2 = "J. Harlan II",
  WJBrennan = "W.J. Brennan", CEWhittaker = "C.E. Whittaker", PStewart = "P. Stewart",
  BRWhite = "B.R. White", AJGoldberg = "A.J. Goldberg", AFortas = "A. Fortas",
  TMarshall = "T. Marshall", WEBurger = "W.E. Burger", HABlackmun = "H.A. Blackmun",
  LFPowell = "L.F. Powell", WHRehnquist = "W.H. Rehnquist", JPStevens = "J.P. Stevens",
  SDOConnor = "S.D. O'Connor", AScalia = "A. Scalia", AMKennedy = "A.M. Kennedy",
  DHSouter = "D.H. Souter", CThomas = "C. Thomas", RBGinsburg = "R.B. Ginsburg",
  SGBreyer = "S.G. Breyer", JGRoberts = "J.G. Roberts", SAAlito = "S.A. Alito",
  SSotomayor = "S. Sotomayor", EKagan = "E. Kagan", NMGorsuch = "N.M. Gorsuch",
  BMKavanaugh = "B.M. Kavanaugh", ACBarrett = "A.C. Barrett", KBJackson = "K.B. Jackson")

# Names of the seven predictors
features <- c(issueArea = "Issue area", petitionerGroup = "Petitioner",
  respondentGroup = "Respondent", caseOriginGroup = "Case origin",
  caseSourceGroup = "Case source", certReason = "Certiorari reason",
  lcDispositionDirection = "Lower-court direction")

# Court labels (Katz circuits)
courts <- setNames(c(paste(c("First", "Second", "Third", "Fourth", "Fifth", "Sixth",
  "Seventh", "Eighth", "Ninth", "Tenth", "Eleventh"), "Circuit"), "D.C. Circuit",
  "Katz court group 13", "Katz court group 14", "Katz court group 22",
  "Katz court group 99"), c(as.character(1:14), "22", "99"))

# Party labels (Party20)
parties <- setNames(c("Federal agencies", "State and local government", "Courts/other government",
  "Education institutions/students", "Foreign/international parties", "Criminal defendants",
  "Workers and unions", "Military/veterans", "Immigration/citizenship",
  "Identity/civil rights", "Health/disability/benefits", "Indigenous/tribal parties",
  "Religious/nonprofit/political", "Finance/insolvency", "Business/commercial",
  "Individuals", "Property as a party"), as.character(c(2:17, 19)))

# Certiorari reasons
cert <- setNames(c("Federal court conflict", "Federal conflict + question",
  "Putative conflict", "Federal-state conflict", "State court conflict",
  "Federal/state uncertainty", "Important question", "Question presented",
  "No reason given", "Other reason"), c("2", "3", "4", "5", "6", "7-9", "10", "11", "12", "13"))

# Apply the short labels to the saved effects table.
effects$label <- effects$value_label
i <- effects$feature %in% c("caseOriginGroup", "caseSourceGroup")
effects$label[i] <- unname(courts[as.character(effects$value[i])])

i <- effects$feature %in% c("petitionerGroup", "respondentGroup")
effects$label[i] <- unname(parties[as.character(effects$value[i])])

i <- effects$feature == "certReason"
effects$label[i] <- unname(cert[as.character(effects$value[i])])
effects$label[effects$feature == "lcDispositionDirection"] <- "Liberal lower-court ruling"
effects$justice_label <- unname(justice_names[effects$justice_name])

# Check that every predictor value and justice has a label.
stopifnot(!anyNA(effects$label), !anyNA(effects$justice_label))

# Format effects in percentage points for the figures.
effect_label <- function(v) {
  ifelse(abs(v) < .05 & v != 0,
    paste0(ifelse(v > 0, "+", "-"), "<0.1%"),
    sprintf("%+.1f%%", v))
}

# Red = conservative shift, blue = liberal shift.
palette <- colorRampPalette(c("#B45342", "#FFFFFF", "#2563EB"))(131)
cap <- 65

# Manually render heatmaps for a cleaner look than the default ggplot2 style
heatmap <- function(feature, model = "LASSO") {
  d <- effects[effects$feature == feature, ]
  justices <- rev(unique(d$justice_label))
  labels <- unique(d$label[order(as.integer(sub("-.*", "", d$value)))])

  v <- matrix(NA_real_, nrow = length(justices), ncol = length(labels))
  marked <- matrix(FALSE, nrow = length(justices), ncol = length(labels))
  i <- cbind(match(d$justice_label, justices), match(d$label, labels))
  v[i] <- if (model == "LASSO") d$lasso_change_pp else d$logistic_change_pp
  if (model == "Logistic") marked[i] <- d$logistic_significant_BH

  reference <- unique(d$reference_label)
  if (feature %in% c("caseOriginGroup", "caseSourceGroup")) {
    reference <- "State/unmapped courts (Katz group 0)"
  }

  layout(matrix(c(1, 2), nrow = 1), widths = c(12, 1))
  par(mar = c(11, 8, 4.5, .25), xaxs = "i", yaxs = "i", family = "sans")
  xlim <- if (length(labels) == 1) c(-1.5, 3.5) else c(.5, length(labels) + .5)
  plot(NA, xlim = xlim, ylim = c(.5, length(justices) + .5),
       axes = FALSE, xlab = "", ylab = "")
  title(paste(model, "-", features[[feature]], "effects"), line = 2.1, cex.main = 1.5)
  mtext(paste("Predicted liberal-vote probability change vs.", reference), side = 3, line = .7)

  # Grey marks unsupported comparisons; white marks effects close to zero.
  for (j in seq_along(labels)) {
    for (k in seq_along(justices)) {
      change <- v[k, j]
      fill <- "#D1D5DB"
      if (is.finite(change)) {
        index <- cap + 1
        if (abs(change) >= .05) {
          index <- index + sign(change) * max(1, round(min(cap, abs(change))))
        }
        fill <- palette[index]
      }

      rect(j - .5, k - .5, j + .5, k + .5, col = fill, border = "grey90")
      if (is.finite(change) && abs(change) >= .05) {
        label <- effect_label(change)
        if (isTRUE(marked[k, j])) label <- paste0(label, "*")
        text(j, k, label, cex = .72, col = ifelse(abs(change) > 44, "white", "black"))
      }
    }
  }

  axis(1, at = seq_along(labels), labels = labels, las = 2, tick = FALSE, cex.axis = .84)
  axis(2, at = seq_along(justices), labels = justices, las = 2, tick = FALSE, cex.axis = .85,
       pos = if (length(labels) == 1) .5 else NA)

  foot <- "White: |change| < 0.05 pp; grey: unsupported/unestimable. Signed % values are percentage-point changes."
  if (model == "Logistic") foot <- paste(foot, "* BH-adjusted p < .05; colors capped at 65 pp.")
  mtext("Effects are averaged over each justice's training and validation case mix.", side = 1, line = 8.9, cex = .79)
  mtext(foot, side = 1, line = 9.8, cex = .79)

  # Color scale shared by the heatmaps.
  par(mar = c(11, .7, 4.5, 3.2))
  plot(NA, xlim = c(0, 1), ylim = c(-cap, cap), axes = FALSE, xlab = "", ylab = "")
  for (j in seq_along(palette)) rect(0, j - cap - 1.5, .5, j - cap - .5,
    col = palette[j], border = NA)
  axis(4, at = c(-65, -30, 0, 30, 65), las = 2, cex.axis = .78)
  mtext("pp", side = 3, line = .2)
}

# Generate the issue-area heatmaps and all seven feature heatmaps
for (model in c("LASSO", "Logistic")) {
  png(file.path(output_dir, paste0(tolower(model), "_issue_effects.png")),
      width = 13.5, height = 12, units = "in", res = 190, bg = "white")
  heatmap("issueArea", model)
  dev.off()
}

pdf(file.path(output_dir, "lasso_feature_heatmaps.pdf"), width = 14, height = 12,
    family = "Helvetica", onefile = TRUE)
for (feature in names(features)) heatmap(feature)
dev.off()

# Individual justice plots: the line connects each probability change to zero.
justice_effects <- function(justice, min_effect = 0) {
  d <- effects[effects$justice_name == justice & effects$lasso_nonzero, ]
  if (min_effect > 0) {
    # For the main paper, omit sparse categories and small effects.
    d <- d[!d$sparse_or_one_direction & is.finite(d$lasso_change_pp) &
           abs(d$lasso_change_pp) >= min_effect, ]
  }

  d
}

justice_plot <- function(justice, min_effect = 0, main_title = NULL) {
  d <- justice_effects(justice, min_effect)
  n <- nrow(d)
  if (is.null(main_title)) main_title <- justice_names[[justice]]
  d <- d[order(d$lasso_change_pp), ]

  if (n == 0) {
    par(mar = c(4, 2, 4, 2), family = "sans")
    plot.new()
    title(main_title, cex.main = 1.8)
    if (min_effect > 0) {
      text(.5, .6, paste("No eligible effects of at least", min_effect, "percentage points"), cex = 1.2)
    } else {
      text(.5, .6, "No nonzero LASSO predictor coefficients", cex = 1.4)
      text(.5, .52, "The selected model is intercept-only.", cex = 1.1)
    }
    return(invisible(NULL))
  }

  labels <- paste0(features[d$feature], ": ", d$label)
  y <- seq_len(nrow(d))

  # Use the same scale so the justices can be compared.
  par(mar = c(6.2, 22, 4.1, 2.5), family = "sans", xaxs = "i", yaxs = "i")
  plot(NA, xlim = c(-72, 72), ylim = c(.5, length(y) + .5), axes = FALSE,
       xlab = "", ylab = "")
  grid_x <- seq(-60, 60, 10)
  abline(v = grid_x, col = "#E3E5E7")
  abline(v = 0, lty = 2, col = "#64748B", lwd = 1.4)

  col <- ifelse(d$lasso_change_pp < 0, "#B45342", "#2563EB")
  segments(0, y, d$lasso_change_pp, y, col = col, lwd = 1.5)
  points(d$lasso_change_pp, y, col = col, pch = ifelse(d$sparse_or_one_direction, 1, 16), cex = .9)
  text(d$lasso_change_pp, y, effect_label(d$lasso_change_pp),
       pos = ifelse(d$lasso_change_pp < 0, 2, 4), cex = .78, offset = .35)
  axis(1, at = seq(-60, 60, 20), labels = sprintf("%+d%%", seq(-60, 60, 20)), cex.axis = .9)
  axis(2, at = y, labels = labels, las = 2, tick = FALSE, cex.axis = .80)

  title(main_title, line = 2, cex.main = 1.5)
  if (min_effect > 0) {
    noun <- if (n == 1) "effect" else "effects"
    subtitle <- paste0(n, " estimated probability ", noun, " of at least ", min_effect, " pp in magnitude")
  } else {
    subtitle <- paste(n, "retained LASSO predictor coefficients")
  }
  mtext(subtitle, side = 3, line = .6, cex = .9)
  mtext("Change in predicted liberal-vote probability (percentage points)", side = 1, line = 2.1, cex = .89)

  note <- if (min_effect > 0) "Excludes sparse or single-outcome categories/references; lines are not confidence intervals."
          else "Hollow dot: sparse or single-outcome category/reference; lines are effects, not confidence intervals."
  mtext(note, side = 1, line = 3.8, cex = .71)
  mtext("Each contrast changes one category from its reference, averaging over the training and validation set cases",
        side = 1, line = 4.9, cex = .68)
}

# All 40 individual plots for the appendix.
pdf(file.path(output_dir, "lasso_justice_effects.pdf"), width = 12, height = 14,
    family = "Helvetica", onefile = TRUE)
for (justice in unique(effects$justice_name)) justice_plot(justice)
dev.off()

# Individual examples for the paper (effects of at least 10 percentage points).
examples <- c(CThomas = "Clarence Thomas", AFortas = "Abe Fortas",
              TMarshall = "Thurgood Marshall", SAAlito = "Samuel Alito",
              WODouglas = "William O. Douglas", KBJackson = "Ketanji Brown Jackson")
min_effect <- 10

for (justice in names(examples)) {
  n <- nrow(justice_effects(justice, min_effect))
  png(file.path(output_dir, paste0("lasso_example_", justice, ".png")),
      width = 12, height = max(3.7, 2.7 + .45 * n), units = "in", res = 190, bg = "white")
  justice_plot(justice, min_effect, main_title = examples[[justice]])
  dev.off()
}

# Overview of the largest effects across all justices
strong <- effects[effects$lasso_nonzero & !effects$sparse_or_one_direction &
                    is.finite(effects$lasso_change_pp) & abs(effects$lasso_change_pp) >= min_effect, ]
# The descriptive names for Katz's non-circuit groups follow the SCDB codebook.
court_names <- c("13" = "Specialized federal courts", "14" = "Military courts",
                 "22" = "Tax and bankruptcy courts", "99" = "Other historical/territorial courts")
i <- strong$feature %in% c("caseOriginGroup", "caseSourceGroup") & strong$value %in% names(court_names)
strong$label[i] <- unname(court_names[strong$value[i]])

# Count the justices with liberal and conservative shifts for each category.
overview <- data.frame()

for (term in unique(strong$term)) {
  d <- strong[strong$term == term, ]
  biggest <- which.max(abs(d$lasso_change_pp))
  row <- data.frame(
    feature = d$feature[1], value_label = d$label[1],
    label = paste0(features[d$feature[1]], ": ", d$label[1]),
    increase = sum(d$lasso_change_pp > 0),
    decrease = sum(d$lasso_change_pp < 0),
    median_abs = median(abs(d$lasso_change_pp)),
    largest = paste(effect_label(d$lasso_change_pp[biggest]), d$justice_label[biggest])
  )
  overview <- rbind(overview, row)
}

if (nrow(overview) == 0) stop("No eligible effects for overview")
overview$total <- overview$increase + overview$decrease
overview <- overview[order(-overview$total, -overview$median_abs), ]

# The abridged graph only includes categories with at least four justices.
plot_overview <- function(d, abridged = FALSE) {
  family <- c(lcDispositionDirection = "Lower-court direction", issueArea = "Issue areas",
              petitionerGroup = "Parties", respondentGroup = "Parties",
              caseOriginGroup = "Case origin", caseSourceGroup = "Case source",
              certReason = "Certiorari reasons")

  if (abridged) {
    d <- d[d$total >= 4, ]
    groups <- factor(unname(family[d$feature]), levels = unique(unname(family)))
    d <- d[order(groups, -d$total, -d$median_abs), ]
    groups <- unname(family[d$feature])

    # Keep petitioner and respondent labels distinct in the parties section.
    d$label <- ifelse(d$feature %in% c("petitionerGroup", "respondentGroup"), d$label, d$value_label)
    rows <- seq_len(nrow(d)) + match(groups, unique(groups))
    headers <- max(rows) + 2 - rows[!duplicated(groups)]
    header_labels <- unique(groups)
  } else {
    rows <- seq_len(nrow(d))
  }

  if (nrow(d) == 0) return(invisible(NULL))
  row_count <- max(rows)
  y <- row_count + 1 - rows
  filename <- if (abridged) "lasso_effects_overview_abridged.png" else "lasso_effects_overview.png"

  png(file.path(output_dir, filename), width = if (abridged) 12.5 else 15,
      height = if (abridged) 2.8 + .31 * row_count else 2.8 + .29 * row_count,
      units = "in", res = 210, pointsize = if (abridged) 14 else 12, bg = "white")
  par(mar = c(3.2, 0, 1.5, 1), oma = c(3.0, 0, 3.2, 0),
      family = "sans", xaxs = "i", yaxs = "i")

  # Set the left margin based on the longest label.
  label_cex <- if (abridged) .9 else .84
  margin <- par("mai")
  label_width <- max(strwidth(d$label, units = "inches", cex = label_cex))
  if (abridged) label_width <- max(label_width, strwidth(header_labels, units = "inches", cex = .9, font = 2))
  margin[2] <- label_width + if (abridged) .55 else .35
  par(mai = margin)

  plot(NA, xlim = if (abridged) c(-31, 65) else c(-28, 62), ylim = c(.3, row_count + .7), axes = FALSE, xlab = "", ylab = "")
  abline(h = y, col = "grey95")
  abline(v = seq(-25, 25, 5), col = "grey90")
  if (abridged) {
    text(-31, headers, header_labels, pos = 2, cex = .87, font = 2, xpd = NA)
  }

  # Bars show the number of justices in each direction.
  rect(-d$decrease, y - .3, 0, y + .3, col = "#B45342", border = NA)
  rect(0, y - .3, d$increase, y + .3, col = "#2563EB", border = NA)
  abline(v = 0, col = "#64748B", lwd = 1.2)
  i <- d$decrease > 0
  text(-d$decrease[i], y[i], d$decrease[i], pos = 2, cex = .83, offset = .3)
  i <- d$increase > 0
  text(d$increase[i], y[i], d$increase[i], pos = 4, cex = .83, offset = .3)

  # Include the median and largest effect for each predictor value.
  median_x <- 35
  largest_x <- if (abridged) 53 else 50
  text(median_x, y, sprintf("%.1f", d$median_abs), cex = .86)
  text(largest_x, y, d$largest, cex = .86)
  axis(2, at = y, labels = d$label, las = 2, tick = FALSE, cex.axis = label_cex)
  axis(1, at = seq(-25, 25, 5), labels = abs(seq(-25, 25, 5)), cex.axis = .84)

  mtext("Number of justices with a probability change of at least 10 pp", side = 1,
        at = 0, line = 2.1, cex = .85)
  mtext("Conservative shift", side = 3, at = -13, line = .4, col = "#B45342", cex = .88)
  mtext("Liberal shift", side = 3, at = 13, line = .4, col = "#2563EB", cex = .88)
  mtext("Median |effect| (pp)", side = 3, at = median_x, line = .4, cex = if (abridged) .77 else .82)
  mtext(if (abridged) "Largest effect" else "Largest eligible effect", side = 3, at = largest_x, line = .4, cex = .82)
  mtext("LASSO: largest effects across the 40 justices", side = 3, outer = TRUE, line = 1.5, font = 2, cex = 1.5)
  subtitle <- if (abridged) paste(nrow(d), "predictor values with eligible effects in at least four justices")
              else paste(nrow(d), "predictor values; ranked by number of justices with eligible effects")
  mtext(subtitle, side = 3, outer = TRUE, line = .25, cex = .88)
  mtext("Median absolute and largest effects refer only to retained contrasts of at least 10 pp in magnitude.", side = 1, outer = TRUE, line = .35, cex = .75)
  mtext("Excludes sparse/single-outcome categories or references.", side = 1, outer = TRUE, line = 1.45, cex = .75)
  dev.off()
}

plot_overview(overview)
plot_overview(overview, abridged = TRUE)

message("Coefficient figures saved in ", output_dir)
