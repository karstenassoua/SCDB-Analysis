# plot_tree_splits.R
# Graph the number of justices whose depth-4 trees split on each predictor value.

local({
  output <- "output/final/tree_interpretation"
  splits <- read.csv(file.path(output, "split_frequencies.csv"))
  categories <- splits[splits$level == "category" & splits$total_splits > 0, ]

  # Label the Katz court groups using the SCDB codebook.
  courts <- setNames(c(paste(c("First", "Second", "Third", "Fourth", "Fifth", "Sixth",
    "Seventh", "Eighth", "Ninth", "Tenth", "Eleventh"), "Circuit"), "D.C. Circuit",
    "Specialized federal courts", "Military courts", "Tax and bankruptcy courts",
    "Other historical/territorial courts"), paste("Katz court group", c(1:14, 22, 99)))

  i <- categories$category %in% names(courts)
  categories$category[i] <- unname(courts[categories$category[i]])

  # Shorter party names make the graphs easier to read.
  short_names <- c(
    " and incarcerated people" = "",
    "Workers, job applicants, benefit claimants and unions" = "Workers, claimants and unions",
    "Courts, unspecified government actors and interstate entities" = "Courts and other government actors",
    "Religious, nonprofit, public interest and political parties" = "Religious, nonprofit and political parties"
  )

  for (label in names(short_names)) {
    categories$category <- sub(label, short_names[[label]], categories$category, fixed = TRUE)
  }

  categories$label <- paste(categories$feature, categories$category, sep = ": ")

  draw <- function(min_justices, filename) {
    d <- categories[categories$justices_using >= min_justices, ]
    d <- d[order(-d$justices_using, -d$total_splits), ]

    y <- rev(seq_len(nrow(d)))
    cap <- 40
    ticks <- seq(0, cap, 5)

    png(file.path(output, filename), width = 10, height = 2.8 + .30 * nrow(d),
        units = "in", res = 210, pointsize = 13, bg = "white")
    par(mar = c(3.2, 0, 1.5, 1.6), oma = c(2.8, 0, 3.2, 0),
        xaxs = "i", yaxs = "i", family = "sans")

    # Size the left margin to fit the longest label.
    margin <- par("mai")
    margin[2] <- max(strwidth(d$label, units = "inches", cex = .85)) + .45
    par(mai = margin)
    plot(NA, xlim = c(0, cap + 2), ylim = c(.4, nrow(d) + .6),
         axes = FALSE, xlab = "", ylab = "")
    shaded <- y[seq_along(y) %% 2 == 1]
    rect(grconvertX(.015, "ndc", "user"), shaded - .44,
         grconvertX(.985, "ndc", "user"), shaded + .44, col = "#F1F4F5", border = NA, xpd = NA)

    abline(v = ticks, col = "#DCE2E7")
    rect(0, y - .31, d$justices_using, y + .31, col = "#3F897D", border = NA)
    text(d$justices_using, y, d$justices_using, pos = 4, offset = .3, cex = .9)
    axis(2, at = y, labels = d$label, las = 2, tick = FALSE, cex.axis = .85)
    axis(1, at = ticks, labels = ticks, cex.axis = .83)

    mtext("Number of justices (of 40)", side = 1, at = cap / 2, line = 2.1, cex = .85)
    mtext("Depth-4 Decision Tree Predictor Splits", side = 3, outer = TRUE, line = 1.5, font = 2, cex = 1.5)
    mtext(paste(nrow(d), "predictor values used by at least", min_justices,
                if (min_justices == 1) "justice" else "justices"), side = 3, outer = TRUE, line = .25, cex = .95)
    mtext("party20 + Katz, Bommarito II, Blackman circuits",
          side = 1, outer = TRUE, line = .9, cex = .75)
    dev.off()
  }

  # Full graph and the abridged version with at least four justices.
  draw(1, "tree_category_split_frequencies.png")
  draw(4, "tree_category_split_frequencies_abridged.png")
})
