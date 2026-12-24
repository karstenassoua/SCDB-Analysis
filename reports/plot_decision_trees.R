# plot_decision_trees.R
# Custom horizontal node-to-leaf tree rendering for the report, with color-coding and leaf vote-proportion bars

local({
  output <- "output/final/tree_interpretation"
  saved <- readRDS("output/final/models/model_objects.rds")
  splits <- read.csv(file.path(output, "primary_splits_by_justice.csv"))
  frequencies <- read.csv(file.path(output, "split_frequencies.csv"))

  metrics <- read.csv("output/final/tables/model_metrics_by_justice.csv")
  metrics <- metrics[metrics$model == "Decision tree" & metrics$partition == "test", ]

  frame <- function(id) saved[[id]]$tree$model$frame

  # Justice names based on their SCDB IDs.
  justice_names <- setNames(c("Black", "Reed", "Frankfurter", "Douglas", "Murphy", "R. Jackson",
    "Rutledge", "Burton", "Vinson", "Clark", "Minton", "Warren", "Harlan II", "Brennan",
    "Whittaker", "Stewart", "White", "Goldberg", "Fortas", "Marshall", "Burger", "Blackmun",
    "Powell", "Rehnquist", "Stevens", "O'Connor", "Scalia", "Kennedy", "Souter", "Thomas",
    "Ginsburg", "Breyer", "Roberts", "Alito", "Sotomayor", "Kagan", "Gorsuch", "Kavanaugh",
    "Barrett", "K. B. Jackson"), c(78:82, 84:118))

  # Shorten the predictor labels to fit inside the nodes.
  parties <- c("Federal government", "Federal agency", "State/local government", "Court/government actor",
    "Education", "Foreign/international", "Criminal defendant", "Worker/union", "Military/veteran",
    "Immigration", "Identity/civil rights", "Health/benefits", "Indigenous/tribal",
    "Religious / nonprofit / political", "Finance/insolvency", "Business", "Individual", "Historical slavery", "Property")

  courts <- setNames(c(paste(c("First", "Second", "Third", "Fourth", "Fifth", "Sixth", "Seventh", "Eighth",
    "Ninth", "Tenth", "Eleventh"), "Circuit"), "D.C. Circuit", "Specialized federal courts", "Military courts",
    "Tax/bankruptcy courts", "Other historical/territorial courts"), as.character(c(1:14, 22, 99)))

  prefix <- c(issueArea = "Issue", lcDispositionDirection = "Lower ruling", certReason = "Cert reason",
              caseOriginGroup = "Origin", caseSourceGroup = "Source", petitionerGroup = "Petitioner",
              respondentGroup = "Respondent")

  question <- function(r) {
    label <- r$value_label
    if (r$feature %in% c("petitionerGroup", "respondentGroup")) label <- parties[as.integer(r$value)]
    if (r$feature %in% c("caseOriginGroup", "caseSourceGroup")) label <- courts[as.character(r$value)]
    if (r$feature == "lcDispositionDirection") label <- "Liberal"
    paste0(prefix[r$feature], ":\n", paste(strwrap(label, width = 20), collapse = "\n"))
  }

  # Keep node dimensions fixed so bigger trees do not have smaller text.
  node_width <- 1.65
  node_height <- .66
  column_gap <- 1
  leaf_gap <- .91

  dimensions <- function(id) {
    f <- frame(id)
    depth <- max(floor(log2(as.integer(rownames(f)))))
    c(width = max(5.7, .7 + node_width + depth * (node_width + column_gap)),
      height = max(3.1, 1.75 + leaf_gap * sum(f$var == "<leaf>")))
  }

  colors <- colorRampPalette(c("#E4A697", "#FAFAFA", "#A8C8EF"))(101)
  fmt_n <- function(n) format(n, big.mark = ",", scientific = FALSE, trim = TRUE)

  draw <- function(id) {
    f <- frame(id)
    nodes <- as.integer(rownames(f))
    keys <- as.character(nodes)
    depth <- floor(log2(nodes))
    leaves <- f$var == "<leaf>"
    nleaf <- sum(leaves)

    d <- splits[as.character(splits$justice_id) == id, ]
    max_depth <- max(depth)
    root_n <- f$n[nodes == 1]
    natural <- dimensions(id)
    canvas <- dev.size("in")
    left <- (canvas[1] - (node_width + max_depth * (node_width + column_gap))) / 2
    bottom <- (canvas[2] - natural["height"]) / 2

    # Put the leaves in separate rows at the far right of the tree.
    x <- setNames(left + node_width/2 + depth * (node_width + column_gap), keys)
    x[leaves] <- left + node_width/2 + max_depth * (node_width + column_gap)
    y <- setNames(rep(NA_real_, length(nodes)), keys)
    y[leaves] <- bottom + .75 + rev(seq_len(nleaf) - 1) * leaf_gap + node_height/2

    # Center each parent between its two children.
    for (i in order(depth, decreasing = TRUE)) {
      if (!leaves[i]) {
        children <- as.character(c(2L * nodes[i], 2L * nodes[i] + 1L))
        y[i] <- mean(y[children])
      }
    }

    top <- bottom + natural["height"]
    par(mar = rep(0, 4), oma = rep(0, 4), family = "sans", xaxs = "i", yaxs = "i")
    plot.new()
    plot.window(xlim = c(0, canvas[1]), ylim = c(0, canvas[2]))
    text(canvas[1]/2, top - .28, paste("Justice", justice_names[id]), font = 2, cex = 1.55)

    # Include the tree size and held-out accuracy/log loss above the diagram.
    test <- metrics[as.character(metrics$justice_id) == id, ]
    description <- sprintf("%d %s · depth %d · %s fitting votes",
      sum(!leaves), if (sum(!leaves) == 1) "split" else "splits", max_depth, fmt_n(root_n))
    performance <- sprintf("Test accuracy: %.1f%% · Test log loss: %.3f",
                           100 * test$accuracy, test$log_loss)
    eyebrow <- paste(description, performance, sep = " · ")
    if (strwidth(eyebrow, units = "inches", cex = .9) > natural["width"] - .4) {
      text(canvas[1]/2, top - .59, description, cex = .9, col = "#43566B")
      text(canvas[1]/2, top - .81, performance, cex = .9, col = "#43566B")
    } else {
      text(canvas[1]/2, top - .59, eyebrow, cex = .9, col = "#43566B")
    }

    # The thicker the branch, the more votes pass through it.
    for (i in seq_len(nrow(d))) {
      r <- d[i, ]
      parent <- as.character(r$node)

      for (match_value in c(TRUE, FALSE)) {
        child <- as.character(if (match_value) r$yes_node else r$no_node)
        n <- if (match_value) r$yes_n else r$no_n

        x0 <- x[parent] + node_width/2
        x1 <- x[child] - node_width/2
        elbow <- x0 + column_gap/2
        lines(c(x0, elbow, elbow, x1), c(y[parent], y[parent], y[child], y[child]),
              col = "#718096", lwd = .65 + 4 * n/root_n)

        tag <- if (r$feature == "lcDispositionDirection") {
          if (match_value) "Liberal" else "Conservative"
        } else if (match_value) "Yes" else "No"
        text(elbow, y[child] + .11, tag, cex = .69, col = "#34465A")
      }
    }

    # Draw each decision node or leaf over its connecting lines.
    for (i in seq_along(nodes)) {
      xx <- x[i]
      yy <- y[i]
      p <- f$yval2[i, 5]
      xl <- xx - node_width/2
      xr <- xx + node_width/2
      yb <- yy - node_height/2
      yt <- yy + node_height/2

      fill <- if (leaves[i]) colors[round(100 * p) + 1] else "#F0F3F7"
      rect(xl, yb, xr, yt, col = fill, border = "#9BAABD", lwd = .9)

      if (leaves[i]) {
        text(xx, yy + .11, sprintf("%.1f%% liberal", 100 * p), cex = .97, font = 2, col = "#172B40")
        text(xx, yy - .065, paste("n =", fmt_n(f$n[i])), cex = .78, col = "#43566B")

        # Show the proportion of conservative and liberal votes in the leaf.
        a <- xl + .12
        b <- xr - .12
        split <- a + (b - a) * (1 - p)
        rect(a, yb + .08, split, yb + .15, col = "#B45342", border = NA)
        rect(split, yb + .08, b, yb + .15, col = "#2563EB", border = NA)
      } else {
        r <- d[d$node == nodes[i], ]
        label <- question(r)
        lines_label <- strsplit(label, "\n")[[1]]
        text_cex <- min(.86, 2.5 / length(lines_label),
          (node_width - .16) / max(strwidth(lines_label, units = "inches")))
        text(xx, yy + .075, label, cex = text_cex, col = "#172B40")
        text(xx, yb + .095, paste("n =", fmt_n(f$n[i])), cex = .73, col = "#43566B")
      }
    }

    if (nleaf == 1) {
      text(canvas[1]/2, top - 1.15, "No split retained by validation-selected pruning", cex = .8)
    }
  }

  # The first page of the PDF summarizes which predictors are used.
  draw_summary <- function() {
    f <- frequencies[frequencies$level == "feature", ]
    f <- f[order(f$justices_using, f$total_splits), ]

    par(mfrow = c(1, 1), mar = c(5, 10, 2, 2), oma = c(3, 1, 3, 1))
    b <- barplot(f$justices_using, names.arg = f$feature, horiz = TRUE, las = 1, col = "#3F897D", border = NA,
      xlim = c(0, 45), main = "Justice-level prevalence", xlab = "Justices using this feature (of 40)")
    text(f$justices_using, b, labels = f$justices_using, pos = 4, cex = .95)
    mtext("What the final trees split on", outer = TRUE, side = 3, font = 2, line = 1, cex = 1.7)
    mtext(sprintf("Party20 + Katz circuits | 40 trees | %d retained splits | %d trees with splits", nrow(splits), sum(splits$node == 1)),
          outer = TRUE, side = 1, line = 2, cex = .95)
    par(mfrow = c(1, 1))
  }

  # Ghostscript combines the differently sized PDF pages.
  # If it is unavailable, use a single canvas size for all pages.
  final <- file.path(output, "depth4_decision_trees.pdf")
  gs <- Sys.which("gs")

  if (nzchar(gs)) {
    temp <- tempfile("tree_pages_")
    dir.create(temp)
    pages <- file.path(temp, sprintf("%02d.pdf", seq_len(length(saved) + 1)))
    pdf(pages[1], width = 9.5, height = 5.6)
    draw_summary()
    dev.off()

    for (i in seq_along(saved)) {
      id <- names(saved)[i]
      dim <- dimensions(id)
      pdf(pages[i + 1], width = dim["width"], height = dim["height"], pointsize = 12)
      draw(id)
      dev.off()
    }

    combined <- file.path(temp, "combined.pdf")

    status <- system2(gs, c("-q", "-dBATCH", "-dNOPAUSE", "-sDEVICE=pdfwrite",
      "-dAutoRotatePages=/None", paste0("-sOutputFile=", shQuote(combined)), shQuote(pages)), env = paste0("XDG_CACHE_HOME=", shQuote(temp)))

    if (status != 0 || !file.exists(combined)) {
      stop("Could not combine decision-tree PDF pages")
    }
    file.copy(combined, final, overwrite = TRUE)
    unlink(temp, recursive = TRUE)
  } else {
    sizes <- sapply(names(saved), dimensions)
    pdf(final, width = max(15, sizes["width", ]), height = max(8, sizes["height", ]))
    draw_summary()
    for (id in names(saved)) draw(id)
    dev.off()
  }

  # Save individual examples used in the paper.
  examples <- c("81" = "WODouglas", "90" = "EWarren", "91" = "JHarlan2", "108" = "CThomas", "118" = "KBJackson")
  for (id in names(examples)) {
    dim <- dimensions(id)
    png(file.path(output, paste0("tree_example_", examples[id], ".png")), width = dim["width"], height = dim["height"],
        units = "in", res = 210, pointsize = 12, bg = "white")
    draw(id)
    dev.off()
  }

  message("Adaptive tree diagrams saved in ", output)
})
