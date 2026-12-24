# 00_prepare_data.R
# Adapted from legacy 00_clean.R.
# Clean the SCDB data, apply the groupings and prepare each justice's data for fitting.
read_cohort <- function(input_file) {
  raw <- read.csv(input_file, check.names = FALSE)
  raw <- add_party_groups(add_case_groups(raw))

  raw$dateDecision <- as.Date(raw$dateDecision, format = "%m/%d/%Y")
  raw$certReason <- as.character(raw$certReason)
  raw$certReason[raw$certReason %in% c("7", "8", "9")] <- "7-9"

  # Use the same observations for every grouping experiment.
  required <- c(
    "caseId", "dateDecision", "justice", "justiceName", "direction",
    "petitionerGroup", "respondentGroup", "caseOriginGroup",
    "caseSourceGroup", "certReason", "lcDispositionDirection", "issueArea"
  )

  # Exclude incomplete cases, unclear lower-court directions and unidentified parties.
  eligible <- complete.cases(raw[, required]) &
    as.character(raw$lcDispositionDirection) != "3" &
    as.character(raw$petitionerGroup) != "20" &
    as.character(raw$respondentGroup) != "20"

  keep <- c(
    required, "voteId", "docketId", "petitioner", "respondent",
    "caseOrigin", "caseSource", "caseOriginState", "caseSourceState"
  )
  data <- raw[eligible, keep, drop = FALSE]

  # Every retained vote needs its own ID for the partition lookup.
  if (anyNA(data$voteId) || anyDuplicated(data$voteId)) {
    stop("voteId must uniquely identify each retained observation.")
  }

  # Encode conservative votes as 0 and liberal votes as 1.
  if (!all(data$direction %in% c(1, 2))) {
    stop("direction must contain only SCDB codes 1 and 2 after cleaning.")
  }

  data$direction <- as.integer(data$direction) - 1L
  data <- data[order(data$justice, data$dateDecision, data$caseId), ]
  rownames(data) <- NULL

  list(data = data, rows_raw = nrow(raw))
}

# Swap in the Katz classifications when testing alternative groupings.
apply_grouping_specification <- function(data, party_scheme, court_scheme) {
  if (party_scheme == "katz_party") {
    data$petitionerGroup <- group_codes(data$petitioner, katz_party_groups, fallback = "0")
    data$respondentGroup <- group_codes(data$respondent, katz_party_groups, fallback = "0")
  } else if (party_scheme != "party20") {
    # Reject an unsupported party classification.
    stop("Unknown party scheme: ", party_scheme)
  }

  if (court_scheme == "katz_circuit") {
    data$caseOriginGroup <- group_codes(data$caseOrigin, katz_court_groups, fallback = "0")
    data$caseSourceGroup <- group_codes(data$caseSource, katz_court_groups, fallback = "0")
  } else if (court_scheme != "court4") {
    # Reject an unsupported court classification.
    stop("Unknown court scheme: ", court_scheme)
  }

  predictors <- c(
    "petitionerGroup", "respondentGroup", "caseOriginGroup", "caseSourceGroup",
    "certReason", "lcDispositionDirection", "issueArea"
  )

  # An alternative grouping should not change the set of observations.
  if (anyNA(data[, predictors])) {
    stop("An alternative grouping introduced missing predictors.")
  }

  # Factorize the seven predictors before dummy coding.
  data[predictors] <- lapply(data[predictors], function(x) {
    factor(as.character(x))
  })

  list(data = data, predictors = predictors)
}

prepare_data <- function(input_file, party_scheme = "party20",
                         court_scheme = "court4",
                         split_manifest = read.csv("split_assignments.csv")) {
  cohort <- read_cohort(input_file)
  data <- cohort$data

  # Match each cleaned vote to its saved partition using its unique ID
  if (anyDuplicated(split_manifest$voteId) ||
      !setequal(data$voteId, split_manifest$voteId)) {
    stop("The split manifest does not match the cleaned observation set.")
  }

  match_row <- match(data$voteId, split_manifest$voteId)

  # Check that the matched vote IDs identify the same cases/justices/outcomes
  stopifnot(
    as.character(data$caseId) == as.character(split_manifest$caseId[match_row]),
    as.character(data$justice) == as.character(split_manifest$justice[match_row]),
    data$direction == split_manifest$direction[match_row]
  )
  data$partition <- split_manifest$partition[match_row]

  encoded <- apply_grouping_specification(data, party_scheme, court_scheme)
  data <- encoded$data
  predictors <- encoded$predictors

  # Each justice gets a separate chronologically ordered dataset.
  justice_data <- split(data, as.character(data$justice), drop = TRUE)
  justice_data <- justice_data[order(as.integer(names(justice_data)))]

  justice_sets <- lapply(justice_data, function(d) {
    # Every justice needs observations in all three partitions.
    if (!all(c("train", "validation", "test") %in% d$partition)) {
      stop("Empty frozen partition for justice ", d$justice[1], ".")
    }

    # The first level of each factor is the reference category.
    x <- model.matrix(reformulate(predictors), data = d)[, -1, drop = FALSE]
    colnames(x) <- make.names(colnames(x), unique = TRUE)

    list(
      justice_id = as.character(d$justice[1]),
      justice_name = as.character(d$justiceName[1]),
      dates = d$dateDecision,
      vote_ids = d$voteId,
      y = d$direction,
      x = x,
      partition = d$partition
    )
  })

  # Record how many votes and which dates are in each partition.
  split_summary <- do.call(rbind, lapply(justice_sets, function(s) {
    data.frame(
      justice_id = s$justice_id,
      justice_name = s$justice_name,
      train_rows = sum(s$partition == "train"),
      validation_rows = sum(s$partition == "validation"),
      test_rows = sum(s$partition == "test"),
      train_start = min(s$dates[s$partition == "train"]),
      train_end = max(s$dates[s$partition == "train"]),
      validation_end = max(s$dates[s$partition == "validation"]),
      test_end = max(s$dates[s$partition == "test"]),
      row.names = NULL
    )
  }))

  list(
    justice_sets = justice_sets,
    split_summary = split_summary,
    split_manifest = split_manifest,
    predictors = predictors,
    rows_raw = cohort$rows_raw,
    rows_clean = nrow(data),
    party_scheme = party_scheme,
    court_scheme = court_scheme
  )
}
