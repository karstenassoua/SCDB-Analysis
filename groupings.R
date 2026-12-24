# groupings.R | SCDB party and case grouping and lookup
# Original Party20 and Court4 classifications: Karsten Assoua
# Katz court and party mappings: credited to their authors below
# Updated: 11/30/2026
# Input: original SCDB party/case codes
# Includes original classification lookups and the Katz mappings.
# We do not run this script directly.
# This is a helper script loaded by run_analysis.R and run_grouping_experiments.R.
# Its functions add_party_groups and add_case_groups() will add a column for a case's petitionerGroup, respondentGroup, caseSource and caseOrigin groups when run.

# Alpha: 45 hand-picked groups cover all 311 party codes from SCDB 2023 Release 01.
# Beta: 20 party groups and 4 court groups.
# Unidentifiable parties (group 20) are excluded during data cleaning.
# Source codebook: https://scdb.la.psu.edu/?jet_download=c62e856b5d1a3f63ae5352ce4e9cec59d61c9d9c

party_group_codes <- list(
  "Federal government and legislature" = c(14L, 22L, 23L, 27L),
  "Federal agencies" = c(
    1L, 301L:308L, 310L:364L, 366L:374L, 376L:422L
  ),
  "State and local government" = c(3L, 4L, 5L, 7L, 17L, 18L, 28L),
  "Courts, unspecified government actors and interstate entities" = c(
    6L, 12L, 15L, 16L, 19L, 20L, 375L
  ),
  "Education authorities and institutions and students" = c(2L, 21L, 26L, 224L, 232L, 239L),
  "Foreign and international parties" = c(24L, 159L, 600L),
  "Criminal defendants and incarcerated people" = c(
    100L, 110L, 126L, 136L, 213L, 215L, 217L
  ),
  "Workers, job applicants, benefit claimants and unions" = c(
    8L, 9L, 10L, 11L, 13L, 145L, 146L, 154L, 182L, 183L,
    230L, 247L, 248L, 249L, 260L
  ),
  "Military personnel, conscripts and veterans" = c(142L, 186L, 250L),
  "Immigration and citizenship parties" = c(106L),
  "Identity and civil rights parties" = c(155L, 162L, 179L, 222L, 223L),
  "Health, disability and public benefit claimants" = c(
    140L, 164L, 169L, 180L, 199L, 204L, 212L, 229L
  ),
  "Indigenous people and tribal entities" = c(170L),
  "Religious, nonprofit, public interest and political parties" = c(
    130L, 131L, 149L, 150L, 192L, 201L, 207L, 211L, 218L, 251L
  ),
  "Financiers and parties in debt or insolvency" = c(
    113L, 114L, 119L, 135L, 138L, 163L, 171L, 173L, 196L, 197L, 237L, 258L
  ),
  "Business and commercial parties" = c(
    101L, 103L:105L, 107L:109L, 112L, 115L:118L, 120L:125L,
    128L, 132L:134L, 139L, 141L, 143L, 144L, 147L, 148L,
    151L, 152L, 156L:158L, 160L, 161L, 165L, 167L, 176L:178L,
    181L, 184L, 185L, 187L, 189L:191L, 194L, 195L, 198L,
    203L, 205L, 206L, 209L, 219L:221L, 225L, 226L, 228L,
    231L, 233L:235L, 238L, 241L:246L, 252L, 255L, 259L
  ),
  "Just People" = c(
    25L, 102L, 111L, 129L, 137L, 153L, 166L, 168L, 172L, 174L,
    175L, 188L, 193L, 200L, 202L, 208L, 214L, 216L, 227L, 236L,
    240L, 253L, 254L
  ),
  "Historical slavery parties" = c(256L, 257L),
  "Property as a party" = c(127L, 210L),
  "Unidentifiable parties" = c(501L)
)

case_court_group_codes <- list(
  "U.S. district courts" = c(
    41L:134L, 150L:153L, 155L, 160L, 162L:187L
  ),
  "U.S. regional courts of appeals" = 21L:32L,
  "Specialized federal courts" = c(1L:10L, 14L, 18L, 20L, 601L),
  "State courts" = c(15:17L, 300:302L)
)

# Giving a numerical party group key to each party group
party_group_key <- data.frame(
  group_id = seq_along(party_group_codes),
  group_name = names(party_group_codes),
  stringsAsFactors = FALSE
)

# Creating a new lookup table mapping party keys to party group keys
party_lookup <- data.frame(
  code = unlist(party_group_codes, use.names = FALSE),
  group = rep(names(party_group_codes), lengths(party_group_codes)),
  group_id = rep(party_group_key$group_id, lengths(party_group_codes)),
  stringsAsFactors = FALSE
)

# Creating a function that adds the new party group keys to a row
add_party_groups <- function(data) {
  for (column in c("petitioner", "respondent")) {
    lookup_row <- match(data[[column]], party_lookup$code)
    group_code <- party_lookup$group_id[lookup_row]

    data[[paste0(column, "Group")]] <- factor(
      group_code, levels = party_group_key$group_id
    )
  }

  data
}

case_court_group_key <- data.frame(
  group_id = seq_along(case_court_group_codes),
  group_name = names(case_court_group_codes),
  stringsAsFactors = FALSE
)

case_court_lookup <- data.frame(
  code = unlist(case_court_group_codes, use.names = FALSE),
  group = rep(names(case_court_group_codes), lengths(case_court_group_codes)),
  group_id = rep(case_court_group_key$group_id, lengths(case_court_group_codes)),
  stringsAsFactors = FALSE
)

add_case_groups <- function(data) {
  columns <- c("caseOrigin", "caseSource")

  for (column in columns) {
    lookup_row <- match(as.character(data[[column]]), case_court_lookup$code)

    data[[paste0(column, "Group")]] <- factor(
      case_court_lookup$group_id[lookup_row],
      levels = case_court_group_key$group_id
    )
  }

  data
}

# Shared lookup for literature-derived numeric code mappings.
group_codes <- function(values, groups, fallback = "Unclassified") {
  codes <- unlist(groups, use.names = FALSE)
  labels <- rep(names(groups), lengths(groups))
  result <- labels[match(values, codes)]
  result[is.na(result)] <- fallback
  result
}

# Adapted from Katz, Bommarito & Blackman (2017), replication code:
# https://github.com/mjbommar/scotus-predict-v2/blob/master/src/legacy_model_data.py
# Original numeric group IDs preserved. The authors' map uses 16 nonzero IDs
# plus ID 0 for state courts and unmapped codes. New/unmapped SCDB codes use 0.
katz_court_groups <- list(
  "0" = c(19L, 300L:302L),
  "1" = c(21L, 78L, 80L, 91L, 112L, 113L, 416L, 418L, 424L, 431L),
  "2" = c(22L, 53L, 94L:97L, 124L, 173L, 406L, 426L, 435L),
  "3" = c(23L, 54L, 92L, 109L:111L, 125L, 171L, 172L, 176L, 177L,
          183L, 407L, 425L, 430L),
  "4" = c(24L, 79L, 98L:100L, 114L, 126L, 127L, 130L, 131L, 152L,
          155L, 160L, 174L, 179L, 180L, 417L, 427L, 432L, 436L, 437L),
  "5" = c(25L, 75L:77L, 84L, 85L, 119L:122L, 150L, 163L, 169L,
          178L, 187L, 415L, 421L, 434L),
  "6" = c(26L, 73L, 74L, 81L, 82L, 103L, 104L, 116L:118L, 168L,
          175L, 182L, 414L, 419L, 428L, 433L),
  "7" = c(27L, 65L:69L, 132L, 133L, 153L, 165L, 166L, 181L,
          410L, 411L, 438L),
  "8" = c(28L, 46L, 47L, 70L, 71L, 83L, 86L, 87L, 89L, 101L,
          115L, 167L, 170L, 186L, 404L, 412L, 420L, 422L, 441L),
  "9" = c(12L, 29L, 44L, 45L, 48L:51L, 62L:64L, 88L, 90L, 102L,
          108L, 128L, 129L, 151L, 184L, 405L, 423L, 429L, 443L),
  "10" = c(30L, 52L, 72L, 93L, 105L:107L, 123L, 134L, 413L, 439L, 442L),
  "11" = c(31L, 41L:43L, 56L:61L, 162L, 164L, 185L, 403L, 408L, 409L),
  "12" = c(32L, 55L, 440L),
  "13" = c(1L, 2L, 3L, 6L, 7L, 8L, 14L),
  "14" = c(4L, 5L),
  "22" = c(9L, 20L),
  "99" = c(10L, 13L, 15L, 16L, 17L, 18L, 400L:402L)
)

# Katz, Bommarito & Blackman (2017), party_map_data from the same replication
# code. Preserve the exact numeric IDs supplied in the original dictionary;
# their map_party function sends new/unmapped codes to 0.
katz_party_groups <- list(
  "0" = c(
    7L, 12L, 14L, 15L, 17L, 19L, 22L, 23L, 24L, 26L, 102L, 107L, 108L, 111L,
    112L, 114L, 127L, 129L, 130L, 131L, 135L, 136L, 138L, 140L, 142L, 146L,
    149L, 151L, 153L, 155L, 156L, 159L, 162L, 163L, 164L, 166L, 168L, 169L,
    172L, 173L, 174L, 175L, 176L, 177L, 179L, 180L, 186L, 188L, 195L, 196L,
    197L, 199L, 201L, 202L, 203L, 204L, 206L, 208L, 210L, 211L, 212L, 214L,
    216L, 221L, 222L, 224L, 225L, 226L, 227L, 229L, 230L, 232L, 236L, 237L,
    239L, 241L, 242L, 244L, 248L, 250L, 251L, 252L, 253L, 254L, 255L, 256L,
    257L, 501L, 600L
  ),
  "1" = c(
    101L, 103L, 104L, 105L, 109L, 113L, 115L, 116L, 117L, 118L, 119L, 120L,
    121L, 122L, 123L, 124L, 125L, 128L, 132L, 133L, 139L, 141L, 143L, 144L,
    147L, 148L, 152L, 157L, 158L, 160L, 161L, 165L, 167L, 171L, 178L, 181L,
    184L, 185L, 187L, 189L, 190L, 191L, 192L, 194L, 198L, 205L, 209L, 219L,
    220L, 228L, 231L, 233L, 234L, 235L, 238L, 243L, 245L, 246L, 259L
  ),
  "2" = c(1L, 27L, 258L, 301L:364L, 366L:417L),
  "3" = c(100L, 110L, 126L, 137L, 200L, 213L, 215L, 217L),
  "4" = c(3L, 5L, 18L, 21L),
  "5" = c(2L, 4L, 28L),
  "6" = c(170L),
  "8" = c(25L, 240L),
  "9" = c(106L, 193L),
  "11" = c(8L, 9L, 10L, 11L, 13L, 145L, 154L, 182L, 183L),
  "12" = c(247L, 249L),
  "13" = c(6L, 16L, 20L),
  "14" = c(134L, 150L, 207L, 218L, 223L)
)
