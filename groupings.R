# ============================================================================
# groupings.R | SCDB party and case grouping and lookup
# Author: Karsten Assoua
# Updated: 11/30/2026
# Input: original SCDB party/case codes
# Output: party_group_key, party_lookup, add_party_groups(), case_group_key, case_lookup, add_case_groups()
# ============================================================================
# We do not run this script directly.
# This is a helper script run by 00_setup.R. 
# Its functions add_party_groups and add_case_groups() will add a column for a case's petitionerGroup, respondentGroup, caseSource and caseOrigin groups when run.

# Alpha: 45 hand-picked groups cover all 311 party codes from SCDB 2023 Release 01.
# Beta: Reduced to 21 groups to reduce separation/convergence issues.
# Gamma: Case Groups sent to 4 from 6. Removed unidentifiable and combined public and private education party groups. 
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
    group <- party_lookup$group[
      match(data[[column]], party_lookup$code)
    ]

    group_code <- party_group_key$group_id[
      match(group, party_group_key$group_name)
    ]

    data[[paste0(column, "Group")]] <- factor(
      group_code, levels = 1:45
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
  stopifnot(all(columns %in% names(data)))

  for (column in columns) {
    lookup_row <- match(as.character(data[[column]]), case_court_lookup$code)

    data[[paste0(column, "Group")]] <- factor(
      case_court_lookup$group_id[lookup_row],
      levels = case_court_group_key$group_id
    )
  }

  data
}
