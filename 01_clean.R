# ============================================================================
# 01_clean.R | Filter and encode the case data
# Author: Karsten Assoua
# Updated: 11/28/2026
# Input: scotus_raw and setup objects from 00_setup.R
# Output: scotus_clean
# ============================================================================

# Removes all columns other than our predictors (except for justice, we will need that later)
scotus_clean <- scotus_raw[
  ,
  c("justice", model_columns),
  drop = FALSE
]

# Removes all rows with an NA value
scotus_clean <- na.omit(scotus_clean)

# Removes all rows with unidentifiable petitioner/respondent or lower court disposition
scotus_clean <- scotus_clean[
  as.character(scotus_clean$lcDispositionDirection) != "3" &
    as.character(scotus_clean$petitionerGroup) != "21" &
    as.character(scotus_clean$respondentGroup) != "21",
  ,
  drop = FALSE
]

# Merge lower court uncertainty certReasons
scotus_clean$certReason <- as.character(scotus_clean$certReason)
scotus_clean$certReason[
  scotus_clean$certReason %in% c("7", "8", "9")
] <- "7-9"

# Cast our target "direction" variable to 0s and 1s
scotus_clean$direction <- as.integer(scotus_clean$direction) - 1L

# Encode every selected predictor as a category, NOT a continuous variable
scotus_clean[predictor_columns] <- lapply(
  scotus_clean[predictor_columns], factor
)
