# ============================================================================
# 00_setup.R | Import raw data and mappings
# Author: Karsten Assoua
# Updated: 11/30/2026
# Input: jcentered_docket.csv
# Output: scotus_raw, predictor_columns, model_columns, party grouping helpers
# ============================================================================
# Read README.md for more details
# Working directory should be SCDB-Analysis

# Install generalized linear modeling packages
# install.packages(glmnet) if needed
library(glmnet)
library(ggplot2)
options(scipen=999) 

# Define columns of independent variables
predictor_columns <- c(
  "petitionerGroup", "respondentGroup", "caseOriginGroup", "caseSourceGroup",
  "certReason", "lcDispositionDirection", "issueArea"
)

# Plus dependent variable; direction 
model_columns <- c("direction", predictor_columns)

# Create raw file from imported SCDB
scotus_raw <- read.csv("jcentered_docket.csv", check.names = FALSE)

# Add party and case groupings
source("groupings.R")
scotus_raw <- add_party_groups(scotus_raw)
scotus_raw <- add_case_groups(scotus_raw)