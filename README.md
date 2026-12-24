# SCDB-Analysis

Welcome to my capstone project! This is a machine learning analysis of 40 Supreme Court Justices from 1946-present, including everyone from Hugo Black to Ketanji Brown Jackson.
I utilize structured Supreme Court Database data to train logistic regression, LASSO regression, and decision trees, comparing them to a majority-vote baseline.

## How to run me

Open `SCDB-Analysis.Rproj` or start R in the project root. Don't forget to install the required packages, which you should only need to do once:

```r
install.packages(c("glmnet", "rpart"))
source("run_analysis.R")
source("experiments/run_grouping_experiments.R")
source("experiments/run_tree_sensitivity.R")
source("reports/run_coefficient_analysis.R")
source("reports/run_tree_interpretation.R")
```

Saved results are already contained in this repository, but to reproduce them, **clone the repository and move** `output/` **out of the project root first.**

The input dataset is `jcentered_docket.csv`, the Washington University Supreme Court Database [modern justice-centered dataset organized by docket, 2026 Release 01](https://scdb.la.psu.edu/data/2026-release-01/). For reproduction, keep jcentered_docket.csv and the partitions codified in `split_assignments.csv`.

## Codebase

| File | Purpose |
|---|---|
| `groupings.R` | Original party20 and court4 classifications and Katz mappings |
| `R/00_prepare_data.R` | Clean votes, load fixed chronological partitions, and encode predictor variables |
| `R/01_fit_models.R` | Fit historical baseline, logistic regression, LASSO and decision trees |
| `R/02_make_outputs.R` | Create per-justice and aggregate evaluation tables; save final fitted models |
| `run_analysis.R` | Run the final analysis with the party20 + Katz et al.'s circuit grouping  |
| `experiments/run_grouping_experiments.R` | Run and compare all four party/court combinations |
| `experiments/run_tree_sensitivity.R` | Evaluate decision tree depth, minimum split size, minimum leaf size and pruning CP hyperparams |
| `reports/run_coefficient_analysis.R` | Coefficients, significance diagnostics and probability contrasts |
| `reports/plot_coefficient_effects.R` | Recreate coefficient heatmaps and justice plots directly from the saved CSV |
| `reports/run_tree_interpretation.R` | Summarize saved depth-4 trees and generate diagrams |
| `split_assignments.csv` | Vote-level partition manifest |

## Method

- Predictors: party20 petitioner/respondent groups, Katz, Bommarito II & Blackman's court groups for origin/source, certiorari reason, lower-court direction, and issue area.
- Target: conservative (0) or liberal (1) vote. Each justice has separate models.
- Partitions: approximately 60% training, 20% validation and 20% test, chronologically per justice. Cases decided on the same date are grouped into the same partition.
- Lamba for LASSO and tree pruning CP are selected on validation log loss, whereas I have capped the tree depth at 4 for interpretability reasons. Fitting functions use seed 1420.
- Evaluation: accuracy, log loss and Brier score, both for each justice and also weighted by number of votes across all justices.

## Outputs

| Directory | Contents |
|---|---|
| `output/final/tables/` | Final metrics by justice, aggregate metrics and partition summaries |
| `output/final/models/` | One saved bundle of final models for all justices |
| `output/final/tree_interpretation/` | Depth-4 tree PDF and feature-split tables |
| `output/grouping_experiments/` | Four grouping specifications, each with per-justice and aggregate metrics |
| `output/grouping_experiments/comparisons/` | Grouping comparison, validation ranking, party and court code crosswalks |
| `output/reports/coefficients/` | Coefficient/probability effects by justice, aggregate effects, model diagnostics, seven heatmaps and individual justice-plot PDF |
| `output/experiments/tree_sensitivity/` | Sensitivity tables by justice and aggregate, accuracy and log-loss graphs |

The four grouping specifications are `beta_v2` (party-20 + court4), `party20_katz_circuit`, `katz_party_court4`, and `katz_party_katz_circuit`. These historical comparisons use a maximum tree depth of 30; the final analysis uses depth 4. The final regressions are identical to the Party20 + Katz grouping regressions, so no separate model bundles are needed. Sensitivity reproduces the original depth-30 pruning choice from the training and validation sets.

## Codes

### Issue Areas (SCDB Database)

| # | Category |
|---:|---|
| 1 | Criminal Procedure |
| 2 | Civil Rights |
| 3 | First Amendment |
| 4 | Due Process |
| 5 | Privacy |
| 6 | Attorneys |
| 7 | Unions |
| 8 | Economic Activity |
| 9 | Judicial Power |
| 10 | Federalism |
| 11 | Interstate Relations |
| 12 | Federal Taxation |
| 13 | Miscellaneous |
| 14 | Private Action |

- Note: All interstate relations cases were classified as having a direction of NA, likely due to the relative nature of an interstate relations case. As such all cases from this issue area were incidentally omitted from analysis.

### Party Groupings (party20)

| ID | Party category | SCDB party codes |
|---:|---|---|
| 1 | Federal government and legislature | 14, 22, 23, 27 |
| 2 | Federal agencies | 1, 301–308, 310–364, 366–374, 376–422 |
| 3 | State and local government | 3, 4, 5, 7, 17, 18, 28 |
| 4 | Courts, unspecified government actors and interstate entities | 6, 12, 15, 16, 19, 20, 375 |
| 5 | Education authorities and institutions and students | 2, 21, 26, 224, 232, 239 |
| 6 | Foreign and international parties | 24, 159, 600 |
| 7 | Criminal defendants and incarcerated people | 100, 110, 126, 136, 213, 215, 217 |
| 8 | Workers, job applicants, benefit claimants and unions | 8, 9, 10, 11, 13, 145, 146, 154, 182, 183, 230, 247, 248, 249, 260 |
| 9 | Military personnel, conscripts and veterans | 142, 186, 250 |
| 10 | Immigration and citizenship parties | 106 |
| 11 | Identity and civil rights parties | 155, 162, 179, 222, 223 |
| 12 | Health, disability and public benefit claimants | 140, 164, 169, 180, 199, 204, 212, 229 |
| 13 | Indigenous people and tribal entities | 170 |
| 14 | Religious, nonprofit, public interest and political parties | 130, 131, 149, 150, 192, 201, 207, 211, 218, 251 |
| 15 | Financiers and parties in debt or insolvency | 113, 114, 119, 135, 138, 163, 171, 173, 196, 197, 237, 258 |
| 16 | Business and commercial parties | 101, 103–105, 107–109, 112, 115–118, 120–125, 128, 132–134, 139, 141, 143, 144, 147, 148, 151, 152, 156–158, 160, 161, 165, 167, 176–178, 181, 184, 185, 187, 189–191, 194, 195, 198, 203, 205, 206, 209, 219–221, 225, 226, 228, 231, 233–235, 238, 241–246, 252, 255, 259 |
| 17 | Just People | 25, 102, 111, 129, 137, 153, 166, 168, 172, 174, 175, 188, 193, 200, 202, 208, 214, 216, 227, 236, 240, 253, 254 |
| 18 | Historical slavery parties | 256, 257 |
| 19 | Property as a party | 127, 210 |
| 20 | Unidentifiable parties | 501 |


### Justices (SCDB Database)

| Justice ID | Justice Name |
|-----------:|--------------|
| 78         | HLBlack      |
| 79         | SFReed       |
| 80         | FFrankfurter |
| 81         | WODouglas    |
| 82         | FMurphy      |
| 83         | JFByrnes     |
| 84         | RHJackson    |
| 85         | WBRutledge   |
| 86         | HHBurton     |
| 87         | FMVinson     |
| 88         | TCClark      |
| 89         | SMinton      |
| 90         | EWarren      |
| 91         | JHarlan2     |
| 92         | WJBrennan    |
| 93         | CEWhittaker  |
| 94         | PStewart     |
| 95         | BRWhite      |
| 96         | AJGoldberg   |
| 97         | AFortas      |
| 98         | TMarshall    |
| 99         | WEBurger     |
| 100        | HABlackmun   |
| 101        | LFPowell     |
| 102        | WHRehnquist  |
| 103        | JPStevens    |
| 104        | SDOConnor    |
| 105        | AScalia      |
| 106        | AMKennedy    |
| 107        | DHSouter     |
| 108        | CThomas      |
| 109        | RBGinsburg   |
| 110        | SGBreyer     |
| 111        | JGRoberts    |
| 112        | SAAlito      |
| 113        | SSotomayor   |
| 114        | EKagan       |
| 115        | NMGorsuch    |
| 116        | BMKavanaugh  |
| 117        | ACBarrett    |
| 118        | KBJackson    |

## Appendix
### LASSO Results Graphs
![LASSO All Effects ](output/reports/coefficients/lasso_effects_overview.png)

![LASSO Issue Effects](output/reports/coefficients/lasso_issue_effects.png)

![Most Common Splits](output/final/tree_interpretation/tree_category_split_frequencies.png)
## External Resources

[The SCDB data](http://scdb.wustl.edu/data.php) and Katz, Bommarito & Blackman court and party mappings (adapted from [their replication code](https://github.com/mjbommar/scotus-predict-v2/blob/master/src/legacy_model_data.py)) are external resources. My implementation also uses established R algorithms from the stats, glmnet, and r_part packages.

Plotting:
https://search.r-project.org/CRAN/refmans/marginaleffects/html/comparisons.html
https://stackoverflow.com/questions/3789549/display-a-matrix-including-the-values-as-a-heatmap/57860885?
https://search.r-project.org/CRAN/refmans/marginaleffects/html/comparisons.html
ChatGPT was used to debug visualization, plot-generating, and group-comparing code in `experiments/` and `reports/`

RPart:
https://search.r-project.org/CRAN/refmans/rpart.plot/html/prp.html
https://svn.r-project.org/browse/R-packages/trunk/Old/rpart/R/summary.rpart.R
