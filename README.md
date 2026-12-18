# Karsten's Supreme Court Database Analysis R Project

40 justices from Hugo Black to Ketanji Brown Jackson

# What the hell are we doing here?
We are trying to create a model to predict each SCOTUS justice's decisions based on the features of the cases they're looking at.

## Naive way to do this:
1. Is a case conservative or liberal? (ex. Does affirming the lower court decision affirm governmental power (liberal) or reduce it (conservative))?
- TODO: find some illustrative liberal vs. conservative examples of this
2. Was the justice appointed by a Democrat or Republican president?
3. Match

### Problems with this:
1. It's inaccurate sometimes 
- TODO: Can we do BETTER than the naive model?
2. It's (hopefully) not representative of how justices make decisions

Oh, so we care about a realistic model justices make decisions?

I mean, kind of. 
## How do (we know how) justices ACTUALLY make decisions?
1. Reading justices opinions
- TODO: Can we find some opinions and get a good understanding of this
2. Follow justice votes

By following justices' votes we can get a sense of their "voting identity" (TK cite) even if:
1. There are so many opinions to read
2. Justices don't always write opinions

Thankfully we have a lot of votes for each justice. So we can pull a justice and say, hey, tell us how you voted on the cases you voted on across your career.
Of course, we don't just care about the Affirms and Reverses alone. We care in what context they came.
The Supreme Court Database does a pretty good job of coding this already, so we have a variable `direction` which tells us whether a justice's decision was "liberal" or "conservative".

This value is polarized but it serves as the center axis for our analysis to spin around. The case features have no polar value so without this variable there's no way to tell what it means to affirm in one case from reversing in another.

- TODO: Most justices don't just vote exclusively liberal (assuming they are a Democrat nominee) or conservative (if they are a GOP nominee). Justices are actually very balanced on average.
- What is the *average* liberal-conservative vote split of a justice?
- What is the *maximum* partisan-ness of a justice? Clarence Thomas for example, is in the liberal camp every three cases.

- TODO: Has the `direction` variable been cross-verified?

Speaking of case features, what differentiates one case from another?
Well, literally infinite things. For practical reasons, I'm only going to think about the things that we know about *before* the justices make a decision.
I'm also going to conveniently pick things that we have tracked in the Supreme Court Database; so we have data for the last eighty years. 


## Case features we care about
**Petitioner**: who brought the case
**Respondent**: who is being called on to respond to the case
EX: Brown vs. Board of Education
**Lower Court Disposition** (lcDispositionDirection): what decision did the lower court come to on this same case?
**Case Source**: What court's decision did SCOTUS review
**Case Origin**: What court originally heard the case?
**Certiorari Reason**: What was the stated reason the court wanted to hear the case?
**Issue Area**: What legal issues come into play in the case? 
- TODO: Limitation: We only code for one at a time 

Hypothesis:
Different justices will have different issue areas are the largest coefficient in their decision functions: that is, all justices' votes will be best predicted by the issue area of the case.


# Analysis Steps

00_setup.R:
Purpose: create database
1. Import jcentered_docket.csv
2. Import handwritten grouping of petitioner -> petitioner_group, respondent -> respondent_group
3. Create new columns for petitioner_group, respondent_group

01_clean.R:
Purpose: reduce columns of imported file to only predictors and target variable: 
1. Exclude irrelevant data columns
2. Exclude data rows that have a NA in any value...
- IssueArea and direction are the most critical exclusions. But we also end up excluding some due to NA values in certReason.
3. Cast 1-2 direction to 0-1 (binary) direction. 0 is conservative, 1 is liberal.
4. Factorize all predictor variables (tells R that these are categories, not continuous. We aren't using any continuous variables here)
- Store a convenient reference to just the predictor variables

02_split.R:
Purpose: Split by justice, and split each justice into train/validation/test data.
1. Create a new separate dataframe for each justice
2. Create a new separate dataframe for each justice's training data (60%)
3. Create a new separate dataframe for each justice's validation data (20%)
4. Create a new separate dataframe for each justice's test data (20%)

After running scripts 00-02, any of the following scripts can be run and rerun independently without affecting results.

03_logistic_regression.R

04_lasso_regression.R

05_decision_tree.R


## Appendix
**Reference Case:** 
| Predictor | Value |
|---:|---|
| Petitioner Group | Federal govt. & legislature |
| Respondent Group | Federal govt. & legislature |
| Case Origin | U.S. District Courts | 
| Case Source | U.S. District Courts |
| Certiorari Reason | Cert not granted / case did not arrive with cert | 
| Lower Court Disposition Direction | Conservative (1) |
| Issue Area | Criminal procedure | 

### Case Origin / Source
| Group ID | Court group | SCDB codes |
|---:|---|---|
| 1 | U.S. district courts | 41–134, 150–153, 155, 160, 162–187, 400-449 |
| 2 | U.S. regional courts of appeals | 21–32 |
| 3 | Specialized federal courts | 1–10, 14, 18, 20, 601 |
| 4 | State courts of last resort | 300 |
| 5 | State intermediate appellate courts | 301 |
| 6 | State trial courts and territorial courts | 15-17, 302 |

Historical Supreme Court of the District of Columbia (19) and historical U.S. courts overseas (12, 13) unrepresented.

### Party Groupings
See party_groupings.R

| ID | Party category | SCDB party codes |
|---:|---|---|
| 1 | Federal government and legislature | 14, 22, 23, 27 |
| 2 | Federal agencies | 1, 301–308, 310–364, 366–374, 376–422 |
| 3 | State and local government | 3, 4, 5, 7, 17, 18, 28 |
| 4 | Courts, unspecified government actors and interstate entities | 6, 12, 15, 16, 19, 20, 375 |
| 5 | Public education authorities and institutions | 2, 21, 26 |
| 6 | Private education institutions and students | 224, 232, 239 |
| 7 | Foreign and international parties | 24, 159, 600 |
| 8 | Criminal defendants and incarcerated people | 100, 110, 126, 136, 213, 215, 217 |
| 9 | Workers, job applicants, benefit claimants and unions | 8, 9, 10, 11, 13, 145, 146, 154, 182, 183, 230, 247, 248, 249, 260 |
| 10 | Military personnel, conscripts and veterans | 142, 186, 250 |
| 11 | Immigration and citizenship parties | 106 |
| 12 | Identity and civil rights parties | 155, 162, 179, 222, 223 |
| 13 | Health, disability and public benefit claimants | 140, 164, 169, 180, 199, 204, 212, 229 |
| 14 | Indigenous people and tribal entities | 170 |
| 15 | Religious, nonprofit, public interest and political parties | 130, 131, 149, 150, 192, 201, 207, 211, 218, 251 |
| 16 | Financiers and parties in debt or insolvency | 113, 114, 119, 135, 138, 163, 171, 173, 196, 197, 237, 258 |
| 17 | Business and commercial parties | 101, 103–105, 107–109, 112, 115–118, 120–125, 128, 132–134, 139, 141, 143, 144, 147, 148, 151, 152, 156–158, 160, 161, 165, 167, 176–178, 181, 184, 185, 187, 189–191, 194, 195, 198, 203, 205, 206, 209, 219–221, 225, 226, 228, 231, 233–235, 238, 241–246, 252, 255, 259 |
| 18 | Just People | 25, 102, 111, 129, 137, 153, 166, 168, 172, 174, 175, 188, 193, 200, 202, 208, 214, 216, 227, 236, 240, 253, 254 |
| 19 | Historical slavery parties | 256, 257 |
| 20 | Property as a party | 127, 210 |
| 21 | Unidentifiable parties | 501 |

Party groupings were manually coded by 1 coder (me).
Frankly it's pretty hard to mess these up, and changing the party_groupings should just move around the relative effect of each party grouping.

### Issue Areas (taken from SCDB Database)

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

- Note: All interstate relations cases were classified as having a direction of NA, likely due to the relative nature of an interstate relations case. As such all cases from this issue area were omitted from analysis.

### Justices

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