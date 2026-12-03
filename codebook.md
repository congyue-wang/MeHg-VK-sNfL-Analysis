# Variable codebook — analytic dataset (n = 864)

Source: NHANES 2013–2014, downloaded from the National Center for Health Statistics
(<https://www.cdc.gov/nchs/nhanes/>). The derived dataset contains only the variables
used in the published analyses and is de-identified.

## Identifiers and survey design

| Variable | Description |
| --- | --- |
| `SEQN` | NHANES respondent sequence number (used only for merging, not in models) |
| `SDMVPSU` / `PSU` | Masked variance unit |
| `SDMVSTRA` / `STRA` | Masked variance stratum |
| `WTMEC2YR` | 2-year MEC examination weight |
| `WTINT2YR` | 2-year interview weight |
| `WTDR2D` | 2-day dietary recall weight |
| `WTSSNH2Y` | 2-year subsample weight for the sNfL subsample |

## Exposure, outcome and modifier

| Variable | Units / coding | Notes |
| --- | --- | --- |
| `Mercury_methyl` | μg/L | Blood methylmercury, ICP-DRC-MS |
| `SSSNFL` | pg/mL | Serum neurofilament light chain |
| `logMeHg` | ln(μg/L) | `log(Mercury_methyl)`; one unit ≈ 2.72-fold |
| `logSSSNFL` | ln(pg/mL) | `log(SSSNFL)` |
| `Vitamin_K` | μg/day | Dietary vitamin K; two-day mean when both recalls available, otherwise single-day value |
| `Vitamin K (mcg) day1` / `Vitamin K (mcg) day2` | μg/day | Day-1 (MEC) and Day-2 (telephone) 24-h recall values |
| `Vitamin_K_group` | 0 = inadequate, 1 = adequate | Sex-specific Adequate Intake: 120 μg/day (men), 90 μg/day (women) |
| `Vitamin_K1` | μg/day | Alternative vitamin K parameterisation used in sensitivity models |
| `recall2` | logical | TRUE if a valid Day-2 recall exists (n = 779) |
| `LBXTHG` / `LBXIHG` | μg/L | Total blood Hg / inorganic Hg (negative-control sensitivity models only) |

## Covariates

| Variable | Coding |
| --- | --- |
| `Age` | years, continuous |
| `Age_group` | `20-44`, `45-75` (derived with `cut`) |
| `Gender` | factor |
| `Race` | Mexican American / Other Hispanic / Non-Hispanic White / Non-Hispanic Black / Other |
| `Education` | Below college / College graduate |
| `DMDMARTL` | original six-level marital status |
| `DMDMARTL_cat` | married / other (derived: codes 1 and 6 = married) |
| `Annual.household.income` | ≤$20,000 / >$20,000 |
| `INDFMPIR` | family income-to-poverty ratio (continuous, sensitivity models) |
| `Smoking1`, `ALQ101` | no/yes |
| `Physical.activity1` | low / moderate / vigorous |
| `BMI` | kg/m², continuous |
| `BMI_group` | `<25`, `25-30`, `>=30` (displayed as `<25`, `25–29.9`, `≥30 kg/m²`) |
| `Hypertension`, `Diabetes` | no/yes |
| `Diabetes_cat` | no/yes (derived) |
| `fish` | summed past-30-day fish/shellfish frequency (food-frequency questionnaire) |
| `fish_any` | consumer / non-consumer (derived) |
| `DR1TKCAL` / `DR2TKCAL` | kcal/day, Day-1 / Day-2 24-h recall energy |
| `energy_hi` | above / below median energy intake (derived) |

## Model covariate sets

- `M1` = `Age_group`, `Gender`, `Race`, `Education`, `DMDMARTL_cat`, `Annual.household.income`, `Smoking1`, `ALQ101`, `Physical.activity1`, `BMI_group`
- `M2` = `M1` + `Hypertension`, `Diabetes_cat` (main model)
- `M2_FISH` = `M2` + `fish_any` + `DR1TKCAL`
- `COV_FULL` = `M2` with `Age`, `BMI`, `DMDMARTL` and `Diabetes` in their original continuous / multi-level coding

## Variables present in the source workbook but NOT used in any analysis

`stroke` (self-reported stroke) was screened in an earlier draft and removed from the
final analysis because the exposed stratum was too small (n = 20) for stable
estimation. It is **not** referenced by any model, figure, table or subgroup in the
deposited scripts. The same applies to `Klotho`, `WHD010`, `WHD020`, the additional
metal biomarkers (`LBXBGE`, `LBXBPB`, `LBXBCD`, `LBXBSE`, `LBXBMN`), `Physical.activity2`
and the cognitive-test variables (`CFDCST1`–`CFDDS`).

The deposited `2011-2014select.xlsx` retains these historical columns because it is the
exact workbook the scripts read (45 columns, 864 rows); no script uses them. They may be
dropped before publication if a minimal dataset is preferred, but dropping them requires
no code change. Prescription-medication variables are not part of the workbook at all.

## Statistical conventions

- `log()` in R is the natural logarithm; all manuscripts use `ln(MeHg)` / `ln(sNfL)`.
- Main regression models and the modifier screen use conventional model-based standard errors.
- Sequentially adjusted models (Table S1) and expanded sensitivity analyses (Figure S6) use HC3 heteroscedasticity-robust standard errors.
- Survey-weighted models use design-based standard errors.
- Benjamini–Hochberg adjustment is applied within each prespecified family of tests.
- Candidate modifier screen: 13 modifiers (BH denominator 13, minimum q = 0.673).
- Dietary vitamin K is reported in **μg/day** in every figure, table, CSV label and the
  manuscript. In the R scripts the glyph is written `"\u03bc"` (U+03BC) inside strings and
  as a literal μ in comments; the previous ASCII spelling `ug/day` is no longer used.
  This avoids character corruption when Windows R reads source files under the `C` locale
  (see `docs/sessionInfo.txt`: `locale: C`, system code page 65001).

## Files actually read by the scripts

| File | Columns taken | Purpose |
| --- | --- | --- |
| `2011-2014select.xlsx` (`Sheet1`) | all 45 | primary analytic dataset, n = 864 |
| `nhanes/2013-2014SSSNFL.csv` | `SEQN`, `WTSSNH2Y` | sNfL subsample weight for survey-weighted models |
| `nhanes/2013-2014DAY1.csv` | `SEQN`, `DR1TKCAL` | Day-1 energy intake |
| `nhanes/2013-2014DAY2.csv` | `SEQN`, `DR2TKCAL` | Day-2 energy intake |
| `nhanes/2011-2014.csv` | `SEQN`, `SDMVPSU`, `SDMVSTRA` | masked variance unit / stratum |

All five inputs are deposited in this repository. The remaining files in the original
working directory (`D:/EHP/nhanes/`, ~184 MB including `.XPT` downloads) are intermediate
products and are intentionally not redistributed; obtain the original public-use files
from <https://www.cdc.gov/nchs/nhanes/> and cite NHANES 2013–2014.
