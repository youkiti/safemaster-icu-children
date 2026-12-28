# Analysis code: severity of incident reports from intensive care by patient age in Japan's national adverse event database

This repository contains the R code used to analyse accident reports from neonatal intensive
care units (NICU), intensive care units (ICU) and coronary care units (CCU) in Japan's
national adverse event reporting database. The analysis compares the severity of the reported
incidents between children or young patients (0-19 years) and adults (20-59 years). It covers
the construction of the cohort, the outcome definitions, sequential regression models,
sensitivity analyses, and the tables and figures.

**The report data are not included.** The repository holds code, documentation, and one file
with the IDs and final judgments of 99 reports that were adjudicated by hand.

## Data source

The data are accident reports of the Project to Collect Medical Near-miss/Adverse Event
Information, run by the Japan Council for Quality Health Care (JCQHC),
<https://www.med-safe.jp/>. The analysis uses all accident reports from 2013 to 2024.
Near-miss reports are a separate stream of the project and are not used.

JCQHC publishes the reports as one CSV file per year. To prepare the input:

1. Open <https://www.med-safe.jp/contents/report/report.html> and download the accident report
   file (医療事故情報) of each year from 2013 to 2024, `MedicalReportPubA_2013.csv` to
   `MedicalReportPubA_2024.csv`. Follow the terms of use of JCQHC.
2. Put the 12 files in one folder, without renaming them.
3. Run `Rscript tools/build_from_public_csv.R <folder>`. It converts the Japanese labels to
   the codes that the analysis uses and writes `data/reports.rds`.

JCQHC can replace the published files. The outputs were reproduced from the files as
downloaded on 28 December 2026. `docs/source_files.sha256` holds the checksums of those files
(run `sha256sum -c /path/to/source_files.sha256` in the folder with the CSV files). The analysis
also stops when the number of reports in the cohort differs from the expected number.

Column names in the data are in Japanese. The scripts refer to them exactly as they appear in
the data, so these Japanese strings are part of the code. `docs/input_columns.md` gives the
English meaning and the codes of every column that the scripts read.

## Repository layout

```
.safemaster-root                 marker file of the repository root
data/                            input data (empty; never committed)
docs/
  adjudication_criteria.md       criteria used to judge the 99 narratives
  input_columns.md               meaning and codes of the input columns
  source_files.sha256            checksums of the public CSV files used
projects/icu_children/
  adjudication/adjudication.csv  report ID and final judgment of the 99 reports
  analysis/                      analysis scripts (below)
  output/                        all outputs are written here (empty; never committed)
shared/
  flow_diagram.R                 draws the flow diagram
tools/
  build_from_public_csv.R        builds data/reports.rds from the public CSV files
  make_synthetic_data.R          writes random artificial data to test the scripts
```

Analysis scripts (`projects/icu_children/analysis/`):

| Script | Purpose |
|---|---|
| `run_analysis.R` | Fits the models and writes every table and figure |
| `derive_cohort.R` | Outcome definitions, adjudication and the cohort; sourced by `run_analysis.R` |
| `prep.R` | Reads the data and derives the variables; holds the regression helpers; sourced by `derive_cohort.R` |
| `tests.R` | Self-tests of the outcome definitions and of the adjudication reader; needs no report data |

## How to run

Run every command from the repository root, in a UTF-8 locale.

```sh
# Input (see "Data source")
Rscript tools/build_from_public_csv.R /path/to/csv_folder

# Self-tests
Rscript projects/icu_children/analysis/tests.R

# Analysis: about 10 seconds
Rscript projects/icu_children/analysis/run_analysis.R --prod \
  --adjudication projects/icu_children/adjudication/adjudication.csv
```

The outputs are written to `projects/icu_children/output/adj_applied/`. Set the environment
variable `SAFEMASTER_RDS` to read the input from another place than `data/reports.rds`.
Without `--adjudication`, the 99 reports stay undetermined. The outputs then go to
`adj_not_applied/`, and the names of the tables and figures start with `PROVISIONAL_`.

### Checking the scripts without the report data

```sh
Rscript tools/make_synthetic_data.R
Rscript projects/icu_children/analysis/run_analysis.R --adjudication data/synthetic_adjudication.csv
```

The artificial values are random and unrelated to the real data, so the estimates are
meaningless. This only checks that the scripts run to the end. The outputs go to
`adj_applied_synth/`.

## Outputs and numbering in the paper

The numbers in the file names come from an earlier version of the paper. Use this table to
find a table or figure of the paper. Each table is written as `.csv` and `.docx`, and each
figure as `.png` and `.svg`.

| In the paper | Content | Output file |
|---|---|---|
| Table 1 | Characteristics by age group | `Table1_characteristics` |
| Table 2 | Main model | `Table2_main_model` |
| Table S1 | Adjudication criteria | `docs/adjudication_criteria.md` (not an output) |
| Table S2 | Missing grades and undetermined severity by age group | `TableS_missing_by_age` |
| Table S3 | Characteristics at ages 0-9, 10-19 and 20-59 | `TableS6_age_0-9_10-19_20-59` |
| Table S4 | Harm grades by care setting | `TableS1_harm_grade_by_setting` |
| Table S5 | Outcomes by incident category and care setting | `TableS2_severity_by_category_setting` |
| Table S6 | Sequential adjustment | `Table_sequential_main` |
| Table S7 | Estimates for report year, whole cohort and NICU excluded | `TableS_year_main_model`, `TableS_year_noNICU_model` |
| Table S8 | Sensitivity analyses | `TableS_sensitivity` |
| Table S9 | Interaction tests | `TableS_interactions` |
| Table S10 | Models excluding the NICU: (a) sequential adjustment, (b) main model | `Table3_noNICU_model_sequential`, `Table3_noNICU_model` |
| Table S11 | Severe outcomes by staff occupation and incident category | `TableS3_severity_by_occupation_category` |
| Table S12 | Physicians versus nurses | `TableS4_physician_PR` |
| Figure 1 | Flow of the reports | `Figure1_flow` |
| Figure 2 | Severe outcomes by incident category, care setting and age group | `Figure3_heatmap` |
| Figure 3 | Prevalence ratios by step of adjustment | `Figure4_sequential_PR` |
| Figure S1 | Outcomes and treatment by care setting | `Figure2_setting_casemix` |

The other outputs are details and checks: `sensitivity_numeric.csv` (unrounded estimates for age group in the
main and sensitivity models), `check_*.csv`, `run_log.txt` (sample sizes, warnings and models that
could not be estimated), `STATUS.txt` and `sessionInfo.txt`.

## Adjudication of 99 reports

The treatment grade is missing when the reporter states that no medical act was performed. In
99 such reports the harm grade indicated possible residual disability, so the severity
depended on whether intensive treatment had followed the incident. A large language model
(Claude, Anthropic) prepared a draft judgment for each report from its narrative. One author
read the narrative and confirmed or changed each draft. `docs/adjudication_criteria.md` gives
the criteria. `adjudication.csv` has two columns, `case_id` (the 事例ID of the report) and
`judgment` (`intensive`, `not_intensive` or `undeterminable`). It holds the final judgments
only, without narratives or drafts.

## Use of AI

The analysis code was written and reviewed with AI coding tools, including Claude Opus 5.6
(Anthropic) and, through Codex, GPT-6.3-Astra and GPT-6.2-Sol (OpenAI).

## Limitations

- The data are submitted reports. Counts and percentages describe the reports and are not
  incidence rates or risks of incidents in intensive care.
- The estimates describe differences among reports. They are not causal effects.
- One author made the final judgments, starting from the drafts of a language model.

## Software

The outputs were produced with the following versions (Linux, aarch64):

| Software | Version |
|---|---|
| R | 4.6.2 |
| dplyr | 1.2.1 |
| tidyr | 1.3.2 |
| geepack | 1.3.13 |
| broom | 1.0.13 |
| gtsummary | 2.7.0 |
| gt | 1.4.0 |
| ggplot2 | 4.0.4 |
| svglite | 2.2.2 |
| rmarkdown | 2.32 |
| pandoc | 3.15 |

`gt` needs `rmarkdown` and pandoc to write the Word files. `svglite` is needed only for the SVG
files. Every run records the versions of R and of the loaded packages in `sessionInfo.txt`.

## Licence

MIT (see `LICENSE`).
