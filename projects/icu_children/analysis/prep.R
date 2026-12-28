# Load the report-level data and derive the variables of the analysis.
# Sourced by derive_cohort.R. Run everything from the repository root.
#
# --prod           use the production data (SAFEMASTER_RDS, default data/reports.rds)
# without --prod   use a synthetic file (SAFEMASTER_SYNTH_CSV, default data/synthetic.csv,
#                  written by tools/make_synthetic_data.R)
#
# Column names are in Japanese because they are used as they appear in the data.
# docs/input_columns.md gives the English meaning of every column read here.

suppressPackageStartupMessages({
  library(dplyr)
  library(geepack)
  library(broom)
})

PROD <- "--prod" %in% commandArgs(trailingOnly = TRUE)
OUT <- "projects/icu_children/output"

load_reports <- function() {
  if (PROD) {
    path <- Sys.getenv("SAFEMASTER_RDS", "data/reports.rds")
    if (!file.exists(path)) stop("Production data not found (set SAFEMASTER_RDS): ", path)
    d <- readRDS(path)
  } else {
    path <- Sys.getenv("SAFEMASTER_SYNTH_CSV", "data/synthetic.csv")
    if (!file.exists(path)) stop("Synthetic data not found (run tools/make_synthetic_data.R): ", path)
    d <- read.csv(path, fileEncoding = "UTF-8-BOM", check.names = FALSE, colClasses = "character")
  }
  names(d) <- make.unique(names(d))
  d[d == "." | d == ""] <- NA   # "." and blank cells are missing values
  d
}

d <- load_reports()
num <- function(x) suppressWarnings(as.numeric(x))

STATUS_COLS <- c("意識障害", "下肢障害", "構音障害", "視覚障害", "床上安静", "上肢障害",
                 "睡眠中", "精神障害", "聴覚障害", "認知症・健忘", "歩行障害",
                 "麻酔中・麻酔前後", "薬剤の影響下", "その他特記する心身状態あり")
REQUIRED_COLS <- c("事例ID", "報告年", "事故の程度", "治療の程度", "医療の実施の有無",
  "患者の年齢", "患者の性別", "患者区分", "曜日区分", "発生時間帯", "概要",
  "ＮＩＣＵ", "ＩＣＵ", "ＣＣＵ", "小児科", "小児外科", "小児歯科", STATUS_COLS,
  paste0("当事者職種_", 1:10), "当事者職種経験（年数）_1", "直前１週間の当直・夜勤回数_1",
  "確認を怠った", "観察を怠った", "連携ができていなかった", "技術・手技が未熟だった",
  "勤務状況が繁忙だった")
absent_cols <- setdiff(REQUIRED_COLS, names(d))
if (length(absent_cols)) stop("Missing columns: ", paste(absent_cols, collapse = ", "))

flag <- function(col) !is.na(col) & col == "1"   # one-hot columns hold 1 or missing

# ---- Severity grades as recorded ----
jiko   <- num(d$事故の程度)   # harm: 1 death, 2 high / 3 low likelihood of residual disability, 4 no disability, 5 no harm, 6 unknown
chiryo <- num(d$治療の程度)   # treatment: 1 none, 2 minor, 3 intensive, 4 unknown
death_i <- as.integer(!is.na(jiko) & jiko == 1)

# ---- Age group (10-year bands: 1 = 0-9 years, ..., 11 = 100 years or older) ----
age <- num(d$患者の年齢)
age_grp <- factor(case_when(
  age %in% c(1, 2) ~ "0-19",
  age %in% 3:6     ~ "20-59",
  age %in% 7:8     ~ "60-79",
  age >= 9         ~ "80+",
  TRUE             ~ NA_character_
), levels = c("0-19", "20-59", "60-79", "80+"))   # display order; the models use 20-59 as the reference
ped   <- age %in% c(1, 2)
adult <- age %in% 3:6
main_grp <- factor(case_when(
  ped   ~ "Children 0-19",
  adult ~ "Adults 20-59",
  TRUE  ~ NA_character_
), levels = c("Children 0-19", "Adults 20-59"))
child_age <- factor(case_when(
  age == 1 ~ "Under 10",
  age == 2 ~ "10-19",
  TRUE     ~ NA_character_
), levels = c("Under 10", "10-19"))
age3 <- factor(case_when(
  age == 1     ~ "0-9",
  age == 2     ~ "10-19",
  age %in% 3:6 ~ "20-59",
  TRUE         ~ NA_character_
), levels = c("0-9", "10-19", "20-59"))

# ---- Care setting (the location flags can overlap) ----
nicu <- flag(d$ＮＩＣＵ); icu <- flag(d$ＩＣＵ); ccu <- flag(d$ＣＣＵ)
crit <- nicu | icu | ccu                                     # intensive-care cohort
ped_dept <- flag(d$小児科) | flag(d$小児外科) | flag(d$小児歯科)   # any pediatric department
picu_strict  <- ped & icu & !nicu & !ccu       # PICU equivalent, strict definition
picu_peddept <- ped & icu & ped_dept & !nicu   # PICU equivalent, pediatric departments only
# One setting per report, in the order NICU, ICU, CCU.
setting <- factor(case_when(
  nicu ~ "NICU",
  icu  ~ "ICU",
  ccu  ~ "CCU",
  TRUE ~ NA_character_
), levels = c("ICU", "NICU", "CCU"))

# ---- Incident category ----
gaiyo <- num(d$概要)
concept <- factor(case_when(
  gaiyo == 1 ~ "Drain/tube",
  gaiyo == 2 ~ "Medical devices",
  gaiyo == 4 ~ "Treatment/procedure",
  gaiyo == 5 ~ "Medication",
  !is.na(gaiyo) ~ "Other",
  TRUE ~ NA_character_
), levels = c("Other", "Drain/tube", "Medical devices", "Treatment/procedure", "Medication"))
medication <- gaiyo == 5 & !is.na(gaiyo)

# ---- Time (2-hour bands 1-12; 13 = unknown) ----
tod <- num(d$発生時間帯)
tod[tod == 13] <- NA
night <- factor(ifelse(is.na(tod), NA,
  ifelse(tod %in% c(9, 10, 11, 12, 1, 2, 3, 4), "Night (16:00-07:59)", "Day (08:00-15:59)")),
  levels = c("Day (08:00-15:59)", "Night (16:00-07:59)"))
dowk <- num(d$曜日区分)   # 1 weekday, 2 weekend or holiday
daytype <- factor(case_when(
  dowk == 1 ~ "Weekday", dowk == 2 ~ "Weekend/holiday", TRUE ~ NA_character_),
  levels = c("Weekday", "Weekend/holiday"))

# ---- Patient ----
sex <- factor(case_when(
  d$患者の性別 == "1" ~ "Male", d$患者の性別 == "2" ~ "Female", TRUE ~ NA_character_),
  levels = c("Male", "Female"))
# Three reports are coded as outpatient although their narratives show an inpatient stay.
# They were read by hand and are recoded as inpatient here.
pcode <- d$患者区分   # 1 outpatient, 2 inpatient
pcode[d$事例ID %in% c("A210CCCA60B8E04C2", "AF8FF745A93C0AAE9", "A8F2809BACA72F855")] <- "2"
pcat <- factor(case_when(
  pcode == "1" ~ "Outpatient", pcode == "2" ~ "Inpatient", TRUE ~ NA_character_),
  levels = c("Inpatient", "Outpatient"))
status_any <- Reduce(`|`, lapply(STATUS_COLS, function(col) flag(d[[col]])))
status_before <- factor(ifelse(status_any, "Predisposing state present", "No predisposing state recorded"),
  levels = c("No predisposing state recorded", "Predisposing state present"))

# ---- Involved staff (first staff member unless stated) ----
occ_code <- num(d$当事者職種_1)
occupation <- factor(case_when(
  occ_code == 2 ~ "Nurse",
  occ_code == 1 ~ "Physician",
  !is.na(occ_code) ~ "Other",
  TRUE ~ NA_character_
), levels = c("Nurse", "Physician", "Other"))
exp_years <- num(d$`当事者職種経験（年数）_1`)
oncall_raw <- num(d$`直前１週間の当直・夜勤回数_1`)
oncall_raw[oncall_raw == 8] <- NA   # 8 = unknown
oncall <- factor(case_when(
  is.na(oncall_raw) ~ "Missing",
  oncall_raw == 0   ~ "0",
  oncall_raw <= 2   ~ "1-2",
  oncall_raw >= 3   ~ ">=3"
), levels = c("0", "1-2", ">=3", "Missing"))
# Number of involved staff: how many of the ten occupation columns are filled in.
nstaff <- as.integer(rowSums(!is.na(d[paste0("当事者職種_", 1:10)])))
nstaff[nstaff == 0] <- NA

# ---- Contributing factors ----
yes_no <- function(x) factor(ifelse(x, "Yes", "No"), levels = c("No", "Yes"))
fac_verify <- yes_no(flag(d$確認を怠った) | flag(d$観察を怠った))   # verification or observation lapse
fac_coord  <- yes_no(flag(d$連携ができていなかった))                # coordination failure
fac_skill  <- yes_no(flag(d$`技術・手技が未熟だった`))              # skill or technique immaturity
fac_busy   <- yes_no(flag(d$勤務状況が繁忙だった))                  # high workload

df <- tibble(
  year = num(d$報告年),
  age_grp, main_grp, child_age, age3,
  setting, nicu, icu, ccu, crit, ped, adult, ped_dept, picu_strict, picu_peddept,
  concept, medication,
  night, daytype,
  sex, patient_cat = pcat, status_before,
  occupation, exp_years, oncall, nstaff,
  fac_verify, fac_coord, fac_skill, fac_busy,
  death_i
)
message(sprintf("[prep] %s data: %d reports, %d in the intensive-care cohort",
                if (PROD) "production" else "synthetic", nrow(df), sum(df$crit)))

# ---- Modified Poisson regression (Zou 2004) ----
# Poisson regression with a log link, fitted as a GEE with an independence working
# correlation and one cluster per report, so that the standard errors are robust.
fit_mp <- function(formula, data) {
  # geeglm drops rows with missing values itself, so drop them before assigning the ids.
  vars <- all.vars(formula)
  d <- data[stats::complete.cases(data[, vars, drop = FALSE]), , drop = FALSE]
  d$.mp_id <- seq_len(nrow(d))
  geepack::geeglm(formula, data = d, id = .mp_id,
                  family = poisson(link = "log"), corstr = "independence")
}
tidy_rr <- function(m) broom::tidy(m, exponentiate = TRUE, conf.int = TRUE)

# Covariates of the earlier version of the main model, now used in a sensitivity analysis.
M_BLOCK4 <- c("night", "daytype", "occupation", "exp_years", "oncall", "sex",
              "status_before", "fac_verify", "fac_coord", "fac_skill", "fac_busy", "nstaff")

# Complete cases for the outcome, the exposure and every covariate of the sequence, so that
# all models of one sequence use the same reports.
model_cases <- function(data, outcome, exposure = "age_grp", covariates) {
  vars <- unique(c(outcome, exposure, covariates))
  droplevels(data[stats::complete.cases(data[, vars, drop = FALSE]), , drop = FALSE])
}
# Formulas M1 to M4: the exposure, then one more block of covariates at each step.
# Covariates with a single observed value are left out.
model_formulas <- function(outcome, data, blocks, exposure = "age_grp") {
  blocks <- lapply(blocks, function(b) Filter(function(nm)
    length(unique(data[[nm]][!is.na(data[[nm]])])) >= 2, b))
  terms <- exposure
  fs <- list(stats::reformulate(terms, response = outcome))
  for (b in blocks) {
    terms <- unique(c(terms, b))
    fs[[length(fs) + 1L]] <- stats::reformulate(terms, response = outcome)
  }
  names(fs) <- paste0("M", 1:4)
  fs
}
