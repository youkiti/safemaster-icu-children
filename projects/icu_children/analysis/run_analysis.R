# Tables and figures. Run from the repository root:
#   Rscript projects/icu_children/analysis/run_analysis.R --prod \
#     --adjudication projects/icu_children/adjudication/adjudication.csv
# README.md lists the outputs and the tables and figures of the paper they correspond to.

if (!file.exists(".safemaster-root")) stop("Run this script from the repository root.")
source("projects/icu_children/analysis/derive_cohort.R")
source("shared/flow_diagram.R")
suppressPackageStartupMessages({
  library(tidyr)
  library(gtsummary)
  library(gt)
})
theme_gtsummary_language("en")
REV <- file.path(OUT, paste0("adj_", ADJ_STATUS, if (!PROD) "_synth" else ""))
dir.create(REV, recursive = TRUE, showWarnings = FALSE)
pending <- ADJ_STATUS == "not_applied"
notice <- if (pending) sprintf(
  "PROVISIONAL: narrative adjudication not applied; the %d reports awaiting it are treated as undetermined.",
  sum(coh$needs_adj)) else ""
writeLines(if (pending) notice else "Narrative adjudication applied.", file.path(REV, "STATUS.txt"))
writeLines(capture.output(sessionInfo()), file.path(REV, "sessionInfo.txt"))
log_path <- file.path(REV, "run_log.txt")
writeLines(ADJ_STATUS, log_path)
log_run <- function(...) cat(..., "\n", file = log_path, append = TRUE)

# Mark the tables and figures of a run without the adjudication as provisional by name.
out_file <- function(name) file.path(REV, paste0(if (pending) "PROVISIONAL_" else "", name))
write_cells <- function(x, stem) {
  path <- out_file(paste0(stem, ".csv"))
  write.csv(x, path, row.names = FALSE, na = "—", fileEncoding = "UTF-8")
  message("wrote ", path)
}
save_table <- function(x, stem, title, note) {
  if (pending) note <- paste(notice, note)
  if (inherits(x, "gtsummary")) {
    cells <- as.data.frame(gtsummary::as_tibble(x, col_labels = TRUE))
    names(cells) <- gsub("[ \t]*[\r\n]+[ \t]*", " ", gsub("\\*\\*|__", "", names(cells)))
    cells[] <- lapply(cells, function(v) gsub("\\*\\*|__", "", v))
    g <- gtsummary::as_gt(x)
  } else {
    cells <- x
    g <- gt(x)
  }
  write_cells(cells, stem)
  g <- g %>% tab_header(title = title) %>% tab_source_note(note) %>%
    tab_options(table.font.size = px(9), data_row.padding = px(2))
  path <- out_file(paste0(stem, ".docx"))
  # gtsave renames a temporary file, which fails across file systems, so save and copy.
  tmp <- tempfile(fileext = ".docx")
  gtsave(g, tmp, autonum = FALSE)  # no automatic "Table 1:" in front of the title
  if (!file.copy(tmp, path, overwrite = TRUE)) stop("Could not write ", path)
  message("wrote ", path)
}

# Characteristics by age group
known <- filter(coh, !is.na(age_grp))
ages <- levels(coh$age_grp)
t1_vars <- c("setting", "concept", "year", "sex", "patient_cat", "status_before",
             "night", "daytype", "occupation", "exp_years", "oncall", "nstaff",
             "fac_verify", "fac_coord", "fac_skill", "fac_busy", "severe", "death")
t1_labels <- list(
  setting = "Setting", concept = "Incident category", year = "Report year",
  sex = "Sex", patient_cat = "Patient category",
  status_before = "Patient status before event", night = "Time of day",
  daytype = "Day type", occupation = "Involved staff occupation (1st)",
  exp_years = "Years of experience (1st)", oncall = "On-call/night shifts (prev. week)",
  nstaff = "No. of involved staff", fac_verify = "Verification/observation lapse",
  fac_coord = "Coordination failure", fac_skill = "Skill/technique immaturity",
  fac_busy = "High workload", severe = "Severe outcome", death = "Death recorded as the harm grade")
CATEGORY_ORDER <- c("Drain/tube", "Medical devices", "Treatment/procedure", "Medication", "Other")
t1_vars <- c(t1_vars, "miss_h", "miss_t", "miss_res")
t1_labels <- c(t1_labels, list(miss_h = "Harm grade missing", miss_t = "Treatment grade missing",
  miss_res = "Residual disability possible with treatment grade missing"))
build_t1 <- function(data, byvar) {
  data <- data %>% mutate(setting = factor(setting, levels = c("NICU", "ICU", "CCU")),
    concept = factor(concept, levels = CATEGORY_ORDER),
    severe = factor(coalesce(sev_main, 2L), 0:2, c("Non-severe", "Severe", "Undetermined")),
    death = factor(ifelse(is.na(harm), 2L, death_i), 0:2, c("Not recorded", "Recorded", "Harm grade missing")),
    miss_h = is.na(harm), miss_t = is.na(treat), miss_res = harm %in% 2:3 & is.na(treat))
  if (byvar == "age_grp") levels(data$age_grp) <- c("0–19", "20–59", "60–79", "≥80")
  tbl_summary(data, by = all_of(byvar), include = all_of(t1_vars),
    label = t1_labels[t1_vars],
    type = list(year ~ "categorical", exp_years ~ "continuous", nstaff ~ "continuous",
      all_of(c("fac_verify", "fac_coord", "fac_skill", "fac_busy")) ~ "dichotomous",
      severe ~ "categorical", death ~ "categorical"),
    value = list(all_of(c("fac_verify", "fac_coord", "fac_skill", "fac_busy")) ~ "Yes"),
    digits = all_categorical() ~ c(0, 1),
    statistic = list(all_continuous() ~ "{median} ({p25}–{p75})",
                     all_categorical() ~ "{n} ({p}%)"),
    missing = "ifany", missing_text = "Missing") %>% bold_labels()
}
if (nrow(known)) {
  t1 <- build_t1(known, "age_grp") %>% add_overall()
} else {
  t1 <- tibble(Reports = 0L)
}
save_table(t1, "Table1_characteristics", "Characteristics by age group",
  paste("Values are n (%) or median (interquartile range). Percentages exclude missing values",
        "except for explicit categories of missing shifts, undetermined severity and missing harm grade.",
        "Missing-grade counts use all reports in each group before adjudication.",
        "An unrecorded predisposing state may reflect non-completion."))

if (sum(!is.na(coh$age3))) save_table(build_t1(filter(coh, !is.na(age3)), "age3"), "TableS6_age_0-9_10-19_20-59",
  "Characteristics at ages 0-9, 10-19 and 20-59",
  "Values are n (%) or median (interquartile range). See Table 1 for the denominators.")

missing_counts <- function(x) {
  no_act <- x$performed %in% "2"
  missing_t <- is.na(x$treat)
  residual <- x$harm %in% 2:3 & missing_t
  decisions <- if (pending) c("Not yet adjudicated" = sum(x$needs_adj)) else
    c("Adjudicated as intensive" = sum(x$adj_label %in% "intensive"),
      "Adjudicated as not intensive" = sum(x$adj_label %in% "not_intensive"),
      "Adjudicated as undeterminable" = sum(x$adj_label %in% "undeterminable"))
  c(Reports = nrow(x), "Harm grade missing" = sum(is.na(x$harm)),
    "Treatment grade missing" = sum(missing_t),
    "Treatment grade missing because no medical act was performed" = sum(missing_t & no_act),
    "Treatment grade recorded as unknown" = sum(missing_t & x$performed %in% "1"),
    "Residual disability possible with treatment grade missing" = sum(residual),
    "Of which no medical act was performed" = sum(residual & no_act), decisions,
    "Undetermined severity (main definition)" = sum(is.na(x$sev_main)),
    "Reports with determined severity" = sum(!is.na(x$sev_main)))
}
missing_tab <- tibble(Measure = names(missing_counts(coh)))
for (a in ages) missing_tab[[a]] <- missing_counts(filter(coh, age_grp == a))
missing_tab[["Age missing"]] <- missing_counts(filter(coh, is.na(age_grp)))
missing_tab$Total <- missing_counts(coh)
save_table(missing_tab, "TableS_missing_by_age", "Missing grades and severity by age group",
  "Counts use original grades. Severity uses the main definition.")

# Fit one model; log its warnings and the reason when it cannot be estimated.
NE <- "Not estimable"
blocks_main <- list("setting", "concept", "year_f")
steps <- c(M1 = "M1 age group only", M2 = "M2 + care setting",
           M3 = "M3 + incident category", M4 = "M4 + report year (main model)")
age_terms <- paste0("age_grp", ages[-2])
check_fit <- function(m) {
  if (m$geese$error != 0) stop("geeglm did not converge")
}
attempt <- function(tag, data, outcome, expr, primary = FALSE) {
  y <- data[[outcome]]
  log_run(tag, "n =", nrow(data), "events =", sum(y))
  tryCatch(withCallingHandlers({
    if (nrow(data) < 50 || sum(y) < 10 || length(unique(y)) < 2)
      stop("Requires 50 reports, 10 events and both outcome values")
    if (!"20-59" %in% levels(data$age_grp) || nlevels(data$age_grp) < 2)
      stop("Missing reference or comparison group")
    force(expr)
  }, warning = function(w) {
    log_run(tag, "warning", conditionMessage(w))
    invokeRestart("muffleWarning")
  }), error = function(e) {
    log_run(tag, NE, conditionMessage(e))
    if (primary && conditionMessage(e) == "geeglm did not converge") stop(e)
    NULL
  })
}

outpatient <- coh$patient_cat %in% "Outpatient"
nicu_adult <- coh$nicu & coh$adult
nicu_teen <- coh$nicu & coh$child_age %in% "10-19"
drop_ped <- with(coh, ped & !nicu & !ped_dept)
if (PROD) stopifnot(sum(outpatient) == 12, sum(nicu_adult) == 1, sum(nicu_teen) == 1,
  sum(drop_ped) == 124, sum(drop_ped & coh$setting == "ICU") == 114,
  sum(drop_ped & coh$setting == "CCU") == 10)
spec <- function(label, outcome = "sev_main", data = coh, blocks = blocks_main, pair = FALSE) {
  list(label = label, outcome = outcome, data = data, blocks = blocks, pair = pair)
}
specs <- list(
  main = spec("Main"),
  previous = spec("Previous adjustment (M1, M2, M3, previous M4)",
                  blocks = list("setting", "concept", M_BLOCK4)),
  harm = spec("Harm only", "sev_harm3"),
  both = spec("Intensive treatment required even for death", "sev_and3"),
  all1 = spec("Undetermined counted as severe", "sev_all1"),
  all0 = spec("Undetermined counted as non-severe", "sev_all0"),
  original = spec("Without narrative adjudication", "sev_noadj"),
  typical = spec("Atypical records excluded", data = coh[!(outpatient | nicu_adult | nicu_teen), ]),
  pediatric = spec("ICU/CCU children restricted to pediatric departments", data = coh[!drop_ped, ]),
  under10 = spec("Ages 10-19 excluded (0-9 versus 20-59)",
                 data = filter(coh, !child_age %in% "10-19")),
  no_ccu = spec("CCU excluded", data = filter(coh, !ccu)),
  strict = spec("NICU excluded, strict PICU equivalent",
                data = filter(coh, !nicu & (adult | picu_strict)), pair = TRUE),
  dept = spec("NICU excluded, pediatric departments only",
              data = filter(coh, !nicu & (adult | picu_peddept)), pair = TRUE))

run_models <- function(key) {
  sp <- specs[[key]]
  dd <- model_cases(sp$data, sp$outcome, covariates = unlist(sp$blocks))
  if ("20-59" %in% levels(dd$age_grp)) dd$age_grp <- relevel(dd$age_grp, "20-59")
  fs <- model_formulas(sp$outcome, data = dd, blocks = sp$blocks)
  targets <- if (sp$pair) age_terms[1] else age_terms
  fits <- lapply(names(fs), function(step) {
    tag <- paste(key, step)
    attempt(tag, dd, sp$outcome, {
      m <- fit_mp(fs[[step]], dd)
      check_fit(m)
      tr <- tidy_rr(m) %>% select(term, estimate, conf.low, conf.high)
      if (any(!is.finite(as.matrix(tr[-1]))) || any(tr$conf.low <= 0)) stop("Invalid interval")
      absent <- setdiff(targets, tr$term)
      if (length(absent)) log_run(tag, NE, "absent terms", paste(absent, collapse = ", "))
      tr
    }, primary = key == "main" && step == "M4")
  })
  long <- bind_rows(lapply(seq_along(fs), function(i) {
    tr <- fits[[i]]
    if (is.null(tr)) tr <- tibble(term = character(), estimate = numeric(),
                                   conf.low = numeric(), conf.high = numeric())
    tibble(analysis = sp$label, model = names(fs)[i], term = targets) %>%
      left_join(tr, by = "term") %>% mutate(n = nrow(dd), events = sum(dd[[sp$outcome]]))
  }))
  list(data = dd, formula = fs[[4]], full = fits[[4]], long = long)
}
results <- setNames(lapply(names(specs), run_models), names(specs))
main <- results$main
strict <- results$strict
if (PROD) stopifnot(identical(levels(main$data$year_f), as.character(2013:2024)))
numeric_pr <- bind_rows(lapply(results, function(x) x$long))
write.csv(numeric_pr, out_file("sensitivity_numeric.csv"), row.names = FALSE, na = "")

pr_cell <- function(est, lo, hi) ifelse(is.na(est), NE, sprintf("%.2f (%.2f-%.2f)", est, lo, hi))
pr_note <- "PR = prevalence ratio. CI = confidence interval. Reference age is 20-59 years."
step_note <- paste(pr_note, paste0(paste(steps, collapse = ". "), "."), "Each sequence uses one complete-case sample.")
sequential <- function(res, stem, title, note) {
  tab <- res$long %>% transmute(Model = unname(steps[model]), n, Events = events,
    Age = sub("^age_grp", "", term), PR = pr_cell(estimate, conf.low, conf.high)) %>%
    pivot_wider(names_from = Age, values_from = PR)
  save_table(tab, stem, title, paste("Cells show PR (95% CI).", step_note, note))
}
pair_note <- paste("The strict pediatric intensive care unit (PICU) equivalent group includes children",
                   "in the ICU without NICU or CCU flags. Adults aged 20-59 outside the NICU are the reference.")
sequential(main, "Table_sequential_main", "Sequential prevalence ratios by age group", "")
sequential(strict, "Table3_noNICU_model_sequential", "Sequential prevalence ratios excluding NICU", pair_note)
sens <- numeric_pr %>% filter(term == age_terms[1]) %>%
  transmute(Analysis = analysis, n, Events = events, model, cell = pr_cell(estimate, conf.low, conf.high)) %>%
  pivot_wider(names_from = model, values_from = cell)
save_table(sens, "TableS_sensitivity", "Sensitivity analyses for children versus adults aged 20-59",
  paste("Cells show PR (95% CI).", step_note,
        "Previous M4 adds staff, work, patient and contributing factors to M3 instead of year.", pair_note))

term_map <- tibble::tribble(
  ~term, ~group, ~label,
  "age_grp0-19", "Age group", "Children/young patients, 0–19 years",
  "age_grp60-79", "Age group", "Older adults, 60–79 years",
  "age_grp80+", "Age group", "Very old adults, ≥80 years",
  "settingNICU", "Care setting", "NICU (vs ICU)",
  "settingCCU", "Care setting", "CCU (vs ICU)",
  "conceptDrain/tube", "Incident category", "Drain/tube-related incident",
  "conceptMedical devices", "Incident category", "Medical-device-related incident",
  "conceptTreatment/procedure", "Incident category", "Treatment/procedure-related incident",
  "conceptMedication", "Incident category", "Medication-related incident")
full_table <- function(res, stem, title, pair = FALSE) {
  dd <- res$data
  tr <- res$full
  ref <- if (nlevels(dd$year_f)) levels(dd$year_f)[1] else "unavailable"
  note <- paste(sprintf("M4 modified Poisson regression with robust standard errors, n = %d, events = %d.",
                        nrow(dd), sum(dd$sev_main)), pr_note,
    "Other references are ICU, Other incident category and report year", paste0(ref, "."),
    "ICU = intensive care unit. NICU = neonatal intensive care unit. CCU = coronary care unit.",
    if (pair) pair_note else "",
    "The model was specified to estimate the association for age group.",
    "Estimates for the other covariates are shown for completeness and should not be interpreted as independent effects.")
  if (is.null(tr)) {
    tab <- years <- tibble(PR = NE)
  } else {
    pretty <- function(x) x %>% mutate(PR = sprintf("%.2f", estimate),
      `95% CI` = sprintf("%.2f-%.2f", conf.low, conf.high))
    tab <- pretty(tr) %>% inner_join(term_map, by = "term") %>%
      select(Variable = group, Level = label, PR, `95% CI`)
    years <- pretty(tr) %>% filter(startsWith(term, "year_f")) %>%
      transmute(Year = sub("^year_f", "", term), PR, `95% CI`)
    if (nrow(years)) {
      tab <- tibble::add_row(tab, Variable = "Report year (2013-2024, categorical)", Level = "",
                     PR = "Adjusted", `95% CI` = "")
      years <- tibble::add_row(years, Year = ref, PR = "Reference", `95% CI` = "", .before = 1)
    } else years <- tibble(PR = NE)
  }
  save_table(tab, stem, title, note)
  save_table(years, paste0("TableS_year_", sub("^Table[23]_", "", stem)),
             paste(title, "by report year"), note)
}
full_table(main, "Table2_main_model", "Main model")
full_table(strict, "Table3_noNICU_model", "Model excluding NICU", TRUE)

# Joint Wald test of the interaction between `by` and `intvar` with the robust covariance.
# Linearly dependent columns of the design matrix are dropped first (for example, medication
# is one level of the incident category), and convergence is checked before the test.
checked_int_wald <- function(f_base, intvar, data, by = "age_grp") {
  fi <- update(f_base, as.formula(paste0(". ~ . + ", by, ":", intvar)))
  vars <- all.vars(fi)
  d <- data[stats::complete.cases(data[, vars, drop = FALSE]), , drop = FALSE]
  mf <- stats::model.frame(fi, d)
  y  <- stats::model.response(mf)
  X  <- stats::model.matrix(fi, mf)
  qrX <- qr(X); keep <- sort(qrX$pivot[seq_len(qrX$rank)]); X <- X[, keep, drop = FALSE]
  cn <- colnames(X)
  intcols <- grep(paste0("(", by, ".*:", intvar, ")|(", intvar, ".*:", by, ")"), cn)
  if (!length(intcols)) return(c(df = NA, X2 = NA, p = NA))
  dd <- as.data.frame(X[, -1, drop = FALSE]); names(dd) <- paste0("v", seq_len(ncol(dd)))
  dd$.y <- as.integer(y); dd$.mp_id <- seq_len(nrow(dd))
  f2 <- as.formula(paste(".y ~", paste(names(dd)[grepl("^v", names(dd))], collapse = " + ")))
  m <- geepack::geeglm(f2, data = dd, id = .mp_id,
                       family = poisson(link = "log"), corstr = "independence")
  check_fit(m)
  idx <- intcols          # column 1 is the intercept in both X and m, so the positions agree
  b <- coef(m)[idx]; V <- vcov(m)[idx, idx, drop = FALSE]
  X2 <- as.numeric(t(b) %*% solve(V) %*% b); df <- length(b)
  c(df = df, X2 = X2, p = stats::pchisq(X2, df, lower.tail = FALSE))
}

interaction_row <- function(var, label) {
  dd <- model_cases(main$data, "sev_main", covariates = c(unlist(blocks_main), var))
  base <- main$formula
  if (var == "night") base <- update(base, . ~ . + night)
  w <- attempt(label, dd, "sev_main", {
    ans <- checked_int_wald(base, var, dd)
    if (any(!is.finite(ans))) stop("Interaction unavailable")
    ans
  })
  wald_row(label, dd, w)
}
wald_row <- function(label, dd, w) {
  if (is.null(w)) w <- c(df = NA, X2 = NA, p = NA)
  tibble(Interaction = label, n = nrow(dd), Events = sum(dd$sev_main), df = unname(w["df"]),
         `Wald chi-square` = ifelse(is.na(w["X2"]), NE, sprintf("%.2f", w["X2"])),
         p = ifelse(is.na(w["p"]), NE, ifelse(w["p"] < .001, "<0.001", sprintf("%.3f", w["p"]))))
}
# A level without severe outcomes makes its coefficient diverge and geeglm may not return,
# so such models are stopped before fitting.
no_event_levels <- function(dd, vars) {
  vars <- Filter(function(nm) !is.numeric(dd[[nm]]), vars)
  Filter(function(nm) any(tapply(dd$sev_main, dd[[nm]], sum) == 0), vars)
}
# Occupation of the first involved staff member by incident category. `adjust` holds the
# covariates other than these two.
occupation_interaction <- function(label, adjust) {
  dd <- model_cases(coh, "sev_main", "occupation", c("concept", adjust))
  adjust <- Filter(function(nm) length(unique(dd[[nm]])) >= 2, adjust)
  w <- attempt(label, dd, "sev_main", {
    dd$cell <- interaction(dd$occupation, dd$concept, drop = TRUE)
    empty <- no_event_levels(dd, c("cell", adjust))
    if (length(empty)) stop("No severe outcome in a level of ", paste(empty, collapse = ", "))
    if ("20-59" %in% levels(dd$age_grp)) dd$age_grp <- relevel(dd$age_grp, "20-59")
    ans <- checked_int_wald(reformulate(c("occupation", "concept", adjust), "sev_main"),
                            "concept", dd, by = "occupation")
    if (any(!is.finite(ans))) stop("Interaction unavailable")
    ans
  })
  wald_row(label, dd, w)
}
occ_adjust <- c("age_grp", "setting", "year_f")
save_table(bind_rows(interaction_row("medication", "Age group by medication-related incident"),
                     interaction_row("night", "Age group by night/off-hours"),
                     occupation_interaction("First involved staff occupation by incident category", occ_adjust)),
  "TableS_interactions", "Interaction tests",
  paste("Multi-degree-of-freedom Wald tests use robust variance. The two age group tests use M4.",
        "Medication is a category of incident. The night model adds the night main effect and excludes missing times.",
        "The occupation test is supplementary. Occupation is nurse, physician or other for the first involved staff member,",
        "and the model includes occupation, incident category, age group, care setting and report year."))
# Check: is the result similar with an earlier set of adjustment variables?
write_cells(bind_rows(
  occupation_interaction("Main adjustment", occ_adjust),
  occupation_interaction("Earlier adjustment (age, setting, experience, sex)",
                         c("age_grp", "setting", "exp_years", "sex"))),
  "check_occupation_interaction")

# Supplementary analysis of physicians versus nurses. All columns up to the main model use
# the same complete cases; the column with the previous M4 variables uses its own.
occ_reasons <- list()
occ_numeric <- list()
occ_cell <- function(dd, covs, stratum, column) {
  fail <- function(reason) {
    occ_reasons[[length(occ_reasons) + 1L]] <<- tibble(stratum, column, reason)
    log_run("occupation", stratum, column, NE, reason)
    NE
  }
  n_phys <- sum(dd$occupation == "Physician")
  if (nrow(dd) < 40 || sum(dd$sev_main) < 8 || n_phys < 5)
    return(fail(sprintf("Threshold not met: n=%d, events=%d, physicians=%d (require 40, 8, 5)",
                        nrow(dd), sum(dd$sev_main), n_phys)))
  if (!"Nurse" %in% levels(dd$occupation)) return(fail("Nurse reference missing"))
  if (all(dd$sev_main == 1)) return(fail("All reports are severe"))
  covs <- Filter(function(nm) length(unique(dd[[nm]])) >= 2, covs)
  empty <- no_event_levels(dd, c("occupation", covs))
  if (length(empty)) return(fail(paste("No severe outcome in a level of", paste(empty, collapse = ", "))))
  tryCatch(withCallingHandlers({
    m <- fit_mp(reformulate(c("occupation", covs), "sev_main"), dd)
    check_fit(m)
    tr <- tidy_rr(m) %>% filter(term == "occupationPhysician")
    if (nrow(tr) != 1 || any(!is.finite(c(tr$estimate, tr$conf.low, tr$conf.high))) || tr$conf.low <= 0)
      stop("Physician estimate unavailable")
    occ_numeric[[length(occ_numeric) + 1L]] <<- tibble(stratum, column, n = nrow(dd),
      events = sum(dd$sev_main), physicians = n_phys, nurses = sum(dd$occupation == "Nurse"),
      parameters = length(coef(m)), estimate = tr$estimate, conf.low = tr$conf.low, conf.high = tr$conf.high)
    pr_cell(tr$estimate, tr$conf.low, tr$conf.high)
  }, warning = function(w) {
    log_run("occupation", stratum, column, "warning", conditionMessage(w))
    invokeRestart("muffleWarning")
  }), error = function(e) fail(paste("Model error:", conditionMessage(e))))
}
occ_steps <- list(Crude = character(), `+ age + setting` = c("age_grp", "setting"),
  `+ incident category` = c("age_grp", "setting", "concept"),
  `+ report year` = c("age_grp", "setting", "concept", "year_f"))
occ_previous <- c(occ_steps[["+ report year"]], setdiff(M_BLOCK4, "occupation"))
s4 <- bind_rows(lapply(c("All categories", CATEGORY_ORDER), function(st) {
  overall <- st == "All categories"
  src <- if (overall) coh else filter(coh, concept == st)
  dd <- model_cases(src, "sev_main", "occupation", occ_steps[["+ report year"]])
  prev <- model_cases(src, "sev_main", "occupation", occ_previous)
  row <- list(`Incident category` = st, n = nrow(dd), Events = sum(dd$sev_main))
  for (col in names(occ_steps)) row[[col]] <-
    if (!overall && col == "+ incident category") "Not applicable" else occ_cell(dd, occ_steps[[col]], st, col)
  row[["n (previous M4 variables)"]] <- nrow(prev)
  row[["Events (previous M4 variables)"]] <- sum(prev$sev_main)
  row[["+ previous M4 variables"]] <- occ_cell(prev, occ_previous, st, "+ previous M4 variables")
  tibble::as_tibble(row)
}))
save_table(s4, "TableS4_physician_PR", "Severe outcomes for physicians versus nurses as the first involved staff member",
  paste("Cells show PR (95% CI) from modified Poisson regression with robust standard errors. Nurse is the reference.",
        "Reports with other staff stay in the model as a third level. PR = prevalence ratio. CI = confidence interval.",
        "Columns add covariates from left to right. The columns up to report year use one complete-case sample.",
        "The last column adds the remaining variables of the previous main model and uses its own complete-case sample.",
        "Not applicable marks adjustment for category within a single category. A covariate with one value in a stratum was omitted.",
        "Not estimable marks fewer than 40 reports, 8 severe outcomes or 5 physician reports, a covariate level without severe outcomes, or a failed model.",
        "Estimates describe differences among submitted reports and should not be interpreted as effects of occupation."))
write_cells(if (length(occ_reasons)) bind_rows(occ_reasons) else
  tibble(stratum = character(), column = character(), reason = character()), "check_TableS4_not_estimable")
if (length(occ_numeric))
  write.csv(bind_rows(occ_numeric), out_file("check_TableS4_numeric.csv"), row.names = FALSE)

# Recorded grades, and outcomes by the main definition
settings <- c("NICU", "ICU", "CCU")
grade_labels <- c("Death", "High disability", "Low disability", "No disability", "No harm")
s1 <- bind_rows(lapply(settings, function(st) {
  dd <- coh %>% filter(setting == st)
  den <- sum(!is.na(dd$harm))
  row <- list(Setting = st)
  for (i in 1:5) {
    k <- sum(dd$harm == i, na.rm = TRUE)
    row[[grade_labels[i]]] <- if (den) sprintf("%d (%.1f%%)", k, 100*k/den) else "0 (—)"
  }
  row[["Harm grade missing, n"]] <- sum(is.na(dd$harm))
  row[["Treatment grade missing, n"]] <- sum(is.na(dd$treat))
  row[["Total, n"]] <- nrow(dd)
  row[["Undetermined severity, n"]] <- sum(is.na(dd$sev_main))
  tibble::as_tibble(row)
}))
save_table(s1, "TableS1_harm_grade_by_setting", "Harm grades by care setting",
  "All ages. Harm grades are n (%) among reports with known harm grade. Missing counts use original grades.")
outcomes <- function(data) {
  data %>% summarise(total = n(), undetermined = sum(is.na(sev_main)),
    determined = sum(!is.na(sev_main)), severe = sum(sev_main, na.rm = TRUE),
    deaths = sum(death_i), harm_known = sum(!is.na(harm)), .groups = "drop") %>%
    mutate(`Severe %` = ifelse(determined == 0, "—", sprintf("%.1f", 100 * severe / determined)),
           `Death %` = ifelse(harm_known == 0, "—", sprintf("%.1f", 100 * deaths / harm_known))) %>%
    rename(`harm grade known` = harm_known)
}
s2 <- coh %>% filter(!is.na(main_grp), !is.na(concept)) %>%
  mutate(Category = factor(concept, levels = CATEGORY_ORDER), Setting = factor(setting, levels = settings),
         Group = factor(main_grp, levels = levels(coh$main_grp))) %>%
  group_by(Category, Setting, Group, .drop = FALSE) %>% outcomes()
rate_note <- "Severe % uses reports with determined severity and Death % uses reports with a known harm grade."
save_table(s2, "TableS2_severity_by_category_setting", "Outcomes by incident category and care setting", rate_note)
s3 <- coh %>% filter(!is.na(occupation), !is.na(concept)) %>%
  mutate(Category = factor(concept, levels = CATEGORY_ORDER)) %>%
  group_by(occupation, Category, .drop = FALSE) %>% outcomes() %>% select(-deaths, -`harm grade known`, -`Death %`)
save_table(s3, "TableS3_severity_by_occupation_category",
           "Severe outcomes by occupation and incident category", paste("All ages.", rate_note))

save_plot <- function(p, stem, width, height) {
  ggsave(out_file(paste0(stem, ".png")), p, width = width, height = height, dpi = 300)
  tryCatch(ggsave(out_file(paste0(stem, ".svg")), p, width = width, height = height),
    error = function(e) log_run(stem, "svg skipped (svglite?)", conditionMessage(e)))
}
fmt_n <- function(x) formatC(x, format = "d", big.mark = ",")
age_counts <- function(x) {
  counts <- table(factor(x$age_grp, levels = ages))
  paste(paste(ages, fmt_n(counts), sep = ": "), collapse = ", ")
}
node <- function(label, x) {
  paste0(label, "\nn = ", fmt_n(nrow(x)), "\nSevere ", fmt_n(sum(x$sev_main, na.rm = TRUE)),
         ", recorded deaths ", fmt_n(sum(x$death_i)), "\n", age_counts(x))
}
lost_harm <- filter(known, is.na(harm))
lost_treat <- filter(known, harm %in% 2:3, is.na(treat_adj))
lost_cov <- filter(known, !is.na(sev_main), is.na(setting) | is.na(concept) | is.na(year_f))
unknown <- sum(is.na(known$sev_main))
excluded <- c(sum(!df$crit), sum(is.na(coh$age_grp)), unknown + nrow(lost_cov))
stopifnot(unknown == nrow(lost_harm) + nrow(lost_treat),
  all(-diff(c(nrow(df), nrow(coh), nrow(known), nrow(main$data))) == excluded))
nodes <- c(paste0("All reports, 2013-2024\nn = ", fmt_n(nrow(df)), "\n", age_counts(df)),
           node("Intensive-care cohort", coh), node("Known age group", known),
           node("Included in the main model", main$data))
exclusions <- c(paste("Outside intensive care, n =", fmt_n(excluded[1])),
  paste("Age group missing, n =", excluded[2]),
  paste0("Undetermined severity, n = ", unknown,
    "\n\nHarm grade missing, n = ", nrow(lost_harm), "\n", age_counts(lost_harm),
    "\n\nResidual disability possible with\ntreatment grade missing, n = ", nrow(lost_treat),
    "\n", age_counts(lost_treat),
    if (nrow(lost_cov)) paste0("\nMissing covariates, n = ", nrow(lost_cov)) else ""))
flow <- flow_diagram(nodes, exclusions, main_w = 7, excl_w = 7, text_size = 3.3, gap_v = 1)
save_plot(flow, "Figure1_flow", 11, 9)

MIN_N <- 5
metric_by <- function(data, grp_label) {
  data %>% group_by(setting, .drop = FALSE) %>%
    summarise(total = n(), determined = sum(!is.na(sev_main)), graded = sum(!is.na(treat)), harm_known = sum(!is.na(harm)),
      `Severe outcome %` = 100 * mean(sev_main, na.rm = TRUE),
      `Recorded death %` = 100 * mean(harm == 1, na.rm = TRUE),
      # Only some reports were adjudicated, so this percentage uses the recorded grades.
      `Intensive treatment %` = 100 * mean(treat == 3, na.rm = TRUE),
      .groups = "drop") %>% mutate(grp = grp_label)
}
sec3 <- filter(coh, !is.na(setting))
blocks <- bind_rows(
  metric_by(sec3,                      "All ages"),
  metric_by(sec3 %>% filter(ped),      "Children (0-19)"),
  metric_by(sec3 %>% filter(adult),    "Adults (20-59)")
)
long <- blocks %>%
  pivot_longer(c(`Severe outcome %`, `Recorded death %`, `Intensive treatment %`),
               names_to = "metric", values_to = "value") %>%
  mutate(n = case_when(metric == "Severe outcome %" ~ determined,
                       metric == "Intensive treatment %" ~ graded, TRUE ~ harm_known),
         value = ifelse(is.nan(value), NA_real_, value),
         value   = ifelse(n < MIN_N, NA_real_, value),   # leave cells with few reports blank
         setting = factor(setting, levels = c("NICU", "ICU", "CCU")),
         grp     = factor(grp, levels = c("All ages", "Children (0-19)", "Adults (20-59)")),
         metric  = factor(metric, levels = c("Severe outcome %", "Recorded death %", "Intensive treatment %")))

dodge <- position_dodge(width = 0.75, preserve = "single")
fig <- ggplot(long, aes(setting, value, fill = grp)) +
  geom_col(position = dodge, width = 0.68, colour = "grey30", linewidth = 0.2, na.rm = TRUE) +
  geom_text(aes(label = ifelse(is.na(value), "", sprintf("%.1f\n(%d)", value, n))),
            position = dodge, vjust = -0.25, size = 2.2, lineheight = 0.82, na.rm = TRUE) +
  facet_wrap(~ metric, nrow = 1, scales = "free_y") +
  scale_fill_manual(values = c("All ages" = "#999999",
                               "Children (0-19)" = "#D55E00",
                               "Adults (20-59)" = "#0072B2"),
                    name = "Age group") +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.18))) +
  labs(x = "Setting", y = "Percent",
       caption = "Parentheses show the number of reports with a known value for each measure") +
  theme_bw(base_size = 11) +
  theme(panel.grid.major.x = element_blank(),
        legend.position = "bottom",
        legend.title = element_text(size = 10),
        legend.text = element_text(size = 9),
        legend.margin = margin(t = 0, b = 0))

save_plot(fig, "Figure2_setting_casemix", 10, 5.6)
hm <- coh %>%
  filter(!is.na(concept), !is.na(main_grp), !is.na(setting)) %>%
  mutate(grp = factor(ifelse(ped, "Children (0-19)", "Adults (20-59)"),
                      levels = c("Children (0-19)", "Adults (20-59)")),
         setting = factor(as.character(setting), levels = c("NICU", "ICU", "CCU"))) %>%
  group_by(grp, setting, concept, .drop = FALSE) %>%
  summarise(n = sum(!is.na(sev_main)), rate = 100 * mean(sev_main, na.rm = TRUE), .groups = "drop") %>%
  mutate(concept = factor(concept, levels = c("Other", "Medication", "Treatment/procedure", "Medical devices", "Drain/tube")))

pA <- ggplot(hm, aes(setting, concept, fill = ifelse(n < MIN_N, NA_real_, rate))) +
  geom_tile(colour = "white", linewidth = 0.4) +
  geom_text(aes(label = ifelse(n == 0, "—\n(n=0)",
                             ifelse(n < MIN_N, sprintf("(n=%d)", n), sprintf("%.0f%%\n(n=%d)", rate, n))),
                colour = n >= MIN_N & rate > 45), size = 2.7) +
  scale_colour_manual(values = c("TRUE" = "white", "FALSE" = "black"), na.value = "black", guide = "none") +
  scale_fill_gradient(low = "#FFF5EB", high = "#7F2704", name = "Severe %", na.value = "grey90") +
  facet_wrap(~ grp) +
  labs(caption = "n = reports with determined severity",
       x = "Setting", y = "Incident category") +
  theme_bw(base_size = 11) +
  theme(panel.grid = element_blank())

save_plot(pA, "Figure3_heatmap", 9, 4.8)

panel_data <- function(res, label) {
  res$long %>% filter(term == age_terms[1]) %>%
    mutate(panel = label, cell = pr_cell(estimate, conf.low, conf.high))
}
pdat <- bind_rows(panel_data(main, "A. Whole cohort\nAges 0-19 vs 20-59"),
                  panel_data(strict, "B. NICU excluded\nPICU equivalent vs ages 20-59"))
fig4 <- ggplot(pdat, aes(estimate, model)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), orientation = "y",
                width = 0.16, colour = "#0072B2", na.rm = TRUE) +
  geom_point(size = 2.8, colour = "#0072B2", na.rm = TRUE) +
  geom_text(aes(x = coalesce(estimate, 1), label = cell), vjust = -1.05, size = 2.8) +
  facet_wrap(~ panel, nrow = 1) +
  scale_y_discrete(limits = rev(names(steps)), labels = steps) +
  scale_x_log10(expand = expansion(mult = 0.35)) +
  labs(x = "Prevalence ratio (log scale)", y = NULL) +
  theme_bw(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        axis.text.y = element_text(hjust = 0))
save_plot(fig4, "Figure4_sequential_PR", 10, 5.6)
