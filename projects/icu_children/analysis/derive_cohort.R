# Outcome definitions, narrative adjudication and the intensive-care cohort.
# tests.R sets FUNCTIONS_ONLY <- TRUE to load the functions without the data.
#
# --adjudication <file>   apply the judgments in <file> (columns case_id and judgment)

# Reports to adjudicate: residual disability possible, treatment grade missing, and the
# reporter stated that no medical act was performed (code 2).
needs_adjudication <- function(harm, treat, performed) {
  harm %in% 2:3 & is.na(treat) & performed %in% "2"
}

apply_adjudication <- function(treat, label) {
  treat[label %in% "intensive"] <- 3L
  treat[label %in% "not_intensive"] <- 2L
  treat
}

# Main definition: death, or possible residual disability with intensive treatment.
# NA means that the severity cannot be determined.
sev_or <- function(harm, treat) {
  as.integer(harm == 1 | (harm %in% 2:3 & treat == 3))
}

# Intensive treatment required for every severe outcome, including death.
sev_and <- function(harm, treat) {
  as.integer(harm <= 3 & treat == 3)
}

# Harm only: death or possible residual disability, whatever the treatment.
sev_harm <- function(harm) as.integer(harm <= 3)

JUDGMENTS <- c("intensive", "not_intensive", "undeterminable")

# ids: the reports that must be judged, each exactly once.
read_adjudication <- function(path, ids) {
  x <- read.csv(path, fileEncoding = "UTF-8-BOM", colClasses = "character",
                check.names = FALSE, na.strings = NULL)
  if (!identical(names(x), c("case_id", "judgment")))
    stop("Expected the columns case_id and judgment")
  counts <- c(sum(duplicated(x$case_id)), sum(!ids %in% x$case_id), sum(!x$case_id %in% ids))
  if (any(counts > 0)) stop("Duplicate/missing/unexpected IDs: ", paste(counts, collapse = "/"))
  bad <- sum(!x$judgment %in% JUDGMENTS)
  if (bad) stop("Unknown judgments: ", bad)
  setNames(x$judgment, x$case_id)
}

if (!isTRUE(get0("FUNCTIONS_ONLY", ifnotfound = FALSE))) {
  source("projects/icu_children/analysis/prep.R")
  args <- commandArgs(trailingOnly = TRUE)
  opt <- which(args == "--adjudication")
  if (length(opt) > 1 || any(opt == length(args))) stop("Expected one adjudication path")
  ids <- d[["事例ID"]]
  stopifnot(!anyNA(ids), all(nzchar(trimws(ids))), !anyDuplicated(ids))
  coh <- df %>% mutate(case_id = ids, performed = d[["医療の実施の有無"]],
    harm = match(jiko, 1:5), treat = match(chiryo, 1:3),   # the "unknown" codes 6 and 4 become NA
    needs_adj = needs_adjudication(harm, treat, performed),
    sev_noadj = sev_or(harm, treat), year_f = factor(year)) %>% filter(crit)
  # Expected counts for data version r19. A difference means that the input is not the same.
  if (PROD) stopifnot(nrow(coh) == 2835, sum(coh$needs_adj) == 99,
    sum(is.na(coh$sev_noadj)) == 226, sum(is.na(coh$harm)) == 108,
    sum(coh$harm %in% 2:3 & is.na(coh$treat)) == 118)

  ADJ_STATUS <- "not_applied"
  coh$adj_label <- rep(NA_character_, nrow(coh))
  if (length(opt)) {
    labels_adj <- read_adjudication(args[opt + 1], coh$case_id[coh$needs_adj])
    if (PROD) stopifnot(identical(as.vector(table(factor(labels_adj, JUDGMENTS))), c(60L, 33L, 6L)))
    coh$adj_label <- unname(labels_adj[coh$case_id])
    ADJ_STATUS <- "applied"
  }
  coh <- coh %>% mutate(treat_adj = apply_adjudication(treat, adj_label),
    sev_main = sev_or(harm, treat_adj), sev_and3 = sev_and(harm, treat_adj),
    sev_harm3 = sev_harm(harm), sev_all1 = coalesce(sev_main, 1L),
    sev_all0 = coalesce(sev_main, 0L))
}
