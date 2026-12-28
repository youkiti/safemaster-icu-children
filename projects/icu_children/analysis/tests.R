# Self-tests of the outcome definitions and of the reader of the adjudication file.
# No report data are needed. Run from the repository root.
FUNCTIONS_ONLY <- TRUE
source("projects/icu_children/analysis/derive_cohort.R")
rm(FUNCTIONS_ONLY)

# Every combination of harm grade (rows) and treatment grade (1, 2, 3, missing).
h <- rep(c(1:5, NA_integer_), each = 4)
treatment <- rep(c(1:3, NA_integer_), 6)
stopifnot(
  identical(sev_or(h, treatment), as.integer(c(
    1,1,1,1, 0,0,1,NA, 0,0,1,NA, 0,0,0,0, 0,0,0,0, NA,NA,NA,NA))),
  identical(sev_and(h, treatment), as.integer(c(
    0,0,1,NA, 0,0,1,NA, 0,0,1,NA, 0,0,0,0, 0,0,0,0, 0,0,NA,NA))),
  identical(sev_harm(h), rep(c(1L,1L,1L,0L,0L,NA_integer_), each = 4)),
  identical(apply_adjudication(c(NA, NA, 1L, NA),
    c("intensive", "not_intensive", "undeterminable", NA)), c(3L,2L,1L,NA)),
  identical(needs_adjudication(c(2,3,2,3,1,NA,2), c(NA,NA,1,NA,NA,NA,NA),
    c("2","2","2","1","2","2",NA)), c(TRUE,TRUE,FALSE,FALSE,FALSE,FALSE,FALSE))
)

x <- data.frame(case_id = c("003", "001", "002"), judgment = JUDGMENTS)
check_file <- function(rows) {
  path <- tempfile()
  on.exit(unlink(path))
  write.csv(rows, path, row.names = FALSE, quote = FALSE)
  read_adjudication(path, c("001", "002", "003"))
}
stopifnot(identical(check_file(x), setNames(JUDGMENTS, x$case_id)))
expect_error <- function(rows, message) {
  got <- try(check_file(rows), silent = TRUE)
  stopifnot(inherits(got, "try-error"), grepl(message, got, fixed = TRUE))
}
expect_error(x[-1, ], "IDs: 0/1/0")
expect_error(rbind(x, x[1, ]), "IDs: 1/0/0")
expect_error(rbind(x, data.frame(case_id = "004", judgment = "intensive")), "IDs: 0/0/1")
expect_error(transform(x, judgment = "?"), "Unknown judgments: 3")
expect_error(transform(x, judgment = ""), "Unknown judgments: 3")
expect_error(cbind(x, note = "a"), "Expected the columns")

# The published judgments: no duplicated ID and no unknown judgment.
published <- read.csv("projects/icu_children/adjudication/adjudication.csv", colClasses = "character")
labels_pub <- read_adjudication("projects/icu_children/adjudication/adjudication.csv", published$case_id)
stopifnot(identical(as.vector(table(factor(labels_pub, JUDGMENTS))), c(60L, 33L, 6L)))
cat("OK\n")
