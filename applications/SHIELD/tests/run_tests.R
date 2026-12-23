#!/usr/bin/env Rscript
## =============================================================================
## SHIELD test runner
## -----------------------------------------------------------------------------
## Usage, from the repo root:
##
##   Rscript applications/SHIELD/tests/run_tests.R              # everything
##   Rscript applications/SHIELD/tests/run_tests.R static       # static tier only
##   Rscript applications/SHIELD/tests/run_tests.R unit         # static + unit
##   Rscript applications/SHIELD/tests/run_tests.R integration  # everything
##   Rscript applications/SHIELD/tests/run_tests.R --filter=spline
##
## Tiers, cheapest first:
##
##   static       parses every file, checks cross-file wiring and source hygiene.
##                Needs nothing but R. Runs in about a second.
##   unit         numerical contracts of the self-contained functions (spline
##                priors, doxy efficacy, pairing maths, base parameters).
##                Needs jheem2 and the `distributions` package. A few seconds.
##   integration  builds the specification, runs the engine, scores the
##                likelihoods, runs an intervention. Needs the cached data
##                managers. Two to three minutes.
##
## Environment variables:
##
##   JHEEM_SYPHILIS_MANAGER_TAG   manager release tag to test against;
##                                "latest" is the last promoted one you downloaded.
##   SHIELD_TEST_SKIP_SLOW=true   skip the engine and intervention runs.
##
## Known findings: the suite documents existing problems, so some tests fail
## on master. known_failures.txt lists them, one per line, each with the reason
## it is still there:
##
##   test file | test | detail  # why it is known
##
## "*" matches any text, so "test file | test | *" covers all of one test's
## failures. It does not cover an error: a listed test that starts crashing fails
## the run, unless a line names that error ("test file | test | error: message").
## A run fails when it finds something not listed, or when a line has no reason.
## A listed finding that does not appear is reported, not failed: some depend on
## what the run could load. When a fix removes one, delete its line.
##
##   --update-known   add this run's new findings to known_failures.txt, for you
##                    to give each a reason
##   --strict         ignore the list: any failure or error fails the run
##   --must-run="test file | test"
##                    fail if this test was skipped or never reached; repeat it
##                    for more tests. CI uses it where the inputs are always there.
##
## Exit status is 0 when every failure and error is listed, 1 otherwise. Skips
## are not failures, except with --must-run: a tier whose inputs are missing
## reports why and is not counted against you.
## =============================================================================

suppressMessages(library(testthat))

## Show every finding. The default caps the report at 10 failures, which on a
## suite written to document existing problems hides most of them.
options(testthat.progress.max_fails = 500)

args <- commandArgs(trailingOnly = TRUE)
tier <- "all"
filter <- NULL
update.known <- "--update-known" %in% args
strict <- "--strict" %in% args
must.run <- sub("^--must-run=", "", args[startsWith(args, "--must-run=")])

for (a in args) {
    if (grepl("^--filter=", a)) {
        filter <- sub("^--filter=", "", a)
    } else if (a %in% c("static", "unit", "integration", "all")) {
        tier <- a
    } else if (!grepl("^--", a)) {
        filter <- a
    }
}

## Locate the suite regardless of where the runner was invoked from.
this.file <- local({
    cmd <- commandArgs(trailingOnly = FALSE)
    path <- sub("^--file=", "", cmd[grepl("^--file=", cmd)])
    if (length(path)) normalizePath(path) else NULL
})
tests.dir <- if (!is.null(this.file)) dirname(this.file) else "applications/SHIELD/tests"
testthat.dir <- file.path(tests.dir, "testthat")

if (is.null(filter)) {
    filter <- switch(tier,
                     static      = "^static",
                     unit        = "^(static|unit)",
                     integration = NULL,
                     all         = NULL)
}

cat("SHIELD test suite\n")
cat("  tier:   ", tier, "\n", sep = "")
cat("  filter: ", if (is.null(filter)) "(none)" else filter, "\n", sep = "")
cat("  dir:    ", testthat.dir, "\n\n", sep = "")

started <- Sys.time()
## SummaryReporter caps its report at 10 findings by default; on a suite
## written to document existing problems that hides most of them.
results <- test_dir(testthat.dir,
                    filter = filter,
                    reporter = SummaryReporter$new(max_reports = 500L),
                    stop_on_failure = FALSE)
elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))

df <- as.data.frame(results)
n.failed  <- sum(df$failed)
n.error   <- sum(df$error)
n.skipped <- sum(df$skipped)
n.passed  <- sum(df$passed)

cat("\n", strrep("=", 70), "\n", sep = "")
cat(sprintf("passed %d | failed %d | errors %d | skipped %d | %.0fs\n",
            n.passed, n.failed, n.error, n.skipped, elapsed))

## Report what the bootstrap could not provide, so a wall of skips is
## self-explanatory rather than mysterious.
if (exists("SHIELD.TEST.ENV") && n.skipped > 0) {
    summary.df <- shield.test.tier.summary()
    unavailable <- summary.df$stage[!summary.df$available]
    if (length(unavailable)) {
        cat("\nUnavailable bootstrap stages (these cause the skips):\n")
        for (s in unavailable) {
            cat("  ", s, ": ", SHIELD.TEST.ENV[[paste0(s, ".message")]], "\n", sep = "")
        }
    }
    if (!is.null(SHIELD.TEST.ENV$jheem2.clone.error)) {
        cat("\njheem2: using the ", SHIELD.TEST.ENV$jheem2.source,
            " because the clone did not source (",
            SHIELD.TEST.ENV$jheem2.clone.error, ").\n", sep = "")
    }
}
cat(strrep("=", 70), "\n", sep = "")

## ---- Known findings ----
## One line per finding: "test file | test" and a detail where there is one, for
## failures and errors.
## testthat's comparison lines differ between versions (3.2 and 3.3 word them
## differently), so only the test's own info text is kept, without the
## checkout's path.
finding.lines <- function(results, repo.root) {
    roots <- unique(c(repo.root, normalizePath(repo.root, mustWork = FALSE)))
    out <- character()
    for (r in results) {
        for (e in r$results) {
            test <- paste(basename(r$file), r$test, sep = " | ")
            if (inherits(e, "expectation_error")) {
                ## The error itself, without testthat's "Error in `call`:" prefix.
                message <- gsub("\\s+", " ", conditionMessage(e))
                message <- sub("^Error( in `.*?`)?:\\s*", "", message, perl = TRUE)
                out <- c(out, paste0(test, " | error: ", message))
                next
            }
            if (!inherits(e, "expectation_failure")) next
            lines <- strsplit(conditionMessage(e), "\n", fixed = TRUE)[[1]]
            for (root in roots) lines <- gsub(paste0(root, "/"), "", lines, fixed = TRUE)
            lines <- trimws(lines)
            ## "file.R: detail" keeps the file: R shortens long paths in parse errors.
            lines <- sub("^(\\S[^:]*\\.[Rr]): .*$", "\\1", lines)
            lines <- lines[nzchar(lines) & !grepl("`", lines, fixed = TRUE) &
                           !grepl("^(Expected |Differences?:|Actual( [a-z]+)*:)", lines) &
                           !grepl(" has length [0-9]+, not length [0-9]+\\.$| is not (strictly )?(less|more) than | not (equal|identical) to ", lines) &
                           !grepl(" is not (TRUE|FALSE)$", lines)]
            ## A heading ("files that do not parse:") is not a finding.
            if (!all(endsWith(lines, ":"))) lines <- lines[!endsWith(lines, ":")]
            out <- c(out, if (length(lines)) paste(test, lines, sep = " | ") else test)
        }
    }
    unique(out)
}

known.file <- file.path(tests.dir, "known_failures.txt")
read.known <- function() {
    if (!file.exists(known.file)) return(character())
    lines <- trimws(readLines(known.file, warn = FALSE))
    lines[nzchar(lines) & !startsWith(lines, "#")]
}
## "test file | test | *" also covers a finding that has no detail. An error is
## only covered by a line that names it, so "*" cannot hide a new crash.
matches.known <- function(found, line) {
    names.error <- grepl(" \\| error: .*[^* ]", line)
    pattern <- gsub("([][\\\\.|(){}^$+?])", "\\\\\\1", line)
    pattern <- gsub("*", ".*", pattern, fixed = TRUE)
    hit <- grepl(paste0("^", pattern, "$"), found) |
        (endsWith(line, " | *") & found == sub(" | *", "", line, fixed = TRUE))
    hit & (names.error | !grepl(" | error: ", found, fixed = TRUE))
}
test.of <- function(lines) sub("^([^|]*\\|[^|]*) \\|.*$", "\\1", paste0(lines, " |"))

repo.root <- if (exists("SHIELD.TEST.ENV") && !is.null(SHIELD.TEST.ENV$repo.root))
    SHIELD.TEST.ENV$repo.root else normalizePath(file.path(tests.dir, "..", "..", ".."))
found <- finding.lines(results, repo.root)
listed <- read.known()
known <- trimws(sub("\\s#\\s.*$", "", listed))
no.reason <- listed[!grepl("\\s#\\s+\\S", listed)]
## A listed finding counts as gone only if its test ran and was not skipped.
ran <- paste(df$file, df$test, sep = " | ")[!df$skipped]
covered <- logical(length(found))
seen <- logical(length(known))
for (i in seq_along(known)) {
    hit <- matches.known(found, known[i])
    covered <- covered | hit
    seen[i] <- any(hit)
}
new <- found[!covered]
not.run <- setdiff(must.run, ran)
gone <- known[test.of(known) %in% ran & !seen]

if (update.known) {
    cat(paste0(new, "\n"), file = known.file, sep = "", append = TRUE)
    cat("Added ", length(new), " findings to ", known.file,
        if (length(new)) ". Give each a reason: \"  # why it is known\"", "\n", sep = "")
    no.reason <- c(no.reason, new)
    new <- character()
}

if (!strict) {
    cat(sprintf("\nKnown findings: %d of %d listed seen in tests that ran\n",
                sum(seen), sum(test.of(known) %in% ran)))
    if (length(new)) {
        cat("\nNEW findings (not in known_failures.txt):\n")
        cat(paste0("  ", new, "\n"), sep = "")
    }
    if (length(gone)) {
        cat("\nListed findings not seen in tests that ran (fixed, changed, or not reachable",
            "here); if a fix removed one, delete its line:\n")
        cat(paste0("  ", gone, "\n"), sep = "")
    }
    if (length(no.reason)) {
        cat("\nLines in known_failures.txt with no reason (add \"  # why it is known\"):\n")
        cat(paste0("  ", no.reason, "\n"), sep = "")
    }
}

if (length(not.run)) {
    cat("\nTests that must run here but were skipped or never reached:\n")
    cat(paste0("  ", not.run, "\n"), sep = "")
}

failed <- if (strict) n.failed + n.error > 0 else length(new) + length(no.reason) > 0
quit(status = if (failed || length(not.run)) 1L else 0L)
