# The HIV models' data_managers.csv files: their rules, which one source_code.R reads, and what it
# loads because of it.
# No data, jheem2 or network. (SHIELD's use of the same reader is tested in
# applications/SHIELD/tests/test-manager-selection.R.)
# Run from the repository root: Rscript commoncode/tests/test_declared_data_managers.R
source("commoncode/declared_data_managers.R")
csv <- "applications/EHE/data_managers.csv"
files <- c("hiv-surveillance" = "surveillance.manager.rdata", census = "census.manager.rdata")
header <- "name,file,release"
write.csv.lines <- function(...) { path <- tempfile(fileext = ".csv"); writeLines(c(...), path); path }
hiv <- function(release) paste0("hiv-surveillance,surveillance.manager.rdata,", release)
census <- function(release) paste0("census,census.manager.rdata,", release)
expect.error <- function(expr, pattern) {
    message <- tryCatch({ force(expr); NULL }, error = conditionMessage)
    if (is.null(message) || !grepl(pattern, message, fixed = TRUE))
        stop("expected an error containing '", pattern, "', got: ", if (is.null(message)) "no error" else message)
}

# The rules: latest (either spelling) is NULL; anything else is the release itself
read <- function(...) declared.data.managers(write.csv.lines(...), files, latest.aliases = TRUE)
both.latest <- list("hiv-surveillance" = NULL, census = NULL)
stopifnot(identical(read(header, hiv("hiv-surveillance-manager-latest"), census("census-manager-latest")), both.latest),
          identical(read("# a comment", header, census("unpinned"), "", hiv("unpinned")), both.latest),
          identical(read(header, hiv("hiv-surveillance-manager-v2026.12.02"), census("census-manager-latest")),
                    list("hiv-surveillance" = "hiv-surveillance-manager-v2026.12.02", census = NULL)))
expect.error(read(header, census("census-manager-latest")), "does not list hiv-surveillance")
expect.error(read(header, hiv(""), census("unpinned")), "'hiv-surveillance' has no release")
expect.error(read(header, "hiv-surveillance,syphilis.manager.rdata,unpinned", census("unpinned")), "must be surveillance.manager.rdata")
expect.error(declared.data.managers(tempfile(), files), "does not exist")
# Without latest.aliases (SHIELD), only "unpinned" means latest
stopifnot(identical(declared.data.managers(write.csv.lines(header, census("census-manager-latest")), files["census"]),
                    list(census = "census-manager-latest")))
# The committed files are readable (their releases are a scientific choice, not tested here)
invisible(declared.data.managers(csv, files, latest.aliases = TRUE))
invisible(declared.data.managers("applications/EHE26/data_managers.csv", files, latest.aliases = TRUE))

# source_code.R's manager block, evaluated as written with a stand-in loader
expressions <- parse("source_code.R")
text <- vapply(expressions, function(e) paste(deparse(e), collapse = " "), "")
block <- expressions[grepl("declared_data_managers.R|HIV.DATA.MANAGERS", text)]
stopifnot(length(block) == 6L)
# named: an analysis's own csv, set in HIV.DATA.MANAGERS.CSV; EHE's then names other releases, so
# the loads show which file was read
run.block <- function(releases, in.memory = list(), named = NULL, write.named = TRUE) {
    root <- tempfile("root"); here <- file.path(root, "jheem_analyses")
    dir.create(file.path(here, "applications/EHE"), recursive = TRUE); dir.create(file.path(here, "commoncode"))
    file.copy("commoncode/declared_data_managers.R", file.path(here, "commoncode"))
    ehe <- if (is.null(named)) releases else c("hiv-surveillance-manager-v2000.01.01", "census-manager-v2000.01.01")
    writeLines(c(header, hiv(ehe[[1]]), census(ehe[[2]])), file.path(here, csv))
    env <- new.env(parent = globalenv()); loads <- character(); warned <- character()
    if (!is.null(named)) {
        env$HIV.DATA.MANAGERS.CSV <- file.path("../jheem_analyses", named)
        dir.create(file.path(here, dirname(named)), recursive = TRUE, showWarnings = FALSE)
        if (write.named) writeLines(c(header, hiv(releases[[1]]), census(releases[[2]])), file.path(here, named))
    }
    env$source <- function(file) sys.source(file, envir = env)
    env$exists <- function(x, ...) if (x %in% c("SURVEILLANCE.MANAGER", "CENSUS.MANAGER")) !is.null(env[[x]]) else base::exists(x, envir = env, ...)
    env$get.data.manager.provenance <- function(manager) manager
    env$load.data.manager.from.cache <- function(file, set.as.default, offline = FALSE, release.tag = NULL) {
        loads <<- c(loads, paste(file, set.as.default, if (is.null(release.tag)) "latest" else release.tag)); list(release = "loaded") }
    for (name in names(in.memory))
        env[[name]] <- if (is.list(in.memory[[name]])) in.memory[[name]] else list(release = in.memory[[name]], modified = FALSE)
    old <- setwd(here); on.exit(setwd(old))
    withCallingHandlers(utils::capture.output(for (e in block) eval(e, env)),
                        warning = function(w) { warned <<- c(warned, conditionMessage(w)); invokeRestart("muffleWarning") })
    list(loads = loads, warned = warned)
}
latest <- c("hiv-surveillance-manager-latest", "census-manager-latest")
dated <- c("hiv-surveillance-manager-v2026.12.02", "census-manager-v2026.11.05")
loaded <- function(x) list(SURVEILLANCE.MANAGER = x[[1]], CENSUS.MANAGER = x[[2]])
# On latest: the same two calls as before the file existed, with no release named
stopifnot(identical(run.block(latest)$loads, c("surveillance.manager.rdata TRUE latest", "census.manager.rdata FALSE latest")),
          identical(run.block(dated)$loads, paste(c("surveillance.manager.rdata TRUE", "census.manager.rdata FALSE"), dated)))
# An analysis's own csv, named in HIV.DATA.MANAGERS.CSV, is read instead of EHE's
ehe26 <- "applications/EHE26/data_managers.csv"
stopifnot(identical(run.block(latest, named = ehe26)$loads, run.block(latest)$loads),
          identical(run.block(dated, named = ehe26)$loads, run.block(dated)$loads))
expect.error(run.block(latest, named = ehe26, write.named = FALSE),
             "Cannot find '../jheem_analyses/applications/EHE26/data_managers.csv', which HIV.DATA.MANAGERS.CSV names")
# Already loaded: reused, never reloaded. On latest, silently; on a date, with a warning if it's another release
again <- run.block(latest, loaded(dated)); same <- run.block(dated, loaded(dated))
other <- run.block(dated, loaded(c("hiv-surveillance-manager-v2026.11.12", "census-manager-v2026.11.05")))
stopifnot(!length(again$loads), !length(again$warned), !length(same$loads), !length(same$warned), !length(other$loads),
          length(other$warned) == 1L,
          grepl("SURVEILLANCE.MANAGER is already loaded from hiv-surveillance-manager-v2026.11.12, not the declared hiv-surveillance-manager-v2026.12.02",
                other$warned, fixed = TRUE))
# On latest, another model's manager under the same variable (SHIELD's syphilis manager) warns; the
# same manager's file doesn't, and neither does one with no recorded file
manager <- function(release, file) list(release = release, file = file, modified = FALSE)
crossed <- run.block(latest, list(SURVEILLANCE.MANAGER = manager("syphilis-manager-v2026.12.04", "syphilis.manager.rdata"),
                                  CENSUS.MANAGER = manager("census-manager-v2026.11.05", "census.manager.rdata")))
own <- run.block(latest, list(SURVEILLANCE.MANAGER = manager("hiv-surveillance-manager-v2026.12.02", "surveillance.manager.rdata"),
                              CENSUS.MANAGER = manager("census-manager-v2026.11.05", "census.manager.rdata")))
stopifnot(!length(crossed$loads), length(crossed$warned) == 1L,
          grepl("SURVEILLANCE.MANAGER is already loaded from syphilis-manager-v2026.12.04 (syphilis.manager.rdata), not surveillance.manager.rdata",
                crossed$warned, fixed = TRUE),
          !length(own$loads), !length(own$warned))
# Without a file, latest is not checked, as before
stopifnot(is.null(check.loaded.data.manager(manager("x", "syphilis.manager.rdata"), "SURVEILLANCE.MANAGER", NULL)))
cat("declared data manager tests passed\n")
