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
stopifnot(length(block) == 4L)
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
    env$source <- function(file, ...) sys.source(file, envir = env)
    env$exists <- function(x, envir = env, ...) if (x %in% c("SURVEILLANCE.MANAGER", "CENSUS.MANAGER")) !is.null(env[[x]]) else base::exists(x, envir = envir, ...)
    env$get.data.manager.provenance <- function(manager) manager
    env$get.github.release.source <- function(file) if (file == "census.manager.rdata") list(asset = "full.census.manager.rdata")
    env$load.data.manager.from.cache <- function(file, set.as.default, offline = FALSE, release.tag = NULL) {
        loads <<- c(loads, paste(file, set.as.default, if (is.null(release.tag)) "latest" else release.tag)); list(release = "loaded") }
    for (name in names(in.memory))
        env[[name]] <- if (is.list(in.memory[[name]])) in.memory[[name]] else
            list(release = in.memory[[name]], modified = FALSE,
                 file = if (name == "CENSUS.MANAGER") "census.manager.rdata" else "surveillance.manager.rdata")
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
# Another model's manager under the same variable (SHIELD's syphilis manager) stops the load, on
# latest and on a dated release alike, before anything is loaded; the same manager doesn't
manager <- function(release, file, loaded.as = NULL) {
    m <- list(release = release, file = file, modified = FALSE)
    if (!is.null(loaded.as)) attr(m, "jheem.manager.resolution") <- list(manager = loaded.as)
    m
}
census.object <- manager("census-manager-v2026.11.05", "census.manager.rdata")
syphilis.object <- manager("syphilis-manager-v2026.12.04", "syphilis.manager.rdata", "syphilis.manager.rdata")
crossed.message <- "SURVEILLANCE.MANAGER is already loaded from syphilis-manager-v2026.12.04 (syphilis.manager.rdata), not surveillance.manager.rdata"
expect.error(run.block(latest, list(SURVEILLANCE.MANAGER = syphilis.object, CENSUS.MANAGER = census.object)), crossed.message)
expect.error(run.block(dated, list(SURVEILLANCE.MANAGER = syphilis.object, CENSUS.MANAGER = census.object)), crossed.message)
own <- run.block(latest, list(SURVEILLANCE.MANAGER = manager("hiv-surveillance-manager-v2026.12.02", "surveillance.manager.rdata"),
                              CENSUS.MANAGER = census.object))
stopifnot(!length(own$loads), !length(own$warned))
# The full census is the census: its file is the release's asset, full.census.manager.rdata, and the
# loader attaches the name it was loaded under; an object loaded before that is matched by its asset
hiv.object <- manager("hiv-surveillance-manager-v2026.12.02", "surveillance.manager.rdata", "surveillance.manager.rdata")
for (full in list(manager("full-census-manager-v2026.12.21", "full.census.manager.rdata", "census.manager.rdata"),
                  manager("full-census-manager-v2026.12.21", "full.census.manager.rdata"))) {
    reused <- run.block(latest, list(SURVEILLANCE.MANAGER = hiv.object, CENSUS.MANAGER = full))
    stopifnot(!length(reused$loads), !length(reused$warned))
}
# Loaded by hand, with load(): nothing attached, and a name and file left from the build, as real
# releases have them (older ones have no file). Another model's stops; the model's own is reused
by.hand <- function(name, file = NULL) list(name = name, file = file, modified = if (!is.null(file)) TRUE)
hiv.by.hand <- list(by.hand("surveillance.manager_section1", "surveillance.manager_section1.rdata"),
                    by.hand("surveillance.manager_section1"),
                    by.hand("surveillance.manager_section1", "surveillance.manager_11.6.26.rdata"))   # renamed by hand
syphilis.by.hand <- list(by.hand("syphilis.manager_section3", "syphilis.manager_section3.rdata"),
                         by.hand("syphilis.manager_section3"))
census.by.hand <- list(by.hand("census.manager", "census.manager_section1.rdata"),
                       by.hand("census.manager", "full.census.manager.rdata"),
                       by.hand("census.manager"), by.hand("census.manager_population1"))
for (object in syphilis.by.hand) for (releases in list(latest, dated))
    expect.error(run.block(releases, list(SURVEILLANCE.MANAGER = object, CENSUS.MANAGER = census.object)),
                 "SURVEILLANCE.MANAGER is already loaded from syphilis.manager.rdata, not surveillance.manager.rdata; to load surveillance.manager.rdata, rm(SURVEILLANCE.MANAGER) and source again")
for (hiv.one in hiv.by.hand) for (census.one in census.by.hand) {
    reused <- run.block(latest, list(SURVEILLANCE.MANAGER = hiv.one, CENSUS.MANAGER = census.one))
    stopifnot(!length(reused$loads), !length(reused$warned))
}
# Nothing says which manager it is: reused, with one warning, on latest and on a date
for (object in list(by.hand("my.manager", "my_copy.rdata"), by.hand("my.manager"), by.hand(NULL))) {
    unknown <- run.block(latest, list(SURVEILLANCE.MANAGER = object, CENSUS.MANAGER = census.object))
    unknown.dated <- run.block(dated, list(SURVEILLANCE.MANAGER = object, CENSUS.MANAGER = census.object))
    stopifnot(!length(unknown$loads), length(unknown$warned) == 1L,
              grepl("neither its file nor its name says which data manager it is; using it as surveillance.manager.rdata",
                    unknown$warned, fixed = TRUE),
              !length(unknown.dated$loads), length(unknown.dated$warned) == 1L,
              grepl("already loaded from an unrecorded release", unknown.dated$warned, fixed = TRUE))
}
# Without a file, latest is not checked, as before
stopifnot(is.null(check.loaded.data.manager(manager("x", "syphilis.manager.rdata"), "SURVEILLANCE.MANAGER", NULL)))
# One session, both orders: EHE26 loads the model through source.with.data.managers.csv() with its
# own pins, EHE without it, and the managers are removed in between, as a user would. Each load
# reads its own csv, and nothing is left set afterwards, even when a load fails.
session <- function(order) {
    root <- tempfile("root"); here <- file.path(root, "jheem_analyses")
    for (d in c("applications/EHE", "applications/EHE26", "commoncode")) dir.create(file.path(here, d), recursive = TRUE)
    file.copy("commoncode/declared_data_managers.R", file.path(here, "commoncode"))
    writeLines(c(header, hiv("hiv-surveillance-manager-v2026.12.02"), census("census-manager-latest")),
               file.path(here, "applications/EHE/data_managers.csv"))
    writeLines(c(header, hiv("hiv-surveillance-manager-latest"), census("census-manager-v2026.11.05")),
               file.path(here, "applications/EHE26/data_managers.csv"))
    writeLines(vapply(block, function(e) paste(deparse(e), collapse = "\n"), ""), file.path(here, "spec.R"))
    writeLines("stop('the specification failed')", file.path(here, "broken.R"))
    env <- new.env(parent = globalenv()); loads <- character()
    env$source <- function(file, ...) sys.source(file, envir = env)
    env$exists <- function(x, envir = env, ...) if (x %in% c("SURVEILLANCE.MANAGER", "CENSUS.MANAGER")) !is.null(env[[x]]) else base::exists(x, envir = envir, ...)
    env$load.data.manager.from.cache <- function(file, set.as.default, offline = FALSE, release.tag = NULL) {
        loads <<- c(loads, paste(file, if (is.null(release.tag)) "latest" else release.tag)); list(release = "loaded") }
    old <- setwd(here); on.exit(setwd(old))
    sys.source("commoncode/declared_data_managers.R", envir = env)
    steps <- list(
        EHE26 = function() env$source.with.data.managers.csv("../jheem_analyses/applications/EHE26/data_managers.csv",
                                                              "spec.R", envir = env),
        EHE = function() env$source("spec.R"),
        failed = function() tryCatch(env$source.with.data.managers.csv("../jheem_analyses/applications/EHE26/data_managers.csv",
                                                                         "broken.R", envir = env), error = function(e) NULL))
    for (step in order) {
        capture.output(steps[[step]]())
        env$SURVEILLANCE.MANAGER <- NULL; env$CENSUS.MANAGER <- NULL
    }
    list(loads = loads, left.set = base::exists("HIV.DATA.MANAGERS.CSV", envir = env, inherits = FALSE),
         env = env)
}
ehe26.loads <- c("surveillance.manager.rdata latest", "census.manager.rdata census-manager-v2026.11.05")
ehe.loads <- c("surveillance.manager.rdata hiv-surveillance-manager-v2026.12.02", "census.manager.rdata latest")
first <- session(c("EHE26", "EHE")); second <- session(c("EHE", "EHE26")); broken <- session(c("failed", "EHE"))
stopifnot(identical(first$loads, c(ehe26.loads, ehe.loads)), !first$left.set,
          identical(second$loads, c(ehe.loads, ehe26.loads)), !second$left.set,
          identical(broken$loads, ehe.loads), !broken$left.set)
# A csv the user set themselves is put back afterwards
kept <- session(character()); kept$env$HIV.DATA.MANAGERS.CSV <- "mine.csv"
old <- setwd(tempdir()); writeLines("x <- 1", "plain.R")
kept$env$source.with.data.managers.csv("other.csv", "plain.R", envir = kept$env); setwd(old)
stopifnot(identical(kept$env$HIV.DATA.MANAGERS.CSV, "mine.csv"))

# EHE26 step 1 loads the model, with EHE26's csv, only when there is something to extract;
# no EHE26 script sets HIV.DATA.MANAGERS.CSV itself
step1 <- parse("applications/EHE26/ehe26_jheem_baseline_trends_step1.R")
conditional <- Filter(function(e) any(grepl("source.with.data.managers.csv", deparse(e), fixed = TRUE)), as.list(step1))
stopifnot(length(conditional) == 1L, identical(conditional[[1L]][[1L]], as.name("if")))
for (states in list(character(), "MD")) {
    env <- new.env(); env$STATES.TO.RUN <- states; calls <- character()
    env$source <- function(file, ...) calls <<- c(calls, paste("source", basename(file)))
    env$source.with.data.managers.csv <- function(csv, file, ...) calls <<- c(calls, paste(basename(dirname(csv)), basename(file)))
    eval(conditional[[1L]], env)
    stopifnot(identical(calls, if (length(states)) c("source declared_data_managers.R", "EHE26 ehe_specification.R") else character()),
              !base::exists("HIV.DATA.MANAGERS.CSV", envir = env, inherits = FALSE))
}
for (script in list.files("applications/EHE26", pattern = "[.]R$", full.names = TRUE))
    stopifnot(!any(vapply(parse(script), function(e) is.call(e) && as.character(e[[1L]])[1L] %in% c("=", "<-") &&
                                                       identical(e[[2L]], as.name("HIV.DATA.MANAGERS.CSV")), logical(1))))
cat("declared data manager tests passed\n")
