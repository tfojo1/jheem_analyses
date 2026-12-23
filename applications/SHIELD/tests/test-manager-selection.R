# Check SHIELD's declared data managers and the bootstrap's selection block
# without loading SHIELD, contacting GitHub, or changing a calibration/cache.
# Rscript applications/SHIELD/tests/test-manager-selection.R
script.argument <- grep("^--file=", commandArgs(FALSE), value = TRUE)
stopifnot(length(script.argument) == 1L)
script.path <- normalizePath(sub("^--file=", "", script.argument))
shield.dir <- normalizePath(file.path(dirname(script.path), ".."))
analyses.path <- normalizePath(file.path(shield.dir, "../.."))
helpers <- new.env(parent = globalenv())
sys.source(file.path(analyses.path, "commoncode/declared_data_managers.R"), envir = helpers)
sys.source(file.path(shield.dir, "R/shield_data_managers.R"), envir = helpers)

expect.error <- function(expr, pattern) {
    message <- tryCatch({ force(expr); NULL }, error = function(e) conditionMessage(e))
    if (is.null(message) || !grepl(pattern, message, fixed = TRUE)) {
        stop("expected an error containing '", pattern, "', got: ",
             if (is.null(message)) "no error" else message)
    }
}
declare <- function(...) {
    path <- tempfile(fileext = ".csv")
    writeLines(c(...), path)
    helpers$shield.declared.data.managers(path)
}
header <- "name,file,release"
census <- "census,census.manager.rdata,unpinned"
syphilis <- "syphilis,syphilis.manager.rdata,syphilis-manager-v2026.10.09"

#-- The declaration file's rules (the container wrapper applies the same) --#
stopifnot(identical(declare("# a comment", "", header, census, syphilis),
                    list(census = NULL, syphilis = "syphilis-manager-v2026.10.09")),
          identical(declare(header, syphilis, "census, census.manager.rdata, census-manager-v2026.10.08"),
                    list(census = "census-manager-v2026.10.08",
                         syphilis = "syphilis-manager-v2026.10.09")))
expect.error(declare("name,release", census), "columns name,file,release")
expect.error(declare(header, census), "does not list syphilis")
expect.error(declare(header, census, syphilis, syphilis), "'syphilis' is listed twice")
# Either manager may follow latest, written "<name>-manager-latest" or "unpinned"
# (the shared reader's rules); NULL means latest.
latest <- list(census = NULL, syphilis = NULL)
stopifnot(identical(declare(header, census, "syphilis,syphilis.manager.rdata,unpinned"), latest),
          identical(declare(header, "census,census.manager.rdata,census-manager-latest",
                            "syphilis,syphilis.manager.rdata,syphilis-manager-latest"), latest),
          identical(declare(header, "census,census.manager.rdata,census-manager-latest", syphilis)$syphilis,
                    "syphilis-manager-v2026.10.09"))
expect.error(declare(header, census, "syphilis,other.rdata,syphilis-manager-v2026.10.09"),
             "'syphilis' must be syphilis.manager.rdata")
expect.error(declare(header, census, "syphilis,syphilis.manager.rdata,"), "'syphilis' has no release")
expect.error(helpers$shield.declared.data.managers(tempfile()), "does not exist")

#-- The committed declarations: their form, not their values (a scientific choice) --#
committed <- helpers$shield.declared.data.managers(file.path(shield.dir, "data_managers.csv"))
dated <- function(kind) paste0("^", kind, "-manager-v[0-9]{4}\\.[0-9]{2}\\.[0-9]{2}([.-][0-9A-Za-z]+)*$")
stopifnot(is.null(committed$syphilis) || grepl(dated("syphilis"), committed$syphilis),
          is.null(committed$census) || grepl(dated("census"), committed$census) ||
              grepl(dated("full-census"), committed$census))

#-- The bootstrap's selection block, evaluated as written --#
expressions <- parse(file.path(shield.dir, "shield_source_code.R"))
assigns <- function(expression, name) {
    is.call(expression) && identical(expression[[1L]], as.name("<-")) &&
        identical(expression[[2L]], as.name(name))
}
is.library.call <- function(expression) is.call(expression) && identical(expression[[1L]], as.name("library"))
start <- which(vapply(expressions, assigns, logical(1), "SHIELD.DATA.MANAGERS")) - 2L
end <- which(vapply(expressions, is.library.call, logical(1)))
stopifnot(length(start) == 1L, length(end) > 0L, end[[1L]] > start,
          grepl("declared_data_managers.R", deparse(expressions[[start]]), fixed = TRUE),
          grepl("shield_data_managers.R", deparse(expressions[[start + 1L]]), fixed = TRUE))
selection <- expressions[seq.int(start, end[[1L]] - 1L)]
select <- function(recorded = FALSE, analyses = analyses.path) {
    env <- new.env(parent = globalenv())
    env$JHEEM.ANALYSES.PATH <- analyses
    env$SHIELD.RECORDED.RUN <- recorded
    env$SHIELD.RECORDED.CONFIG <- list(syphilis_tag = "syphilis-manager-v2026.07.27",
                                       census_tag = "census-manager-v2026.10.08")
    output <- capture.output(for (expression in selection) eval(expression, env))
    list(syphilis = env$SYPHILIS.MANAGER.RELEASE.TAG, census = env$CENSUS.MANAGER.RELEASE.TAG,
         output = output)
}
ordinary <- select()
stopifnot(identical(ordinary$syphilis, committed$syphilis),
          identical(ordinary$census, committed$census),
          identical(ordinary$output,
                    c(paste0("1-Requesting syphilis manager release: ",
                             if (is.null(committed$syphilis)) "latest (the promoted release)" else committed$syphilis),
                      paste0("1-Requesting census manager release: ",
                             if (is.null(committed$census)) "latest (the promoted release)" else committed$census))))
recorded <- select(recorded = TRUE)
stopifnot(identical(recorded$syphilis, "syphilis-manager-v2026.07.27"),
          identical(recorded$census, "census-manager-v2026.10.08"),
          identical(recorded$output,
                    c("1-Requesting syphilis manager release: syphilis-manager-v2026.07.27",
                      "1-Requesting census manager release: census-manager-v2026.10.08")))
# A census following latest is still announced, so the log always says what was requested
unpinned.tree <- tempfile("analyses")
dir.create(file.path(unpinned.tree, "applications/SHIELD/R"), recursive = TRUE)
dir.create(file.path(unpinned.tree, "commoncode"))
file.copy(file.path(analyses.path, "commoncode/declared_data_managers.R"), file.path(unpinned.tree, "commoncode"))
file.copy(file.path(shield.dir, "R/shield_data_managers.R"), file.path(unpinned.tree, "applications/SHIELD/R"))
writeLines(c(header, census, syphilis), file.path(unpinned.tree, "applications/SHIELD/data_managers.csv"))
unpinned <- select(analyses = unpinned.tree)
stopifnot(is.null(unpinned$census),
          identical(unpinned$output[[2L]], "1-Requesting census manager release: latest (the promoted release)"))

#-- A manager already in memory: reused, with a warning only when it is not the declared one --#
warnings.from <- function(release, modified = FALSE, declared = "syphilis-manager-v2026.10.09",
                          recorded = TRUE, file = NULL) {
    helpers$get.data.manager.provenance <- function(manager) {
        if (recorded) list(release = release, modified = modified, file = file)
    }
    on.exit(rm("get.data.manager.provenance", envir = helpers))
    seen <- character()
    withCallingHandlers(helpers$shield.check.loaded.data.manager("manager", "SURVEILLANCE.MANAGER", declared, "syphilis"),
                        warning = function(w) { seen <<- c(seen, conditionMessage(w)); invokeRestart("muffleWarning") })
    seen
}
stopifnot(identical(warnings.from("syphilis-manager-v2026.10.09"), character()),
          grepl("loaded from syphilis-manager-v2026.09.09, not the declared syphilis-manager-v2026.10.09",
                warnings.from("syphilis-manager-v2026.09.09"), fixed = TRUE),
          grepl("(changed since it was loaded)", warnings.from("syphilis-manager-v2026.10.09", modified = TRUE),
                fixed = TRUE),
          grepl("loaded from an unrecorded release", warnings.from(NULL, recorded = FALSE), fixed = TRUE),
          grepl("rm(SURVEILLANCE.MANAGER)", warnings.from(NULL, recorded = FALSE), fixed = TRUE))
# Another model's manager (the HIV models' surveillance manager) stops, on latest and on a dated
# release alike; syphilis's own doesn't
stopifnot(identical(warnings.from("syphilis-manager-v2026.12.04", declared = NULL, file = "syphilis.manager.rdata"),
                    character()))
for (declared in list(NULL, "syphilis-manager-v2026.10.09"))
    expect.error(warnings.from("hiv-surveillance-manager-v2026.12.17", declared = declared, file = "surveillance.manager.rdata"),
                 "loaded from hiv-surveillance-manager-v2026.12.17 (surveillance.manager.rdata), not syphilis.manager.rdata; to load syphilis.manager.rdata, rm(SURVEILLANCE.MANAGER) and source again")

#-- The bootstrap's load and bind, as written: another model's manager is never bound --#
is.block <- function(expression, text) any(grepl(text, deparse(expression)[1L], fixed = TRUE))
load.and.bind <- expressions[c(which(vapply(expressions, is.block, logical(1), 'if (!exists("CENSUS.MANAGER"))')),
                               which(vapply(expressions, is.block, logical(1), 'if (!exists("SURVEILLANCE.MANAGER"))')),
                               which(vapply(expressions, is.block, logical(1), "shield.bind.data.managers(CENSUS.MANAGER")))]
stopifnot(length(load.and.bind) == 3L)
bootstrap <- function(surveillance) {
    env <- new.env(parent = helpers); bound <- character()
    env$SHIELD.RECORDED.RUN <- FALSE; env$CENSUS.MANAGER.RELEASE.TAG <- NULL; env$SYPHILIS.MANAGER.RELEASE.TAG <- NULL
    env$CENSUS.MANAGER <- structure(list(release = "full-census-manager-v2026.12.21", file = "full.census.manager.rdata"),
                                    jheem.manager.resolution = list(manager = "census.manager.rdata"))
    env$SURVEILLANCE.MANAGER <- surveillance
    env$shield.bind.data.managers <- function(census, syphilis) bound <<- c(bound, if (is.null(syphilis$release)) syphilis$name else syphilis$release)
    helpers$get.data.manager.provenance <- function(manager) unclass(manager)
    on.exit(rm("get.data.manager.provenance", envir = helpers))
    warned <- character()
    error <- tryCatch(withCallingHandlers({ capture.output(for (expression in load.and.bind) eval(expression, env)); NULL },
                                          warning = function(w) { warned <<- c(warned, conditionMessage(w)); invokeRestart("muffleWarning") }),
                      error = conditionMessage)
    list(error = error, bound = bound, warned = warned, surveillance = env$SURVEILLANCE.MANAGER)
}
syphilis.object <- structure(list(release = "syphilis-manager-v2026.12.04", file = "syphilis.manager.rdata"),
                             jheem.manager.resolution = list(manager = "syphilis.manager.rdata"))
hiv.object <- structure(list(release = "hiv-surveillance-manager-v2026.12.17", file = "surveillance.manager.rdata"),
                        jheem.manager.resolution = list(manager = "surveillance.manager.rdata"))
right <- bootstrap(syphilis.object); wrong <- bootstrap(hiv.object)
stopifnot(is.null(right$error), identical(right$bound, "syphilis-manager-v2026.12.04"),
          grepl("not syphilis.manager.rdata", wrong$error, fixed = TRUE), !length(wrong$bound),
          identical(wrong$surveillance, hiv.object))
# Loaded by hand, with load(): nothing attached, and a name and file left from the build, as real
# releases have them (older ones have no file). The HIV manager is never bound; syphilis's own is,
# silently; one that nothing identifies is, with a warning
for (file in list("surveillance.manager_section1.rdata", NULL)) {
    hiv.by.hand <- list(name = "surveillance.manager_section1", file = file)
    wrong <- bootstrap(hiv.by.hand)
    stopifnot(!length(wrong$bound), identical(wrong$surveillance, hiv.by.hand),
              identical(wrong$error, "SURVEILLANCE.MANAGER is already loaded from surveillance.manager.rdata, not syphilis.manager.rdata; to load syphilis.manager.rdata, rm(SURVEILLANCE.MANAGER) and source again"))
}
for (file in list("syphilis.manager_section3.rdata", NULL)) {
    right <- bootstrap(list(name = "syphilis.manager_section3", file = file))
    stopifnot(is.null(right$error), !length(right$warned), identical(right$bound, "syphilis.manager_section3"))
}
unknown <- bootstrap(list(name = "my.manager"))
stopifnot(is.null(unknown$error), identical(unknown$bound, "my.manager"), length(unknown$warned) == 1L,
          grepl("neither its file nor its name says which data manager it is; using it as syphilis.manager.rdata",
                unknown$warned, fixed = TRUE))
#-- The bootstrap's pull: it stops when the pull moves the checkout --#
# Files read before the pull (data_managers.csv among them) would otherwise come from
# the old commit and everything sourced after it from the new one.
sync.at <- which(vapply(expressions, function(expression) {
    any(grepl("3-Checking JHEEM_ANALYSES", deparse(expression), fixed = TRUE))
}, logical(1)))
stopifnot(length(sync.at) == 1L)
sync <- expressions[[sync.at + 1L]]
git <- function(...) {
    if (system2("git", c(...), stdout = FALSE, stderr = FALSE) != 0L)
        stop("git ", paste(c(...), collapse = " "), " failed")
}
commit.to <- function(repo, name) {
    writeLines(name, file.path(repo, name))
    git("-C", shQuote(repo), "add", name)
    git("-C", shQuote(repo), "-c", "user.name=test", "-c", "user.email=test@example.org",
        "commit", "-q", "-m", name)
}
upstream <- tempfile("upstream")
dir.create(upstream)
git("init", "-q", shQuote(upstream))
commit.to(upstream, "first")
checkout <- tempfile("checkout")
git("clone", "-q", shQuote(upstream), shQuote(checkout))
sync.in <- function(path, pull = TRUE) {
    env <- new.env(parent = globalenv())
    env$SHIELD.RECORDED.RUN <- FALSE
    env$PULL.GIT.UPDATES <- pull
    env$JHEEM.ANALYSES.PATH <- path
    tryCatch({ capture.output(eval(sync, env)); NULL }, error = function(e) conditionMessage(e))
}
stopifnot(is.null(sync.in(checkout)))                    # up to date: nothing moves
commit.to(upstream, "second")
moved <- sync.in(checkout)
stopifnot(!is.null(moved),
          grepl("git pull updated jheem_analyses", moved, fixed = TRUE),
          grepl("Source the specification again", moved, fixed = TRUE))
stopifnot(is.null(sync.in(checkout)))                    # sourcing again goes through
commit.to(upstream, "third")
stopifnot(is.null(sync.in(checkout, pull = FALSE)))      # pulls off: unchanged behavior

#-- The managers as jheem2's session data binding (stand-ins for jheem2) --#
calls <- character()
helpers$register.data.manager <- function(name, manager) calls <<- c(calls, paste("register", name, manager))
stopifnot(identical(helpers$shield.bind.data.managers("C", "S"), FALSE),          # earlier jheem2
          identical(calls, c("register census C", "register syphilis S")))
calls <- character()
helpers$create.data.binding <- function(...) list(...)
helpers$set.data.binding <- function(binding) calls <<- c(calls, paste("bind", paste(names(binding), unlist(binding), collapse = " ")))
helpers$create.data.manager.alias <- function(variable, name, envir) calls <<- c(calls, paste("alias", variable, name))
helpers$set.data.release.resolver <- function(resolver) calls <<- c(calls, if (identical(resolver, helpers$shield.load.data.manager.release)) "resolver")
stopifnot(identical(helpers$shield.bind.data.managers("C", "S"), TRUE),
          identical(calls, c("bind census C syphilis S",                          # the binding before the aliases
                             "alias CENSUS.MANAGER census", "alias SURVEILLANCE.MANAGER syphilis", "resolver")))
# The release resolver, with the loader's own functions for where a release lives
cache.code <- parse(file.path(analyses.path, "commoncode/cache_manager.R"), keep.source = FALSE)
for (e in cache.code) {
    if (is.call(e) && length(e) == 3L && as.character(e[[1L]]) %in% c("<-", "=") &&
        as.character(e[[2L]])[1L] %in% c("get.github.release.source.for.tag", "github.release.source.for.tag",
                                         "is.mutable.github.release.tag", "validate.github.release.component"))
        eval(e, helpers)
}
helpers$get.github.release.source <- function(file) if (file == "syphilis.manager.rdata") list(repo = "tfojo1/jheem_analyses")
helpers$load.data.manager.from.cache <- function(file, set.as.default, release.tag) paste(file, release.tag, set.as.default)
identity <- list(file = "syphilis.manager.rdata", release = "syphilis-manager-v2026.10.09",
                 repository = "tfojo1/jheem_analyses")
stopifnot(identical(helpers$shield.load.data.manager.release(identity),
                    "syphilis.manager.rdata syphilis-manager-v2026.10.09 FALSE"))
expect.error(helpers$shield.load.data.manager.release(modifyList(identity, list(repository = "someone/else"))),
             "only releases of tfojo1/jheem_analyses")
expect.error(helpers$shield.load.data.manager.release(modifyList(identity, list(release = NA_character_))),
             "the record has no release")
expect.error(helpers$shield.load.data.manager.release(modifyList(identity, list(file = "other.rdata"))),
             "only releases of a GitHub-backed manager")
# A manager that moved repository: a release recorded from the old one is loaded when
# data_manager_sources.json lists it there (legacy_releases); any other repository is
# still refused.
helpers$get.github.release.source <- function(file) if (file == "census.manager.rdata")
    list(repo = "CIPHER-Epi/jheem-data", latest_tag = "census-manager-latest",
         legacy_releases = list(repo = "tfojo1/jheem_analyses", tags = list("census-manager-v2026.11.05")))
moved <- list(file = "census.manager.rdata", release = "census-manager-v2026.11.05", repository = "tfojo1/jheem_analyses")
stopifnot(identical(helpers$shield.load.data.manager.release(moved),
                    "census.manager.rdata census-manager-v2026.11.05 FALSE"),
          identical(helpers$shield.load.data.manager.release(
                        modifyList(moved, list(release = "census-manager-v2027.01.05", repository = "CIPHER-Epi/jheem-data"))),
                    "census.manager.rdata census-manager-v2027.01.05 FALSE"))
expect.error(helpers$shield.load.data.manager.release(modifyList(moved, list(repository = "someone/else"))),
             "only releases of tfojo1/jheem_analyses")
expect.error(helpers$shield.load.data.manager.release(modifyList(moved, list(repository = "CIPHER-Epi/jheem-data"))),
             "only releases of tfojo1/jheem_analyses")
expect.error(helpers$shield.load.data.manager.release(
                 modifyList(moved, list(release = "census-manager-v2027.01.05"))),
             "only releases of CIPHER-Epi/jheem-data")
cat("SHIELD manager selection tests passed\n")
