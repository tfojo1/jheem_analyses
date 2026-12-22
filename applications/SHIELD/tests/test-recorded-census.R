# A recorded SHIELD run's census, end to end, against the committed data_manager_sources.json
# and with every network call forbidden: preflight accepts the release, the recorded run loads
# it from the cache an ordinary run filled, and a rebuild from the run's record loads the same
# cached release. Cases: an old census that stayed on its original repository, and a new Full
# Census Manager release, and an old data-managers-v* bundle that carried the census (the
# registry lists each such bundle as staying on its original repository).
# Run from the jheem_analyses repository root:
# Rscript applications/SHIELD/tests/test-recorded-census.R
test.root <- tempfile("shield-recorded-census-")
for (name in c("jheem_analyses", "jheem2", "cache", "state")) {
    dir.create(file.path(test.root, name), recursive = TRUE)
}
old.env <- Sys.getenv(c("SHIELD_RECORDED_RUN", "JHEEM_CACHE_DIR", "JHEEM_ANALYSES_PATH"),
                      unset = NA_character_)
on.exit({
    for (name in names(old.env)) {
        if (is.na(old.env[[name]])) Sys.unsetenv(name)
        else do.call(Sys.setenv, setNames(list(old.env[[name]]), name))
    }
    unlink(test.root, recursive = TRUE)
}, add = TRUE)
Sys.setenv(SHIELD_RECORDED_RUN = "true",
           JHEEM_CACHE_DIR = file.path(test.root, "cache"),
           JHEEM_ANALYSES_PATH = normalizePath("."))
source("commoncode/cache_manager.R")
source("applications/SHIELD/R/shield_recorded_runtime.R")
source("commoncode/declared_data_managers.R")
source("applications/SHIELD/R/shield_data_managers.R")

# No network, and a stand-in for jheem2's load.data.manager() that reports what it was given
no.network <- function(...) stop("network call in an offline test", call. = FALSE)
github.release.request <- no.network
get.github.release.by.tag <- no.network
resolve.github.release.asset <- no.network
load.data.manager <- function(path, set.as.default = FALSE, provenance = NULL) {
    list(path = normalizePath(path), provenance = provenance)
}

# Preflight's environment, as the recorded-run launcher sets it
values <- c(
    JHEEM_ANALYSES_PATH = file.path(test.root, "jheem_analyses"),
    JHEEM2_PATH = file.path(test.root, "jheem2"),
    JHEEM_CACHE_DIR = file.path(test.root, "cache"),
    JHEEM_ROOT_DIR = file.path(test.root, "state"),
    JHEEM_ANALYSES_REF = strrep("a", 40L), JHEEM2_REF = strrep("b", 40L),
    LOCATIONS_REF = strrep("c", 40L), BAYESIAN_SIMULATIONS_REF = strrep("1", 40L),
    DISTRIBUTIONS_REF = strrep("2", 40L), SHIELD_RANDOM_SEED = "20260916",
    JHEEM_SYPHILIS_MANAGER_TAG = "syphilis-manager-v2026.07.27"
)
getenv <- function(name, unset = "") if (name %in% names(values)) values[[name]] else unset

# The cache an ordinary SHIELD session leaves: census.manager.rdata, loaded at a release
fill.cache <- function(tag, repository, asset, requested = tag) {
    resolution <- list(schema_version = 1L, manager = "census.manager.rdata", repository = repository,
                       requested_tag = requested, resolved_tag = tag, asset = asset,
                       published_at = "2026-12-21T12:00:00Z")
    paths <- data.manager.release.paths(resolution, "")
    dir.create(paths$directory, recursive = TRUE)
    writeLines(paste("census", tag), paths$artifact)
    resolution$sha256 <- sha256.file(paths$artifact)
    write.release.resolution(resolution, paths$metadata)
    list(artifact = normalizePath(paths$artifact), sha256 = resolution$sha256)
}

cases <- list(
    list(tag = "census-manager-v2026.11.05", repository = "tfojo1/jheem_analyses",
         asset = "census.manager.rdata"),
    list(tag = "data-managers-v2026.08.26", repository = "tfojo1/jheem_analyses",
         asset = "census.manager.rdata"),
    list(tag = "full-census-manager-v2026.12.21", repository = "CIPHER-Epi/jheem-data",
         asset = "full.census.manager.rdata", requested = "full-census-manager-latest")
)
for (case in cases) {
    cached <- fill.cache(case$tag, case$repository, case$asset,
                         if (is.null(case$requested)) case$tag else case$requested)

    # 1. Preflight accepts the release the ordinary run recorded
    values[["JHEEM_CENSUS_MANAGER_TAG"]] <- case$tag
    config <- shield.recorded.config(getenv)
    stopifnot(identical(config$census_tag, case$tag))

    # 2. The recorded run loads it offline, as shield_source_code.R does
    loaded <- load.data.manager.from.cache("census.manager.rdata", set.as.default = FALSE,
                                           offline = TRUE, release.tag = config$census_tag)
    stopifnot(identical(loaded$path, cached$artifact),
              identical(loaded$provenance$release, case$tag),
              identical(loaded$provenance$repository, case$repository))

    # 3. A rebuild from the record (jheem2 records the loaded file's name, the asset)
    identity <- list(data.manager.name = "census.manager", file = basename(loaded$path),
                     release = case$tag, repository = case$repository,
                     sha256 = cached$sha256, md5 = NA_character_)
    rebuilt <- shield.load.data.manager.release(identity)
    stopifnot(identical(rebuilt$path, cached$artifact),
              identical(rebuilt$provenance$release, case$tag))
}

# A full release claimed from the old repository, and an old census claimed from the new
# one, are still refused
expect.error <- function(expr, pattern) {
    message <- tryCatch({ force(expr); NULL }, error = conditionMessage)
    if (is.null(message) || !grepl(pattern, message, fixed = TRUE))
        stop("expected an error containing '", pattern, "', got: ", if (is.null(message)) "no error" else message)
}
expect.error(shield.load.data.manager.release(list(file = "full.census.manager.rdata",
                                                   release = "full-census-manager-v2026.12.21",
                                                   repository = "tfojo1/jheem_analyses")),
             "only releases of CIPHER-Epi/jheem-data")
expect.error(shield.load.data.manager.release(list(file = "census.manager.rdata",
                                                   release = "census-manager-v2026.11.05",
                                                   repository = "CIPHER-Epi/jheem-data")),
             "only releases of tfojo1/jheem_analyses")
cat("Recorded SHIELD census tests passed\n")
