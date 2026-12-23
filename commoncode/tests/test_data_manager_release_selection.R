## Run from any directory with:
## Rscript commoncode/tests/test_data_manager_release_selection.R
##
## Set RUN_DATA_MANAGER_RELEASE_INTEGRATION=true to also download and load an
## immutable historical syphilis manager from GitHub Releases.

script.argument <- grep("^--file=", commandArgs(FALSE), value = TRUE)
if (length(script.argument) != 1) stop("Could not locate this test script")
script.path <- normalizePath(sub("^--file=", "", script.argument))
repository.root <- normalizePath(file.path(dirname(script.path), "../.."))
bootstrap.root <- tempfile("manager-loader-bootstrap-")
bootstrap.checkout <- file.path(bootstrap.root, "jheem_analyses")
dir.create(file.path(bootstrap.checkout, "cached"), recursive = TRUE)
original.working.directory <- setwd(bootstrap.checkout)
on.exit(setwd(original.working.directory), add = TRUE)

test.environment <- new.env(parent = globalenv())
sys.source(file.path(repository.root, "commoncode/cache_manager.R"), envir = test.environment)
test.environment$DATA.MANAGER.SOURCES.FILE <- file.path(repository.root, "commoncode/data_manager_sources.json")

assert.error <- function(expression, pattern = NULL) {
    error <- tryCatch({
        force(expression)
        NULL
    }, error = identity)
    stopifnot(inherits(error, "error"))
    if (!is.null(pattern)) stopifnot(grepl(pattern, conditionMessage(error)))
    invisible(error)
}

## Public release authentication: use only synthetic tokens and mocked responses.
local({
    token.names <- c("GITHUB_TOKEN", "GH_TOKEN")
    saved.tokens <- Sys.getenv(token.names, unset = NA_character_)
    on.exit({
        Sys.unsetenv(token.names)
        present <- !is.na(saved.tokens)
        if (any(present)) do.call(Sys.setenv, as.list(saved.tokens[present]))
    }, add = TRUE)
    Sys.setenv(GITHUB_TOKEN = "manager-test-token", GH_TOKEN = "shadow-test-token")
    public.url <- "https://api.github.com/repos/tfojo1/jheem_analyses/releases/tags/manager-v1"
    requests <- list()
    messages <- character()
    response <- function(status) httr2::response(
        status, headers = list("content-type" = "application/json"),
        body = charToRaw('{"message":"fixture"}')
    )
    perform <- function(url = public.url, statuses = c(401L, 200L), path = NULL) {
        requests <<- list()
        messages <<- character()
        httr2::with_mocked_responses(function(req) {
            requests[[length(requests) + 1L]] <<- req
            if (length(requests) > length(statuses)) stop("unexpected extra HTTP request")
            response(statuses[[length(requests)]])
        }, withCallingHandlers(
            test.environment$perform.github.release.request(url, path),
            warning = function(w) {
                messages <<- c(messages, conditionMessage(w))
                invokeRestart("muffleWarning")
            }
        ))
    }
    has.auth <- function(req) "authorization" %in% tolower(names(req$headers))
    dummy.authorization <- function(req) {
        # Newer httr2 stores sensitive headers as weak references. Read only
        # this test's synthetic tokens via its public accessor when available;
        # older supported versions keep ordinary strings in req$headers.
        headers <- if ("req_get_headers" %in% getNamespaceExports("httr2")) {
            httr2::req_get_headers(req, redacted = "reveal")
        } else req$headers
        headers[[which(tolower(names(headers)) == "authorization")]]
    }
    result <- perform()
    stopifnot(httr2::resp_status(result) == 200L, length(requests) == 2L,
              identical(requests[[1]]$url, requests[[2]]$url),
              identical(dummy.authorization(requests[[1]]), "Bearer manager-test-token"),
              !has.auth(requests[[2]]), length(messages) == 1L,
              !grepl("manager-test-token|shadow-test-token", messages))

    # Asset requests get the same retry. httr2's mock does not write `path`;
    # materialization and digest enforcement are exercised below separately.
    destination <- tempfile("manager-http-test-")
    on.exit(unlink(destination), add = TRUE)
    perform("https://github.com/tfojo1/jheem_analyses/releases/download/manager-v1/fixture.rdata",
            path = destination)
    stopifnot(length(requests) == 2L,
              !has.auth(requests[[2]]))
    # So do the releases in CIPHER-Epi/jheem-data, where the managers move.
    for (url in c("https://api.github.com/repos/CIPHER-Epi/jheem-data/releases/tags/full-census-manager-latest",
                  "https://github.com/CIPHER-Epi/jheem-data/releases/download/v1/full.census.manager.rdata")) {
        perform(url, path = destination)
        stopifnot(length(requests) == 2L, !has.auth(requests[[2]]), length(messages) == 1L)
    }

    assert.error(perform(statuses = c(401L, 401L)), "401")
    stopifnot(length(requests) == 2L)
    for (status in c(403L, 404L, 429L, 500L)) {
        assert.error(perform(statuses = status), as.character(status))
        stopifnot(length(requests) == 1L, length(messages) == 0L)
    }
    for (url in c("https://api.github.com/repos/example/private/releases/tags/v1",
                  "https://api.github.com/repos/tfojo1/jheem_analyses-other/releases/tags/v1",
                  "https://api.github.com/repos/CIPHER-Epi/jheem-data-other/releases/tags/v1",
                  "https://api.github.com/repos/CIPHER-Epi/jheem_analyses/releases/tags/v1",
                  "https://api.github.com/repos/CIPHER-Epi/jheem-dataXreleases/tags/v1",
                  "https://api.github.com/user")) {
        assert.error(perform(url, statuses = 401L), "401")
        stopifnot(length(requests) == 1L)
    }
    stopifnot(!has.auth(test.environment$github.release.request(
        "https://github.com.example.invalid/asset"
    )))

    Sys.unsetenv("GITHUB_TOKEN")
    perform(statuses = 200L)
    stopifnot(identical(dummy.authorization(requests[[1]]), "Bearer shadow-test-token"))
    Sys.unsetenv("GH_TOKEN")
    perform(statuses = 200L)
    stopifnot(!has.auth(requests[[1]]), length(requests) == 1L)
    assert.error(perform(statuses = 401L), "401")
    stopifnot(length(requests) == 1L, length(messages) == 0L)
})

## The new argument is last so existing positional calls keep their meaning.
stopifnot(identical(
    names(formals(test.environment$load.data.manager.from.cache)),
    c("file", "set.as.default", "offline", "release.tag")
))

## Omitting release.tag retains the existing GitHub/latest dispatch.
original.get.source <- test.environment$get.github.release.source
original.load.latest <- test.environment$load.data.manager.from.github
original.load.release <- test.environment$load.data.manager.from.github.release
test.environment$get.github.release.source <- function(file, ...) list(repo = "example/repo")
test.environment$load.data.manager.from.github <- function(file, gh.source,
                                                           set.as.default,
                                                           offline,
                                                           error.prefix) {
    list(route = "latest", file = file, set.as.default = set.as.default,
         offline = offline)
}
test.environment$load.data.manager.from.github.release <- function(file, gh.source,
                                                                   release.tag,
                                                                   set.as.default,
                                                                   offline,
                                                                   error.prefix) {
    list(route = "release", release.tag = release.tag)
}
latest.result <- test.environment$load.data.manager.from.cache(
    "syphilis.manager.rdata", TRUE, TRUE
)
release.result <- test.environment$load.data.manager.from.cache(
    "syphilis.manager.rdata", TRUE, TRUE, "manager-v1"
)
stopifnot(identical(latest.result$route, "latest"))
stopifnot(isTRUE(latest.result$set.as.default), isTRUE(latest.result$offline))
stopifnot(identical(release.result$route, "release"))
test.environment$get.github.release.source <- original.get.source
test.environment$load.data.manager.from.github <- original.load.latest
test.environment$load.data.manager.from.github.release <- original.load.release

## Census follows its promoted full release in CIPHER-Epi/jheem-data,
## full-census-manager-latest, and never the OneDrive path; a named release loads that
## release, and a dated census from before the move resolves on tfojo1/jheem_analyses.
local({
    original.load.onedrive <- test.environment$load.data.manager.from.onedrive.cache
    on.exit({
        test.environment$load.data.manager.from.github <- original.load.latest
        test.environment$load.data.manager.from.github.release <- original.load.release
        test.environment$load.data.manager.from.onedrive.cache <- original.load.onedrive
    }, add = TRUE)
    census.source <- test.environment$get.github.release.source("census.manager.rdata")
    stopifnot(identical(census.source$repo, "CIPHER-Epi/jheem-data"),
              identical(census.source$latest_tag, "full-census-manager-latest"),
              identical(census.source$asset, "full.census.manager.rdata"))
    old.census <- test.environment$get.github.release.source.for.tag(
        "census.manager.rdata", "census-manager-v2026.11.05")
    stopifnot(identical(old.census$repo, "tfojo1/jheem_analyses"),
              identical(old.census$asset, "census.manager.rdata"))
    syphilis <- test.environment$get.github.release.source("syphilis.manager.rdata")
    stopifnot(identical(syphilis$repo, "CIPHER-Epi/jheem-data"),
              identical(syphilis$latest_tag, "syphilis-manager-latest"),
              identical(test.environment$get.github.release.source.for.tag(
                  "syphilis.manager.rdata", "syphilis-manager-v2026.12.17")$repo, "tfojo1/jheem_analyses"))
    hiv <- test.environment$get.github.release.source("surveillance.manager.rdata")
    stopifnot(identical(hiv$repo, "CIPHER-Epi/jheem-data"),
              identical(hiv$latest_tag, "hiv-surveillance-manager-latest"),
              identical(test.environment$get.github.release.source.for.tag(
                  "surveillance.manager.rdata", "hiv-surveillance-manager-v2026.12.17")$repo, "tfojo1/jheem_analyses"))
    old.bundle <- test.environment$get.github.release.source.for.tag(
        "census.manager.rdata", "data-managers-v2026.08.26")
    stopifnot(identical(old.bundle$repo, "tfojo1/jheem_analyses"),
              identical(old.bundle$asset, "census.manager.rdata"))
    new.census <- test.environment$get.github.release.source.for.tag(
        "census.manager.rdata", "full-census-manager-v2026.12.21")
    stopifnot(identical(new.census$repo, "CIPHER-Epi/jheem-data"),
              identical(new.census$asset, "full.census.manager.rdata"))
    test.environment$load.data.manager.from.github <- function(file, gh.source, ...) {
        list(route = "latest", latest.tag = gh.source$latest_tag)
    }
    test.environment$load.data.manager.from.onedrive.cache <- function(...) {
        stop("census must not load from OneDrive")
    }
    test.environment$load.data.manager.from.github.release <- function(file, gh.source, release.tag, ...) {
        list(route = "release", release.tag = release.tag, repo = gh.source$repo)
    }
    pinned <- test.environment$load.data.manager.from.cache(
        "census.manager.rdata", FALSE, TRUE, "census-manager-v2026.10.08")
    unpinned <- test.environment$load.data.manager.from.cache("census.manager.rdata", FALSE, TRUE)
    stopifnot(identical(pinned, list(route = "release", release.tag = "census-manager-v2026.10.08",
                                     repo = "CIPHER-Epi/jheem-data")),
              identical(unpinned, list(route = "latest", latest.tag = "full-census-manager-latest")))
})

## Resolve an immutable tag and a mutable alias using deterministic fixtures.
fixture.directory <- tempfile("manager-release-test-")
dir.create(fixture.directory)
on.exit(unlink(fixture.directory, recursive = TRUE), add = TRUE)
fixture.file <- file.path(fixture.directory, "fixture.rdata")
writeBin(charToRaw("verified release fixture\n"), fixture.file)
fixture.digest <- test.environment$sha256.file(fixture.file)
fixture.asset <- list(
    name = "fixture.rdata",
    digest = paste0("sha256:", fixture.digest),
    browser_download_url = "https://example.invalid/fixture.rdata"
)
version.release <- list(
    tag_name = "manager-v1",
    body = "",
    published_at = "2026-09-09T00:00:00Z",
    assets = list(fixture.asset)
)
alias.release <- list(
    tag_name = "manager-latest",
    body = "**Promoted from:** `manager-v1`",
    published_at = "2026-09-09T00:01:00Z",
    assets = list(fixture.asset)
)
source.configuration <- list(
    repo = "example/repo",
    latest_tag = "manager-latest",
    asset = "fixture.rdata"
)
original.get.release <- test.environment$get.github.release.by.tag
test.environment$get.github.release.by.tag <- function(repo, tag, error.prefix) {
    if (identical(tag, "manager-latest")) alias.release
    else if (identical(tag, "manager-v1")) version.release
    else stop("fixture tag not found")
}
exact.resolution <- test.environment$resolve.github.release.asset(
    "fixture.rdata", source.configuration, "manager-v1", "test: "
)
alias.resolution <- test.environment$resolve.github.release.asset(
    "fixture.rdata", source.configuration, "manager-latest", "test: "
)
stopifnot(identical(exact.resolution$resolved_tag, "manager-v1"))
stopifnot(identical(alias.resolution$requested_tag, "manager-latest"))
stopifnot(identical(alias.resolution$resolved_tag, "manager-v1"))
stopifnot(identical(alias.resolution$sha256, fixture.digest))
assert.error(
    test.environment$resolve.github.release.asset(
        "fixture.rdata", source.configuration, "../unsafe", "test: "
    ),
    "Invalid GitHub Release tag"
)
test.environment$get.github.release.by.tag <- original.get.release

## Materialization is version-scoped, verified, atomic, and reusable offline.
test.environment$JHEEM.CACHE.DIR <- file.path(fixture.directory, "cache")
original.download <- test.environment$download.github.release.asset
test.environment$download.github.release.asset <- function(resolution, destination,
                                                            error.prefix) {
    stopifnot(file.copy(fixture.file, destination, overwrite = TRUE))
    invisible(destination)
}
cached.path <- test.environment$materialize.github.release.asset(
    exact.resolution, offline = FALSE, error.prefix = "test: "
)
stopifnot(file.exists(cached.path))
stopifnot(grepl("data-managers/fixture.rdata/manager-v1/fixture.rdata$",
                cached.path))
stopifnot(identical(test.environment$sha256.file(cached.path), fixture.digest))
offline.resolution <- test.environment$get.cached.github.release.resolution(
    "fixture.rdata", source.configuration, "manager-v1", "test: "
)
offline.path <- test.environment$materialize.github.release.asset(
    offline.resolution, offline = TRUE, error.prefix = "test: "
)
stopifnot(identical(cached.path, offline.path))
assert.error(
    test.environment$get.cached.github.release.resolution(
        "fixture.rdata", source.configuration, "manager-latest", "test: "
    ),
    "cannot be resolved offline"
)

## Corruption is rejected offline and repaired from the selected release online.
writeBin(charToRaw("corrupt\n"), cached.path)
assert.error(
    test.environment$get.cached.github.release.resolution(
        "fixture.rdata", source.configuration, "manager-v1", "test: "
    ),
    "failed metadata or digest verification"
)
repaired.path <- test.environment$materialize.github.release.asset(
    exact.resolution, offline = FALSE, error.prefix = "test: "
)
stopifnot(identical(test.environment$sha256.file(repaired.path), fixture.digest))

## Concurrent readers converge on one verified cache entry under the file lock.
if (.Platform$OS.type == "unix") {
    concurrent.resolution <- exact.resolution
    concurrent.resolution$resolved_tag <- "manager-concurrent"
    concurrent.resolution$requested_tag <- "manager-concurrent"
    test.environment$download.github.release.asset <- function(resolution, destination,
                                                                error.prefix) {
        Sys.sleep(0.2)
        stopifnot(file.copy(fixture.file, destination, overwrite = TRUE))
        invisible(destination)
    }
    concurrent.paths <- parallel::mclapply(1:2, function(index) {
        test.environment$materialize.github.release.asset(
            concurrent.resolution, offline = FALSE, error.prefix = "test: "
        )
    }, mc.cores = 2)
    stopifnot(identical(concurrent.paths[[1]], concurrent.paths[[2]]))
    stopifnot(identical(
        test.environment$sha256.file(concurrent.paths[[1]]), fixture.digest
    ))
}

## A bad download never becomes the cached release.
bad.resolution <- exact.resolution
bad.resolution$resolved_tag <- "manager-v2"
bad.resolution$requested_tag <- "manager-v2"
test.environment$download.github.release.asset <- function(resolution, destination,
                                                            error.prefix) {
    writeBin(charToRaw("not the release asset\n"), destination)
}
assert.error(
    test.environment$materialize.github.release.asset(
        bad.resolution, offline = FALSE, error.prefix = "test: "
    ),
    "SHA-256 verification failed"
)
bad.paths <- test.environment$data.manager.release.paths(bad.resolution, "test: ")
stopifnot(!file.exists(bad.paths$artifact), !file.exists(bad.paths$metadata))
test.environment$download.github.release.asset <- original.download

## The latest alias uses the same verified, version-scoped cache.
latest.cache <- file.path(fixture.directory, "latest-cache")
dir.create(latest.cache)
test.environment$JHEEM.CACHE.DIR <- latest.cache
fixture2.file <- file.path(fixture.directory, "fixture2.rdata")
writeBin(charToRaw("second verified release\n"), fixture2.file)
fixture2.digest <- test.environment$sha256.file(fixture2.file)
alias.resolution.for <- function(tag, digest) {
    resolution <- alias.resolution
    resolution$resolved_tag <- tag
    resolution$sha256 <- digest
    resolution
}
latest.target <- alias.resolution.for("manager-v1", fixture.digest)
original.resolve <- test.environment$resolve.github.release.asset
test.environment$resolve.github.release.asset <- function(file, gh.source, release.tag,
                                                          error.prefix) {
    if (is.null(latest.target)) stop("network unavailable")
    resolution <- latest.target
    resolution$requested_tag <- release.tag
    resolution
}
downloads <- character()
test.environment$download.github.release.asset <- function(resolution, destination,
                                                            error.prefix) {
    downloads <<- c(downloads, resolution$resolved_tag)
    source <- if (identical(resolution$resolved_tag, "manager-v2")) fixture2.file else fixture.file
    stopifnot(file.copy(source, destination, overwrite = TRUE))
    invisible(destination)
}
test.environment$load.data.manager <- function(file, set.as.default = FALSE) {
    list(path = file)
}
legacy.path <- file.path(latest.cache, "fixture.rdata")
current.path <- file.path(latest.cache, "data-managers", "fixture.rdata", "current.json")
load.latest <- function(offline = FALSE) {
    test.environment$load.data.manager.from.github(
        "fixture.rdata", source.configuration, FALSE, offline, "test: "
    )
}

# First load: resolve, download the immutable version, record it, sync the legacy copy.
loaded.message <- capture.output(loaded <- load.latest())
stopifnot(identical(loaded.message, paste0("Loaded fixture.rdata from manager-v1 (SHA-256 ",
                                          fixture.digest, ")")))
stopifnot(identical(downloads, "manager-v1"))
stopifnot(grepl("data-managers/fixture.rdata/manager-v1/fixture.rdata$", loaded$path))
stopifnot(identical(test.environment$get.data.manager.resolution(loaded)$resolved_tag, "manager-v1"))
stopifnot(identical(jsonlite::fromJSON(current.path)$resolved_tag, "manager-v1"))
stopifnot(identical(test.environment$sha256.file(legacy.path), fixture.digest))
stopifnot(identical(readLines(paste0(legacy.path, ".version")), "manager-v1"))

# A jheem2 that accepts provenance receives the verified release identity.
plain.load <- test.environment$load.data.manager
test.environment$load.data.manager <- function(file, set.as.default = FALSE, provenance = NULL) {
    list(path = file, provenance = provenance)
}
invisible(capture.output(with.identity <- test.environment$load.data.manager.from.github.release(
    "fixture.rdata", source.configuration, "manager-v1", FALSE, FALSE, "test: "
)))
stopifnot(identical(with.identity$provenance,
                    list(sha256 = fixture.digest, release = "manager-v1",
                         repository = source.configuration$repo)))
test.environment$load.data.manager <- plain.load

# Unchanged latest and an explicit request for the same version reuse the cache.
load.latest()
exact.message <- capture.output(test.environment$load.data.manager.from.github.release(
    "fixture.rdata", source.configuration, "manager-v1", FALSE, FALSE, "test: "
))
stopifnot(identical(exact.message, loaded.message))
exact.offline.message <- capture.output(test.environment$load.data.manager.from.github.release(
    "fixture.rdata", source.configuration, "manager-v1", FALSE, TRUE, "test: "
))
stopifnot(identical(exact.offline.message, loaded.message))
stopifnot(identical(downloads, "manager-v1"))

# A promotion is labeled by the version actually downloaded.
latest.target <- alias.resolution.for("manager-v2", fixture2.digest)
loaded <- load.latest()
stopifnot(identical(downloads, c("manager-v1", "manager-v2")))
stopifnot(identical(jsonlite::fromJSON(current.path)$resolved_tag, "manager-v2"))
stopifnot(identical(test.environment$sha256.file(legacy.path), fixture2.digest))
stopifnot(identical(readLines(paste0(legacy.path, ".version")), "manager-v2"))
stopifnot(file.exists(file.path(latest.cache, "data-managers", "fixture.rdata",
                                "manager-v1", "fixture.rdata")))

# Online failure must not select an older input on the operator's behalf.
latest.target <- NULL
pointer.before <- readBin(current.path, "raw", file.info(current.path)$size)
assert.error(load.latest(), "No cached manager was substituted")
stopifnot(identical(readBin(current.path, "raw", file.info(current.path)$size), pointer.before))

# A named immutable release that is cached and verifies is the requested file: it
# loads with no GitHub lookup at all (the network is down here), and downloads nothing.
lookups <- 0L
counted.resolve <- test.environment$resolve.github.release.asset
test.environment$resolve.github.release.asset <- function(...) {
    lookups <<- lookups + 1L
    counted.resolve(...)
}
cached.message <- capture.output(test.environment$load.data.manager.from.github.release(
    "fixture.rdata", source.configuration, "manager-v1", FALSE, FALSE, "test: "
))
stopifnot(identical(cached.message, paste0("Loaded fixture.rdata from manager-v1 (SHA-256 ",
                                           fixture.digest, ")")),
          identical(lookups, 0L), identical(length(downloads), 2L))
# A mutable alias passed as release.tag is still resolved online every time.
assert.error(test.environment$load.data.manager.from.github.release(
    "fixture.rdata", source.configuration, "manager-latest", FALSE, FALSE, "test: "
), "network unavailable")
assert.error(test.environment$load.data.manager.from.github.release(
    "fixture.rdata", source.configuration, "other-manager-latest", FALSE, FALSE, "test: "
), "network unavailable")
stopifnot(identical(lookups, 2L))
# A damaged cached copy is not used: the load goes online, which fails here.
v1.cached <- file.path(latest.cache, "data-managers", "fixture.rdata", "manager-v1", "fixture.rdata")
writeBin(charToRaw("corrupt\n"), v1.cached)
assert.error(test.environment$load.data.manager.from.github.release(
    "fixture.rdata", source.configuration, "manager-v1", FALSE, FALSE, "test: "
), "network unavailable")
stopifnot(identical(lookups, 3L))
# With the network back, the same load re-downloads and verifies it.
latest.target <- alias.resolution.for("manager-v1", fixture.digest)
invisible(capture.output(test.environment$load.data.manager.from.github.release(
    "fixture.rdata", source.configuration, "manager-v1", FALSE, FALSE, "test: "
)))
stopifnot(identical(lookups, 4L), identical(downloads, c("manager-v1", "manager-v2", "manager-v1")),
          identical(test.environment$sha256.file(v1.cached), fixture.digest))
latest.target <- NULL
downloads <- downloads[1:2]
test.environment$resolve.github.release.asset <- counted.resolve
# Explicit offline mode still loads the last verified version without downloading.
offline.message <- capture.output(offline.loaded <- load.latest(offline = TRUE))
stopifnot(grepl("manager-v2/fixture.rdata$", offline.loaded$path),
          identical(offline.message, paste0("Loaded fixture.rdata from manager-v2 (SHA-256 ",
                                            fixture2.digest, ")")))
stopifnot(identical(length(downloads), 2L))

# Read-only offline loads neither repair the compatibility copy nor lock the release.
v2.path <- loaded$path
release.lock <- paste0(dirname(v2.path), ".lock")
unlink(release.lock)
writeBin(charToRaw("modified legacy copy\n"), legacy.path)
legacy.digest <- test.environment$sha256.file(legacy.path)
load.latest(offline = TRUE)
stopifnot(!file.exists(release.lock),
          identical(test.environment$sha256.file(legacy.path), legacy.digest))

# An online load repairs a damaged compatibility copy, even at the same size.
latest.target <- alias.resolution.for("manager-v2", fixture2.digest)
writeBin(as.raw(rep(120L, file.size(fixture2.file))), legacy.path)
load.latest()
stopifnot(identical(test.environment$sha256.file(legacy.path), fixture2.digest))
latest.target <- NULL

# A known verified cache must not silently downgrade to an unverified copy.
writeBin(charToRaw("corrupt\n"), file.path(latest.cache, "data-managers", "fixture.rdata",
                                            "manager-v2", "fixture.rdata"))
assert.error(load.latest(offline = TRUE), "failed metadata or digest verification")
file.copy(fixture2.file, v2.path, overwrite = TRUE)
writeLines("invalid JSON", current.path)
assert.error(load.latest(offline = TRUE), "current release record is invalid")

# Legacy-only installations retain an explicitly unverified offline fallback.
unlink(current.path)
legacy.before <- test.environment$sha256.file(legacy.path)
assert.error(load.latest(), "No cached manager was substituted")
stopifnot(identical(test.environment$sha256.file(legacy.path), legacy.before),
          !file.exists(current.path))
legacy.warning <- NULL
legacy.load <- withCallingHandlers(load.latest(offline = TRUE), warning = function(w) {
    legacy.warning <<- conditionMessage(w)
    invokeRestart("muffleWarning")
})
stopifnot(identical(legacy.load$path, legacy.path), grepl("unverified", legacy.warning))
unlink(legacy.path)
assert.error(load.latest(offline = TRUE), "has not been downloaded yet")

test.environment$resolve.github.release.asset <- original.resolve
rm("load.data.manager", envir = test.environment)
test.environment$download.github.release.asset <- original.download
test.environment$JHEEM.CACHE.DIR <- file.path(fixture.directory, "cache")

## Optional end-to-end check against a real historical manager.
if (identical(tolower(Sys.getenv("RUN_DATA_MANAGER_RELEASE_INTEGRATION")), "true")) {
    library(jheem2)
    test.environment$JHEEM.CACHE.DIR <- file.path(fixture.directory, "integration-cache")
    manager <- test.environment$load.data.manager.from.cache(
        "syphilis.manager.rdata",
        set.as.default = FALSE,
        offline = FALSE,
        release.tag = "syphilis-manager-v2026.07.27"
    )
    identity <- test.environment$get.data.manager.resolution(manager)
    stopifnot(is(manager, "jheem.data.manager"))
    stopifnot(identical(identity$resolved_tag, "syphilis-manager-v2026.07.27"))
    stopifnot(identical(
        identity$sha256,
        "0d9bf7e02d58554a52844bdce85e0506c99aec27ac578d052f6b4d2eb89339eb"
    ))
    if (exists("get.data.manager.provenance")) {
        provenance <- get.data.manager.provenance(manager)
        stopifnot(identical(provenance$release, "syphilis-manager-v2026.07.27"),
                  identical(provenance$sha256, identity$sha256),
                  identical(provenance$repository, "tfojo1/jheem_analyses"),
                  identical(provenance$modified, FALSE))
    }
    offline.manager <- test.environment$load.data.manager.from.cache(
        "syphilis.manager.rdata",
        set.as.default = FALSE,
        offline = TRUE,
        release.tag = "syphilis-manager-v2026.07.27"
    )
    stopifnot(is(offline.manager, "jheem.data.manager"))
}

## The latest lock is held while latest is resolved, downloaded, verified and recorded,
## and released before the manager itself is loaded: another session (a separate R
## process) can take it during the load, and the pointer and the copy are already written.
local({
    names <- c("JHEEM.CACHE.DIR", "get.github.release.by.tag", "download.github.release.asset",
               "load.data.manager")
    had <- vapply(names, exists, logical(1), envir = test.environment, inherits = FALSE)
    saved <- mget(names[had], envir = test.environment)
    on.exit({
        rm(list = names[!had], envir = test.environment)
        list2env(saved, envir = test.environment)
    })
    cache <- tempfile("latest-lock-cache-")
    dir.create(cache)
    test.environment$JHEEM.CACHE.DIR <- cache
    test.environment$get.github.release.by.tag <- function(repo, tag, error.prefix) {
        if (identical(tag, "manager-latest")) alias.release else version.release
    }
    test.environment$download.github.release.asset <- function(resolution, destination, error.prefix) {
        stopifnot(file.copy(fixture.file, destination, overwrite = TRUE))
        invisible(destination)
    }
    lock.path <- file.path(cache, "fixture.rdata.latest.lock")
    lock.free.elsewhere <- function() {
        code <- sprintf("l <- filelock::lock(%s, timeout = 0); cat(!is.null(l))", deparse(lock.path))
        identical(system2(file.path(R.home("bin"), "Rscript"), c("-e", shQuote(code)), stdout = TRUE), "TRUE")
    }
    seen <- list()
    test.environment$load.data.manager <- function(file, set.as.default = FALSE, ...) {
        seen$lock.free <<- lock.free.elsewhere()
        seen$pointer <<- file.exists(file.path(cache, "data-managers", "fixture.rdata", "current.json"))
        seen$copy <<- file.exists(file.path(cache, "fixture.rdata"))
        list(path = file)
    }
    invisible(capture.output(test.environment$load.data.manager.from.github(
        "fixture.rdata", source.configuration, FALSE, FALSE, "test: ")))
    stopifnot(isTRUE(seen$lock.free), isTRUE(seen$pointer), isTRUE(seen$copy))
    # While the latest is being resolved, the lock is held: a resolution that looks for it
    # from another session finds it taken.
    test.environment$get.github.release.by.tag <- function(repo, tag, error.prefix) {
        if (identical(tag, "manager-latest")) seen$during.resolution <<- lock.free.elsewhere()
        if (identical(tag, "manager-latest")) alias.release else version.release
    }
    invisible(capture.output(test.environment$load.data.manager.from.github(
        "fixture.rdata", source.configuration, FALSE, FALSE, "test: ")))
    stopifnot(identical(seen$during.resolution, FALSE), isTRUE(seen$lock.free))
    # A failed load still leaves the lock free.
    test.environment$load.data.manager <- function(...) stop("load failed")
    assert.error(test.environment$load.data.manager.from.github(
        "fixture.rdata", source.configuration, FALSE, FALSE, "test: "), "load failed")
    stopifnot(lock.free.elsewhere())
})

# Releases that stay on their original repository after a manager moves (legacy_releases):
# each listed tag is read only there, under its own file name; everything else only on the
# manager's repository. Looked up on a made-up pair of hosts.
local({
    moved <- list(source = "github-release", repo = "new/home", latest_tag = "full-x-latest", asset = "full.x.rdata",
                  legacy_releases = list(repo = "old/home", asset = "x.rdata", tags = list("x-v1", "x-v2")))
    digest.of <- function(letter) paste0("sha256:", strrep(letter, 64))
    hosts <- list("old/home x-v1" = list("x.rdata", "a"), "new/home x-v1" = list("x.rdata", "b"),
                  "new/home full-x-v3" = list("full.x.rdata", "c"), "old/home x-v9" = list("x.rdata", "d"))
    real.lookup <- test.environment$get.github.release.by.tag
    on.exit(assign("get.github.release.by.tag", real.lookup, envir = test.environment))
    assign("get.github.release.by.tag", function(repo, tag, error.prefix) {
        if (identical(c(repo, tag), c("new/home", "full-x-latest"))) return(list(body = "**Promoted from:** `full-x-v3`"))
        found <- hosts[[paste(repo, tag)]]
        if (is.null(found)) stop("not found: ", tag, " on ", repo)
        list(assets = list(list(name = found[[1]], digest = digest.of(found[[2]]))))
    }, envir = test.environment)
    read <- function(tag, source = moved) {
        r <- test.environment$resolve.github.release.asset("x.rdata", source, tag, "")
        paste(r$repository, r$resolved_tag, r$asset, substr(r$sha256, 1, 1))
    }
    stopifnot(identical(read("x-v1"), "old/home x-v1 x.rdata a"),                 # never the new repository's copy
              identical(read("full-x-latest"), "new/home full-x-v3 full.x.rdata c"))
    assert.error(read("x-v2"), "not found: x-v2 on old/home")                     # listed but missing: no fallback
    assert.error(read("x-v9"), "not found: x-v9 on new/home")                     # on the old repository, not listed
    with.legacy <- function(repo = "old/home", tags = list("x-v1")) {
        moved$legacy_releases <- list(repo = repo, asset = "x.rdata", tags = tags)
        moved
    }
    stopifnot(identical(read("x-v1", with.legacy()), "old/home x-v1 x.rdata a"))
    for (bad in list(with.legacy(repo = "new/home"), with.legacy(tags = list("full-x-latest")),
                     with.legacy(tags = list("x-v1", "x-v1")), with.legacy(tags = list())))
        assert.error(read("x-v1", bad), "Invalid 'legacy_releases'")
})

cat("data-manager release selection tests passed\n")
