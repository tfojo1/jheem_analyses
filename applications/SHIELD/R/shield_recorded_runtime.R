# Preflight for opt-in, recorded SHIELD runs. No model code or packages are
# loaded here, and validation must not create, clear, or repair run state.

shield.recorded.env <- function(name, getenv = Sys.getenv) {
    value <- trimws(getenv(name, unset = ""))
    if (!nzchar(value)) {
        stop("Recorded SHIELD run requires ", name, call. = FALSE)
    }
    value
}

shield.recorded.directory <- function(name, getenv = Sys.getenv, writable = FALSE) {
    path <- shield.recorded.env(name, getenv)
    if (!dir.exists(path)) {
        stop(name, " is not an existing directory: ", path, call. = FALSE)
    }
    path <- normalizePath(path, mustWork = TRUE)
    if (writable && file.access(path, 2L) != 0L) {
        stop(name, " is not writable: ", path, call. = FALSE)
    }
    path
}

shield.recorded.revision <- function(name, getenv = Sys.getenv) {
    revision <- shield.recorded.env(name, getenv)
    if (!grepl("^[0-9a-fA-F]{40}$", revision)) {
        stop(name, " must be a full 40-character commit SHA", call. = FALSE)
    }
    tolower(revision)
}

shield.recorded.tag <- function(name, prefix, getenv = Sys.getenv) {
    tag <- shield.recorded.env(name, getenv)
    if (!grepl(paste0("^", prefix, "-v[0-9]{4}\\.[0-9]{2}\\.[0-9]{2}([.-][0-9A-Za-z]+)*$"), tag)) {
        stop(name, " must name an immutable dated release, not an alias: ", tag,
             call. = FALSE)
    }
    tag
}

shield.recorded.integer <- function(name, default = NULL, minimum = 0L,
                                    getenv = Sys.getenv) {
    value <- trimws(getenv(name, unset = if (is.null(default)) "" else as.character(default)))
    if (!grepl("^[0-9]+$", value)) {
        stop(name, " must be a nonnegative integer", call. = FALSE)
    }
    parsed <- suppressWarnings(as.integer(value))
    if (is.na(parsed) || parsed < minimum) {
        stop(name, " must be an integer at least ", minimum, call. = FALSE)
    }
    parsed
}

shield.recorded.config <- function(getenv = Sys.getenv) {
    analyses <- shield.recorded.directory("JHEEM_ANALYSES_PATH", getenv)
    jheem2 <- shield.recorded.directory("JHEEM2_PATH", getenv)
    # Existing SHIELD model files still contain ../jheem_analyses references.
    # Keep this layout requirement explicit until those paths are refactored.
    if (!identical(basename(analyses), "jheem_analyses")) {
        stop("Recorded SHIELD source directory must be named jheem_analyses",
             call. = FALSE)
    }
    cache <- shield.recorded.directory("JHEEM_CACHE_DIR", getenv)
    root <- shield.recorded.directory("JHEEM_ROOT_DIR", getenv, writable = TRUE)
    if (identical(cache, root) || startsWith(root, paste0(cache, "/")) ||
        startsWith(cache, paste0(root, "/"))) {
        stop("JHEEM_CACHE_DIR and JHEEM_ROOT_DIR must be separate trees",
             call. = FALSE)
    }

    mode <- trimws(getenv("SHIELD_RUN_MODE", unset = "resume"))
    if (!mode %in% c("fresh", "resume")) {
        stop("SHIELD_RUN_MODE must be fresh or resume", call. = FALSE)
    }
    package.mode <- trimws(getenv("JHEEM2_MODE", unset = "package"))
    if (!package.mode %in% c("package", "source")) {
        stop("JHEEM2_MODE must be package or source", call. = FALSE)
    }

    list(
        analyses_path = analyses,
        jheem2_path = jheem2,
        cache_dir = cache,
        root_dir = root,
        analyses_ref = shield.recorded.revision("JHEEM_ANALYSES_REF", getenv),
        jheem2_ref = shield.recorded.revision("JHEEM2_REF", getenv),
        locations_ref = shield.recorded.revision("LOCATIONS_REF", getenv),
        bayesian_simulations_ref = shield.recorded.revision("BAYESIAN_SIMULATIONS_REF", getenv),
        distributions_ref = shield.recorded.revision("DISTRIBUTIONS_REF", getenv),
        # Census releases: the manager-build dependency bundle (data-managers-v*), a
        # census-only release (census-manager-v*), or, since the census moved to
        # CIPHER-Epi/jheem-data, a Full Census Manager release (full-census-manager-v*).
        census_tag = shield.recorded.tag("JHEEM_CENSUS_MANAGER_TAG",
                                         "(data-managers|census-manager|full-census-manager)", getenv),
        syphilis_tag = shield.recorded.tag("JHEEM_SYPHILIS_MANAGER_TAG", "syphilis-manager", getenv),
        run_mode = mode,
        jheem2_mode = package.mode,
        random_seed = shield.recorded.integer("SHIELD_RANDOM_SEED", getenv = getenv),
        cache_frequency = shield.recorded.integer("SHIELD_CACHE_FREQUENCY", 500L, 1L, getenv),
        update_frequency = shield.recorded.integer("SHIELD_UPDATE_FREQUENCY", 50L, 1L, getenv)
    )
}

shield.recorded.assert.names <- function(location, calibration.code) {
    for (item in list(location = location, calibration.code = calibration.code)) {
        if (!is.character(item) || length(item) != 1L || is.na(item) ||
            !grepl("^[A-Za-z0-9][A-Za-z0-9._-]*$", item)) {
            stop("Location and calibration code must be single path-safe names",
                 call. = FALSE)
        }
    }
    invisible(TRUE)
}

# jheem2 owns the calibration layout and registry (the directory order changed
# in jheem2@ccb1f9b), so ask it rather than rebuilding them here. Sourced and
# load_all() sessions expose these functions directly; an installed package
# keeps them internal. jheem2 must be loaded before recorded state is checked.
shield.recorded.jheem2.function <- function(name) {
    if (exists(name, mode = "function")) {
        get(name, mode = "function")
    } else if (isNamespaceLoaded("jheem2")) {
        utils::getFromNamespace(name, "jheem2")
    } else {
        stop("jheem2 must be loaded before checking recorded calibration state",
             call. = FALSE)
    }
}

shield.recorded.calibration.dir <- function(config, location, calibration.code) {
    shield.recorded.assert.names(location, calibration.code)
    get.dir <- shield.recorded.jheem2.function("get.calibration.dir")
    get.dir(version = "shield", location = location,
            calibration.code = calibration.code, root.dir = config$root_dir)
}

shield.recorded.summary.file <- function(config, location, calibration.code) {
    get.file <- shield.recorded.jheem2.function("get.mcmc.summary.file")
    get.file(version = "shield", location = location,
             calibration.code = calibration.code, root.dir = config$root_dir)
}

# The single-process launcher runs chain 1 only. A multi-chain calibration would
# set up every chain, sample one, and assemble it as incomplete, so it must use
# the setup/run/assemble phases instead.
shield.recorded.calibration.info <- function(calibration.code, allow.multiple.chains = FALSE) {
    get.info <- shield.recorded.jheem2.function("get.calibration.info")
    info <- get.info(calibration.code)
    n.chains <- as.integer(info$n.chains)
    if (length(n.chains) != 1L || is.na(n.chains) || n.chains < 1L) {
        stop("Calibration ", calibration.code, " has an invalid chain count", call. = FALSE)
    }
    if (!allow.multiple.chains && n.chains != 1L) {
        stop("The single-process recorded launcher supports single-chain calibrations only; ",
             calibration.code, " has ", n.chains, " chains. Run it in phases ",
             "(setup, each chain, assemble)", call. = FALSE)
    }
    info
}

# A multi-chain stage runs as separate processes: one setup, one per chain (in
# parallel), then one assembly. "all" is the single-process path for one chain.
shield.recorded.phase <- function(getenv = Sys.getenv) {
    phase <- trimws(getenv("SHIELD_RECORDED_PHASE", unset = "all"))
    if (!nzchar(phase)) phase <- "all"
    if (!phase %in% c("all", "setup", "run", "assemble")) {
        stop("SHIELD_RECORDED_PHASE must be all, setup, run, or assemble", call. = FALSE)
    }
    chain <- NA_integer_
    if (identical(phase, "run")) {
        chain <- shield.recorded.integer("SHIELD_RECORDED_CHAIN", minimum = 1L, getenv = getenv)
    }
    list(phase = phase, chain = chain)
}

# Setup must start a calibration; later phases continue one.
shield.recorded.assert.phase.mode <- function(config, phase) {
    expected <- switch(phase$phase, setup = "fresh", run = , assemble = "resume", NULL)
    if (!is.null(expected) && !identical(config$run_mode, expected)) {
        stop("Recorded ", phase$phase, " phase requires SHIELD_RUN_MODE=", expected, call. = FALSE)
    }
    invisible(TRUE)
}

# Written by setup so a runner knows how many chain processes to start.
shield.recorded.write.chains <- function(config, location, calibration.code, n.chains) {
    path <- shield.recorded.record.path(config, location, calibration.code, "chains.txt")
    temporary <- tempfile("chains-", tmpdir = dirname(path), fileext = ".txt")
    on.exit(unlink(temporary), add = TRUE)
    writeLines(as.character(as.integer(n.chains)), temporary)
    if (!file.rename(temporary, path)) stop("Could not persist chain count: ", path, call. = FALSE)
    invisible(path)
}

# Assembly reads every chain's checkpoint state; all must be finished.
shield.recorded.assert.chains.complete <- function(config, location, calibration.code, n.chains) {
    get.progress <- shield.recorded.jheem2.function("get.calibration.progress")
    progress <- get.progress(version = "shield", locations = location,
                             calibration.code = calibration.code,
                             root.dir = config$root_dir, as.pct = TRUE, round.to.digits = NA)
    progress <- as.numeric(progress[1, ])
    if (length(progress) != n.chains || any(is.na(progress)) || any(progress < 100)) {
        stop("Not every chain of ", calibration.code, " is complete (progress: ",
             paste(ifelse(is.na(progress), "missing", paste0(round(progress, 1), "%")),
                   collapse = ", "), ")", call. = FALSE)
    }
    invisible(TRUE)
}

shield.recorded.assert.state <- function(config, location, calibration.code, chain = 1L) {
    directory <- shield.recorded.calibration.dir(config, location, calibration.code)
    if (identical(config$run_mode, "fresh")) {
        if (file.exists(directory)) {
            stop("Fresh recorded run would replace existing calibration state: ",
                 directory, call. = FALSE)
        }
    } else {
        control <- file.path(directory, "cache", paste0("chain", chain, "_control.Rdata"))
        if (!file.exists(control) || is.na(file.info(control)$size) ||
            file.info(control)$size <= 0L) {
            stop("Resume requested but no nonempty chain-", chain, " checkpoint exists: ",
                 control, call. = FALSE)
        }
    }
    invisible(directory)
}

shield.recorded.assert.checkout <- function(path, revision) {
    # Container images omit Git metadata; their build must attest the pinned
    # context. For a checkout-based run, verify the claim before loading code.
    if (!file.exists(file.path(path, ".git"))) return(invisible(FALSE))
    git <- function(...) {
        result <- suppressWarnings(system2(
            "git", c("-C", shQuote(path), ...), stdout = TRUE, stderr = TRUE
        ))
        if (!is.null(attr(result, "status"))) {
            stop("Could not inspect recorded checkout: ", path, call. = FALSE)
        }
        result
    }
    actual <- tolower(git("rev-parse", "HEAD")[[1L]])
    if (!identical(actual, revision)) {
        stop("Recorded source revision does not match checkout ", path,
             ": expected ", revision, ", found ", actual, call. = FALSE)
    }
    if (length(git("status", "--porcelain"))) {
        stop("Recorded source checkout has uncommitted changes: ", path,
             call. = FALSE)
    }
    invisible(TRUE)
}

shield.recorded.sha256 <- function(path) {
    connection <- file(path, "rb")
    on.exit(close(connection), add = TRUE)
    as.vector(as.character(openssl::sha256(connection)))
}

shield.recorded.record.path <- function(config, location, calibration.code,
                                        filename) {
    shield.recorded.assert.names(location, calibration.code)
    file.path(config$root_dir, "run_records", "shield", location,
              calibration.code, filename)
}

# A receipt is evidence to verify, not a completion sentinel. Validate both
# records and their actual artifacts before skipping or consuming a stage.
shield.recorded.validate.outputs <- function(config, location, calibration.code,
                                             expected.inputs = NULL, ancestors = character()) {
    if (calibration.code %in% ancestors) stop("Cycle in recorded stage lineage", call. = FALSE)
    read.record <- function(filename) {
        path <- shield.recorded.record.path(config, location, calibration.code, filename)
        value <- tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE),
                          error = function(e) NULL)
        if (is.null(value) || !identical(value$schema_version, 1L) ||
            !identical(value$location, location) ||
            !identical(value$calibration_code, calibration.code) ||
            !is.list(value$inputs)) {
            stop("Missing or invalid recorded ", filename, " for ", calibration.code,
                 " at ", path, call. = FALSE)
        }
        value
    }
    receipt <- read.record("inputs.json")
    result <- read.record("outputs.json")
    if (!identical(receipt$inputs, result$inputs) ||
        (!is.null(expected.inputs) && !identical(result$inputs, expected.inputs))) {
        stop("Completed stage inputs differ from the recorded or requested inputs: ",
             calibration.code, call. = FALSE)
    }
    text.value <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
    roles <- vapply(result$outputs, function(output) {
        if (is.list(output) && text.value(output$role)) output$role else ""
    }, character(1))
    if (!identical(sort(roles), c("mcmc_summary", "simulation_set"))) {
        stop("Recorded outputs must name one summary and one simulation set", call. = FALSE)
    }
    root <- normalizePath(config$root_dir, mustWork = TRUE)
    for (output in result$outputs) {
        if (!text.value(output$path) || grepl("^(/|[A-Za-z]:|\\\\)", output$path) ||
            !text.value(output$sha256) || !grepl("^[a-f0-9]{64}$", output$sha256) ||
            !is.numeric(output$bytes) || length(output$bytes) != 1L ||
            !is.finite(output$bytes) || output$bytes < 0) {
            stop("Invalid recorded output description: ", output$role, call. = FALSE)
        }
        path <- file.path(root, output$path)
        if (!file.exists(path) || dir.exists(path)) {
            stop("Recorded output is missing: ", path, call. = FALSE)
        }
        path <- normalizePath(path, mustWork = TRUE)
        if (!startsWith(path, paste0(root, "/"))) {
            stop("Recorded output is outside JHEEM_ROOT_DIR: ", path, call. = FALSE)
        }
        if (!isTRUE(file.size(path) == output$bytes) ||
            !identical(shield.recorded.sha256(path), output$sha256)) {
            stop("Recorded output failed size or SHA-256 verification: ", path, call. = FALSE)
        }
    }
    if (!is.list(result$inputs$preceding)) stop("Missing recorded preceding-stage list", call. = FALSE)
    for (previous in result$inputs$preceding) {
        shield.recorded.assert.names(location, previous$calibration_code)
        shield.recorded.validate.outputs(config, location, previous$calibration_code,
                                         ancestors = c(ancestors, calibration.code))
        previous.path <- shield.recorded.record.path(config, location,
                                                      previous$calibration_code, "outputs.json")
        if (!identical(shield.recorded.sha256(previous.path), previous$outputs_sha256)) {
            stop("Recorded preceding-stage outputs changed: ", previous$calibration_code,
                 call. = FALSE)
        }
    }
    invisible(result)
}

# A later stage starts from its preceding stages' results in the same output
# tree, so its inputs name the recorded outputs it starts from.
shield.recorded.preceding <- function(config, location, calibration.info) {
    lapply(calibration.info$preceding.calibration.codes, function(code) {
        path <- shield.recorded.record.path(config, location, code, "outputs.json")
        if (!file.exists(path)) {
            stop("Recorded calibration starts from ", code, ", which has no ",
                 "recorded outputs for ", location, ": ", path, call. = FALSE)
        }
        shield.recorded.validate.outputs(config, location, code)
        list(calibration_code = code, outputs_sha256 = shield.recorded.sha256(path))
    })
}

shield.recorded.inputs <- function(config, census.resolution, syphilis.resolution,
                                   preceding = list()) {
    manager <- function(resolution, tag, name) {
        if (is.null(resolution) ||
            !identical(resolution$resolved_tag, tag) ||
            !identical(resolution$manager, name) ||
            is.null(resolution$sha256) ||
            !grepl("^[0-9a-fA-F]{64}$", resolution$sha256)) {
            stop("Recorded manager has no matching verified release identity: ",
                 name, call. = FALSE)
        }
        list(tag = tag, sha256 = tolower(resolution$sha256))
    }
    list(
        analyses_ref = config$analyses_ref,
        jheem2_ref = config$jheem2_ref,
        locations_ref = config$locations_ref,
        bayesian_simulations_ref = config$bayesian_simulations_ref,
        distributions_ref = config$distributions_ref,
        random_seed = as.character(config$random_seed),
        census = manager(census.resolution, config$census_tag, "census.manager.rdata"),
        syphilis = manager(syphilis.resolution, config$syphilis_tag, "syphilis.manager.rdata"),
        preceding = preceding
    )
}

shield.recorded.receipt.path <- function(config, location, calibration.code) {
    shield.recorded.record.path(config, location, calibration.code, "inputs.json")
}

shield.recorded.write.json <- function(value, path) {
    directory <- dirname(path)
    dir.create(directory, recursive = TRUE, showWarnings = FALSE)
    temporary <- tempfile(paste0(tools::file_path_sans_ext(basename(path)), "-"),
                          tmpdir = directory, fileext = ".json")
    on.exit(unlink(temporary), add = TRUE)
    jsonlite::write_json(value, temporary, auto_unbox = TRUE, pretty = TRUE)
    if (!file.rename(temporary, path)) {
        stop("Could not persist recorded file: ", path, call. = FALSE)
    }
    invisible(path)
}

shield.recorded.check.receipt <- function(config, location, calibration.code,
                                          inputs) {
    path <- shield.recorded.receipt.path(config, location, calibration.code)
    if (identical(config$run_mode, "fresh")) {
        if (file.exists(path)) {
            stop("Fresh recorded run already has an input receipt: ", path,
                 call. = FALSE)
        }
    } else {
        if (!file.exists(path)) {
            stop("Resume requested but no input receipt exists: ", path,
                 call. = FALSE)
        }
        previous <- tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE),
                             error = function(e) NULL)
        if (is.null(previous) || !identical(previous$inputs, inputs)) {
            stop("Resume inputs differ from the recorded calibration inputs: ",
                 path, call. = FALSE)
        }
    }
    invisible(path)
}

shield.recorded.write.receipt <- function(config, location, calibration.code,
                                          inputs) {
    if (!identical(config$run_mode, "fresh")) {
        stop("Only a fresh recorded run can create an input receipt", call. = FALSE)
    }
    path <- shield.recorded.check.receipt(config, location, calibration.code,
                                          inputs)
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    lock <- filelock::lock(paste0(path, ".lock"), timeout = 30000)
    if (is.null(lock)) stop("Could not lock recorded input receipt", call. = FALSE)
    on.exit(filelock::unlock(lock), add = TRUE)
    if (file.exists(path)) stop("Recorded input receipt appeared concurrently", call. = FALSE)
    shield.recorded.write.json(list(
        schema_version = 1L,
        created_at_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
        location = location,
        calibration_code = calibration.code,
        inputs = inputs
    ), path)
}

# Written after the simulation set is saved, and rewritten if a completed
# calibration is assembled again, so it always describes the files on disk.
# Paths are relative to JHEEM_ROOT_DIR.
shield.recorded.write.outputs <- function(config, location, calibration.code,
                                          inputs, files) {
    root <- normalizePath(config$root_dir, mustWork = TRUE)
    outputs <- lapply(names(files), function(role) {
        path <- normalizePath(files[[role]], mustWork = FALSE)
        if (!file.exists(path)) {
            stop("Recorded output is missing: ", role, " at ", path, call. = FALSE)
        }
        if (!startsWith(path, paste0(root, "/"))) {
            stop("Recorded output is outside JHEEM_ROOT_DIR: ", path, call. = FALSE)
        }
        list(role = role,
             path = substring(path, nchar(root) + 2L),
             bytes = file.size(path),
             sha256 = shield.recorded.sha256(path))
    })
    shield.recorded.write.json(list(
        schema_version = 1L,
        created_at_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
        location = location,
        calibration_code = calibration.code,
        inputs = inputs,
        outputs = outputs
    ), shield.recorded.record.path(config, location, calibration.code, "outputs.json"))
}
