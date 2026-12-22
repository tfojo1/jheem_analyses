# The data managers SHIELD declares in applications/SHIELD/data_managers.csv.
# The container wrapper reads the same file with the same rules
# (jheem-containers workloads/shield/source_snapshot.py, declared_managers()).
# The reader is shared with the HIV models: commoncode/declared_data_managers.R, sourced first.

SHIELD.DATA.MANAGER.FILES <- c(census = "census.manager.rdata",
                               syphilis = "syphilis.manager.rdata")

# list(census = <release or NULL>, syphilis = <release or NULL>). Each manager
# names either a dated release (for example syphilis-manager-v2026.10.09) or
# latest, written "<name>-manager-latest" or (older) "unpinned". NULL means
# latest: the loader follows the manager's promoted release, and the data
# binding records the release it resolved to. A calibration that may feed a
# paper pins dated releases at its start, so every stage uses the same data.
shield.declared.data.managers <- function(path) {
    declared.data.managers(path, SHIELD.DATA.MANAGER.FILES, latest.aliases = TRUE)
}

# A manager already in memory is reused, as before. Warn when it is not the
# declared release, or its contents changed after loading, or (name given) when it
# comes from another manager's file, such as the HIV models' surveillance manager.
shield.check.loaded.data.manager <- function(manager, variable, declared, name = NULL) {
    check.loaded.data.manager(manager, variable, declared,
                              file = if (!is.null(name)) SHIELD.DATA.MANAGER.FILES[[name]])
}

# Makes SHIELD's two managers jheem2's session data binding, when jheem2 has
# bindings (CIPHER-Epi/jheem2 #25): kernels, likelihoods, and calibrations then
# record the releases they were built with; CENSUS.MANAGER and
# SURVEILLANCE.MANAGER become aliases that read through the binding, so code that
# uses them is unchanged; and rebuild.data.binding() can reload a recorded
# binding from its releases. With an earlier jheem2, the managers are only
# registered by name, as before.
shield.bind.data.managers <- function(census, syphilis, envir = parent.frame()) {
    if (!exists("create.data.binding", mode = "function")) {
        if (exists("register.data.manager", mode = "function")) {
            register.data.manager("census", census)
            register.data.manager("syphilis", syphilis)
        }
        return(invisible(FALSE))
    }
    # The binding first: a variable reloaded after rm() is then the manager its
    # name is bound to, which is what create.data.manager.alias() requires.
    set.data.binding(create.data.binding(census = census, syphilis = syphilis))
    create.data.manager.alias("CENSUS.MANAGER", "census", envir = envir)
    create.data.manager.alias("SURVEILLANCE.MANAGER", "syphilis", envir = envir)
    set.data.release.resolver(shield.load.data.manager.release)
    invisible(TRUE)
}

# The release resolver for rebuild.data.binding(): loads a recorded release
# through the verified loader. jheem2 then checks it against the recorded digests.
# The record's repository must be the one data_manager_sources.json gives for that
# release, so releases that stayed on a manager's old repository can still be loaded.
shield.load.data.manager.release <- function(identity) {
    file <- shield.recorded.manager.file(identity)
    source <- get.github.release.source(file)
    if (!is.null(source) && !is.na(identity$release))
        source <- get.github.release.source.for.tag(file, identity$release)
    if (is.null(source) || is.na(identity$release) ||
        !identical(identity$repository, source$repo)) {
        stop("Cannot load the data manager '", identity$file, "': only releases of ",
             if (is.null(source)) "a GitHub-backed manager" else source$repo,
             " can be loaded, and the record has ",
             if (is.na(identity$release)) "no release" else
                 paste0(identity$release, " from ", identity$repository), call. = FALSE)
    }
    load.data.manager.from.cache(file, set.as.default = FALSE,
                                 release.tag = identity$release)
}

# A record names a manager by the file it was loaded from, the release's asset: a Full
# Census Manager release is full.census.manager.rdata, though SHIELD loads it as
# census.manager.rdata. Map it back to the SHIELD manager whose release has that asset,
# so a rebuild loads it under the same name, and finds the same cached release, as the
# original run.
shield.recorded.manager.file <- function(identity) {
    if (is.na(identity$release) || identity$file %in% SHIELD.DATA.MANAGER.FILES) return(identity$file)
    for (file in SHIELD.DATA.MANAGER.FILES) {
        source <- get.github.release.source.for.tag(file, identity$release)
        asset <- if (is.null(source$asset)) file else source$asset
        if (!is.null(source) && identical(asset, identity$file)) return(file)
    }
    identity$file
}
