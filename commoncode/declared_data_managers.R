# Which release of each data manager a model uses, read from its data_managers.csv.
# Shared by the HIV models (source_code.R, applications/EHE/data_managers.csv) and SHIELD
# (applications/SHIELD/R/shield_data_managers.R). The SHIELD container wrapper reads SHIELD's
# file with the same rules (jheem-containers workloads/shield/source_snapshot.py,
# declared_managers()), so keep them in step.

# files: the managers the model uses, as c(<name in the csv> = <manager file>); the csv must
# list them all. Returns list(<name> = <release or NULL>, ...) in that order. NULL means the
# promoted release: written "unpinned" or, with latest.aliases, also "<name>-manager-latest".
declared.data.managers <- function(path, files, latest.aliases = FALSE) {
    error.prefix <- paste0("Cannot read ", basename(path), ": ")
    if (!file.exists(path)) stop(error.prefix, "the file does not exist", call. = FALSE)
    lines <- readLines(path, warn = FALSE)
    lines <- lines[nzchar(trimws(lines)) & !startsWith(trimws(lines), "#")]
    if (length(lines) == 0L ||
        !identical(trimws(strsplit(lines[[1L]], ",", fixed = TRUE)[[1L]]), c("name", "file", "release"))) {
        stop(error.prefix, "it must have the columns name,file,release", call. = FALSE)
    }
    rows <- utils::read.csv(text = lines, colClasses = "character", strip.white = TRUE)
    if (anyDuplicated(rows$name)) {
        stop(error.prefix, "'", rows$name[anyDuplicated(rows$name)], "' is listed twice", call. = FALSE)
    }
    declared <- list()
    for (i in seq_len(nrow(rows))) {
        name <- rows$name[[i]]
        if (name %in% names(files) && !identical(rows$file[[i]], files[[name]])) {
            stop(error.prefix, "'", name, "' must be ", files[[name]], call. = FALSE)
        }
        release <- rows$release[[i]]
        if (!nzchar(release)) stop(error.prefix, "'", name, "' has no release", call. = FALSE)
        latest <- c("unpinned", if (latest.aliases) paste0(name, "-manager-latest"))
        declared[name] <- list(if (release %in% latest) NULL else release)
    }
    missing <- setdiff(names(files), names(declared))
    if (length(missing) > 0L) {
        stop(error.prefix, "it does not list ", paste(missing, collapse = " or "), call. = FALSE)
    }
    declared[names(files)]
}

# The HIV models' data_managers.csv: the one HIV.DATA.MANAGERS.CSV names, otherwise EHE's.
hiv.data.managers.csv <- function(envir = parent.frame()) {
    if (!exists("HIV.DATA.MANAGERS.CSV", envir = envir)) {
        return("../jheem_analyses/applications/EHE/data_managers.csv")
    }
    csv <- get("HIV.DATA.MANAGERS.CSV", envir = envir)
    if (!file.exists(csv)) stop("Cannot find '", csv, "', which HIV.DATA.MANAGERS.CSV names", call. = FALSE)
    csv
}

# Sources file (the EHE specification, or source_code.R) with HIV.DATA.MANAGERS.CSV set to an
# analysis's own csv, then puts back what was there before, whether the source returns or fails.
# The choice applies to this load only: a later EHE load in the same session reads EHE's csv.
source.with.data.managers.csv <- function(csv, file, envir = globalenv()) {
    had <- exists("HIV.DATA.MANAGERS.CSV", envir = envir, inherits = FALSE)
    old <- if (had) get("HIV.DATA.MANAGERS.CSV", envir = envir, inherits = FALSE)
    on.exit({
        if (had) assign("HIV.DATA.MANAGERS.CSV", old, envir = envir)
        else if (exists("HIV.DATA.MANAGERS.CSV", envir = envir, inherits = FALSE))
            rm("HIV.DATA.MANAGERS.CSV", envir = envir)
    }, add = TRUE)
    assign("HIV.DATA.MANAGERS.CSV", csv, envir = envir)
    invisible(source(file, local = envir))
}

# A manager already in memory is reused. Warn when it is not the declared release, or its
# contents changed after loading. file: the manager's file, as in the csv. With it, a model on
# latest is also warned when the manager in memory comes from another file: SHIELD and the HIV
# models both keep their surveillance manager in SURVEILLANCE.MANAGER.
check.loaded.data.manager <- function(manager, variable, declared, file = NULL) {
    if (is.null(declared) && is.null(file)) return(invisible(NULL))
    provenance <- if (exists("get.data.manager.provenance", mode = "function")) {
        get.data.manager.provenance(manager)
    }
    if (is.null(declared)) {
        if (!is.null(provenance$file) && !identical(provenance$file, file)) {
            loaded <- if (is.null(provenance$release)) provenance$file
                      else paste0(provenance$release, " (", provenance$file, ")")
            warning(variable, " is already loaded from ", loaded, ", not ", file, "; to load ", file,
                    ", rm(", variable, ") and source again", call. = FALSE)
        }
        return(invisible(NULL))
    }
    if (identical(provenance$release, declared) && identical(provenance$modified, FALSE)) {
        return(invisible(NULL))
    }
    loaded <- if (is.null(provenance$release)) "an unrecorded release" else provenance$release
    changed <- if (isTRUE(provenance$modified)) " (changed since it was loaded)" else ""
    warning(variable, " is already loaded from ", loaded, changed, ", not the declared ",
            declared, "; to load the declared release, rm(", variable, ") and source again",
            call. = FALSE)
    invisible(NULL)
}
