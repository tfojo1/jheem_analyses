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

# A manager already in memory is reused. file: the manager's file, as in the csv. With it, a
# manager in memory that is another data manager stops the load before anything uses or binds
# it: SHIELD and the HIV models both keep their surveillance manager in SURVEILLANCE.MANAGER.
# The object is left as it is. Otherwise, warn when it is not the declared release, when its
# contents changed after loading, or when nothing says which data manager it is.
check.loaded.data.manager <- function(manager, variable, declared, file = NULL) {
    if (is.null(declared) && is.null(file)) return(invisible(NULL))
    provenance <- if (exists("get.data.manager.provenance", mode = "function")) {
        get.data.manager.provenance(manager)
    }
    if (!is.null(file)) {
        loaded.file <- loaded.data.manager.file(manager, provenance)
        if (!is.null(loaded.file) && !same.data.manager.file(loaded.file, file)) {
            loaded <- if (is.null(provenance$release)) loaded.file
                      else paste0(provenance$release, " (", loaded.file, ")")
            stop(variable, " is already loaded from ", loaded, ", not ", file, "; to load ", file,
                 ", rm(", variable, ") and source again", call. = FALSE)
        }
    }
    if (is.null(declared)) {
        if (is.null(loaded.file)) {
            warning(variable, " is already in memory, and neither its file nor its name says which data ",
                    "manager it is; using it as ", file, ". To load ", file, ", rm(", variable,
                    ") and source again", call. = FALSE)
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

# Which data manager a loaded object is: the name it was loaded under, which the loader
# attaches; for one loaded by hand, its recorded file, or else its own name. NULL if none says.
loaded.data.manager.file <- function(manager, provenance) {
    resolution <- attr(manager, "jheem.manager.resolution", exact = TRUE)
    if (!is.null(resolution$manager)) return(as.character(resolution$manager))
    from.file <- data.manager.file.named(provenance$file)
    if (!is.null(from.file)) return(from.file)
    data.manager.file.named(tryCatch(manager$name, error = function(e) NULL))
}

# The data manager a recorded file or an object's own name refers to, by how it starts. After
# load(), both are left from the build: the syphilis manager is syphilis.manager_section3 from
# syphilis.manager_section3.rdata, and the smaller census is from full.census.manager.rdata.
data.manager.file.named <- function(name) {
    if (!is.character(name) || length(name) != 1L || is.na(name)) return(NULL)
    pattern <- "^(full[._])?(census|surveillance|syphilis)([._].*)?$"
    if (grepl(pattern, name)) paste0(sub(pattern, "\\2", name), ".manager.rdata")
}

# A release's file may be its asset rather than the manager's name: the Full Census Manager's
# releases are full.census.manager.rdata, loaded as census.manager.rdata.
same.data.manager.file <- function(loaded.file, file) {
    if (identical(loaded.file, file)) return(TRUE)
    source <- if (exists("get.github.release.source", mode = "function")) get.github.release.source(file)
    !is.null(source$asset) && identical(loaded.file, source$asset)
}
