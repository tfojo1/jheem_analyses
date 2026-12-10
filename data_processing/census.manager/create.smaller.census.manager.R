# Create a smaller census manager (Zoe) ------
#
# Takes the current census manager, removes the data below, and saves the result
# as 'smaller.census.manager' to <Q_ROOT>/data_managers/smaller.census.manager.rdata
#
# 'population' outcome:
#   1. Drop any stratification that is not total (year__location) or fully
#      stratified (year__location + age, race, ethnicity, sex). This also removes
#      the 2020-2025 single-year age-alone data.
#   2. Drop total population (year__location) for 2000-2007.
#   3. Drop single-year age * sex (single.year.age.census) for 2020-2025.
#   4. Drop 2018-2019 data from CDC Wonder (source 'cdc_wonder').
# 'births.denominator' outcome: removed entirely.
# 'deaths' outcome: drop the county-level 'census.deaths' source.
#
# Kept on purpose: single-year age population for 2005-2017 (Census SAS files).
# It is fully stratified in 'single.year.age.census', so step 1 keeps it; a check
# at the end stops the script if it went missing.
#
# Why not remove.data(): it only overwrites values with NA, so the arrays (and the
# file) stay the same size. Here the arrays themselves are subset, which is what
# makes the manager smaller.
#
# Run from the repo root:
#   Rscript data_processing/census.manager/create.smaller.census.manager.R
# To use a local copy instead of the promoted release, set CENSUS_MANAGER_FILE.

library(jheem2)
source("commoncode/cache_manager.R")

# Settings ------
Q_ROOT <- Sys.getenv("Q_ROOT", "Q:")
OUTPUT_DIR <- Sys.getenv("SMALLER_CENSUS_OUTPUT", file.path(Q_ROOT, "data_managers"))
CENSUS_MANAGER_FILE <- Sys.getenv("CENSUS_MANAGER_FILE", "")

TOTAL.YEARS.TO.REMOVE <- as.character(2000:2007)
SINGLE.YEAR.AGE.SEX.YEARS.TO.REMOVE <- as.character(2020:2025)
CDC.WONDER.YEARS.TO.REMOVE <- as.character(2018:2019)
SINGLE.YEAR.AGE.YEARS.TO.KEEP <- as.character(2005:2017)

FULL.STRATIFICATION.DIMENSIONS <- c("age", "race", "ethnicity", "sex")

# Load the current census manager ------
if (nzchar(CENSUS_MANAGER_FILE)) {
    census.manager <- load.data.manager(name = "census.manager", file = CENSUS_MANAGER_FILE)
} else {
    census.manager <- load.data.manager.from.cache("census.manager.rdata", set.as.default = F)
}

# Work on a copy so the loaded manager is left as it was
smaller.census.manager <- copy.data.manager(
    census.manager,
    name = "smaller.census.manager",
    description = "Census manager trimmed to the population, births and deaths data used by the models"
)

# The data, url and details live in the R6 object's private environment, as
# parallel nested lists: [[outcome]][[metric]][[source]][[ontology]][[stratification]]
private.env <- smaller.census.manager$.__enclos_env__$private
DATA.TYPES <- c("i.data", "i.url", "i.details")

# Helpers ------

#' @title Drop years from one stratification array
#' @param arr An array from the data manager (data, url or details) with a 'year' dimension
#' @param years.to.remove Character vector of years to drop
#' @return The subset array, or NULL if no years remain
drop.years.from.array <- function(arr, years.to.remove) {
    dim.names <- dimnames(arr)
    if (is.null(arr) || !("year" %in% names(dim.names))) return(arr)

    keep <- !(dim.names$year %in% years.to.remove)
    if (all(keep)) return(arr)
    if (!any(keep)) return(NULL)

    indices <- lapply(dim(arr), seq_len)
    indices[[which(names(dim.names) == "year")]] <- which(keep)
    do.call(`[`, c(list(arr), indices, list(drop = FALSE)))
}

#' @title Apply a function to every stratification array of one outcome
#' @param outcome The outcome name
#' @param fn function(arr, metric, source, ontology, stratification) returning the new array or NULL
#' @return Nothing; updates data, url and details in place
modify.outcome.arrays <- function(outcome, fn) {
    for (data.type in DATA.TYPES) {
        outcome.list <- private.env[[data.type]][[outcome]]
        if (is.null(outcome.list)) next

        for (metric in names(outcome.list))
            for (source in names(outcome.list[[metric]]))
                for (ontology in names(outcome.list[[metric]][[source]]))
                    for (strat in names(outcome.list[[metric]][[source]][[ontology]])) {
                        arr <- outcome.list[[metric]][[source]][[ontology]][[strat]]
                        # Assigning NULL to a list element deletes it
                        outcome.list[[metric]][[source]][[ontology]][[strat]] <-
                            fn(arr, metric, source, ontology, strat)
                    }

        private.env[[data.type]][[outcome]] <- prune.empty(outcome.list)
    }
}

#' @title Drop empty elements from a nested list, bottom up
#' @param x A nested list
#' @return The list with NULL or empty branches removed
prune.empty <- function(x) {
    if (!is.list(x) || is.array(x)) return(x)
    x <- lapply(x, prune.empty)
    x[!vapply(x, function(el) is.null(el) || (is.list(el) && !is.array(el) && length(el) == 0), logical(1))]
}

#' @title List each stratification array of one outcome with its years
#' @param outcome The outcome name
#' @return A data frame: metric, source, ontology, stratification, years, n.values
summarize.outcome <- function(outcome) {
    outcome.list <- private.env$i.data[[outcome]]
    rows <- list()
    for (metric in names(outcome.list))
        for (source in names(outcome.list[[metric]]))
            for (ontology in names(outcome.list[[metric]][[source]]))
                for (strat in names(outcome.list[[metric]][[source]][[ontology]])) {
                    arr <- outcome.list[[metric]][[source]][[ontology]][[strat]]
                    years <- dimnames(arr)$year
                    rows[[length(rows) + 1]] <- data.frame(
                        metric = metric, source = source, ontology = ontology,
                        stratification = strat,
                        years = if (is.null(years)) NA else paste(range(years), collapse = "-"),
                        n.values = length(arr))
                }
    do.call(rbind, rows)
}

cat("=== Population BEFORE ===\n")
print(summarize.outcome("population"))

# Population: keep only total and fully stratified ------
is.total.or.fully.stratified <- function(arr) {
    other.dims <- setdiff(names(dimnames(arr)), c("year", "location"))
    length(other.dims) == 0 || setequal(other.dims, FULL.STRATIFICATION.DIMENSIONS)
}

modify.outcome.arrays("population", function(arr, metric, source, ontology, strat) {
    if (is.total.or.fully.stratified(arr)) arr else NULL
})

# Population: total population 2000-2007 ------
modify.outcome.arrays("population", function(arr, metric, source, ontology, strat) {
    if (setequal(names(dimnames(arr)), c("year", "location")))
        drop.years.from.array(arr, TOTAL.YEARS.TO.REMOVE)
    else arr
})

# Population: single-year age * sex for 2020-2025 ------
# (step 1 already drops a year__location__age__sex array; this also catches the
# 2020-2025 years if they sit in a fully stratified single-year array)
modify.outcome.arrays("population", function(arr, metric, source, ontology, strat) {
    dims <- names(dimnames(arr))
    if (ontology == "single.year.age.census" && all(c("age", "sex") %in% dims))
        drop.years.from.array(arr, SINGLE.YEAR.AGE.SEX.YEARS.TO.REMOVE)
    else arr
})

# Population: CDC Wonder 2018-2019 ------
modify.outcome.arrays("population", function(arr, metric, source, ontology, strat) {
    if (source == "cdc_wonder") drop.years.from.array(arr, CDC.WONDER.YEARS.TO.REMOVE) else arr
})

# births.denominator: remove entirely ------
for (data.type in DATA.TYPES)
    private.env[[data.type]][["births.denominator"]] <- NULL

# Also un-register it, unless another outcome uses it as a denominator
uses.births.denominator <- vapply(private.env$i.outcome.info, function(info) {
    identical(info$denominator.outcome, "births.denominator")
}, logical(1))
if (!any(uses.births.denominator)) {
    private.env$i.outcome.info[["births.denominator"]] <- NULL
} else {
    cat("Note: births.denominator data removed but kept registered; it is the denominator for:",
        paste(names(uses.births.denominator)[uses.births.denominator], collapse = ", "), "\n")
}

# deaths: remove county-level census.deaths ------
modify.outcome.arrays("deaths", function(arr, metric, source, ontology, strat) {
    if (source == "census.deaths") NULL else arr
})

# Checks ------
cat("\n=== Population AFTER ===\n")
population.after <- summarize.outcome("population")
print(population.after)

# Single-year age population for 2005-2017 must still be there
single.year.full <- population.after[population.after$ontology == "single.year.age.census", ]
single.year.arrays <- lapply(seq_len(nrow(single.year.full)), function(i) {
    r <- single.year.full[i, ]
    private.env$i.data$population[[r$metric]][[r$source]][[r$ontology]][[r$stratification]]
})
single.year.years <- unique(unlist(lapply(single.year.arrays, function(arr) {
    if ("age" %in% names(dimnames(arr))) dimnames(arr)$year
})))
missing.years <- setdiff(SINGLE.YEAR.AGE.YEARS.TO.KEEP, single.year.years)
if (length(missing.years) > 0)
    stop("Single-year age population is missing for: ", paste(missing.years, collapse = ", "))

stopifnot(is.null(private.env$i.data[["births.denominator"]]))
stopifnot(!("census.deaths" %in% unlist(lapply(private.env$i.data$deaths, names))))

cat("\nAll checks passed.\n")

# Save ------
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)
output.file <- file.path(OUTPUT_DIR, "smaller.census.manager.rdata")
save(smaller.census.manager, file = output.file)
cat("Saved", output.file, sprintf("(%.1f MB)\n", file.size(output.file) / 1024^2))
