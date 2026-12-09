# ****************************************************************************************************
# PROPORTION MSM OF MEN, BY RACE ----
# ****************************************************************************************************
# Moved out of R/shield_specification_helpers.R (Dec 2026) so it is easier to read.
# Sourced by shield_source_code.R (and tests/shield_test_bootstrap.R) right after the specification helpers.
#
# get.proportion.msm.of.male.by.race.functional.form()   used by shield_specification.R
#   -> get.best.guess.msm.proportions()                  also used by shield_likelihoods.R
#        -> helpers: get.msm.males.by.county.age.race(), fit.msm.to.county.totals(),
#                    get.brfss.msm.race.ratio.targets(), solve.within.county.msm.race.shares()
# See analysis/calibration/prop_msm_urban_correction_example.R for a step-by-step example on Baltimore / Maryland.
# ****************************************************************************************************

## get msm popualtion proportion ----

## get.proportion.msm.of.male.by.race.functional.form ----
#'
#' @title get.proportion.msm.of.male.by.race.functional.form
#' @description Generates proportion of male who are msm by race
#' @param location location
#' @param specification.metadata specification.metadata
#' @return returns a static functional form for the proportion
get.proportion.msm.of.male.by.race.functional.form <- function(location, specification.metadata)
{
    best.guess.proportions = get.best.guess.msm.proportions(location = location,
                                                            specification.metadata = specification.metadata,
                                                            census.years = DEFAULT.POPULATION.YEARS,
                                                            keep.race = T,
                                                            keep.age = F)
    create.static.functional.form(best.guess.proportions,
                                  link = 'log',
                                  value.is.on.transformed.scale = F)
}

## helpers for get.best.guess.msm.proportions ----
# The race ratios that BRFSS reports for a state are measured over the whole state, so they already
# include where each race lives (e.g. most Black men in MD live in Baltimore city, where Emory's MSM
# share is high). get.best.guess.msm.proportions() applies the race ratios inside every county and then
# scales each county to Emory, which adds geography a second time. So we do not use BRFSS's ratios
# inside counties directly. For each state, we look for the ratios inside counties that give back the
# state's BRFSS ratios when the whole state is run through the same steps.
# See analysis/calibration/prop_msm_urban_correction_example.R (Part 3) for a step-by-step example on Maryland.
# Assumption: within a state, the ratio between races is the same in every county.

#' @title get.msm.males.by.county.age.race
#' @description Census men by county, single-year age and BRFSS race (black / hispanic / other).
#'   Hispanic men of any race are 'hispanic'; the others keep their census race, which is then mapped
#'   to the BRFSS races. Empty cells are set to 1.
#' @param counties county codes (or 'US')
#' @param years census years (averaged if several)
#' @param brfss.races races used in the BRFSS proportion msm data
#' @return array [location x age x race]; counties with no census data are dropped
get.msm.males.by.county.age.race <- function(counties, years, brfss.races)
{
    ontology.name = if (!is.null(CENSUS.MANAGER$ontologies$single.year.age.census)) 'census' else 'stratified.census'
    males = CENSUS.MANAGER$pull(outcome = 'population',
                                dimension.values = list(location = counties,
                                                        year = years,
                                                        sex = 'male'),
                                keep.dimensions = c('year', 'location', 'age', 'race', 'ethnicity'),
                                source = "census.population",
                                from.ontology.names = ontology.name)
    if (is.null(males))
        stop("Cannot get best-guess msm proportions: we are unable to pull any census data on the number of males")

    # keep the first source only
    if ('source' %in% names(dimnames(males)))
        males = apply(males, setdiff(names(dimnames(males)), 'source'), function(x){ x[1] })
    # average over years (without 'year' in keep.dimensions, the pull would sum the years)
    males = apply(males, c('location', 'age', 'race', 'ethnicity'), mean)

    # drop counties without census data
    has.data = apply(!is.na(males), 'location', all)
    males = males[has.data,,,,drop=FALSE]

    males = restratify.age.counts(males,
                                  desired.age.brackets = CENSUS.AGES,
                                  smooth.infinite.age.to = 101)
    if (is.null(males))
        stop("Cannot get best-guess msm proportions: we are unable to pull any census data on the number of males")

    # race x ethnicity -> one race: Hispanic of any race = 'hispanic', otherwise the census race
    flat.census.reth.mapping = create.ontology.mapping(
        from.dimensions = c('race','ethnicity'),
        to.dimensions = 'race',
        mappings = rbind(
            cbind(dimnames(males)$race,
                  'not hispanic',
                  dimnames(males)$race),
            cbind(dimnames(males)$race,
                  'hispanic',
                  'hispanic')
        ))
    males = flat.census.reth.mapping$apply(males)
    males[males==0] = 1

    # census races -> BRFSS races (black, hispanic, other)
    race.mapping = get.ontology.mapping(from.ontology = dimnames(males)['race'],
                                        to.ontology = list(race=brfss.races))
    if (is.null(race.mapping))
        stop("Cannot get best-guess msm proportions: cannot map the census races to the BRFSS races")
    race.mapping$apply(males)
}

#' @title fit.msm.to.county.totals
#' @description First guess = men x race share (the shares of the county's state), then each county
#'   is scaled so that its MSM share among men 13 and over equals Emory's. The scaling multiplies
#'   every race in a county by the same number, so the ratios between races inside a county are kept.
#' @param males array [location x age x race] from get.msm.males.by.county.age.race()
#' @param msm.by.county named vector [county] of Emory proportion msm
#' @param shares.by.county matrix [county x race] of race shares to use in each county
#' @return array [location x age x race] of fitted numbers of MSM
fit.msm.to.county.totals <- function(males, msm.by.county, shares.by.county)
{
    locations = dimnames(males)$location
    first.guess.n.msm = males
    for (r in dimnames(males)$race)
        first.guess.n.msm[,,r] = males[,,r,drop=FALSE] * shares.by.county[locations, r]

    adult.mask = parse.age.strata.names(dimnames(males)$age)$lower >= 13 # emory only reports proportion of msm among adult men
    first.guess.p.by.county = rowSums(first.guess.n.msm[,adult.mask,,drop=FALSE]) / rowSums(males[,adult.mask,,drop=FALSE])

    scale.factor.by.county = msm.by.county[locations] / first.guess.p.by.county
    first.guess.n.msm * scale.factor.by.county
}

#' @title get.brfss.msm.race.ratio.targets
#' @description The BRFSS ratios between races (to the reference race) for one state: the average of
#'   the yearly log ratios. Years where a value is missing or zero are left out. If the state has no
#'   usable BRFSS data for a race, the average over all state-years (all states except 'US') is used.
#' @param brfss array [year x location x race] of BRFSS proportion msm among men
#' @param state state code (or 'US')
#' @param reference.race race the ratios are taken against
#' @param use.all.state.fallback if FALSE, missing values stay NA instead of using the all-state average
#' @return list with ratios (named vector, one per non-reference race) and reference.share
get.brfss.msm.race.ratio.targets <- function(brfss, state, reference.race = 'other', use.all.state.fallback = TRUE)
{
    races = dimnames(brfss)$race
    other.races = setdiff(races, reference.race)

    calculate = function(x) # x: cells x race
    {
        ratios = sapply(other.races, function(r){
            ok = !is.na(x[,r]) & !is.na(x[,reference.race]) & x[,r] > 0 & x[,reference.race] > 0
            if (any(ok)) exp(mean(log(x[ok,r] / x[ok,reference.race]))) else NA
        })
        reference.share = mean(x[,reference.race][x[,reference.race] > 0], na.rm=TRUE)
        list(ratios = ratios, reference.share = reference.share)
    }
    as.cells = function(locations)
    {
        x = brfss[, locations, , drop=FALSE]
        dim(x) = c(prod(dim(x)[1:2]), dim(x)[3])
        colnames(x) = races
        x
    }

    if (!use.all.state.fallback)
    {
        if (!(state %in% dimnames(brfss)$location))
            return(list(ratios = setNames(rep(NA, length(other.races)), other.races), reference.share = NA))
        return(calculate(as.cells(state)))
    }

    pooled = calculate(as.cells(setdiff(dimnames(brfss)$location, 'US')))
    if (!(state %in% dimnames(brfss)$location))
        return(pooled)

    rv = calculate(as.cells(state))
    missing.races = names(rv$ratios)[is.na(rv$ratios)]
    rv$ratios[missing.races] = pooled$ratios[missing.races]
    if (is.na(rv$reference.share))
        rv$reference.share = pooled$reference.share
    rv
}

#' @title solve.within.county.msm.race.shares
#' @description Finds the race shares to use inside every county of a state, such that running all of
#'   the state's counties through fit.msm.to.county.totals() gives back the state's BRFSS ratios.
#'   Trial and error: run the state, compare the ratios that come out with BRFSS, and adjust each
#'   ratio by (BRFSS / what came out), until they agree.
#'   Only the ratios matter (each county is scaled to Emory), so the reference race keeps its BRFSS share.
#' @param state state code (or 'US')
#' @param targets output of get.brfss.msm.race.ratio.targets()
#' @param years census years
#' @param brfss.races races used in the BRFSS data
#' @param reference.race race the ratios are taken against
#' @param max.iterations most rounds of trial and error before giving up with a warning
#' @param tolerance stop when every ratio changes by less than this fraction in a round (1e-3 = 0.1%).
#'   The inputs are rounded to 0.01, so a tighter fit adds nothing.
#' @return named vector [race] of shares to use inside the state's counties
solve.within.county.msm.race.shares <- function(state, targets, years, brfss.races,
                                                reference.race = 'other',
                                                max.iterations = 100, tolerance = 1e-3)
{
    if (state == 'US')
        state.counties = 'US'
    else
        state.counties = locations::get.contained.locations(state, 'county')

    # Emory and census for every county in the state (counties missing from either are left out)
    msm.by.county = SURVEILLANCE.MANAGER$pull(outcome = "proportion.msm",
                                              dimension.values = list(year=2011,
                                                                      location=state.counties),
                                              sources = "emory")
    if (is.null(msm.by.county))
        stop(paste0("Cannot get best-guess msm proportions: no Emory proportion msm for the counties of '", state, "'"))
    msm.by.county = apply(msm.by.county, 'location', mean, na.rm=T)
    msm.by.county = msm.by.county[!is.na(msm.by.county)]

    males = get.msm.males.by.county.age.race(names(msm.by.county), years, brfss.races)
    msm.by.county = msm.by.county[dimnames(males)$location]

    make.shares = function(ratios)
    {
        shares = c(ratios * targets$reference.share, targets$reference.share)
        names(shares) = c(names(ratios), reference.race)
        shares[brfss.races]
    }

    # BRFSS ratios are among adult men, so compare against adults only (same as fit.msm.to.county.totals)
    adult.mask = parse.age.strata.names(dimnames(males)$age)$lower >= 13

    ratios = targets$ratios # first try: the BRFSS ratios themselves
    converged = FALSE
    for (i in 1:max.iterations)
    {
        shares = make.shares(ratios)
        shares.by.county = matrix(shares, nrow = length(msm.by.county), ncol = length(shares), byrow = TRUE,
                                  dimnames = list(names(msm.by.county), names(shares)))
        fitted.n.msm = fit.msm.to.county.totals(males, msm.by.county, shares.by.county)

        # the ratios that come out for the whole state
        share.out = apply(fitted.n.msm[,adult.mask,,drop=FALSE], 'race', sum) /
            apply(males[,adult.mask,,drop=FALSE], 'race', sum)
        ratios.out = share.out[names(ratios)] / share.out[reference.race]

        adjustment = targets$ratios / ratios.out
        ratios = ratios * adjustment
        if (max(abs(log(adjustment))) < tolerance)
        {
            converged = TRUE
            break
        }
    }
    if (!converged)
        warning(paste0("solve.within.county.msm.race.shares: ratios for '", state, "' did not converge after ", max.iterations, " rounds"))

    make.shares(ratios)
}

## get.best.guess.msm.proportions ----
#'
#' @title get.best.guess.msm.proportions
#' @description generates proportion of male who are msm 
#' @param location location
#' @param specification.metadata specification.metadata
#' @param census.years census years for the male population by county, age and race (averaged if several)
#' @param brfss.years years of BRFSS proportion msm by race to use (averaged); NULL uses every year
#' @param ages agegroups read from specification.metadata$dim.names$age  
#' @param keep.age keep age  
#' @param keep.race keep race  
#' @param return.proportions return proportions or frequency
#' @param na.if.no.brfss if TRUE, return NA (instead of stopping, or using the all-state average) when any
#'   state the location overlaps has no usable BRFSS data for a race in brfss.years
#' @return a 2D matrix showing the proportion of MSM by age (rows) and race (columns)
get.best.guess.msm.proportions <- function(location,
                                           specification.metadata,
                                           census.years = DEFAULT.POPULATION.YEARS,
                                           brfss.years = NULL,
                                           ages = CENSUS.AGES,#specification.metadata$dim.names$age,
                                           keep.age = T,
                                           keep.race = T,
                                           return.proportions = T,
                                           na.if.no.brfss = F)
{
    
    # NOTES FROM ANDREW, NOV 24TH, 2026:
    # TO USE THE NEWER ONTOLOGIES, THE MAPPING STEP IN THE MIDDLE HAD TO BE REVERSED,
    # SO CENSUS IS MAPPED TO BRFSS, NOW THAT BRFSS IS THE SHIELD 3 RACES
    #
    # URBAN CORRECTION (DEC 2026): the race shares used inside counties (step 4) are no longer BRFSS's state
    # averages. For each state, they are solved so that running the whole state through steps 4-5 gives back
    # the state's BRFSS race ratios (see the helpers above and analysis/calibration/prop_msm_urban_correction_example.R).

    if (location=='US'){
        counties='US'
        states='US'
    }else{
        counties = locations::get.contained.locations(location, 'county')
        states = locations::get.overlapping.locations(location, 'state')
    }
    #step1: Get county-level proportions of male who are MSM (available from EMORY)
    # this is the total count for each county-not broken down by age/race
    
    # NEW
    # we use 2011 because it is the only year with county-level Emory data in the Nov-2026 manager (2013 and 2020 are empty for counties)
    proportion.msm.by.county <- SURVEILLANCE.MANAGER$pull(outcome = "proportion.msm",
                                                              dimension.values = list(year=2011,
                                                                                      location=counties),
                                                              sources = "emory")
    
    
    
    if (is.null(proportion.msm.by.county) || !setequal(counties, dimnames(proportion.msm.by.county)$location))
        stop(paste0("Cannot get best-guess msm proportions: we don't have data on proportion msm for all counties in location '", location, "'"))
    
    proportion.msm.by.county = apply(proportion.msm.by.county, 'location', mean, na.rm=T)
    if (any(is.na(proportion.msm.by.county)))
        stop(paste0("Cannot get best-guess msm proportions: we don't have data on proportion msm for all counties in location '", location, "' (we get some NAs)"))
    
    # step2: BRFSS proportion msm by year, state and race (men; 3 JHEEM races: black, hispanic, other)
    # we name the source so a future race-stratified source can't be mixed in
    brfss.dimension.values = list(sex = 'male')
    if (!is.null(brfss.years))
        brfss.dimension.values$year = as.character(brfss.years)
    brfss = SURVEILLANCE.MANAGER$pull(outcome = 'proportion.msm',
                                      sources = 'brfss',
                                      dimension.values = brfss.dimension.values,
                                      keep.dimensions = c('year','location','race'))
    if (is.null(brfss))
    {
        if (na.if.no.brfss)
            return (NA)
        stop("Cannot get best-guess msm proportions: we are unable to pull BRFSS proportion msm by race")
    }
    brfss = apply(brfss, c('year','location','race'), mean, na.rm=T)
    brfss.races = dimnames(brfss)$race
    reference.race = 'other'

    # step3: census men by county, age and race (black / hispanic / other)
    males = get.msm.males.by.county.age.race(counties, census.years, brfss.races)
    if (!setequal(counties, dimnames(males)$location))
        stop(paste0("Cannot get best-guess msm proportions: we don't have census data on men for all counties in location '", location, "'"))
    if (is.null(ages))
        ages = dimnames(males)$age

    # step4: race shares to use inside the counties, solved separately for each state
    # (BRFSS's state ratios already include geography; see the helpers above get.best.guess.msm.proportions)
    # each county gets the shares of its own state
    shares.by.county = matrix(NA, nrow = length(counties), ncol = length(brfss.races),
                              dimnames = list(counties, brfss.races))
    for (state in states)
    {
        if (state == 'US')
            state.counties = 'US'
        else
            state.counties = intersect(counties, locations::get.contained.locations(state, 'county'))
        if (length(state.counties) == 0)
            next

        targets = get.brfss.msm.race.ratio.targets(brfss, state, reference.race = reference.race,
                                                   use.all.state.fallback = !na.if.no.brfss)
        if (any(is.na(targets$ratios)) || is.na(targets$reference.share))
        {
            if (na.if.no.brfss)
                return (NA)
            stop(paste0("Cannot get best-guess msm proportions: no usable BRFSS proportion msm by race for '", state, "'"))
        }
        shares = solve.within.county.msm.race.shares(state, targets, years = census.years,
                                                     brfss.races = brfss.races, reference.race = reference.race)
        shares.by.county[state.counties, ] = rep(shares[brfss.races], each = length(state.counties))
    }
    if (any(is.na(shares.by.county)))
        stop(paste0("Cannot get best-guess msm proportions: could not get race shares for all counties in location '", location, "'"))

    # step5: first guess at the number of MSM in each county (men x race shares), then scale each county
    # so it matches Emory's overall proportion. The scaling is the same for every race in a county,
    # so the ratios between races inside a county are kept.
    fitted.n.msm = fit.msm.to.county.totals(males, proportion.msm.by.county, shares.by.county)
    # step7: reporting: 
    if (keep.race)
    {
        race.mapping = get.ontology.mapping(from.ontology = dimnames(males)['race'],
                                            to.ontology = specification.metadata$dim.names['race'])
        if (is.null(race.mapping))
            stop("Cannot get best-guess msm proportions: we don't have a mapping from census races to the specification's races")
        fitted.n.msm = race.mapping$apply(fitted.n.msm)
        if (return.proportions)
            males = race.mapping$apply(males)
    }
    
    # Map ages
    age.mapping = get.ontology.mapping(from.ontology = dimnames(males)['age'],
                                       to.ontology = list(age=ages))
    if (is.null(age.mapping))
        stop("Cannot get best-guess msm proportions: we don't have a mapping from census ages to the specification's age brackets")
    
    fitted.n.msm = age.mapping$apply(fitted.n.msm)
    if (return.proportions)
        males = age.mapping$apply(males)
    
    # Marginalize to get the probabilities
    keep.dimensions = c('age','race')[c(keep.age, keep.race)]
    
    if (length(keep.dimensions)==0)
    {
        if (return.proportions)
            sum(fitted.n.msm) / sum(males)
        else
            sum(fitted.n.msm)
    }
    else
    {
        if (return.proportions)
            rv = apply(fitted.n.msm, keep.dimensions, sum) / apply(males, keep.dimensions, sum)
        else
            rv = apply(fitted.n.msm, keep.dimensions, sum)
        
        dim.names = dimnames(fitted.n.msm)[keep.dimensions]
        
        dim(rv) = sapply(dim.names, length)
        dimnames(rv) = dim.names
        rv
    }
}

## get.msm.race.risk.ratios ----
#'
#' @title get.msm.race.risk.ratios
#' @description Ratio of the proportion of men who are MSM in each race to the proportion in the reference
#'   race ('other' by default), from get.best.guess.msm.proportions(). With the default races this gives
#'   black vs. other and hispanic vs. other.
#' @param ... passed on to get.best.guess.msm.proportions() (location, specification.metadata, years,
#'   ages, keep.age). keep.race and return.proportions are always TRUE here, since ratios of proportions
#'   by race are needed.
#' @param reference.race race the others are divided by
#' @return if keep.age = F, a named vector [race]; if keep.age = T, an array [age x race]. The reference race is left out.
get.msm.race.risk.ratios <- function(..., reference.race = 'other')
{
    args = list(...)
    if (!is.null(args$keep.race) && !isTRUE(args$keep.race))
        stop("get.msm.race.risk.ratios: keep.race must be TRUE (ratios are by race)")
    if (!is.null(args$return.proportions) && !isTRUE(args$return.proportions))
        stop("get.msm.race.risk.ratios: return.proportions must be TRUE (ratios are of proportions)")
    args$keep.race = TRUE
    args$return.proportions = TRUE

    p = do.call(get.best.guess.msm.proportions, args)

    races = dimnames(p)$race
    if (!(reference.race %in% races))
        stop(paste0("get.msm.race.risk.ratios: reference race '", reference.race, "' is not one of the races (",
                    paste(races, collapse = ', '), ")"))
    other.races = setdiff(races, reference.race)

    # divide each race by the reference race (within each age, if age is kept)
    ref = array.access(p, race = reference.race)
    rv = sapply(other.races, function(r){ as.numeric(array.access(p, race = r)) / as.numeric(ref) })

    if (length(dim(p)) == 1)
    {
        names(rv) = other.races
        rv
    }
    else
    {
        dim.names = c(dimnames(p)[setdiff(names(dimnames(p)), 'race')], list(race = other.races))
        dim(rv) = sapply(dim.names, length)
        dimnames(rv) = dim.names
        rv
    }
}
