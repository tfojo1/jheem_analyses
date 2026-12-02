
# Documentation
# devtools::document("../jheem_analyses/applications/SHIELD/")
# devtools::build_manual("../jheem_analyses/applications/SHIELD/")

# 1. Use @rdname to Group Related Functions
# By using the @rdname tag, you can group multiple functions under the same Rd file.
#This allows you to control the order of documentation by deciding which function goes under which
#@rdname. The documentation of all functions with the same @rdname will be combined under one manual page.


#-- INITIAL POPULATION SIZES --#  ----
## get initial populations sizes for different groups ----

## get.n.initial.female.population ----
#' @title get.n.initial.female.population
#' @description Generates the size of the 'female' population for the given years by calling
#' \code{get.n.initial.population.for.sex} for sex-specific population data.
#' @param location The location for which the population data is being retrieved.
#' @param specification.metadata Metadata for specification.
#' @param years Vector of years for which to retrieve population data. Default is `DEFAULT.POPULATION.YEARS`.
#' @return A 2D matrix showing the number of persons broken down by race (columns) within each age group (rows).
#' @examples
#' get.n.initial.female.population("C.12580", specification.metadata)
#' where: specification.metadata=get.specification.metadata("shield", "C.12580")
get.n.initial.female.population <- function(location, specification.metadata, years=DEFAULT.POPULATION.YEARS)
{
    get.n.initial.population.for.sex(location,
                                     specification.metadata = specification.metadata,
                                     sex = 'female',
                                     years = years)
}

## get.n.initial.male.population ----
#'
#' @title get.n.initial.male.population
#' @description Generates the size of the 'male' population for the given years by calling
#' \code{get.n.initial.population.for.sex} for sex-specific population data.
#' @inheritParams get.n.initial.female.population
#' @inherit get.n.initial.female.population return
get.n.initial.male.population <- function(location, specification.metadata, years=DEFAULT.POPULATION.YEARS)
{
    get.n.initial.population.for.sex(location,
                                     specification.metadata = specification.metadata,
                                     sex = 'male',
                                     years = years)
}

## get.n.initial.population.for.sex ----
#'
#' @title get.n.initial.population.for.sex
#' @description Generates the size of the population for the given years based on sex.
#' @inheritParams get.n.initial.male.population
#' @param sex The sex of the designated population ('male' or 'female').
#' @return A vector of population for the given years.
get.n.initial.population.for.sex <- function(location, specification.metadata, sex, years=DEFAULT.POPULATION.YEARS)
{
    if (length(specification.metadata$dim.names$location) > 1)
        stop("We need to specify what to do with more than one location")
    
    if (location == 'US'){
        counties = 'US'
    }else{
        counties = locations::get.contained.locations(location, 'county')
    }
    if(!is.null(CENSUS.MANAGER$ontologies$single.year.age.census)) {
        pop = CENSUS.MANAGER$pull(outcome = 'population', 
                                  dimension.values = list(year = years, location = counties, sex = sex),
                                  keep.dimensions = c('age', 'race', 'ethnicity', 'sex'),
                                  from.ontology.names = 'census') / length(years)
    } else {
        pop = CENSUS.MANAGER$pull(outcome = 'population', 
                                  dimension.values = list(year = years, location = counties, sex = sex),
                                  keep.dimensions = c('age', 'race', 'ethnicity', 'sex'),
                                  from.ontology.names = 'stratified.census') / length(years)
    }
    
    
    if (length(pop)==0)
        stop("We couldn't find any population data in the census manager")
    
    mapping = get.ontology.mapping(from.ontology = dimnames(pop),
                                   to.ontology = specification.metadata$dim.names[c('age', 'race')])
    
    if (is.null(mapping))
        stop(paste0("Cannot get.n.initial.population.for.sex('",
                    sex,
                    "') - unable to find a mapping from the census to the specification's age and race categorizations"))
    
    mapping$apply(pop, to.dim.names = specification.metadata$dim.names[c('age', 'race')])
}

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
                                                            years = DEFAULT.POPULATION.YEARS,
                                                            keep.race = T,
                                                            keep.age = F)
    create.static.functional.form(best.guess.proportions,
                                  link = 'log',
                                  value.is.on.transformed.scale = F)
}

## get.best.guess.msm.proportions ----
#'
#' @title get.best.guess.msm.proportions
#' @description generates proportion of male who are msm 
#' @param location location
#' @param specification.metadata specification.metadata
#' @param years years  
#' @param ages agegroups read from specification.metadata$dim.names$age  
#' @param keep.age keep age  
#' @param keep.race keep race  
#' @param return.proportions return proportions or frequency
#' @return a 2D matrix showing the proportion of MSM by age (rows) and race (columns)
get.best.guess.msm.proportions <- function(location,
                                           specification.metadata,
                                           years = 2013,
                                           ages = CENSUS.AGES,#specification.metadata$dim.names$age,
                                           keep.age = T,
                                           keep.race = T,
                                           return.proportions = T)
{
    
    # NOTES FROM ANDREW, NOV 24TH, 2026:
    # TO USE THE NEWER ONTOLOGIES, THE MAPPING STEP IN THE MIDDLE HAD TO BE REVERSED,
    # SO CENSUS IS MAPPED TO BRFSS, NOW THAT BRFSS IS THE SHIELD 3 RACES
    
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
    
    # step2: get total population of male 
    # Get number male and flatten race/ethnicity
    # browser()
    if(!is.null(CENSUS.MANAGER$ontologies$single.year.age.census))
        males = CENSUS.MANAGER$pull(outcome = 'population',
                                    keep.dimensions = c('location', 'age','race','ethnicity'),
                                    dimension.values = list(location = counties,
                                                            year = years,
                                                            sex = 'male'),
                                    source="census.population",
                                    from.ontology.names = 'census')[,,,,1,drop=FALSE]
    else
        males = CENSUS.MANAGER$pull(outcome = 'population',
                                    keep.dimensions = c('location', 'age','race','ethnicity'),
                                    dimension.values = list(location = counties,
                                                            year = years,
                                                            sex = 'male'),
                                    source="census.population",
                                    from.ontology.names = 'stratified.census')[,,,,1,drop=FALSE]
    
    dim.names=dimnames(males)[-length(dimnames(males))]
    dim(males)=sapply(dim.names,length)
    dimnames(males)=dim.names
    
    males = restratify.age.counts(males,
                                  desired.age.brackets = CENSUS.AGES,
                                  smooth.infinite.age.to = 101)
    
    if (is.null(males))
        stop("Cannot get best-guess msm proportions: we are unable to pull any census data on the number of males")
    if (is.null(ages))
        ages = dimnames(males)$age
    
    #step 3: define the onthology mapping to remove ethnicity (we are trying to align data with proportion.msm below)
    #converts race/ethnicity to race only
    flat.census.reth = c(dimnames(males)$race, 'hispanic')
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
    
    # step4: read proportion of msm by race from BRFSS
    # Estimate a proportion msm for each race
    # 1. pull BRFSS for the states that overlap this location only (male, 3 JHEEM races: black, hispanic, other)
    #    without the state filter, the pull averages all 45 states + US, and every city gets the national race pattern
    #    e.g. LA: CA black = 0.0225 vs all-states mean = 0.0452 -> black MSM share would be ~2x too high relative to other races
    # 2. we name the source so a future race-stratified source can't be mixed in
    raw.proportion.msm.by.race = SURVEILLANCE.MANAGER$pull(outcome = 'proportion.msm',
                                                           sources = 'brfss',
                                                           dimension.values = list(location = states, sex = 'male'),
                                                           keep.dimensions = c('year','location','race')) # BRFSS year__location__race__sex is only the 3 JHEEM races
    # browser()
    # 3. average over years and states
    if (!is.null(raw.proportion.msm.by.race))
        raw.proportion.msm.by.race = apply(raw.proportion.msm.by.race, 'race', mean, na.rm=T)

    # 4. fallback: if these states have no BRFSS data (or a race is missing), use the mean over all states
    #    BRFSS has no data for DC, ME, NE, NH, OR, SD - a city in only those states would otherwise get nothing
    #    we leave out the 'US' row: its values are about half the state values (e.g. black 0.0227 vs ~0.045), so they don't match
    if (is.null(raw.proportion.msm.by.race) || any(is.na(raw.proportion.msm.by.race))) {
        all.states.proportion.msm.by.race = SURVEILLANCE.MANAGER$pull(outcome = 'proportion.msm',
                                                                      sources = 'brfss',
                                                                      dimension.values = list(sex = 'male'),
                                                                      keep.dimensions = c('year','location','race'))
        all.states.proportion.msm.by.race = apply(all.states.proportion.msm.by.race, c('location','race'), mean, na.rm=T) # location x race
        all.states.proportion.msm.by.race = all.states.proportion.msm.by.race[rownames(all.states.proportion.msm.by.race) != 'US', , drop=F]
        all.states.proportion.msm.by.race = colMeans(all.states.proportion.msm.by.race, na.rm=T)
        if (is.null(raw.proportion.msm.by.race))
            raw.proportion.msm.by.race = all.states.proportion.msm.by.race
        missing.races = names(raw.proportion.msm.by.race)[is.na(raw.proportion.msm.by.race)]
        raw.proportion.msm.by.race[missing.races] = all.states.proportion.msm.by.race[missing.races]
    }
    if (any(is.na(raw.proportion.msm.by.race)))
        stop("Cannot get best-guess msm proportions: we are getting NA proportions MSM by race from BRFSS")
    raw.races = names(raw.proportion.msm.by.race)
    
    # This step doesn't work when the "from ontology" is the 3 JHEEM races and the "to ontology" is bigger, for instance the "census" races (or previously called "stratified census")
    # race.mapping = get.ontology.mapping(from.ontology = list(race=raw.races),
    #                                     to.ontology = dimnames(males)['race'])
    race.mapping = get.ontology.mapping(from.ontology = dimnames(males)['race'],
                                        to.ontology = list(race=raw.races))
    
    if (is.null(race.mapping))
        stop("Cannot map from the BRFSS race ontology for census ontology to brfss ontology")
    
    dim(raw.proportion.msm.by.race) = c(race=length(raw.proportion.msm.by.race))
    dimnames(raw.proportion.msm.by.race) = list(race=raw.races)
    
    # NEW: Mapping goes the other way, now.
    proportions.msm.by.race = raw.proportion.msm.by.race
    
    population.male.by.race = race.mapping$apply(males)
    # proportions.msm.by.race = race.mapping$apply(raw.proportion.msm.by.race)
    
    # if (all(is.na(proportions.msm.by.race)))
    #     stop("Cannot get best-guess msm proportions: we are getting NA proportions MSM by race at the state level (from BRFSS)")
    
    # proportions.msm.by.race[is.na(proportions.msm.by.race)] = mean(proportions.msm.by.race[setdiff(names(proportions.msm.by.race), 'american indian or alaska native')], na.rm=T)
    
    # step6: now that we have sorted out the dimensions, we can use the race.specific estiamtes from BRFSS and apply them to the male population in each county
    # then we compare the calculated proportion of msm with the original proportions reported from EMORY and scale it so that they agree
    # First guess at the number of MSM in each county:
    first.guess.n.msm = sapply(dimnames(population.male.by.race)$race, function(r){
        if (length(dim(males)) == 2) 
            population.male.by.race[,r] * proportions.msm.by.race[r]# for the national model, we have 2 dimentions, age and race
        else 
            population.male.by.race[,,r] * proportions.msm.by.race[r]  # For local models, we have 3 dimensions, age, location, race
    })# '@TODD: to be reviewed
    dim.names = dimnames(population.male.by.race)
    dim(first.guess.n.msm) = sapply(dim.names, length)
    dimnames(first.guess.n.msm) = dim.names
    
    # Scale it to hit the overall proportions in each msm 
    parsed.census.ages = parse.age.strata.names(dimnames(first.guess.n.msm)$age)
    adult.mask = parsed.census.ages$lower >=13 #emory only reports proporiton of msm among adult male
    
    
    first.guess.p.by.county = rowSums(first.guess.n.msm[,adult.mask,,drop=F]) / rowSums(population.male.by.race[,adult.mask,,drop=F])
    
    scale.factor.by.county = proportion.msm.by.county / first.guess.p.by.county 
    
    fitted.n.msm = first.guess.n.msm * scale.factor.by.county 
    # This method ensures that the final estimates align with both the overall MSM proportion from Emory and the racial distribution from BRFSS, 
    # capturing both racial heterogeneity and county-level variation
    males = population.male.by.race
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






## get.fertility.rate.functional.form ----
#-- FERTILITY --# ----
#' @title get.fertility.rate.functional.form
#' @description generating a functional form for fertility rates based on census data (see inputs/estimate_fertility_rate.R)
#' @param location location
#' @param specification.metadata specification.metadata
#' @param population.years years for which data is available
#' @return a spline functional form for fertility rates by age, race, year 
get.fertility.rate.functional.form<-function(location, specification.metadata, population.years=DEFAULT.FERTILITY.RATE.YEARS){ 
    # pull fertility rates for location
    mapped.fertility.rates=get.fertility.rates.from.census(location, specification.metadata,population.years) 
    #
    if (length(mapped.fertility.rates)==0)
        stop(paste0("Cannot get.fertility.rates.from.census() - no 'fertility' data are available in the CENSUS.MANAGER for the counties in location '", location, "' (",
                    locations::get.location.name(location), ")"))
    #fit a Gaussian model to the data; we will use this model to estimate fertility.rate at the knots 
    #alternatively, we could use an average of 5 years around each knot
    # reshape into a datafram
    df= reshape2::melt(mapped.fertility.rates, varnames = c("age", "race", "year"), value.name = "fertility.rate")
    #fit a 3 way model of age race year:
    fit=glm(fertility.rate ~ age * race*year, data = df, family ='gaussian' )
    target.dims=dim(mapped.fertility.rates)[1:2]
    target.dimnames=dimnames(mapped.fertility.rates)[1:2]
    
    # function to predict the fertility rate in a given year
    predict.fertility.rate<-function(fit,time,target.dims,target.dimnames){
        # predict it for the given time point
        predicted.values <- predict(fit, type = "response",newdata=df[df$year==time,])
        # mapp the dimensions
        predicted.values =array(predicted.values,dim =target.dims,dimnames =  target.dimnames) 
    } 
    # predict values for each knot:
    knot1=predict.fertility.rate(fit,2010,target.dims,target.dimnames)
    knot2=predict.fertility.rate(fit,2020,target.dims,target.dimnames)
    
    #define a spline function with 2 knots, and use a modifier to project forward
    ff=create.natural.spline.functional.form(knot.times = c(time1=2010, time2=2020),
                                             knot.values = list(time1=knot1,time2=knot2), #estimated from linear regression above
                                             knot.link = 'log',
                                             knots.are.on.transformed.scale = F,
                                             #how to project forward:
                                             #since linear projections are too extreme, we multiply future prediction by a modifier set at 0.5
                                             after.time = 2030,
                                             after.modifier = 0.5,#modifier.min and .max could sample
                                             overwrite.modifiers.with.alphas = T, # we sampled after modifier in calibration and he should write over the default value here (not added to it)
                                             modifiers.apply.to.change = T, # if True, modifier is multiplied into diff between knot1 and knot2 values; if False, modifier is multiplied into knot2 value
                                             min = 0 # this is to prevent values from falling below 0
                                             #@TODD: how does this modify the behavior
    )
    return(ff)
    # we can run this to see the example plot:
    #ff=create.natural.spline.functional.form(knot.times = c(time1=2010, time2=2020),
    # knot.values = list(time1=knot1,time2=knot2), #estimated from linear regression above
    # #how to project forward:
    # #since linear projections are too extereme, we multiply future prediction by a modifier set at 0.5
    # after.time = 2030,
    # after.modifier = 0.5,#modifier.min and .max could sample
    # modifiers.apply.to.change = T, # if True, modifier is multiplied into diff between knot1 and knot2 values; if False, modifier is multiplied into knot2 value
    # min = 0 # this is to prevent values from falling below 0
    # )
    # qplot(2007:2040,sapply(ff$project(2007:2040),function(x){x[[12]]}))
}

## get.fertility.rates.from.census ----
#' @title get.fertility.rates.from.census
#' @description reading the fertility rates from the census manager
#' @param location location
#' @param specification.metadata specification.metadata
#' @param population.years population.years
#' @return returning the fertility rates in the correct dimension
get.fertility.rates.from.census<-function(location, specification.metadata, population.years=DEFAULT.FERTILITY.RATE.YEARS){
    #1- extract data from the census manager
    if (location=='US'){
        counties='US'
    }else{
        counties=locations::get.contained.locations(location, 'county') #extract the counties for the given location
        allCounties=(dimnames(CENSUS.MANAGER$data$fertility.rate$estimate$cdc.wonder.natality$cdc.fertility$year__location__age__race__ethnicity)$location)
        #remove counties that are missing
        counties=intersect(counties,allCounties)
    }
    if(length(counties)==0)
        stop(paste0("Cannot get.fertility.rates.from.census() - no 'fertility' data are available in the CENSUS.MANAGER for the counties in location '", location, "' (",
                    locations::get.location.name(location), ")"))
    
    fertility.rate = CENSUS.MANAGER$pull(outcome='fertility.rate',
                                         location = counties,
                                         year= population.years,
                                         keep.dimensions = c('location','age','race', 'ethnicity','year'),  
                                         na.rm=TRUE)
    if (is.null(fertility.rate))
        stop(paste0("Cannot get.fertility.rates.from.census() - no 'fertility' data are available in the CENSUS.MANAGER for the counties in location '", location, "' (",
                    locations::get.location.name(location), ")"))
    female.population=CENSUS.MANAGER$pull(outcome='female.population',
                                          location = counties,
                                          year= population.years,
                                          keep.dimensions = c('location','age','race', 'ethnicity','year'),  
                                          na.rm=TRUE)
    
    female.population[is.na(fertility.rate)]<-NA #we assume anywhere that fertility rate is NA, female population should be NA (ptherwise we count them in denom without accessing their birth ifo)
    births=fertility.rate*female.population
    
    #2-map the dimensions to the target dimensions
    # target.dimnames: we set this manually to include female of childbearing ages and correct years
    #@PK: I need to make this more generalizable 
    target.dimnames=target.dimnames <- list(
        age = c(  "15-19 years", "20-24 years", "25-29 years", "30-34 years",
                  "35-39 years", "40-44 years"  ),
        race = c("black", "hispanic", "other"),
        year = as.character(population.years)
    )
    
    mapped.births=map.value.ontology(births, 
                                     target.dim.names = target.dimnames,
                                     na.rm = TRUE)
    mapped.female.population=map.value.ontology(female.population, 
                                                target.dim.names = target.dimnames,
                                                na.rm = TRUE)
    mapped.fertility.rate=mapped.births/mapped.female.population
    
    return(mapped.fertility.rate)
}

## get.general.mortality.rates.functional.form ----
#-- MORTALITY --# --#----
#' @title get.general.mortality.rates.functional.form
#' @description generating a functional form for mortality rates based on census data
#' @param location location
#' @param specification.metadata specification.metadata
#' @param population.years population.years
#' @return a functional form for mortality rates to be used in the specification
get.general.mortality.rates.functional.form = function(location, specification.metadata, population.years=DEFAULT.MORTALITY.RATE.YEARS)
{
    
    rates = get.general.mortality.rates(location=location,
                                        specification.metadata = specification.metadata) 
    
    create.static.functional.form(value = rates,
                                  link = "log",
                                  value.is.on.transformed.scale = F) # not giving the log rates; don't need to transform this value
}

## get.general.mortality.rates ----
#' @title get.general.mortality.rates
#' @description reading the mortality rates from the census manager (approximating them off state-level data)
#' @param location location
#' @param specification.metadata specification.metadata
#' @param year.ranges year.ranges  
#' @return returning the mortality rates for each MSA (location) in the correct dimension
get.general.mortality.rates <- function(location,
                                        specification.metadata,
                                        year.ranges = DEFAULT.MORTALITY.RATE.YEARS){
    # The code is designed for modeling MSAs, where each MSA consists of a collection of counties.
    # County-level mortality data is not fully stratified, but state-level data is available with stratification.
    # Note: Some MSAs span over multiple states (e.g., Washington DC).
    # To estimate the MSA-level mortality rate, we extract the counties within each MSA, map these counties to their corresponding states,
    # and then take a weighted average of the state-level rates to approximate the MSA-level mortality rate.
    
    #1-For the national model, pull data from all counties and states in the US.
    if (location=='US'){
        counties='US'
        states='US'
        deaths = CENSUS.MANAGER$pull(outcome = 'deaths',
                                     location = counties,
                                     from.ontology.names = "census.cdc.wonder.births.deaths",
                                     keep.dimensions = c('year','age','race', 'ethnicity', 'sex', 'location'))
        if (is.null(deaths))
            stop("Error in get.general.mortality.rates() - unable to pull any metro.deaths data for the requested years")
        
        # Pull the death denominator:
        population = CENSUS.MANAGER$pull(outcome = 'deaths.denominator', 
                                         location = states, 
                                         keep.dimensions = c('year','age','race', 'ethnicity', 'sex', 'location'))
        if (is.null(population))
            stop("Error in get.general.mortality.rates() - unable to pull any metro.deaths.denominator data for the requested years")
        population[is.na(deaths)] = NA #remove the stratifications with no denominator
        
        # Map numerator (deaths) and denominator (population) to the age, race, and sex of the model specification # then divide the two
        target.dim.names = c(list(location=states), specification.metadata$dim.names[c('age','race','sex')])
        national.mortality.rate = map.value.ontology(deaths, target.dim.names=target.dim.names, na.rm = T) / 
            map.value.ontology(population, target.dim.names=target.dim.names, na.rm = T)
        
        return(national.mortality.rate)
    }else{
        #2-For MSA models, collect data from all counties and the states that those counties may overlap with
        counties=locations::get.contained.locations(location, 'county') #extract the counties for the given location
        states = unique(locations::get.containing.locations(counties, 'state')) # construct the states: 
        
        # Pull the deaths - I expect this will be indexed by year, county, race, ethnicity, and sex (not necessarily in that order)
        deaths = CENSUS.MANAGER$pull(outcome = 'metro.deaths', 
                                     location = states, 
                                     year= year.ranges, 
                                     keep.dimensions = c('year','age','race', 'ethnicity', 'sex', 'location'))
        
        if (is.null(deaths))
            stop("Error in get.general.mortality.rates() - unable to pull any metro.deaths data for the requested years")
        
        # Pull the death denominator
        population = CENSUS.MANAGER$pull(outcome = 'metro.deaths.denominator', 
                                         location = states, 
                                         year= year.ranges, 
                                         keep.dimensions = c('year','age','race', 'ethnicity', 'sex', 'location'))
        if (is.null(population))
            stop("Error in get.general.mortality.rates() - unable to pull any metro.deaths.denominator data for the requested years")
        population[is.na(deaths)] = NA
        
        # Map numerator (deaths) and denominator (population) to the age, race, and sex of the model specification
        # then divide the two
        target.dim.names = c(list(location=states), specification.metadata$dim.names[c('age','race','sex')])
        
        rates.by.state = map.value.ontology(deaths, target.dim.names=target.dim.names, na.rm = T) / 
            map.value.ontology(population, target.dim.names=target.dim.names, na.rm = T)
        
        # This is not a useful check since some states like WV might actually have
        # zero population for some strata.
        # if (any(is.na(rates.by.state)))
        #   stop("getting NA values in rates.by.state in get.general.mortality.rates()")
        
        if (length(states)==1)
            rates.by.state[1,,,]
        else
        {
            #3-If there is more than one state involved, we should weight counties based on proportion of their popualtion in the state
            if(!is.null(CENSUS.MANAGER$ontologies$single.year.age.census)) {
                county.populations = CENSUS.MANAGER$pull(outcome = 'population',
                                                         dimension.values = list(location=counties,
                                                                                 year=year.ranges),
                                                         from.ontology.names = 'census')
            } else {
                county.populations = CENSUS.MANAGER$pull(outcome = 'population',
                                                         dimension.values = list(location=counties,
                                                                                 year=year.ranges),
                                                         from.ontology.names = 'stratified.census')
            }
            
            if (is.null(county.populations))
                stop("Error in get.general.mortality.rates(): cannot get populations for the component counties")
            
            county.populations = apply(county.populations,
                                       'location', mean, na.rm=T)
            total.population = sum(county.populations, na.rm=T)
            
            state.weights = sapply(states, function(st){
                counties.in.state.and.loc = intersect(counties,
                                                      locations::get.contained.locations(st, 'county'))
                
                sum(county.populations[counties.in.state.and.loc], na.rm=T)/total.population
            })
            
            # Will sum with na.rm=T to allow for when stratified populations might have
            # been zero, such as in West Virginia (for C.47900)
            apply(state.weights * rates.by.state, c('age','race','sex'), sum, na.rm=T)
        }
    }
}


##-- CONTACT TRACING: RATE OF CONTACTS PER CASE --## ----
##-------------------------##

## get.rate.of.contacts.per.case ----
#' @title Get rate of contacts identified by contact tracing (as a rate per index case)
#' @description  This is a function used to calculate a quantity value in the specification which is too complicated to be calculated by an expression. It takes the diagnosis rate for index cases ('index.case.diagnosis.rate'), and sums up, for each 'from contact' in the contact matrix, the proportion of to.contacts who could be connected multiplied by their index-case diagnosis rate
#' @param index.case.diagnosis.rate The value of the model quantity representing the diagnosis rate among index cases
#' @param sexual.contact.matrix The value of the model quantity rate representing the contact matrix (the sum across all from strata for any to stratum should equal 1)
#' @param specification.metadata
#' @return A 3-d array (indexed [age, race, sex]) representing the distribution of contacts per case. Note, NOT the contact who are screened, but the contacts who could be screened
get.rate.of.contacts.per.case = function(index.case.diagnosis.rate,
                                         sexual.contact.matrix,
                                         specification.metadata)
{
    
    # From Todd: I believe that the way we have written the specification, index.case.diagnosis.rate and sexual.contact will always have the required dimensions
    #   but just in case not, I am putting this check here.
    # Could use array.expand if needed if this ever throws an error
    
    expected.contact.matrix.dimensions  = c('age.to','race.to','sex.to','age.from','race.from','sex.from')
    expected.diagnosis.rate.dimensions = c('age','race','sex','stage')
    expected.diagnosis.rate.dim.names = specification.metadata$dim.names[expected.diagnosis.rate.dimensions]
    expected.diagnosis.rate.dim.names$stage = c('primary','secondary','early.latent')
    
    #    if (length(expected.contact.matrix.dimensions) != length(dim(sexual.contact.matrix)) ||
    #        any(expected.contact.matrix.dimensions != names(dim(sexual.contact.matrix))))
    #      stop(paste0("The sexual.contact.matrix does not have the expected dimensions in the expected order"))
    
    #    if (length(expected.diagnosis.rate.dimensions) != length(dim(index.case.diagnosis.rate)) ||
    #        any(expected.diagnosis.rate.dimensions != names(dim(index.case.diagnosis.rate))))
    #      stop(paste0("The index.case.diagnosis.rate does not have the expected dimensionsin the expected order"))
    
    index.case.diagnosis.rate = expand.array(to.expand = index.case.diagnosis.rate,
                                             target.dim.names = expected.diagnosis.rate.dim.names)
    
    sexual.contact.matrix = expand.array(to.expand = sexual.contact.matrix,
                                         target.dim.names = specification.metadata$dim.names[expected.contact.matrix.dimensions])
    
    
    # Sum up just the stages who will get tracing done
    # index.case.diagnosis.rate: index cases who gets traced
    index.cases.who.get.traced = rowSums(index.case.diagnosis.rate[,,,c('primary','secondary','early.latent')], dims = 3)
    
    rv = sapply(specification.metadata$dim.names$sex, function(sex){
        sapply(specification.metadata$dim.names$race, function(race){
            sapply(specification.metadata$dim.names$age, function(age){
                
                sum(index.cases.who.get.traced * as.numeric(sexual.contact.matrix[,,,age,race,sex]))
                
            })
        })
    })
    
    dim.names = specification.metadata$dim.names[c('age','race','sex')]
    dim(rv) = vapply(dim.names, length, FUN.VALUE = integer(1))
    dimnames(rv) = dim.names
    
    rv
}


## get.empiric.aging.rates ----
#-- AGING --# ----
#' #' @title get.empiric.aging.rates
#' #' @description  creates a spline function for aging rates
#' #' @param location location
#' #' @param specification.metadata specification.metadata
#' #' @param years knots
#' #' @return returns a vector of aging rates that is proportional to each compartment size
get.empiric.aging.rates <- function(location, specification.metadata,
                                    years=c('time1'=2010,'time2'=2020) )
{
    aging.rates = do.get.empiric.aging.rates(location = location,
                                             specification.metadata = specification.metadata,
                                             years = years)
    
    create.natural.spline.functional.form(knot.times = years,
                                          knot.values = aging.rates,
                                          link = 'log',
                                          knots.are.on.transformed.scale = F)
}

## do.get.empiric.aging.rates ----
#' #' @title do.get.empiric.aging.rates
#' #' @description  retrieves the data required for computing emperic aging rates
#' #' @param location location
#' #' @param specification.metadata specification.metadata
#' #' @param years knots
#' #' @return returns a list of aging rates that is proportional to each compartment size between the years identified
do.get.empiric.aging.rates <- function(location, 
                                       specification.metadata,
                                       years=c('time1'=2010,'time2'=2020)
                                       # force.match.age.brackets.to.before.smoothing = NULL #if we wanted to use diff age brackets
)
{
    if (location=='US')
        counties='US'
    else
        counties = locations::get.contained.locations(location, 'county')
    # pull data
    years.to.pull = min(years):max(years)
    if(!is.null(CENSUS.MANAGER$ontologies$single.year.age.census)) {
        pop = CENSUS.MANAGER$pull(outcome='population',
                                  dimension.values = list(location = counties,
                                                          year = as.character(years.to.pull)),
                                  keep.dimensions = c('year','age','race','ethnicity','sex'),
                                  from.ontology.names = 'census')
    } else {
        pop = CENSUS.MANAGER$pull(outcome='population',
                                  dimension.values = list(location = counties,
                                                          year = as.character(years.to.pull)),
                                  keep.dimensions = c('year','age','race','ethnicity','sex'),
                                  from.ontology.names = 'stratified.census')
    }
    
    if (is.null(pop))
        stop("There was no population data at all for location ", location, " between ", min(years), " and ", max(years))
    #
    max.year = max(as.numeric(dimnames(pop)$year))
    min.year = min(as.numeric(dimnames(pop)$year))
    
    #1- map RACE ontology:
    race.mapping = get.ontology.mapping(dimnames(pop)[c('race','ethnicity')],
                                        specification.metadata$dim.names['race'])
    pop = apply(pop, c('year','age','race','ethnicity','sex'), sum, na.rm=T)
    pop = race.mapping$apply(pop)
    # dimnames(pop)
    #@TODD: how can we make sure that age is reported as yearly numerical values and what to do if it's not
    
    # if (!is.null(force.match.age.brackets.to.before.smoothing))
    # {
    #   age.mapping = get.ontology.mapping(from.ontology = dimnames(pop)['age'],
    #                                      to.ontology = list(age=force.match.age.brackets.to.before.smoothing))
    #   
    #   if (is.null(age.mapping))
    #     stop("Cannot infer empiric aging rates: don't know how to map age to the brackets given in 'force.match.age.brackets.to.before.smoothing'")
    #   pop = age.mapping$apply(pop)
    # }
    
    min.specification.age = specification.metadata$age.lower.bounds[1]
    max.specification.age = max(specification.metadata$age.upper.bounds[specification.metadata$age.upper.bounds<Inf])
    
    pop = restratify.age.counts(pop,
                                desired.age.brackets = min.specification.age:max.specification.age,
                                smooth.infinite.age.to = 101,
                                allow.extrapolation = T)
    
    # Compute aging rates:
    aging.rates = lapply(years, function(year){
        year = as.character(min(max(year,min.year),max.year)) #!onces the census data end, it applies the last year of data and projects that forward  (e.g., for 2030, it uses data in 2017)
        raw.rates = sapply(1:(specification.metadata$n.ages-1), function(age.index){
            age.upper.bound = specification.metadata$age.upper.bounds[age.index] - 1
            age.lower.bound = specification.metadata$age.lower.bounds[age.index]
            age.bracket.ages = paste0(age.lower.bound:age.upper.bound, ' years')
            age.bracket.ages[age.bracket.ages == '1 years'] = '1 year'
            
            #@Todd:we have an issue here with <1 year and 1 year agegroups. and also 85+ years
            # if (age.bracket.ages[1]=="0 years") age.bracket.ages[1]<-"< 1 year"
            # if (age.bracket.ages[2]=="1 years") age.bracket.ages[2]<-"1 year"
            #@Todd: what about those over 64 years?
            
            # aging rate for the last agegroup in each braket
            pop[year, paste0(age.upper.bound, ' years'),,] /
                colSums(pop[year,age.bracket.ages,,], dims=1)
        })
        dim.names = c(dimnames(pop)[c('race','sex')], list(age=specification.metadata$dim.names$age[-1]))
        dim(raw.rates) = sapply(dim.names, length)
        dimnames(raw.rates) = dim.names
        
        # reconfiguring the dimensions:
        desired.dim.names = specification.metadata$dim.names[c('age','race','sex')]
        desired.dim.names$age = desired.dim.names$age[-length(desired.dim.names$age)] #TODD: why are we excluding the last agegroup here?
        
        # mapping to our sex groups
        sex.mapping = c(msm='male', heterosexual_male='male', female='female')
        rates.by.sex = sapply(desired.dim.names$sex, function(sex){
            sex.from = sex.mapping[sex]
            if (is.na(sex.from))
                stop("'get.empiric.aging.rates' in the ehe_specification_helpers is hard-coded for sex = [msm, heterosexual_male, female]. You will need to modify this function to accomodate additional sex categories")
            raw.rates[,sex.from,]
        })
        dim.names = desired.dim.names[c('race','age','sex')]
        dim(rates.by.sex) = sapply(dim.names, length)
        dimnames(rates.by.sex) = dim.names
        #
        rv = expand.array(rates.by.sex, target.dim.names = desired.dim.names)
        dim(rv)
        rv
    })
    names(aging.rates) = names(years)
    aging.rates
}

## functions.sexual.contact.model ----
#-- SEXUAL CONTACT BY AGE --# ----
#' @title functions.sexual.contact.model
#' @description sexual contacts are charactrized via 4 components: 1)transmission probability, 2)age mixing, 3)sex mixing, and 4)race mixing
#' @references \file{inst/docs/sexual_contacts.docx}
functions.sexual.contact.model<-function(){}

## get.female.sexual.age.contact.proportions ----
#' @title get.female.sexual.age.contact.proportions
#' @description returns a list of age contact proportions for females
#' @param age.mixing.sd.mult multiplier of the standard deviation of the age mixing model (diff_ages_partners ~ Normal(mu,sd))
#' used for calibration by calling \code{do.get.age.contact.proportions.for.model}
#' @param single.year.female.age.counts number of individuals within each nominal age year for each age group
#' @param single.year.age.sexual.availability proportion of individuals within each nominal age year available engaged in sexual activity
#' @param specification.metadata specification.metadata
#' @return OUTPUT_DESCRIPTION
#' @references \file{inst/docs/sexual_contacts.docx}
get.female.sexual.age.contact.proportions <- function(location,
                                                      age.mixing.sd.mult, #multiplier of contact matrix sd
                                                      single.year.female.age.counts,#N
                                                      single.year.age.sexual.availability,#what proportions sexually active
                                                      specification.metadata)
{
    # browser()
    do.get.age.contact.proportions.for.model(specification.metadata=specification.metadata,
                                             location=location,
                                             age.mixing.sd.mult = age.mixing.sd.mult,
                                             age.model = PAIRING.INPUT.MANAGER$sex.age.models$female,
                                             age.counts = single.year.female.age.counts,
                                             availability = single.year.age.sexual.availability)
}

## get.msm.sexual.age.contact.proportions ----
#' @title get.msm.sexual.age.contact.proportions
#' @description returns a list of age contact proportions for msm
#' @inheritParams get.female.sexual.age.contact.proportions
#' @inherit get.female.sexual.age.contact.proportions return
get.msm.sexual.age.contact.proportions <- function(location,
                                                   age.mixing.sd.mult,
                                                   single.year.msm.age.counts,
                                                   single.year.age.sexual.availability,
                                                   specification.metadata)
{
    do.get.age.contact.proportions.for.model(specification.metadata=specification.metadata,
                                             location=location,
                                             age.mixing.sd.mult = age.mixing.sd.mult,
                                             age.model = PAIRING.INPUT.MANAGER$sex.age.models$msm,
                                             age.counts = single.year.msm.age.counts,
                                             availability = single.year.age.sexual.availability)
}

## get.heterosexual_male.sexual.age.contact.proportions ----
#' @title get.heterosexual_male.sexual.age.contact.proportions
#' @description returns a list of age contact proportions for het male
#' @inheritParams get.female.sexual.age.contact.proportions
#' @inherit get.female.sexual.age.contact.proportions return
get.heterosexual_male.sexual.age.contact.proportions <- function(location,
                                                                 age.mixing.sd.mult,
                                                                 single.year.heterosexual_male.age.counts,
                                                                 single.year.age.sexual.availability,
                                                                 specification.metadata)
{
    do.get.age.contact.proportions.for.model(specification.metadata=specification.metadata,
                                             location=location,
                                             age.mixing.sd.mult = age.mixing.sd.mult,
                                             age.model = PAIRING.INPUT.MANAGER$sex.age.models$heterosexual_male,
                                             age.counts = single.year.heterosexual_male.age.counts,
                                             availability = single.year.age.sexual.availability)
}


## do.get.age.contact.proportions.for.model ----
#' @title do.get.age.contact.proportions.for.model
#' @description returns a list of age contact proportions for designated group
#' @param location location
#' @param age.model specific age.model used to inform new partnership probabilities
#' @inheritParams get.female.sexual.age.contact.proportions
#' @return OUTPUT_DESCRIPTION
do.get.age.contact.proportions.for.model <- function(specification.metadata,
                                                     location,
                                                     age.mixing.sd.mult,
                                                     age.model,
                                                     age.counts,
                                                     availability)
    
{
    #-- Call the function --#
    age.cutoffs = specification.metadata$age.endpoints
    age.cutoffs[length(age.cutoffs)] = min(age.cutoffs[length(age.cutoffs)],
                                           max(as.numeric(names(age.counts))))
    
    #returns contact matrix by age
    get.age.mixing.proportions(age.delta.intercept.mean=age.model['mean.intercept'],
                               age.delta.slope.mean=age.model['mean.slope'],
                               age.delta.intercept.sd=age.model['sd.intercept'],
                               age.delta.slope.sd=age.model['sd.slope'],
                               age.cutoffs=age.cutoffs,
                               age.labels=specification.metadata$dim.names$age,
                               single.year.age.counts=age.counts[names(availability)]*availability,
                               sd.multiplier=age.mixing.sd.mult)
}

## get.female.single.year.age.counts ----
#' @title get.female.single.year.age.counts
#' @description return counts of female in a single year
#' @param location location
#' @param population.years population.years
#' @return returns the number of females in single year ages
get.female.single.year.age.counts <- function(location, population.years=DEFAULT.POPULATION.YEARS)
{
    if (location=='US')
        counties='US'
    else 
        counties = get.contained.locations(location, 'county')
    if(!is.null(CENSUS.MANAGER$ontologies$single.year.age.census)) {
        pop = CENSUS.MANAGER$pull(outcome='population', dimension.values = list(year=population.years, location=counties, sex='female'),
                                  keep.dimensions = c('age','race','sex','ethnicity'), from.ontology.names = 'census') / length(population.years)
    } else {
        pop = CENSUS.MANAGER$pull(outcome='population', dimension.values = list(year=population.years, location=counties, sex='female'),
                                  keep.dimensions = c('age','race','sex','ethnicity'), from.ontology.names = 'stratified.census') / length(population.years)
    }
    
    pop = restratify.age.counts(pop,
                                desired.age.brackets = CENSUS.AGES,
                                smooth.infinite.age.to = 101,
                                allow.extrapolation = T)
    
    array(apply(pop, 'age', sum), dim=c(age=length(CENSUS.AGES)), dimnames=list(age=CENSUS.AGES))
}

## get.male.single.year.age.counts ----
#' @title get.male.single.year.age.counts
#' @description return counts of male in a single year
#' @inheritParams get.female.single.year.age.counts
#' @inherit get.female.single.year.age.counts return
get.male.single.year.age.counts <- function(location, population.years=DEFAULT.POPULATION.YEARS)
{
    if (location=='US')
        counties='US'
    else 
        counties = get.contained.locations(location, 'county')
    if(!is.null(CENSUS.MANAGER$ontologies$single.year.age.census)) {
        pop = CENSUS.MANAGER$pull(outcome='population', dimension.values = list(year=population.years, location=counties, sex='male'),
                                  keep.dimensions = c('age','race','sex','ethnicity'), from.ontology.names = 'census') / length(population.years)
    } else {
        pop = CENSUS.MANAGER$pull(outcome='population', dimension.values = list(year=population.years, location=counties, sex='male'),
                                  keep.dimensions = c('age','race','sex','ethnicity'), from.ontology.names = 'stratified.census') / length(population.years)
    }
    pop = CENSUS.MANAGER$pull(outcome='population', dimension.values = list(year=population.years, location=counties, sex='male'),
                              keep.dimensions = c('age','race','sex','ethnicity'), from.ontology.names = 'census') / length(population.years)
    pop = restratify.age.counts(pop,
                                desired.age.brackets = CENSUS.AGES,
                                smooth.infinite.age.to = 101,
                                allow.extrapolation = T)
    
    array(apply(pop, 'age', sum), dim=c(age=length(CENSUS.AGES)), dimnames=list(age=CENSUS.AGES))
}

## get.msm.single.year.age.counts ----
#' @title get.msm.single.year.age.counts
#' @description return counts of msm in a single year
#' @inheritParams get.female.single.year.age.counts
#' @inherit get.female.single.year.age.counts return
get.msm.single.year.age.counts <- function(location, specification.metadata,
                                           population.years=DEFAULT.POPULATION.YEARS)
{
    
    rv = get.best.guess.msm.proportions(location,
                                        specification.metadata = specification.metadata,
                                        years=population.years,
                                        keep.age = T,
                                        keep.race = F,
                                        return.proportions = F,
                                        ages = CENSUS.AGES)
    ages = parse.age.strata.names(dimnames(rv)$age)$lower
    dimnames(rv)$age = as.character(ages)
    
    rv
}

## get.heterosexual_male.single.year.age.counts ----
#' @title get.heterosexual_male.single.year.age.counts
#' @description To determine the proportion of the population that falls into specific age buckets
#' @param location location
#' @param specification.metadata specification.metadata
#' @param population.years population.years
#' @return returns the number of heterosexual males in single year ages
get.heterosexual_male.single.year.age.counts <- function(location, 
                                                         specification.metadata,
                                                         population.years=DEFAULT.POPULATION.YEARS)
{
    # ghet male counts= (total male age counts) minus (msm counts)
    get.male.single.year.age.counts(location = location, population.years = population.years) -
        get.msm.single.year.age.counts(location=location, specification.metadata=specification.metadata,population.years=population.years)
}


## get.sexual.availability ----
#' @title 1-get.sexual.availability
#' @description Determines the proportion of people in each age bucket that are sexually available
#' @return 1D vector with proportion of people in each age bucket that are sexually available
#' @details The model reflects an increase in sexual activity starting from age 13, reaching 100% at
#'  ages 20 to 64, and gradually tapering off until age 85, the final age group.
get.sexual.availability <- function()
{
    rv = rep(1, length(CENSUS.AGES))
    names(rv) = CENSUS.AGES
    
    # Assume no sex under 13
    rv[as.character(0: (DEFAULT.SEXUAL.DEBUT.AGE-1))] = 0
    
    # From Abma 2017
    availability.13.19 = c('13'=.076, #from https://www.ncbi.nlm.nih.gov/pmc/articles/PMC6547075/
                           '14'=.108, #halfway between
                           '15'=.13,
                           '16'=.26,
                           '17'=.41,
                           '18'=.55,
                           '19'=.68) / .75
    rv[names(availability.13.19)] = availability.13.19
    
    #from Tessler 2008
    # https://www.ncbi.nlm.nih.gov/pmc/articles/PMC2426743/
    rv[as.character(65:74)] = mean(c(67.0/83.7,39.5/61.6))
    rv[as.character(75:as.numeric(names(rv)[length(rv)]))] = mean(c(38.5/83.7,16.7/61.6))
    
    # Return
    array(rv, dim=c(age=length(rv)), dimnames=list(age=names(rv)))
}

## get.race.population.counts ----
get.race.population.counts <- function(location,
                                       specification.metadata,
                                       years=DEFAULT.POPULATION.YEARS)
{
    if(location=='US')
        counties='US'
    else
        counties = locations::get.contained.locations(location, 'county')
    if(!is.null(CENSUS.MANAGER$ontologies$single.year.age.census)) {
        population = CENSUS.MANAGER$pull(outcome='population',
                                         dimension.values = list(location=counties, year=years),
                                         keep.dimensions = c('location','age','race','ethnicity', 'sex'),
                                         from.ontology.names = 'census')
    } else {
        population = CENSUS.MANAGER$pull(outcome='population',
                                         dimension.values = list(location=counties, year=years),
                                         keep.dimensions = c('location','age','race','ethnicity', 'sex'),
                                         from.ontology.names = 'stratified.census')
    }
    
    
    if (is.null(population))
        stop(paste0("Cannot get.race.population.counts() - no census data were available for the counties of '", location, "'"))
    
    parsed.ages = parse.age.strata.names(dimnames(population)$age)
    age.mask = parsed.ages$lower >= specification.metadata$age.lower.bounds[1] &
        parsed.ages$upper <= specification.metadata$age.upper.bounds[specification.metadata$n.ages]
    
    race.mapping = get.ontology.mapping(from.ontology = dimnames(population)[c('race','ethnicity')],
                                        to.ontology = specification.metadata$dim.names['race'])
    
    if (is.null(race.mapping))
        stop("Cannot get.race.population.counts() - don't know how to map race to the desired ontology for the specification")
    
    race.mapping$apply(population[,age.mask,,,,], to.dim.names = specification.metadata$dim.names['race'])
}

#-- SEXUAL CONRACT BY RACE --# ----
##-------------##
##-- Pairing --##
##-------------##

## get.geographically.aggregated.race.oes ----
#' @title get.geographically.aggregated.race.oes
#' @description within.county.race.oes[to,from] is how much more likely someone it is for a person of race to to have a partner of race from, relative to race from's population prevalence
#' @param location location
#' @param specification.metadata specification.metadata
#' @param within.county.race.oes observed to expected ration for mixing by age within each county
#' @param years years
#' @param as.functional.form Should return a functional form instead of values? Default: T
#' @return returns observed to expected (OES) ratio for race mixing 
get.geographically.aggregated.race.oes <- function(location,
                                                   specification.metadata,
                                                   within.county.race.oes,
                                                   years = DEFAULT.POPULATION.YEARS,
                                                   as.functional.form=T)
{
    if (!is.numeric(within.county.race.oes) || is.null(dim(within.county.race.oes)) || length(dim(within.county.race.oes))!=2)
        stop("Cannot get.geographically.aggregated.race.oes() - within.county.race.oes must be a 2-dimensional matrix")
    
    if (is.null(dimnames(within.county.race.oes)) ||
        !setequal(dimnames(within.county.race.oes)[[1]], specification.metadata$dim.names$race) ||
        !setequal(dimnames(within.county.race.oes)[[2]], specification.metadata$dim.names$race))
        stop("Cannot get.geographically.aggregated.race.oes() - within.county.race.oes must have dimnames set, and the names of both dimensions must match the specification's race categories")
    
    if(location=='US')
        counties='US'
    else
        counties = locations::get.contained.locations(location, 'county')
    if(!is.null(CENSUS.MANAGER$ontologies$single.year.age.census)) {
        population = CENSUS.MANAGER$pull(outcome='population',
                                         dimension.values = list(location=counties, year=years),
                                         keep.dimensions = c('location','age','race','ethnicity', 'sex'),
                                         from.ontology.names = 'census')
    } else {
        population = CENSUS.MANAGER$pull(outcome='population',
                                         dimension.values = list(location=counties, year=years),
                                         keep.dimensions = c('location','age','race','ethnicity', 'sex'),
                                         from.ontology.names = 'stratified.census')
    }
    
    
    if (is.null(population))
        stop(paste0("Cannot get.geographically.aggregated.race.oes() - no census data were available for the counties of '", location, "'"))
    
    parsed.ages = parse.age.strata.names(dimnames(population)$age)
    age.mask = parsed.ages$lower >= specification.metadata$age.lower.bounds[1] &
        parsed.ages$upper <= specification.metadata$age.upper.bounds[specification.metadata$n.ages]
    
    race.mapping = get.ontology.mapping(from.ontology = dimnames(population)[c('race','ethnicity')],
                                        to.ontology = specification.metadata$dim.names['race'])
    
    
    if (is.null(race.mapping))
        stop("Cannot get.geographically.aggregated.race.oes() - don't know how to map race to the desired ontology for the specification")
    
    mapped.dim.names = c(list(location=counties),
                         specification.metadata$dim.names['race'])
    mapped.population = race.mapping$apply(population[,age.mask,,,,,drop=F], to.dim.names = mapped.dim.names)
    
    #population.race.fractions = mapped.population / rowSums(mapped.population)
    
    races = specification.metadata$dim.names$race
    projected.n.partners = sapply(races, function(race.from){
        sapply(races, function(race.to){
            sum(within.county.race.oes[race.to, race.from] * mapped.population[,race.from] * mapped.population[,race.to] / rowSums(mapped.population))
        })
    })
    
    race.counts = colSums(mapped.population)
    expected.race.proportions = race.counts / sum(race.counts)
    
    projected.race.proportions = projected.n.partners / rowSums(projected.n.partners)
    
    oes = projected.race.proportions / rep(expected.race.proportions, each=length(races))
    
    dim.names = list(race.to = races,
                     race.from = races)
    dim(oes) = sapply(dim.names, length)
    dimnames(oes) = dim.names
    
    if (as.functional.form)
        create.static.functional.form(value = oes, link='log', value.is.on.transformed.scale = F)
    else
        oes
}

## sexual.oes.to.contact.proportions ----
#' @title sexual.oes.to.contact.proportions
#' @description trasforming oe values to proportions of mixing with other races (sum to 1)
#' calling code \code{oes.to.proportions}
#' @param race.sexual.oes oes
#' @param race.population.counts number of people by race
#' @return transforms observed to expected (oe) mixing ratios to proportions of contact with each race
sexual.oes.to.contact.proportions <- function(race.sexual.oes,
                                              race.population.counts)
{
    oes.to.proportions(oes = race.sexual.oes, population = race.population.counts)
}

## oes.to.proportions ----
#' @title oes.to.proportions
#' @description trasforming oe values to proportions of mixing with other groups (sum to 1)
#' @param oes oes betwen groups
#' @param population popualtion count in each group
#' @return transforms observed to expected (oe) mixing ratios to proportions of contact with each race
oes.to.proportions <- function(oes, population)
{
    raw = oes * rep(population[ dimnames(oes)[[1]] ], each=length(population))
    raw / rowSums(raw)
}

## get_prob_careseek_symptomatic_ps_functional_form ----
#-- PROB CARESEEK SYMPTOMATIC P&S --# ----
get_prob_careseek_symptomatic_ps_functional_form<-function(specification.metadata) {
    prob_careseek_symptomatic_ps_functional_form <- create.logistic.linear.functional.form(intercept = .75, #what prp of sym cases seek care? 
                                                                                           slope = 1, 
                                                                                           max = 1,
                                                                                           anchor.year = 1970, 
                                                                                           parameters.are.on.logit.scale = F)
    prob_careseek_symptomatic_ps_functional_form
}


##-- COVID --# ----
# Wraps the fully stratified Q2 2020 testing reduction array into a static
# functional form object on the logit scale, ready for use as a model parameter.
# The array from contains values in probability space (0, 1), representing the proportion of baseline
# testing retained at the Q2 2020 nadir for each [age × race × sex] stratum.

## get.max.covid.effect.sti.screening.reduction ----
# The resulting object represents the maximum COVID reduction of testing
# (the Q2 2020 nadir). It is passed into the model's time-varying testing rate parameter alongside a separate functional form
# that governs how the effect ramps in and out across the full 2020–2022 COVID period (covid on).
get.max.covid.effect.sti.screening.reduction = function(specification.metadata){
    create.static.functional.form(value = get.q2.full.stratified.covid.reduction.in.testing(specification.metadata),
                                  link = 'logit',
                                  value.is.on.transformed.scale = F #inputs are raw probabilities (not yet logit-transformed)
    )
}



#-- STI SCREENING --# ----
get_sti_screening_functional_form  <- function(specification.metadata) {
    hiv_testing_prior <- get.cached.object.for.version(name = "hiv.testing.prior",
                                                       version = specification.metadata$version)
    # specification.metadata=get.specification.metadata('shield',"C.12580")
    # HIV testing data starts in 2014, however, the anchor year that was used to fit the function was set at 2010
    expit = function(x){return(1/(1+exp(-x)))}
    val_2010= hiv_testing_prior$intercepts +log(.6)  #0.6 is the prior for ratio of syphilis to HIV testing
    
    # 15-19 screening ----
    # BRFSS covers ages 18+, so the prior for 15-19 is the 18-24 testing rate applied to all 15-19 year olds.
    # We scale it using CDC-funded HIV test counts (inputs/input_fraction_hiv_test_by_age.R):
    # 1. 62% of tests in the 15-19 group are among 18-19 year olds, who are 2 of the 5 years (40%)
    # 2. so testing per person in the whole 15-19 group is 0.40 / 0.62 = 0.65 of the 18-19 level
    #    (15-17 year olds at 0.41 of 18-19; close to the 0.64 used for 15-19 sexual activity)
    # 3. rate.testing.hiv.over.18 multiplies the 15-19 rate by 0.62 / 0.40 to compare with BRFSS 18-24,
    #    so with this scaling the model's 18-19 HIV testing lands back on the BRFSS level
    screening.15.19.based.on.18.19 <- (2/5) / SHIELD_BASE_PARAMETER_VALUES[['fraction.hiv.tests.18.19.among.15.19']]
    knot.value <- function(year) {
        p <- expit(val_2010 + hiv_testing_prior$slopes * (year - 2010))   # age x race x sex, probabilities
        p["15-19 years", , ] <- p["15-19 years", , ] * screening.15.19.based.on.18.19
        p
    }
    
    sti_screening_functional_form <- create.linear.spline.functional.form(knot.times = c("1990"=1990,"2000"=2000, "2010"=2010,"2020"=2020),
                                                                          knot.values = list(
                                                                              "1990"=knot.value(1990),
                                                                              "2000"=knot.value(2000),
                                                                              "2010"=knot.value(2010),
                                                                              "2020"=knot.value(2020)),
                                                                          link = "logit",
                                                                          knot.link="logit",
                                                                          knots.are.on.transformed.scale = F,
                                                                          min=0,
                                                                          max=0.9, #we bound the scale to 90%
                                                                          #
                                                                          after.time = 2030,  #because the last knot in 2020 is 12 years apart from 2010. This projects a similar 10 year period for the after modifier 
                                                                          after.modifier = .5, #initial value; will be overwritten by the value sampled in calibration
                                                                          overwrite.modifiers.with.alphas = TRUE, 
                                                                          modifier.link = "identity", #after.modifier is sampled on identity scale
                                                                          after.modifier.increasing.change.link = 'logit', # the after modifier is applied to changes in the logit scale logit(p2030) = logit(p2020) + m * [logit(p2020) - logit(p2010)]
                                                                          after.modifier.decreasing.change.link = 'logit', 
                                                                          modifier.min = 0,
                                                                          modifier.max = Inf 
    )
    #logit(2030)=logit(2020)+ logit(2020)/logit(2010) * after_modifier
    # after modifier is unique for everyone
    sti_screening_functional_form
    
} 

## get_syphilis_to_hiv_testing_ratio_functional_form ----
#-- STI TO HIV TESTS RATIO --# ----
get_syphilis_to_hiv_testing_ratio_functional_form <- function(specification.metadata) {
    # we use this to calculate hiv tests and fit them against BRFSS data
    syphilis_to_hiv_testing_ratio_functional_form <-  create.logistic.linear.functional.form(intercept = logit(0.6), # reported ratio of syphilis to HIV testing in MSM NHBS: PMID: 28604440
                                                                                             slope = 0.0987, # on the logit scale: (logit(0.69) − logit(0.6)) / 4 = (0.8001 − 0.4055) / 4 = 0.0987
                                                                                             anchor.year = 2010,
                                                                                             max = 1,
                                                                                             parameters.are.on.logit.scale = T)
    syphilis_to_hiv_testing_ratio_functional_form
}

## get.prp.prenatal.care.functional.form ----
#-- PRENTAL CARE BY TRIMESTER FUNCTIONAL FORM --# -----
get.prp.prenatal.care.functional.form = function(specification.metadata,trimester){
    # cashed object from input_prenatal_prior_wonder
    prenatal.care.prior = get.cached.object.for.version(name = paste0("prenatal.care.initiation.",trimester,".prior"),
                                                        version = specification.metadata$version)
    # The curve is capped: P(t) = max / (1 + exp(-(intercept + slope * (t - anchor.year))))
    # 1. With max = 0.9, at least 10% of births never start care in this trimester (for the second and
    #    third trimester: 10% of those who had not started yet).
    # 2. New priors carry $max: they were fitted on P / max in inputs/input_cache_prenatal_prior_from_wonder.R,
    #    so the intercepts and slopes are used as they are. This is exact.
    # 3. Older priors have no $max: they were fitted on P with no cap. For those the old shift is kept
    #    (intercept - log(0.9)), which is only close for small proportions. Re-save the priors to remove it.
    if (!is.null(prenatal.care.prior$max)) {
        prenatal.max        <- prenatal.care.prior$max
        prenatal.intercepts <- prenatal.care.prior$intercepts
    } else {
        warning("The cached prenatal care prior for the ", trimester, " has no 'max': using the old approximate ",
                "intercept shift. Rerun inputs/input_cache_prenatal_prior_from_wonder.R to re-save it.")
        prenatal.max        <- 0.9
        prenatal.intercepts <- prenatal.care.prior$intercepts - log(0.9)
    }
    prenatal.care.functional.form = create.logistic.linear.functional.form(intercept = prenatal.intercepts,
                                                                           slope = prenatal.care.prior$slopes,
                                                                           anchor.year = prenatal.care.prior$anchor.year,
                                                                           max = prenatal.max,
                                                                           parameters.are.on.logit.scale = T)
    prenatal.care.functional.form
}

## get.prp.prenatal.care.functional.form.first.trimester ----
get.prp.prenatal.care.functional.form.first.trimester<-function(specification.metadata){
    get.prp.prenatal.care.functional.form(specification.metadata,trimester = "first.trimester")
}

## get.prp.prenatal.care.functional.form.second.trimester.of.those.not.screened.first ----
get.prp.prenatal.care.functional.form.second.trimester.of.those.not.screened.first<-function(specification.metadata){
    get.prp.prenatal.care.functional.form(specification.metadata,trimester = "second.trimester")
}

## get.prp.prenatal.care.functional.form.third.trimester.of.those.not.screened.first.second ----
get.prp.prenatal.care.functional.form.third.trimester.of.those.not.screened.first.second<-function(specification.metadata){
    get.prp.prenatal.care.functional.form(specification.metadata,trimester = "third.trimester")
}

## get.immigration.rates.functional.form ----
#'@:Todd: need to add an option for the national model ----
#-- MIGRATION --# ----
get.immigration.rates.functional.form <- function(location, specification.metadata ){
    rates = get.immigration.rates(location=location,
                                  specification.metadata = specification.metadata) 
    
    create.natural.spline.functional.form(knot.times = c(time.1 = 2010,time.2 = 2020),
                                          knot.values = list(time.1 = rates, time.2 = rates),
                                          link = "identity",
                                          knot.link = 'log',
                                          min = 0,
                                          after.time = 2030,
                                          after.modifier = 0.1,
                                          knots.are.on.transformed.scale = F
    )
}

## get.immigration.rates ----
get.immigration.rates <- function(location, specification.metadata ){
    # this will be one top-level beta for the MSA, then we'll include alphas by strata (race and age only, not sex)? 
    # oneway stratification only for one timepoint  (2011-2015) breakdown by age, by race, by sex
    # (2016-2020) aggregate numbers 
    #because of limitations in data, only data from 2011-2015 was used 
    #annual number of immigrants
    immigration.numbers = SURVEILLANCE.MANAGER$pull(outcome = "immigration",
                                                    location = location,
                                                    year = "2011-2015") / 5 # because it's 5-year aggregate data     
    
    population = mean(SURVEILLANCE.MANAGER$pull(outcome = "population", #total population not 13+ in jheem
                                                location = location,
                                                year = as.character(c(2011:2015)))) 
    
    immigration.rates = immigration.numbers/population
    
    c(immigration.rates)
}

## get.emigration.rates.functional.form ----
get.emigration.rates.functional.form <- function(location, specification.metadata){
    
    rates = get.emigration.rates(location=location,
                                 specification.metadata = specification.metadata) 
    
    create.natural.spline.functional.form(knot.times = c(time.1 = 2010,time.2 = 2020),
                                          knot.values = list(time.1 = rates, time.2 = rates),
                                          link = "identity",
                                          knot.link = 'log',
                                          min = 0,
                                          after.time = 2030, #this adds a new knot in 2030
                                          after.modifier = 0.1,#sets the value of 2030 knot to 0.1*changes between 2010-2020
                                          knots.are.on.transformed.scale = F)
}

## get.emigration.rates ----
get.emigration.rates <- function(location, specification.metadata ){
    # this will be one top-level beta for the MSA, then we'll include alphas by strata (race and age only, not sex)? 
    emigration.numbers = SURVEILLANCE.MANAGER$pull(outcome = "emigration",
                                                   location = location,
                                                   year = "2011-2015") / 5 # because it's 5-year aggregate data 
    
    population = mean(SURVEILLANCE.MANAGER$pull(outcome = "population",
                                                location = location,
                                                year = as.character(c(2011:2015)))) 
    
    emigration.rates = emigration.numbers/population
    
    c(emigration.rates)
}  




## get.fraction.over.age ----
#'@PK: to review 
get.fraction.over.age <- function(location,
                                  specification.metadata,
                                  age,
                                  denom.age.bracket.index="", #if it has a value, we dont loop over all ages 
                                  years=DEFAULT.POPULATION.YEARS){
    counties = locations::get.contained.locations(location, 'COUNTY')
    n.per = prod(sapply(specification.metadata$dim.names[c('race','sex')], length))
    
    #should we use a single age index in the denominator or loop over all? 
    if (denom.age.bracket.index>"") nIndex=denom.age.bracket.index
    else nIndex = 1:specification.metadata$n.ages
    
    rv = t(sapply(nIndex, function(i){
        
        if (specification.metadata$age.upper.bounds[i]<=age)
            rep(0, n.per)
        else if (specification.metadata$age.lower.bounds[i]>=age)
            rep(1,n.per)
        else
        {
            ages = specification.metadata$age.lower.bounds[i]:(specification.metadata$age.upper.bounds[i]-1)
            
            if(!is.null(CENSUS.MANAGER$ontologies$single.year.age.census)) {
                pop = CENSUS.MANAGER$pull(outcome='population',
                                          dimension.values = list(location=counties,
                                                                  year=years,
                                                                  age=paste0(ages, ' years')),
                                          keep.dimensions = c('age','sex','race','ethnicity'),
                                          from.ontology.names = 'single.year.age.census')
            } else {
                pop = CENSUS.MANAGER$pull(outcome='population',
                                          dimension.values = list(location=counties,
                                                                  year=years,
                                                                  age=paste0(ages, ' years')),
                                          keep.dimensions = c('age','sex','race','ethnicity'),
                                          from.ontology.names = 'census')
            }
            
            
            # brackets run from one endpoint up to (not including) the next, so the last endpoint is the
            # group's upper bound (20 for 15-19), not its last age (19), or the oldest single age is dropped
            age.brackets = make.age.strata.names(endpoints = c(ages[1], age, specification.metadata$age.upper.bounds[i]))
            
            pop2 = map.value.ontology(pop, 
                                      target.dim.names = c(list(age=age.brackets),
                                                           specification.metadata$dim.names[c('race','sex')]))
            
            pop2[2,,] / colSums(pop2)
        }
    }))
    
    dim.names = specification.metadata$dim.names[c('age','race','sex')] 
    dim.names$age = dim.names$age[nIndex] #subset correct ages 
    dim(rv) = sapply(dim.names, length)
    dimnames(rv) = dim.names
    
    rv
}


# logit(x) = log(x/1-x) = α + βt
# x = 1 / (1 + exp(-(α + βt)))
# t <- seq(0, 10, length.out = 100)
# alpha <- -5; beta <- .5
# logit_x <- alpha + beta * t        # this is linear
# x <- 1 / (1 + exp(-logit_x))       # this is S-shaped
# par(mfrow = c(1,2))
# plot(t, logit_x, type = "l", main = "logit(x) — linear")
# plot(t, x,       type = "l", main = "x — S-shaped logistic")

## Initial population proportion of syphilis diagnosis 1970 -----
# First, we need to estimate the number of diagnoses in year 1970, as a proportion of the MODEL population = "n diag / model population size"
# Since diagnoses data is unavailable in 1970, we need to use another (later year) to approximate 1970
# We will use the first year that data is reported in each city (1993)
# Population Proportion = #diagnoses in stage X (count in 1993) / model population size (2010 census, see get_diag_seed_rate_1970)
# 1993 is the earliest year of data in most cities (not all)
# proportion of PS diagnoses that are in the primary stage in 1970:
# we estimate this as 25% based on duration of primary (4 weeks relative to PS duration of 12 months)
# because some cities (like seattle) have an exptionally low epidemic early on, we take a minimum prpProp of infectious states (PS, EARLY Latent) 
# to increase the infectious seed. that floor is set to 25th percentile value accross all to 40MSAs 
# shield_1993_rate_benchmark.R ran with Surveillance manage 10.9
# ==== Summary across 35 MSAs (per 100k) ====
#     ps.per100k el.per100k late.per100k
# min          0.50       0.55         1.25
# p10          1.07       2.34         2.02
# p25          3.93       3.87         3.84 (USED as a floor)
# median       7.26      15.09         6.27
# US          10.21      16.13        11.83
## get_initial_population_count ----
# Total model population (all ages), the same numbers as n.initial.population
# The model uses the 2010 census for every year before 2010 (see register.fixed.model.strata)
get_initial_population_count <- function(location, specification.metadata) {
    sum(get.n.initial.female.population(location, specification.metadata)) +
        sum(get.n.initial.male.population(location, specification.metadata))
}

## get_diag_seed_rate_1970 ----
# How many diagnoses should the model start with in 1970, as a fraction of the model's population?
# It is called four times, once for each stage: P&S, early latent, late latent and the unknown-duration late group.
#
# We seed by COUNT, not by rate: the model population (2010 census) is larger than the real population in 1993,
# and the model is calibrated to diagnosis counts, so the seed should match the 1993 count
# 1. use 1993 if both diagnoses and population exist
# 2. otherwise use the first later year where both exist (e.g. Orlando 2001, Denver 2000)
# 3. if no year has both, stop with an error (e.g. Baton Rouge has no diagnosis data)
# 4. real rate = diagnoses / real population that year, raised to the floor if lower (floors from shield_1993_rate_benchmark.R)
# 5. count = real rate x real population that year (= the reported count, unless the floor was used)
# 6. return count / model population
get_diag_seed_rate_1970 <- function(outcome, location, specification.metadata, floor = 0) {
    dx  <- SURVEILLANCE.MANAGER$data[[outcome]]$estimate$cdc.sti.surveillance.reports$cdc.pdf.report$year__location
    pop <- SURVEILLANCE.MANAGER$data$population$estimate$census.aggregated.population$census$year__location
    #
    if (!(location %in% colnames(dx)) || !(location %in% colnames(pop)))
        stop(paste0("No ", outcome, " or population data for ", location))
    years <- intersect(rownames(dx), rownames(pop))
    years <- years[as.numeric(years) >= 1993 & !is.na(dx[years, location]) & !is.na(pop[years, location])]
    #
    if (length(years) == 0)
        stop(paste0("No year with both ", outcome, " and population for ", location))
    if (years[1] != "1993")
        message("Seeding 1970 for ", location, " from ", years[1], " ", outcome, " (no 1993 data)")
    #
    # we don't allow the real rate to fall below a certain threshold to make sure we seed enough infections
    real.rate <- max(floor, dx[years[1], location] / pop[years[1], location])
    # once we have the rate we can calculate the total count
    count     <- real.rate * pop[years[1], location]
    count / get_initial_population_count(location, specification.metadata) #fraction of the model population DIAGNOSED in 1970 (becomes infections after x ratio.of.undiagnosed.to.diagnosed.1970 and x seed.multiplier in the specification)
}

## get_primary_diag_seed_rate_1970 ----
get_primary_diag_seed_rate_1970<-function(location, specification.metadata){
    0.25 * get_diag_seed_rate_1970("ps.syphilis.diagnoses", location, specification.metadata, floor = 3.93 /100000)
}

## get_secondary_diag_seed_rate_1970 ----
get_secondary_diag_seed_rate_1970<-function(location, specification.metadata){
    0.75 * get_diag_seed_rate_1970("ps.syphilis.diagnoses", location, specification.metadata, floor = 3.93/100000)
}

## get_el_diag_seed_rate_1970 ----
get_el_diag_seed_rate_1970<-function(location, specification.metadata){
    get_diag_seed_rate_1970("early.syphilis.diagnoses", location, specification.metadata, floor = 3.87/100000)
}

## get_lu_diag_seed_rate_1970 ----
get_lu_diag_seed_rate_1970<-function(location, specification.metadata){
    get_diag_seed_rate_1970("unknown.duration.or.late.syphilis.diagnoses", location, specification.metadata, floor = 3.84/100000)
}

## get_pop_shares_1970 ----
# Share of the TOTAL population (all ages) that is in each sex group AND aged 15+
# Used to split the 1970 seed between sex groups (see shield_specification.R):
# 1. population = 2010 census, the same source as n.initial.population
# 2. MSM = males x proportion MSM by race (the same best guess used for prp.msm.of.male)
# 3. ages 0-14 are not seeded, so they are left out of each group (but stay in the total)
get_pop_shares_1970 <- function(location, specification.metadata) {
    female <- get.n.initial.female.population(location, specification.metadata) # age x race
    male   <- get.n.initial.male.population(location, specification.metadata)   # age x race
    p.msm  <- get.best.guess.msm.proportions(location, specification.metadata,
                                             years = DEFAULT.POPULATION.YEARS,
                                             keep.race = T, keep.age = F)
    msm    <- sweep(male, 2, p.msm[dimnames(male)$race], `*`)
    total  <- sum(female) + sum(male)
    adult  <- dimnames(female)$age[-1] # drop 0-14
    #
    c(female            = sum(female[adult, ]) / total,
      heterosexual_male = sum((male - msm)[adult, ]) / total,
      msm               = sum(msm[adult, ]) / total)
}
get_pop_share_female_1970 <- function(location, specification.metadata) {
    get_pop_shares_1970(location, specification.metadata)[['female']]
}
get_pop_share_het_male_1970 <- function(location, specification.metadata) {
    get_pop_shares_1970(location, specification.metadata)[['heterosexual_male']]
}
get_pop_share_msm_1970 <- function(location, specification.metadata) {
    get_pop_shares_1970(location, specification.metadata)[['msm']]
}
