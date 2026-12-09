# In the census manager: 
# anywhere that we have a county level data, we should have a national level data with the same stratification and ontology names 
# anywhere that we have a MSA level data, we should have a national level data with the same stratification and ontology names
# we can have more national level estimates if we can pull them directly 
# in the surveillance manager, we only need to have MSA level and national level data
# we should bound agegroups at 85+
# source("applications/SHIELD/inputs/input_future_change_ten_year_ratio_likelihood_penalty.R")


# compound.symmetry: every pair of years is equally related (0.5), whether 1 year apart or 25	years
# good for:  constant bias that never changes
# autoregressive1: nearby years are similar and the link fades with distance (0.5, then 0.25, 0.125,,,,) 
# good for:  reporting practices that drift slowly over time


#estiamting cv for ps diagnosis from 2 available sources:
source("applications/SHIELD/R/shield_calculating_error_terms_for_likelihoods.R") #calculates PS_CV

diagnosis_cv=PS_CV #we will use this error variance for all diagnosis categories

## SHIELD.DUMMY.PARTITIONING.FUNCTION ----
SHIELD.DUMMY.PARTITIONING.FUNCTION <- function(arr, version = 'shield', location) {
    # Intentionally do nothing:
    return(arr)
}
# Bias between MSA and state proportions tested for HIV (BRFSS), used by the proportion tested likelihood below.
# Made by inputs/input_cache_proportion_hiv_tested_bias.R: CBSAs vs states, stratified by age and sex only.
# Race is left out on purpose: race-specific BRFSS proportions at MSA level rest on small samples, and adding
# race almost triples the bias SD (0.150 vs 0.055); see that script for the comparison.
proportion.tested.bias.estimates = get.cached.object.for.version(name = "proportion.tested.bias.estimates",
                                                                 version = 'shield')
# Made by inputs/p_bias_prop_male_diag.R
prop_male_diag_among_msm_bias_estimates = get.cached.object.for.version(name = "prop_male_diag_among_msm_bias_estimates",
                                                                        version = 'shield')

## SHIELD.PARTITIONING.FUNCTION ----
SHIELD.PARTITIONING.FUNCTION <- function(arr, version, location)
{
    # We only do anything if:
    #  (a) there is a "sex" dimension,
    #  (b) both "msm" and "heterosexual_male" are present as sex levels, and
    #  (c) the two male slices are IDENTICAL everywhere (i.e., they are a duplicated slab).
    # This matches the EHE pattern: only redistribute when the two male strata are copies.
    if ("sex" %in% names(dim(arr)) &&
        all(c("msm","heterosexual_male") %in% dimnames(arr)$sex) &&
        all(array.access(arr, sex = "msm") == array.access(arr, sex = "heterosexual_male")))
    {
        # ---- Pull metadata needed by the helper that returns MSM proportions ----
        # specification.metadata informs how to shape (age/race) the MSM proportion array.
        specification.metadata <- get.specification.metadata(version = version, location = location)
        
        # ---- Get best-guess MSM proportions for this location ----
        # keep.age/keep.race tell the helper to return proportions stratified to match 'arr'
        # (only if those dimensions exist). 'ages' pins the age ordering to arr's dimnames.
        # The result 'proportion.msm' is typically an array over year/age/race (subset thereof).
        proportion.msm <- get.best.guess.msm.proportions(
            location,
            specification.metadata = specification.metadata,
            keep.age  = any(names(dim(arr)) == "age"),
            keep.race = any(names(dim(arr)) == "race"),
            ages      = dimnames(arr)$age
        )
        
        # ---- Build a partition array over sex = {msm, heterosexual_male} ----
        # Concatenate p(MSM) and 1 - p(MSM), then give it the same non-sex dimnames as
        # 'proportion.msm', plus a two-level 'sex' dimension ordered c("msm","heterosexual_male").
        sex.partition.arr <- c(as.numeric(proportion.msm), 1 - as.numeric(proportion.msm))
        sex.partition.dimnames <- c(dimnames(proportion.msm), list(sex = c("msm", "heterosexual_male")))
        dim(sex.partition.arr)    <- sapply(sex.partition.dimnames, length)
        dimnames(sex.partition.arr) <- sex.partition.dimnames
        
        # ---- Select the portion of 'arr' that aligns with the partition dims ----
        # This pulls the slab of 'arr' whose dimensions match sex.partition.dimnames.
        sex.modified <- array.access(arr, sex.partition.dimnames)
        
        # ---- Apply the partition to split the duplicated male mass ----
        # expand.array broadcasts the partition over any remaining dims in sex.modified.
        # Multiplying implements: new(msm) = total_male * p_msm; new(hetero) = total_male * (1 - p_msm).
        sex.modified <- sex.modified * expand.array(sex.partition.arr, dimnames(sex.modified))
        
        # ---- Write the modified slab back into the original array ----
        array.access(arr, dimnames(sex.modified)) <- sex.modified
    }
    
    # Return the (possibly) modified array. If the condition above didn't hold,
    # we return 'arr' unchanged (again, matching EHE behavior).
    arr
}

## population.error.sd.shield ----
#** POPULATION SIZES ** ---- 
#'# Error variance for population data <From EHE model>
# deaths.age.sex.race.oneway.likelihood.instructions and fertility.age.race.only.twoway.likelihood.instructions both reuse it as-is for their error.variance.term
population.error.sd.shield = function(data, details=attr(data, 'details'), version, location)
{
    melted.data = reshape2::melt(data)
    years.since.preceding.census = melted.data$year %% 10
    years.from.nearest.census = pmin(years.since.preceding.census, -melted.data$year %% 10)
    # Set up error terms
    inherent.census.cv = 0.015
    
    stratified.dimension.candidates = c('age','race','sex')
    n.stratified.dimensions = length(intersect(names(dim(data)), stratified.dimension.candidates))
    
    if (n.stratified.dimensions<=1)
        max.post.censal.cv = 0.1561269 #from calculating_error_terms_for_ehe_likelihoods.R
    else
        max.post.censal.cv = 0.1939618
    
    max.post.censal.var = inherent.census.cv^2 + max.post.censal.cv^2
    
    post.censal.cv = exp(log(inherent.census.cv) + years.since.preceding.census * (0.5*log(max.post.censal.var) - log(inherent.census.cv)) / 9)
    WEIGHT.TO.INTERCENSAL.VS.POSTCENSAL = 4
    intercensal.cv = exp(log(inherent.census.cv) + years.from.nearest.census * (0.5*log(max.post.censal.var / WEIGHT.TO.INTERCENSAL.VS.POSTCENSAL) - log(inherent.census.cv)) / 9)
    
    # this is a hack now - need to talk to Zoe about how she will formulate the details field
    # I just know that totals are intercensal at this time
    is.intercensal = grepl('intercensal', details, ignore.case = TRUE) | n.stratified.dimensions==0
    cv = post.censal.cv
    cv[is.intercensal] = intercensal.cv
    
    data * cv
}
population.age.sex.race.twoway.likelihood.instructions = 
    create.basic.likelihood.instructions(outcome.for.sim = "population",
                                         outcome.for.data = "population", 
                                         na.rm =T,
                                         dimensions = c("age","sex","race"),
                                         levels.of.stratification = c(0,1,2), # 0 = totals, 1 = 1-way stratification (e.g., age), 2 = 2-way stratification (e.g., age race)
                                         from.year = 2010, # the year calibration starts (population size and demographics are fix to 2007)
                                         
                                         # ERROR VARIANCE: describes how precise the estimates are; # e.g., estimates can be off by X% each year
                                         error.variance.type = 'function.sd',
                                         error.variance.term = population.error.sd.shield, 
                                         
                                         #CORRELATION STRUCTURE: if census data is off in one year, how much is it off the next year or different strata?
                                         observation.correlation.form = 'autoregressive.1', # errors in consecutive time periods are more strongly correlated, but this correlation weakens over time
                                         #
                                         correlation.different.strata = 0, # default is 0.1. We added this to address an issue with calibration where racial data didnt comply well
                                         equalize.weight.by.year = F # if set to true: it'll down-weight years with more data points
                                         # to balance with those years where we have fewer data points
    )

#** DEATHS **  ----
# we have three-way and one-way but not two-way it appears 
deaths.age.sex.race.oneway.likelihood.instructions =
    create.basic.likelihood.instructions(outcome.for.sim = "deaths",
                                         outcome.for.data = "deaths",
                                         dimensions = c("age", "race", "sex"),
                                         levels.of.stratification = c(0, 1), #'@Andrew: I'm removing the three-way data which requires a lot of computation and I don't think it's adding much
                                         from.year = 2010, 
                                         error.variance.type = 'function.sd',
                                         error.variance.term = population.error.sd.shield, 
                                         observation.correlation.form = 'autoregressive.1', # errors in consecutive time periods are more strongly correlated, but this correlation weakens over time
                                         na.rm =T,
                                         equalize.weight.by.year = T
    )

#** FERTILITY RATE **  ----
# For county; MSA; national data available by age & race (2007-2023)
fertility.age.race.only.twoway.likelihood.instructions =
    create.basic.likelihood.instructions(outcome.for.sim = "fertility.rate",
                                         outcome.for.data = "fertility.rate",  
                                         dimensions = c("age","race"),
                                         levels.of.stratification = c(2), # only have age-race stratified 
                                         from.year = 2007,  #data available from 2007-2023
                                         error.variance.type = 'function.sd',
                                         error.variance.term = population.error.sd.shield,
                                         correlation.different.strata = 0, # to stay consistent with population likelihood
                                         observation.correlation.form = 'compound.symmetry',
                                         na.rm =T
    )

#** MIGRATION **  ----
#* data is available for 6 overlapping 5-year period (2011-2015, 2012-2016, ....)
#* one way stratifiation (by age, by race, by sex) is only available for 2011-2015
immigration.age.sex.race.oneway.likelihood.instructions = 
    create.basic.likelihood.instructions(outcome.for.sim = "immigration",
                                         outcome.for.data = "immigration", 
                                         dimensions = c('age','race','sex'),
                                         levels.of.stratification = c(0,1),
                                         from.year = 2011, 
                                         to.year=2020,
                                         error.variance.type = 'cv',
                                         error.variance.term = 0.13, # using MOEs from data - see migration_MOE_summary                                         #
                                         observation.correlation.form = 'compound.symmetry',
                                         equalize.weight.by.year = T,  #To apply weight evenly over time
                                         na.rm =T
    )

emigration.age.sex.race.oneway.likelihood.instructions = 
    create.basic.likelihood.instructions( outcome.for.sim = "emigration",
                                          outcome.for.data = "emigration", 
                                          dimensions = c("age","race", "sex"),
                                          levels.of.stratification = c(0,1),
                                          from.year = 2011, 
                                          to.year=2020,
                                          error.variance.type = 'cv',
                                          error.variance.term = 0.13, # using MOEs from data - see migration_MOE_summary 
                                          observation.correlation.form = 'compound.symmetry',
                                          equalize.weight.by.year = T,  #To apply weight evenly over time 
                                          na.rm =T
    )

#** SYPHILIS DIAGNOSIS ** ----
## Total DIAGNOSIS ----
##---- Historical Penalty ----
# the model starts in 170 but we don't have any local data from 1970 to 1990
# to inform the general range of diagnosis data in this period, we approximate the general trend in diagnosis at the national level and apply it to local projections
# this helps us avoid models that project very large or very small number of new diagnosis between 1970-1990 before calibration begins
# >> using national level data on total diagnosis, we estimated the min and max value of the ratio between annual diagnosis relative to the peak in 1990
# for each year between 1970-1990 in the model, we calculate a similar ratio and bound the values to fall within this min/max threshold (to align with national trend)
# if the values fall below min, we penalize the likelihood by a normal density on log(ratio), centered at log(min)
# if they fall between min and max, they likelihood is 1
# if the value falls over max, we penalize it by a normal density on log(ratio), centered at log(max)

NATIONAL_TOTAL_DIAGNOSIS_DATA <- tryCatch(
    {SURVEILLANCE.MANAGER$data$total.syphilis.diagnoses$estimate$cdc.sti.surveillance.reports$cdc.pdf.report$year__location[as.character(1970:1993), "US"]},
    error = function(e) {"National data used for historical diagnosis likelihood instructions not found"})
NATIONAL_TOTAL_DIAGNOSIS_RATIO <- NATIONAL_TOTAL_DIAGNOSIS_DATA / NATIONAL_TOTAL_DIAGNOSIS_DATA["1990"]

historical.diagnosis.likelihood.instructions <-
    create.custom.likelihood.instructions(
        name = "historical.diagnosis.likelihood",
        compute.function = function(sim, data, weights, log = T) {
            vals  <- sim$optimized.get(data$get.instr) #get simulated values
            years <- data$years #get years
            # ratio of total diagnosis from 1970-1989 to diagnosis in 1990:
            idx1990  <- which(years == 1990)
            peak_1990 <- vals[idx1990]
            ratio <- vals[1:(idx1990-1)]/peak_1990
            #
            # unpack two national thresholds:
            min_r   <-  data$min.ratio
            max_r   <-  data$max.ratio  
            # Find sd directly here as sd(log(ratio)) and delete input file
            σ_low   <- data$sdlog      # tune: how sharply to punish below 1/2 1990 val
            σ_high  <- data$sdlog      # tune: how sharply to punish too-spiky
            #
            # piecewise penalty
            logp_annual = 0 #by default
            # browser()
            total.logp = lapply(ratio, function(r){
                # penalty = normal density of log(ratio), centered at log(threshold)
                # 1. we subtract the density at the threshold, so the penalty is 0 at the threshold and only gets more negative further away
                # 2. we don't use dlnorm here: dlnorm = dnorm(log(r)) * 1/r, and the 1/r term rewarded ratios far below min
                # if fall below min threshold: penalize by distance below min_r
                if (r  < min_r) {
                    sd_low <- σ_low/sqrt(weights)
                    logp_annual  <- dnorm(log(r),     mean = log(min_r), sd = sd_low, log = TRUE) -
                        dnorm(log(min_r), mean = log(min_r), sd = sd_low, log = TRUE)
                }
                # if fall over max threshold: penalize by distance above max_r
                if (r > max_r) {
                    sd_high <- σ_high/sqrt(weights)
                    logp_annual   <- dnorm(log(r),     mean = log(max_r), sd = sd_high, log = TRUE) -
                        dnorm(log(max_r), mean = log(max_r), sd = sd_high, log = TRUE)
                }
                # Return with added log(1/r) to make it continuous and lognormal
                logp_annual + log(1/r)
            })
            #
            total.logp = sum(unlist(total.logp))
            if (log) total.logp else exp(total.logp)
        },
        get.data.function = function(version, location) {
            sim.meta <- get.simulation.metadata(version = version, location = location)
            #
            # instruction to fetch your outcome over time
            get.instr <- sim.meta$prepare.optimized.get.instructions(
                outcome             = "diagnosis.total",
                dimension.values          = list(year = seq(1970, 1990)),
                keep.dimensions           = "year",
                drop.single.sim.dimension = TRUE
            )
            #
            # supply the historical vectors and computed params
            list(
                get.instr       = get.instr,
                years           = 1970:1990,
                max.ratio       = max(NATIONAL_TOTAL_DIAGNOSIS_RATIO, na.rm=T),
                min.ratio       = min(NATIONAL_TOTAL_DIAGNOSIS_RATIO, na.rm=T),
                sdlog           = sd(log(NATIONAL_TOTAL_DIAGNOSIS_RATIO), na.rm=T)
            )
        },
        weights = 1
    )

#** PROPORTION MSM ** ----
#** PROPORTION MSM (among males; Emory county-level estimates, unstratified) ** ----
# Sim outcome 'proportion.msm' = population.msm / population.male (denominator: population.male)
proportion.msm.unstratified.likelihood.instructions =
    create.basic.likelihood.instructions(outcome.for.sim  = "proportion.msm",
                                         outcome.for.data = "proportion.msm",
                                         from.year = 2010,
                                         error.variance.type = 'sd',
                                         error.variance.term = 0.02,
                                         observation.correlation.form = 'compound.symmetry',
                                         equalize.weight.by.year = T,
                                         na.rm = T
    )
## Custom likelihood (TEMPLATE - fill in) ----
prop.msm.likelihood.instructions <-
    create.custom.likelihood.instructions(
        name = "prop.msm.likelihood",
        compute.function = function(sim, data, weights, log = T) {
            vals <- sim$optimized.get(data$get.instr) # simulated values
            # browser()
            # vals: year x race (proportion MSM)
            # Build residual matrix: year x race, on the log-ratio scale
            resid <- t(sapply(data$years, function(y) {
                sim.p      <- vals[y, ]
                sim.ratios <- sim.p[names(sim.p) != data$reference.race] / sim.p[data$reference.race]
                obs.ratios <- data$data.ratios[[y]]
                log(sim.ratios[names(obs.ratios)]) - log(obs.ratios)
            }))
            if (length(data$years) == 1) resid <- matrix(resid, nrow = 1)

            # Multivariate normal across years, independently per race, with
            # compound-symmetry covariance: Sigma = s2 * ((1 - rho) * I + rho * J)
            n     <- nrow(resid)
            rho   <- data$rho
            s2    <- data$sdlog^2 / weights
            sigma <- s2 * ((1 - rho) * diag(n) + rho * matrix(1, n, n))

            # Assumes black vs. other ratio is independent of hispanic vs. other ratio?
            total.logp <- sum(apply(resid, 2, function(e) {
                mvtnorm::dmvnorm(x = e, mean = rep(0, n), sigma = sigma, log = TRUE)
            }))

            if (log) total.logp else exp(total.logp)
        },
        # Runs ONCE when the likelihood is instantiated (version x location);
        # the returned list is handed to compute.function as `data` on every call.
        get.data.function = function(version, location) {
            sim.meta  <- get.simulation.metadata(version = version, location = location)
            spec.meta <- get.specification.metadata(version = version, location = location)

            years          <- 2014:2024 # TODO
            reference.race <- 'other'

            # browser()
            # Data-side race risk ratios, one entry per year; years that fail / are NA are skipped
            data.ratios <- lapply(years, function(y) {
                tryCatch(
                    get.msm.race.risk.ratios(location = location,
                                             specification.metadata = spec.meta,
                                             census.years = y,
                                             brfss.years = y,
                                             keep.age = F,
                                             na.if.no.brfss = T,
                                             reference.race = reference.race), # TODO: check args
                    error = function(e) NULL)
            })
            names(data.ratios) <- as.character(years)
            data.ratios <- Filter(function(r) !is.null(r) && !any(is.na(r)), data.ratios)

            get.instr <- sim.meta$prepare.optimized.get.instructions(
                outcome                   = "proportion.msm", # TODO
                dimension.values          = list(year = as.numeric(names(data.ratios))),
                keep.dimensions           = c("year", "race"),
                drop.single.sim.dimension = TRUE
            )

            list(
                get.instr      = get.instr,
                years          = names(data.ratios),
                data.ratios    = data.ratios, # named list: year -> ratio vector (non-reference races)
                reference.race = reference.race,
                sdlog          = log(1.5), # TODO: 1 SD = off by a factor of 1.5
                rho            = 0.8       # TODO: correlation of log-ratio errors across years (must be < 1)
            )
        },
        weights = 1
    )

##---- unstratified ----
total.diagnosis.unstratified.likelihood.instructions =
    create.basic.likelihood.instructions(outcome.for.sim = "diagnosis.total",
                                         outcome.for.data = "total.syphilis.diagnoses",  
                                         levels.of.stratification = c(0),
                                         from.year = 1970, #from cdc.pdf.report
                                         to.year = 2021,
                                         error.variance.type = c('cv', 'sd'),
                                         error.variance.term = list(diagnosis_cv, 10),  #see inputs folder file input_diag_cv_estimates
                                         # total variance = (cv=sigma/mu * observed_n)^2 + sd^2 : this ensures when mu is super small, our variance stays up (at least to sd^2)
                                         #keep us from over penalizing years with small mu (early years)
                                         #
                                         observation.correlation.form = 'autoregressive.1', #long timeframe
                                         equalize.weight.by.year = T
    )

##---- oneway stratified Stage1 ---- 
total.diagnosis.age.sex.race.only.oneway.likelihood.instructions =
    create.basic.likelihood.instructions(outcome.for.sim = "diagnosis.total",
                                         outcome.for.data = "total.syphilis.diagnoses",  
                                         levels.of.stratification = c(1),
                                         dimensions = c("sex","race","age"),
                                         from.year = 1970,
                                         to.year = 2021,
                                         #
                                         error.variance.type = 'cv',
                                         error.variance.term = diagnosis_cv,
                                         correlation.different.strata = 0, #after adding age-specific targets in stage2, the model didnt fit to overall targets as well as before. 
                                         #
                                         observation.correlation.form = 'autoregressive.1', # long timeframe (1993+): errors in nearby years are more alike than in distant years
                                         #
                                         equalize.weight.by.year = F,
                                         minimum.error.sd = 1 
    )
##---- twoway stratified Stage2  ---- 
total.diagnosis.age.sex.race.only.oneway.twoway.likelihood.instructions =
    create.basic.likelihood.instructions(outcome.for.sim = "diagnosis.total",
                                         outcome.for.data = "total.syphilis.diagnoses",  
                                         levels.of.stratification = c(1,2),
                                         dimensions = c("sex","race","age"),
                                         from.year = 1970,
                                         to.year = 2021,
                                         #
                                         error.variance.type = 'cv',
                                         error.variance.term = diagnosis_cv,
                                         correlation.different.strata = 0, #after adding age-specific targets in stage2, the model didnt fit to overall targets as well as before. 
                                         #
                                         observation.correlation.form = 'autoregressive.1', # long timeframe (1993+): errors in nearby years are more alike than in distant years
                                         #
                                         equalize.weight.by.year = F,
                                         minimum.error.sd = 1 
    )

## PS DIAGNOSIS ----
##---- unstratified stage0 ----
ps.diagnosis.unstratified.likelihood.instructions =
    create.basic.likelihood.instructions(outcome.for.sim = "diagnosis.ps", 
                                         outcome.for.data = "ps.syphilis.diagnoses",  
                                         levels.of.stratification = c(0), 
                                         from.year = 1970,
                                         to.year = 2021,
                                         #
                                         error.variance.type = c('cv', 'sd'),
                                         error.variance.term = list(diagnosis_cv, 10),  
                                         observation.correlation.form = 'autoregressive.1',
                                         #
                                         equalize.weight.by.year = T 
                                         # minimum.error.sd = 1 #redundant because we have sd in variance structure 
    )

##---- oneway stratified Stage1 ----
ps.diagnosis.age.sex.race.only.oneway.likelihood.instructions =
    create.basic.likelihood.instructions(outcome.for.sim = "diagnosis.ps", 
                                         outcome.for.data = "ps.syphilis.diagnoses",  
                                         dimensions = c("sex","race","age"),
                                         levels.of.stratification = c(1),
                                         from.year = 1970,
                                         to.year = 2021,
                                         #
                                         error.variance.type = c('cv'),
                                         error.variance.term = list(diagnosis_cv),
                                         correlation.different.strata = 0,#after adding age-specific targets in stage2, the model didnt fit to overall targets as well as before.
                                         #
                                         observation.correlation.form = 'autoregressive.1', # long timeframe (1993+): errors in nearby years are more alike than in distant years
                                         #
                                         equalize.weight.by.year = F,
                                         minimum.error.sd = 1
    )
##---- twoway stratified Stage2 ----
ps.diagnosis.age.sex.race.only.oneway.twoway.likelihood.instructions =
    create.basic.likelihood.instructions(outcome.for.sim = "diagnosis.ps", 
                                         outcome.for.data = "ps.syphilis.diagnoses",  
                                         dimensions = c("sex","race","age"),
                                         levels.of.stratification = c(1,2),
                                         from.year = 1970,
                                         to.year = 2021,
                                         #
                                         error.variance.type = c('cv'),
                                         error.variance.term = list(diagnosis_cv),
                                         correlation.different.strata = 0,#after adding age-specific targets in stage2, the model didnt fit to overall targets as well as before.
                                         #
                                         observation.correlation.form = 'autoregressive.1', # long timeframe (1993+): errors in nearby years are more alike than in distant years
                                         #
                                         equalize.weight.by.year = F,
                                         minimum.error.sd = 1
    )

##---- Future Penalty for ps.diagnosis growth ----
# We estimated the 10-year ratio of ps.diagnosis across all MSAs. The log of this ratio was well approximated by a lognormal distribution. 
# We used the mean and standard deviation of log(x) to characterize this distribution. The observed values ranged from 0.3 to 9.4, 
# so we assumed an upper threshold corresponding to a 10-fold increase. Simulations producing values outside this range were penalized accordingly.
# To avoid redundant calculations, this ratio computed only once by comparing simulations in 2030 to 2020 and penalizing sims that fall outside of the 10X increase
penalty.ps.diag.growth.likelihood.instructions =
    create.custom.likelihood.instructions(
        name = "future.penalty.ps.diag.growth.likelihood",
        compute.function = function(sim, data, weights, log = T) {
            get.instr = data$get.instr
            start_year = data$start_year #2020
            end_year = data$end_year #2030
            meanlog = data$meanlog #0.938
            sdlog = data$sdlog #0.587
            penalty_cutoff = data$penalty_cutoff #10-fold
            
            vals <- sim$optimized.get(get.instr)
            
            sex_vals <- apply(vals, c("year", "sex"), sum)
            race_vals <- apply(vals, c("year", "race"), sum)
            total_vals <- apply(vals, c("year"), sum)
            
            # 10-year ratio
            ratio <- c(
                total_vals[as.character(end_year)] / (total_vals[as.character(start_year)] + 1),
                race_vals[as.character(end_year),] / (race_vals[as.character(start_year),] + 1),
                sex_vals[as.character(end_year),] / (sex_vals[as.character(start_year),] + 1)
            )
            
            # If we considered correlation... but I don't think there's an easily available lognormal form of mvtnorm::dmvnorm
            # correlation_different_strata <- 0.5
            # 
            # sigma <- matrix(correlation_different_strata * sdlog^2,
            #                 nrow=length(ratio), ncol=length(ratio))
            # diag(sigma) <- sdlog^2
            
            # I guess we're assuming zero correlation between ratios of different strata.
            # So the total likelihood just becomes the sum of each individual log likelihood
            lik <- sum(dlnorm(pmax(ratio, penalty_cutoff),
                              meanlog = meanlog,
                              sdlog = sdlog/sqrt(weights),
                              log=T))
            
            if (log) lik else exp(lik)
        },
        get.data.function = function(version, location) {
            sim.meta <- get.simulation.metadata(version = version, location = location)
            
            start_year  <- 2019L #last full year before covid
            end_year    <- 2029L #10-year window, matching the 10-year reference ratios
            
            get.instr <- sim.meta$prepare.optimized.get.instructions(
                outcome                   = "diagnosis.ps",
                dimension.values          = list(year = c(start_year, end_year),
                                                 race=c('black','hispanic','other'),
                                                 sex= c('heterosexual_male', 'msm', 'female')),
                keep.dimensions           = c("year","sex","race"),
                drop.single.sim.dimension = TRUE
            )
            
            list(
                get.instr   = get.instr,
                start_year  = start_year,
                end_year    = end_year,
                meanlog     = 0.938, # from input_future_change_ten_year_ratio_likelihood
                sdlog       = 0.588,
                penalty_cutoff=10 # penalizing sims falling outside of 10X increase
            )
        },
        weights = 1
    )



##---- (NEW) Nested proportion likelihood: proportion of male ps.diagnosis among MSM ----
proportion.male.diagnosis.among.msm.nested.likelihood.instructions <-
    create.nested.proportion.likelihood.instructions(outcome.for.data = "prop.male.ps.diag.among.msm",
                                                     outcome.for.sim = "prop.male.ps.diag.among.msm",
                                                     denominator.outcome.for.data = "denominator.for.prop.male.ps.diag.among.msm",
                                                     outcome.for.n.multipliers = "ps.syphilis.diagnoses", # Have to set this to something with county-level data.
                                                     #
                                                     from.year = 2000,
                                                     to.year = 2021,
                                                     location.types = c('STATE','CBSA'),
                                                     minimum.geographic.resolution.type = "COUNTY",
                                                     levels.of.stratification = 0,
                                                     #
                                                     p.bias.inside.location = 0,
                                                     p.bias.outside.location = prop_male_diag_among_msm_bias_estimates$out.mean, # from SHIELD/inputs/
                                                     p.bias.sd.inside.location = 0.05, #'@PK: I need to find a couple of locations (NY, CA?) that report the MSM number and derive these estimates
                                                     p.bias.sd.outside.location = prop_male_diag_among_msm_bias_estimates$out.sd,
                                                     #
                                                     within.location.p.error.correlation = 0.5, #Default: correlation from one year to other in the bias in the city and outside the city
                                                     within.location.n.error.correlation = 0.5, #Default: ratio of tests outside MSA to those inside MSA (for MSA we usually dont have fully stratified numbers)
                                                     #
                                                     observation.correlation.form = 'compound.symmetry',
                                                     p.error.variance.term = 0.1, # From sqrt(2 * 0.07^2), where we assume numerator and denominator errors are independent (they're not) and 7% cv each
                                                     p.error.variance.type = "cv",
                                                     minimum.error.sd = 0.01, # to fix two Houston points where variance data says 0
                                                     #
                                                     partitioning.function = SHIELD.DUMMY.PARTITIONING.FUNCTION, # It won't need to use this
                                                     #
                                                     equalize.weight.by.year = T
    )
##---- PS Diagnosis Rate Among MSM (per population MSM)----
ps.diag.rate.among.msm.nested.likelihood.instructions <-
    create.nested.proportion.likelihood.instructions(
        outcome.for.data = "ps.diag.rate.among.msm",
        outcome.for.sim = "ps.diag.rate.among.msm", # need to make
        denominator.outcome.for.data = "estimated.count.msm",
        outcome.for.n.multipliers = "population",
        location.types = c("STATE", "CBSA"),
        minimum.geographic.resolution.type = "COUNTY",
        levels.of.stratification = 0,
        p.bias.inside.location = 0,
        p.bias.outside.location = 0,
        p.bias.sd.inside.location = 0.05,
        p.bias.sd.outside.location = 0.05,
        
        within.location.p.error.correlation = 0.5, #Default: correlation from one year to other in the bias in the city and outside the city
        within.location.n.error.correlation = 0.5, #Default: ratio of tests outside MSA to those inside MSA (for MSA we usually dont have fully stratified numbers)
        #
        observation.correlation.form = 'compound.symmetry',
        p.error.variance.term = 0.1, #10% of the mean value
        p.error.variance.type = "cv",
        minimum.error.sd = 0.00001, 
        #
        partitioning.function = SHIELD.DUMMY.PARTITIONING.FUNCTION, # It won't need to use this
        #
        equalize.weight.by.year = T
    )

## EARLY Diagnosis ----
##---- unstratified to 2021 ----
# we have modeled the misclassification of EL/LL diagnosis in the model and here we only fit to reported (biased) data
early.diagnosis.unstratified.likelihood.instructions =
    create.basic.likelihood.instructions(outcome.for.sim = "diagnosis.el.misclassified",
                                         outcome.for.data = "early.syphilis.diagnoses", 
                                         levels.of.stratification = c(0),
                                         from.year = 1970,
                                         to.year = 2021,
                                         #
                                         error.variance.type = c('cv', 'sd'),
                                         error.variance.term = list(diagnosis_cv, 10),  
                                         #
                                         observation.correlation.form = 'autoregressive.1',
                                         #  
                                         equalize.weight.by.year = T 
                                         # minimum.error.sd = 1 #redundant because we have sd in variance structure
    )

##---- oneway stratified Stage1 ----
early.diagnosis.age.sex.race.only.oneway.likelihood.instructions =
    create.basic.likelihood.instructions(outcome.for.sim = "diagnosis.el.misclassified",
                                         outcome.for.data = "early.syphilis.diagnoses", 
                                         dimensions = c("sex","race","age"),
                                         levels.of.stratification = c(1),
                                         from.year = 1970,
                                         to.year = 2021,
                                         #
                                         error.variance.type = 'cv',
                                         error.variance.term = diagnosis_cv,
                                         correlation.different.strata = 0,#after adding age-specific targets in stage2, the model didnt fit to overall targets as well as before.
                                         #
                                         observation.correlation.form = 'autoregressive.1', # long timeframe (1993+): errors in nearby years are more alike than in distant years
                                         #
                                         equalize.weight.by.year = F,
                                         minimum.error.sd = 1
    )
##---- twoway stratified Stage2 ----
early.diagnosis.age.sex.race.only.oneway.twoway.likelihood.instructions =
    create.basic.likelihood.instructions(outcome.for.sim = "diagnosis.el.misclassified",
                                         outcome.for.data = "early.syphilis.diagnoses", 
                                         dimensions = c("sex","race","age"),
                                         levels.of.stratification = c(1,2),
                                         from.year = 1970,
                                         to.year = 2021,
                                         #
                                         error.variance.type = 'cv',
                                         error.variance.term = diagnosis_cv,
                                         correlation.different.strata = 0,#after adding age-specific targets in stage2, the model didnt fit to overall targets as well as before.
                                         #
                                         observation.correlation.form = 'autoregressive.1', # long timeframe (1993+): errors in nearby years are more alike than in distant years
                                         #
                                         equalize.weight.by.year = F,
                                         minimum.error.sd = 1
    )

## Late/Unknown Diagnosis---- 
##---- unstratified ----
late.diagnosis.unstratified.likelihood.instructions =
    create.basic.likelihood.instructions(outcome.for.sim = "diagnosis.late.misclassified", #late latent misclassified + tertiary+cns
                                         outcome.for.data = "unknown.duration.or.late.syphilis.diagnoses", 
                                         levels.of.stratification = c(0),
                                         from.year = 1970,
                                         to.year = 2021,
                                         #
                                         error.variance.type = c('cv', 'sd'),
                                         error.variance.term = list(diagnosis_cv, 10),  
                                         #
                                         observation.correlation.form = 'autoregressive.1',
                                         #
                                         equalize.weight.by.year = T 
                                         # minimum.error.sd = 1#redundant because we have sd in variance structure
    )
##---- oneway stratified Stage1 ----
late.diagnosis.age.sex.race.only.oneway.likelihood.instructions =
    create.basic.likelihood.instructions(outcome.for.sim = "diagnosis.late.misclassified", #late latent misclassified + tertiary+cns
                                         outcome.for.data = "unknown.duration.or.late.syphilis.diagnoses", 
                                         dimensions = c("sex","race","age"),
                                         levels.of.stratification = c(1),
                                         from.year = 1970,
                                         to.year = 2021,
                                         #
                                         error.variance.type = 'cv',
                                         error.variance.term = diagnosis_cv,
                                         correlation.different.strata = 0,#after adding age-specific targets in stage2, the model didnt fit to overall targets as well as before.
                                         #
                                         observation.correlation.form = 'autoregressive.1', # long timeframe (1993+): errors in nearby years are more alike than in distant years
                                         #
                                         equalize.weight.by.year = F,
                                         minimum.error.sd = 1
    )
##---- twoway stratified Stage2 ----
late.diagnosis.age.sex.race.only.oneway.twoway.likelihood.instructions =
    create.basic.likelihood.instructions(outcome.for.sim = "diagnosis.late.misclassified", #late latent misclassified + tertiary+cns
                                         outcome.for.data = "unknown.duration.or.late.syphilis.diagnoses", 
                                         dimensions = c("sex","race","age"),
                                         levels.of.stratification = c(1,2),
                                         from.year = 1970,
                                         to.year = 2021,
                                         #
                                         error.variance.type = 'cv',
                                         error.variance.term = diagnosis_cv,
                                         correlation.different.strata = 0,#after adding age-specific targets in stage2, the model didnt fit to overall targets as well as before.
                                         #
                                         observation.correlation.form = 'autoregressive.1', # long timeframe (1993+): errors in nearby years are more alike than in distant years
                                         #
                                         equalize.weight.by.year = F,
                                         minimum.error.sd = 1
    )

##** PROPORTION TESTED ** ----
## State-level: for situations where MSA level data is not available 
# need to figure out how to write this for MSM and Heterosexual

##---- Original (all groups)----
proportion.tested.hiv.age.sex.race.oneway.nested.likelihood.instructions <-
    create.nested.proportion.likelihood.instructions(outcome.for.data = "proportion.tested.for.hiv",
                                                     outcome.for.sim = "hiv.testing",
                                                     denominator.outcome.for.data = "adult.population",
                                                     #
                                                     location.types = c('STATE','CBSA'),
                                                     minimum.geographic.resolution.type = 'COUNTY',
                                                     #
                                                     dimensions = c("age", "race", "sex"),
                                                     levels.of.stratification = c(0,1),
                                                     #
                                                     p.bias.inside.location = 0,
                                                     p.bias.outside.location = proportion.tested.bias.estimates$out.mean,
                                                     p.bias.sd.inside.location = proportion.tested.bias.estimates$out.sd,
                                                     p.bias.sd.outside.location = proportion.tested.bias.estimates$out.sd,
                                                     #
                                                     within.location.p.error.correlation = 0.5, #Default: correlation from one year to other in the bias in the city and outside the city
                                                     within.location.n.error.correlation = 0.5, #Default: ratio of tests outside MSA to those inside MSA (for MSA we usually dont have fully stratified numbers)
                                                     #
                                                     observation.correlation.form = 'compound.symmetry',
                                                     p.error.variance.term = NULL, # this was cv=50% until "calib.3.16.stage1.az"
                                                     p.error.variance.type = "data.variance", # We get variance data from the surveillance manager
                                                     minimum.error.sd = 0.01, # to fix two Houston points where variance data says 0
                                                     #
                                                     partitioning.function = SHIELD.PARTITIONING.FUNCTION,
                                                     #
                                                     equalize.weight.by.year = T
    )
#-- JOINT LIKELIHOODS --# ----

# STAGE.0: Demographic calibration + total PS diagnosis + historical penalty
# STAGE.1: Diagnosis (oneway race & sex stratified) + other likelihoods
# STAGE.2: Diagnosis (twoway race, sex, age stratified) + other likelihoods
# WEIGHTS: The weights are used to weaken the likelihoods for better mixing 

## WEIGHTS ----
# How weights work:
# 1. a weight multiplies a likelihood's log value (weight 1/8 = counts 1/8 as much, like treating the data as noisier)
# 2. weights multiply through nesting: a likelihood inside join(..., additional.weights = a), inside a stage with weight b, gets a x b
# The rule we use:
# 1. each stage has ONE tempering weight (STAGE.X.WEIGHT), lowered to help the chains mix. It applies to all DATA likelihoods
# 2. penalties and targets are NOT tempered: each has one EFFECTIVE weight, the same in every stage
#    (untempered() divides by the stage weight, so the tempering cancels out)
# 3. to make a penalty count more or less, change its effective weight below; changing a stage weight won't affect it

## Tempering weights (data likelihoods) ----
STAGE.0.WEIGHT = 1/32
STAGE.1.WEIGHT = 1/8
STAGE.2.WEIGHT = 1/4
STAGE.3.WEIGHT = 1/8 #lowered to help mixing on 9/22/2026

## Extra weights for some data likelihoods (these ARE multiplied by the stage weight) ----
PS.DIAG.STAGE0.WEIGHT = 4 # set emperically to get stage0 going (effective: 4 x 1/32 = 1/8)
POP.WEIGHT.STAGE2     = 1/8 # demographic likelihoods (effective: 1/8 x 1/4 = 1/32)
POP.WEIGHT.STAGE3     = 1/8 # demographic likelihoods (effective: 1/8 x 1/8 = 1/64)

## Effective weights for penalties and targets (NOT tempered; the same in every stage) ----
HIST.DIAG.EFFECTIVE.WEIGHT     = 1 # 1970-1989 history penalty (before 10.15.26: 1/8 in stage 0, 1/8 in stage 1, 1/4 in stage 2, 1/8 in stage 3)
FUTURE.GROWTH.EFFECTIVE.WEIGHT = 1 # future P&S growth penalty (unchanged)
MSM.TARGET.EFFECTIVE.WEIGHT    = 1 # proportion of male P&S diagnoses among MSM (unchanged)

## untempered ----
# the weight to pass to additional.weights so a likelihood ends up with effective.weight inside a stage
untempered <- function(effective.weight, stage.weight) {
    effective.weight / stage.weight
}

## *** STAGE 0 *** ## ----
# < All Demog likelihoods + total PS diag >
# < Calibrating to data through 2021 >
lik.inst.stage0=join.likelihood.instructions(
    population.age.sex.race.twoway.likelihood.instructions,
    deaths.age.sex.race.oneway.likelihood.instructions, 
    fertility.age.race.only.twoway.likelihood.instructions,
    immigration.age.sex.race.oneway.likelihood.instructions,
    emigration.age.sex.race.oneway.likelihood.instructions,
    #
    join.likelihood.instructions(
        ps.diagnosis.unstratified.likelihood.instructions,
        additional.weights = PS.DIAG.STAGE0.WEIGHT), 
    #
    join.likelihood.instructions(
        historical.diagnosis.likelihood.instructions,
        additional.weights = untempered(HIST.DIAG.EFFECTIVE.WEIGHT, STAGE.0.WEIGHT)),
    #
    additional.weights = STAGE.0.WEIGHT
)

## *** STAGE 1 *** ## ----
# <All Syphilis related likelihoods 1-way stratified>
lik.inst.stage1=join.likelihood.instructions(
    total.diagnosis.unstratified.likelihood.instructions,
    total.diagnosis.age.sex.race.only.oneway.likelihood.instructions,
    #
    ps.diagnosis.unstratified.likelihood.instructions,
    ps.diagnosis.age.sex.race.only.oneway.likelihood.instructions,
    #
    early.diagnosis.unstratified.likelihood.instructions,
    early.diagnosis.age.sex.race.only.oneway.likelihood.instructions,
    #
    late.diagnosis.unstratified.likelihood.instructions,
    late.diagnosis.age.sex.race.only.oneway.likelihood.instructions,
    #
    proportion.tested.hiv.age.sex.race.oneway.nested.likelihood.instructions,
    #
    join.likelihood.instructions(
        historical.diagnosis.likelihood.instructions,
        additional.weights = untempered(HIST.DIAG.EFFECTIVE.WEIGHT, STAGE.1.WEIGHT)
    ),
    #
    join.likelihood.instructions(
        penalty.ps.diag.growth.likelihood.instructions,
        additional.weights = untempered(FUTURE.GROWTH.EFFECTIVE.WEIGHT, STAGE.1.WEIGHT)
    ),
    #
    join.likelihood.instructions(
        proportion.male.diagnosis.among.msm.nested.likelihood.instructions,
        additional.weights = untempered(MSM.TARGET.EFFECTIVE.WEIGHT, STAGE.1.WEIGHT)
    ),
    #
    additional.weights = STAGE.1.WEIGHT
)

## *** STAGE 2 *** ## ----
lik.inst.stage2 = join.likelihood.instructions(
    join.likelihood.instructions(
        population.age.sex.race.twoway.likelihood.instructions,
        deaths.age.sex.race.oneway.likelihood.instructions,
        fertility.age.race.only.twoway.likelihood.instructions,
        immigration.age.sex.race.oneway.likelihood.instructions,
        emigration.age.sex.race.oneway.likelihood.instructions,
        additional.weights = POP.WEIGHT.STAGE2
    ),
    #
    total.diagnosis.unstratified.likelihood.instructions,
    total.diagnosis.age.sex.race.only.oneway.twoway.likelihood.instructions,
    #
    ps.diagnosis.unstratified.likelihood.instructions,
    ps.diagnosis.age.sex.race.only.oneway.twoway.likelihood.instructions,
    #
    early.diagnosis.unstratified.likelihood.instructions,
    early.diagnosis.age.sex.race.only.oneway.twoway.likelihood.instructions,
    #
    late.diagnosis.unstratified.likelihood.instructions,
    late.diagnosis.age.sex.race.only.oneway.twoway.likelihood.instructions,
    #
    proportion.tested.hiv.age.sex.race.oneway.nested.likelihood.instructions,
    #
    join.likelihood.instructions(
        historical.diagnosis.likelihood.instructions,
        additional.weights = untempered(HIST.DIAG.EFFECTIVE.WEIGHT, STAGE.2.WEIGHT)
    ),
    #
    join.likelihood.instructions(
        penalty.ps.diag.growth.likelihood.instructions,
        additional.weights = untempered(FUTURE.GROWTH.EFFECTIVE.WEIGHT, STAGE.2.WEIGHT)
    ),
    #
    join.likelihood.instructions(
        proportion.male.diagnosis.among.msm.nested.likelihood.instructions,
        additional.weights = untempered(MSM.TARGET.EFFECTIVE.WEIGHT, STAGE.2.WEIGHT)
    ),
    #
    additional.weights = STAGE.2.WEIGHT
)
## *** STAGE 3 *** ## ----
lik.inst.stage3 = join.likelihood.instructions(
    join.likelihood.instructions(
        population.age.sex.race.twoway.likelihood.instructions,
        deaths.age.sex.race.oneway.likelihood.instructions,
        fertility.age.race.only.twoway.likelihood.instructions,
        immigration.age.sex.race.oneway.likelihood.instructions,
        emigration.age.sex.race.oneway.likelihood.instructions,
        additional.weights = POP.WEIGHT.STAGE3
    ),
    #
    total.diagnosis.unstratified.likelihood.instructions,
    total.diagnosis.age.sex.race.only.oneway.twoway.likelihood.instructions,
    #
    ps.diagnosis.unstratified.likelihood.instructions,
    ps.diagnosis.age.sex.race.only.oneway.twoway.likelihood.instructions,
    #
    early.diagnosis.unstratified.likelihood.instructions,
    early.diagnosis.age.sex.race.only.oneway.twoway.likelihood.instructions,
    #
    late.diagnosis.unstratified.likelihood.instructions,
    late.diagnosis.age.sex.race.only.oneway.twoway.likelihood.instructions,
    #
    proportion.tested.hiv.age.sex.race.oneway.nested.likelihood.instructions,
    #
    join.likelihood.instructions(
        historical.diagnosis.likelihood.instructions,
        additional.weights = untempered(HIST.DIAG.EFFECTIVE.WEIGHT, STAGE.3.WEIGHT)
    ),
    #
    join.likelihood.instructions(
        penalty.ps.diag.growth.likelihood.instructions,
        additional.weights = untempered(FUTURE.GROWTH.EFFECTIVE.WEIGHT, STAGE.3.WEIGHT)
    ),
    #
    join.likelihood.instructions(
        proportion.male.diagnosis.among.msm.nested.likelihood.instructions,
        additional.weights = untempered(MSM.TARGET.EFFECTIVE.WEIGHT, STAGE.3.WEIGHT)
    ),
    #
    additional.weights = STAGE.3.WEIGHT
)


