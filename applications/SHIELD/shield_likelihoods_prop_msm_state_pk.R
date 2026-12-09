# ****************************************************************************************************
# PROPORTION MSM LIKELIHOOD, STATE VERSION (SHIELD) ----
# ****************************************************************************************************
# A second version of the proportion MSM likelihood, written so we can compare it with the first one
# (shield_likelihoods_prop_msm.R). The first one is not changed.
# Step-by-step example on Baltimore: R/proportion_msm/prop_msm_state_likelihood_example.R
#
# Two parts:
# 1. TOTAL: share of adult men who are MSM in the MSA (model, 2011)  vs  Emory 2011 for the MSA
# 2. RACE:  each year, the model's MSA race ratio is turned into a STATE race ratio, and compared with
#           BRFSS for the state in the same year
#
# Words used below:
# 1. race ratio      = share of Black men who are MSM / share of other men who are MSM
#                      (same for Hispanic; "other" = not Black or Hispanic, as in BRFSS)
# 2. geography factor = the race ratio an area would show if the race ratio were 1 inside every county.
#                      It is not 1 when Black and other men live in different counties.
#                      Comes from Emory (share MSM in each county) and census (men by race in each county).
#
# How the race part works (Baltimore numbers):
# STEP 1. Once, from data (does not change during calibration):
#         geography factor of the MSA   = 1.32
#         geography factor of the state = 1.17
# STEP 2. For each simulation, in each year BRFSS has data (Maryland: 2014, 2015, 2018, 2019, 2022, 2023, 2024):
#         a. simulated MSA race ratio in that year                      e.g. 1.13
#         b. divide by the MSA factor -> race ratio inside each county   = 1.13 / 1.32 = 0.86
#         c. multiply by the state factor -> projected state race ratio  = 0.86 x 1.17 = 1.00
# STEP 3. Compare each year's projected state race ratio with BRFSS for the state in that year.
#         The closer they are, the higher the likelihood.
#
# Error of each yearly comparison (log scale) has two parts:
# 1. BRFSS noise: small samples make each year's BRFSS ratio jump around. Different in every year.
#    Size = how much one state's yearly log ratio moves from year to year (median over states with 3+ years)
# 2. shared error (race.shared.sd): the same in every year (identity vs behavior, the geography assumption).
#    Because it is shared, 7 years do not count as 7 separate pieces of evidence for this part.
#    In the code: the years of one state are compared together (multivariate normal),
#    with BRFSS noise on the diagonal and the shared error in every cell.
#
# Assumption: inside a state, the race ratio inside each county is the same in every county.
# MSAs in more than one state: one comparison per state, weighted by the share of the MSA's men living there.
#   States with no BRFSS data for a race (e.g. DC) are left out for that race, and the other weights scaled up.
# Checked (Dec 2026): correcting each county's Emory share for the county's own race mix changes the
# result by about 1%, much less than the BRFSS uncertainty, so we leave it out.
#
# Needs: R/shield_msm_proportions.R (census helper get.msm.males.by.county.age.race), ADULT.AGES,
#        SURVEILLANCE.MANAGER and CENSUS.MANAGER (all loaded by shield_source_code.R)
# Not added to any stage yet. To use it, add it to a stage, e.g.:
#   join.likelihood.instructions(proportion.msm.state.likelihood.instructions.shield,
#                                additional.weights = untempered(1, STAGE.2.WEIGHT))
# ****************************************************************************************************

proportion.msm.state.likelihood.instructions.shield <- create.custom.likelihood.instructions(
    name = "proportion.msm.state.shield",

    # ================================================================================================
    # GET DATA: runs once per city, before calibration
    # ================================================================================================
    get.data.function = function(version, location) {

        ## SETTINGS ----
        settings <- list(
            emory.year     = "2011",   # Emory year (the only Emory year in the Dec-2026 manager)
            total.year     = "2011",   # model year for the total, same as Emory
            census.year    = 2010,     # census year for the number of men in each county
            total.log.sd   = 0.1,      # total: about +/-20% (95%) around Emory
            race.shared.sd = 0.2,      # race: error shared by all years of a state
            races          = c("black", "hispanic"))   # each compared with "other"

        ## HELPER: county table ----
        # one row per county: Emory share of men who are MSM, and adult men (18+) by race
        # (counties without an Emory value are left out)
        county.table <- function(counties) {
            emory <- SURVEILLANCE.MANAGER$pull(outcome = "proportion.msm", sources = "emory",
                                               dimension.values = list(year = settings$emory.year, location = counties))
            emory <- apply(emory, "location", mean, na.rm = TRUE)
            emory <- emory[is.finite(emory)]

            men <- get.msm.males.by.county.age.race(names(emory), settings$census.year,
                                                    c("black", "hispanic", "other"))   # county x age x race
            adult <- parse.age.strata.names(dimnames(men)$age)$lower >= 18
            men <- apply(men[, adult, , drop = FALSE], c("location", "race"), sum)    # county x race

            data.frame(county = rownames(men), emory = emory[rownames(men)],
                       black = men[, "black"], hispanic = men[, "hispanic"], other = men[, "other"],
                       row.names = NULL)
        }

        ## HELPER: geography factor ----
        # race ratio an area would show if, inside every county, all races had the county's Emory share
        geography.factor <- function(tab) {
            average.emory <- function(men) sum(men * tab$emory) / sum(men)   # Emory share averaged over where these men live
            c(black    = average.emory(tab$black)    / average.emory(tab$other),
              hispanic = average.emory(tab$hispanic) / average.emory(tab$other))
        }

        ## STEP 1. total: Emory for the MSA ----
        total <- SURVEILLANCE.MANAGER$pull(outcome = "proportion.msm", sources = "emory",
                                           dimension.values = list(year = settings$emory.year, location = location))
        total <- mean(total, na.rm = TRUE)
        if (!is.finite(total)) stop("No Emory ", settings$emory.year, " proportion MSM for ", location)

        ## STEP 2. geography factor of the MSA ----
        msa.counties <- county.table(locations::get.contained.locations(location, "county"))
        geo.msa <- geography.factor(msa.counties)
        msa.men <- rowSums(msa.counties[, c("black", "hispanic", "other")])

        ## STEP 3. BRFSS: yearly log race ratios for every state, and the BRFSS noise ----
        b <- SURVEILLANCE.MANAGER$pull(outcome = "proportion.msm", sources = "brfss",
                                       dimension.values = list(sex = "male"),
                                       keep.dimensions = c("year", "location", "race"))
        b <- apply(b, c("year", "location", "race"), mean, na.rm = TRUE)            # year x state x race
        lr <- log(b[, , settings$races, drop = FALSE] / as.vector(b[, , "other"]))
        lr[!is.finite(lr)] <- NA                                                      # missing years, and zeros

        # BRFSS noise: how much one state's yearly log ratio moves from year to year (median over states with 3+ years)
        noise.sd <- sapply(settings$races, function(r) {
            sds <- sapply(setdiff(dimnames(lr)$location, "US"), function(s) {
                x <- na.omit(lr[, s, r])
                if (length(x) >= 3) sd(x) else NA
            })
            median(sds, na.rm = TRUE)
        })

        ## STEP 4. one row per race, state and year ----
        states <- unname(locations::get.overlapping.locations(location, "state"))
        rows <- list()
        for (s in states) {
          # geography factor of the State:
            state.counties <- county.table(locations::get.contained.locations(s, "county"))
            geo.state <- geography.factor(state.counties)
            men.in.state <- sum(msa.men[msa.counties$county %in% state.counties$county])

            for (r in settings$races) {
                if (!(s %in% dimnames(lr)$location)) next
                yearly <- lr[, s, r]
                yearly <- yearly[!is.na(yearly)]
                if (length(yearly) == 0) next                               # no BRFSS data for this state and race
                rows[[length(rows) + 1]] <- data.frame(
                    race         = r,
                    state        = s,
                    year         = names(yearly),
                    brfss.ratio  = exp(as.numeric(yearly)),
                    geo.msa      = geo.msa[[r]],
                    geo.state    = geo.state[[r]],
                    translation  = geo.state[[r]] / geo.msa[[r]], # this is the translation factor we need 
                    men.in.state = men.in.state)
            }
        }
        if (length(rows) == 0) stop("No BRFSS race data for any state of ", location)
        table <- do.call(rbind, rows)

        ## STEP 5. weights: share of the MSA's men in each state, among the states with data for that race ----
        table$weight <- NA
        for (r in settings$races) {
            this.race <- table$race == r
            state.men <- tapply(table$men.in.state[this.race], table$state[this.race], function(x) x[1])
            table$weight[this.race] <- (state.men / sum(state.men))[table$state[this.race]]
        }
        table$men.in.state <- NULL

        ## STEP 6. instructions to read adult men (15+) by year, race and sex from a simulation ----
        sim.metadata <- get.simulation.metadata(version = version, location = location)
        get.instr <- sim.metadata$prepare.optimized.get.instructions(
            "population",
            keep.dimensions  = c("year", "race", "sex"),
            dimension.values = list(year = sort(unique(c(settings$total.year, table$year))),
                                    age  = ADULT.AGES,
                                    sex  = c("msm", "heterosexual_male")),
            drop.single.sim.dimension = TRUE)

        list(settings = settings, total = total, noise.sd = noise.sd, table = table, get.instr = get.instr)
    },

    # ================================================================================================
    # COMPUTE: runs for every simulation
    # ================================================================================================
    compute.function = function(sim, data, log = TRUE, weights = 1) {
        settings <- data$settings

        ## STEP 1. read the simulation: share of adult men who are MSM, by year and race ----
        pop <- sim$optimized.get(data$get.instr)                       # year x race x sex
        pop <- aperm(pop, c("year", "race", "sex"))
        msm <- pop[, , "msm"]                                          # year x race
        men <- pop[, , "msm"] + pop[, , "heterosexual_male"]
        share <- msm / men

        ## STEP 2. total: share of all adult men who are MSM, vs Emory ----
        model.total <- sum(msm[settings$total.year, ]) / sum(men[settings$total.year, ])
        ll.total <- dnorm(log(model.total), log(data$total), settings$total.log.sd, log = TRUE)

        ## STEP 3. race, each year: simulated MSA ratio -> projected state ratio -> error vs BRFSS ----
        t <- data$table
        sim.msa.ratio <- share[cbind(t$year, t$race)] / share[cbind(t$year, "other")]
        projected.state.ratio <- sim.msa.ratio * t$translation
        t$error <- log(projected.state.ratio) - log(t$brfss.ratio)

        ## STEP 4. log-likelihood: all years of one race in one state together ----
        # BRFSS noise on the diagonal (different each year), shared error in every cell (same each year)
        ll.race <- 0
        for (group in split(t, paste(t$race, t$state))) {
            n <- nrow(group)
            sigma <- diag(data$noise.sd[[group$race[1]]]^2, n) + settings$race.shared.sd^2
            ll.race <- ll.race + group$weight[1] * mvtnorm::dmvnorm(group$error, sigma = sigma, log = TRUE)
        }

        ll <- weights * (ll.total + ll.race)
        if (log) ll else exp(ll)
    }
)
