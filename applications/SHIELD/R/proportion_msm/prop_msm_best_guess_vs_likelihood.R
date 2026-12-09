# ****************************************************************************************************
# PROPORTION MSM: DOES THE BEST GUESS AGREE WITH THE STATE LIKELIHOOD? (review script) ----
# ****************************************************************************************************
# Two pieces of code use the same idea, in opposite directions:
# 1. BEST GUESS (R/shield_msm_proportions.R, get.best.guess.msm.proportions): from BRFSS to the model.
#    It sets the model's starting MSM share by race.
#    BRFSS state race ratio -> within-county race ratio that gives it back over the state's counties
#    -> the same within-county ratio in the MSA's counties -> MSA race ratio
# 2. STATE LIKELIHOOD (shield_likelihoods_prop_msm_state_pk.R): from the model to BRFSS.
#    simulated MSA race ratio x translation -> projected state race ratio -> compared with BRFSS each year
# 3. If the two agree, a simulation sitting at the best guess projects back to BRFSS:
#    best-guess MSA ratio x translation = BRFSS state ratio (up to about 1-2%, see STEP 5)
#
# Words used:
# 1. race ratio               = share of Black men who are MSM / share of other men who are MSM
#                               (same for Hispanic; "other" = not Black or Hispanic, as in BRFSS)
# 2. within-county race ratio = the race ratio inside one county
# 3. geography factor         = area race ratio / within-county race ratio.
#                               It is not 1 when Black and other men live in different counties.
# 4. translation              = geography factor of the state / geography factor of the MSA
# Assumption shared by both: inside a state, the within-county race ratio is the same in every county.
#
# CONTENTS
#   PART 1. Function geography.factor.by.county(): one area, county by county, for any within-county ratio
#   PART 2. Example, Baltimore MSA and Maryland
#     STEP 1. Best guess: the model's starting MSM share by race (the same call the specification makes)
#     STEP 2. What the best guess used: BRFSS Maryland ratio and the within-county ratio solved from it
#     STEP 3. The likelihood's translation (from the likelihood's own get.data function)
#     STEP 4. The same translation from PART 1: at within-county ratio 1, and at the solved ratio
#     STEP 5. THE CHECK: best-guess MSA ratio x translation vs BRFSS
#     STEP 6. A real simulation (prior medians): its ratio each year, projected to Maryland, vs BRFSS
#
# USAGE
#   Run from jheem_analyses in a fresh R session. Nothing is saved.
#   Loads the SHIELD specification, then runs one simulation for Baltimore in STEP 6 (a few minutes in all).
#   To try another single-state MSA, change MSA and STATE at the top of PART 2.
#   MSAs in more than one state: the likelihood compares each state separately (see its header).
# ****************************************************************************************************

## SETUP ----
source("applications/SHIELD/shield_specification.R")            # data managers, jheem2, R/shield_msm_proportions.R
source("applications/SHIELD/shield_likelihoods_prop_msm_state_pk.R")


# ****************************************************************************************************
# PART 1. FUNCTION: GEOGRAPHY FACTOR, COUNTY BY COUNTY ----
# For one location (MSA or state):
# 1. lists its counties
# 2. adult men (18+) by race in each county (census 2010)
# 3. MSM share by race in each county, from:
#    a. the county's Emory share of men who are MSM (2011)
#    b. a within-county race ratio (Black/other, Hispanic/other), the same in every county (default 1)
#    The shares are set so the county total still equals Emory.
# 4. expected MSM by race in each county (men x share)
# 5. adds up the counties: area race ratio, and geography factor = area race ratio / within-county race ratio
# With the default (ratio 1) this is the same calculation the likelihood makes in its get.data function.
# ****************************************************************************************************
geography.factor.by.county <- function(location,
                                       race.ratio  = c(black = 1, hispanic = 1),
                                       emory.year  = "2011",
                                       census.year = 2010) {

    # 1. counties, with their Emory share (counties without Emory are left out)
    counties <- locations::get.contained.locations(location, "county")
    emory <- SURVEILLANCE.MANAGER$pull(outcome = "proportion.msm", sources = "emory",
                                       dimension.values = list(year = emory.year, location = counties))
    emory <- apply(emory, "location", mean, na.rm = TRUE)
    emory <- emory[is.finite(emory)]

    # 2. adult men (18+) by race in each county
    men <- get.msm.males.by.county.age.race(names(emory), census.year, c("black", "hispanic", "other"))
    adult <- parse.age.strata.names(dimnames(men)$age)$lower >= 18
    men <- apply(men[, adult, , drop = FALSE], c("location", "race"), sum)      # county x race
    emory <- emory[rownames(men)]

    # 3. MSM share by race in each county
    #    share.other x (other men + ratio.black x Black men + ratio.hispanic x Hispanic men) = Emory x all men
    share.other    <- emory * rowSums(men) /
                      (men[, "other"] + race.ratio[["black"]] * men[, "black"] + race.ratio[["hispanic"]] * men[, "hispanic"])
    share.black    <- race.ratio[["black"]]    * share.other
    share.hispanic <- race.ratio[["hispanic"]] * share.other

    # 4. expected MSM by race in each county
    msm.black    <- men[, "black"]    * share.black
    msm.hispanic <- men[, "hispanic"] * share.hispanic
    msm.other    <- men[, "other"]    * share.other

    county.table <- data.frame(
        county         = rownames(men),
        name           = unname(locations::get.location.name(rownames(men))),
        emory          = round(emory, 4),
        men.black      = round(men[, "black"]),
        men.hispanic   = round(men[, "hispanic"]),
        men.other      = round(men[, "other"]),
        share.black    = round(share.black, 4),
        share.hispanic = round(share.hispanic, 4),
        share.other    = round(share.other, 4),
        msm.black      = round(msm.black),
        msm.hispanic   = round(msm.hispanic),
        msm.other      = round(msm.other),
        row.names = NULL)

    # 5. whole area
    area.share <- c(black    = sum(msm.black)    / sum(men[, "black"]),
                    hispanic = sum(msm.hispanic) / sum(men[, "hispanic"]),
                    other    = sum(msm.other)    / sum(men[, "other"]))
    area.ratio <- area.share[c("black", "hispanic")] / area.share[["other"]]

    list(county.table     = county.table,
         area.share       = area.share,
         area.ratio       = area.ratio,
         geography.factor = area.ratio / race.ratio[c("black", "hispanic")])
}


# ****************************************************************************************************
# PART 2. EXAMPLE: BALTIMORE MSA AND MARYLAND ----
# ****************************************************************************************************
MSA   <- "C.12580"   # Baltimore MSA
STATE <- "MD"        # the Baltimore MSA lies entirely in Maryland
RACES <- c("black", "hispanic")
show <- function(label, x, digits = 3)
    cat(sprintf("%-58s Black %s   Hispanic %s\n", label,
                format(round(x[["black"]], digits), nsmall = digits), format(round(x[["hispanic"]], digits), nsmall = digits)))


# ****************************************************************************************************
# STEP 1. BEST GUESS: THE MODEL'S STARTING MSM SHARE BY RACE ----
# The same call the specification makes (get.proportion.msm.of.male.by.race.functional.form)
# ****************************************************************************************************
cat("\n==================== STEP 1. BEST GUESS (BALTIMORE MSA) ====================\n")
specification.metadata <- get.specification.metadata("shield", MSA)
best.guess <- get.best.guess.msm.proportions(location = MSA,
                                             specification.metadata = specification.metadata,
                                             years = DEFAULT.POPULATION.YEARS,
                                             keep.race = TRUE,
                                             keep.age = FALSE)
best.guess.ratio <- best.guess[RACES] / best.guess[["other"]]
cat("MSM share, best guess:  Black", round(best.guess[["black"]], 4), "  Hispanic", round(best.guess[["hispanic"]], 4),
    "  other", round(best.guess[["other"]], 4), "\n")
show("Baltimore race ratio, best guess (share / other share)", best.guess.ratio)


# ****************************************************************************************************
# STEP 2. WHAT THE BEST GUESS USED ----
# 1. BRFSS Maryland race ratio: average of the yearly log ratios (get.brfss.msm.race.ratio.targets)
# 2. the within-county race ratio that gives back that BRFSS ratio over all Maryland counties
#    (solve.within.county.msm.race.shares); the best guess uses this ratio in Baltimore's counties
# ****************************************************************************************************
cat("\n==================== STEP 2. WHAT THE BEST GUESS USED ====================\n")
brfss <- SURVEILLANCE.MANAGER$pull(outcome = "proportion.msm", sources = "brfss",
                                   dimension.values = list(sex = "male"),
                                   keep.dimensions = c("year", "location", "race"))
brfss <- apply(brfss, c("year", "location", "race"), mean, na.rm = TRUE)
targets <- get.brfss.msm.race.ratio.targets(brfss, STATE)
solved.shares <- solve.within.county.msm.race.shares(STATE, targets, years = DEFAULT.POPULATION.YEARS,
                                                     brfss.races = dimnames(brfss)$race)
solved.ratio <- solved.shares[RACES] / solved.shares[["other"]]
show("1. BRFSS Maryland race ratio (average of years)", targets$ratios)
show("2. within-county race ratio solved by the best guess", solved.ratio)


# ****************************************************************************************************
# STEP 3. THE LIKELIHOOD'S TRANSLATION ----
# The likelihood's own get.data function (runs once per city, before calibration).
# One row per race and BRFSS year; the translation is the same in every year.
# ****************************************************************************************************
cat("\n==================== STEP 3. THE LIKELIHOOD'S TRANSLATION ====================\n")
likelihood.data <- proportion.msm.state.likelihood.instructions.shield$get.data.function(version = "shield", location = MSA)
lik <- likelihood.data$table[likelihood.data$table$state == STATE, ]
print(lik[, c("race", "state", "year", "brfss.ratio", "geo.msa", "geo.state", "translation")], row.names = FALSE, digits = 3)
lik.translation <- tapply(lik$translation, lik$race, unique)[RACES]
show("\nTranslation used by the likelihood", lik.translation)


# ****************************************************************************************************
# STEP 4. THE SAME TRANSLATION FROM PART 1 ----
# 1. at within-county ratio 1: should equal STEP 3 exactly (same calculation)
# 2. at the ratio solved in STEP 2: what the best guess implicitly uses
# The difference between the two is the only reason STEP 5 is not exact.
# ****************************************************************************************************
cat("\n==================== STEP 4. TRANSLATION FROM PART 1 ====================\n")
msa.at.1      <- geography.factor.by.county(MSA)
state.at.1    <- geography.factor.by.county(STATE)
msa.at.solved   <- geography.factor.by.county(MSA,   race.ratio = solved.ratio)
state.at.solved <- geography.factor.by.county(STATE, race.ratio = solved.ratio)

cat("Baltimore counties, at the solved within-county ratio:\n")
print(msa.at.solved$county.table, row.names = FALSE)
cat("\n")
show("Geography factor Baltimore, ratio 1", msa.at.1$geography.factor)
show("Geography factor Maryland,  ratio 1", state.at.1$geography.factor)
translation.at.1 <- state.at.1$geography.factor / msa.at.1$geography.factor
show("1. Translation, ratio 1 (= STEP 3)", translation.at.1)
show("Geography factor Baltimore, solved ratio", msa.at.solved$geography.factor)
show("Geography factor Maryland,  solved ratio", state.at.solved$geography.factor)
translation.at.solved <- state.at.solved$geography.factor / msa.at.solved$geography.factor
show("2. Translation, solved ratio", translation.at.solved)
show("Baltimore race ratio, solved ratio (compare STEP 1)", msa.at.solved$area.ratio)
show("Maryland race ratio,  solved ratio (compare STEP 2)", state.at.solved$area.ratio)


# ****************************************************************************************************
# STEP 5. THE CHECK: BEST-GUESS MSA RATIO x TRANSLATION vs BRFSS ----
# If the best guess and the likelihood agree, a simulation at the best guess projects back to BRFSS.
# 1. with the likelihood's translation (ratio 1): small gap, from the race mix of each county (STEP 4)
# 2. with the translation at the solved ratio: the remaining gap is from age groups only
#    (the best guess solves over men 13+ and reports all ages; the geography factors use men 18+)
# ****************************************************************************************************
cat("\n==================== STEP 5. THE CHECK ====================\n")
projected.likelihood <- best.guess.ratio * lik.translation
projected.solved     <- best.guess.ratio * translation.at.solved
check <- data.frame(
    race                       = RACES,
    best.guess.baltimore       = round(best.guess.ratio, 3),
    translation.likelihood     = round(lik.translation, 3),
    projected.maryland         = round(projected.likelihood, 3),
    brfss.maryland             = round(targets$ratios[RACES], 3),
    difference.pct             = round(100 * (projected.likelihood / targets$ratios[RACES] - 1), 1),
    projected.solved.ratio     = round(projected.solved, 3),
    difference.solved.pct      = round(100 * (projected.solved / targets$ratios[RACES] - 1), 1),
    row.names = NULL)
print(check, row.names = FALSE)

# the BRFSS input is the same in both: the likelihood's yearly ratios average (log scale) to the best guess's target
show("\nBRFSS: average of the likelihood's yearly ratios (log scale)", tapply(log(lik$brfss.ratio), lik$race, mean)[RACES] |> exp())
show("BRFSS: target used by the best guess", targets$ratios)


# ****************************************************************************************************
# STEP 6. A REAL SIMULATION (PRIOR MEDIANS) ----
# At the prior medians the race multipliers on the MSM share are 1, so the model starts at the best guess.
# 1. the simulation's Baltimore race ratio each year (men 15+), and in 2010 compared with the best guess
# 2. projected to Maryland with the likelihood's translation, vs BRFSS each year
#    (the MSM share by race is a static functional form, so the simulated ratio is the same in every year)
# 3. the likelihood itself, on this simulation
# ****************************************************************************************************
cat("\n==================== STEP 6. A REAL SIMULATION ====================\n")
engine <- create.jheem.engine("shield", MSA, end.year = 2025)
params <- get.medians(SHIELD.FULL.PARAMETERS.PRIOR)
sim <- engine$run(params)

years <- as.character(c(2010, 2011, 2014:2024))
pop <- sim$get("population",
               keep.dimensions  = c("year", "race", "sex"),
               dimension.values = list(year = years, age = ADULT.AGES, sex = c("msm", "heterosexual_male")),
               drop.single.sim.dimension = TRUE)
sim.share <- pop[, , "msm"] / (pop[, , "msm"] + pop[, , "heterosexual_male"])       # year x race
sim.ratio <- sim.share[, RACES] / sim.share[, "other"]

show("Baltimore race ratio, simulation 2010", sim.ratio["2010", ])
show("Baltimore race ratio, best guess (STEP 1)", best.guess.ratio)

for (r in RACES) {
    this <- lik[lik$race == r, ]
    cat("\n", toupper(r), "\n")
    print(data.frame(year               = this$year,
                     sim.baltimore      = round(sim.ratio[this$year, r], 3),
                     projected.maryland = round(sim.ratio[this$year, r] * this$translation, 3),
                     brfss.maryland     = round(this$brfss.ratio, 3)), row.names = FALSE)
}

likelihood <- proportion.msm.state.likelihood.instructions.shield$instantiate.likelihood(version = "shield", location = MSA)
cat("\nLog-likelihood of this simulation:", round(likelihood$compute(sim, log = TRUE), 3), "\n")
