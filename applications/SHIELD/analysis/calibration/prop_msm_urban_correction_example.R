# ****************************************************************************************************
# PROPORTION MSM BY RACE: HOW get.best.guess.msm.proportions() WORKS, AND WHERE IT OVERESTIMATES ----
# ****************************************************************************************************
# This repeats get.best.guess.msm.proportions() (R/shield_msm_proportions.R) step by step,
# with the same data pulls and the same calculations, so each number can be followed.
# Line numbers refer to that file. At the end, the result is checked against the real function.
#
# PART 1. The current code on the Baltimore MSA, step by step.
# PART 2. Whole-state test: the same steps on all of Maryland. It should give back BRFSS.
# PART 3. Planned fix: change only the BRFSS input in step 3, nothing else.
#
# USAGE
#   Run from inside jheem_analyses. Takes about 15 seconds. Nothing is saved.
# ****************************************************************************************************

library(jheem2)
library(locations)

# ---- SETTINGS ----
MSA   <- "C.12580"   # Baltimore MSA
STATE <- "MD"
YEARS <- 2010        # the specification calls the helper with DEFAULT.POPULATION.YEARS = 2010

# ---- LOAD THE DATA MANAGERS (pinned releases in data_managers.csv) ----
load("cached/data-managers/syphilis.manager.rdata/syphilis-manager-v2026.10.30/syphilis.manager.rdata")
SURVEILLANCE.MANAGER <- syphilis.manager
load("cached/data-managers/census.manager.rdata/census-manager-v2026.11.05/census.manager.rdata")
CENSUS.MANAGER <- census.manager
# (if a line above fails, run ls() after load() to see the object's name)

# census age brackets, as in shield_source_code.R
CENSUS.AGES <- as.character(sort(parse.age.strata.names(CENSUS.MANAGER$ontologies$single.year.age.census$age)$lower))


# ****************************************************************************************************
# THE HELPER'S STEPS ----
# One function so the same steps can be run on the MSA and on the whole state.
# brfss.shares = NULL uses the helper's own BRFSS input (step 3); otherwise it uses the shares given.
# ****************************************************************************************************
run.current.code <- function(location, brfss.shares = NULL, show = TRUE) {

    counties <- get.contained.locations(location, "county")
    states   <- get.overlapping.locations(location, "state")

    # STEP 1 (line 151): Emory proportion MSM for each county
    emory <- SURVEILLANCE.MANAGER$pull(outcome = "proportion.msm",
                                       dimension.values = list(year = 2011, location = counties),
                                       sources = "emory")
    emory <- apply(emory, "location", mean, na.rm = TRUE)

    # STEP 2 (lines 169-212): census men by county, age, race and ethnicity
    males <- CENSUS.MANAGER$pull(outcome = "population",
                                 keep.dimensions = c("location", "age", "race", "ethnicity"),
                                 dimension.values = list(location = counties, year = YEARS, sex = "male"),
                                 source = "census.population",
                                 from.ontology.names = "census")[, , , , 1, drop = FALSE]
    dim.names <- dimnames(males)[1:4]
    dim(males) <- sapply(dim.names, length); dimnames(males) <- dim.names
    males <- restratify.age.counts(males, desired.age.brackets = CENSUS.AGES, smooth.infinite.age.to = 101)

    #   race x ethnicity -> one race: Hispanic of any race = "hispanic", otherwise the census race
    #   then census races -> BRFSS races: black, hispanic, other (= white, asian, AIAN, NHPI)
    #   (the helper sets empty cells to 1 before this; same here)
    nh   <- males[, , , "not hispanic"]
    hisp <- apply(males[, , , "hispanic"], c(1, 2), sum)
    nh[nh == 0] <- 1; hisp[hisp == 0] <- 1
    men <- array(0, dim = c(dim(nh)[1:2], 3),
                 dimnames = list(location = dimnames(nh)$location, age = dimnames(nh)$age, race = c("black", "hispanic", "other")))
    men[, , "black"]    <- nh[, , "black"]
    men[, , "hispanic"] <- hisp
    men[, , "other"]    <- apply(nh[, , setdiff(dimnames(nh)$race, "black"), drop = FALSE], c(1, 2), sum)
    
    dimnames(men)
    
    # STEP 3 (lines 222-228): BRFSS proportion MSM by race for the state(s), averaged over years and states
    if (is.null(brfss.shares)) {
        brfss <- SURVEILLANCE.MANAGER$pull(outcome = "proportion.msm", sources = "brfss",
                                           dimension.values = list(location = states, sex = "male"),
                                           keep.dimensions = c("year", "location", "race"))
        brfss.shares <- apply(brfss, "race", mean, na.rm = TRUE)
    }

    # STEP 4 (line 276): first guess = men x BRFSS share, the same shares in every county
    first.guess <- men
    for (r in c("black", "hispanic", "other")) first.guess[, , r] <- men[, , r] * brfss.shares[[r]]

    # STEP 5 (lines 288-291): first-guess share of MSM among men 13 and over, for each county
    adult <- parse.age.strata.names(dimnames(men)$age)$lower >= 13
    first.guess.msm.13 <- apply(first.guess[, adult, ], 1, sum)
    men.13             <- apply(men[, adult, ], 1, sum)
    first.guess.share  <- first.guess.msm.13 / men.13

    # STEP 6 (line 293): scale factor = Emory / first-guess share
    scale <- emory[names(first.guess.share)] / first.guess.share

    # STEP 7 (line 295): fitted MSM = first guess x scale (same scale for every race in the county)
    fitted <- first.guess
    for (cty in dimnames(men)$location) fitted[cty, , ] <- first.guess[cty, , ] * scale[[cty]]

    # STEP 8 (line 334): add up the counties: MSM share by race = fitted MSM / men (all ages)
    msm.by.race <- apply(fitted, "race", sum)
    men.by.race <- apply(men, "race", sum)
    share       <- msm.by.race / men.by.race
    

    if (show) {
        cat("\nSTEP 3. BRFSS shares used:", paste(names(brfss.shares), round(brfss.shares, 4), collapse = ", "),
            "  -> Black/other =", round(brfss.shares[["black"]] / brfss.shares[["other"]], 3), "\n")
        cat("\nFinal estimate for MSA is:", paste(names(share), round(share, 4), collapse = ", "),
            "  -> Black/other =", round(share[["black"]] / share[["other"]], 3), "\n")
        
        cat("\nSTEPS 4-7, by county (men 13+ in steps 5-6):\n")
        county.black.men <- apply(men[, adult, "black"], 1, sum)
        tab <- data.frame(
            county            = get.location.name(names(scale)),
            emory             = emory[names(scale)],
            black.men.13      = round(county.black.men),
            other.men.13      = round(apply(men[, adult, "other"], 1, sum)),
            first.guess.share = round(first.guess.share, 4),
            scale             = round(scale, 3),
            black.share       = round(brfss.shares[["black"]] * scale, 4),
            other.share       = round(brfss.shares[["other"]] * scale, 4))
        tab$black.over.other.in.county <- round(tab$black.share / tab$other.share, 3)
        print(tab[order(-county.black.men), ], row.names = FALSE)

        cat("\nSTEP 8, sum over counties (all ages):\n")
        cat("   Black:", round(msm.by.race[["black"]]), "MSM /", round(men.by.race[["black"]]), "men =", round(share[["black"]], 4), "\n")
        cat("   Other:", round(msm.by.race[["other"]]), "MSM /", round(men.by.race[["other"]]), "men =", round(share[["other"]], 4), "\n")
        cat("   Black/other =", round(share[["black"]] / share[["other"]], 3), "\n")
    }
    list(share = share, ratio = share / share[["other"]], brfss.shares = brfss.shares)
}


# ****************************************************************************************************
# PART 1. CURRENT CODE ON THE MSA ----
# ****************************************************************************************************
cat("\n==================== PART 1. CURRENT CODE:", get.location.name(MSA), "====================\n")
current.msa <- run.current.code(MSA)
# WHERE TO LOOK:
# 1. Step 4 uses the statewide BRFSS ratio (0.94) inside every county: see black.over.other.in.county.
# 2. Step 8 sums the counties. Black men are mostly in Baltimore city (scale 1.6), other men mostly in
#    counties with scale below 0.9, so the MSA ratio comes out at 1.23, not 0.94.
# 3. But 0.94 was measured over all of Maryland, so it already includes where each race lives.
#    Step 8 adds geography a second time. Part 2 shows this.


# ****************************************************************************************************
# PART 2. WHOLE-STATE TEST ----
# The same steps on all of Maryland. Since BRFSS's 0.94 was measured on Maryland, it should come back.
# ****************************************************************************************************
cat("\n==================== PART 2. WHOLE-STATE TEST:", STATE, "====================\n")
current.state <- run.current.code(STATE)
cat("\n=> The state's own BRFSS ratio goes in as", round(current.state$brfss.shares[["black"]] / current.state$brfss.shares[["other"]], 3),
    "and comes out as", round(current.state$ratio[["black"]], 3), "\n")


# ****************************************************************************************************
# PART 3. PLANNED FIX: CHANGE ONLY THE INPUT TO STEP 4 ----
# Part 2 showed the problem: put MD's BRFSS ratio into step 4, run all of MD through steps 4-8,
# and a bigger ratio comes out (0.94 in, 1.15 out). Steps 5-8 add MD's geography on top.
#
# So the fix asks the question the other way round:
#   "Which ratio do we have to put into step 4, so that running all of MD through steps 4-8
#    gives back MD's BRFSS ratio?"
# That ratio is the race difference INSIDE a county, with MD's geography taken out.
#
# We find it by trial and error (3b below):
#   1. try a ratio, run MD through steps 4-8, see what comes out
#   2. if too much comes out, lower the ratio by the same factor: new = old x (BRFSS / what came out)
#   3. repeat until what comes out equals BRFSS (about 8 rounds)
# Then the MSA is run through steps 4-8 with that ratio (3c).
#
# Note on the shares we put in: steps 6-7 rescale each county to Emory, so only the ratios between
# races matter, not the level. We keep the other share as it is and set Black share = ratio x other share.
# ****************************************************************************************************
cat("\n==================== PART 3. PLANNED FIX ====================\n")

# 3a. BRFSS ratio for MD: average of the yearly log ratios (the plan), instead of the average of shares
b <- SURVEILLANCE.MANAGER$data$proportion.msm$estimate$brfss$brfss.msm$year__location__race__sex[, STATE, , "male"]
b <- b[!is.na(b[, "black"]) & !is.na(b[, "other"]), ]
cat("\nBRFSS", STATE, "by year:\n"); print(cbind(b, black.over.other = round(b[, "black"] / b[, "other"], 3)))
brfss.black.other.ratio    <- exp(mean(log(b[, "black"] / b[, "other"])))       # 0.91: the target for Black
brfss.hispanic.other.ratio <- exp(mean(log(b[, "hispanic"] / b[, "other"])))    # the target for Hispanic
cat("Black/other: average of shares =", round(mean(b[, "black"]) / mean(b[, "other"]), 3),
    "  average of log ratios =", round(brfss.black.other.ratio, 3), "\n")

# 3b. trial and error on all of MD
other.share <- current.state$brfss.shares[["other"]]   # kept as it is (only ratios matter)
R.black     <- brfss.black.other.ratio                  # first try: the BRFSS ratio itself
R.hispanic  <- brfss.hispanic.other.ratio
cat("\nTrial and error on", STATE, ":\n")
for (round in 1:15) {
    # the shares to put into step 4
    shares <- c(black = R.black * other.share, hispanic = R.hispanic * other.share, other = other.share)
    # run all of MD through steps 4-8 and see what Black/other comes out
    result <- run.current.code(STATE, brfss.shares = shares, show = FALSE)$ratio
    if (round <= 8) cat("   round", round, ": put in", round(R.black, 4), "-> comes out", round(result[["black"]], 4),
                        "  (want", round(brfss.black.other.ratio, 4), ")\n")
    # adjust: if too much came out, lower the ratio by that factor
    R.black    <- R.black * brfss.black.other.ratio / result[["black"]]
    R.hispanic <- R.hispanic * brfss.hispanic.other.ratio / result[["hispanic"]]
}
cat("=> ratio inside counties:", round(R.black, 3), "   MD geography = what comes out / what goes in =",
    round(brfss.black.other.ratio, 3), "/", round(R.black, 3), "=", round(brfss.black.other.ratio / R.black, 2), "\n")
plan.shares <- c(black = R.black * other.share, hispanic = R.hispanic * other.share, other = other.share)

# 3c. the MSA through steps 4-8 with the ratio inside counties
cat("\nThe MSA with the planned input:\n")
plan.msa <- run.current.code(MSA, brfss.shares = plan.shares)


# ****************************************************************************************************
# CHECK AGAINST THE REAL FUNCTION, AND SUMMARY ----
# ****************************************************************************************************
source("applications/SHIELD/R/shield_ontology_mappings.R")
source("applications/SHIELD/R/shield_msm_proportions.R")
real <- get.best.guess.msm.proportions(MSA, list(dim.names = list(race = c("black", "hispanic", "other"))),
                                       years = YEARS, keep.race = TRUE, keep.age = FALSE)

cat("\n==================== SUMMARY ====================\n")
cat("Real get.best.guess.msm.proportions(), Black/other: ", round(real[["black"]] / real[["other"]], 3), "\n")
cat("This script, current code, Black/other:             ", round(current.msa$ratio[["black"]], 3), "\n\n")
cat("                                   current   plan\n")
cat("Ratio used inside counties          ", round(current.msa$brfss.shares[["black"]] / current.msa$brfss.shares[["other"]], 3), "   ", round(R.black, 3), "\n")
cat("MSA Black/other                     ", round(current.msa$ratio[["black"]], 3), "   ", round(plan.msa$ratio[["black"]], 3), "\n")
cat("Whole-state test (BRFSS", round(brfss.black.other.ratio, 3), ")      ", round(current.state$ratio[["black"]], 3), "   ",
    round(run.current.code(STATE, plan.shares, show = FALSE)$ratio[["black"]], 3), "\n")
cat("Current is too high by x", round(current.msa$ratio[["black"]] / plan.msa$ratio[["black"]], 2), "\n")
