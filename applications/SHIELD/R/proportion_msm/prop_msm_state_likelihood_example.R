# ****************************************************************************************************
# PROPORTION MSM LIKELIHOOD, STATE VERSION: STEP-BY-STEP EXAMPLE ----
# ****************************************************************************************************
# Follows the likelihood in shield_likelihoods_prop_msm_state_pk.R one step at a time and prints every number.
#
# THE IDEA IN ONE LINE
#   Each year, the simulation gives a Black/other ratio for Baltimore and BRFSS gives one for Maryland.
#   We turn Baltimore's ratio into a Maryland ratio, then compare it with BRFSS in the same year.
#
# PART A. Toy example with two made-up counties: why Baltimore's ratio is not Maryland's ratio
# PART B. Baltimore, real data:
#   STEP 1. The simulation: Black/other ratio in the Baltimore MSA, each year
#   STEP 2. Geography factor of the Baltimore MSA
#   STEP 3. Geography factor of Maryland
#   STEP 4. Translation and projected Maryland ratio, each year
#   STEP 5. BRFSS for Maryland, each year, and the size of the errors
#   STEP 6. Comparison: log-likelihood
#   STEP 7. Total part: model vs Emory
#   STEP 8. Check against the real functions
#
# USAGE
#   Run from inside jheem_analyses. Takes about half a minute. Nothing is saved.
#   STEP 1 uses made-up simulation numbers. To use a real simulation, see the lines marked "REAL SIMULATION".
# ****************************************************************************************************

# jheem2 from the dev source, as shield_source_code.R does (the installed package can be older)
pkgload::load_all("../jheem2", export_all = TRUE, helpers = FALSE, quiet = TRUE)
library(locations)


# ****************************************************************************************************
# PART A. TOY EXAMPLE: TWO MADE-UP COUNTIES ----
# A city and a suburb. Inside each county, Black and other men have EXACTLY the same MSM share
# (the county's Emory share). So inside every county the Black/other ratio is 1.
# But Black men live mostly in the city, where the share is higher.
# ****************************************************************************************************
cat("\n==================== PART A. TOY EXAMPLE ====================\n")
toy <- data.frame(county = c("city", "suburb"),
                  emory  = c(0.08, 0.03),          # share of men who are MSM in the county
                  black  = c(100000, 20000),       # Black men
                  other  = c(50000, 200000))       # other men
print(toy, row.names = FALSE)

# 1. Black men: average share over where they live = (100000 x 0.08 + 20000 x 0.03) / 120000
black.share <- sum(toy$black * toy$emory) / sum(toy$black)
# 2. other men: average share over where they live = (50000 x 0.08 + 200000 x 0.03) / 250000
other.share <- sum(toy$other * toy$emory) / sum(toy$other)
cat("\nBlack men, share MSM over both counties:", round(black.share, 4), "\n")
cat("Other men, share MSM over both counties:", round(other.share, 4), "\n")
cat("Black/other over both counties:          ", round(black.share / other.share, 2),
    "  <- even though it is 1 inside each county\n")
cat("\nThis number is the GEOGRAPHY FACTOR: the ratio an area shows only because of where each race lives.\n")
cat("  If the MSA were the city alone: geography factor = 1 (one county, same share for both races)\n")
cat("  If the state is city + suburb:  geography factor =", round(black.share / other.share, 2), "\n")
cat("  translation = state factor / MSA factor =", round(black.share / other.share, 2), "/ 1\n")
cat("  If the simulation says Black/other = 0.9 in the city, the state would show 0.9 x",
    round(black.share / other.share, 2), "=", round(0.9 * black.share / other.share, 2), "\n")


# ****************************************************************************************************
# PART B. BALTIMORE, REAL DATA ----
# ****************************************************************************************************
MSA   <- "C.12580"   # Baltimore MSA
SHARED.SD <- 0.2     # shared error, same as race.shared.sd in the likelihood's settings
STATE <- "MD"        # the Baltimore MSA lies entirely in Maryland: one state, weight 1

load("cached/data-managers/syphilis.manager.rdata/syphilis-manager-v2026.12.04/syphilis.manager.rdata")
SURVEILLANCE.MANAGER <- syphilis.manager
load("cached/data-managers/census.manager.rdata/census-manager-v2026.11.05/census.manager.rdata")
CENSUS.MANAGER <- census.manager
CENSUS.AGES <- as.character(sort(parse.age.strata.names(CENSUS.MANAGER$ontologies$single.year.age.census$age)$lower))

source("applications/SHIELD/R/shield_ontology_mappings.R")
source("applications/SHIELD/R/shield_msm_proportions.R")         # only for the census helper (men by county and race)
source("applications/SHIELD/shield_likelihoods_prop_msm_state_pk.R")

# the same two helpers the likelihood uses inside its get.data function, written out so each step can be followed
# county table: one row per county, Emory share of men who are MSM, and adult men (18+) by race
county.table <- function(counties) {
    emory <- SURVEILLANCE.MANAGER$pull(outcome = "proportion.msm", sources = "emory",
                                       dimension.values = list(year = "2011", location = counties))
    emory <- apply(emory, "location", mean, na.rm = TRUE)
    emory <- emory[is.finite(emory)]
    men <- get.msm.males.by.county.age.race(names(emory), 2010, c("black", "hispanic", "other"))
    adult <- parse.age.strata.names(dimnames(men)$age)$lower >= 18
    men <- apply(men[, adult, , drop = FALSE], c("location", "race"), sum)
    data.frame(county = rownames(men), emory = emory[rownames(men)],
               black = men[, "black"], hispanic = men[, "hispanic"], other = men[, "other"], row.names = NULL)
}
# geography factor: race ratio the area would show if, inside every county, all races had the county's Emory share
geography.factor <- function(tab) {
    average.emory <- function(men) sum(men * tab$emory) / sum(men)
    c(black    = average.emory(tab$black)    / average.emory(tab$other),
      hispanic = average.emory(tab$hispanic) / average.emory(tab$other))
}


# ****************************************************************************************************
# STEP 1. THE SIMULATION: BLACK/OTHER RATIO IN THE BALTIMORE MSA, EACH YEAR (men 15+) ----
# share MSM = msm / (msm + heterosexual_male), for each race; ratio = Black share / other share
#
# MADE-UP NUMBERS below: the Black share rises a little each year, the others stay flat.
# REAL SIMULATION: replace the 'sim.share' lines with
#   pop <- sim$get("population", keep.dimensions = c("year", "race", "sex"),
#                  dimension.values = list(year = as.character(c(2011, 2014:2024)), age = ADULT.AGES,
#                                          sex = c("msm", "heterosexual_male")),
#                  drop.single.sim.dimension = TRUE)
#   sim.share <- pop[, , "msm"] / (pop[, , "msm"] + pop[, , "heterosexual_male"])
# ****************************************************************************************************
cat("\n==================== STEP 1. SIMULATION (MADE-UP NUMBERS) ====================\n")
years <- as.character(c(2011, 2014:2024))
sim.share <- cbind(black    = 0.050 * (1 + 0.02 * (as.numeric(years) - 2019)),
                   hispanic = 0.045,
                   other    = 0.0443)
rownames(sim.share) <- years
sim.msa.ratio <- sim.share[, c("black", "hispanic")] / sim.share[, "other"]
print(data.frame(year = years, round(sim.share, 4),
                 black.ratio = round(sim.msa.ratio[, "black"], 3),
                 hispanic.ratio = round(sim.msa.ratio[, "hispanic"], 3)), row.names = FALSE)


# ****************************************************************************************************
# STEP 2. GEOGRAPHY FACTOR OF THE BALTIMORE MSA ----
# Same as the toy example, with the MSA's real counties: Emory share and adult men by race in each county
# ****************************************************************************************************
cat("\n==================== STEP 2. GEOGRAPHY FACTOR: BALTIMORE MSA ====================\n")
msa.table <- county.table(get.contained.locations(MSA, "county"))
msa.table$name <- get.location.name(msa.table$county)
print(msa.table[, c("county", "name", "emory", "black", "hispanic", "other")], row.names = FALSE)

geo.msa <- geography.factor(msa.table)
cat("\nEmory share averaged over where Black men live:", round(sum(msa.table$black * msa.table$emory) / sum(msa.table$black), 4), "\n")
cat("Emory share averaged over where other men live:", round(sum(msa.table$other * msa.table$emory) / sum(msa.table$other), 4), "\n")
cat("Geography factor Baltimore MSA:  Black =", round(geo.msa[["black"]], 3),
    "  Hispanic =", round(geo.msa[["hispanic"]], 3), "\n")


# ****************************************************************************************************
# STEP 3. GEOGRAPHY FACTOR OF MARYLAND ----
# The same calculation over all Maryland counties
# ****************************************************************************************************
cat("\n==================== STEP 3. GEOGRAPHY FACTOR: MARYLAND ====================\n")
state.table <- county.table(get.contained.locations(STATE, "county"))
state.table$name <- get.location.name(state.table$county)
state.table$in.msa <- state.table$county %in% msa.table$county
print(state.table[order(-state.table$black), c("name", "in.msa", "emory", "black", "hispanic", "other")], row.names = FALSE)

geo.state <- geography.factor(state.table)
cat("\nGeography factor Maryland:  Black =", round(geo.state[["black"]], 3),
    "  Hispanic =", round(geo.state[["hispanic"]], 3), "\n")


# ****************************************************************************************************
# STEP 4. TRANSLATION AND PROJECTED MARYLAND RATIO, EACH YEAR ----
# translation = Maryland factor / Baltimore factor   (take out Baltimore's geography, put in Maryland's)
# projected Maryland ratio = simulated Baltimore ratio x translation   (the translation is the same every year)
# ****************************************************************************************************
cat("\n==================== STEP 4. PROJECTED MARYLAND RATIO ====================\n")
translation <- geo.state / geo.msa
cat("Translation:  Black =", round(geo.state[["black"]], 3), "/", round(geo.msa[["black"]], 3), "=", round(translation[["black"]], 3),
    "   Hispanic =", round(geo.state[["hispanic"]], 3), "/", round(geo.msa[["hispanic"]], 3), "=", round(translation[["hispanic"]], 3), "\n\n")
projected <- sweep(sim.msa.ratio, 2, translation[colnames(sim.msa.ratio)], "*")     # year x race
print(data.frame(year = years,
                 sim.black = round(sim.msa.ratio[, "black"], 3), projected.black = round(projected[, "black"], 3),
                 sim.hispanic = round(sim.msa.ratio[, "hispanic"], 3), projected.hispanic = round(projected[, "hispanic"], 3)),
      row.names = FALSE)


# ****************************************************************************************************
# STEP 5. BRFSS FOR MARYLAND, EACH YEAR, AND THE SIZE OF THE ERRORS ----
# 1. each year: BRFSS ratio = Black share / other share
# 2. errors (log scale):
#    BRFSS noise  = how much one state's yearly ratio jumps from year to year (median over states); new every year
#    shared error = 0.2; the same in every year (identity vs behavior, the geography assumption)
# ****************************************************************************************************
cat("\n==================== STEP 5. BRFSS FOR MARYLAND ====================\n")
b <- SURVEILLANCE.MANAGER$pull(outcome = "proportion.msm", sources = "brfss",
                               dimension.values = list(sex = "male", location = STATE),
                               keep.dimensions = c("year", "race"))
b <- apply(b, c("year", "race"), mean, na.rm = TRUE)
b <- b[!is.na(b[, "other"]), ]
brfss.ratio <- b[, c("black", "hispanic")] / b[, "other"]                         # year x race
print(data.frame(year = rownames(b), round(b, 4),
                 black.ratio = round(brfss.ratio[, "black"], 3),
                 hispanic.ratio = round(brfss.ratio[, "hispanic"], 3)), row.names = FALSE)

# BRFSS noise: for every state with 3+ years, the spread (sd) of its yearly log ratios; then the median over states
all.b <- SURVEILLANCE.MANAGER$pull(outcome = "proportion.msm", sources = "brfss",
                                   dimension.values = list(sex = "male"),
                                   keep.dimensions = c("year", "location", "race"))
all.b <- apply(all.b, c("year", "location", "race"), mean, na.rm = TRUE)     # year x state x race
noise.sd <- sapply(c(black = "black", hispanic = "hispanic"), function(r) {
    lr <- log(all.b[, , r] / all.b[, , "other"])
    lr[!is.finite(lr)] <- NA
    sds <- apply(lr[, colnames(lr) != "US"], 2, function(x) if (sum(!is.na(x)) >= 3) sd(x, na.rm = TRUE) else NA)
    median(sds, na.rm = TRUE)
})
cat("\nBRFSS noise (one year):  Black =", round(noise.sd[["black"]], 3), "  Hispanic =", round(noise.sd[["hispanic"]], 3),
    "   shared error =", SHARED.SD, "\n")
cat("Total error of one year: Black = sqrt(", round(noise.sd[["black"]], 3), "^2 + 0.2^2 ) =",
    round(sqrt(noise.sd[["black"]]^2 + 0.2^2), 3), "\n")


# ****************************************************************************************************
# STEP 6. COMPARISON: LOG-LIKELIHOOD ----
# 1. each year: error = log(projected Maryland ratio) - log(BRFSS ratio)
# 2. all years of one race are compared together (multivariate normal):
#    - BRFSS noise is different in each year (diagonal of the matrix)
#    - the shared error is the same in all years (every cell of the matrix)
#    so the years do not count as fully separate evidence for the shared part
# 3. Black and Hispanic log-likelihoods are added up
# ****************************************************************************************************
cat("\n==================== STEP 6. COMPARISON WITH BRFSS ====================\n")
brfss.years <- rownames(b)
ll.race <- 0
for (r in c("black", "hispanic")) {
    error <- log(projected[brfss.years, r]) - log(brfss.ratio[, r])
    cat("\n", toupper(r), "\n")
    print(data.frame(year = brfss.years,
                     projected.md = round(projected[brfss.years, r], 3),
                     brfss.md     = round(brfss.ratio[, r], 3),
                     error        = round(error, 3)), row.names = FALSE)

    n <- length(brfss.years)
    sigma <- diag(noise.sd[[r]]^2, n) + SHARED.SD^2
    ll <- mvtnorm::dmvnorm(error, sigma = sigma, log = TRUE)
    if (r == "black") {
        cat("Error matrix (first 3 years): BRFSS noise^2 + 0.2^2 on the diagonal, 0.2^2 elsewhere\n")
        print(round(sigma[1:3, 1:3], 3))
    }
    ll.independent <- sum(dnorm(error, 0, sqrt(noise.sd[[r]]^2 + SHARED.SD^2), log = TRUE))
    cat("log-likelihood =", round(ll, 3),
        "   (if the years were treated as fully separate:", round(ll.independent, 3), ")\n")
    ll.race <- ll.race + ll
}
cat("\nRace part: log-likelihood =", round(ll.race, 3), "\n")


# ****************************************************************************************************
# STEP 7. TOTAL PART: MODEL VS EMORY ----
# share of all adult men who are MSM in the MSA in 2011, vs Emory 2011
# (made-up men: 300,000 Black, 60,000 Hispanic, 700,000 other)
# ****************************************************************************************************
cat("\n==================== STEP 7. TOTAL VS EMORY ====================\n")
men <- c(black = 300000, hispanic = 60000, other = 700000)
emory.msa   <- mean(SURVEILLANCE.MANAGER$pull(outcome = "proportion.msm", sources = "emory",
                                              dimension.values = list(year = "2011", location = MSA)), na.rm = TRUE)
model.total <- sum(men * sim.share["2011", names(men)]) / sum(men)
ll.total    <- dnorm(log(model.total), log(emory.msa), 0.1, log = TRUE)
cat("Model =", round(model.total, 4), "  Emory =", round(emory.msa, 4),
    "  z =", round((log(model.total) - log(emory.msa)) / 0.1, 2),
    "  log-lik =", round(ll.total, 3), "\n")
cat("\nWHOLE LIKELIHOOD (total + race) =", round(ll.total + ll.race, 3), "\n")


# ****************************************************************************************************
# STEP 8. CHECK AGAINST THE LIKELIHOOD ITSELF ----
# Runs the likelihood's own get.data and compute functions.
# get.data ends by asking the simulation metadata for read instructions; the specification is not loaded
# here, so a stand-in returns nothing for that one step (the stand-in simulation below does not need it).
# ****************************************************************************************************
cat("\n==================== STEP 8. CHECK ====================\n")
ADULT.AGES <- NULL
get.simulation.metadata <- function(...) list(prepare.optimized.get.instructions = function(...) NULL)
data <- proportion.msm.state.likelihood.instructions.shield$get.data.function(version = "shield", location = MSA)
print(head(data$table, 3), row.names = FALSE, digits = 3)
cat("... (", nrow(data$table), "rows: one per race and year )\n")

# a stand-in simulation with the made-up numbers above
dn <- list(year = years, race = c("black", "hispanic", "other"), sex = c("msm", "heterosexual_male"))
pop.array <- array(0, sapply(dn, length), dn)
for (r in dn$race) {
    pop.array[, r, "msm"]               <- men[[r]] * sim.share[, r]
    pop.array[, r, "heterosexual_male"] <- men[[r]] * (1 - sim.share[, r])
}
fake.sim <- list(optimized.get = function(instr) pop.array)
ll.function <- proportion.msm.state.likelihood.instructions.shield$compute.function(sim = fake.sim, data = data, log = TRUE, weights = 1)
cat("\nLikelihood function log-likelihood =", round(ll.function, 3),
    "   by hand =", round(ll.total + ll.race, 3), "\n")
