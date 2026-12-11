# ****************************************************************************************************
# PROOF OF CONCEPT: DOES THE MSM RACE RISK-RATIO LIKELIHOOD GIVE BACK BRFSS? ----
# ****************************************************************************************************
# get.best.guess.msm.proportions() builds MSA proportions MSM by race that are consistent with BRFSS:
# it solves for within-county race shares so that the whole state reproduces BRFSS's state ratios.
# Here those MSA proportions play the part of a simulation's output. If the likelihood's map
# (MSA ratios -> state ratios) is right, it should turn them back into BRFSS's state ratios.
#
# CHECKS
#   1. Mean vs the BRFSS targets get.best.guess.msm.proportions() was built from (manager values,
#      geometric mean over years). Should agree to about 0.1% (that function's convergence tolerance).
#   2. Table lookup vs exact inversion (interpolation error).
#   3. Mean vs the BRFSS manager values, year by year, with z-scores from the likelihood's variance
#      (BRFSS sampling error only).
#   4. Profile: scale the pseudo-simulation's MSA ratios up and down; the log-likelihood should peak near 1.
#
# USAGE: run from inside jheem_analyses. Needs a syphilis manager with proportion.msm.n.eff. Nothing is saved.
# ****************************************************************************************************

suppressMessages({library(jheem2); library(locations)})

MSA <- "C.12580"   # Baltimore MSA
DEFAULT.POPULATION.YEARS <- 2010

load("../../cached/data-managers/syphilis.manager.rdata/syphilis-manager-v2026.12.10/syphilis.manager.rdata")
SURVEILLANCE.MANAGER <- syphilis.manager
load("../../cached/data-managers/census.manager.rdata/census-manager-v2026.11.05/census.manager.rdata")
CENSUS.MANAGER <- census.manager
CENSUS.AGES <- as.character(sort(parse.age.strata.names(CENSUS.MANAGER$ontologies$single.year.age.census$age)$lower))

source("commoncode/cache_object_for_version_functions.R")
source("applications/SHIELD/R/shield_msm_proportions.R")
source("applications/SHIELD/R/shield_prop_msm_rr_likelihood_helpers.R")

RACES <- c("black", "hispanic", "other")
spec.meta <- list(dim.names = list(race = RACES))

# ---- SET UP THE LIKELIHOOD (what get.data.function does) ----
t0 <- Sys.time()
setup <- prop.msm.rr.setup(MSA)
cat(sprintf("Setup: %.1f s. States: %s. BRFSS observations: %d\n",
            as.numeric(difftime(Sys.time(), t0, units = "secs")),
            paste(names(setup$state.ds), collapse = ", "), nrow(setup$obs)))

# ---- PSEUDO-SIMULATION: BRFSS-consistent MSA proportions from get.best.guess.msm.proportions ----
# counts by age x race, then adults only (the likelihood's population: men PROP.MSM.RR.MIN.AGE and over)
n.msm <- get.best.guess.msm.proportions(MSA, spec.meta, keep.age = TRUE, keep.race = TRUE, return.proportions = FALSE)
males <- get.msm.males.by.county.age.race(get.contained.locations(MSA, "county"), DEFAULT.POPULATION.YEARS, RACES)
males <- apply(males, c("age", "race"), sum)
adult <- parse.age.strata.names(dimnames(n.msm)$age)$lower >= PROP.MSM.RR.MIN.AGE
msa.p <- colSums(n.msm[adult, RACES, drop = FALSE]) / colSums(males[dimnames(n.msm)$age[adult], RACES, drop = FALSE])
msa.log <- log(msa.p[PROP.MSM.RR.RACES] / msa.p[PROP.MSM.RR.REFERENCE])
cat("\nPseudo-simulation MSA ratios:", round(exp(msa.log), 3), "\n")

years <- sort(unique(setup$obs$year))
sim.p <- matrix(msa.p, nrow = length(years), ncol = 3, byrow = TRUE, dimnames = list(as.character(years), RACES))

# ---- CHECK 1: mean vs the BRFSS targets the best guess was built from ----
brfss <- SURVEILLANCE.MANAGER$pull(outcome = "proportion.msm", sources = "brfss",
                                   keep.dimensions = c("year", "location", "race"))
brfss <- apply(brfss, c("year", "location", "race"), mean, na.rm = TRUE)
cat("\nCHECK 1: likelihood mean vs BRFSS targets used by get.best.guess.msm.proportions\n")
for (st in names(setup$state.ds))
{
    targets <- get.brfss.msm.race.ratio.targets(brfss, st)$ratios[PROP.MSM.RR.RACES]
    mu.lookup <- exp(prop.msm.rr.lookup(setup$map, msa.log)[paste(st, PROP.MSM.RR.RACES, sep = ".")])
    print(round(rbind(brfss.target = targets, likelihood.mean = mu.lookup,
                      pct.diff = 100 * (mu.lookup / targets - 1)), 4))
}

# ---- CHECK 2: table lookup vs exact inversion ----
exact <- prop.msm.rr.exact.mean(setup$msa.d, setup$state.ds, msa.log)
lookup <- prop.msm.rr.lookup(setup$map, msa.log)
cat("\nCHECK 2: max |lookup - exact| on the log scale at the pseudo-simulation:", signif(max(abs(lookup - exact)), 3), "\n")
set.seed(1)
pts <- matrix(runif(400, -1.5, 1.5), ncol = 2)
errs <- apply(pts, 1, function(x) max(abs(prop.msm.rr.lookup(setup$map, x) -
                                            prop.msm.rr.exact.mean(setup$msa.d, setup$state.ds, x))))
cat("         max over 200 random points (MSA ratios 0.22 to 4.5):", signif(max(errs), 3), "\n")

# ---- CHECK 3: mean vs BRFSS, year by year ----
mu <- prop.msm.rr.mean(setup, sim.p)
sd.samp <- sqrt(diag(setup$sigma))  # sampling error only
tab <- data.frame(setup$obs[, c("state", "year", "race")],
                  brfss = round(exp(setup$obs$y), 3), mean = round(exp(mu), 3),
                  sd.samp = round(sd.samp, 3),
                  z = round((setup$obs$y - mu) / sd.samp, 2))
cat("\nCHECK 3: year-by-year comparison with BRFSS (sd on the log scale)\n")
print(tab, row.names = FALSE)
for (r in PROP.MSM.RR.RACES)
{
    rows <- setup$obs$race == r
    w <- 1 / diag(setup$sigma)[rows]
    cat(sprintf("  %s: precision-weighted mean BRFSS ratio %.3f vs likelihood mean %.3f\n",
                r, exp(sum(w * setup$obs$y[rows]) / sum(w)), exp(mean(mu[rows]))))
}

# ---- CHECK 4: profile of the log-likelihood over a scale on the MSA ratios ----
loglik <- function(scale.black, scale.hisp)
{
    p <- sim.p
    p[, "black"] <- p[, "black"] * scale.black
    p[, "hispanic"] <- p[, "hispanic"] * scale.hisp
    resid <- setup$obs$y - prop.msm.rr.mean(setup, p)
    mvtnorm::dmvnorm(resid, sigma = setup$sigma, log = TRUE)
}
scales <- exp(seq(log(0.5), log(2), length.out = 61))
prof.b <- sapply(scales, function(s) loglik(s, 1))
prof.h <- sapply(scales, function(s) loglik(1, s))
cat("\nCHECK 4: scale on the pseudo-simulation's MSA ratio that maximizes the log-likelihood\n")
cat(sprintf("  black: %.3f   hispanic: %.3f   (1 = the BRFSS-consistent best guess)\n",
            scales[which.max(prof.b)], scales[which.max(prof.h)]))
cat(sprintf("  log-likelihood drop at x0.8 / x1.25 (black): %.1f / %.1f\n",
            max(prof.b) - loglik(0.8, 1), max(prof.b) - loglik(1.25, 1)))

# ---- SPEED ----
t0 <- Sys.time(); for (k in 1:1000) prop.msm.rr.mean(setup, sim.p)
cat(sprintf("\nMean computation: %.3f ms per simulation\n", as.numeric(difftime(Sys.time(), t0, units = "secs"))))
