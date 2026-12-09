# ****************************************************************************************************
# PROPORTION MSM RACE RISK-RATIO LIKELIHOOD (SHIELD) ----
# ****************************************************************************************************
# Compares the model's MSM race risk ratios (Black / other, Hispanic / other) with BRFSS at the STATE level,
# where BRFSS's sampling error is known, instead of turning BRFSS into an MSA target.
#
# The model projects ratios for an MSA. A map built only from fixed data (Emory county proportion MSM and
# census men by county and race) turns them into the state ratios they imply:
#   1. Assume the within-county ratios (theta = Black/other, phi = Hispanic/other) are the same in every county.
#   2. Inside county i:  p_other_i = p_i n_i / (theta b_i + phi h_i + o_i),  p_black_i = theta p_other_i, ...
#   3. A region's ratio = (race-weighted mean of p_other_i) / (other-weighted mean) x theta  (same for phi).
#   4. F(theta, phi) = the MSA's ratios, G(theta, phi) = the state's ratios.
#   5. Mean for a simulation = G(F^-1(simulated MSA ratios)): find the theta, phi that give the model's MSA
#      ratios, then the state ratios they imply. No value of theta or phi is assumed.
# Only relative Emory values across counties matter (a common factor cancels).
#
# Likelihood, on log ratios, all years and states at once:
#   y ~ MVN( log mu(sim), (Sigma.samp + Sigma.struct) / weight )
#   Sigma.samp:   BRFSS sampling variance (delta method, Kish effective n), per state-year:
#                 Var(log p_x) = (1 - p_x) / (n.eff_x p_x);  the two ratios share the 'other' term (covariance)
#   Sigma.struct: error in the map itself (ratios that differ between counties, sd PROP.MSM.RR.TAU on the
#                 log scale; optionally county-specific Emory error). Estimated once by Monte Carlo. It is the
#                 same in every year, so it is added to every pair of years (it is a fixed bias, not noise).
#
# Everything but a table lookup is done once, in get.data.function: the map is tabulated on a grid of
# MSA log ratios, and the covariance matrix is fixed. compute.function only interpolates and evaluates the
# multivariate normal density.
#
# Inputs: BRFSS microdata summary cached by inputs/input_cache_brfss_msm_race_summary.R
#         ("brfss.msm.race.summary"; unrounded proportions and Kish effective sample sizes)
# Needs:  SURVEILLANCE.MANAGER, CENSUS.MANAGER, CENSUS.AGES and the helpers in R/shield_msm_proportions.R
#         (get.msm.males.by.county.age.race). Does NOT use get.best.guess.msm.proportions().
#
# Not added to any stage yet. To use it, source this file after shield_likelihoods.R and add, e.g.:
#   join.likelihood.instructions(prop.msm.rr.likelihood.instructions,
#                                additional.weights = untempered(1, STAGE.2.WEIGHT))
# Proof of concept: tests/prop_msm_rr_likelihood_poc.R
# ****************************************************************************************************

## SETTINGS ----
PROP.MSM.RR.YEARS        <- 2014:2024 # BRFSS years compared (years a state did not ask are skipped)
PROP.MSM.RR.EMORY.YEAR   <- 2011      # Emory county proportion MSM (the only county year in the manager)
PROP.MSM.RR.CENSUS.YEARS <- 2010      # census men by county and race (= DEFAULT.POPULATION.YEARS)
PROP.MSM.RR.MIN.AGE      <- 13        # men this age and over (Emory's denominator, as in get.best.guess.msm.proportions)
PROP.MSM.RR.MIN.N.MSM    <- 5         # drop a state-year-race with fewer MSM respondents (delta method breaks down)
PROP.MSM.RR.TAU          <- 0.25      # sd of log within-county ratios between counties (structural error)
PROP.MSM.RR.EMORY.SD     <- 0         # sd of county-specific log error in Emory (0 = none; common error cancels)
PROP.MSM.RR.N.MC         <- 2000      # Monte Carlo draws for the structural covariance
PROP.MSM.RR.GRID         <- seq(-2.5, 2.5, length.out = 101) # MSA log ratios tabulated (ratios ~0.08 to ~12)
PROP.MSM.RR.RACES        <- c("black", "hispanic")           # compared with the reference race
PROP.MSM.RR.REFERENCE    <- "other"

## prop.msm.rr.county.data ----
# One row per county: Emory proportion MSM (p) and adult men by race (b, h, o).
# Counties without Emory or census data are dropped (an error if require.all).
prop.msm.rr.county.data <- function(counties, require.all = FALSE)
{
    p <- SURVEILLANCE.MANAGER$pull(outcome = "proportion.msm",
                                   dimension.values = list(year = PROP.MSM.RR.EMORY.YEAR, location = counties),
                                   sources = "emory")
    if (is.null(p))
        stop("prop.msm.rr: no Emory proportion MSM for these counties")
    p <- apply(p, "location", mean, na.rm = TRUE)
    p <- p[!is.na(p) & p > 0]

    males <- get.msm.males.by.county.age.race(names(p), PROP.MSM.RR.CENSUS.YEARS,
                                              c(PROP.MSM.RR.RACES, PROP.MSM.RR.REFERENCE))
    adult <- parse.age.strata.names(dimnames(males)$age)$lower >= PROP.MSM.RR.MIN.AGE
    men <- apply(males[, adult, , drop = FALSE], c("location", "race"), sum)

    kept <- intersect(names(p), rownames(men))
    if (require.all && !setequal(kept, counties))
        stop(paste0("prop.msm.rr: missing Emory or census data for counties: ",
                    paste(setdiff(counties, kept), collapse = ", ")))
    data.frame(p = p[kept], b = men[kept, "black"], h = men[kept, "hispanic"], o = men[kept, "other"],
               row.names = kept)
}

## prop.msm.rr.regional ----
# A region's log ratios (Black/other, Hispanic/other). theta and phi may be one value or one per county.
prop.msm.rr.regional <- function(d, theta, phi, p = d$p)
{
    w  <- p * (d$b + d$h + d$o) / (theta * d$b + phi * d$h + d$o)
    po <- sum(w * d$o) / sum(d$o)
    c(black    = log(sum(theta * w * d$b) / sum(d$b) / po),
      hispanic = log(sum(phi   * w * d$h) / sum(d$h) / po))
}

## prop.msm.rr.invert ----
# Finds log(theta, phi) such that region d has the given log ratios (Newton's method on the log scale).
prop.msm.rr.invert <- function(d, target, start = target, tol = 1e-10, max.iter = 100)
{
    f <- function(u) prop.msm.rr.regional(d, exp(u[1]), exp(u[2])) - target
    u <- start
    for (i in 1:max.iter)
    {
        r <- f(u)
        if (max(abs(r)) < tol)
            return(u)
        h <- 1e-6
        J <- cbind((f(u + c(h, 0)) - f(u - c(h, 0))) / (2 * h),
                   (f(u + c(0, h)) - f(u - c(0, h))) / (2 * h))
        step <- solve(J, r)
        step <- step * min(1, 1 / max(abs(step))) # damp big steps
        u <- u - step
    }
    warning("prop.msm.rr.invert: did not converge")
    u
}

## prop.msm.rr.exact.mean ----
# Exact log mu: the state log ratios implied by MSA log ratios (no table).
prop.msm.rr.exact.mean <- function(msa.d, state.ds, msa.log.ratios)
{
    u <- prop.msm.rr.invert(msa.d, msa.log.ratios)
    unlist(lapply(state.ds, function(s) prop.msm.rr.regional(s, exp(u[1]), exp(u[2]))))
}

## prop.msm.rr.build.map ----
# Tabulates the exact mean over a grid of MSA log ratios: array [black x hispanic x (state, race)].
prop.msm.rr.build.map <- function(msa.d, state.ds, grid = PROP.MSM.RR.GRID)
{
    out.names <- paste(rep(names(state.ds), each = 2), PROP.MSM.RR.RACES, sep = ".")
    map <- array(NA_real_, dim = c(length(grid), length(grid), length(out.names)),
                 dimnames = list(NULL, NULL, out.names))
    u <- c(grid[1], grid[1])
    for (i in seq_along(grid))
    {
        row.start <- u
        for (j in seq_along(grid))
        {
            u <- prop.msm.rr.invert(msa.d, c(grid[i], grid[j]), start = if (j == 1) row.start else u)
            if (j == 1) first.in.row <- u
            map[i, j, ] <- unlist(lapply(state.ds, function(s) prop.msm.rr.regional(s, exp(u[1]), exp(u[2]))))
        }
        u <- first.in.row # warm start for the next row
    }
    list(grid = grid, values = map)
}

## prop.msm.rr.lookup ----
# Bilinear interpolation of the tabulated map; MSA log ratios outside the grid are clamped to its edge.
prop.msm.rr.lookup <- function(map, msa.log.ratios)
{
    g <- map$grid
    x <- min(max(msa.log.ratios[1], g[1]), g[length(g)])
    y <- min(max(msa.log.ratios[2], g[1]), g[length(g)])
    i <- min(findInterval(x, g), length(g) - 1)
    j <- min(findInterval(y, g), length(g) - 1)
    tx <- (x - g[i]) / (g[i + 1] - g[i])
    ty <- (y - g[j]) / (g[j + 1] - g[j])
    v <- map$values
    (1 - tx) * (1 - ty) * v[i, j, ] + tx * (1 - ty) * v[i + 1, j, ] +
        (1 - tx) * ty * v[i, j + 1, ] + tx * ty * v[i + 1, j + 1, ]
}

## prop.msm.rr.structural.covariance ----
# Monte Carlo: give every county its own theta, phi (and optionally Emory error), compute the true MSA and
# state ratios, push the true MSA ratios through the map, and take the covariance of (true - mapped) state ratios.
prop.msm.rr.structural.covariance <- function(msa.counties, state.counties, all.d, map, center.log,
                                              tau = PROP.MSM.RR.TAU, emory.sd = PROP.MSM.RR.EMORY.SD,
                                              n.mc = PROP.MSM.RR.N.MC, seed = 1234)
{
    if (tau == 0 && emory.sd == 0)
        return(matrix(0, dim(map$values)[3], dim(map$values)[3]))
    set.seed(seed)
    n <- nrow(all.d)
    errs <- t(sapply(1:n.mc, function(k) {
        theta <- exp(center.log[1] + rnorm(n, 0, tau))
        phi   <- exp(center.log[2] + rnorm(n, 0, tau))
        p     <- all.d$p * exp(rnorm(n, 0, emory.sd))
        names(theta) <- names(phi) <- names(p) <- rownames(all.d)
        sub <- function(cs) prop.msm.rr.regional(all.d[cs, ], theta[cs], phi[cs], p[cs])
        true.msa   <- sub(msa.counties)
        true.state <- unlist(lapply(state.counties, sub))
        true.state - prop.msm.rr.lookup(map, true.msa)
    }))
    cov(errs)
}

## prop.msm.rr.brfss ----
# BRFSS observations for the given states and years: log ratios and the pieces of their sampling variance.
prop.msm.rr.brfss <- function(states, years = PROP.MSM.RR.YEARS)
{
    s <- get.cached.object.for.version(name = "brfss.msm.race.summary", version = 'shield')
    s <- s[s$location %in% states & s$year %in% years, ]
    obs <- list()
    for (st in states) for (yr in years)
    {
        x <- s[s$location == st & s$year == yr, ]
        rownames(x) <- x$race
        if (!all(c(PROP.MSM.RR.RACES, PROP.MSM.RR.REFERENCE) %in% x$race) ||
            x[PROP.MSM.RR.REFERENCE, "n.msm"] < PROP.MSM.RR.MIN.N.MSM)
            next
        V <- (1 - x$p) / (x$n.eff * x$p)
        names(V) <- x$race
        for (r in PROP.MSM.RR.RACES)
        {
            if (x[r, "n.msm"] < PROP.MSM.RR.MIN.N.MSM)
                next
            obs[[length(obs) + 1]] <- data.frame(state = st, year = yr, race = r,
                                                 y = log(x[r, "p"] / x[PROP.MSM.RR.REFERENCE, "p"]),
                                                 v.race = V[[r]], v.ref = V[[PROP.MSM.RR.REFERENCE]])
        }
    }
    if (length(obs) == 0)
        stop(paste0("prop.msm.rr: no usable BRFSS data for ", paste(states, collapse = ", ")))
    do.call(rbind, obs)
}

## prop.msm.rr.setup ----
# Everything the likelihood needs for one MSA, built once. Also used directly by the proof of concept.
prop.msm.rr.setup <- function(location, years = PROP.MSM.RR.YEARS, tau = PROP.MSM.RR.TAU,
                              emory.sd = PROP.MSM.RR.EMORY.SD)
{
    msa.counties <- locations::get.contained.locations(location, "county")
    states <- locations::get.overlapping.locations(location, "state")

    msa.d <- prop.msm.rr.county.data(msa.counties, require.all = TRUE)
    state.ds <- lapply(states, function(st) prop.msm.rr.county.data(locations::get.contained.locations(st, "county")))
    names(state.ds) <- states
    all.d <- do.call(rbind, unname(state.ds)) # states do not overlap, and they hold every MSA county
    if (!all(rownames(msa.d) %in% rownames(all.d)))
        stop("prop.msm.rr: some MSA counties are missing from their states' county data")

    map <- prop.msm.rr.build.map(msa.d, state.ds)

    # BRFSS observations, in a fixed order
    obs <- prop.msm.rr.brfss(states, years)
    obs$key <- paste(obs$state, obs$race, sep = ".")

    # sampling covariance: same state-year only; same race -> V_race + V_ref, other race -> V_ref
    same.sy <- outer(paste(obs$state, obs$year), paste(obs$state, obs$year), "==")
    sigma.samp <- same.sy * outer(obs$v.ref, rep(1, nrow(obs)))
    diag(sigma.samp) <- obs$v.race + obs$v.ref

    # structural covariance, centered on the within-county ratios that reproduce the pooled BRFSS ratios
    # of the state holding most of the MSA's men
    msa.men.by.state <- sapply(states, function(st)
        sum(as.matrix(msa.d[intersect(rownames(msa.d), rownames(state.ds[[st]])), c("b", "h", "o")])))
    main.state <- states[which.max(msa.men.by.state)]
    pooled <- tapply(obs$y[obs$state == main.state], obs$race[obs$state == main.state], mean)[PROP.MSM.RR.RACES]
    center.log <- prop.msm.rr.invert(state.ds[[main.state]], pooled)
    S <- prop.msm.rr.structural.covariance(rownames(msa.d), lapply(state.ds, rownames), all.d, map,
                                           center.log, tau = tau, emory.sd = emory.sd)
    sigma.struct <- S[obs$key, obs$key, drop = FALSE]

    list(msa.d = msa.d, state.ds = state.ds, map = map, obs = obs,
         sigma.samp = sigma.samp, sigma.struct = sigma.struct, sigma = sigma.samp + sigma.struct,
         center.log = center.log, main.state = main.state)
}

## prop.msm.rr.mean ----
# log mu for every BRFSS observation, given the model's MSA proportions MSM by year x race.
prop.msm.rr.mean <- function(setup, sim.p)
{
    years <- unique(setup$obs$year)
    mu <- numeric(nrow(setup$obs))
    for (yr in years)
    {
        p <- sim.p[as.character(yr), ]
        msa.log <- log(p[PROP.MSM.RR.RACES] / p[PROP.MSM.RR.REFERENCE])
        state.log <- prop.msm.rr.lookup(setup$map, msa.log)
        rows <- setup$obs$year == yr
        mu[rows] <- state.log[setup$obs$key[rows]]
    }
    mu
}

## prop.msm.rr.likelihood.instructions ----
prop.msm.rr.likelihood.instructions <-
    create.custom.likelihood.instructions(
        name = "prop.msm.rr.likelihood",
        compute.function = function(sim, data, weights, log = T) {
            vals <- sim$optimized.get(data$get.instr) # year x race: proportion MSM among men
            if (any(!is.finite(vals)) || any(vals <= 0))
                return(if (log) -Inf else 0)
            resid <- data$setup$obs$y - prop.msm.rr.mean(data$setup, vals)
            sigma <- data$setup$sigma / weights
            total.logp <- mvtnorm::dmvnorm(x = resid, mean = rep(0, length(resid)), sigma = sigma, log = TRUE)
            if (log) total.logp else exp(total.logp)
        },
        # Runs ONCE per version x location; the result is handed to compute.function as `data`.
        get.data.function = function(version, location) {
            sim.meta <- get.simulation.metadata(version = version, location = location)
            setup <- prop.msm.rr.setup(location)
            get.instr <- sim.meta$prepare.optimized.get.instructions(
                outcome                   = "proportion.msm",
                dimension.values          = list(year = sort(unique(setup$obs$year))),
                keep.dimensions           = c("year", "race"),
                drop.single.sim.dimension = TRUE
            )
            list(get.instr = get.instr, setup = setup)
        },
        weights = 1
    )
