# Estimate race-stratified proportions MSM for an MSA
#
# Known:
#   P_cr     male population in county c, race r
#   M_c      proportion MSM among men in county c (all races)
#   M_{s,r}  proportion MSM among men of race r in state s
#   which counties belong to the MSA
#
# Approach (indirect standardization, done separately for each state s):
#
#   1. Observed MSM in the MSA's part of state s, from county data:
#        O_s = sum_{c in MSA, c in s} M_c * P_c
#
#   2. Expected MSM there if it had the state's race-specific rates:
#        E_s = sum_r M_{s,r} * P_{MSA in s, r}
#
#   3. Urban adjustment k_s = O_s / E_s, applied to every race:
#        M_{MSA in s, r} = k_s * M_{s,r}
#
#   4. Combine states by population:
#        M_{MSA,r} = sum_s M_{MSA in s, r} * P_{MSA in s, r} / sum_s P_{MSA in s, r}
#
# This keeps each state's race ratios and uses the county data only to raise
# or lower the overall level for the MSA (e.g. higher MSM in urban counties).
# Because E_s uses the MSA's own racial makeup, differences in racial makeup
# between the MSA and the state do not leak into k_s.
#
# Assumption: within a state, the ratio of MSM proportions between races is
# the same in the MSA as in the state overall.
#
# A county-by-county version (raking) is in
# inputs/retired/input_estimate_msm_proportions_by_race_msa_raking.R.
# It was judged unnecessary because the inputs are rounded to 0.01.


# county.pop:     matrix [county x race] of male population (at least the MSA counties)
# county.msm:     named vector [county] of proportion MSM (all races)
# county.state:   named character vector [county] giving each county's state
# state.race.msm: matrix [state x race] of proportion MSM by race
# msa.counties:   character vector of counties in the MSA
#
# Returns a list with
#   msa:     named vector [race] of estimated proportion MSM in the MSA
#   msa.pop: named vector [race] of MSA male population
#   by.state: data.frame with one row per state: the observed and expected
#             MSM counts, the adjustment k, and the estimated proportions
#             for that state's part of the MSA
estimate.msa.msm.by.race <- function(county.pop,
                                     county.msm,
                                     county.state,
                                     state.race.msm,
                                     msa.counties)
{
    races <- colnames(county.pop)
    if (is.null(races) || is.null(rownames(county.pop)))
        stop("county.pop must have row (county) and column (race) names")

    check.has <- function(have, need, what)
    {
        missing <- setdiff(need, have)
        if (length(missing) > 0)
            stop(what, " is missing: ", paste(missing, collapse = ", "))
    }
    check.has(rownames(county.pop), msa.counties, "county.pop")
    check.has(names(county.msm), msa.counties, "county.msm")
    check.has(names(county.state), msa.counties, "county.state")
    check.has(colnames(state.race.msm), races, "state.race.msm (races)")

    msa.states <- unique(county.state[msa.counties])
    check.has(rownames(state.race.msm), msa.states, "state.race.msm (states)")

    by.state <- lapply(msa.states, function(st) {
        cs <- msa.counties[county.state[msa.counties] == st]
        pop <- county.pop[cs, races, drop = FALSE]
        race.pop <- colSums(pop)
        rates <- state.race.msm[st, races]

        observed <- sum(county.msm[cs] * rowSums(pop))
        expected <- sum(rates * race.pop)
        if (expected <= 0) stop(st, ": expected MSM count is zero; check state.race.msm and county.pop")
        k <- observed / expected

        props <- k * rates
        if (any(props > 1)) warning(st, ": some estimated proportions MSM exceed 1")

        list(row = data.frame(state = st,
                              n.counties = length(cs),
                              observed = observed,
                              expected = expected,
                              k = k,
                              t(props),
                              check.names = FALSE),
             props = props,
             race.pop = race.pop)
    })

    props <- do.call(rbind, lapply(by.state, `[[`, 'props'))
    race.pop <- do.call(rbind, lapply(by.state, `[[`, 'race.pop'))

    msa.pop <- colSums(race.pop)
    msa <- colSums(props * race.pop) / msa.pop

    list(msa = msa,
         msa.pop = msa.pop,
         by.state = do.call(rbind, lapply(by.state, `[[`, 'row')))
}


##-----------------------------##
##-- Data pulls (TODO)       --##
##-----------------------------##

# Replace these with pulls from the data manager. Expected shapes:
#
# county.pop     <- # matrix [county x race], male population (MSA counties)
# county.msm     <- # named vector [county], proportion MSM (all races)
# county.state   <- # named character vector [county] -> state
# state.race.msm <- # matrix [state x race], proportion MSM by race
# msa.counties   <- # character vector of counties in the MSA
#
# result <- estimate.msa.msm.by.race(county.pop = county.pop,
#                                    county.msm = county.msm,
#                                    county.state = county.state,
#                                    state.race.msm = state.race.msm,
#                                    msa.counties = msa.counties)
# result$msa
# result$by.state   # check k: values far from 1 deserve a look


##-----------------------------##
##-- Self-test               --##
##-----------------------------##

# Synthetic data where every race in the MSA has exactly k times its state's
# rate. The method should recover the MSA proportions exactly, including when
# the MSA's racial makeup differs from its state's.
test.estimate.msa.msm.by.race <- function(seed = 1)
{
    set.seed(seed)
    races <- c('black', 'hispanic', 'other')
    msa.counties <- c('S1_c1', 'S1_c2', 'S2_c1')
    county.state <- setNames(c('S1', 'S1', 'S2'), msa.counties)

    county.pop <- matrix(round(runif(length(msa.counties) * length(races), 1000, 50000)),
                         nrow = length(msa.counties), dimnames = list(msa.counties, races))

    state.race.msm <- rbind(S1 = c(black = 0.030, hispanic = 0.025, other = 0.035),
                            S2 = c(black = 0.040, hispanic = 0.045, other = 0.030))
    true.k <- c(S1 = 1.4, S2 = 1.2)

    true.props <- true.k[county.state] * state.race.msm[county.state, ]
    rownames(true.props) <- msa.counties
    county.msm <- rowSums(true.props * county.pop) / rowSums(county.pop)
    true.msa <- colSums(true.props * county.pop) / colSums(county.pop)

    res <- estimate.msa.msm.by.race(county.pop, county.msm, county.state,
                                    state.race.msm, msa.counties)

    print(res$by.state)
    cat("\n")
    print(rbind(truth = true.msa, estimate = res$msa))

    stopifnot(max(abs(res$by.state$k - true.k[res$by.state$state])) < 1e-12,
              max(abs(res$msa - true.msa)) < 1e-12)
    cat("\nSelf-test passed\n")
    invisible(res)
}

if (sys.nframe() == 0)
    test.estimate.msa.msm.by.race()
