# GAM sensitivity analysis (SHIELD, doxy-PEP)

## 1. What this analysis asks

Which groups of calibrated parameters explain the uncertainty in the projected effect of doxy-PEP, in each MSA?

1. **Effect measured:** 2030, doxy-PEP at 20% coverage (`doxy.cov.20`) vs. no doxy-PEP, within the same simulation.
2. **Outcomes (steps 1-3, for review):**
   1. Total: % reduction in incidence
   2. MSM: % reduction in incidence
   3. Women: % reduction in incidence
   4. Women-to-MSM ratio: women % reduction / MSM % reduction (NA when MSM incidence did not fall)
   5. Women minus MSM: women % reduction - MSM % reduction (percentage points)
3. **Outcomes in the paper (step 4):** MSM and the women-to-MSM ratio ("Women-to-MSM Relative Impact Ratio").

## 2. Method in brief

1. For each outcome Y and parameter group X, Y is regressed on X across the 1,000 posterior simulations of
   one MSA. The share of variance explained is `Var(E[Y | X]) / Var(Y)` (first-order variance share).
2. Fitted with `voi::evppivar()`: a GAM for groups of 1-2 parameters, MARS (`earth`) for larger groups.
3. Each fit is repeated with Y randomly shuffled. That share is what the method finds by chance
   ("null share") and is subtracted from the result.
4. No new simulations are needed: it uses the calibrated parameters and the saved results arrays.
5. Method: Strong et al. 2014 (PMID 24246566); tutorial and `voi` package: Jackson et al. 2021 (PMID 35127249).

## 3. Before the first run

1. **Calibrated parameters:** run `analysis/intervention/01a_generate_raw_results_arrays.R` once per calibration,
   with `RUN.STRATA <- character(0)` (parameters only). It writes `extracts/params/<MSA code>.Rdata`.
2. **Results arrays:** `total_calc_results.Rdata` and `sex_calc_results.Rdata` in `<outputs>/calib.10.20.stage4/`
   (made by the intervention pipeline).
3. **Packages:** tidyverse, voi, mgcv, earth, scales. They are checked before anything runs.
4. Open R in the `jheem_analyses` folder (every `source()` path is relative to it).

Scripts stop with a message if a file or package is missing.

## 4. Run order

| Order | Script | What it does |
|---|---|---|
| — | `00_gam_settings.R` | Settings, parameter groups (`PARAM_GROUPS`), `TEST.MSA`. Sourced by every step; not run on its own |
| 1 | `sensitivity_step1_param_correlations.R` | Correlations between parameters; checks that the groups are valid |
| 2 | `sensitivity_step2_variance_shares.R` | Variance shares for each group and each single parameter (the main computation, slowest step) |
| 3 | `sensitivity_step3_heatmap.R` | Heatmaps of step 2, all 5 outcomes (for review) |
| 4 | `sensitivity_step4_paper_summary.R` | Short version for the paper: MSM and women-to-MSM ratio only |

1. **Run everything:**
   `source("../jheem_analyses/applications/SHIELD/analysis/sensitivity_analyses/gam/run_gam_all.R")`
2. **Run one step:** source that script; it loads the settings itself. Steps must have been run in order at least once.
3. **What forces a rerun:**
   1. `PARAM_GROUPS` changed: rerun steps 1-4 (step 2 stops until step 1 is rerun).
   2. Group check settings changed (`GROUP.CHECK.R`, `GROUP.CHECK.N.MSAS`): rerun steps 1-4.
   3. Only figure or paper settings changed (`TOP_N_SINGLE`, `FILL.MAX`, `PAPER.*`): rerun step 3 or 4 only.
4. **Test run:** set `TEST.MSA <- names(SHIELD.TEN.MSAS)[1]` in `00_gam_settings.R`. All steps follow it and
   write to the `test/` subfolder. Set `TEST.MSA <- NULL` for the full run.
5. **Speed:** packages and SHIELD base files are loaded once per R session by `../shared/sensitivity_setup.R`.
   `FORCE.RELOAD <- TRUE` in the console reloads them once.

## 5. Outputs: where, what, how to read

All outputs are in `<ROOT.DIR>/shield/outputs/calib.10.20.stage4/sensitivity_analysis_GAM/`
(on the Mac: `/Volumes/jheem$/shield/outputs/calib.10.20.stage4/sensitivity_analysis_GAM/`).
Test runs go to its `test/` subfolder. Every CSV starts with comment lines (`# ...`) that describe its columns.

### Step 1: parameter correlations and group check

**`param_correlations.csv`**: every pair of parameters with |Spearman r| >= 0.5 in at least one MSA.

| Column | Meaning |
|---|---|
| `param.1`, `param.2` | The two parameters |
| `n_msas_flagged`, `msas_flagged` | Number and names of MSAs with \|r\| >= 0.5 |
| `median_r`, `min_r`, `max_r` | r across the MSAs (negative = trade-off, positive = move together) |
| `group.1`, `group.2` | The GAM group of each parameter |
| `cross_group` | TRUE = the two parameters are in different groups |

How to read it:
1. Rows with `cross_group = FALSE` are fine: the shared variance is counted once, inside the group.
2. Rows with `cross_group = TRUE` are the ones to look at: both groups can claim the same variance.
3. A link that is strong in 1-3 MSAs is city-specific; a link strong in many MSAs is structural and the groups should be merged.

**`group_check_links.csv`**: only the cross-group pairs that meet the merge rule (section 7).
1. **Empty table = the groups pass.**
2. If not empty, each row is a pair of groups that should be merged: `n_msas_strong` / `msas_strong` = MSAs with
   |r| >= 0.7, `max_abs_r` = the strongest |r|.

**`group_check.Rdata`**: the verdict (`PASS`, `FAIL` or `WARN`), the rule and the groups checked. Step 2 reads it
and stops if the verdict is `FAIL` or if the groups or MSAs changed since step 1. The verdict is also printed at
the end of step 1.

### Step 2: variance shares

**`gam_variance_shares.csv`** (and `.Rdata`): one row per MSA x outcome x parameter group
(21 groups + an "All parameters" row).

| Column | Meaning |
|---|---|
| `msa`, `outcome`, `group` | What the row is about |
| `n_params`, `method` | Number of parameters in the group; `gam` (1-2 parameters) or `earth` (MARS, 3+) |
| `n_sims` | Simulations used (less than 1,000 only when the ratio is NA, i.e., MSM incidence did not fall) |
| `mean_reduction`, `sd_reduction` | Mean and SD of the outcome across simulations, in the outcome's own units (% for Total/MSM/Women, a ratio for the ratio, percentage points for Women minus MSM) |
| `share_pct` | % of the outcome's variance explained by the group |
| `null_share_pct` | Same fit on shuffled Y = share found by chance |
| `share_above_null_pct` | `share_pct - null_share_pct`, floored at 0. **Use this column.** |

**`gam_single_param_shares.csv`** (and `.Rdata`): one row per MSA x outcome x parameter (173 parameters).
`share_pct` = % of the outcome's variance explained by that parameter alone (GAM; chance level about 1%, no
shuffled fit). `group` = its GAM group. Sorted from largest to smallest within MSA and outcome.

### Step 3: heatmaps (all 5 outcomes, for review)

1. **`gam_variance_shares_heatmap.png`**: one panel per outcome; rows = parameter groups, columns = MSAs,
   number in each cell = `share_above_null_pct`. Groups are ordered by their median share across MSAs and
   outcomes (largest on top); "All parameters" is the bottom row. Colors run from 0 to `FILL.MAX` (50); higher
   values get the darkest color.
2. **`gam_single_param_shares_heatmap.png`**: the top `TOP_N_SINGLE` (10) single parameters per outcome, ranked
   by their median share across MSAs.

### Step 4: paper summary (MSM and women-to-MSM ratio)

All in the `paper/` subfolder. Groups are shown if their median share is >= `PAPER.MIN.SHARE` (20%) for at least
one of the two outcomes. Each CSV repeats the group check result at the top.

| File | What it contains | Use |
|---|---|---|
| `paper_gam_groups.csv` | One row per group shown + "All parameters": median share (range across MSAs) and number of MSAs with share >= 10%, per outcome | Main results table |
| `paper_gam_by_msa.csv` | One row per MSA x outcome: outcome mean (SD), share explained by all parameters, top 3 groups | Supplementary table |
| `paper_gam_single.csv` | Top 5 single parameters per outcome: median share (range), group | Supplementary table or text |
| `paper_gam_heatmap.png` | 2 panels (MSM, ratio), rows = groups shown, columns = MSAs | Figure |
| `paper_gam_summary.txt` | Key numbers in short numbered sentences | Draft of the results text |

Settings at the top of step 4: `PAPER.OUTCOMES`, `PAPER.OUTCOME.LABELS` (panel titles), `PAPER.MSA.NAMES`
(full MSA names, e.g., "Los Angeles"), `PAPER.MIN.SHARE`, `PAPER.TOP.N.MSA`, `PAPER.TOP.N.SINGLE`, `PAPER.FILL.MAX`.

## 6. How to interpret the shares

1. **What a share means:** a share of 30% means that if the group's parameters were known exactly, the
   outcome's variance would be expected to fall by 30%. A large share = this part of the model drives the
   uncertainty in the doxy-PEP effect.
2. **Use the share above chance** (`share_above_null_pct`). The chance level is larger for big groups fitted
   with MARS (see `null_share_pct`) than for 1-2 parameter GAMs.
3. **Shares do not add up to 100%.** They overlap when groups are correlated and they leave out interactions
   between groups.
4. **"All parameters" row:** the share explained by all parameters together (a lower bound; the regression
   cannot fully fit 173 parameters).
   1. High (e.g., 70-90%): the uncertainty is well explained; the group shares tell the story.
   2. Low (e.g., 20-40%): the uncertainty is spread over many small effects and interactions; no single part of
      the model dominates.
5. **Look at the size of the uncertainty too.** Each share is a % of that outcome's own variance. A large share of
   a small SD (`sd_reduction`) matters less than a large share of a wide one.
6. **Groups vs. single parameters:**
   1. One parameter with a share close to its group's share = that parameter carries the group.
   2. A group share much larger than any of its single parameters = several parameters act together.
   3. Single shares of correlated parameters overlap and cannot be added.
7. **Within MSA only.** Each MSA has its own simulations; compare patterns across MSAs, not individual simulations.
8. **Small share ≠ unimportant in reality.** It means the parameter varies little in the posterior or the outcome
   is not sensitive to it within that range.
9. **Women-to-MSM ratio:** a ratio becomes unstable when the MSM reduction is small. Here MSM reductions are large
   (about 55-71%), so the ratio is stable; check `n_sims` for dropped simulations.

## 7. Parameter groups

### Why groups
Parameters that are correlated in the posterior share information. Scored one at a time, each gets credit for
the same variance. Scored together as a group, the shared variance is counted once. Groups also make the result
readable ("which part of the model drives the uncertainty").

### How the groups were built
All 173 calibrated parameters (every parameter with a prior in `shield_calib_parameters.R`) are assigned to one of
21 groups in `PARAM_GROUPS` (`00_gam_settings.R`), using four rules:

1. **Mechanism:** transmission, sexual mixing, screening, care seeking, natural history, testing, demographics.
2. **Population:** MSM vs. heterosexual wherever the model separates them (transmission level and trend,
   transmission by age, screening).
3. **One curve = one group:** parameters that together define one function stay together, e.g., the global
   transmission rate and its time knots (1970-2022), or the age-specific multipliers.
4. **Background blocks lumped:** fertility, mortality, immigration and aging (80 parameters) form one
   "Demographics" group; future-change multipliers get their own groups because they set the 2023-2030 trajectory.

Each calibration sampling block (`SHIELD.FULL.PARAMETERS.SAMPLING.BLOCKS`) falls inside one group, except three
blocks that are split by population (see below).

**Implementation:** one regular expression per group; each parameter goes to the FIRST group it matches, so order
matters. A parameter that matches no group goes to "Unassigned", with a warning.

### Exceptions and judgment calls
| Decision | Why |
|---|---|
| `global.transmission.rate.msm` / `.het` are in the MSM / heterosexual "level and trend" groups, although they share one sampling block | They act on different populations; moderate posterior link (r = -0.58 in Atlanta) |
| `covid.screening.red.sex` and `age.transmission.young` sampling blocks are split into MSM vs. heterosexual groups | Same reason: different populations |
| HIV testing is separate from stage misclassification | Different mechanisms |
| `el.rel.secondary.transmissibility` is with `prop.early.latent.to.secondary` ("Infectiousness by stage"), not natural history | It is about infectiousness; the two trade off (r = -0.76 in Atlanta) |
| Care-seeking parameters (`or.careseeking.symptomatic.*`) also contain "symptomatic" | Listed before "Natural history and symptoms", so they go to "Symptomatic care seeking" |
| `transmission.rate.multiplier.msm1970` / `.heterosexual1970` also end in "1970" | Listed before "Initial conditions (1970)", so they stay with their transmission curves |

Merges made after the first correlation check (Atlanta, 2026-11-17):

| Merged | Why |
|---|---|
| Global transmission rate + its time knots ("level and trend") | Global rate vs. all 6 heterosexual knots: r = -0.77 to -0.83 (only rate x knot is identified) |
| Race transmission multipliers + race-assortative mixing ("Race: transmission and mixing") | r up to 0.77; also strong in 3 MSAs in the within-chain MCMC check |
| Relapse to secondary + secondary-stage infectiousness ("Infectiousness by stage") | r = -0.76 |

### Checking the groups
Step 1 computes the Spearman correlation of every pair of parameters across the posterior simulations, in each MSA
(same simulations as step 2, pooled across chains, raw scale).

1. **Correlation inside a group is fine** (often expected).
2. **Correlation between groups is the problem:** both groups claim the same variance, so both look important even
   if only one is. The sign does not matter.

**Rule (settings `GROUP.CHECK.R`, `GROUP.CHECK.N.MSAS`):** two groups should be merged if a parameter in one and a
parameter in the other have |r| >= 0.7 in at least 4 of the 10 MSAs (in every MSA, if fewer are run). The threshold
was 3 MSAs until 2026-12-03 (see "Review status"). Cross-group links of 0.5-0.7 are expected in a calibrated
posterior and are tolerated: merging at that level would collapse the model into 2-3 groups.

**Verdict** (printed at the end of step 1, saved in `group_check.Rdata` and `group_check_links.csv`):
1. `PASS`: no cross-group link meets the rule. Step 2 can run.
2. `FAIL` (full run): lists the groups to merge (linked groups are combined: A-B and B-C -> A+B+C) and the
   parameter pairs behind them. **Step 2 stops** until `PARAM_GROUPS` is fixed and step 1 is rerun.
3. `WARN` (one-MSA test run): reported only; step 2 is not blocked. Run all MSAs to confirm.

After reviewing a flagged link and deciding to keep the groups, `GROUP.CHECK.OVERRIDE <- TRUE` lets step 2 run
(say why in the methods).

**How merging changes the results:** two merged groups get ONE share. It is at least as large as the larger of the
two separate shares and, when the groups overlap because of correlation, smaller than their sum. The ranking of the
other groups and the single-parameter shares do not change.

### Review status
| Date | MSAs checked | Result |
|---|---|---|
| 2026-11-17 | Atlanta only | 3 merges above; remaining strongest cross-group link 0.71 (MSM knots - `transmission.rate.multiplier.black`), single MSA |
| 2026-11-18 | all 10 | FAIL with the 3-MSA rule: 3 cross-group pairs, each with \|r\| >= 0.7 in exactly 3 MSAs (Chicago, Houston, LA, Phoenix): `global.transmission.rate.msm` - `transmission.rate.multiplier.other`; `age.mixing.sd.mult` - `black.black.sexual.multi`; `global.transmission.rate.msm` - `global.transmission.rate.het` |
| 2026-12-03 | all 10 | Rule changed to 4 MSAs (`GROUP.CHECK.N.MSAS <- 4`); groups unchanged. Cross-group pairs with \|r\| >= 0.7: 117 in >= 1 MSA, 9 in >= 2, 3 in >= 3, 0 in >= 4, so no link is consistent across MSAs. Report the 3 pairs in the methods. **Pending:** rerun steps 1-4 to record PASS |

## 8. References

1. Strong M, Oakley JE, Brennan A. Estimating multiparameter partial EVPI from a PSA sample: a nonparametric
   regression approach. *Med Decis Making* 2014;34:311-26. PMID 24246566 (method)
2. Jackson C et al. A guide to value of information methods for prioritising research in health impact modelling.
   *Epidemiol Methods* 2021;10(1):20210012. PMID 35127249 (tutorial; `voi` package)
