# ****************************************************************************************************
# 04 WOMEN-TO-MSM RELATIVE IMPACT RATIO ----
# ****************************************************************************************************
# Run it after 01a_generate_raw_results_arrays.R: it reads only the raw arrays. It does not need
# 03_manuscript_main.R, but uses its intervention.results if that is already in memory.
#
# TWO PARTS
#   PART 1, WOMEN (main text): sections 1-7
#   PART 2, HETEROSEXUAL MEN (supplement): section 8. Run Part 1 first.
#
# WHAT IT BUILDS (<cov> = the coverage, e.g. 20pct)
#   Part 1
#   1. tables/4-RIR_and_characteristics_summary_by_MSA_at_<cov>_doxy.csv
#        women-to-MSM RIR and the baseline characteristics, per MSA, median [95% interval]
#   2. tables/4-association_RIR_vs_characteristics_by_MSA_at_<cov>_doxy.csv
#        Spearman rho of the women-to-MSM RIR with the % reduction in total-population incidence and
#        with each baseline characteristic; and of the % reduction in total-population incidence
#        with the proportion of male P&S diagnoses among MSM
#   3. tables/4-unused_associations_at_<cov>_doxy.csv
#        NOT USED by any figure or table: the same for the % reduction in incidence among women
#   4. figures/Fig5-impact_ratio_vs_drivers_at_<cov>_doxy.png   Figure 5, 2 x 2, women RIR on every y-axis:
#        A. vs % reduction in total-population incidence
#        B. vs proportion of male P&S diagnoses among MSM
#        C. vs P&S diagnosis rate among women
#        D. vs past relative P&S diagnosis change, women to MSM
#   Part 2
#   5. tables/4S-hetmale_RIR_summary_by_MSA_at_<cov>_doxy.csv
#        heterosexual men-to-MSM RIR and their characteristics, per MSA, median [95% interval]
#   6. tables/4S-hetmale_vs_women_associations_at_<cov>_doxy.csv
#        rho of the two RIRs with each other, then of each RIR, side by side, with the same
#        characteristics as in output 2 (the Figure 5 panel letter is given for each)
#   (rir.scatter, heterosexual men RIR vs women RIR, is built but not saved)
#
# DEFINITIONS
#   1. Relative reduction in incidence, 2030 = 100 x (without Doxy-PEP - with) / without
#   2. Women-to-MSM Relative Impact Ratio (RIR) = relative reduction among women / among MSM
#        e.g. women 10%, MSM 30%: 10 / 30 = 0.33. Higher = greater impact among women.
#        NA when MSM incidence did not fall.
#   3. Heterosexual men-to-MSM RIR: the same, with heterosexual men in place of women (Part 2).
#   4. Baseline characteristics, 2022, no Doxy-PEP:
#      Syphilis is measured by P&S diagnoses only, which are observed in surveillance. Incidence
#      is not observed, and total diagnoses (all stages) lag the recent trend, so both were dropped.
#        a. population size: the whole MSA, and MSM
#        b. P&S syphilis diagnosis rate (per 100,000): everyone, women, MSM
#        c. past P&S diagnosis change = fold change among women / fold change among MSM (a ratio
#           of fold changes; 1 = the same growth, > 1 = faster growth among women),
#           where fold change = P&S diagnoses in 2022 / in PAST.YEAR (2018)
#        d. proportion of male P&S diagnoses among MSM (%): the share of the male epidemic that is
#           among MSM. Observed in surveillance.
#      In Part 2, everything about women uses heterosexual men instead; the rest is the same.
#      To add or drop one: compute it in section 3, add it to `sims` and COLUMNS (section 4), and
#      to DRIVERS.
#
# HOW
#   1. Everything is computed within each simulation.
#   2. Each MSA is summarised as median [2.5th to 97.5th percentile] across simulations.
#   3. Correlations are Spearman, across the ten MSAs: between the MSA medians, and within each
#      simulation (reported as median [95% interval]). No p-values.
# ****************************************************************************************************


# ---- SETUP ----
message("04 needs the settings from 00_settings.R (CALIB.NAME, LOCATIONS, MSAS, YEAR0, EVAL.YEAR). ",
        "Run 03_manuscript_main.R first in this session, or source 00_settings.R yourself.")
source('../jheem_analyses/applications/SHIELD/analysis/intervention/00_settings.R')
source('../jheem_analyses/applications/SHIELD/analysis/intervention/intervention_helper_functions.R')

FIG.DIR   <- shield.fig.path(CALIB.NAME,   create = TRUE)
TABLE.DIR <- shield.table.path(CALIB.NAME, create = TRUE)

COVERAGE  <- "doxy.cov.20"                                            # Doxy-PEP coverage
COV.LABEL <- paste0(sub("doxy.cov.", "", COVERAGE, fixed = TRUE), "pct")   # "20pct", for the file names
PAST.YEAR <- "2018"                                                   # start of the past change (to YEAR0)

# The result arrays, in intervention.results as in 03_manuscript_main.R. Only the raw arrays are
# needed. If intervention.results is already in memory for this calibration and holds them, it is
# used as it is; otherwise the two raw arrays are read from disk.
if (!exists("intervention.results") ||
    !identical(attr(intervention.results, "calibration.code"), CALIB.NAME) ||
    !all(c("total_raw", "sex_raw") %in% names(intervention.results)))
  intervention.results <- load.shield.results(CALIB.NAME, which = c("total_raw", "sex_raw"))

total.raw <- intervention.results$total_raw
sex.raw   <- intervention.results$sex_raw


# Printed wherever a 95% interval or a within-simulation rho is reported
PAIRING.NOTE <- paste0(
  "NOTE on simulation pairing: simulations are paired within each MSA across scenarios ",
  "(sim i with and without Doxy-PEP share the same parameters), but NOT across MSAs ",
  "(sim 1 in Baltimore is unrelated to sim 1 in Atlanta). Quantities that combine MSAs within a ",
  "simulation (Total-row sums, within-simulation rho across MSAs) therefore pair independent ",
  "draws arbitrarily; their 95% intervals assume independence across MSAs.")


# ****************************************************************************************************
# PART 1. WOMEN (main text) ----
# ****************************************************************************************************

# ---- 1. HELPERS ----
# 1a. Picks one outcome, one intervention, one year, and optionally one sex group.
#     Returns a matrix: one row per MSA, one column per simulation.
sim_values <- function(arr, outcome, intervention, year, sex = NULL) {
  keep <- list(outcome = outcome, intervention = intervention, year = year)
  if (!is.null(sex)) keep$sex <- sex
  x <- apply(subset_array(arr, keep), c("location", "sim"), sum)
  rownames(x) <- names(LOCATIONS)[match(rownames(x), LOCATIONS)]   # location codes -> city names
  x[MSAS, ]
}

# 1b. % reduction in incidence with Doxy-PEP, and rate per 100,000
reduction <- function(without, with) 100 * (without - with) / without
per_100k  <- function(count, pop) 100000 * count / pop

# 1c. "median [2.5th to 97.5th percentile]", rounded to d decimals
show <- function(x, d) {
  q <- round(quantile(x, c(0.5, 0.025, 0.975), na.rm = TRUE), d)
  paste0(q[1], " [", q[2], " to ", q[3], "]")
}

# 1d. Spearman rho of two columns of `sims`: between the MSA medians, and within each simulation
#     across the ten MSAs as median [95% interval]. Uses `medians` and `by.sim` (section 6).
spearman <- function(x, y) cor(x, y, method = "spearman", use = "complete.obs")
rho_pair <- function(x.col, y.col)
  c(medians = round(spearman(medians[[x.col]], medians[[y.col]]), 2),
    sims    = show(sapply(by.sim, function(d) spearman(d[[x.col]], d[[y.col]])), 2))

# 1e. One row per MSA: median [95% interval] of each column in `cols`, and the % of simulations
#     where the RIR is below 0 (that group's incidence rose with Doxy-PEP)
summary_by_msa <- function(cols, rir.col) {
  tab <- sims %>%
    group_by(location) %>%
    summarise(across(all_of(cols), ~ show(.x, COLUMNS$digits[COLUMNS$name == cur_column()])),
              below0 = round(100 * mean(.data[[rir.col]] < 0, na.rm = TRUE), 1))
  names(tab) <- c("MSA", LABELS[cols], "Simulations with the RIR below 0 (%)")
  tab
}


# ---- 2. THE COUNTS (each is MSA x simulation) ----
# 2a. Incident infections in 2030, without and with Doxy-PEP (outcomes)
total.inc.2030.without <- sim_values(total.raw, "incidence", "noint",  EVAL.YEAR)
total.inc.2030.with    <- sim_values(total.raw, "incidence", COVERAGE, EVAL.YEAR)
msm.inc.2030.without   <- sim_values(sex.raw,   "incidence", "noint",  EVAL.YEAR, "msm")
msm.inc.2030.with      <- sim_values(sex.raw,   "incidence", COVERAGE, EVAL.YEAR, "msm")
women.inc.2030.without <- sim_values(sex.raw,   "incidence", "noint",  EVAL.YEAR, "female")
women.inc.2030.with    <- sim_values(sex.raw,   "incidence", COVERAGE, EVAL.YEAR, "female")

# 2b. P&S syphilis diagnoses and population in 2022 (no Doxy-PEP yet)
# The limited the potential drivers to PS diagnosis only. I tested incidents and total diagnosis and they have similar results.
total.ps.2022  <- sim_values(total.raw, "diagnosis.ps", "noint", YEAR0)
msm.ps.2022    <- sim_values(sex.raw,   "diagnosis.ps", "noint", YEAR0, "msm")
women.ps.2022  <- sim_values(sex.raw,   "diagnosis.ps", "noint", YEAR0, "female")
total.pop.2022 <- sim_values(total.raw, "population",   "noint", YEAR0)
msm.pop.2022   <- sim_values(sex.raw,   "population",   "noint", YEAR0, "msm")
women.pop.2022 <- sim_values(sex.raw,   "population",   "noint", YEAR0, "female")
# share of male P&S diagnoses that are among MSM (observed in surveillance; a calibration target)
prop.msm.2022  <- sim_values(total.raw, "prop.male.ps.diag.among.msm", "noint", YEAR0)

# 2c. P&S syphilis diagnoses in PAST.YEAR (2018), for the past change
msm.ps.2018    <- sim_values(sex.raw, "diagnosis.ps", "noint", PAST.YEAR, "msm")
women.ps.2018  <- sim_values(sex.raw, "diagnosis.ps", "noint", PAST.YEAR, "female")


# ---- 3. THE QUANTITIES, WITHIN EACH SIMULATION (each is MSA x simulation) ----
# 3a. The reductions and the ratio
reduction.total.inc <- reduction(total.inc.2030.without, total.inc.2030.with)
reduction.msm.inc   <- reduction(msm.inc.2030.without,   msm.inc.2030.with)
reduction.women.inc <- reduction(women.inc.2030.without, women.inc.2030.with)

rir.women <- reduction.women.inc / reduction.msm.inc        # women to MSM
rir.women[reduction.msm.inc <= 0] <- NA

# 3b. The baseline characteristics
# proportion of male P&S diagnoses among MSM, as a % (the array may hold it as 0-1)
prop.msm.pct.2022 <- if (max(prop.msm.2022, na.rm = TRUE) <= 1) 100 * prop.msm.2022 else prop.msm.2022

total.ps.rate.2022 <- per_100k(total.ps.2022, total.pop.2022)     # P&S diagnosis rate
women.ps.rate.2022 <- per_100k(women.ps.2022, women.pop.2022)
msm.ps.rate.2022   <- per_100k(msm.ps.2022,   msm.pop.2022)

# ratio of fold changes, 2018-2022: 1 = the same growth in both groups, > 1 = faster growth among women
# (no log: earlier versions used log(); Spearman rho does not change)
past.ps.change.women.to.msm <- (women.ps.2022 / women.ps.2018) / (msm.ps.2022 / msm.ps.2018)


# ---- 4. ONE DATA FRAME: one row per MSA and simulation ----
sims <- data.frame(location             = rep(unname(MSA.DISPLAY.NAMES[MSAS]), times = ncol(rir.women)),   # display names (00_settings.R)
                   sim                  = rep(colnames(rir.women), each = length(MSAS)),
                   reduction_msm        = as.vector(reduction.msm.inc),
                   reduction_women      = as.vector(reduction.women.inc),
                   reduction_total      = as.vector(reduction.total.inc),
                   rir_women            = as.vector(rir.women),
                   population           = as.vector(total.pop.2022),
                   population_msm       = as.vector(msm.pop.2022),
                   prop_male_ps_msm     = as.vector(prop.msm.pct.2022),
                   ps_rate_total        = as.vector(total.ps.rate.2022),
                   ps_rate_women        = as.vector(women.ps.rate.2022),
                   ps_rate_msm          = as.vector(msm.ps.rate.2022),
                   past_ps_change_women = as.vector(past.ps.change.women.to.msm))

# Every column of `sims`: its label in the tables and figure, and the decimals shown in the
# summary table. This is the only place the labels are written. The row order here is the column
# order of the summary table. Part 2 adds the heterosexual men columns.
column <- function(name, label, digits) data.frame(name = name, label = label, digits = digits)
COLUMNS <- rbind(
  column("reduction_msm",        "Reduction in incidence among MSM (%), 2030",                    1),
  column("reduction_women",      "Reduction in incidence among women (%), 2030",                  1),
  column("reduction_total",      "Reduction in incidence, total population (%), 2030",            1),
  column("rir_women",            "Women-to-MSM Relative Impact Ratio, 2030",                      2),
  column("population",           "Population size, 2022",                                         0),
  column("population_msm",       "MSM population size, 2022",                                     0),
  column("prop_male_ps_msm",     "Proportion of male P&S diagnoses among MSM (%), 2022",          1),
  column("ps_rate_total",        "P&S syphilis diagnosis rate (per 100,000), 2022",               1),
  column("ps_rate_women",        "P&S syphilis diagnosis rate among women (per 100,000), 2022",   1),
  column("ps_rate_msm",          "P&S syphilis diagnosis rate among MSM (per 100,000), 2022",     0),
  column("past_ps_change_women", "Past relative P&S diagnosis change, women to MSM, 2018-2022",   2))
LABELS <- setNames(COLUMNS$label, COLUMNS$name)

# The baseline characteristics we test against the women-to-MSM RIR, in the order of the table rows
DRIVERS <- c("population", "population_msm", "prop_male_ps_msm",
             "ps_rate_total", "ps_rate_women", "ps_rate_msm", "past_ps_change_women")


# ---- 5. TABLE: MEDIAN [95% INTERVAL] PER MSA ----
values.table <- summary_by_msa(COLUMNS$name, "rir_women")
write.csv(values.table, file.path(TABLE.DIR, paste0("4-RIR_and_characteristics_summary_by_MSA_at_", COV.LABEL, "_doxy.csv")), row.names = FALSE)
values.table
message(PAIRING.NOTE)


# ---- 6. TABLE: CORRELATIONS ----
# 6a. The median of every column for each MSA (the points in the figure), and the rows of `sims`
#     split by simulation (ten MSAs each). rho_pair() (1d) reads both.
msa_medians <- function(d) d %>% group_by(location) %>% summarise(across(-sim, ~ median(.x, na.rm = TRUE)))
medians <- msa_medians(sims)
by.sim  <- split(sims, sims$sim)

# 6b. One row per column in `cols`: its rho with one outcome (outcome.col is its column in `sims`)
association_table <- function(outcome.label, outcome.col, cols) {
  r <- t(sapply(cols, function(v) rho_pair(v, outcome.col)))
  data.frame("Outcome"                               = outcome.label,
             "Compared with"                         = LABELS[cols],
             "Spearman rho, MSA medians"             = as.numeric(r[, "medians"]),
             "Spearman rho within simulations [95%]" = r[, "sims"],
             check.names = FALSE, row.names = NULL)
}

# 6c. The women-to-MSM RIR against the % reduction in the total population and each characteristic;
#     then the % reduction in the total population against the proportion of male P&S among MSM
associations <- rbind(
  association_table("Women-to-MSM Relative Impact Ratio", "rir_women", c("reduction_total", DRIVERS)),
  association_table(LABELS[["reduction_total"]], "reduction_total", "prop_male_ps_msm"))

write.csv(associations, file.path(TABLE.DIR, paste0("4-association_RIR_vs_characteristics_by_MSA_at_", COV.LABEL, "_doxy.csv")), row.names = FALSE)
associations
message(PAIRING.NOTE)

# 6d. NOT USED for anything at the moment: no figure or table reads this. Kept for reference only:
#     the % reduction in incidence among women itself (the numerator of the women-to-MSM RIR)
#     against the characteristics.
women.associations <- association_table(LABELS[["reduction_women"]], "reduction_women", DRIVERS)
write.csv(women.associations, file.path(TABLE.DIR, paste0("4-unused_associations_at_", COV.LABEL, "_doxy.csv")), row.names = FALSE)
message("6d: the women-reduction association table is NOT USED for anything at the moment. Saved for reference only.")


# ---- 7. FIGURE 5 ----
# Women-to-MSM RIR on the y-axis of every panel. One point per MSA, at the medians. Dashed line =
# least-squares fit, only to guide the eye. Subtitle = rho between the MSA medians.
#   A. vs % reduction in total-population incidence; lines = 95% interval on each axis
#   B, C, D. vs the characteristics in FIG5.PANELS
# P&S diagnoses stand in for incidence: across MSAs the past P&S change followed the past
# incidence change almost exactly (Spearman rho 0.99 between MSA medians, calib.10.20.stage4).
FIG5.PANELS <- c(A = "reduction_total", B = "prop_male_ps_msm", C = "ps_rate_women", D = "past_ps_change_women")

# 7a. Panel A only: the 95% interval of each axis, per MSA, drawn under the points
intervals <- sims %>%
  group_by(location) %>%
  summarise(x    = median(reduction_total, na.rm = TRUE),
            x.lo = quantile(reduction_total, 0.025, na.rm = TRUE),
            x.hi = quantile(reduction_total, 0.975, na.rm = TRUE),
            y    = median(rir_women, na.rm = TRUE),
            y.lo = quantile(rir_women, 0.025, na.rm = TRUE),
            y.hi = quantile(rir_women, 0.975, na.rm = TRUE))

panel <- function(x.col, letter) {
  p <- ggplot(medians, aes(x = .data[[x.col]], y = rir_women))
  if (x.col == "reduction_total")
    p <- p +
      geom_linerange(data = intervals, aes(x = x, ymin = y.lo, ymax = y.hi), inherit.aes = FALSE, colour = PAL.POINT, alpha = 0.5) +
      geom_linerange(data = intervals, aes(y = y, xmin = x.lo, xmax = x.hi), inherit.aes = FALSE, colour = PAL.POINT, alpha = 0.5)
  p +
    geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linetype = "dashed", colour = PAL.FIT) +
    geom_point(size = 3, colour = PAL.POINT) +
    ggrepel::geom_text_repel(aes(label = location), size = 3) +
    labs(x = LABELS[[x.col]], y = "Women-to-MSM Relative Impact Ratio", title = letter,
         subtitle = paste0("Spearman rho = ", round(spearman(medians[[x.col]], medians$rir_women), 2))) +
    theme_minimal(base_size = 10) +
    theme(plot.title = element_text(face = "bold"))
}

fig5.panels <- lapply(names(FIG5.PANELS), function(l) panel(FIG5.PANELS[[l]], l))

# 7b. The figure, with a title row that defines the RIR
title.row <- wrap_elements(full = grid::textGrob(
  paste0("Women-to-MSM Relative Impact Ratio (RIR) =\n",
         "% reduction in incidence among women (", EVAL.YEAR, ", with vs. without Doxy-PEP)",
         " ÷ % reduction among MSM (",
         EVAL.YEAR, ", with vs. without Doxy-PEP)"),
  x = 0, hjust = 0, gp = grid::gpar(fontsize = 11, fontface = "bold", col = "black")))

fig5 <- title.row /
        wrap_plots(fig5.panels, ncol = 2) +
        plot_layout(heights = c(0.08, 2))
fig5

# 1 inch for the title row, 4.5 per row of panels
ggsave(file.path(FIG.DIR, paste0("Fig5-impact_ratio_vs_drivers_at_", COV.LABEL, "_doxy.png")), fig5,
       width = 12, height = 1 + 4.5 * 2, dpi = 300, bg = "white")


# ****************************************************************************************************
# PART 2. HETEROSEXUAL MEN (supplement) ----
# ****************************************************************************************************
# Shows that the heterosexual men-to-MSM RIR moves with the women-to-MSM RIR, and that it has the
# same drivers. Heterosexual men are infected mostly through women, and both RIRs share the same
# denominator (the % reduction among MSM). Uses everything from Part 1.

# ---- 8. HETEROSEXUAL MEN-TO-MSM RIR ----
# 8a. The counts, the RIR and the characteristics, as in sections 2 and 3
hetmale.inc.2030.without <- sim_values(sex.raw, "incidence",    "noint",  EVAL.YEAR, "heterosexual_male")
hetmale.inc.2030.with    <- sim_values(sex.raw, "incidence",    COVERAGE, EVAL.YEAR, "heterosexual_male")
hetmale.ps.2022          <- sim_values(sex.raw, "diagnosis.ps", "noint",  YEAR0,     "heterosexual_male")
hetmale.ps.2018          <- sim_values(sex.raw, "diagnosis.ps", "noint",  PAST.YEAR, "heterosexual_male")
hetmale.pop.2022         <- sim_values(sex.raw, "population",   "noint",  YEAR0,     "heterosexual_male")

reduction.hetmale.inc <- reduction(hetmale.inc.2030.without, hetmale.inc.2030.with)
rir.hetmale <- reduction.hetmale.inc / reduction.msm.inc
rir.hetmale[reduction.msm.inc <= 0] <- NA

# 8b. Added to `sims` (same row order: MSA fastest, then simulation) and to COLUMNS; the medians
#     and the split by simulation are redone so rho_pair() sees the new columns
sims <- sims %>% mutate(
  reduction_hetmale      = as.vector(reduction.hetmale.inc),
  rir_hetmale            = as.vector(rir.hetmale),
  ps_rate_hetmale        = as.vector(per_100k(hetmale.ps.2022, hetmale.pop.2022)),
  past_ps_change_hetmale = as.vector((hetmale.ps.2022 / hetmale.ps.2018) / (msm.ps.2022 / msm.ps.2018)))

COLUMNS <- rbind(COLUMNS,
  column("reduction_hetmale",      "Reduction in incidence among heterosexual men (%), 2030",                  1),
  column("rir_hetmale",            "Heterosexual men-to-MSM Relative Impact Ratio, 2030",                      2),
  column("ps_rate_hetmale",        "P&S syphilis diagnosis rate among heterosexual men (per 100,000), 2022",   1),
  column("past_ps_change_hetmale", "Past relative P&S diagnosis change, heterosexual men to MSM, 2018-2022",   2))
LABELS <- setNames(COLUMNS$label, COLUMNS$name)

medians <- msa_medians(sims)
by.sim  <- split(sims, sims$sim)

# 8c. Table: median [95% interval] per MSA
hetmale.values <- summary_by_msa(c("reduction_msm", "reduction_hetmale", "rir_hetmale", "rir_women",
                                   "ps_rate_hetmale", "past_ps_change_hetmale"), "rir_hetmale")
write.csv(hetmale.values, file.path(TABLE.DIR, paste0("4S-hetmale_RIR_summary_by_MSA_at_", COV.LABEL, "_doxy.csv")), row.names = FALSE)
hetmale.values
message(PAIRING.NOTE)

# 8d. Table: the two RIRs side by side. First row: the two RIRs against each other. Then one row
#     per characteristic in Part 1's association table; for heterosexual men, the characteristics
#     about women are replaced by the same ones about heterosexual men.
women.cols   <- c("reduction_total", DRIVERS)
hetmale.cols <- sub("_women$", "_hetmale", women.cols)
women.rho    <- t(sapply(women.cols,   function(v) rho_pair(v, "rir_women")))
hetmale.rho  <- t(sapply(hetmale.cols, function(v) rho_pair(v, "rir_hetmale")))
both.rho     <- rho_pair("rir_women", "rir_hetmale")
fig5.letter  <- names(FIG5.PANELS)[match(women.cols, FIG5.PANELS)]
fig5.letter[is.na(fig5.letter)] <- ""

hetmale.associations <- data.frame(
  "Figure 5 panel" = c("", fig5.letter),
  "Compared with"  = c("The other RIR (women-to-MSM vs heterosexual men-to-MSM)",
                       sub("among women", "in the group", sub("women to MSM", "group to MSM", LABELS[women.cols]))),
  "Women-to-MSM RIR: rho, MSA medians"                        = as.numeric(c(both.rho[["medians"]], women.rho[, "medians"])),
  "Women-to-MSM RIR: rho within simulations [95%]"            = c(both.rho[["sims"]], women.rho[, "sims"]),
  "Heterosexual men-to-MSM RIR: rho, MSA medians"             = as.numeric(c(both.rho[["medians"]], hetmale.rho[, "medians"])),
  "Heterosexual men-to-MSM RIR: rho within simulations [95%]" = c(both.rho[["sims"]], hetmale.rho[, "sims"]),
  check.names = FALSE, row.names = NULL)

write.csv(hetmale.associations, file.path(TABLE.DIR, paste0("4S-hetmale_vs_women_associations_at_", COV.LABEL, "_doxy.csv")), row.names = FALSE)
hetmale.associations
message(PAIRING.NOTE)

# 8e. Figure (built, not saved): heterosexual men RIR vs women RIR, one point per MSA at the
#     medians; lines = 95% interval on each axis; dashed = least-squares fit (guide only);
#     dotted = y = x (the same RIR in both groups)
rir.both <- sims %>%
  group_by(location) %>%
  summarise(across(c(rir_women, rir_hetmale),
                   list(median = ~ median(.x, na.rm = TRUE),
                        lo95   = ~ quantile(.x, 0.025, na.rm = TRUE),
                        hi95   = ~ quantile(.x, 0.975, na.rm = TRUE))),
            .groups = "drop")

rir.scatter <- ggplot(rir.both, aes(x = rir_women_median, y = rir_hetmale_median)) +
  geom_abline(intercept = 0, slope = 1, linetype = "dotted", colour = PAL.FIT) +
  geom_linerange(aes(ymin = rir_hetmale_lo95, ymax = rir_hetmale_hi95), colour = PAL.POINT, alpha = 0.5) +
  geom_linerange(aes(xmin = rir_women_lo95,   xmax = rir_women_hi95),   colour = PAL.POINT, alpha = 0.5) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linetype = "dashed", colour = PAL.FIT) +
  geom_point(size = 3, colour = PAL.POINT) +
  ggrepel::geom_text_repel(aes(label = location), size = 3) +
  labs(x = LABELS[["rir_women"]], y = LABELS[["rir_hetmale"]],
       subtitle = paste0("Spearman rho = ", both.rho[["medians"]], " (MSA medians); ",
                         both.rho[["sims"]], " (within simulations)")) +
  theme_minimal(base_size = 10)
rir.scatter
