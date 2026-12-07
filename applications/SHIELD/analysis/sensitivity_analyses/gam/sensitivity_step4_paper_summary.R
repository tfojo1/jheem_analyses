# GAM sensitivity analysis step 4: short summary for the paper
# Pipeline: step1 parameter correlations -> step2 variance shares -> step3 heatmap -> step4 paper summary
#
# Steps 1-3 are unchanged and keep all 5 outcomes and all parameter groups, for review.
# This step only reads the step 2 results and keeps what goes in the paper:
#   1. Outcomes: PAPER.OUTCOMES (MSM % reduction in incidence, women-to-MSM ratio)
#   2. Groups: those with a median share >= PAPER.MIN.SHARE in at least one paper outcome,
#      plus the "All parameters" reference row
#   3. Outputs (in OUT.PATH/paper/):
#      a. paper_gam_groups.csv  : one row per group; median share (range across MSAs) and
#                                 number of MSAs with share >= 10%, per outcome
#      b. paper_gam_by_msa.csv  : one row per MSA and outcome; outcome mean (SD),
#                                 share explained by all parameters, top groups
#      c. paper_gam_single.csv  : top PAPER.TOP.N.SINGLE single parameters per outcome
#      d. paper_gam_heatmap.png : MSAs x groups, one panel per paper outcome
#      e. paper_gam_summary.txt : key numbers in short numbered sentences, for the results text
#
# Shares are share_above_null_pct (share above chance level), as in the step 3 heatmap.
# Single-parameter shares are share_pct (no chance-level fit; chance is about 1%).
# Run step 2 first. Run from the jheem_analyses folder.

cat("\n==== GAM step 4/4: paper summary (started ", format(Sys.time(), "%H:%M:%S"), ") ====\n", sep = "")

source('../jheem_analyses/applications/SHIELD/analysis/sensitivity_analyses/gam/00_gam_settings.R')

# SETTINGS (this script) ----
PAPER.OUTCOMES <- c("MSM", "Women-to-MSM ratio")
PAPER.OUTCOME.LABELS <- c("MSM"                = paste0("Reduction in incidence among MSM (%), ", EVAL.YEAR),
                          "Women-to-MSM ratio" = "Women-to-MSM Relative Impact Ratio")
# MSA names written out in full in the paper outputs (other MSAs keep their SHIELD.TEN.MSAS name)
PAPER.MSA.NAMES <- c("LA" = "Los Angeles", "NYC" = "New York City")
PAPER.MIN.SHARE    <- 20    # show a group if its median share (%) is >= this in at least one paper outcome
                            # (10 keeps 15 of 21 groups, because ratio shares are high; 20 keeps 10)
PAPER.TOP.N.MSA    <- 3     # top groups listed for each MSA (table b)
PAPER.TOP.N.SINGLE <- 5     # top single parameters listed for each outcome (table c)
PAPER.FILL.MAX     <- 80    # heatmap color scale runs 0 to this (ratio shares reach about 80%)

PAPER.PATH <- paste0(OUT.PATH, "paper/")
dir.create(PAPER.PATH, recursive = TRUE, showWarnings = FALSE)

# LOAD ----
results.file <- paste0(OUT.PATH, "gam_variance_shares.Rdata")
if (!file.exists(results.file)) stop("No step 2 results (", results.file, "). Run step 2 first.")
results <- get(load(results.file))
missing <- setdiff(PAPER.OUTCOMES, results$outcome)
if (length(missing) > 0) stop("Outcomes not in the step 2 results: ", paste(missing, collapse = ", "))

single.file <- paste0(OUT.PATH, "gam_single_param_shares.Rdata")
single <- if (file.exists(single.file)) get(load(single.file)) else NULL

msa_name <- setNames(names(SHIELD.TEN.MSAS), SHIELD.TEN.MSAS)
msa_name <- ifelse(msa_name %in% names(PAPER.MSA.NAMES), PAPER.MSA.NAMES[msa_name], msa_name)
names(msa_name) <- SHIELD.TEN.MSAS

paper <- results %>%
    filter(outcome %in% PAPER.OUTCOMES) %>%
    mutate(outcome  = as.character(outcome),
           msa_name = msa_name[msa])
n_msas <- length(unique(paper$msa))

# GROUP CHECK NOTE ----
# The paper numbers are only final when step 1 passed for all MSAs AND step 2 was run after it
gc.file <- paste0(OUT.PATH, "group_check.Rdata")
res.time <- file.mtime(results.file)
if (!file.exists(gc.file)) {
    group_note <- "Group check: not found (run step 1)."
} else {
    gc <- get(load(gc.file))
    group_note <- paste0("Group check (step 1, ", format(gc$date, "%Y-%m-%d %H:%M"), "): ", gc$status)
    if (gc$status != "PASS" && length(gc$merge_sets) > 0)
        group_note <- paste0(group_note, ". Groups to merge: ",
                             paste(sapply(gc$merge_sets, paste, collapse = " + "), collapse = "; "))
    if (res.time < gc$date)
        group_note <- paste0(group_note, ". Step 2 results (", format(res.time, "%Y-%m-%d %H:%M"),
                             ") are older than this check: rerun step 2")
}
if (!grepl(": PASS$", group_note)) warning(group_note, call. = FALSE)

# HELPERS ----
fmt_range <- function(m, lo, hi) sprintf("%.0f (%.0f-%.0f)", m, lo, hi)
fmt_value <- function(o, x) if (grepl("ratio", o)) sprintf("%.2f", x) else sprintf("%.0f%%", x)

# Write a CSV with comment lines on top (same layout as the step 2 CSVs)
write_notes_csv <- function(df, file, notes) {
    writeLines(paste0('"# ', notes, '"'), file)
    suppressWarnings(write.table(df, file, sep = ",", row.names = FALSE, append = TRUE))
}

# a. GROUP TABLE ----
group_table <- paper %>%
    group_by(outcome, group) %>%
    summarize(median    = median(share_above_null_pct),
              min       = min(share_above_null_pct),
              max       = max(share_above_null_pct),
              n_msas_10 = sum(share_above_null_pct >= 10),
              .groups   = "drop")

# Groups shown: median >= PAPER.MIN.SHARE in at least one paper outcome,
# ordered by their average median across the paper outcomes (largest first)
shown_groups <- group_table %>%
    filter(group != "All parameters") %>%
    group_by(group) %>%
    filter(max(median) >= PAPER.MIN.SHARE) %>%
    summarize(m = mean(median)) %>%
    arrange(desc(m)) %>%
    pull(group)
hidden_groups <- setdiff(unique(group_table$group), c(shown_groups, "All parameters"))

group_wide <- tibble(group = c(shown_groups, "All parameters"))
for (o in PAPER.OUTCOMES) {
    g <- group_table %>%
        filter(outcome == o) %>%
        transmute(group,
                  cell = fmt_range(median, min, max),
                  n    = ifelse(group == "All parameters", NA, n_msas_10))
    names(g)[2:3] <- paste0(o, c(": median % (range)", ": MSAs >= 10%"))
    group_wide <- left_join(group_wide, g, by = "group")
}

write_notes_csv(group_wide, paste0(PAPER.PATH, "paper_gam_groups.csv"), c(
    paste0("Share (%) of the posterior variance of each outcome explained by each parameter group, above chance level; median (range) across ",
           n_msas, " MSAs. ", EVAL.YEAR, ", ", INTERVENTION, " vs. no intervention, ", CALIB.CODE, "."),
    paste0("Groups with a median share >= ", PAPER.MIN.SHARE, "% in at least one outcome. Not shown: ",
           paste(hidden_groups, collapse = ", "), "."),
    "Shares overlap and do not sum to 100%. 'All parameters' = all groups together (a lower bound).",
    group_note))

# b. BY-MSA TABLE ----
msa_table <- paper %>%
    group_by(outcome, msa, msa_name) %>%
    summarize(
        n_sims      = first(n_sims),
        value       = paste0(fmt_value(first(outcome), first(mean_reduction)),
                             " (SD ", fmt_value(first(outcome), first(sd_reduction)), ")"),
        all_params  = round(share_above_null_pct[group == "All parameters"]),
        top_groups  = {
            d <- tibble(g = group, s = share_above_null_pct) %>%
                filter(g != "All parameters") %>%
                slice_max(s, n = PAPER.TOP.N.MSA, with_ties = FALSE)
            paste0(d$g, " (", round(d$s), "%)", collapse = "; ")
        },
        .groups = "drop") %>%
    mutate(outcome = factor(outcome, levels = PAPER.OUTCOMES)) %>%
    arrange(outcome, msa_name) %>%
    select(outcome, msa = msa_name, n_sims,
           `Mean (SD) across sims` = value,
           `% variance explained, all parameters` = all_params,
           `Top groups (% variance explained)` = top_groups)

write_notes_csv(msa_table, paste0(PAPER.PATH, "paper_gam_by_msa.csv"), c(
    paste0("By MSA: outcome mean (SD) across posterior simulations, share explained by all parameters together and the top ",
           PAPER.TOP.N.MSA, " parameter groups (% of variance, above chance level). ", EVAL.YEAR, ", ", INTERVENTION, ", ", CALIB.CODE, "."),
    group_note))

# c. SINGLE-PARAMETER TABLE ----
if (is.null(single)) {
    cat("No single-parameter results (RUN.SINGLE.PARAMS was FALSE in step 2): table c skipped\n")
    single_table <- NULL
} else {
    single_table <- single %>%
        filter(outcome %in% PAPER.OUTCOMES) %>%
        group_by(outcome, parameter, group) %>%
        summarize(median = median(share_pct), min = min(share_pct), max = max(share_pct), .groups = "drop") %>%
        group_by(outcome) %>%
        slice_max(median, n = PAPER.TOP.N.SINGLE, with_ties = FALSE) %>%
        ungroup() %>%
        mutate(outcome = factor(outcome, levels = PAPER.OUTCOMES)) %>%
        arrange(outcome, desc(median)) %>%
        transmute(outcome, parameter, group, `median % (range)` = fmt_range(median, min, max))

    write_notes_csv(single_table, paste0(PAPER.PATH, "paper_gam_single.csv"), c(
        paste0("Top ", PAPER.TOP.N.SINGLE, " single parameters per outcome: share (%) of variance explained by the parameter alone, median (range) across ",
               n_msas, " MSAs. Chance level about 1%. Shares overlap for correlated parameters."),
        group_note))
}

# d. HEATMAP ----
plot_df <- paper %>%
    filter(group %in% c(shown_groups, "All parameters")) %>%
    mutate(group   = factor(group, levels = c("All parameters", rev(shown_groups))),   # largest on top
           outcome = factor(PAPER.OUTCOME.LABELS[outcome], levels = PAPER.OUTCOME.LABELS[PAPER.OUTCOMES]),
           dark    = share_above_null_pct > PAPER.FILL.MAX / 2)

plot <- ggplot(plot_df, aes(x = msa_name, y = group, fill = share_above_null_pct)) +
    geom_tile(color = "white", linewidth = 0.5) +
    geom_text(aes(label = round(share_above_null_pct), color = dark), size = 2.5, show.legend = FALSE) +
    scale_color_manual(values = c(`TRUE` = "white", `FALSE` = "black")) +
    scale_fill_gradient(low = "#F1F6FB", high = "#08306B", limits = c(0, PAPER.FILL.MAX),
                        breaks = seq(0, PAPER.FILL.MAX, 20),
                        labels = c(seq(0, PAPER.FILL.MAX - 20, 20), paste0(PAPER.FILL.MAX, "+")),
                        oob = scales::squish,
                        name = "% of outcome\nvariance explained") +
    facet_wrap(~ outcome, nrow = 1) +
    labs(x = NULL, y = NULL) +
    theme_bw() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          panel.grid = element_blank())

ggsave(plot = plot, filename = paste0(PAPER.PATH, "paper_gam_heatmap.png"),
       dpi = 300, width = 13, height = 2 + 0.3 * (length(shown_groups) + 1))

# e. TEXT SUMMARY ----
lines <- c(
    paste0("GAM sensitivity analysis, summary for the paper (", CALIB.CODE, ", ", INTERVENTION, " vs. no intervention, ",
           EVAL.YEAR, ", ", n_msas, " MSAs)"),
    paste0("Made ", format(Sys.time(), "%Y-%m-%d %H:%M"), " from gam_variance_shares.Rdata (",
           format(res.time, "%Y-%m-%d %H:%M"), ")"),
    group_note,
    "Shares = % of the outcome's posterior variance explained by a parameter group, above chance level; median (range) across MSAs.",
    "")

for (i in seq_along(PAPER.OUTCOMES)) {
    o   <- PAPER.OUTCOMES[i]
    val <- paper %>% filter(outcome == o, group == "All parameters")
    gt  <- group_table %>% filter(outcome == o, group != "All parameters") %>% arrange(desc(median))
    ref <- group_table %>% filter(outcome == o, group == "All parameters")
    every_msa <- gt %>% filter(n_msas_10 == n_msas) %>% pull(group)
    lo <- which.min(val$mean_reduction)
    hi <- which.max(val$mean_reduction)

    lines <- c(lines,
        paste0(i, ". ", PAPER.OUTCOME.LABELS[o]),
        paste0("   a. Mean across sims ranges from ", fmt_value(o, val$mean_reduction[lo]), " (", val$msa_name[lo], ") to ",
               fmt_value(o, val$mean_reduction[hi]), " (", val$msa_name[hi], ")."),
        paste0("   b. All parameters together explain ", fmt_range(ref$median, ref$min, ref$max), "% of the variance."),
        paste0("   c. Largest groups: ",
               paste0(head(gt$group, 3), " ", fmt_range(head(gt$median, 3), head(gt$min, 3), head(gt$max, 3)), "%",
                      collapse = "; "), "."),
        paste0("   d. Groups explaining >= 10% in every MSA: ",
               if (length(every_msa) > 0) paste(every_msa, collapse = "; ") else "none", "."))
    if (!is.null(single_table)) {
        top1 <- single_table %>% filter(outcome == o) %>% slice(1)
        lines <- c(lines, paste0("   e. Top single parameter: ", top1$parameter, " (", top1$group, "), ",
                                 top1$`median % (range)`, "%."))
    }
    lines <- c(lines, "")
}

writeLines(lines, paste0(PAPER.PATH, "paper_gam_summary.txt"))
cat(lines, sep = "\n")
cat("Done. Paper outputs in", PAPER.PATH, "\n")
