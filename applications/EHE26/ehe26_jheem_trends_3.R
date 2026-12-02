# EHE26 STEP 3: how closely does JHEEM follow the surveillance data, state by state?
#
# Purpose
#   Figure 11 compares the MEDIAN state. A good median can hide states where the model is too
#   high and others where it is too low. This step compares JHEEM with the observed data for EACH
#   state, in every year with reported data, and summarises how well they match.
#
#   Example, PrEP-to-need (total), Maryland 2024:
#     1. observed: AIDSVu PrEP users / CDC need in 2017-2018        35.1%
#     2. JHEEM, fixed 2017-2018 need (same definition as the data)  28.5%  -> 6.6 points below the data
#     3. JHEEM, need of same year                                   17.4%  -> 17.7 points below the data
#   Line 3 is lower than line 2 because the model's PrEP need grows after 2017-2018.
#   The data cannot show this: CDC estimated PrEP need only for 2017-2018.
#
# This step does NOT load simulations. It reads tables written by the earlier scripts:
#   1. observed_headline_trends.csv   ehe26_data_trends.R (and observed_prep_users.csv)
#   2. jheem_baseline_by_state.csv    step 2 (ehe26_jheem_trends_2.R)
#   3. jheem_prep_by_group.csv        step 2 (model PrEP need compared with 2017-2018)
#   Run step 2 first. Then source this file (seconds).
#
# What is compared
#   1. Every measure in figure 11, for every state with a JHEEM model.
#   2. Every year with BOTH observed data and model output, from FIT.FROM.YEAR to LAST.DATA.YEAR.
#   3. JHEEM value = median across simulations. JHEEM interval = 2.5th to 97.5th percentile across simulations.
#   4. PrEP-to-need is compared twice: JHEEM with the fixed 2017-2018 need (same definition as the
#      data) and JHEEM with the need of the same year.
#   5. PrEP users (% of 2019): data and JHEEM are each divided by their own 2019 value, so this
#      compares GROWTH only (both are 100 in 2019). "Points" for this measure = % of the 2019 level.
#      Example: data 160, JHEEM 140 in 2024 -> -20 points: JHEEM grew 40% since 2019, the data 60%.
#
# Fit measures: one row per state x measure x JHEEM version. In percentage points unless noted.
#   1. n.years             years compared
#   2. mean.diff           average of (JHEEM - observed). Positive = model too high on average.
#                          Example: observed 30, 35, 40%; JHEEM 28, 32, 35% -> mean.diff = -3.3 points
#   3. mean.abs.diff       average of |JHEEM - observed|: the size of the miss, either direction.
#   4. mean.rel.diff.pct   average of (JHEEM - observed) / observed, in %. Useful when levels are low.
#                          Early PrEP years (tiny values) can make this large.
#   5. coverage.pct        % of years where the observed value is inside the JHEEM 95% interval.
#                          The interval is the spread across simulations only. It does not include
#                          error in the data, so low coverage is common when simulations are tight.
#   6. last.year, last.observed, last.jheem, last.diff
#                          the last year with data, both values and JHEEM - observed in that year.
#                          This is where the projection starts, so it matters most for 2026-2030.
#   7. obs.slope, jheem.slope   average change per year (points per year, straight line through the years)
#      slope.ratio         jheem.slope / obs.slope. 1 = same pace; 0.5 = model improves half as fast.
#                          Unstable when the observed slope is near 0.
#   8. obs.change, jheem.change   change from CHANGE.FROM.YEAR (2019) to the last year with data.
#   9. need.vs.2017.2018   PrEP rows only: the model's PrEP need in LAST.DATA.YEAR / its 2017-2018 level.
#                          Example: 1.4 = the model has 40% more people with a PrEP indication than in
#                          2017-2018. The larger this is, the further the two JHEEM PrEP lines split apart.
#
# What it makes (in OUT.DIR)
#   1. jheem_fit_by_state.csv          the fit measures above, per state
#   2. jheem_fit_summary.csv           the same across states (median, number of states too high / too low,
#                                      correlation between observed and JHEEM change since 2019)
#   3. fig16_fit_<measure>.png         one figure per measure: one panel per state, data vs JHEEM
#   4. fig17_fit_heatmap.png           mean.diff and last.diff for every state and measure
#   5. fig18_fit_change_since_2019.png observed change since 2019 vs JHEEM change, one dot per state
#   6. fig19_prep_need_growth.png      PrEP: gap between the two JHEEM lines vs growth in model need

source('../jheem_analyses/applications/EHE26/ehe26_jheem_settings.R')
library(ggplot2)
library(dplyr)
library(tidyr)

# 1. SETTINGS ----
LAST.DATA.YEAR = 2024        # last year compared (and shading starts after it)
FIT.FROM.YEAR = 2013         # first year compared (step 1 saves model years from 2013)
CHANGE.FROM.YEAR = 2019      # EHE launch: start of the change compared in figure 18
MIN.YEARS = 3                # slopes need at least this many years
FIG16.TO.YEAR = 2030         # figure 16 also shows the start of the projection, to this year
HEATMAP.LIMIT = 15           # figure 17 colour scale stops at +/- this many points (larger values still printed)

# Names used in the figures for each JHEEM version
V.FIXED = 'JHEEM, fixed 2017-2018 need'
V.SAME = 'JHEEM, need of same year'
V.ONLY = 'JHEEM'
COLS.VERSION = setNames(c('#2a78d6', '#eb6834', '#2a78d6'), c(V.FIXED, V.SAME, V.ONLY))
COLS.EXPANSION = c(Expansion = '#2a78d6', `Non-expansion` = '#eb6834')

# Short measure names for figure columns and panels
SHORT = c(`PrEP-to-need, total` = 'PrEP-to-need, total',
          `PrEP-to-need, males` = 'PrEP-to-need, males',
          `PrEP users, total (% of 2019)` = 'PrEP users, total',
          `PrEP users, males (% of 2019)` = 'PrEP users, males',
          `Viral suppression, diagnosed total` = 'Suppression, total',
          `Viral suppression, diagnosed MSM` = 'Suppression, MSM',
          `Awareness of status, all` = 'Awareness',
          `Tested in past year, total(BRFSS)` = 'Tested, total',
          `Tested in past year, MSM (BRFSS)` = 'Tested, MSM')
short.name = function(h) ifelse(h %in% names(SHORT), SHORT[h], h)

# "How to read" note, as in the other scripts
how.to.read = function(x.axis, y.axis, read)
    paste0('X axis: ', x.axis, '\nY axis: ', y.axis, '\nHow to read:\n',
           paste0('  ', seq_along(read), '. ', read, collapse = '\n'))
READ.STYLE = theme(plot.subtitle = element_text(size = 9.5, colour = 'grey25', lineheight = 1.15,
                                                margin = margin(t = 2, b = 10)))
FIT.THEME = list(theme_minimal(base_size = 10),
                 theme(legend.position = 'top', legend.justification = 'left',
                       legend.key.width = unit(2.2, 'lines'),
                       plot.caption = element_text(hjust = 0, colour = 'grey30', size = 9),
                       panel.grid.minor = element_blank(),
                       strip.text = element_text(face = 'bold', hjust = 0)),
                 READ.STYLE)

# 2. READ THE TABLES ----
read.input = function(name)
{
    f = file.path(OUT.DIR, name)
    if (!file.exists(f))
        stop(f, " is missing. Run ehe26_data_trends.R and step 2 first.")
    read.csv(f)
}
observed = read.input('observed_headline_trends.csv') %>%
    select(state, headline, expansion, year, observed = value)
# PrEP users (% of 2019), total and males: added after the PrEP-to-need measures, as in figure 11
observed.users = read.input('observed_prep_users.csv') %>%
    select(state, headline, expansion, year, observed = value)
HEADLINE = unique(observed$headline)
HEADLINE = append(HEADLINE, unique(observed.users$headline), after = max(grep('^PrEP', HEADLINE)))
observed = bind_rows(observed, observed.users)

# JHEEM version name: PrEP has two, the other measures one
model = read.input('jheem_baseline_by_state.csv') %>%
    mutate(jheem = case_when(version == 'JHEEM baseline, need of same year' ~ V.SAME,
                             grepl('^PrEP-to-need', headline) ~ V.FIXED,
                             TRUE ~ V.ONLY))

# Model PrEP need in LAST.DATA.YEAR compared with 2017-2018 (for the PrEP rows)
need.growth = read.input('jheem_prep_by_group.csv') %>%
    filter(measure == 'PrEP indications / 2017-2018 mean', year == LAST.DATA.YEAR,
           group %in% c('All', 'Male')) %>%
    transmute(state, headline = ifelse(group == 'All', 'PrEP-to-need, total', 'PrEP-to-need, males'),
              need.vs.2017.2018 = median)

states.used = intersect(unique(model$state), unique(observed$state))
expansion.by.state = observed %>% distinct(state, expansion)
print(paste0(length(states.used), " states with both JHEEM and observed data"))

# 3. JOIN, YEAR BY YEAR ----
# One row per state x measure x JHEEM version x year with data
compared = model %>%
    filter(state %in% states.used) %>%
    inner_join(observed %>% select(-expansion), by = c('state', 'headline', 'year')) %>%
    left_join(expansion.by.state, by = 'state') %>%
    filter(year >= FIT.FROM.YEAR, year <= LAST.DATA.YEAR, !is.na(observed), !is.na(median)) %>%
    mutate(diff = 100 * (median - observed),
           rel.diff = ifelse(observed > 0, 100 * (median - observed) / observed, NA),
           inside = observed >= lower & observed <= upper)

# 4. FIT MEASURES, PER STATE ----
slope = function(x, y)
    if (sum(!is.na(y)) >= MIN.YEARS) unname(coef(lm(y ~ x))[2]) else NA_real_
change.since = function(x, y)
    if (CHANGE.FROM.YEAR %in% x && max(x) > CHANGE.FROM.YEAR) y[x == max(x)] - y[x == CHANGE.FROM.YEAR] else NA_real_

fit = compared %>%
    group_by(state, expansion, headline, jheem) %>%
    arrange(year, .by_group = T) %>%
    summarise(n.years = n(), first.year = min(year), last.year = max(year),
              mean.diff = mean(diff),
              mean.abs.diff = mean(abs(diff)),
              mean.rel.diff.pct = mean(rel.diff, na.rm = T),
              coverage.pct = 100 * mean(inside),
              last.observed = 100 * observed[year == max(year)],
              last.jheem = 100 * median[year == max(year)],
              last.diff = diff[year == max(year)],
              obs.slope = 100 * slope(year, observed),
              jheem.slope = 100 * slope(year, median),
              obs.change = 100 * change.since(year, observed),
              jheem.change = 100 * change.since(year, median),
              .groups = 'drop') %>%
    left_join(need.growth, by = c('state', 'headline')) %>%
    # order of measures and versions in tables and figures (set after the join, which drops it)
    mutate(slope.ratio = jheem.slope / obs.slope,
           headline = factor(headline, levels = HEADLINE),
           jheem = factor(jheem, levels = names(COLS.VERSION))) %>%
    arrange(headline, jheem, state)
# need.vs.2017.2018 applies to the PrEP rows only
fit$need.vs.2017.2018[!grepl('^PrEP-to-need', fit$headline)] = NA

# 5. SUMMARY ACROSS STATES ----
safe.cor = function(x, y)
    if (sum(complete.cases(x, y)) >= 3) cor(x, y, use = 'complete.obs') else NA_real_
fit.summary = fit %>%
    group_by(headline, jheem) %>%
    summarise(n.states = n(),
              median.n.years = median(n.years),
              median.mean.diff = median(mean.diff),
              states.too.high = sum(mean.diff > 0),
              states.too.low = sum(mean.diff < 0),
              median.mean.abs.diff = median(mean.abs.diff),
              median.coverage.pct = median(coverage.pct),
              median.last.diff = median(last.diff),
              median.slope.ratio = median(slope.ratio, na.rm = T),
              median.obs.change = median(obs.change, na.rm = T),
              median.jheem.change = median(jheem.change, na.rm = T),
              change.correlation = safe.cor(obs.change, jheem.change),
              .groups = 'drop')

write.csv(fit, file.path(OUT.DIR, 'jheem_fit_by_state.csv'), row.names = F)
write.csv(fit.summary, file.path(OUT.DIR, 'jheem_fit_summary.csv'), row.names = F)
print(as.data.frame(fit.summary %>% mutate(across(where(is.numeric), ~ round(.x, 2)))))

# 6. FIGURE 16: ONE FIGURE PER MEASURE, ONE PANEL PER STATE ----
# Panels are sorted by mean.diff of the main JHEEM version (fixed need for PrEP):
# model too low first, model too high last. The panel title shows that mean.diff
# (and, for PrEP, how much the model's need has grown since 2017-2018).
file.slug = function(h) gsub('[^a-z0-9]+', '_', tolower(short.name(h)))

plot.state.fit = function(h)
{
    main.version = if (grepl('^PrEP-to-need', h)) V.FIXED else V.ONLY
    f = fit %>% filter(headline == h, jheem == main.version) %>% arrange(mean.diff)
    strip = paste0(f$state, ': ', sprintf('%+.1f', f$mean.diff), ' pts',
                   ifelse(is.na(f$need.vs.2017.2018), '',
                          paste0(', need x', sprintf('%.2f', f$need.vs.2017.2018))))
    names(strip) = f$state

    d.model = model %>%
        filter(headline == h, state %in% f$state, year >= FIT.FROM.YEAR, year <= FIG16.TO.YEAR) %>%
        mutate(state = factor(strip[state], levels = strip))
    d.obs = observed %>%
        filter(headline == h, state %in% f$state, year >= FIT.FROM.YEAR, !is.na(observed)) %>%
        mutate(state = factor(strip[state], levels = strip))

    read = c('Black dots and line = observed data. Blue = JHEEM median across simulations; band = JHEEM 95% interval.',
             paste0('Panel title = state: mean of (JHEEM - observed) over the years with data, in percentage points. ',
                    'Panels go from model too low (first) to model too high (last).'),
             paste0('After ', LAST.DATA.YEAR, ' (shading) = JHEEM projection only.'))
    if (grepl('^PrEP-to-need', h))
        read = c(read,
                 paste0('Orange dashed = JHEEM with the need of the same year. "need x1.40" = the model\'s PrEP need in ',
                        LAST.DATA.YEAR, ' is 40% above its 2017-2018 level: the larger it is, the further orange falls below blue.'))

    ggplot() +
        annotate('rect', xmin = LAST.DATA.YEAR, xmax = FIG16.TO.YEAR, ymin = -Inf, ymax = Inf, fill = 'grey95') +
        geom_ribbon(data = d.model %>% filter(jheem == main.version),
                    aes(year, ymin = 100 * lower, ymax = 100 * upper), fill = '#2a78d6', alpha = 0.18) +
        geom_line(data = d.model, aes(year, 100 * median, colour = jheem, linetype = jheem), linewidth = 0.8) +
        geom_line(data = d.obs, aes(year, 100 * observed), colour = 'grey15', linewidth = 0.4) +
        geom_point(data = d.obs, aes(year, 100 * observed), colour = 'grey15', size = 1.1) +
        facet_wrap(~ state, ncol = 8) +
        scale_colour_manual(values = COLS.VERSION, name = NULL) +
        scale_linetype_manual(values = setNames(c('solid', 'dashed', 'solid'), names(COLS.VERSION)), name = NULL) +
        scale_x_continuous(breaks = seq(2015, FIG16.TO.YEAR, 5)) +
        labs(x = NULL, y = if (grepl('%', h)) h else paste0(h, ' (%)'),
             title = paste0(h, ': JHEEM vs observed data, state by state'),
             subtitle = how.to.read(x.axis = 'calendar year.',
                                    y.axis = paste0(h, ', in percent.'),
                                    read = read),
             caption = paste0('JHEEM "', SIMSET.FILE, '" simsets (', CALIBRATION.CODE, '). Years compared: ',
                              FIT.FROM.YEAR, '-', LAST.DATA.YEAR, ', where both exist.')) +
        FIT.THEME +
        theme(strip.text = element_text(face = 'bold', hjust = 0, size = 8))
}

for (h in intersect(HEADLINE, unique(fit$headline)))
{
    n.rows = ceiling(length(unique(fit$state[fit$headline == h])) / 8)
    ggsave(file.path(OUT.DIR, paste0('fig16_fit_', file.slug(h), '.png')), plot.state.fit(h),
           width = 16, height = 3.2 + 2.1 * n.rows, dpi = 200, bg = 'white')
}

# 7. FIGURE 17: HEATMAP OF THE MISS, EVERY STATE AND MEASURE ----
# Left: mean.diff (average over the years). Right: last.diff (last year with data).
# Orange = JHEEM too high, blue = JHEEM too low, gray = close.
# Column label: measure on two lines, then the JHEEM version for PrEP (e.g. "PrEP-to-need\ntotal\nfixed need")
heat.label = function(h, v)
    paste0(sub(', ', '\n', short.name(as.character(h))),
           ifelse(v == V.FIXED, '\nfixed need', ifelse(v == V.SAME, '\nsame-year need', '')))
heat = fit %>%
    mutate(column = heat.label(headline, jheem),
           column = factor(column, levels = unique(column[order(headline, jheem)]))) %>%
    select(state, expansion, column, `Average over years with data` = mean.diff,
           `Last year with data` = last.diff) %>%
    pivot_longer(c(`Average over years with data`, `Last year with data`), names_to = 'metric', values_to = 'diff') %>%
    mutate(state = factor(state, levels = rev(sort(unique(state)))))

fig17 = ggplot(heat, aes(column, state, fill = pmax(pmin(diff, HEATMAP.LIMIT), -HEATMAP.LIMIT))) +
    geom_tile(colour = 'white', linewidth = 0.6) +
    geom_text(aes(label = sprintf('%.0f', diff)), size = 2.4, colour = 'grey15') +
    facet_grid(expansion ~ metric, scales = 'free_y', space = 'free_y') +
    scale_fill_gradient2(low = '#2a78d6', mid = '#f2f2f2', high = '#eb6834', midpoint = 0,
                         limits = c(-HEATMAP.LIMIT, HEATMAP.LIMIT),
                         name = 'JHEEM - observed\n(percentage points)') +
    scale_x_discrete(position = 'top') +
    labs(x = NULL, y = NULL,
         title = 'How far JHEEM is from the observed data, by state and measure',
         subtitle = how.to.read(
             x.axis = 'measure (PrEP twice: JHEEM with the fixed 2017-2018 need, and with the need of the same year).',
             y.axis = 'state, split by Medicaid expansion.',
             read = c('Number in each cell = JHEEM - observed, in percentage points. Orange = model too high; blue = too low.',
                      'PrEP "fixed need" = JHEEM with the 2017-2018 need (same definition as the data); "same-year need" = need of that year.',
                      paste0('Left: average over all years with data (', FIT.FROM.YEAR, '-', LAST.DATA.YEAR,
                             '). Right: the last year with data, where the projection starts.'),
                      paste0('Colours stop at +/-', HEATMAP.LIMIT, ' points; the number shows the full value.'))),
         caption = 'Data years differ by measure: awareness to 2022, suppression to 2023, PrEP and testing to 2024. BRFSS testing has gaps in some states.') +
    FIT.THEME +
    theme(axis.text.x.top = element_text(size = 7.5, lineheight = 0.95, angle = 0, hjust = 0.5),
          axis.text.y = element_text(size = 7.5), panel.grid = element_blank(),
          legend.position = 'right', legend.justification = 'center',
          strip.text.y = element_text(angle = 0))

ggsave(file.path(OUT.DIR, 'fig17_fit_heatmap.png'), fig17, width = 16, height = 11, dpi = 200, bg = 'white')

# 8. FIGURE 18: DOES JHEEM REPRODUCE EACH STATE'S CHANGE SINCE 2019? ----
# One dot per state. On the diagonal = JHEEM changed as much as the data.
# Correlation (r) in the panel title: do states that improved more in the data also improve more in JHEEM?
# The end year is each state's last year with data. It is the same for most states, but BRFSS
# testing has gaps, so a few states end earlier. The panel title shows the most common end year.
most.common = function(x) as.numeric(names(which.max(table(x))))
change = fit %>%
    filter(!is.na(obs.change), !is.na(jheem.change)) %>%
    left_join(fit.summary %>% select(headline, jheem, change.correlation), by = c('headline', 'jheem')) %>%
    group_by(headline, jheem) %>%
    mutate(end.year = most.common(last.year),
           n.other.end = sum(last.year != end.year)) %>%
    ungroup() %>%
    mutate(panel = paste0(short.name(as.character(headline)),
                          ifelse(jheem == V.ONLY, '', paste0(' (', sub('JHEEM, ', '', jheem), ')')),
                          '\nr = ', sprintf('%.2f', change.correlation), ', ', CHANGE.FROM.YEAR, '-', end.year,
                          ifelse(n.other.end > 0, paste0(' (', n.other.end, ' states end earlier)'), '')))
change$panel = factor(change$panel, levels = unique(change$panel[order(change$headline, change$jheem)]))

fig18 = ggplot(change, aes(obs.change, jheem.change)) +
    geom_abline(slope = 1, intercept = 0, colour = 'grey50', linetype = 'dashed') +
    geom_hline(yintercept = 0, colour = 'grey80') + geom_vline(xintercept = 0, colour = 'grey80') +
    geom_point(aes(colour = expansion), size = 2) +
    ggrepel::geom_text_repel(aes(label = state), size = 2.4, colour = 'grey30', max.overlaps = 20,
                             segment.colour = 'grey70', segment.size = 0.2) +
    facet_wrap(~ panel, scales = 'free', ncol = 4) +
    scale_colour_manual(values = COLS.EXPANSION, name = NULL) +
    labs(x = paste0('Observed change since ', CHANGE.FROM.YEAR, ' (percentage points)'),
         y = paste0('JHEEM change since ', CHANGE.FROM.YEAR, ' (percentage points)'),
         title = paste0('Does JHEEM reproduce how much each state changed since ', CHANGE.FROM.YEAR, '?'),
         subtitle = how.to.read(
             x.axis = paste0('change in the observed data from ', CHANGE.FROM.YEAR, ' to the last year with data.'),
             y.axis = 'JHEEM change over the same years (median across simulations).',
             read = c('One dot per state. Dashed line = same change in JHEEM and the data.',
                      'Below the dashed line = JHEEM improves less than the data; above = more.',
                      'r = correlation across states: near 1 = states that improved more in the data also improve more in JHEEM.')),
         caption = 'States without data in 2019 or a later year are left out. Axes differ by panel.') +
    FIT.THEME

n.panels = length(unique(change$panel))
ggsave(file.path(OUT.DIR, 'fig18_fit_change_since_2019.png'), fig18, width = 15,
       height = 3.2 + 3.4 * ceiling(n.panels / 4), dpi = 200, bg = 'white')

# 9. FIGURE 19: WHY THE TWO JHEEM PrEP LINES SPLIT ----
# x = the model's PrEP need in LAST.DATA.YEAR / its 2017-2018 level
# y = gap between the two JHEEM lines in LAST.DATA.YEAR (fixed need minus need of same year)
gap = fit %>%
    filter(grepl('^PrEP-to-need', headline)) %>%
    select(state, expansion, headline, jheem, last.jheem, need.vs.2017.2018) %>%
    pivot_wider(names_from = jheem, values_from = last.jheem) %>%
    mutate(gap = .data[[V.FIXED]] - .data[[V.SAME]])

fig19 = ggplot(gap, aes(need.vs.2017.2018, gap)) +
    geom_vline(xintercept = 1, colour = 'grey60', linetype = 'dashed') +
    geom_point(aes(colour = expansion), size = 2) +
    ggrepel::geom_text_repel(aes(label = state), size = 2.4, colour = 'grey30', max.overlaps = 20,
                             segment.colour = 'grey70', segment.size = 0.2) +
    facet_wrap(~ headline) +
    scale_colour_manual(values = COLS.EXPANSION, name = NULL) +
    labs(x = paste0('Model PrEP need in ', LAST.DATA.YEAR, ' / model PrEP need in 2017-2018'),
         y = paste0('Fixed-need minus same-year-need PrEP-to-need in ', LAST.DATA.YEAR, ' (percentage points)'),
         title = 'Why the two JHEEM PrEP-to-need lines split: growth in the model\'s PrEP need',
         subtitle = how.to.read(
             x.axis = paste0('how much the model\'s PrEP need grew from 2017-2018 to ', LAST.DATA.YEAR,
                             '. 1 = no change; 1.4 = 40% more people with an indication.'),
             y.axis = 'the gap between the two JHEEM lines in figure 11 (blue minus orange), in percentage points.',
             read = c('One dot per state. Further right = the model\'s need grew more.',
                      'If the dots rise to the right, the decline in the same-year ratio comes from growing need, not from fewer PrEP users.',
                      'The observed ratio keeps the 2017-2018 need fixed, so it cannot show this growth.')),
         caption = 'Model PrEP need is calibrated to CDC 2017-2018 only (loosely); later years follow the model\'s prep.indication trend.') +
    FIT.THEME

ggsave(file.path(OUT.DIR, 'fig19_prep_need_growth.png'), fig19, width = 12, height = 6.5, dpi = 200, bg = 'white')

print(paste0("Saved jheem_fit_by_state.csv, jheem_fit_summary.csv and figures 16-19 to ", OUT.DIR))
