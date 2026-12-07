# ****************************************************************************************************
# 02 PRETTY CALIBRATION PLOTS: CALIBRATION FIGURES FOR THE MANUSCRIPT ----
# ****************************************************************************************************
# Plots the calibration fit (model against surveillance data) from the baseline calibration
# simsets, and saves the figures in the same figures/ folder as the analysis.
#
# 1. It does not use 00_settings.R or the result arrays. It reads the calibration simsets
#    directly and has its own settings below.
# 2. It can run at any point; it does not depend on the other numbered scripts.
# 3. The figures go to <root>/shield/outputs/<CALIB.NAME>/figures/. Keep CALIB.NAME the same as
#    in 00_settings.R, and the calibration figures land next to the analysis figures.
#
# HELPERS
#   pretty_plots_helper_functions.R          (this folder) shield.plot() and its data layer
#   pretty_plots_style.R                     (this folder) years, colours, theme, labels, sizes
#                                            and save.shield.fig(). Sourced by the helper file.
#   ../calibration/calibration_helper_functions.R   load.calib.simsets()
# ****************************************************************************************************

# ---- DEPENDENCIES ----
source('../jheem_analyses/commoncode/locations_of_interest.R')
source("../jheem_analyses/applications/SHIELD/shield_specification.R")
source('../jheem_analyses/applications/SHIELD/analysis/calibration/calibration_helper_functions.R')
source('../jheem_analyses/applications/SHIELD/analysis/intervention/pretty_plots_helper_functions.R')


# ---- SETTINGS ----
# 1. CALIB.NAME: the calibration to plot. It also names the output folder.
# 2. N.SIM: how many sims the calibration run kept (the "-800" in the simset folder name).
CALIB.NAME <- "calib.10.20.stage4"
N.SIM      <- 1000

# ---- OUTPUT FOLDER ----
print(paste("Root directory is set to: ", ROOT.DIR))
FIG.DIR <- shield.fig.path(CALIB.NAME, create = TRUE)
print(paste("Figures will be written to: ", FIG.DIR))


# READ DATA ----
calib.simsets <- load.calib.simsets(
    locations         = SHIELD.TEN.MSAS,
    calibration.codes = CALIB.NAME,
    n.sim             = N.SIM
)

# PLOT CALIBRATIONS----
{
    SHIELD.DEFAULT.WINDOW <- "manuscript2000"
    CITIES<- c("Atlanta","Chicago")
    
    p1<-shield.plot(calib.simsets, "diagnosis.ps", locations = CITIES,overlay.locations = F,
                    log.y = TRUE,
                    show.sources = T,
                    title = "P&S Syphilis Diagnoses",
                    titles = c(Atlanta = "A. Atlanta–Sandy Springs",
                               Chicago = "B. Chicago–Naperville"));p1
    p2<-shield.plot(calib.simsets, "diagnosis.ps", locations = CITIES,split.by = "sex",overlay.locations = F,
                    log.y = TRUE,show.sources = T,
                    title = "P&S Syphilis Diagnoses, by Sex",
                    titles = c(Atlanta = "C. Atlanta–Sandy Springs",
                               Chicago = "D. Chicago–Naperville"));p2
    p3<-shield.plot(calib.simsets, "prop.male.ps.diag.among.msm", locations = CITIES,overlay.locations = F,
                    log.y = F, show.sources = T,
                    shape.by = "both",show.data = T,
                    title = "Proportion of Male P&S Syphilis Diagnoses among MSM",
                    titles = c(Atlanta = "E. Atlanta–Sandy Springs",
                               Chicago = "F. Chicago–Naperville"));p3
    # p4<-shield.plot(calib.simsets, "incidence", locations = CITIES,
    #                 log.y = TRUE,show.sources = F,
    #                 title = "F. Syphilis Incidence");p4
    
    
    #putting them together
    plt<- (p1/p2/p3)&
        theme(panel.spacing.x = unit(2, "lines")) ;plt
    # plt<- (p0 /p1)/(p2+p3) ;plt
    # +plot_layout(guides = "collect") & theme(legend.position = "bottom");plt
    
    ggsave(file.path(FIG.DIR, "fig2-calibration.png"), plt,
           width = 9, height = 12, dpi = 300, bg = "white")
}

#historical fit plots for supplement
SHIELD.DEFAULT.WINDOW <- "history"
# panel titles: spell out LA and NYC (the same display names as 00_settings.R); others unchanged
CITY.TITLES <- c(LA = "Los Angeles", NYC = "New York")
{
    CITIES<- SHIELD.TEN.MSAS
    ncol=5
    p1<-shield.plot(calib.simsets, "diagnosis.total", locations = CITIES,overlay.locations = F, titles = CITY.TITLES,
                    log.y = F,free.y = T,ncol = ncol,
                    show.sources = T,show.proj.line = T,
                    title = "Total Syphilis Diagnoses");p1
    p2<-shield.plot(calib.simsets, "diagnosis.ps", locations = CITIES,overlay.locations = F, titles = CITY.TITLES,
                    log.y = F,free.y = T,ncol = ncol,
                    show.sources = T,show.proj.line = T,
                    title = "P&S Syphilis Diagnoses");p2
    p3<-shield.plot(calib.simsets, "diagnosis.ps", locations = CITIES,overlay.locations = F, titles = CITY.TITLES,
                    log.y = F,free.y = T,ncol = ncol,
                    split.by = "sex",
                    show.sources = T,show.proj.line = T,
                    title = "P&S Syphilis Diagnoses by Sex");p3
    p4<-shield.plot(calib.simsets, "diagnosis.ps", locations = CITIES,overlay.locations = F, titles = CITY.TITLES,
                    log.y = F,free.y = T,ncol = ncol,
                    split.by = "race",
                    show.sources = T,show.proj.line = T,
                    title = "P&S Syphilis Diagnoses by Race");p4
    p5<-shield.plot(calib.simsets, "prop.male.ps.diag.among.msm", locations = CITIES,overlay.locations = F, titles = CITY.TITLES,
                    log.y = F,free.y = T,ncol = ncol,
                    show.sources = T,show.proj.line = T,
                    shape.by = "both",show.data = T,
                    title = "Proportion of P&S Diagnosis among MSM");p5
    
    # saving: 10 cities in a 5 x 2 grid, each as png and pdf
    save.shield.fig(p1, "supplement-calibration-diagnosis-total",     size = "panel", ncol = ncol)
    save.shield.fig(p2, "supplement-calibration-diagnosis-ps",        size = "panel", ncol = ncol)
    save.shield.fig(p3, "supplement-calibration-diagnosis-ps-by-sex", size = "panel", ncol = ncol)
    save.shield.fig(p4, "supplement-calibration-diagnosis-ps-by-race", size = "panel", ncol = ncol)
    save.shield.fig(p5, "supplement-calibration-prop-ps-msm",         size = "panel", ncol = ncol)
}