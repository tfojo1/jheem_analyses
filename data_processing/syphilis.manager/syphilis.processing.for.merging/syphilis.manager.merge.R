#Use this code to merge the different saved sections of the census manager into a complete version

# RUN ALL OF THESE SECTION TO RE-CREATE THE SYPHILIS MANAGER ENTIRELY -----------------------------------------------------------------
# source('data_processing/syphilis.manager/syphilis.processing.for.merging/section1.processing.R')
# source('data_processing/syphilis.manager/syphilis.processing.for.merging/section2.processing.R')
# source('data_processing/syphilis.manager/syphilis.processing.for.merging/section3.processing.R')
# source('data_processing/syphilis.manager/syphilis.processing.for.merging/section4.processing.R')

# MERGE -------------------------------------------------------------------

#LOAD the saved sections of the syphilis manager (after you've made the changes to a particular section)
Q_ROOT <- Sys.getenv("Q_ROOT", "Q:")
section_dir <- Sys.getenv("SECTION_DIR", file.path(Q_ROOT, "data_managers/data.manager.merge"))
section1 = load.data.manager(name="syphilis.manager_section1", file=file.path(section_dir, "syphilis.manager_section1.rdata"))
section2 = load.data.manager(name="syphilis.manager_section2", file=file.path(section_dir, "syphilis.manager_section2.rdata"))
section3 = load.data.manager(name="syphilis.manager_section3", file=file.path(section_dir, "syphilis.manager_section3.rdata"))
section4 = load.data.manager(name="syphilis.manager_section1", file=file.path(section_dir, "syphilis.manager_section4.rdata"))

#MERGE the Sections
section3$import.data(section1) #This order doesn't matter, do it this way: big.one$importdata(smaller.one)
section3$import.data(section2)
section3$import.data(section4)

syphilis.manager = section3

#Source code to create proportion of congenital syphilis births (Zoe):
source('data_processing/syphilis.manager/mergecode_proportion.of.congenital.syphilis.births.R')

# Source code to transfer Adult population from HIV surveillance manager to syphilis manager (Nick):
source('data_processing/transfer_adult_population_to_syphilis_manager.R')

#Aggregate syphilis data into total.syphilis.diagnoses (Nick):
syphilis.manager$register.source('cdc.summed', parent.source= "NNDSS", full.name = 'CDC Summed Data', short.name = 'cdc.summed') #This is data from atlas summed into total syphilis dx
source('data_processing/syphilis.manager/syphilis.processing.for.merging/compute_total_syphilis_diagnoses.R')

# Aggregate Outcomes from County to MSA using a New Method-2026 (Andrew) 
source('data_processing/syphilis.manager/syphilis.processing.for.merging/new.aggregation.method.R')

# Calculates outcomes 'estimated.count.msm' and 'ps.diag.rate.among.msm': 
source('data_processing/syphilis.manager/mergecode_ps.diag.rate.among.msm.R')

# Calculates outcome 'Proportion.of.eligible.men.receiving.prep' (Zoe). Uses the MSA prep data from new.aggregation.method.R, so keep it after that:
source('data_processing/syphilis.manager/mergecode_proportion.of.eligible.men.receiving.prep.R')

# Inspect Marginals QA Check ----------------------------------------------
syphilis.manager$inspect_marginals()

#Resolving 1 data issue identified from inspect_maginals from lack of age data:
remove.data(
    data.manager=syphilis.manager,
    outcome = "ps.syphilis.diagnoses",
    source= "cdc.sti",
    ontology.name = "cdc.sti",
    dimension.values = list(age=c('0-14 years', '15-19 years', '20-24 years', '25-29 years', '30-34 years', '35-39 years', '40-44 years', '45-54 years', '55-64 years', '65+ years'), location="32031", year="2021"),
    metric = "estimate",
    details.for.removal = "removed",
    url.for.removal = "url"
)

remove.data(
    data.manager=syphilis.manager,
    outcome = "early.syphilis.diagnoses",
    source= "cdc.sti",
    ontology.name = "cdc.sti",
    dimension.values = list(age=c('0-14 years', '15-19 years', '20-24 years', '25-29 years', '30-34 years', '35-39 years', '40-44 years', '45-54 years', '55-64 years', '65+ years'), location="32031", year="2021"),
    metric = "estimate",
    details.for.removal = "removed",
    url.for.removal = "url"
)

remove.data(
    data.manager=syphilis.manager,
    outcome = "unknown.duration.or.late.syphilis.diagnoses",
    source= "cdc.sti",
    ontology.name = "cdc.sti",
    dimension.values = list(age=c('0-14 years', '15-19 years', '20-24 years', '25-29 years', '30-34 years', '35-39 years', '40-44 years', '45-54 years', '55-64 years', '65+ years'), location="32031", year="2021"),
    metric = "estimate",
    details.for.removal = "removed",
    url.for.removal = "url"
)

#removing ps.syphilis diagnoses for DC due to reporting issue:
remove.data(
    data.manager=syphilis.manager,
    outcome = "ps.syphilis.diagnoses",
    source= "cdc.sti",
    ontology.name = "cdc.sti",
    dimension.values = list(location="11001", year=c("2014", "2015", "2016")),
    metric = "estimate",
    details.for.removal = "removed",
    url.for.removal = "url"
)

remove.data(
    data.manager=syphilis.manager,
    outcome = "ps.syphilis.diagnoses",
    source= "cdc.aggregated.county",
    ontology.name = "cdc.sti",
    dimension.values = list(location="C.47900", year=c("2014", "2015", "2016")),
    metric = "estimate",
    details.for.removal = "removed",
    url.for.removal = "url"
)

# Save: -------------------------------------------------------------------
 
#SAVE Final, Complete Syphilis Manager to Cached
cached_dir <- Sys.getenv("CACHED_DIR", "../../cached")
save(syphilis.manager, file=file.path(cached_dir, "syphilis.manager.rdata"))

#SAVE Final, Complete Syphilis Manager to Q Drive
output_dir <- Sys.getenv("OUTPUT_DIR", file.path(Q_ROOT, "data_managers"))
save(syphilis.manager, file=file.path(output_dir, "syphilis.manager.rdata"))

#SAVE Final, Complete Syphilis Manager, Archive a dated version to the Q Drive#
timestamp <- Sys.Date()
archive_dir <- Sys.getenv("ARCHIVE_DIR", file.path(output_dir, "Archive"))
filename <- file.path(archive_dir, paste0("syphilis.manager_", timestamp, ".rdata"))
save(syphilis.manager, file=filename)
