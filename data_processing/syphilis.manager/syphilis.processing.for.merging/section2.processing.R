library(jheem2)
library(locations)
library(tidyverse)
library(readxl)
library(haven)
library(readxl)
library(purrr)
library(tools)

Q_ROOT <- Sys.getenv("Q_ROOT", "Q:")

###############################################################################

#####SECTION 2#####

###############################################################################

data.manager = create.data.manager('syphilis', description='syphilis data manager')

#Register outcomes:
data.manager$register.outcome(
  'congenital.syphilis.diagnoses',
  metadata = create.outcome.metadata(
    scale = 'non.negative.number',
    display.name = 'Congenital Syphilis Diagnoses',
    axis.name = 'Congenital Syphilis Diagnoses',
    units = 'cases',
    description = "Congenital Syphilis Diagnoses"))

data.manager$register.outcome(
  'early.syphilis.diagnoses',
  metadata = create.outcome.metadata(
    scale = 'non.negative.number',
    display.name = 'Early, non-primary, non-Secondary Syphilis Diagnoses',
    axis.name = 'Early, non-primary, non-Secondary Syphilis Diagnoses',
    units = 'cases',
    description = "Early, non-primary, non-Secondary Syphilis Diagnoses"))

data.manager$register.outcome(
  'ps.syphilis.diagnoses',
  metadata = create.outcome.metadata(
    scale = 'non.negative.number',
    display.name = 'Primary and Secondary Syphilis Diagnoses',
    axis.name = 'Primary and Secondary Syphilis Diagnoses',
    units = 'cases',
    description = "Primary and Secondary Syphilis Diagnoses"))

data.manager$register.outcome(
  'unknown.duration.or.late.syphilis.diagnoses',
  metadata = create.outcome.metadata(
    scale = 'non.negative.number',
    display.name = 'Unknown Duration or Late Syphilis Diagnoses',
    axis.name = 'Unknown Duration or Late Syphilis Diagnoses',
    units = 'cases',
    description = "Unknown Duration or Late Syphilis Diagnoses"))

data.manager$register.outcome(
  'primary.syphilis.diagnoses',
  metadata = create.outcome.metadata(
    scale = 'non.negative.number',
    display.name = 'Primary Syphilis Diagnoses',
    axis.name = 'Primary Syphilis Diagnoses',
    units = 'cases',
    description = "Primary Syphilis Diagnoses"))

data.manager$register.outcome(
  'secondary.syphilis.diagnoses',
  metadata = create.outcome.metadata(
    scale = 'non.negative.number',
    display.name = 'Secondary Syphilis Diagnoses',
    axis.name = 'Secondary Syphilis Diagnoses',
    units = 'cases',
    description = "Secondary Syphilis Diagnoses"))

data.manager$register.outcome(
  'total.syphilis.diagnoses',
  metadata = create.outcome.metadata(
    scale = 'non.negative.number',
    display.name = 'Total Syphilis Diagnoses',
    axis.name = 'Total Syphilis Diagnoses',
    units = 'cases',
    description = "Total Syphilis Diagnoses"))

data.manager$register.outcome(
  'cns.syphilis.diagnoses',
  metadata = create.outcome.metadata(
    scale = 'non.negative.number',
    display.name = 'Neurosyphilis Diagnoses',
    axis.name = 'Neurosyphilis Diagnoses',
    units = 'cases',
    description = "Neurosyphilis Diagnoses"))

data.manager$register.outcome(
  'total.syphilis.deaths',
  metadata = create.outcome.metadata(
    scale = 'non.negative.number',
    display.name = 'Total Syphilis Deaths',
    axis.name = 'Total Syphilis Deaths',
    units = 'cases',
    description = "Total Syphilis Deaths, does not include congenital"))

data.manager$register.outcome(
  'congenital.syphilis.deaths',
  metadata = create.outcome.metadata(
    scale = 'non.negative.number',
    display.name = 'Congenital Syphilis Deaths',
    axis.name = 'Congenital Syphilis Deaths',
    units = 'cases',
    description = "Congenital Syphilis Deaths"))

data.manager$register.outcome(
    'denominator.for.prop.male.ps.diag.among.msm',
    metadata = create.outcome.metadata(
        scale = 'non.negative.number',
        display.name = 'Denominator Value for Proportion of Male PS Syphilis Diagnoses Among MSM',
        axis.name = 'Denominator Value for Proportion of Male PS Syphilis Diagnoses Among MSM',
        units = 'cases',
        description = "Denominator Value for Proportion of Male PS Syphilis Diagnoses Among MSM"))

data.manager$register.outcome(
    'prop.male.ps.diag.among.msm',
    metadata = create.outcome.metadata(
        scale = 'proportion',
        display.name = 'Proportion Male PS Syphilis Diagnoses Among MSM',
        axis.name = 'Proportion Male PS Syphilis Diagnoses Among MSM',
        units = '%',
        description = "Proportion Male PS Syphilis Diagnoses Among MSM"), denominator.outcome = 'denominator.for.prop.male.ps.diag.among.msm')

#Register Metadata fields for Detailed Source Info

register.data.metadata.field(
    data.manager = data.manager,
    name = "author")
register.data.metadata.field(
    data.manager = data.manager,
    name = "year")
register.data.metadata.field(
    data.manager = data.manager,
    name = "access.date")


#Register Sources:
data.manager$register.parent.source('NHSS', full.name = 'National HIV Surveillance System', short.name= "NHSS") #parent
data.manager$register.parent.source('NNDSS', full.name = 'National Notifiable Disease Surveillance System', short.name= "NNDSS") #parent
data.manager$register.parent.source('DHHS', full.name = 'U.S. Department of Health and Human Services', short.name= "DHHS") #parent
data.manager$register.parent.source('NCHS', full.name = 'National Center for Health Statistics', short.name= "NCHS")
data.manager$register.parent.source('LHD', full.name = 'Local Health Department', short.name= "LHD")
data.manager$register.parent.source('CDC', full.name = 'Centers for Disease Control and Prevention', short.name= "cdc")

data.manager$register.source('cdc.sti', parent.source= "NNDSS", full.name = "Atlas Plus STI Data", short.name='cdc.sti')
data.manager$register.source('cdc.aggregated.county', parent.source= "NHSS", full.name = 'CDC Aggregated County', short.name = 'cdc aggd county') #Note this is for the aggregated county data being used to represent MSAs
data.manager$register.source('cdc.sti.surveillance.reports', parent.source= "DHHS", full.name = "CDC Sexually Transmitted Disease Surveillance", short.name='cdc.sti.surveillance.reports')
data.manager$register.source('cdc_wonder', parent.source= "NCHS", full.name = "CDC Wonder", short.name='cdc_wonder')
data.manager$register.source('lhd', parent.source= "LHD", full.name = "Local Health Department", short.name='lhd')
data.manager$register.source('cdc.wonder.aggregated.population', parent.source= "NNDSS", full.name = 'CDC Wonder Aggregated Adult Population', short.name = 'cdc.wonder.agg.pop') #Thsi is data from atlas summed into total syphilis dx
data.manager$register.source('mmwr', parent.source= "CDC", full.name = "Morbidity and Mortality Weekly Report", short.name='mmwr')

#Register Ontologies:
data.manager$register.ontology(
  'cdc.sti',
  ont = ontology(
    year= NULL,
    location= NULL,
    age=c('0-14 years', '15-19 years', '20-24 years', '25-29 years', '30-34 years', '35-39 years', '40-44 years', '45-54 years', '55-64 years', '65+ years'),
    race=c('american indian/alaska native', 'asian', 'black/african american', 'hispanic/latino', 'native hawaiian/other pacific islander', 'white'),
    sex=c('male','female'),
    risk=c('msm','idu','msm_idu','heterosexual','other')
  ))
data.manager$register.ontology(  #Create a separate ontology for early syphilis
  'cdc.sti.two',
  ont = ontology(
    year= NULL,
    location= NULL,
    age=c('0-14 years', '15-24 years', '25-34 years', '35-44 years', '45-54 years', '55-64 years', '65+ years'),
    race=c('american indian/alaska native', 'asian', 'black/african american', 'hispanic/latino', 'native hawaiian/other pacific islander', 'white'),
    sex=c('male','female'),
    risk=c('msm','idu','msm_idu','heterosexual','other')
  ))

data.manager$register.ontology(
  'cdc.pdf.report',
  ont = ontology(
    year= NULL,
    location= NULL,
    age=c('0-14 years', '15-19 years', '20-24 years', '25-29 years', '30-34 years', '35-39 years', '40-44 years', '45-54 years', '55-64 years', '65+ years'),
    race=c('white, non hispanic', 'black, non hispanic', 'hispanic', 'asian pacific islander', 'american indian alaska native'),
    sex=c('male','female', 'msm')
  ))

data.manager$register.ontology(
    'state.health.dept',
    ont = ontology(
        year= NULL,
        location= NULL,
        age=c('0-14 years', '15-24 years', '25-34 years', '35-44 years', '45-54 years', '55-64 years', '65+ years'),
        race=c('black', 'hispanic', 'other', 'white'),
        sex=c('male','female', 'msm')
    ))

data.manager$register.ontology(
    'california.health.dept',
    ont = ontology(
        year= NULL,
        location= NULL,
        age=c('0-14 years', '15-19 years', '20-24 years', '25-29 years', '30-34 years', '35-44 years', '45+ years'),
        race=c('black', 'hispanic', 'other', 'white'),
        sex=c('male','female', 'msm')
    ))

data.manager$register.ontology(
    'mmwr',
    ont = ontology(
        year= NULL,
        location= NULL,
        sex=c('male','female', 'msm')
    ))


#Codes:
source('data_processing/syphilis.manager/section2_syphilis.data.R')
source('data_processing/syphilis.manager/section2_cdc.sti.surveillance.reports.processing.2003.2017.R') #This pulls one table from 2003-2017 reports, Parastu wanted this report where primary and secondary are reported separate
source('data_processing/syphilis.manager/section2_cdc.pdf.reports.1997.2003.R') #This pulls syphilis data from the 1990s
source('data_processing/syphilis.manager/section2_cdc.pdf.reports.1941.2022.R') #These replace the US totals for certain years above, they are more recent. This pulls one table from a 2022 report that reports cases back to 1941
source('data_processing/syphilis.manager/section2_syphilis.deaths.R')
source('data_processing/syphilis.manager/section2_local.health.department.syphilis.data.R')
source('data_processing/syphilis.manager/section2_sti.pdf.reports.by.sex.msm.R') #This pulls additional ps.syphilis data from cdc pdf reports by sex and msm
source('data_processing/syphilis.manager/section2_state.health.department.data.R') #This pulls data manually taken from state health dept reports
source('data_processing/syphilis.manager/section2_cdc.pdf.reports.additional.msa.totals.R') #This pulls any remaining data from the PDF CDC STI reports that hadn't previously been added
source('data_processing/syphilis.manager/section2_mmwr.data.R') #This puts ps.syphilis data (used to calculation proportion ps syphilis cases for msm) pulled manually from old MMWR reports


# Aggregate Outcomes to MSA 
syphilis.manager = data.manager

#Save:
save(syphilis.manager, file=Sys.getenv("SECTION_OUTPUT", file.path(Q_ROOT, "data_managers/data.manager.merge/syphilis.manager_section2.rdata")))
