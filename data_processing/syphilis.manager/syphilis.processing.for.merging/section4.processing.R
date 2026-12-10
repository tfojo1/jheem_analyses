library(jheem2)
library(locations)
library(tidyverse)
library(readxl)
library(haven)

Q_ROOT <- Sys.getenv("Q_ROOT", "Q:")

#==============================================================================


#SHIELD Syphilis Manager

#Section 4

#==============================================================================


data.manager = create.data.manager('syphilis', description='syphilis data manager')

#Register outcomes:
data.manager$register.outcome(
  'adult.population',
  metadata = create.outcome.metadata(
    scale = 'non.negative.number',
    display.name = 'Population',
    axis.name = 'Adult Population',
    units = 'count',
    description = "Adult Population Estimate"))

data.manager$register.outcome( #Effective sample size of the BRFSS proportion.msm estimate (replaces proportion.msm.n, Dec 2026)
    'proportion.msm.n.eff',
    metadata = create.outcome.metadata(
        scale = 'non.negative.number',
        display.name = 'Effective sample size for proportion msm from BRFSS',
        axis.name = 'Effective sample size for proportion msm from BRFSS',
        units = 'count',
        description = "Kish effective sample size for BRFSS proportion msm: (sum of weights)^2 / sum of squared weights"))

data.manager$register.outcome(
  'proportion.msm',
  metadata = create.outcome.metadata(
    scale = 'proportion',
    display.name = 'Proportion of MSM',
    axis.name = 'Proportion of MSM',
    units = '%',
    description = "Proportion of Men who have sex with Men"), denominator.outcome = 'adult.population') 

data.manager$register.outcome( #Represents 2020 Emory Estimates
    'proportion.msm.last.year', 
    metadata = create.outcome.metadata(
        scale = 'proportion',
        display.name = 'Proportion of MSM Last Year',
        axis.name = 'Proportion of MSM Last Year',
        units = '%',
        description = "Proportion of Men who have sex with Men Last Year Estimate"), denominator.outcome = 'adult.population') 

data.manager$register.outcome(
  'proportion.tested.for.hiv.n',       
  metadata = create.outcome.metadata(
    scale = 'non.negative.number',
    display.name = 'Denominator value for proportion tested in past year',
    axis.name = 'Denominator value for proportion tested in past year',
    units = '%',
    description = "Denominator value for proportion tested in past year"))

data.manager$register.outcome(
  'proportion.tested.for.hiv', 
  metadata = create.outcome.metadata(
    scale = 'proportion',
    display.name = 'Proportion Tested in Past Year',
    axis.name = 'Proportion Tested in Past Year',
    units = '%',
    description = "Proportion of People who have received an HIV test in the last year"), denominator.outcome = 'proportion.tested.for.hiv.n')

data.manager$register.outcome(
    'proportion.tested.for.hiv.high.risk.n',       
    metadata = create.outcome.metadata(
        scale = 'non.negative.number',
        display.name = 'Denominator value for Proportion Tested for HIV in Past Year Among High Risk',
        axis.name = 'Denominator value for Proportion Tested for HIV in Past Year Among High Risk',
        units = '%',
        description = "Denominator value for Proportion Tested for HIV in Past Year Among High Risk"))

data.manager$register.outcome(
    'proportion.tested.for.syphilis.high.risk.n',       
    metadata = create.outcome.metadata(
        scale = 'non.negative.number',
        display.name = 'Denominator value for Proportion Tested for syphilis in Past Year Among High Risk',
        axis.name = 'Denominator value for Proportion Tested for syphilis in Past Year Among High Risk',
        units = '%',
        description = "Denominator value for Proportion Tested for syphilis in Past Year Among High Risk"))

data.manager$register.outcome(
    'proportion.tested.for.hiv.high.risk', 
    metadata = create.outcome.metadata(
        scale = 'proportion',
        display.name = 'Proportion Tested in Past Year Among High Risk',
        axis.name = 'Proportion Tested in Past Year Among High Risk',
        units = '%',
        description = "Proportion of High Risk People who have received an HIV test in the last year"), denominator.outcome = 'proportion.tested.for.hiv.high.risk.n')

data.manager$register.outcome(
    'proportion.tested.for.syphilis.high.risk', 
    metadata = create.outcome.metadata(
        scale = 'proportion',
        display.name = 'Proportion Tested in Past Year Among High Risk',
        axis.name = 'Proportion Tested in Past Year Among High Risk',
        units = '%',
        description = "Proportion of High Risk People who have received an syphilis test in the last year"), denominator.outcome = 'proportion.tested.for.syphilis.high.risk.n')

#Register Sources:
data.manager$register.parent.source('BRFSS', full.name = 'Behavioral Risk Factor Surveillance System', short.name= "BRFSS") #parent
data.manager$register.parent.source('ACS', full.name = 'American Community Survey', short.name= "ACS") #parent
data.manager$register.parent.source('CDC', full.name = 'Centers for Disease Control and Prevention', short.name= "cdc") #parent


data.manager$register.source('emory', parent.source= "ACS", full.name = "Emory University", short.name='emory') #child
data.manager$register.source('brfss', parent.source= "BRFSS", full.name = "Behavioral Risk Factor Surveillance System", short.name='brfss') #child
data.manager$register.source('nhbs', parent.source= "CDC", full.name = "National HIV Behavioral Surveillance", short.name='nhbs') #child


#Register Ontologies:
data.manager$register.ontology(
  'emory',
  ont = ontology(
    year= NULL,
    location= NULL,
    sex=c('male', 'female') #needs to have male and female here to represent all possible outcomes
  ))

# data.manager$register.ontology(
#   'brfss',
#   ont = ontology(
#     year= NULL,
#     location= NULL,
#     age=c('18-24 years', '25-29 years', '30-34 years', '35-39 years', '40-44 years', '45-49 years', '50-54 years', '55-59 years', '60-64 years', '65+ years'),
#     race=c('black', 'other', 'hispanic'),
#     sex=c('male','female'),
#     risk=c('msm', 'not_msm')
#   ))

data.manager$register.ontology(
  'brfss.msm',
  ont = ontology(
    year= NULL,
    location= NULL,
    age=c('18-24 years', '25-29 years', '30-34 years', '35-39 years', '40-44 years', '45-49 years', '50-54 years', '55-59 years', '60-64 years', '65-69 years', '70-74 years', '75-79 years', '80+ years'),
    race=c('black', 'other', 'hispanic'),
    sex=c('male','female'),
    risk=c('msm', 'not_msm')
  ))

data.manager$register.ontology( #This ontology removes the risk category and reorganizes the sex field
    'brfss.shield',
    ont = ontology(
        year= NULL,
        location= NULL,
        age=c('18-24 years', '25-29 years', '30-34 years', '35-39 years', '40-44 years', '45-49 years', '50-54 years', '55-59 years', '60-64 years', '65+ years'),
        race=c('black', 'other', 'hispanic'),
        sex=c('msm', 'male', 'female')
    ))

data.manager$register.ontology(
    'nhbs',
    ont = ontology(
        year= NULL,
        location= NULL,
        age=c('18-24 years', '25-29 years', '30-39 years', '40-49 years', '50+ years'),
        race=c('white', 'black', 'american indian/alaska native', 'asian/native hawaiian/other pacific islander', 'hispanic', 'other race'),
        sex=c('male','female'),
        risk=c('msm', 'heterosexual')
    ))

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

#Codes:
source('data_processing/syphilis.manager/section4_proportion.tested.for.hiv_state_weighted.R') #This is used for state level proportion.tested.for.hiv; creates dataframe for proportion.msm
source('data_processing/syphilis.manager/section4_proportion.tested.for.hiv_msa_weighted.R') #This is used for msa level proportion.tested.for.hiv; creates dataframe for proportion.msm

source('data_processing/syphilis.manager/section4_proportion.msm.brfss.emory.R')#Calculates proportion.msm from BRFSS and Emory
source('data_processing/syphilis.manager/section4_brfss_national_weighted_tested.R') #This is used for national level proportion.tested.for.hiv

#source('data_processing/syphilis.manager/section4_brfss_national_weighted_msm.R') #This is used for national level proportion.msm
source('data_processing/syphilis.manager/section4_nhbs.testing.tables.R') #This is used for proportion.tested.for.hiv.high.risk (and syphilis)

#Save:
save(data.manager, file=Sys.getenv("SECTION_OUTPUT", file.path(Q_ROOT, "data_managers/data.manager.merge/syphilis.manager_section4.rdata")))