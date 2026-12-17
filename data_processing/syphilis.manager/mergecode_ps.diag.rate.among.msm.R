#This code is used to calculate the outcome 'ps.diag.rate.among.msm'
#Which is calculated as: ps.diag.rate.among.msm = MSM diagnoses ÷ MSM population size

#To get the msm population size, we used Emory proportion MSM data by county to estimate MSM by MSA and state

#This will need to happen within the 'syphilis.manager.merge' code since MSM and syphilis data come from different sections of the manager

#I'm going to calculate the count by county and then aggregate that to state and MSA#

#==================================================================

#Apply Emory's Proportion MSM Estimate to MSA/State Data

#==================================================================

#there is proportion.msm data for more locations but i'm filtering for only county:

#I'm pulling the 2013 proportion msm from Emory#

proportion.msm.county <- as.data.frame.table(surveillance.manager$data$proportion.msm$estimate$emory$emory$year__location)%>% rename(proprtion.msm = Freq) %>% filter(str_detect(location, "^\\d{5}$"))%>%
    filter(year == "2011") %>% filter(!is.na(proprtion.msm)) %>% select(-year, -any_of("sex")) #sex is only there in surveillance managers from before 12-17-26

#2000-2025
male.population.data <- as.data.frame.table(syphilis.manager$data$adult.population$estimate$census.population$census.adults$year__location__sex) %>% filter(sex == 'male')%>% rename(male.population.count = Freq)

#Combine population data with MSM proportion data:
all.male.data <- inner_join(male.population.data, proportion.msm.county, by="location")
#NOTE: there are a few instances where there is either population or MSM data missing.  The inner join removes this but in the full join you can see it.

#Calculate the Count of MSM:
all.male.data <- all.male.data%>%
    mutate(estimated.count.msm = round(male.population.count * proprtion.msm))%>%
    mutate(year = as.character(year))%>%
    mutate(location = as.character(location))%>%
    rename(value = estimated.count.msm)%>%
    mutate(outcome = "estimated.count.msm")%>%
    select(year, location, outcome, -sex, value)

#Register the outcome and Source:
syphilis.manager$register.outcome(
    'estimated.count.msm',
    metadata = create.outcome.metadata(
        scale = 'non.negative.number',
        display.name = 'Estimated Count of MSM',
        axis.name = 'Estimated Count of MSM',
        units = 'count',
        description = "Estimated Count of MSM"))

#Put count of MSM:
    syphilis.manager$put.long.form(
        data = all.male.data,
        ontology.name = 'emory',
        source = 'emory',
        metadata = list(
            author = "Grey, J. A.; Bernstein, K. T.; Sullivan, P. S.; Purcell, D. W.; Chesson, H. W.; Gift, T. L.; Rosenberg, E. S.",
            year = "2016",
            access.date= "11-14-23",
            url = "https://pubmed.ncbi.nlm.nih.gov/27227149/",
            details = "Emory 2011 MSM estimates"))

#Then Aggregate:
    syphilis.manager$register.source('emory.aggregated', parent.source= "ACS", full.name = "Aggregated Data from Emory Proportion Estimates", short.name='emory') #child
    
    #MSA
put.msa.data.as.new.source.NEW(outcome = 'estimated.count.msm',
                               from.source.name = 'emory',
                               to.source.name = 'emory.aggregated',
                               to.locations =  ALL.MSAS,  #Think of this as containing location 
                               geographic.type.from = 'COUNTY',
                               geographic.type.to = 'CBSA',
                               details.for.new.data = 'estimated from county data',
                               data.manager = syphilis.manager,
                               required.coverage=0.95,
                               outcome.for.relative.contribution = 'population',
                               source.for.relative.contribution = 'census.population',
                               ontology.for.relative.contribution = 'census')
    #State
STATE <- state.abb
put.msa.data.as.new.source.NEW(outcome = 'estimated.count.msm',
                               from.source.name = 'emory',
                               to.source.name = 'emory.aggregated',
                               to.locations =  STATE,  #Think of this as containing location 
                               geographic.type.from = 'COUNTY',
                               geographic.type.to = 'STATE',
                               details.for.new.data = 'estimated from county data',
                               data.manager = syphilis.manager,
                               required.coverage=0.95,
                               outcome.for.relative.contribution = 'population',
                               source.for.relative.contribution = 'census.population',
                               ontology.for.relative.contribution = 'census')

#==================================================================

#Create Outcome ps.diag.rate.among.msm

#State Level
#==================================================================
syphilis.manager$register.outcome(
    'ps.diag.rate.among.msm',
    metadata = create.outcome.metadata(
        scale = 'rate',
        display.name = 'Diagnosis Rate of PS Syphilis Among MSM',
        axis.name = 'Diagnosis Rate of PS Syphilis Among MSM',
        units = 'cases',
        description = "Diagnosis Rate of PS Syphilis Among MSM"), denominator.outcome = 'estimated.count.msm')

#Calculated as : (MSM PS Diagnoses / MSM Population Size)

#msm ps dx: (Note: there isnt ps cases by MSM data from Atlas Plus so we are pulling from old CDC Reports)
msm.ps.dx <- as.data.frame.table(syphilis.manager$data$ps.syphilis.diagnoses$estimate$cdc.sti.surveillance.reports$cdc.pdf.report$year__location__sex)%>% filter(sex =='msm')%>%filter(location %in% STATE)%>%filter(Freq != "NaN") %>%rename(msm.ps.dx = Freq)

#msm pop size:
msm.population <- as.data.frame.table(syphilis.manager$data$estimated.count.msm$estimate$emory.aggregated$emory$year__location)%>% filter(location %in% STATE)%>%rename(msm.population.count = Freq)

#join
all.msm.data.for.rate.calc <- inner_join(msm.ps.dx, msm.population, by = c("year", "location"))

#calculate rate:
all.msm.data.for.rate.calc <- all.msm.data.for.rate.calc%>%
    group_by(year, location)%>%
    mutate(value = msm.ps.dx / msm.population.count)%>%
    mutate(year = as.character(year))%>%
    mutate(location = as.character(location))%>%
    mutate(outcome = "ps.diag.rate.among.msm")%>%
    select(-sex)%>%
    mutate(value = as.numeric(value))
    
#Put Rate (data is calculated from data from Emory and Data from CDC PDF Reports)
all.msm.data.for.rate.calc.put = as.data.frame(all.msm.data.for.rate.calc)
syphilis.manager$put.long.form(
    data = all.msm.data.for.rate.calc.put,
    ontology.name = 'cdc.pdf.report',
    source = 'cdc.sti.surveillance.reports',
    metadata = list(
        author = "National Center for HIV Viral Hepatitis STD and TB Prevention Division of STD Prevention",
        year = "1997-2023",
        access.date= "6-22-26",
        url = "https://stacks.cdc.gov/view/cdc/255132",
        details = "CDC STI Surveillance Reports- these are physical PDF reports we have saved on the Q Drive."))
