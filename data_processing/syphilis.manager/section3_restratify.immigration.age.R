surveillance.manager = load.data.manager(name="surveillance.manager", file=file.path(Q_ROOT, "data_managers/surveillance.manager.rdata"))

#This restructures the age groups from the immigration data to align with those used in SHIELD

desired.ages.for.immigration.data <- c('0-14 years', '15-19 years',  '20-24 years', '25-29 years', '30-34 years', '35-39 years',
                                       '40-44 years', '45-49 years', '50-54 years', '55-64 years', '65+ years')


# MSA Level Immigration by Age --------------------------------------------

msa.immigration.age= surveillance.manager$data$immigration$estimate$census.population$census.immigration$year__location__age

restratified.msa.immigration.age <- jheem2::restratify.age.counts(msa.immigration.age, desired.age.brackets= desired.ages.for.immigration.data, smooth.infinite.age.to =100, allow.extrapolation = T)


restratified.msa.immigration.age <- as.data.frame.table(restratified.msa.immigration.age)%>%
    mutate(value = round(Freq))%>%
    mutate(year = as.character(year))%>%
    mutate(location = as.character(location))%>%
    mutate(age = as.character(age))%>%
    mutate(outcome = "immigration")%>%
    select(-Freq)

# MSA Level Emigration by Age ---------------------------------------------
msa.emigration.age = surveillance.manager$data$emigration$estimate$census.population$census.immigration$year__location__age 

restratified.msa.emigration.age <- jheem2::restratify.age.counts(msa.emigration.age, desired.age.brackets= desired.ages.for.immigration.data, smooth.infinite.age.to =100, allow.extrapolation = T)

restratified.msa.emigration.age <- as.data.frame.table(restratified.msa.emigration.age)%>%
    mutate(value = round(Freq))%>%
    mutate(year = as.character(year))%>%
    mutate(location = as.character(location))%>%
    mutate(age = as.character(age))%>%
    mutate(outcome = "emigration")%>%
    select(-Freq)


# National Immigration by Age ---------------------------------------------

national.immigration.age = surveillance.manager$data$immigration$estimate$census.population$census.immigration.national$year__location__age

restratified.national.immigration.age <- jheem2::restratify.age.counts(national.immigration.age, desired.age.brackets= desired.ages.for.immigration.data, smooth.infinite.age.to =100, allow.extrapolation = T)

restratified.national.immigration.age <- as.data.frame.table(restratified.national.immigration.age)%>%
    mutate(value = round(Freq))%>%
    mutate(year = as.character(year))%>%
    mutate(location = as.character(location))%>%
    mutate(age = as.character(age))%>%
    mutate(outcome = "immigration")%>%
    select(-Freq)



# Put restratified age data ----------------------------------------------
data.manager$put.long.form(
    data = restratified.msa.immigration.age,
    ontology.name = 'census.immigration',
    source = 'census.population',
    dimension.values = list(),
    metadata = list(
        author = "American Community Survey",
        year = "2011-2020",
        access.date= "06-29-26",
        url = "https://www.census.gov/topics/population/migration/guidance/metro-to-metro-migration-flows.html",
        details = "Metro-to-Metro Migration Flows. 
        For immigration data stratified by age, we used the 'restratify.age.counts' to adjust the age groupings to meet SHIELD."))

data.manager$put.long.form(
    data = restratified.msa.emigration.age,
    ontology.name = 'census.immigration',
    source = 'census.population',
    dimension.values = list(),
    metadata = list(
        author = "American Community Survey",
        year = "2011-2020",
        access.date= "06-29-26",
        url = "https://www.census.gov/topics/population/migration/guidance/metro-to-metro-migration-flows.html",
        details = "Metro-to-Metro Migration Flows. 
        For immigration data stratified by age, we used the 'restratify.age.counts' to adjust the age groupings to meet SHIELD."))

data.manager$put.long.form(
    data = restratified.national.immigration.age,
    ontology.name = 'census.immigration.national',
    source = 'census.population',  
    dimension.values = list(),
    metadata = list(
        author = "American Community Survey",
        year = "2011-2020",
        access.date= "06-29-26",
        url = "https://www.census.gov/topics/population/migration/guidance/metro-to-metro-migration-flows.html",
        details = "Metro-to-Metro Migration Flows. 
        For immigration data stratified by age, we used the 'restratify.age.counts' to adjust the age groupings to meet SHIELD."))

