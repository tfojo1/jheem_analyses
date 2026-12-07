#Note: This is data being pulled from the Census Manager (not exclusively data from the Census)

#Load the census manager to get population data that is clean and processed
#This is the promoted census (census-manager-latest); add release.tag = "census-manager-v..." to use another
if (!exists("load.data.manager.from.cache")) source('commoncode/cache_manager.R')
census.manager = load.data.manager.from.cache("census.manager.rdata")


# THESE ARE ONTOLOGY = single.year.age.census ----------------------------------------

#Age 2020-2025 (SINGLE YEAR)
population.age.20.25 = as.data.frame.table(census.manager$data$population$estimate$census.population$single.year.age.census$year__location__age)%>%
  rename(value = Freq)%>%
  mutate(year = as.character(year))%>%
  mutate(location = as.character(location))%>%
  mutate(value = as.numeric(value))%>%
  mutate(age = as.character(age))%>%
  mutate(outcome = "population")


#Age+Sex 20-25-ontology census data bc its single age 
age.sex.20.25 = as.data.frame.table(census.manager$data$population$estimate$census.population$single.year.age.census$year__location__age__sex)%>%
  rename(value = Freq)%>%
  mutate(year = as.character(year))%>%
  mutate(location = as.character(location))%>%
  mutate(value = as.numeric(value))%>%
  mutate(age = as.character(age))%>%
  mutate(sex = as.character(sex))%>%
  mutate(outcome = "population")

#Combine
population.data.list = list(
  population.age.20.25,
  age.sex.20.25
  
)

# Put from census into syphilis.manager -----------------------------------

for (data in population.data.list) {

  data.manager$put.long.form(
    data = data,
    ontology.name = 'single.year.age.census', #need to change the racial groups
    source = 'census.population', 
    dimension.values = list(),
    metadata = list(
        author = "United States Census Bureau",
        year = "2026",
        access.date= "10-25-26",
        url = "https://www.census.gov/data/tables/time-series/demo/popest/2020s-counties-detail.html",
        details = "Population data for 2020-2025 is postcensal.  Dataset used is called: Annual County Resident Population Estimates 
        by Age, Sex, Race, and Hispanic Origin: April 1, 2020 to July 1, 2025 (CC-EST2025-ALLDATA) (downloaded each by state)"))
    
    
}

# THESE ARE ONTOLOGY = CENSUS -----------------------

#Population total 1970-2025
population.total = as.data.frame.table(census.manager$data$population$estimate$census.population$census$year__location)%>%
    rename(value = Freq)%>%
    mutate(year = as.character(year))%>%
    mutate(location = as.character(location))%>%
    mutate(value = as.numeric(value))%>%
    mutate(outcome = "population")%>%
    filter(location != "51123" & location != "51515" & location != "51560" & location != "51780" & location != "46131")

#Age 2000-2025 (AGE GROUP)
population.age.00.25 = as.data.frame.table(census.manager$data$population$estimate$census.population$census$year__location__age)%>%
  rename(value = Freq)%>%
  mutate(year = as.character(year))%>%
  mutate(location = as.character(location))%>%
  mutate(value = as.numeric(value))%>%
  mutate(age = as.character(age))%>%
  mutate(outcome = "population")

#Sex 2000-2025
population.sex.00.25 = as.data.frame.table(census.manager$data$population$estimate$census.population$census$year__location__sex)%>%
  rename(value = Freq)%>%
  mutate(year = as.character(year))%>%
  mutate(location = as.character(location))%>%
  mutate(value = as.numeric(value))%>%
  mutate(sex = as.character(sex))%>%
  mutate(outcome = "population")

#Race 2000-2025
population.race = as.data.frame.table(census.manager$data$population$estimate$census.population$census$year__location__race)%>%
  rename(value = Freq)%>%
  mutate(race = tolower(race))%>%
  mutate(year = as.character(year))%>%
  mutate(location = as.character(location))%>%
  mutate(value = as.numeric(value))%>%
  mutate(outcome = "population")%>%
  mutate(race = tolower(race))

population.race<- as.data.frame(population.race[!duplicated(population.race), ])

#Ethnicity 2000-2025
population.ethnicity = as.data.frame.table(census.manager$data$population$estimate$census.population$census$year__location__ethnicity)%>%
  rename(value = Freq)%>%
  mutate(ethnicity = as.character(ethnicity))%>%
  mutate(year = as.character(year))%>%
  mutate(location = as.character(location))%>%
  mutate(value = as.numeric(value))%>%
  mutate(outcome = "population")%>%
  mutate(ethnicity = tolower(ethnicity))

# Race+Ethnicity+Sex 2000-2025
population.race.eth.sex = as.data.frame.table(census.manager$data$population$estimate$census.population$census$year__location__race__ethnicity__sex)%>%
  rename(value = Freq)%>%
  mutate(ethnicity = as.character(ethnicity))%>%
  mutate(race = as.character(race))%>%
  mutate(sex = as.character(sex))%>%
  mutate(year = as.character(year))%>%
  mutate(location = as.character(location))%>%
  mutate(value = as.numeric(value))%>%
  mutate(outcome = "population")%>%
  mutate(race = tolower(race))%>%
  mutate(ethnicity = tolower(ethnicity))
  

#Race+Ethnicity 2000-2025
population.race.eth= as.data.frame.table(census.manager$data$population$estimate$census.population$census$year__location__race__ethnicity)%>%
  rename(value = Freq)%>%
  mutate(ethnicity = as.character(ethnicity))%>%
  mutate(race = as.character(race))%>%
  mutate(year = as.character(year))%>%
  mutate(location = as.character(location))%>%
  mutate(value = as.numeric(value))%>%
  mutate(outcome = "population")%>%
  mutate(race = tolower(race))%>%
  mutate(ethnicity = tolower(ethnicity))


#Age+Sex 2000-2025 
age.sex.00.25 = as.data.frame.table(census.manager$data$population$estimate$census.population$census$year__location__age__sex)%>%
  rename(value = Freq)%>%
  mutate(year = as.character(year))%>%
  mutate(location = as.character(location))%>%
  mutate(value = as.numeric(value))%>%
  mutate(age = as.character(age))%>%
  mutate(sex = as.character(sex))%>%
  mutate(outcome = "population")

#Age+Race+Ethnicity 2000-2025
population.race.eth.age = as.data.frame.table(census.manager$data$population$estimate$census.population$census$year__location__age__race__ethnicity)%>%
  rename(value = Freq)%>%
  mutate(ethnicity = as.character(ethnicity))%>%
  mutate(race = as.character(race))%>%
  mutate(age = as.character(age))%>%
  mutate(year = as.character(year))%>%
  mutate(location = as.character(location))%>%
  mutate(value = as.numeric(value))%>%
  mutate(outcome = "population")%>%
  mutate(race = tolower(race))%>%
  mutate(ethnicity = tolower(ethnicity))


#Age+Race 2000-2025
age.race = as.data.frame.table(census.manager$data$population$estimate$census.population$census$year__location__age__race)%>%
  rename(value = Freq)%>%
  mutate(year = as.character(year))%>%
  mutate(location = as.character(location))%>%
  mutate(value = as.numeric(value))%>%
  mutate(age = as.character(age))%>%
  mutate(race = as.character(race))%>%
  mutate(outcome = "population")%>%
  mutate(race = tolower(race))

#Age+Ethnicity 2000-2025
age.eth = as.data.frame.table(census.manager$data$population$estimate$census.population$census$year__location__age__ethnicity)%>%
  rename(value = Freq)%>%
  mutate(year = as.character(year))%>%
  mutate(location = as.character(location))%>%
  mutate(value = as.numeric(value))%>%
  mutate(age = as.character(age))%>%
  mutate(ethnicity = as.character(ethnicity))%>%
  mutate(outcome = "population")%>%
  mutate(ethnicity = tolower(ethnicity))

#Age+Race+Ethnicity+Sex 2000-2025
age.race.eth.sex = as.data.frame.table(census.manager$data$population$estimate$census.population$census$year__location__age__race__ethnicity__sex)%>%
  rename(value = Freq)%>%
  mutate(year = as.character(year))%>%
  mutate(location = as.character(location))%>%
  mutate(value = as.numeric(value))%>%
  mutate(age = as.character(age))%>%
  mutate(sex = as.character(sex))%>%
  mutate(ethnicity = as.character(ethnicity))%>%
  mutate(race = as.character(race))%>%
  mutate(outcome = "population")%>%
  mutate(ethnicity = tolower(ethnicity))%>%
  mutate(race = tolower(race))


# Put for ontology = stratified census ------------------------------------
#Combine
population.stratified.census = list(
population.total,
  population.age.00.25,
  population.sex.00.25,
  population.race,
  population.ethnicity,
  population.race.eth,
  age.race,
  age.eth,
  age.sex.00.25,
  population.race.eth.age,
  population.race.eth.sex,
  age.race.eth.sex
)

for (data in population.stratified.census) {
  
data.manager$put.long.form(
  data = data,
  ontology.name = 'census', 
  source = 'census.population', 
  dimension.values = list(),
  metadata = list(
      author = "United States Census Bureau",
      year = "2000-2025",
      access.date= "10-25-26",
      url = "https://www.census.gov/programs-surveys/popest/technical-documentation/research/evaluation-estimates/2020-evaluation-estimates/2010s-counties-total.html",
      details = "Individual datasets are downloaded from different pages within the Census website.  Intercensal estimates are used when available; postcensal estimates are currently used for recent years 2020-2025.  In 
    all cases, the number put into the data manager is the most recent count reported.  Datasets on the Census website are available by location level and total datasets are separate from
    stratified datasets."))
}

#Note: Census datasets are pulled from many different pages- I'm grouping them into one put statement to avoid having many split puts.

# Census Deaths -----------------------------------------------------------
deaths.total = as.data.frame.table(census.manager$data$deaths$estimate$census.deaths$census$year__location)%>%
  rename(value = Freq)%>%
  mutate(year = as.character(year))%>%
  mutate(location = as.character(location))%>%
  mutate(value = as.numeric(value))%>%
  mutate(outcome = "deaths")

# Put for Census Deaths ---------------------------------------------------
  data.manager$put.long.form(
    data = deaths.total,
    ontology.name = 'census',
    source = 'census.deaths',
    dimension.values = list(),
    metadata = list(
        author = "United States Census Bureau",
        year = "2000-2025",
        access.date= "10-25-26",
        url = "https://www.census.gov/data/tables/time-series/demo/popest/2020s-counties-total.html",
        details = "Census Deaht Data- death counts are only postcensal.  Death data comes from 3 postcensal datasets grouped by year from 2000-2025. Files are titled:
    Annual Resident Population Estimates, Estimated Components of Resident Population Change, and Rates of the Components of Resident Population Change for 
    States and Counties: April 1, 2020 to July 1, 2025 (CO-EST2025-alldata)"))


# National Level Death Data -----------------------------------------------

#from census
national.deaths.total <- as.data.frame.table(census.manager$data$deaths$estimate$census.deaths$census$year__location)%>%
  filter(location == "US")%>%
  mutate(outcome = "deaths")%>%
  mutate(year = as.character(year))%>%
  mutate(location = as.character(location))%>%
  mutate(value = as.numeric(Freq))
  
  #From cdc wonder
  national.deaths.stratified <- as.data.frame.table(census.manager$data$deaths$estimate$cdc_wonder$census.cdc.wonder.births.deaths$year__location__age__race__ethnicity__sex)%>%
  filter(location == "US")%>%
  mutate(outcome = "deaths")%>%
  mutate(year = as.character(year))%>%
  mutate(location = as.character(location))%>%
    mutate(value = as.numeric(Freq))%>%
  mutate(age = as.character(age))%>%
  mutate(sex = as.character(sex))%>%
  mutate(race = as.character(race))%>%
  mutate(ethnicity = as.character(ethnicity))%>%
    mutate(race = tolower(race))%>%
    mutate(ethnicity = tolower(ethnicity))
  

#Need separate puts bc these are separate sources
  
  #census national death total data
  data.manager$put.long.form(
    data = national.deaths.total,
    ontology.name = 'census',
    source = 'census.population',
    dimension.values = list(),
    metadata = list(
        author = "United States Census Bureau",
        year = "2000-2025",
        access.date= "10-25-26",
        url = "https://www.census.gov/data/tables/time-series/demo/popest/2020s-counties-total.html",
        details = "Census Deaht Data- death counts are only postcensal.  Death data comes from 3 postcensal datasets grouped by year from 2000-2025. Files are titled:
    Annual Resident Population Estimates, Estimated Components of Resident Population Change, and Rates of the Components of Resident Population Change for 
    States and Counties: April 1, 2020 to July 1, 2025 (CO-EST2025-alldata)"))
    
  
  
    #cdc wonder national stratified death data
    data.manager$put.long.form(
      data = national.deaths.stratified,
      ontology.name = 'census.cdc.wonder.births.deaths',
      source = 'cdc_wonder',
      dimension.values.to.distribute = list(race=c('more than one race', 'not reported', 'unknown or not stated', 'not available'), ethnicity ='unknown or not stated', 'not stated'),
      metadata = list(
          author = "Centers for Disease Control and Prevention National Center for Health Statistics",
          year = "1968-2024",
          access.date= "03-13-26",
          url = "https://wonder.cdc.gov/wonder/help/cmf.html",
          details = "CDC Wonder Underlying Cause of Death datasets"))


  
