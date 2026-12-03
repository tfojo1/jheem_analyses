#===============================================================================
#This code calculates 'proportion.msm' from BRFSS and Emory.

#BRfSS data is pulled from a list of dataframes from the code 'brfss_state_weighted'

#Data from BRFSS is weighted and calculated as 
#(count MSM) / (count male population with response to sexual orientation and sex cols)

#Updated 11-30-26
#===============================================================================

calc.msm = function(data, strata = character()) {
    data %>%
        filter(sex == "male", !is.na(risk)) %>%      # males with a valid orientation answer
        mutate(msm = as.numeric(risk == "msm")) %>%
        group_by(across(all_of(c("year", "location", strata)))) %>%
        summarise(msm_total  = sum(msm * `_LLCPWT`),
                  n_weighted = sum(`_LLCPWT`),
                  value      = msm_total / n_weighted,
                  .groups = "drop") %>%
        mutate(year = as.character(year), outcome = "proportion.msm", sex = "male") %>%
        as.data.frame()
}

data.list.brfss.state.msm = lapply(data.list.brfss.state.clean, function(file)
    list(file[[1]], calc.msm(file[[3]])))

data.list.brfss.state.msm.race = lapply(data.list.brfss.state.clean, function(file)
    list(file[[1]], calc.msm(subset(file[[3]], !is.na(race)), "race")))

data.list.brfss.state.msm.age = lapply(data.list.brfss.state.clean, function(file)
    list(file[[1]], calc.msm(subset(file[[3]], !is.na(age) & age != "Unknown"), "age")))

# Put BRFSS Data: ---------------------------------------------------------

msm.state.total = lapply(data.list.brfss.state.msm, `[[`, 2)  

for (data in msm.state.total) {
    
    data.manager$put.long.form(
        data = data,
        ontology.name = 'brfss.msm',
        source = 'brfss',
        dimension.values = list(sex = "male"),
        url = 'https://www.cdc.gov/brfss/index.html',
        details = 'Behavioral Risk Factor Surveillance System')
}


msm.state.race = lapply(data.list.brfss.state.msm.race, `[[`, 2)  

for (data in msm.state.race) {
    
    data.manager$put.long.form(
        data = data,
        ontology.name = 'brfss.msm',
        source = 'brfss',
        dimension.values = list(sex = "male"),
        url = 'https://www.cdc.gov/brfss/index.html',
        details = 'Behavioral Risk Factor Surveillance System')
}


msm.state.age = lapply(data.list.brfss.state.msm.age, `[[`, 2)  

for (data in msm.state.age) {
    
    data.manager$put.long.form(
        data = data,
        ontology.name = 'brfss.msm',
        source = 'brfss',
        dimension.values = list(sex = "male"),
        url = 'https://www.cdc.gov/brfss/index.html',
        details = 'Behavioral Risk Factor Surveillance System')
}


#===============================================================================
# Source Two = Emory 
#===============================================================================
surveillance.manager = load.data.manager(name="surveillance.manager", file="Q:/data_managers/surveillance.manager.rdata")

#Pull 2011
emory_sex_2011 = as.data.frame.table(surveillance.manager$data$proportion.msm$estimate$emory$emory$year__location__sex)%>%
rename(value = Freq)%>%
  mutate(year = as.character(year))%>%
  mutate(location = as.character(location))%>%
  mutate(sex = as.character(sex))%>%
  mutate(value = as.numeric(value))%>%
  mutate(outcome = "proportion.msm")%>%
  filter(location != "51515")%>% #Removed this from the locations package March 2025%>%
    select(-sex)%>%
    filter(!is.na(value))
    
#Pull 2020
emory_sex_2020 = as.data.frame.table(surveillance.manager$data$proportion.msm.last.year$estimate$emory$emory$year__location__sex)%>%
    rename(value = Freq)%>%
    mutate(year = as.character(year))%>%
    mutate(location = as.character(location))%>%
    mutate(sex = as.character(sex))%>%
    mutate(value = as.numeric(value))%>%
    mutate(outcome = "proportion.msm.last.year")%>%
    filter(location != "51515")%>% #Removed this from the locations package March 2025%>%
    select(-sex)%>%
    filter(!is.na(value))


#Emory Put
  data.manager$put.long.form(
    data = emory_sex_2011,
    ontology.name = 'emory',
    source = 'emory',
    url = 'https://prismhealth.emory.edu/estimating-the-population-sizes-of-men-who-have-sex-with-men-in-us-states-and-counties-using-data-from-the-american-community-survey/',
    details = 'Emory University MSM Research from American Community Survey')
  
  data.manager$put.long.form(
      data = emory_sex_2020,
      ontology.name = 'emory',
      source = 'emory',
      url = 'https://prismhealth.emory.edu/estimating-the-population-sizes-of-men-who-have-sex-with-men-in-us-states-and-counties-using-data-from-the-american-community-survey/',
      details = 'Emory University MSM Research from American Community Survey')
  

# Adding Proportion MSM at National Level (For Emory and BRFSS) -----------


# Emory National ----------------------------------------------------------
  DATA.DIR.MSM=file.path(Q_ROOT, "data_raw/emory")
  emory_files <- Sys.glob(paste0(DATA.DIR.MSM, '/*.csv'))
  data.list.emory.msm <- lapply(emory_files, function(x){
    list(filename=x, data=read.csv(x, header=TRUE, colClasses=c(COUNTYFP="character", STATEFP= "character")))
  })
  
  emory.msm.national = lapply(data.list.emory.msm, function(file){
    
    data=file[["data"]]
    filename = file[["filename"]]
    
    data$year = "2011" #changes from 2013 to 2011 Oct 2026 to represent mid year of estimate range
    data$outcome= "proportion.msm"
    data$location = "US"
    
    #Group by location to sum across states
    data <- data %>%
      group_by(location)%>%
      mutate(sum_msm = sum(MSM5YEAR))%>%
      mutate(sum_adult_men = sum(ADULTMEN))
    
    data$value = as.numeric(data$sum_msm/data$sum_adult_men)
    
    data <- data %>%
      select(year, location, outcome, value)
    
    data<- data[!duplicated(data), ]
    
    data= as.data.frame(data)
    
    list(filename, data)
  })  
  
  national.emory.msm.put = lapply(emory.msm.national, `[[`, 2)
  
  for (data in national.emory.msm.put ) {
    
    data.manager$put.long.form(
      data = data,
      ontology.name = 'emory',
      source = 'emory',
      url = 'https://prismhealth.emory.edu/estimating-the-population-sizes-of-men-who-have-sex-with-men-in-us-states-and-counties-using-data-from-the-american-community-survey/',
      details = 'Emory University MSM Research from American Community Survey')
  }
  

# BRFSS National ----------------------------------------------------------

  #I'm going to write a separate code for this.

  

# -------------------------------------------------------------------------
#Adding aggregated proportion.msm by MSA for 2013 only.  This is because
  #2020 data already has data by MSA.
  
  agg.msa.2013 <- as.data.frame.table(surveillance.manager$data$proportion.msm$estimate$emory.aggregated$emory$year__location__sex)%>%
      select(-sex)%>%
      mutate(year = as.character(year),
             value = as.numeric(Freq),
             location = as.character(location),
             outcome = "proportion.msm")
  
      
      data.manager$put.long.form(
          data = agg.msa.2013,
          ontology.name = 'emory',
          source = 'emory',
          url = 'https://prismhealth.emory.edu/estimating-the-population-sizes-of-men-who-have-sex-with-men-in-us-states-and-counties-using-data-from-the-american-community-survey/',
          details = 'Aggregated from County Data')

  
