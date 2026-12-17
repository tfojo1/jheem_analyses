#===============================================================================
#This code calculates 'proportion.msm' from BRFSS and Emory.

#BRfSS data is pulled from a list of dataframes from the code 'brfss_state_weighted'

#Data from BRFSS is weighted and calculated as 
#(count MSM) / (count male population with response to sexual orientation and sex cols)

#Updated 12-3-26
#===============================================================================

calc.msm = function(data, strata = character(), national = FALSE) {
    data %>%
        filter(sex == "male", !is.na(risk)) %>%
        mutate(msm = as.numeric(risk == "msm")) %>%
        group_by(across(all_of(c("year", if (!national) "location", strata)))) %>%
        summarise(
            msm_total  = sum(msm * `_LLCPWT`),
            n_weighted = sum(`_LLCPWT`),
            n_eff      = sum(`_LLCPWT`)^2 / sum(`_LLCPWT`^2),   #Kish effective sample size, used for proportion.msm.n.eff
            value      = msm_total / n_weighted,
            .groups = "drop"
        ) %>%
        mutate(
            year = as.character(year),
            location = if (national) "US" else as.character(location),
            outcome = "proportion.msm"
        ) %>%   #No sex column: proportion.msm is not stratified by sex in the syphilis manager (denominator is still males only, see filter above)
        as.data.frame()
}


# State-level
data.list.brfss.state.msm = lapply(data.list.brfss.state.clean, function(file)
    list(file[[1]], calc.msm(file[[3]])))

data.list.brfss.state.msm.race = lapply(data.list.brfss.state.clean, function(file)
    list(file[[1]], calc.msm(subset(file[[3]], !is.na(race)), "race")))

data.list.brfss.state.msm.age = lapply(data.list.brfss.state.clean, function(file)
    list(file[[1]], calc.msm(subset(file[[3]], !is.na(age) & age != "Unknown"), "age")))


# National-level
national.data = dplyr::bind_rows(
    lapply(data.list.brfss.state.clean, function(file) {
        file[[3]] %>%
            mutate(SEQNO = as.character(SEQNO))
    })
)

data.list.brfss.national.msm = list(list(
    "US",
    calc.msm(national.data, national = TRUE)
))

data.list.brfss.national.msm.race = list(list(
    "US",
    calc.msm(subset(national.data, !is.na(race)), "race", national = TRUE)
))

data.list.brfss.national.msm.age = list(list(
    "US",
    calc.msm(subset(national.data, !is.na(age) & age != "Unknown"), "age", national = TRUE)
))


# Combine national and state into one list
data.list.brfss.msm.all = c(
    data.list.brfss.state.msm,
    data.list.brfss.state.msm.race,
    data.list.brfss.state.msm.age,
    data.list.brfss.national.msm,
    data.list.brfss.national.msm.race,
    data.list.brfss.national.msm.age
)


# Put BRFSS Data: ---------------------------------------------------------

data.list.brfss.msm.all.put = lapply(data.list.brfss.msm.all, `[[`, 2)  

for (data in data.list.brfss.msm.all.put) {
    
    data.manager$put.long.form(
        data = data,
        ontology.name = 'brfss.msm',
        source = 'brfss',
        metadata = list(
            author = "Centers for Disease Control and Prevention",
            year = "2013-2024",
            access.date= "08-21-25",
            url = "https://www.cdc.gov/brfss/index.html",
            details = "BRFSS Survey Data. Data by MSA is for 2014-2024.  Data by state is 2013-2024."))
}


# Adding "proportion.msm.n.eff" from BRFSS --------------------------------
#Effective sample size behind each proportion.msm estimate (Kish):
#(sum of the BRFSS weights)^2 / (sum of the squared weights), over the same men
#used for proportion.msm (males with a sexual orientation response).
#Same strata as above: total, race, age for state and national. No sex column,
#to match proportion.msm here. Replaces 'proportion.msm.n' (weighted count) in
#the syphilis manager only; the HIV manager still has proportion.msm.n.

data.list.brfss.msm.n.eff.put = lapply(data.list.brfss.msm.all.put, function(data) {
    data %>%
        select(-msm_total, -n_weighted, -value) %>%
        rename(value = n_eff) %>%
        mutate(outcome = "proportion.msm.n.eff") %>%
        as.data.frame()
})

for (data in data.list.brfss.msm.n.eff.put) {

    data.manager$put.long.form(
        data = data,
        ontology.name = 'brfss.msm',
        source = 'brfss',
        metadata = list(
            author = "Centers for Disease Control and Prevention",
            year = "2013-2024",
            access.date= "08-21-25",
            url = "https://www.cdc.gov/brfss/index.html",
            details = "BRFSS Survey Data. Kish effective sample size for proportion.msm: (sum of weights)^2 / sum of squared weights, among men with a sexual orientation response."))
}


#===============================================================================
# Source Two = Emory 
#===============================================================================
surveillance.manager = load.data.manager(name="surveillance.manager", file="Q:/data_managers/surveillance.manager.rdata")

#As of 12-17-26 the HIV manager no longer has a sex dimension for these outcomes. exact=FALSE reads year__location,
#or year__location__sex from an older surveillance manager (where only males have data).
#Pull 2011
emory_sex_2011 = as.data.frame.table(surveillance.manager$data$proportion.msm$estimate$emory$emory[["year__location", exact=FALSE]])%>%
rename(value = Freq)%>%
  mutate(year = as.character(year))%>%
  mutate(location = as.character(location))%>%
  mutate(value = as.numeric(value))%>%
  mutate(outcome = "proportion.msm")%>%
  filter(location != "51515")%>% #Removed this from the locations package March 2025%>%
    select(-any_of("sex"))%>%
    filter(!is.na(value))
    
#Pull 2020
emory_sex_2020 = as.data.frame.table(surveillance.manager$data$proportion.msm.last.year$estimate$emory$emory[["year__location", exact=FALSE]])%>%
    rename(value = Freq)%>%
    mutate(year = as.character(year))%>%
    mutate(location = as.character(location))%>%
    mutate(value = as.numeric(value))%>%
    mutate(outcome = "proportion.msm.last.year")%>%
    filter(location != "51515")%>% #Removed this from the locations package March 2025%>%
    select(-any_of("sex"))%>%
    filter(!is.na(value))


#Emory Put
  data.manager$put.long.form(
    data = emory_sex_2011,
    ontology.name = 'emory',
    source = 'emory',
    metadata = list(
        author = "Grey, J. A.; Bernstein, K. T.; Sullivan, P. S.; Purcell, D. W.; Chesson, H. W.; Gift, T. L.; Rosenberg, E. S.",
        year = "2016",
        access.date= "11-14-23",
        url = "https://pubmed.ncbi.nlm.nih.gov/27227149/",
        details = "Emory 2011 MSM estimates"))
  
  data.manager$put.long.form(
      data = emory_sex_2020,
      ontology.name = 'emory',
      source = 'emory',
      metadata = list(
          author = "Islek, Duygu; DuBose, Stephanie; Le, Gordon; Hall, Eric W.; Sullivan, Patrick S.",
          year = "2026",
          access.date= "08-20-26",
          url = "https://doi.org/10.1093/ofid/ofag148",
          details = "Emory 2020 MSM estimates"))
  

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
      metadata = list(
          author = "Grey, J. A.; Bernstein, K. T.; Sullivan, P. S.; Purcell, D. W.; Chesson, H. W.; Gift, T. L.; Rosenberg, E. S.",
          year = "2016",
          access.date= "11-14-23",
          url = "https://pubmed.ncbi.nlm.nih.gov/27227149/",
          details = "Emory 2011 MSM estimates.  National msm data is summed from 2011 Emory estimates"))
  }
  

# BRFSS National ----------------------------------------------------------

  #I'm going to write a separate code for this.

  

# -------------------------------------------------------------------------
#Adding aggregated proportion.msm by MSA for 2011 only.  This is because
  #2020 data already has data by MSA.
  
  agg.msa.2011 <- as.data.frame.table(surveillance.manager$data$proportion.msm$estimate$emory.aggregated$emory[["year__location", exact=FALSE]])%>%
      select(-any_of("sex"))%>%
      mutate(year = as.character(year),
             value = as.numeric(Freq),
             location = as.character(location),
             outcome = "proportion.msm")%>%
      filter(!is.na(value))
  
      
      data.manager$put.long.form(
          data = agg.msa.2011,
          ontology.name = 'emory',
          source = 'emory',
          metadata = list(
              author = "Grey, J. A.; Bernstein, K. T.; Sullivan, P. S.; Purcell, D. W.; Chesson, H. W.; Gift, T. L.; Rosenberg, E. S.",
              year = "2016",
              access.date= "11-14-23",
              url = "https://pubmed.ncbi.nlm.nih.gov/27227149/",
              details = "Aggregated using Emory 2011 MSM estimates"))
          

  
