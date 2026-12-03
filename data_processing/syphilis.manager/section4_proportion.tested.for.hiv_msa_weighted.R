#This code processes BRFSS data to create MSA level proportion.tested.for.hiv
#as well as proportion.tested.for.hiv.n

#This code was updated for SHIELD to create a mutually exclusive sex dimension
#that includes male, female, msm.

#Note that the BRFSS age groups and sex/risk dimensions are different for JHEEM vs. SHIELD

#==============================================================================
#Read in BRFSS Files
#==============================================================================

DATA.DIR.BRFSS.MSA=file.path(Q_ROOT, "data_raw/brfss/brfss_msa")

brfss_file_msa<- list.files(DATA.DIR.BRFSS.MSA, pattern = ".xpt", full.names = "TRUE")

brfss_file_msa_list <- lapply(brfss_file_msa, function(x) {
  list(filename=x, data=read_xpt(x))
})

#==============================================================================
#Create Mappings
#==============================================================================
brfss.sex.mappings = c('1' = 'male',
                       '2' = 'female',
                       '7' = NA,
                       '9' = NA)

brfss.age.mappings= c('1'= '18-24 years',
                      '2'= '25-29 years',
                      '3'='30-34 years',
                      '4'='35-39 years',
                      '5'='40-44 years',
                      '6'= '45-49 years',
                      '7'='50-54 years',
                      '8'='55-59 years',
                      '9'='60-64 years',
                      '10'='65-69 years',
                      '11'='70-74 years',
                      '12'= '75-79 years',
                      '13'= '80+ years',
                      '14'= 'Unknown')

brfss.race.mappings_RACEGR4= c('1'= 'other',
                               '2'= 'black',
                               '3'= 'other',
                               '4'= 'other',
                               '5'= 'hispanic',
                               '9'= NA)

#==============================================================================

#Creating a template of clean BRFSS Data for outcome proportion.tested

#==============================================================================
data.list.brfss.msa.clean = lapply(brfss_file_msa_list, function(file){
  
  data=file[["data"]] 
  filename = file[["filename"]] 
  
  #Format MSA for data manager#
  data$location = paste("C", data$`_MMSA`, sep=".")
  
  ####Removing Invalid MSAs (instructed by Todd 11/9########
  data <- data %>%
    mutate(location_check = locations::is.location.valid(location))%>%
    filter(location_check == "TRUE")
  
  if(grepl("2014", filename)) {
    data$year = as.numeric("2014")
    data$sex = as.character(data$SEX)
    data$race = data$`_RACEGR3`
    data$age = data$`_AGEG5YR`
    data$ever.tested = data$HIVTST6
  }
  if(grepl("2015", filename)) {
    data$year = as.numeric("2015")
    data$sex = as.character(data$SEX)
    data$race = data$`_RACEGR3`
    data$age = data$`_AGEG5YR`
    data$ever.tested = data$HIVTST6
  }
  if(grepl("2016", filename)) {
    data$year = as.numeric("2016")
    data$sex = as.character(data$SEX)
    data$race = data$`_RACEGR3`
    data$age = data$`_AGEG5YR`
    data$ever.tested = data$HIVTST6
  }
  if(grepl("2017", filename)) {
    data$year = as.numeric("2017")
    data$sex = as.character(data$SEX)
    data$race = data$`_RACEGR3`
    data$age = data$`_AGEG5YR`
    data$ever.tested = data$HIVTST6
  }
  if(grepl("2018", filename)) {
    data$year = as.numeric("2018")
    data$sex = as.character(data$SEX1)
    data$race = data$`_RACEGR3`
    data$age = data$`_AGEG5YR`
    data$ever.tested = data$HIVTST6
  }
  if(grepl("2019", filename)) {
    data$year = as.numeric("2019")
    data$sex = as.character(data$`_SEX`)
    data$race = data$`_RACEGR3`
    data$age = data$`_AGEG5YR`
    data$ever.tested = data$HIVTST7
  }
  if(grepl("2020", filename)) {
    data$year = as.numeric("2020")
    data$sex = as.character(data$`_SEX`)
    data$race = data$`_RACEGR3`
    data$age = data$`_AGEG5YR`
    data$ever.tested = data$HIVTST7
  }
  if(grepl("2021", filename)) {
    data$year = as.numeric("2021")
    data$sex = as.character(data$`_SEX`)
    data$race = data$`_RACEGR3`
    data$age = data$`_AGEG5YR`
    data$ever.tested = data$HIVTST7
  }
  if(grepl("2022", filename)) {
    data$year = as.numeric("2022")
    data$sex = as.character(data$`_SEX`)
    data$race = data$`_RACEGR4`
    data$age = data$`_AGEG5YR`
    data$ever.tested = data$HIVTST7
  }
  if(grepl("2023", filename)) {
      data$year = as.numeric("2023")
      data$sex = as.character(data$`_SEX`)
      data$race = data$`_RACEGR3`
      data$age = data$`_AGEG5YR`
      data$ever.tested = data$HIVTST7
  }
  
  if(grepl("2024", filename)) {
      data$year = as.numeric("2024")
      data$sex = as.character(data$`_SEX`)
      data$race = data$`_RACEGR3`
      data$age = data$`_AGEG5YR`
      data$ever.tested = data$HIVTST7
  }
  
  data$outcome = "proportion.tested.for.hiv"  
  
  data$sex = brfss.sex.mappings[data$sex]
  data$age = brfss.age.mappings[data$age]
  
   data$race = brfss.race.mappings_RACEGR4[data$race]
  
  data = subset(data, is.na(data$HIVTSTD3) | data$HIVTSTD3 != 999999) #Remove date of last HIV is refused- *this is the issue*
  
  # Create 'tested' variable (used to determine if test is in past year)------------------------------------------------
  
  #Do calculation to determine if test was in fact in the past year:
  data$test_year = as.numeric(str_sub(data$HIVTSTD3, -4))
  data$test_month = as.numeric(substring(data$HIVTSTD3, 1, nchar(data$HIVTSTD3)-4))
  
  #Copying from Todd's code#
  data$test_month = if_else((!is.na(data$test_month) & data$test_month==77), 6, data$test_month) #If month is missing but we have year- assuming june bc 50/50 prob#
  
  data$tested = as.numeric(!is.na(data$test_year) & data$test_year >= data$year) #create probabilities of testing in past year
  mask = !is.na(data$test_year) & data$test_year==(data$year-1)
  data$tested[mask] = data$test_month[mask] / 12
  
  #Correct any dates that are years in the future
  data$current_year = "2024" #YOU WILL NEED TO UPDATE THIS WHEN YOU GET NEW DATA but for now tested date should not be beyond BRFSS year
  data$tested = if_else(data$test_year > data$current_year, 0, data$tested) #If they reported a test date in the future, keep in the denominator
  
  
  # This is to address NAs in the 'tested' variable -----------------------------------------------------
  data$HIVTSTD3 = as.character(data$HIVTSTD3)
  data$tested = ifelse(is.na(data$HIVTSTD3) & data$ever.tested == '1', "0", data$tested)
  data$tested = ifelse(is.na(data$HIVTSTD3) & data$ever.tested == '2', "0", data$tested)
  data$tested = ifelse(is.na(data$HIVTSTD3) & data$ever.tested == '7', "0", data$tested)
  
  data$tested = ifelse(is.na(data$HIVTSTD3) & data$ever.tested == '9', "drop", data$tested)
  data$tested = ifelse(is.na(data$HIVTSTD3) & is.na(data$ever.tested), "drop", data$tested)
  
  data <- data %>%
    filter(tested != "drop")
  
  data$tested = as.numeric(data$tested)
 
  list(filename, data) 
})
#==============================================================================

#Outcome: proportion.tested
#Strata: Total (weighted)
#Location: MSA

#==============================================================================
data.list.brfss.msa.totals = lapply(data.list.brfss.msa.clean, function(file){
  
  data=file[[2]] 
  filename = file[[1]] 
  
  data<- data %>%
    group_by(location) %>%
    mutate(n_weighted = sum(`_MMSAWT`)) %>% #denominator should be the sum of weights#
    ungroup()
  
  data<- data %>%
    group_by(location) %>%
    mutate(sum_tested = sum(tested*`_MMSAWT`)) %>% #multiply numerator value by the weight value#
    ungroup()%>%
    mutate(proportion_tested = (sum_tested/n_weighted))
  
  data$proportion_tested = round(data$proportion_tested, digits=4)
  
  data$year = as.character(data$year)
  data$value = data$proportion_tested
  
  data <- data %>%
    select(outcome, year, location, sum_tested, n_weighted, value, `_MMSAWT`)
  data= as.data.frame(data)
  
  list(filename, data) 
})

#Put
msa.total.num = lapply(data.list.brfss.msa.totals, `[[`, 2)  

for (data in msa.total.num) {
    
    data.manager$put.long.form(
        data = data,
        ontology.name = 'brfss.shield',
        source = 'brfss',
        dimension.values = list(),
        metadata = list(
            author = "Centers for Disease Control and Prevention",
            year = "2013-2024",
            access.date= "08-21-25",
            url = "https://www.cdc.gov/brfss/index.html",
            details = "BRFSS Survey Data. Data by MSA is for 2014-2024.  Data by state is 2013-2024."))
}
#==============================================================================

#Outcome: proportion.tested
#Strata: Sex (weighted)
#Location: MSA

#==============================================================================
data.list.brfss.msa.sex = lapply(data.list.brfss.msa.clean, function(file){
  
  data=file[[2]] 
  filename = file[[1]] 
  
  data= subset(data, !is.na(data$sex)) #Remove sex is NA
  
  data<- data %>%
    group_by(location, sex) %>%
    mutate(n_weighted = sum(`_MMSAWT`)) %>% #denominator should be the sum of weights#
    ungroup()
  
  data<- data %>%
    group_by(location, sex) %>%
    mutate(sum_tested = sum(tested*`_MMSAWT`)) %>% #multiply numerator value by the weight value#
    ungroup()%>%
    mutate(proportion_tested = (sum_tested/n_weighted)) #denominators needs to be sum of weights by location by sex#
  
  data$proportion_tested = round(data$proportion_tested, digits=2)
  
  data$year = as.character(data$year)
  data$value = data$proportion_tested
  
  data <- data %>%
    select(outcome, year, location, sum_tested, n_weighted, value, sex, `_MMSAWT`)%>%
  
  #Add in blank rows for MSM sex dimension so that proportion.tested.for.hiv ontologies can be the same for state and MSA
  complete(
      year,
      location,
      outcome,
      sex = union(sex, "msm"),
      fill = list(
          sum_tested = NA,
          n_weighted = NA,
          value = NA,
          `_MMSAWT` = NA
      )
  )
  data= as.data.frame(data)
  
  list(filename, data) 
})

#Put
msa.sex.num = lapply(data.list.brfss.msa.sex, `[[`, 2)  

for (data in msa.sex.num) {
    
    data.manager$put.long.form(
        data = data,
        ontology.name = 'brfss.shield',
        source = 'brfss',
        dimension.values = list(),
        metadata = list(
            author = "Centers for Disease Control and Prevention",
            year = "2013-2024",
            access.date= "08-21-25",
            url = "https://www.cdc.gov/brfss/index.html",
            details = "BRFSS Survey Data. Data by MSA is for 2014-2024.  Data by state is 2013-2024."))
}
#==============================================================================

#Outcome: proportion.tested
#Strata: Age (weighted)
#Location: MSA

#==============================================================================
data.list.brfss.msa.age = lapply(data.list.brfss.msa.clean, function(file){
  
  data=file[[2]] 
  filename = file[[1]] 
  
  data= subset(data, !is.na(data$age)) #Remove missing age
  data= subset(data, data$age != 'Unknown')
  
  #Regroup age to meet SHIELD
  data$age = ifelse(data$age == '65-69 years', "65+ years", data$age)
  data$age = ifelse(data$age == '70-74 years', "65+ years", data$age)
  data$age = ifelse(data$age == '75-79 years', "65+ years", data$age)
  data$age = ifelse(data$age == '80+ years', "65+ years", data$age)
  
  data<- data %>%
    group_by(location, age) %>%
    mutate(n_weighted = sum(`_MMSAWT`)) %>% #denominator should be the sum of weights#
    ungroup()
  
  data<- data %>%
    group_by(location, age) %>%
    mutate(sum_tested = sum(tested*`_MMSAWT`)) %>% #multiply numerator value by the weight value#
    ungroup()%>%
    mutate(proportion_tested = (sum_tested/n_weighted)) #denominators needs to be sum of weights by location by age#
  
  data$proportion_tested = round(data$proportion_tested, digits=2)
  
  data$year = as.character(data$year)
  data$value = data$proportion_tested
  
  data <- data %>%
    select(outcome, year, location, sum_tested, n_weighted, value, age, `_MMSAWT`)
  data= as.data.frame(data)
  
  list(filename, data) 
})

#Put
msa.age.num = lapply(data.list.brfss.msa.age, `[[`, 2)  

for (data in msa.age.num) {
    
    data.manager$put.long.form(
        data = data,
        ontology.name = 'brfss.shield',
        source = 'brfss',
        dimension.values = list(),
        metadata = list(
            author = "Centers for Disease Control and Prevention",
            year = "2013-2024",
            access.date= "08-21-25",
            url = "https://www.cdc.gov/brfss/index.html",
            details = "BRFSS Survey Data. Data by MSA is for 2014-2024.  Data by state is 2013-2024."))
}
#==============================================================================

#Outcome: proportion.tested
#Strata: Race (weighted)
#Location: MSA

#==============================================================================
data.list.brfss.msa.race = lapply(data.list.brfss.msa.clean, function(file){
  
  data=file[[2]] 
  filename = file[[1]] 
  
  data= subset(data, !is.na(data$race)) #Remove unknown race
  data= subset(data, data$race != 'unknown')
  
  data<- data %>%
    group_by(location, race) %>%
    mutate(n_weighted = sum(`_MMSAWT`)) %>% #denominator should be the sum of weights#
    ungroup()
  
  data<- data %>%
    group_by(location, race) %>%
    mutate(sum_tested = sum(tested*`_MMSAWT`)) %>% #multiply numerator value by the weight value#
    ungroup()%>%
    mutate(proportion_tested = (sum_tested/n_weighted)) #denominators needs to be sum of weights by location by race#
  
  data$proportion_tested = round(data$proportion_tested, digits=2)
  
  data$year = as.character(data$year)
  data$value = data$proportion_tested
  
  data <- data %>%
    select(outcome, year, location, sum_tested, n_weighted, value, race, `_MMSAWT`)
  data= as.data.frame(data)
  
  list(filename, data) 
})

#Put
msa.race.num = lapply(data.list.brfss.msa.race, `[[`, 2)  

for (data in msa.race.num) {
    
    data.manager$put.long.form(
        data = data,
        ontology.name = 'brfss.shield',
        source = 'brfss',
        dimension.values = list(),
        metadata = list(
            author = "Centers for Disease Control and Prevention",
            year = "2013-2024",
            access.date= "08-21-25",
            url = "https://www.cdc.gov/brfss/index.html",
            details = "BRFSS Survey Data. Data by MSA is for 2014-2024.  Data by state is 2013-2024."))
}
#==============================================================================

#Outcome: proportion.tested.n
#Strata: Total (weighted)
#Location: MSA

#==============================================================================
data.list.brfss.msa.n = lapply(data.list.brfss.msa.totals, function(file){
  
  data=file[[2]] 
  filename = file[[1]] 
  
  data$outcome = "proportion.tested.for.hiv.n"
  data$value = data$n_weighted #replace the "population" calculated above as the outcome value
  
  data <- data %>%
    select(outcome, year, location, value)
  
  data= as.data.frame(data)
  list(filename, data) 
})

#Put
msa.total.denom = lapply(data.list.brfss.msa.n, `[[`, 2)  

for (data in msa.total.denom) {
    
    data.manager$put.long.form(
        data = data,
        ontology.name = 'brfss.shield',
        source = 'brfss',
        dimension.values = list(),
        metadata = list(
            author = "Centers for Disease Control and Prevention",
            year = "2013-2024",
            access.date= "08-21-25",
            url = "https://www.cdc.gov/brfss/index.html",
            details = "BRFSS Survey Data. Data by MSA is for 2014-2024.  Data by state is 2013-2024."))
}
#==============================================================================

#Outcome: proportion.tested.n
#Strata: Sex (weighted)
#Location: MSA

#==============================================================================
data.list.brfss.msa.sex.n = lapply(data.list.brfss.msa.sex, function(file){
  
  data=file[[2]] 
  filename = file[[1]] 
  
  data$outcome = "proportion.tested.for.hiv.n"
  data$value = data$n_weighted #replace the "population" calculated above as the outcome value
  
  data <- data %>%
    select(outcome, year, location, sex, value)
  
  data= as.data.frame(data)
  list(filename, data) 
})

#Put
msa.sex.denom = lapply(data.list.brfss.msa.sex.n, `[[`, 2)  

for (data in msa.sex.denom) {
    
    data.manager$put.long.form(
        data = data,
        ontology.name = 'brfss.shield',
        source = 'brfss',
        dimension.values = list(),
        metadata = list(
            author = "Centers for Disease Control and Prevention",
            year = "2013-2024",
            access.date= "08-21-25",
            url = "https://www.cdc.gov/brfss/index.html",
            details = "BRFSS Survey Data. Data by MSA is for 2014-2024.  Data by state is 2013-2024."))
}
#==============================================================================

#Outcome: proportion.tested.n
#Strata: Age (weighted)
#Location: MSA

#==============================================================================
data.list.brfss.msa.age.n = lapply(data.list.brfss.msa.age, function(file){
  
  data=file[[2]] 
  filename = file[[1]] 
  
  data$outcome = "proportion.tested.for.hiv.n"
  data$value = data$n_weighted #replace the "population" calculated above as the outcome value
  
  data <- data %>%
    select(outcome, year, location, age, value)
  
  data= as.data.frame(data)
  list(filename, data) 
})

#Put
msa.age.denom = lapply(data.list.brfss.msa.age.n, `[[`, 2)  

for (data in msa.age.denom) {
    
    data.manager$put.long.form(
        data = data,
        ontology.name = 'brfss.shield',
        source = 'brfss',
        dimension.values = list(),
        metadata = list(
            author = "Centers for Disease Control and Prevention",
            year = "2013-2024",
            access.date= "08-21-25",
            url = "https://www.cdc.gov/brfss/index.html",
            details = "BRFSS Survey Data. Data by MSA is for 2014-2024.  Data by state is 2013-2024."))
}
#==============================================================================

#Outcome: proportion.tested.n
#Strata: Race (weighted)
#Location: MSA

#==============================================================================
data.list.brfss.msa.race.n = lapply(data.list.brfss.msa.race, function(file){
  
  data=file[[2]] 
  filename = file[[1]] 
  
  data$outcome = "proportion.tested.for.hiv.n"
  data$value = data$n_weighted #replace the "population" calculated above as the outcome value
  
  data <- data %>%
    select(outcome, year, location, race, value)
  
  data= as.data.frame(data)
  list(filename, data) 
})

#PUt
msa.race.denom = lapply(data.list.brfss.msa.race.n, `[[`, 2)  

for (data in msa.race.denom) {
    
    data.manager$put.long.form(
        data = data,
        ontology.name = 'brfss.shield',
        source = 'brfss',
        dimension.values = list(),
        metadata = list(
            author = "Centers for Disease Control and Prevention",
            year = "2013-2024",
            access.date= "08-21-25",
            url = "https://www.cdc.gov/brfss/index.html",
            details = "BRFSS Survey Data. Data by MSA is for 2014-2024.  Data by state is 2013-2024."))
}


#==============================================================================

# Create Variance for proportion.tested.n (Added April 2024) 

#==============================================================================

#Variance- Total -----------------------------------------------------
variance.total = lapply(data.list.brfss.msa.totals, function(file){
  
  data=file[[2]] 
  filename = file[[1]] 
  
  data <- data %>%
    mutate(weight_squared = ((`_MMSAWT`)^2))%>%
    group_by(year, location)%>%
    mutate(sum_each_sq_weight = sum(weight_squared))%>%
    ungroup()%>%
    mutate(variance = value*(1-value)*(sum_each_sq_weight)/ ((n_weighted)^2))%>% #n_weighted is the sum of the weights by strata
    select(year, location, outcome, variance)%>%
    rename(value = variance) #rename the old value to now be variance.  This now represents the variance metric for the proportion tested outcome
  
  data<- data[!duplicated(data), ]
  
  data= as.data.frame(data)
  list(filename, data) 
})
#Variance- Sex -----------------------------------------------------
variance.sex = lapply(data.list.brfss.msa.sex, function(file){
  
  data=file[[2]] 
  filename = file[[1]] 
  
  data <- data %>%
    mutate(weight_squared = ((`_MMSAWT`)^2))%>%
    group_by(year, location, sex)%>%
    mutate(sum_each_sq_weight = sum(weight_squared))%>%
    ungroup()%>%
    mutate(variance = value*(1-value)*(sum_each_sq_weight)/ ((n_weighted)^2))%>% #n_weighted is the sum of the weights by strata
    select(year, location, outcome, variance, sex)%>%
    rename(value = variance) #rename the old value to now be variance.  This now represents the variance metric for the proportion tested outcome
  
  data<- data[!duplicated(data), ]
  
  data= as.data.frame(data)
  list(filename, data) 
})
#Variance- Age -----------------------------------------------------
variance.age = lapply(data.list.brfss.msa.age, function(file){
  
  data=file[[2]] 
  filename = file[[1]] 
  
  data <- data %>%
    mutate(weight_squared = ((`_MMSAWT`)^2))%>%
    group_by(year, location, age)%>%
    mutate(sum_each_sq_weight = sum(weight_squared))%>%
    ungroup()%>%
    mutate(variance = value*(1-value)*(sum_each_sq_weight)/ ((n_weighted)^2))%>% #n_weighted is the sum of the weights by strata
    select(year, location, outcome, variance, age)%>%
    rename(value = variance) #rename the old value to now be variance.  This now represents the variance metric for the proportion tested outcome
  
  data<- data[!duplicated(data), ]
  
  data= as.data.frame(data)
  list(filename, data) 
})

#Variance - Race ---------------------------------------------------
variance.race = lapply(data.list.brfss.msa.race, function(file){
  
  data=file[[2]] 
  filename = file[[1]] 
  
  data <- data %>%
    mutate(weight_squared = ((`_MMSAWT`)^2))%>%
    group_by(year, location, race)%>%
    mutate(sum_each_sq_weight = sum(weight_squared))%>%
    ungroup()%>%
    mutate(variance = value*(1-value)*(sum_each_sq_weight)/ ((n_weighted)^2))%>% #n_weighted is the sum of the weights by strata
    select(year, location, outcome, variance, race)%>%
    rename(value = variance) #rename the old value to now be variance.  This now represents the variance metric for the proportion tested outcome
  
  data<- data[!duplicated(data), ]
  
  data= as.data.frame(data)
  list(filename, data) 
})


# Put the variance data ---------------------------------------------------
prop.tested.variance= lapply(variance.total, `[[`, 2)

for (data in prop.tested.variance) {
  
  data.manager$put.long.form(
    data = data,
    ontology.name = 'brfss.shield',
    source = 'brfss',
    metric = 'variance',
    dimension.values = list(),
    metadata = list(
        author = "Centers for Disease Control and Prevention",
        year = "2013-2024",
        access.date= "08-21-25",
        url = "https://www.cdc.gov/brfss/index.html",
        details = "BRFSS Survey Data. Data by MSA is for 2014-2024.  Data by state is 2013-2024."))
}

prop.tested.variance.sex= lapply(variance.sex, `[[`, 2)

for (data in prop.tested.variance.sex) {
  
  data.manager$put.long.form(
    data = data,
    ontology.name = 'brfss.shield',
    source = 'brfss',
    metric = 'variance',
    dimension.values = list(),
    metadata = list(
        author = "Centers for Disease Control and Prevention",
        year = "2013-2024",
        access.date= "08-21-25",
        url = "https://www.cdc.gov/brfss/index.html",
        details = "BRFSS Survey Data. Data by MSA is for 2014-2024.  Data by state is 2013-2024."))
}

prop.tested.variance.age= lapply(variance.age, `[[`, 2)

for (data in prop.tested.variance.age) {
  
  data.manager$put.long.form(
    data = data,
    ontology.name = 'brfss.shield',
    source = 'brfss',
    metric = 'variance',
    dimension.values = list(),
    metadata = list(
        author = "Centers for Disease Control and Prevention",
        year = "2013-2024",
        access.date= "08-21-25",
        url = "https://www.cdc.gov/brfss/index.html",
        details = "BRFSS Survey Data. Data by MSA is for 2014-2024.  Data by state is 2013-2024."))
}

prop.tested.variance.race= lapply(variance.race, `[[`, 2)

for (data in prop.tested.variance.race) {
  
  data.manager$put.long.form(
    data = data,
    ontology.name = 'brfss.shield',
    source = 'brfss',
    metric = 'variance',
    dimension.values = list(),
    metadata = list(
        author = "Centers for Disease Control and Prevention",
        year = "2013-2024",
        access.date= "08-21-25",
        url = "https://www.cdc.gov/brfss/index.html",
        details = "BRFSS Survey Data. Data by MSA is for 2014-2024.  Data by state is 2013-2024."))
}



