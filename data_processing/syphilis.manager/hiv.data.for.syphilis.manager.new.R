#Read in files:
DATA.DIR.DIAGNOSES=file.path(Q_ROOT, "data_raw/diagnoses")
DATA.DIR.PREVALENCE=file.path(Q_ROOT, "data_raw/prevalence")
DATA.DIR.SLE=file.path(Q_ROOT, "data_raw/sle")
DATA.DIR.NATIONAL.SUPPRESSION=file.path(Q_ROOT, "data_raw/sle/national_suppression")
DATA.DIR.KNOWLEDGE=file.path(Q_ROOT, "data_raw/knowledge") #This is used for total prevalence

#---HIV Diagnoses---#
diagnoses_files <- Sys.glob(paste0(DATA.DIR.DIAGNOSES, '/*.csv'))
#creating a list with sublists of filename, data#

data.list.diagnoses <- lapply(diagnoses_files, function(x){
    
    lines <- readLines(x, n = 50)
    header_line <- grep("Indicator", lines)[1]
    skip <- header_line - 1
    
    list(
        filename = x,
        data = read.csv(x,
                        skip = skip,
                        header = TRUE,
                        colClasses = c(FIPS = "character")))
})
#---HIV Prevalence---#
prevalence_files <- Sys.glob(paste0(DATA.DIR.PREVALENCE, '/*.csv'))

data.list.prevalence <- lapply(prevalence_files, function(x){
    
    lines <- readLines(x, n = 50)
    header_line <- grep("Indicator", lines)[1]
    skip <- header_line - 1
    
    list(
        filename = x,
        data = read.csv(x,
                        skip = skip,
                        header = TRUE,
                        colClasses = c(FIPS = "character")))
})

#---Suppression, Linkage, Receipt of Care---#
sle_files <- Sys.glob(paste0(DATA.DIR.SLE, '/*.csv'))

data.list.sle <- lapply(sle_files, function(x){
    
    lines <- readLines(x, n = 50)
    header_line <- grep("Indicator", lines)[1]
    skip <- header_line - 1
    
    list(
        filename = x,
        data = read.csv(x,
                        skip = skip,
                        header = TRUE,
                        colClasses = c(FIPS = "character")))
})

#---National Level Suppression--#
national_suppression_files <- Sys.glob(paste0(DATA.DIR.NATIONAL.SUPPRESSION, '/*.csv'))

data.list.national.suppression <- lapply(national_suppression_files, function(x){
    
    lines <- readLines(x, n = 50)
    header_line <- grep("Indicator", lines)[1]
    skip <- header_line - 1
    
    list(
        filename = x,
        data = read.csv(x,
                        skip = skip,
                        header = TRUE))
})

#---Knowledge ---#
knowledge_files <- Sys.glob(paste0(DATA.DIR.KNOWLEDGE, '/*.csv'))

data.list.knowledge <- lapply(knowledge_files, function(x){
    
    lines <- readLines(x, n = 50)
    header_line <- grep("Indicator", lines)[1]
    skip <- header_line - 1
    
    list(
        filename = x,
        data = read.csv(x,
                        skip = skip,
                        header = TRUE,
                        colClasses = c(FIPS = "character")))
})

################################################################################
###Define the 'mappings' for Atlas plus data###

outcome.mappings = c('HIV diagnoses'='hiv.diagnoses',
                     'HIV prevalence' = 'hiv.diagnosed.prevalence',
                     'Linkage to HIV care' = 'hiv.linkage_1mo',
                     'Receipt of HIV medical care' = 'hiv.engagement',
                     'HIV viral suppression' = 'hiv.suppression',
                     'Knowledge of Status' = 'hiv.awareness')

risk.mappings = c('Heterosexual contact' = 'heterosexual',
                  'Injection drug use' = 'idu',
                  'Other' = 'other',
                  'Male-to-male sexual contact' = 'msm',
                  'Male-to-male sexual contact and injection drug use' = 'msm_idu')

age.mappings = c('13-24' = '13-24 years',
                 '25-34' = '25-34 years',
                 '35-44' = '35-44 years',
                 '45-54' = '45-54 years',
                 '55-64' = '55-64 years',
                 '65+' = '65+ years')

national.age.mappings = c('13-24' = '13-24 years',
                          '25-34' = '25-34 years',
                          '35-44' = '35-44 years',
                          '45-54' = '45-54 years',
                          '55-64' = '55-64 years',
                          '65+' = '65+ years')

################################################################################
#---Clean Diagnoses---#

data.list.clean.diagnoses = lapply(data.list.diagnoses, function(file){
    
    data=file[["data"]]
    filename = file[["filename"]]
    
    
    #Universal Cleaning#
    data$outcome = outcome.mappings[data$Indicator]
    data = data[!is.na(data$outcome),]
    
    names(data)[names(data)=='Year'] = 'year'   
    data$year = substring(data$year,1, 4)                                          
    data$year = as.character(data$year)
    
    data$Cases[data$Cases %in% c("Data suppressed")] = NA    
    data$Cases[data$Cases %in% c("Data not available")] = NA  
    data$value = as.numeric(gsub(",", '', data$Cases))   
    
    #Location conditionals#
    if(grepl("state", filename)) {
        names(state.abb) <- state.name 
        data$Geography= gsub('[^[:alnum:] ]',"",data$Geography) #some states have ^ for preliminary data#
        names(data)[names(data)=='Geography'] = 'state'
        data$location =ifelse (data$state == "District of Columbia", "DC", state.abb[data$state]) 
    }
    if(grepl("ehe", filename)) {
        data$location = as.character(data$FIPS)
    }
    
    if(grepl("msa", filename)) {
        data$msa_indicator= substring(data$FIPS, 6, 10)
        
        data$msa_keep = ifelse(data$msa_indicator == "00000", "keep", "drop")
        data = subset(data,data$msa_keep == "keep")   #Can make this shorter once you check over everything#
        
        data$cbsa = substring(data$FIPS, 1, 5)
        data$location = paste("C", data$cbsa, sep=".")
        
    }
    
    if(grepl("allcounty", filename)) {
        data$location = as.character(data$FIPS)
        data <- data%>%
            filter(State != "Marshall Islands") # Fixing a data issue from Atlas Plus
    }
    
    if(grepl("national", filename)) {
        data$location = "US"
    }
    
    ##Demographic conditionals##
    
    if(grepl("age", filename)) {
        data$age = age.mappings[data$Age.Group]
    }
    if(grepl("race", filename)) {
        names(data)[names(data)=='Race.Ethnicity'] = 'race'
        data$race = tolower(data$race)
    }
    if(grepl("sex", filename)) {
        names(data)[names(data)=='Sex'] = 'sex'
        data$sex = tolower(data$sex)
    }
    if(grepl("male", filename)) {
        names(data)[names(data)=='Sex'] = 'sex'
        data$sex = tolower(data$sex)
    }
    if(grepl("female", filename)) {
        names(data)[names(data)=='Sex'] = 'sex'
        data$sex = tolower(data$sex)
    }
    if(grepl("risk", filename)) {
        data$risk = risk.mappings[data$Transmission.Category]
    }
    
    
    if(grepl("msa", filename)) { 
        
        data$location <- dplyr::case_when(
            data$location %in% c("C.39100", "C.28880") ~ "C.39100", #Poughkeepsie MSA has a new designation
            data$location %in% c("C.17460", "C.17410") ~ "C.17460", #Cleveland MSA changed their FIPS in 2023
            TRUE ~ data$location
        )
        
        # # Columns you WANT to group by   #NOTE: This chunk of code would sum together the values for the above MSAs but bc their data changed for one year I don't think it's necessary
        # desired_cols <- c("outcome", "year", "location", "age", "race", "sex", "risk")
        # 
        # # Keep only those that exist in this dataframe
        # group_cols <- intersect(desired_cols, names(data))
        # 
        # data <- data %>%
        #     dplyr::group_by(dplyr::across(all_of(group_cols))) %>%
        #     dplyr::summarise(value = sum(value, na.rm = TRUE), .groups = "drop")
    }
    
    data = as.data.frame(data)
    list(filename, data)
    
})

#---Clean Prevalence---#

data.list.clean.prevalence = lapply(data.list.prevalence, function(file){
    
    data=file[["data"]]
    filename = file[["filename"]]
    
    data$outcome = outcome.mappings[data$Indicator]
    data = data[!is.na(data$outcome),]
    
    names(data)[names(data)=='Year'] = 'year'   
    data$year = substring(data$year,1, 4)                                          
    data$year = as.character(data$year)
    
    data$Cases[data$Cases %in% c("Data suppressed")] = NA    
    data$Cases[data$Cases %in% c("Data not available")] = NA  
    data$value = as.numeric(gsub(",", '', data$Cases))   
    
    if(grepl("state", filename)) {
        names(state.abb) <- state.name 
        data$Geography= gsub('[^[:alnum:] ]',"",data$Geography) #some states have ^ for preliminary data#
        names(data)[names(data)=='Geography'] = 'state'
        data$location =ifelse (data$state == "District of Columbia", "DC", state.abb[data$state]) 
    }
    if(grepl("ehe", filename)) {
        data$location = as.character(data$FIPS)
    }
    if(grepl("msa", filename)) {
        data$msa_indicator= substring(data$FIPS, 6, 10)
        
        data$msa_keep = ifelse(data$msa_indicator == "00000", "keep", "drop")
        data = subset(data,data$msa_keep == "keep")   #Can make this shorter once you check over everything#
        
        data$cbsa = substring(data$FIPS, 1, 5)
        data$location = paste("C", data$cbsa, sep=".")
    }
    if(grepl("allcounty", filename)) {
        data$location = as.character(data$FIPS)
    } 
    
    if(grepl("national", filename)) {
        data$location = "US"
    }
    
    if(grepl("age", filename)) {
        data$age = age.mappings[data$Age.Group]
    }
    if(grepl("race", filename)) {
        names(data)[names(data)=='Race.Ethnicity'] = 'race'
        data$race = tolower(data$race)
    }
    if(grepl("sex", filename)) {
        names(data)[names(data)=='Sex'] = 'sex'
        data$sex = tolower(data$sex)
    }
    if(grepl("male", filename)) {
        names(data)[names(data)=='Sex'] = 'sex'
        data$sex = tolower(data$sex)
    }
    if(grepl("female", filename)) {
        names(data)[names(data)=='Sex'] = 'sex'
        data$sex = tolower(data$sex)
    }
    if(grepl("risk", filename)) {
        data$risk = risk.mappings[data$Transmission.Category]
    }
    
    if(grepl("msa", filename)) { 
        
        data$location <- dplyr::case_when(
            data$location %in% c("C.39100", "C.28880") ~ "C.39100", #Poughkeepsie MSA has a new designation
            data$location %in% c("C.17460", "C.17410") ~ "C.17460", #Cleveland MSA changed their FIPS in 2023
            TRUE ~ data$location
        )
        
        # # Columns you WANT to group by   #NOTE: This chunk of code would sum together the values for the above MSAs but bc their data changed for one year I don't think it's necessary
        # desired_cols <- c("outcome", "year", "location", "age", "race", "sex", "risk")
        # 
        # # Keep only those that exist in this dataframe
        # group_cols <- intersect(desired_cols, names(data))
        # 
        # data <- data %>%
        #     dplyr::group_by(dplyr::across(all_of(group_cols))) %>%
        #     dplyr::summarise(value = sum(value, na.rm = TRUE), .groups = "drop")
    }
    
    data = as.data.frame(data)
    list(filename, data) 
    
} )

#---Clean SLE---#

data.list.clean.sle = lapply(data.list.sle, function(file){
    
    data=file[["data"]]
    filename = file[["filename"]]
    
    data$outcome = outcome.mappings[data$Indicator]
    data = data[!is.na(data$outcome),]
    
    data= subset(data, data$outcome == "hiv.suppression" | data$outcome == "hiv.engagement")
    
    names(data)[names(data)=='Year'] = 'year'   
    data$year = substring(data$year,1, 4)                                          
    data$year = as.character(data$year)
    
    #Pulling from 'percent' variable
    data$Percent[data$Percent %in% c("Data suppressed")] = NA    
    data$Percent[data$Percent %in% c("Data not available")] = NA 
    data$Percent = as.numeric(data$Percent)
    data$value = (data$Percent/100) 
    
    if(grepl("state", filename)) {
        names(state.abb) <- state.name 
        data$Geography= gsub('[^[:alnum:] ]',"",data$Geography) #some states have ^ for preliminary data#
        names(data)[names(data)=='Geography'] = 'state'
        data$location =ifelse (data$state == "District of Columbia", "DC", state.abb[data$state]) 
    }
    if(grepl("ehe", filename)) {
        data$location = as.character(data$FIPS)
        data$location = str_pad(data$location, width = 5, side = "left", pad = "0")
    }
    if(grepl("msa", filename)) {
        data$msa_indicator= substring(data$FIPS, 6, 10)
        
        data$msa_keep = ifelse(data$msa_indicator == "00000", "keep", "drop")
        data = subset(data,data$msa_keep == "keep")   #Can make this shorter once you check over everything#
        
        data$cbsa = substring(data$FIPS, 1, 5)
        data$location = paste("C", data$cbsa, sep=".")
    }
    if(grepl("allcounty", filename)) {
        data$location = as.character(data$FIPS)
        data$location = str_pad(data$location, width = 5, side = "left", pad = "0")
    }  
    
    if(grepl("_age", filename)) {
        data$age = age.mappings[data$Age.Group]
    }
    if(grepl("race", filename)) {
        names(data)[names(data)=='Race.Ethnicity'] = 'race'
        data = subset(data, data$race != "Multiracial")
        data$race = tolower(data$race)
    }
    if(grepl("sex", filename)) {
        names(data)[names(data)=='Sex'] = 'sex'
        data$sex = tolower(data$sex)
    }
    if(grepl("male", filename)) {
        names(data)[names(data)=='Sex'] = 'sex'
        data$sex = tolower(data$sex)
    }
    if(grepl("female", filename)) {
        names(data)[names(data)=='Sex'] = 'sex'
        data$sex = tolower(data$sex)
    }
    if(grepl("risk", filename)) {
        data$risk = risk.mappings[data$Transmission.Category]
    }
    
    if(grepl("msa", filename)) { 
        
        data$location <- dplyr::case_when(
            data$location %in% c("C.39100", "C.28880") ~ "C.39100", #Poughkeepsie MSA has a new designation
            data$location %in% c("C.17460", "C.17410") ~ "C.17460", #Cleveland MSA changed their FIPS in 2023
            TRUE ~ data$location
        )
        
        # # Columns you WANT to group by   #NOTE: This chunk of code would sum together the values for the above MSAs but bc their data changed for one year I don't think it's necessary
        # desired_cols <- c("outcome", "year", "location", "age", "race", "sex", "risk")
        # 
        # # Keep only those that exist in this dataframe
        # group_cols <- intersect(desired_cols, names(data))
        # 
        # data <- data %>%
        #     dplyr::group_by(dplyr::across(all_of(group_cols))) %>%
        #     dplyr::summarise(value = sum(value, na.rm = TRUE), .groups = "drop")
    }
    
    list(filename, data) 
    
})

#---Clean National Suppression---#

national.suppression = lapply(data.list.national.suppression , function(file){
    
    data=file[["data"]]
    filename = file[["filename"]]
    
    data$outcome = outcome.mappings[data$Indicator]
    data = data[!is.na(data$outcome),]
    
    names(data)[names(data)=='Year'] = 'year'   
    data$year = substring(data$year,1, 4)                                          
    data$year = as.character(data$year)
    
    #Pulling from 'percent' variable
    data$Percent[data$Percent %in% c("Data suppressed")] = NA    
    data$Percent[data$Percent %in% c("Data not available")] = NA 
    data$Percent = as.numeric(data$Percent)
    data$value = (data$Percent/100) 
    
    data$location = "US"
    
    if(grepl("age", filename)) {
        data$age = national.age.mappings[data$Age.Group]
    }
    if(grepl("race", filename)) {
        names(data)[names(data)=='Race.Ethnicity'] = 'race'
        data$race = tolower(data$race)
        data = subset(data, data$race != "multiracial")  #removing multiracial 10-14-24
    }
    if(grepl("sex", filename)) {
        names(data)[names(data)=='Sex'] = 'sex'
        data$sex = tolower(data$sex)
    }
    if(grepl("risk", filename)) {
        data$risk = risk.mappings[data$Transmission.Category]
    }
    if(grepl("male", filename)) {
        names(data)[names(data)=='Sex'] = 'sex'
        data$sex = tolower(data$sex)
    }
    if(grepl("female", filename)) {
        names(data)[names(data)=='Sex'] = 'sex'
        data$sex = tolower(data$sex)
    }
    
    list(filename, data) 
    
})

#---Clean Knowledge---#

data.list.clean.knowledge = lapply(data.list.knowledge, function(file){
    
    data=file[["data"]]
    filename = file[["filename"]]
    
    data$outcome = outcome.mappings[data$Indicator]
    data = data[!is.na(data$outcome),]
    
    names(data)[names(data)=='Year'] = 'year'   
    data$year = substring(data$year,1, 4)                                          
    data$year = as.character(data$year)
    
    #Pulling from 'percent' variable
    data$Percent[data$Percent %in% c("Data suppressed")] = NA    
    data$Percent[data$Percent %in% c("Data not available")] = NA 
    data$Percent = as.numeric(data$Percent)
    data$value = (data$Percent/100)   
    
    
    if(grepl("state", filename)) {
        names(state.abb) <- state.name 
        data$Geography= gsub('[^[:alnum:] ]',"",data$Geography) #some states have ^ for preliminary data#
        names(data)[names(data)=='Geography'] = 'state'
        data$location =ifelse (data$state == "District of Columbia", "DC", state.abb[data$state]) 
    }
    if(grepl("ehe", filename)) {
        data$location = as.character(data$FIPS)
    }
    if(grepl("msa", filename)) {
        data$msa_indicator= substring(data$FIPS, 6, 10)
        
        data$msa_keep = ifelse(data$msa_indicator == "00000", "keep", "drop")
        data = subset(data,data$msa_keep == "keep")   #Can make this shorter once you check over everything#
        
        data$cbsa = substring(data$FIPS, 1, 5)
        data$location = paste("C", data$cbsa, sep=".")
    }
    if(grepl("allcounty", filename)) {
        data$location = as.character(data$FIPS)
    }  
    
    if(grepl("age", filename)) {
        data$age = age.mappings[data$Age.Group]
    }
    if(grepl("race", filename)) {
        names(data)[names(data)=='Race.Ethnicity'] = 'race'
        data$race = tolower(data$race)
    }
    if(grepl("sex", filename)) {
        names(data)[names(data)=='Sex'] = 'sex'
        data$sex = tolower(data$sex)
    }
    if(grepl("male", filename)) {
        names(data)[names(data)=='Sex'] = 'sex'
        data$sex = tolower(data$sex)
    }
    if(grepl("female", filename)) {
        names(data)[names(data)=='Sex'] = 'sex'
        data$sex = tolower(data$sex)
    }
    if(grepl("risk", filename)) {
        data$risk = risk.mappings[data$Transmission.Category]
    }
    
    list(filename, data) 
    
} )

#Create a new dataset to put in the 'population' column for the outcome=knowledge/awareness data
#this is because this proportion has a denominator value which is an estimation of both dx and un-dx hiv cases and we don't have this anywhere else
#Clean knowldge population
data.list.clean.awareness.population = lapply(data.list.knowledge, function(file){
    
    data=file[["data"]]
    filename = file[["filename"]]
    
    data$outcome = "hiv.total.prevalence"
    
    names(data)[names(data)=='Year'] = 'year'   
    data$year = substring(data$year,1, 4)                                          
    data$year = as.character(data$year)
    
    #Pulling from 'population' variable
    data$Population[data$Population %in% c("Data suppressed")] = NA    
    data$Population[data$Population %in% c("Data not available")] = NA 
    data$Population = as.numeric(gsub(",", '', data$Population))  
    data$value = data$Population
    
    
    if(grepl("state", filename)) {
        names(state.abb) <- state.name 
        data$Geography= gsub('[^[:alnum:] ]',"",data$Geography) #some states have ^ for preliminary data#
        names(data)[names(data)=='Geography'] = 'state'
        data$location =ifelse (data$state == "District of Columbia", "DC", state.abb[data$state]) 
    }
    if(grepl("ehe", filename)) {
        data$location = as.character(data$FIPS)
    }
    if(grepl("msa", filename)) {
        data$msa_indicator= substring(data$FIPS, 6, 10)
        
        data$msa_keep = ifelse(data$msa_indicator == "00000", "keep", "drop")
        data = subset(data,data$msa_keep == "keep")   #Can make this shorter once you check over everything#
        
        data$cbsa = substring(data$FIPS, 1, 5)
        data$location = paste("C", data$cbsa, sep=".")
    }
    if(grepl("allcounty", filename)) {
        data$location = as.character(data$FIPS)
    }  
    
    if(grepl("age", filename)) {
        data$age = age.mappings[data$Age.Group]
    }
    if(grepl("race", filename)) {
        names(data)[names(data)=='Race.Ethnicity'] = 'race'
        data$race = tolower(data$race)
    }
    if(grepl("sex", filename)) {
        names(data)[names(data)=='Sex'] = 'sex'
        data$sex = tolower(data$sex)
    }
    if(grepl("male", filename)) {
        names(data)[names(data)=='Sex'] = 'sex'
        data$sex = tolower(data$sex)
    }
    if(grepl("female", filename)) {
        names(data)[names(data)=='Sex'] = 'sex'
        data$sex = tolower(data$sex)
    }
    if(grepl("risk", filename)) {
        data$risk = risk.mappings[data$Transmission.Category]
    }
    
    list(filename, data) 
} )
#########################################
##Put data into data manager###

##Outcome=diagnoses

diagnoses_all = lapply(data.list.clean.diagnoses, `[[`, 2)  

for (data in diagnoses_all) {
    
    data.manager$put.long.form(
        data = data,
        ontology.name = 'cdc',
        source = 'cdc.hiv',
        dimension.values.to.distribute = list(race=c('multiracial')),
        metadata = list(
            author = "Centers for Disease Control and Prevention",
            year = "2000-2025",
            access.date= "6-4-26",
            url = "https://www.cdc.gov/nchhstp/about/atlasplus.html",
            details = "CDC Atlas Plus HIV Epidemiology Data"))
}

##Outcome=prevalence
prevalence_all = lapply(data.list.clean.prevalence, `[[`, 2) 

for (data in prevalence_all) {
    
    data.manager$put.long.form(
        data = data,
        ontology.name = 'cdc',
        source = 'cdc.hiv',
        dimension.values.to.distribute = list(race=c('multiracial')),
        metadata = list(
            author = "Centers for Disease Control and Prevention",
            year = "2000-2025",
            access.date= "3-20-26",
            url = "https://www.cdc.gov/nchhstp/about/atlasplus.html",
            details = "CDC Atlas Plus HIV Epidemiology Data"))
}

##Outcome=SLE 
sle_all = lapply(data.list.clean.sle, `[[`, 2) 

for (data in sle_all) {
    
    data.manager$put.long.form(
        data = data,
        ontology.name = 'cdc',
        source = 'cdc.hiv',
        dimension.values = list(),
        metadata = list(
            author = "Centers for Disease Control and Prevention",
            year = "2000-2025",
            access.date= "6-4-26",
            url = "https://www.cdc.gov/nchhstp/about/atlasplus.html",
            details = "CDC Atlas Plus HIV Epidemiology Data"))
}

##National Suppression 
national_suppression_all = lapply(national.suppression, `[[`, 2) 

for (data in national_suppression_all) {
    
    data.manager$put.long.form(
        data = data,
        ontology.name = 'cdc',
        source = 'cdc.hiv',
        dimension.values = list(),
        metadata = list(
            author = "Centers for Disease Control and Prevention",
            year = "2000-2025",
            access.date= "3-2-26",
            url = "https://www.cdc.gov/nchhstp/about/atlasplus.html",
            details = "CDC Atlas Plus HIV Epidemiology Data"))
}


##outcome= total.prevalence (for population for knowledge
total_prev_all = lapply( data.list.clean.awareness.population, `[[`, 2)  

for (data in total_prev_all) {
    
    data.manager$put.long.form(
        data = data,
        ontology.name = 'cdc',
        source = 'cdc.hiv',
        dimension.values = list(),
        metadata = list(
            author = "Centers for Disease Control and Prevention",
            year = "2000-2025",
            access.date= "2-26-26",
            url = "https://www.cdc.gov/nchhstp/about/atlasplus.html",
            details = "CDC Atlas Plus HIV Epidemiology Data"))
}
