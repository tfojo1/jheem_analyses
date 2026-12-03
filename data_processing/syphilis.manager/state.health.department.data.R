#This code processes data from state health departments (STI Surveillance Reports)

DATA.DIR.STATE.HEALTH=file.path(Q_ROOT, "data_raw/syphilis.manager/state.health.department/final.compiled.datasets")

shd.files <- Sys.glob(paste0(DATA.DIR.STATE.HEALTH, '/*.xlsx'))

state.health.dept.data <- list()

for (file in shd.files) {
    
    file_name <- file_path_sans_ext(basename(file))
    sheets <- excel_sheets(file)
    
    for (sheet in sheets) {
        
        sheet_name <- paste(file_name, sheet, sep = "_")
        
        state.health.dept.data[[sheet_name]] <- list(
            filename = sheet_name,
            data = read_excel(file, sheet = sheet)
        )}}

# Clean -------------------------------------------------------------------

state.health.dept.data.clean = lapply(state.health.dept.data, function(file){
    
    data=file[["data"]]
    filename = file[["filename"]]
    
data$year = as.character(data$year)
data$location = as.character(data$location)

data$value = ifelse(data$value == "NA", NA, data$value)
data$value <- as.numeric(gsub(",", "", data$value))

#Group together races
if(grepl("race", filename)) {
    data<- data%>%
        mutate(race = str_to_lower((race)))%>%
        mutate(race= case_when(race == "american indian or alaska native" ~ "other",
                            race == "asian" ~ "other",
                            race == "multi race" ~ "other",
                            race == "native hawaiian or other pacific islander" ~ "other",
                            race == "unknown race" ~ "other",
                            race == "white, non-hispanic" ~ "white",
                               
                            race == "asian + native hawaiian/pacific islander + american indian/alaska native" ~ "other",
                               
                            race == "american indian/alaska native" ~ "other",
                            race == "asian/pacific islander/native hawaiian" ~ "other",
                            race == "other race/not specified" ~ "other",
                            
                            race == "native hawaiian/other pacific islander" ~ "other",
                            race == "asian/pacific islander" ~ "other",
                            
                            race == "other/unknown" ~ "other",
                            
                            TRUE ~ race ))%>%
        
                   group_by(outcome, year, race)%>%
                   mutate(new.value = sum(value, na.rm = T))%>%
                     select(-value)%>%
         rename(value = new.value)
}

#Group together age
if (grepl("age", filename)) {
    
    group_vars <- c("outcome", "year", "age")
    
    if ("sex" %in% names(data)) {
        group_vars <- c("outcome", "year", "sex", "age")
    }
    
        data<- data %>%
        group_by(across(all_of(group_vars))) %>%
        mutate(new.value = sum(value, na.rm = TRUE)) %>%
        select(-value) %>%
        rename(value = new.value)%>%
        mutate(age = paste(age, "years"))
}

if (grepl("sex", filename)) {
 data$sex = tolower(data$sex)
 data <- data%>%
     filter(sex != "unknown sex")
}

    data = as.data.frame(data)
    
    list(filename, data) 
    
})

# Separate Out Locations so Put Statement will have correct source Info --------

state.health.dept.data.clean.split = split(
    state.health.dept.data.clean,
    sub("\\.state_.*$", "", names(state.health.dept.data.clean))
)


# Put ---------------------------------------------------------------------

#Washington:
washington.put = lapply(state.health.dept.data.clean.split$washington, `[[`, 2)  

for (data in washington.put) {

    data.manager$put.long.form(
        data = data,
        ontology.name = 'state.health.dept',
        source = 'lhd',
        dimension.values.to.distribute = list(age = 'Unknown Age years'), #don't need to redistribute race bc i put it all in other
        dimension.values = list(),
        metadata = list(
            author = "Washington State Department of Health",
            year = "2017-2024",
            access.date= "07-01-26",
            url = "https://doh.wa.gov/you-and-your-family/illness-and-disease-z/sexually-transmitted-infections-sti",
            details = "This data was manually pulled from the health department websites."))
}

#Florida:

florida.put = lapply(state.health.dept.data.clean.split$florida, `[[`, 2)  

for (data in florida.put) {
    
    data.manager$put.long.form(
        data = data,
        ontology.name = 'state.health.dept',
        source = 'lhd',
        dimension.values.to.distribute = list(age = 'Unknown Age years'), #don't need to redistribute race bc i put it all in other
        dimension.values = list(),
        metadata = list(
            author = "Florida Department of Health Bureau of Communicable Diseases",
            year = "2006-2024",
            access.date= "07-01-26",
            url = "https://www.flhealthcharts.gov/ChartsDashboards/rdPage.aspx?rdReport=STD.Dataviewer&rdRequestForwarding=Form",
            details = "This data was manually pulled from the health department dashboard."))
}

#New York:

new.york.put = lapply(state.health.dept.data.clean.split$new.york, `[[`, 2)  

for (data in new.york.put) {
    
    data.manager$put.long.form(
        data = data,
        ontology.name = 'state.health.dept',
        source = 'lhd',
        dimension.values.to.distribute = list(age = 'Unknown Age years'), 
        dimension.values = list(),
        metadata = list(
            author = "New York State Department of Health",
            year = "2021-2024",
            access.date= "07-01-26",
            url = "https://www.health.ny.gov/statistics/diseases/communicable/std/",
            details = "This data was manually pulled from the health department websites."))
}

#Texas:

texas.put = lapply(state.health.dept.data.clean.split$texas, `[[`, 2)  

for (data in texas.put) {
    
    data.manager$put.long.form(
        data = data,
        ontology.name = 'state.health.dept',
        source = 'lhd',
        dimension.values.to.distribute = list(age = 'Unknown Age years'), #don't need to redistribute race bc i put it all in other
        dimension.values = list(),
        metadata = list(
            author = "Texas Department of State Health Services",
            year = "2015-2024",
            access.date= "07-01-26",
            url = "https://healthdata.dshs.texas.gov/dashboard/diseases/sexually-transmitted-diseases",
            details = "This data was manually pulled from the health department websites."))
}


#==============================================================================
#Put CA Data under separate ontology 
#Because it has different age groupings
#==============================================================================


DATA.DIR.CA.ONLY=file.path(Q_ROOT, "data_raw/syphilis.manager/state.health.department/final.compiled.datasets/california")

ca.files <- Sys.glob(paste0(DATA.DIR.CA.ONLY, '/*.xlsx'))

ca.dept.data <- list()

for (file in ca.files) {
    
    file_name <- file_path_sans_ext(basename(file))
    sheets <- excel_sheets(file)
    
    for (sheet in sheets) {
        
        sheet_name <- paste(file_name, sheet, sep = "_")
        
        ca.dept.data[[sheet_name]] <- list(
            filename = sheet_name,
            data = read_excel(file, sheet = sheet)
        )}}

# Clean (CA Only)-------------------------------------------------------------------

ca.dept.data.clean = lapply(ca.dept.data, function(file){
    
    data=file[["data"]]
    filename = file[["filename"]]
    
    data$year = as.character(data$year)
    data$location = as.character(data$location)
    
    data$value = ifelse(data$value == "NA", NA, data$value)
    data$value <- as.numeric(gsub(",", "", data$value))
    
    #Group together races
    if(grepl("race", filename)) {
        data<- data%>%
            mutate(race = str_to_lower((race)))%>%
            mutate(race= case_when(race == "american indian/alaska native" ~ "other",
                                   race == "asian" ~ "other",
                                   race == "asian/pacific islander" ~ "other",
                                   race == "native hawaiian/other pacific islander" ~ "other",
                                   race == "other/unknown" ~ "other",
                                   race == "other race/not specified" ~ "other",
                                   TRUE ~ race ))
    }
    
    if (grepl("age", filename)) {
        
        data<- data %>%
            mutate(age = case_when(age == "00-14" ~ "0-14",
                                   TRUE ~ age))%>%
            mutate(age = paste(age, "years"))
    }
    
    if (grepl("sex", filename)) {
        
        data$sex = tolower(data$sex)
    }
    
    #Group together categories that need to be recalculated:
    
    group_vars <- c("outcome", "year", "age", "sex", "race")
    group_vars <- intersect(group_vars, names(data))
    
    data <- data %>%
        group_by(across(all_of(group_vars))) %>%
        mutate(new.value = sum(value, na.rm = TRUE))%>%
        select(-value) %>%
        rename(value = new.value)
    
    data = as.data.frame(data)
    
    list(filename, data) 
    
})



# Put (CA Only)---------------------------------------------------------------------

ca.dept.data.clean.put = lapply(ca.dept.data.clean, `[[`, 2)  

for (data in ca.dept.data.clean.put) {
    
    data.manager$put.long.form(
        data = data,
        ontology.name = 'california.health.dept',
        source = 'lhd',
        dimension.values.to.distribute = list(age = 'unknown age years'), #don't need to redistribute race bc i put it all in other
        dimension.values = list(),
        metadata = list(
            author = "California Department of Public Health",
            year = "2019-2024",
            access.date= "07-01-26",
            url = "https://www.cdph.ca.gov/Programs/CID/DCDC/Pages/STD-Data.aspx",
            details = "This is for data manually pulled from health department websites.  The CA reports are from PDF reports that are available for download from the link."))
}



