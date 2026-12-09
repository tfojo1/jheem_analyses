#This code processes data that was manually pulled from health department websites:

#I'm removing any LHDs that did not report what counties make up their data points
#I'm combining primary and secondary syphilis into ps.syphilis

DATA.DIR.LHD=file.path(Q_ROOT, "data_raw/syphilis.manager/lhd")

lhd.files <- Sys.glob(paste0(DATA.DIR.LHD, '/*.xlsx'))

lhd.data <- lapply(lhd.files, function(x){
  list(filename=x, data=read_excel(x))
})

# Clean -------------------------------------------------------------------

lhd.data.clean = lapply(lhd.data, function(file){
  
  data=file[["data"]]
  filename = file[["filename"]]
  
  data <- data %>%
    mutate(year = as.character(year))%>%
    filter(LHD.Value != "Not Available")%>%
      filter(`Counties Included in MSA (per the data)` != 'Not stated')%>% #remove counties that don't report what counties their data represents
    mutate(value = as.numeric(LHD.Value))%>%
    filter(outcome != "cns.syphilis.diagnoses")%>%  #removing neurosyphilis for now
    select(outcome, location, year, value)%>%
    mutate(outcome = ifelse(outcome == "primary.syphilis.diagnoses" | outcome == "secondary.syphilis.diagnoses", "ps.syphilis.diagnoses", outcome))%>% #combining primary+secondary diagnoses into ps.syphilis
    group_by(year, location, outcome)%>%
     mutate(regrouped.value = sum(value))
      
   data = as.data.frame(data)
  
   list(filename, data) 
  
})



#============================================================================
#Adding in Updated Data for 2024 (and a few years prior)
#Parastu wants this for doxy calibration (April 2026)

#I'm going to put this several ways:
#1: data by county per outcome
#2: data summed to MSA per outcome
#3: MSA summed to total diagnoses
#============================================================================
DATA.DIR.LHD.NEW=file.path(Q_ROOT, "data_raw/syphilis.manager/lhd/lhd.updated")

lhd.files.new <- Sys.glob(paste0(DATA.DIR.LHD.NEW, '/*.xlsx'))

lhd.data.new <- lapply(lhd.files.new, function(x){
    list(filename=x, data=read_excel(x))
})

#1: Put data by county per outcome:
county.data <- lhd.data.new[[1]][[2]]
county.data <- county.data%>%
    select(outcome, year, county.code, value)%>%
    rename(location = county.code)
county.data <- as.data.frame(county.data)
    
    
#2:data summed to MSA per outcome
by.msa <- lhd.data.new[[1]][[2]]
by.msa <- by.msa%>%
        select(outcome, year, associated.msa.code, value)%>%
        rename(location = associated.msa.code)%>%
        group_by(outcome, year, location)%>%
        mutate(new.value = sum(value))%>%
        select(-value)%>%
        rename(value = new.value)
by.msa <- as.data.frame(by.msa)
    
  
#3: Sum to total.diagnoses (LA only)
    la.total <- lhd.data.new[[1]][[2]]
    la.total <- la.total%>%
        filter(associated.msa.name == "Los Angeles")%>%
        select(year, associated.msa.code, value)%>%
        rename(location = associated.msa.code)%>%
        group_by(year, location)%>%
        mutate(new.value = sum(value))%>%
        select(-value)%>%
        rename(value = new.value)%>%
        mutate(outcome = "total.syphilis.diagnoses")
    la.total <- as.data.frame(unique(la.total))
    
#============================================================================
    
#Combine all of the older and updated data into one list, then split
#by location for put statements to enter correct corresponding
#source info
    
#============================================================================
    
    lhd.df <- lhd.data.clean[[1]][[2]]
    
    all.data <- bind_rows(lhd.df, la.total, by.msa, county.data)
    
    all.by.location <- split(all.data, all.data$location)
    
    list2env(all.by.location, envir = .GlobalEnv)

#============================================================================

    #Put by Local Source Info
    
#============================================================================
    
 #Atlanta:
data.manager$put.long.form(
        data = C.12060,    
        ontology.name = 'cdc.sti',    
        source = 'lhd',    
        dimension.values = list(),    
        metadata = list(
        author = "Georgia Department of Public Health",
        year = "1998-2023",
        access.date= "07-01-26",
        url = "https://oasis.state.ga.us/",
        details = "Data for Atlanta MSA pulled manually from Goergia dashboard and summed by county"))

#Baltimore:
baltimore.and.counties <- rbind(C.12580, `24003`, `24005`, `24013`, `24025`, `24027`, `24035`, `24510`)
data.manager$put.long.form(
        data = baltimore.and.counties,    
        ontology.name = 'cdc.sti',    
        source = 'lhd',    
        dimension.values = list(),    
        metadata = list(
            author = "Maryland Department of Health Infectious Disease Prevention and Health Services Bureau",
            year = "2015-2024",
            access.date= "07-01-26",
            url = "https://public.tableau.com/app/profile/mdh.idphsb/viz/MarylandSTITrends2015-2024/Main",
            details = "Data manually pulled from health department websites and reports."))

#Baton Rouge + New Orleans:
nola.baton.rouge <- rbind(C.12940, C.35380)

data.manager$put.long.form(
    data = nola.baton.rouge,    
    ontology.name = 'cdc.sti',    
    source = 'lhd',    
    dimension.values = list(),    
    metadata = list(
        author = "Louisiana Department of Health",
        year = "2010-2022",
        access.date= "07-01-26",
        url = "https://ldh.la.gov/news/1935",
        details = "Data manually pulled from health department websites and reports."))

#Indianapolis:
data.manager$put.long.form(
    data = C.26900,    
    ontology.name = 'cdc.sti',    
    source = 'lhd',    
    dimension.values = list(),    
    metadata = list(
        author = "Indiana Department of Health",
        year = "2025",
        access.date= "07-01-26",
        url = "https://www.in.gov/health/hiv-std-viral-hepatitis/sexually-transmitted-disease-prevention-program/stds-dashboard/",
        details = "Data manually pulled from health department websites and reports."))

#Jacksonville + Miami + Tampa + Orlando:
florida.msas.counties <- rbind(C.27260, C.33100, C.36740, C.36740, C.45300, `12011`, `12086`, `12099`)

data.manager$put.long.form(
    data = florida.msas.counties,    
    ontology.name = 'cdc.sti',    
    source = 'lhd',    
    dimension.values = list(),    
    metadata = list(
        author = "Florida Department of Health Bureau of Communicable Diseases",
        year = "2006-2024",
        access.date= "07-01-26",
        url = "https://www.flhealthcharts.gov/ChartsDashboards/rdPage.aspx?rdReport=STD.Dataviewer&rdRequestForwarding=Form",
        details = "Data manually pulled from health department websites and reports."))

#Las Vegas:
data.manager$put.long.form(
    data = C.29820,    
    ontology.name = 'cdc.sti',    
    source = 'lhd',    
    dimension.values = list(),    
    metadata = list(
        author = "Nevada Division of Public and Behavioral Health",
        year = "2017-2021",
        access.date= "07-01-26",
        url = "https://nvose.org/programs/sexually-transmitted-disease-surveillance/std-publications/",
        details = "Data manually pulled from health department websites and reports."))

#Riverside + San Francisco + LA County + Orange County
california.msas.counties <- rbind(C.40140, C.41860, `06037`, `06059`)
data.manager$put.long.form(
    data = california.msas.counties,    
    ontology.name = 'cdc.sti',    
    source = 'lhd',    
    dimension.values = list(),    
    metadata = list(
        author = "California Department of Public Health",
        year = "2019-2024",
        access.date= "07-01-26",
        url = "https://www.cdph.ca.gov/Programs/CID/DCDC/Pages/STD-Data.aspx",
        details = "Data manually pulled from health department websites and reports."))

#Los Angeles
data.manager$put.long.form(
    data = C.31080,    
    ontology.name = 'cdc.sti',    
    source = 'lhd',    
    dimension.values = list(),    
    metadata = list(
        author = "Los Angeles County Department of Public Health Division of HIV and STD Program",
        year = "2016-2023",
        access.date= "07-01-26",
        url = "http://publichealth.lacounty.gov/dhsp/reports.htm",
        details = "Data manually pulled from health department websites and reports."))

#San Diego
data.manager$put.long.form(
    data = C.41740,    
    ontology.name = 'cdc.sti',    
    source = 'lhd',    
    dimension.values = list(),    
    metadata = list(
        author = "County of San Diego Health and Human Services Agency",
        year = "2016-2022",
        access.date= "07-01-26",
        url = "https://www.sandiegocounty.gov/content/sdc/hhsa/programs/phs/hiv_std_hepatitis_branch/reports_and_statistics.html",
        details = "Data manually pulled from health department websites and reports."))

#Phoenix MSA + Pima County + Maricopa County
arizona.data = rbind(C.38060, `04013`, `04021`)

data.manager$put.long.form(
    data = arizona.data,    
    ontology.name = 'cdc.sti',    
    source = 'lhd',    
    dimension.values = list(),    
    metadata = list(
        author = "Arizona Department of State Health Services",
        year = "2025",
        access.date= "07-01-26",
        url = "https://www.azdhs.gov/preparedness/epidemiology-disease-control/disease-integration-services/std-control/index.php#reports",
        details = "Data manually pulled from health department websites and reports."))

