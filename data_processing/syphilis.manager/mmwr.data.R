#This code puts data pulled manually from older MMWR reports
#The purpose of this is to capture more data used to calculate
#The proportion of msm with ps.syphilis diagnoses

#The NY data is from an MMWR report but the Georgia data is from a journal.

#==================================================================
#Read in Data 
#==================================================================
DATA.DIR.MMWR <- file.path(
    Q_ROOT,
    "data_raw/syphilis.manager/mmwr"
)

mmwr.files <- Sys.glob(paste0(DATA.DIR.MMWR, "/*.xlsx"))

mmwr.data <- list()

for (file in mmwr.files) {
    
    file_name <- file_path_sans_ext(basename(file))
    sheets <- excel_sheets(file)
    
    for (sheet in sheets) {
        
        if (sheet == "details") next
        
        sheet_name <- paste(file_name, sheet, sep = "_")
        
        mmwr.data[[sheet_name]] <- list(
            filename = sheet_name,
            data = read_excel(file, sheet = sheet)
        )}}

#==================================================================
#Clean

#Splitting up by location so source info in put statement
#will correctly line with each MMWR 
#==================================================================

new.york.mmwr.data.clean = lapply(mmwr.data, function(file){
    
    data=file[["data"]]
    filename = file[["filename"]]
    
    data$year = as.character(data$year)
    data = subset(data, data$location == "NY")
    
    data= as.data.frame(data)
    
    list(filename, data)
})

georgia.mmwr.data.clean = lapply(mmwr.data, function(file){
    
    data=file[["data"]]
    filename = file[["filename"]]
    
    data$year = as.character(data$year)
    
    data = subset(data, data$location == "GA")
    
    data= as.data.frame(data)
    
    list(filename, data)
})


#==================================================================
#Put 
#==================================================================


new.york.mmwr.data.clean.put = lapply(new.york.mmwr.data.clean, `[[`, 2)

for (data in new.york.mmwr.data.clean.put) {
data.manager$put.long.form(
    data = data,
    ontology.name = 'mmwr',
    source = 'mmwr',
    metadata = list(
        author = "Centers for Disease Control and Prevention",
        year = "2002",
        access.date= "07-20-26",
        url = "https://www.cdc.gov/mmwr/preview/mmwrhtml/mm5138a1.htm",
        details = "	Data from MMWR. This data was pulled manually to provide additional datapoints used to calculate the proportion of MSM with ps syphilis diagnoses."))
}

georgia.mmwr.data.clean.put = lapply(georgia.mmwr.data.clean, `[[`, 2)

for (data in georgia.mmwr.data.clean.put) {
    data.manager$put.long.form(
        data = data,
        ontology.name = 'mmwr',
        source = 'mmwr',
        metadata = list(
            author = "Moore, Kathryn; Parker, Leonardo; Wells, Joy",
            year = "2016",
            access.date= "07-20-26",
            url = "https://digitalcommons.georgiasouthern.edu/jgpha/vol6/iss1/35",
            details = "This data was pulled manually to provide additional datapoints used to calculate the proportion of MSM with ps syphilis diagnoses."))
}

