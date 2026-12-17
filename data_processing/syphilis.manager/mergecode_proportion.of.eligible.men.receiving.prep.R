#This code is used to calculate the outcome 'Proportion.of.eligible.men.receiving.prep'
#It needs to happen within the 'syphilis.manager.merge' code since prep data (section 1) and adult.population
#(transferred from the surveillance manager) are only together in the merged manager.
#It must run AFTER new.aggregation.method.R, which creates the MSA level prep and prep.indications data.

#Prep indications are only used for 2017, so the 2017 proportion of men indicated is applied to every year:
# 1. P_ind_2017  = male prep.indications in 2017 / male adult.population in 2017
# 2. N_ind_t     = P_ind_2017 * male adult.population in year t    (this is the denominator outcome)
# 3. Prep_prop_t = male prep in year t / N_ind_t

#Geographies: county, state and national (source = cdc.prep); MSA (source = prep.cdc.aggregated.county)

# Register New Outcomes ---------------------------------------------------
syphilis.manager$register.outcome(
    'proportion.of.eligible.men.receiving.prep.denominator',
    metadata = create.outcome.metadata(
        scale = 'non.negative.number',
        display.name = 'Estimated Number of Men Eligible for PrEP',
        axis.name = 'Estimated Number of Men Eligible for PrEP',
        units = 'men',
        description = "Estimated Number of Men Eligible for PrEP (2017 proportion of men indicated applied to each year's male population)"))

syphilis.manager$register.outcome(
    'proportion.of.eligible.men.receiving.prep',
    metadata = create.outcome.metadata(
        scale = 'proportion',
        display.name = 'Proportion of Eligible Men Receiving PrEP',
        axis.name = 'Proportion of Eligible Men Receiving PrEP',
        units = '%',
        description = "Proportion of Eligible Men Receiving PrEP"),
    denominator.outcome = 'proportion.of.eligible.men.receiving.prep.denominator')

# Pull Male Data ----------------------------------------------------------
get.male.data <- function(outcome, source, ontology.name){
    as.data.frame.table(syphilis.manager$data[[outcome]]$estimate[[source]][[ontology.name]]$year__location__sex,
                        stringsAsFactors = F, responseName = "count")%>%
        filter(sex == 'male')%>%
        filter(!is.na(count))%>%
        select(year, location, count)
}

#census.population has the counties; census.aggregated.adult.population has the states and MSAs
#Zero populations are removed: the Connecticut counties are 0 from 2020 on because the census switched to planning regions
male.population <- bind_rows(
    get.male.data('adult.population', 'census.population', 'census.adults'),
    get.male.data('adult.population', 'census.aggregated.adult.population', 'census.adults'))%>%
    filter(count > 0)%>%
    rename(male.population = count)

#Connecticut and DC have no state level adult.population, so sum it from their counties (DC is the single county 11001).
#Connecticut uses its old counties through 2019 and its planning regions from 2020 on; only one set has data in any year.
missing.state.population <- male.population%>%
    mutate(state = case_when(grepl("^09[0-9]{3}$", location) ~ "CT",
                             location == "11001" ~ "DC"))%>%
    filter(!is.na(state))%>%
    group_by(year, location = state)%>%
    summarise(male.population = sum(male.population), .groups = "drop")%>%
    anti_join(male.population, by = c("year", "location")) #only used if the state isn't already there

male.population <- bind_rows(male.population, missing.state.population)

male.indications.2017 <- bind_rows(
    get.male.data('prep.indications', 'cdc.prep.indications', 'cdc'),
    get.male.data('prep.indications', 'prep.indications.aggregated.county', 'cdc'))%>%
    filter(year == "2017")%>%
    select(location, male.indications.2017 = count)

male.prep <- bind_rows(
    get.male.data('prep', 'cdc.prep', 'cdc')%>% mutate(source = 'cdc.prep'),
    get.male.data('prep', 'prep.cdc.aggregated.county', 'cdc')%>% mutate(source = 'prep.cdc.aggregated.county'))%>%
    rename(male.prep = count)

# Calculate ---------------------------------------------------------------
proportion.indicated.2017 <- male.population%>%
    filter(year == "2017")%>%
    inner_join(male.indications.2017, by = "location")%>%
    mutate(proportion.indicated = male.indications.2017/male.population)%>%
    select(location, proportion.indicated)

#The inner joins remove locations that are missing any one of the inputs
eligible.men.prep <- male.prep%>%
    inner_join(proportion.indicated.2017, by = "location")%>%
    inner_join(male.population, by = c("year", "location"))%>%
    mutate(eligible.men = proportion.indicated * male.population)%>%
    mutate(proportion.receiving.prep = male.prep/eligible.men)

#Removing Manhattan (New York County, 36061) for all years (Zoe, 12-17-26): the 2017 indications underestimate the eligible men there,
#so there are more men receiving prep than eligible in 2019-2022 and the 2017-2018 proportions are likely too high as well
eligible.men.prep <- eligible.men.prep%>% filter(location != "36061")

#Check: a proportion above 1 isn't possible, so remove any others rather than capping them (there are none as of 12-17-26)
above.one <- eligible.men.prep%>% filter(proportion.receiving.prep > 1)
if (nrow(above.one) > 0) {
    cat("Removing", nrow(above.one), "location-years with more men receiving prep than estimated to be eligible:\n")
    print(above.one%>% select(year, location, male.prep, eligible.men, proportion.receiving.prep))
}

eligible.men.prep <- eligible.men.prep%>%
    filter(proportion.receiving.prep <= 1)%>%
    mutate(details = "Calculated from CDC Atlas Plus male PrEP and 2017 male PrEP indications, and Census male adult population")

# National ----------------------------------------------------------------
#Atlas Plus doesn't give us national prep data, so the national value is summed from the states: total men receiving prep / total eligible men.
#Some states are suppressed (34 states have data in 2017, 46 in 2022, counting DC), so both sums only use the states with data in that year.
#Those states have 95-99% of the men with indications. This means the national denominator is slightly below the true US total.
national.men.prep <- eligible.men.prep%>%
    filter(location %in% c(state.abb, "DC"))%>%
    group_by(year, source)%>%
    summarise(male.prep = sum(male.prep),
              eligible.men = sum(eligible.men),
              .groups = "drop")%>%
    mutate(location = "US",
           proportion.receiving.prep = male.prep/eligible.men,
           details = "Summed from the states with data in each year. Calculated from CDC Atlas Plus male PrEP and 2017 male PrEP indications, and Census male adult population")

eligible.men.prep <- bind_rows(eligible.men.prep, national.men.prep)

# Put ---------------------------------------------------------------------
#Denominator goes first, then the proportion; each source (and the national data) is put separately
for (source.data in split(eligible.men.prep, list(eligible.men.prep$source, eligible.men.prep$details), drop = TRUE)) {

    denominator.put <- source.data%>%
        mutate(outcome = 'proportion.of.eligible.men.receiving.prep.denominator')%>%
        select(year, location, outcome, value = eligible.men)

    proportion.put <- source.data%>%
        mutate(outcome = 'proportion.of.eligible.men.receiving.prep')%>%
        select(year, location, outcome, value = proportion.receiving.prep)

    for (data in list(denominator.put, proportion.put)) {

        syphilis.manager$put.long.form(
            data = as.data.frame(data),
            ontology.name = 'cdc',
            source = unique(source.data$source),
            dimension.values = list(),
            metadata = list(
                author = "Centers for Disease Control and Prevention",
                year = "2000-2025",
                access.date= "3-19-26",
                url = "https://www.cdc.gov/nchhstp/about/atlasplus.html",
                details = unique(source.data$details)))
    }
}
