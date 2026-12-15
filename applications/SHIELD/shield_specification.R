#CASHED FOLDER:
# https://livejohnshopkins-my.sharepoint.com/personal/tfojo1_jh_edu/_layouts/15/onedrive.aspx?e=5%3A940bf48ba6e0498495fea5596e3dc8e7&sharingv2=true&fromShare=true&at=9&CID=425e54af%2De78b%2D4d53%2D8df4%2D6abb10af6339&id=%2Fpersonal%2Ftfojo1%5Fjh%5Fedu%2FDocuments%2FJHEEM2&FolderCTID=0x012000E74D427C3A55BC45A1C18C850CDA2DB4&view=0
# Excel Sheet:
# https://livejohnshopkins-my.sharepoint.com/:x:/g/personal/zdansky1_jh_edu/EVrQ-OpGqlVIpBi_KE0P6v4B2rTpIvYcyUtLz9e1NH_oig?e=kd8bjH&wdLOR=c06087FCD-0041-804E-BB9F-F582185054BC
# Website
# https://jheem.shinyapps.io/EndingHIV/

cat('*** Running shield_specification.R ***\n')

## SHIELD.DIR is normally set by the entry point, which resolves it from its
## own file path. Fall back to the old repo-root-relative literal so callers
## that have not been converted yet keep working unchanged.
if (!exists("SHIELD.DIR")) {
    if (!exists("JHEEM.ANALYSES.PATH")) JHEEM.ANALYSES.PATH <- "../jheem_analyses"
    SHIELD.DIR <- file.path(JHEEM.ANALYSES.PATH, "applications/SHIELD")
}
source(file.path(SHIELD.DIR, "shield_source_code.R"))



# Caching required objects: 
# HIV testing priors from BRFSS
# source("applications/SHIELD/inputs/input_cache_hiv_testing_prior_brfss.R")
# PRENATAL care coverage estimates from Wonder 
# source("applications/SHIELD/inputs/input_cache_prenatal_prior_from_wonder.R")

shield.solver= create.solver.metadata(rtol = 0.001, atol=0.03) #rtol,atol
##--------------------------------------------------------------------------------------------------------------#
#*** INITIAL SET-UP *** ----
SHIELD.SPECIFICATION = create.jheem.specification(version = 'shield',
                                                  default.solver.metadata = shield.solver,
                                                  iteration=1,
                                                  description = 'The initial SHIELD version, set up to model national epidemic',
                                                  start.year = DEFAULT.START.YEAR,
                                                  age.endpoints=c(0,15,20,25,30,35,40,45,50,55,65,Inf), #11 agegroups, similar to atlas [0-15][16-20];
                                                  compartments.for.infected.only = list(
                                                      continuum = c('undiagnosed', 'diagnosed.untreated'),
                                                      stage = c('primary','secondary', 'early.latent','late.latent','tertiary','cns')                                                 
                                                  ),
                                                  
                                                  compartments.for.uninfected.only = list(
                                                      profile=c('susceptible','diagnosed.treated')),
                                                  
                                                  compartments.for.infected.and.uninfected = list(
                                                      location = 'location',
                                                      age = 'all.ages',
                                                      race=c('black','hispanic','other'),
                                                      sex= c('heterosexual_male', 'msm', 'female')
                                                  ),
                                                  compartment.value.aliases = list(
                                                      #try using aliases so that if we change the specification up here, the rest of the code doesnt break
                                                      # helps to define specifications for groups of compartments later on
                                                      ps.stages=c('primary','secondary'),
                                                      early.stages=c('primary','secondary','early.latent'),
                                                      late.stages=c('late.latent','tertiary','cns'),
                                                      location=function(location){location}
                                                  )                                                  
                                                  
)


#*** INITIAL POPULATION *** ----
# Specify the initial compartment sizes  
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'n.initial.population',
                        value = 0)
# Read data on proportion of males that are MSM in year 2010
register.model.element(SHIELD.SPECIFICATION,
                       name = 'prp.msm.of.male',
                       scale = 'proportion',
                       get.functional.form.function = get.proportion.msm.of.male.by.race.functional.form,
                       functional.form.from.time=2010,
                       functional.form.to.time=2010)
# step2: uses an element with functional form to get required values
register.model.element(SHIELD.SPECIFICATION,
                       name = 'n.initial.female.population',
                       get.value.function = get.n.initial.female.population,
                       scale = 'non.negative.number')
register.model.element(SHIELD.SPECIFICATION,
                       name = 'n.initial.male.population',
                       get.value.function = get.n.initial.male.population,
                       scale = 'non.negative.number')
# step3: assigns values to specific population subgroups where the values are read from an upcoming element below
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'n.initial.population',
                               applies.to = list(sex='female'),
                               value = 'n.initial.female.population')
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'n.initial.population',
                               applies.to = list(sex='msm'),
                               value = expression(n.initial.male.population * prp.msm.of.male))
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'n.initial.population',
                               applies.to = list(sex='heterosexual_male'),
                               value = expression(n.initial.male.population * (1-prp.msm.of.male)))
#-----------------------------#
##---- Infected ---- 
#-----------------------------#
# Because the true size of infected compartments are unknown, we approximate them based on number of new diagnosis
# (and will add multipliers to tune the true compartment sizes in the model). 
# First, we need to estimate the number of diagnoses in year 1970, as a proportion of the model population = "n diag / model population size"
# Since diagnoses data is unavailable in 1970, we need to use another (later year) to approximate 1970
# We will use the first year that data is reported in each city
# Population Proportion = #diagnoses in stage X (count in 1993) / model population size (2010 census)
# so diag.rate.1970 x model population = the 1993 count of diagnoses (see get_diag_seed_rate_1970)

# We assume all infected cases are undiagnosed/untreated

# Stage specific diagnosed rate :proportion of Population diagnosed with syphilis in each stage (denom: total model population) in 1970
register.model.element(SHIELD.SPECIFICATION,
                       name = 'primary.diag.rate.1970',
                       scale = 'non.negative.number',
                       get.value.function = get_primary_diag_seed_rate_1970)
register.model.element(SHIELD.SPECIFICATION,
                       name = 'secondary.diag.rate.1970',
                       scale = 'non.negative.number',
                       get.value.function = get_secondary_diag_seed_rate_1970)

register.model.element(SHIELD.SPECIFICATION,
                       name = 'el.diag.rate.1970',
                       scale = 'non.negative.number',
                       get.value.function = get_el_diag_seed_rate_1970)
register.model.element(SHIELD.SPECIFICATION,
                       name = 'lu.diag.rate.1970',
                       scale = 'non.negative.number',
                       get.value.function = get_lu_diag_seed_rate_1970)

# Calibration multipliers
register.model.element(SHIELD.SPECIFICATION,
                       name = 'prp.infections.among.msm.1970', 
                       scale = 'proportion',
                       value = 1)
register.model.element(SHIELD.SPECIFICATION,
                       name = 'ratio.of.undiagnosed.to.diagnosed.1970', 
                       scale = 'ratio',
                       value = 1)

### **** Splitting the seed between sex groups *****
# prp.infections.among.msm.1970: prop of all infections that are msm [0-1]
# ratio.of.undiagnosed.to.diagnosed.1970: #undiagnosed infected cases/#new diagnosis: the only model undiagnosed infections that can transmit the disease, and exclude those who live with a diagnosis and are treated
# The 1970 seed is built in 3 steps:
# 1. total infected = 1993 diagnosis count x ratio.of.undiagnosed.to.diagnosed.1970 (= diag.rate.1970 x ratio x TOTAL model population)
# 2. split the total between sex groups: MSM get prp.infections.among.msm.1970, women and heterosexual men split the rest equally
# 3. divide each group's share by that group's share of the total population, to get the prevalence WITHIN the group
#    (without step 3, the rate for the whole population was applied to each group's own size, so MSM got very few seeds)
# Only ages 15+ are seeded (ages 0-14 have almost no sexual transmission)

# share of the total population that is in each sex group and aged 15+ in 1970 in a given location (in reality, this is based on 2010 census)
register.model.element(SHIELD.SPECIFICATION,
                       name = 'pop.share.female.1970',
                       scale = 'proportion',
                       get.value.function = get_pop_share_female_1970)
register.model.element(SHIELD.SPECIFICATION,
                       name = 'pop.share.het.male.1970',
                       scale = 'proportion',
                       get.value.function = get_pop_share_het_male_1970)
register.model.element(SHIELD.SPECIFICATION,
                       name = 'pop.share.msm.1970',
                       scale = 'proportion',
                       get.value.function = get_pop_share_msm_1970)

# seed.multiplier = (group's share of infections) / (group's share of the population); 0 for ages 0-14
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'seed.multiplier',
                        value = 0)
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'seed.multiplier',
                               applies.to = list(sex='msm', age=ADULT.AGES),
                               value = expression(prp.infections.among.msm.1970 / pop.share.msm.1970))
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'seed.multiplier',
                               applies.to = list(sex='female', age=ADULT.AGES),
                               value = expression((1-prp.infections.among.msm.1970) * 0.5 / pop.share.female.1970))
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'seed.multiplier',
                               applies.to = list(sex='heterosexual_male', age=ADULT.AGES),
                               value = expression((1-prp.infections.among.msm.1970) * 0.5 / pop.share.het.male.1970))

### **** Populating the infected stages *****
# prevalence within each group = diagnosis rate x ratio.of.undiagnosed.to.diagnosed.1970 x seed.multiplier
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'prop.initial.population.infected',
                        value = 0)
# Primary
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name='prop.initial.population.infected',
                               applies.to=list(continuum='undiagnosed', stage='primary'),
                               value=expression(primary.diag.rate.1970 * ratio.of.undiagnosed.to.diagnosed.1970 * seed.multiplier))
# Secondary
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name='prop.initial.population.infected',
                               applies.to=list(continuum='undiagnosed', stage='secondary'),
                               value=expression(secondary.diag.rate.1970 * ratio.of.undiagnosed.to.diagnosed.1970 * seed.multiplier))
# Early latent
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name='prop.initial.population.infected',
                               applies.to=list(continuum='undiagnosed', stage='early.latent'),
                               value=expression(el.diag.rate.1970 * ratio.of.undiagnosed.to.diagnosed.1970 * seed.multiplier))
# Late Latent / Unknown
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name='prop.initial.population.infected',
                               applies.to=list(continuum='undiagnosed', stage='late.latent'),
                               value=expression(lu.diag.rate.1970 * ratio.of.undiagnosed.to.diagnosed.1970 * seed.multiplier))

### **** Register the infected population *****
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'n.initial.population.infected',
                        value = expression(n.initial.population *
                                               prop.initial.population.infected))

register.initial.population(SHIELD.SPECIFICATION,
                            group = 'infected',
                            value = 'n.initial.population.infected')

#-----------------------------#
## Uninfected ---- 
#-----------------------------#
# we need to calculate the size of infected population without the infected dimensions (stage, continuum) that exist in n.initial.population.infected
# uses the same seed.multiplier as the infected stages above, so infected + uninfected = n.initial.population
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'n.initial.population.infected.all.stages',
                        value = expression(
                            (primary.diag.rate.1970 + secondary.diag.rate.1970 + el.diag.rate.1970+ lu.diag.rate.1970 )*
                                ratio.of.undiagnosed.to.diagnosed.1970 *
                                seed.multiplier *
                                n.initial.population))

## **** Register Uninfected Population ****
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'n.initial.population.uninfected',
                        value = 0)
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'n.initial.population.uninfected',
                               value = expression(n.initial.population - n.initial.population.infected.all.stages),
                               applies.to = list(profile='susceptible')
)
register.initial.population(SHIELD.SPECIFICATION,
                            group = 'uninfected',
                            value = 'n.initial.population.uninfected')



##---- Fix Strata Sizes----
#Set Whether to Fix Strata Sizes During a Time Period # a simplifying assumption to avoid modeling population demographic dynamics before year X
# 2007 earliest year for complete census data. we fix strata to 2010
# group = one location x age x race x sex combination (this is what stays fixed)
# compartments = the 14 boxes inside each group:
#   uninfected (2): profile = susceptible, diagnosed.treated
#   infected (12):  continuum (undiagnosed, diagnosed.untreated) x stage (primary, secondary, early.latent, late.latent, tertiary, cns)
# How it works (1970 to 2010):
# 1. the model runs all processes as usual (births, deaths, aging, migration, infection, diagnosis, treatment)
# 2. for each group, it adds up the net change across its 14 compartments
# 3. it removes that net change, split across the 14 compartments by their current size
# 4. so each group's size stays at its 2010 census value, and the total population stays fixed too
# 5. but compartment sizes inside each group can still change (e.g., more people move from susceptible to primary)
# After 2010, group sizes can change too
register.fixed.model.strata(SHIELD.SPECIFICATION,
                            applies.after.time = -Inf,
                            applies.before.time = DEFAULT.FIX.STRATA.YEAR,
                            fix.strata = T,
                            dimensions.to.fix = c('location','age','race','sex')
)

#*** BIRTHS *** ----
# we model births based on women's fertility rates
register.model.element(SHIELD.SPECIFICATION,
                       name = 'fertility.rate',
                       get.functional.form.function = get.fertility.rate.functional.form,
                       functional.form.from.time = DEFAULT.FERTILITY.START.YEARS,   #2005: the projections remain fix at this year's value for years before. 
                       scale = 'rate')

##---- Birth Proportions ----
# to determine where newborns should go
# currently set as a fix ratio
register.model.element(SHIELD.SPECIFICATION,
                       name = 'prp.births.male',
                       scale = 'proportion',
                       value = SHIELD_BASE_PARAMETER_VALUES['ratio.birth.male.to.female'] / (1+SHIELD_BASE_PARAMETER_VALUES['ratio.birth.male.to.female']))
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'birth.proportions',
                        value =0)
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               applies.to = list(sex.to='msm'),
                               name = 'birth.proportions',
                               value = expression( prp.births.male*prp.msm.of.male ))
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               applies.to = list(sex.to='heterosexual_male'),
                               name = 'birth.proportions',
                               value = expression( prp.births.male*(1-prp.msm.of.male)  ))
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               applies.to = list(sex.to='female'),
                               name = 'birth.proportions',
                               value = expression( 1-prp.births.male ))
##---- Natality ----
register.natality(specification = SHIELD.SPECIFICATION,
                  parent.groups = c('infected', 'uninfected'),
                  applies.to = list(sex='female',age=FERTILE.AGES), #only women 15-44 give birth
                  child.groups = 'uninfected',
                  fertility.rate.value = 'fertility.rate',
                  birth.proportions.value = 'birth.proportions', # when they are born, where do they go? (e.g., what age, what race, what sex will they have)
                  parent.child.concordant.dimensions = c('race'),# the race of the cild will be the same
                  all.births.into.compartments = list(profile='susceptible',age= 1),
                  tag = 'births')

#*** MORTALITY *** ----
##---- General Mortality ----
register.model.element(SHIELD.SPECIFICATION,
                       name = 'rate.general.mortality',
                       get.functional.form.function = get.general.mortality.rates.functional.form,
                       scale = 'rate')
register.mortality(SHIELD.SPECIFICATION,
                   tag = 'general.mortality',
                   groups = c('infected','uninfected'),
                   mortality.rate.value = 'rate.general.mortality')
# ##---- Syphilis Mortality ----
# register.model.element.values(SHIELD.SPECIFICATION,
#                               'rate.syphilis.mortality.primary'=SHIELD_BASE_PARAMETER_VALUES['rate.syphilis.mortality.primary'],
#                               'rate.syphilis.mortality.secondary'=SHIELD_BASE_PARAMETER_VALUES['rate.syphilis.mortality.secondary'],
#                               'rate.syphilis.mortality.early.latent'=SHIELD_BASE_PARAMETER_VALUES['rate.syphilis.mortality.early.latent'],
#                               'rate.syphilis.mortality.late.latent'=SHIELD_BASE_PARAMETER_VALUES['rate.syphilis.mortality.late.latent'],
#                               'rate.syphilis.mortality.tertiary'=SHIELD_BASE_PARAMETER_VALUES['rate.syphilis.mortality.tertiary'],
#                               'rate.syphilis.mortality.cns'=SHIELD_BASE_PARAMETER_VALUES['rate.syphilis.mortality.cns'],
#                               scale = 'rate')
# register.model.quantity(SHIELD.SPECIFICATION,
#                         name = 'rate.syphilis.mortality',
#                         scale = 'rate',
#                         value = 0)
# register.model.quantity.subset(SHIELD.SPECIFICATION,
#                                applies.to = list(stage='primary'),  
#                                name = 'rate.syphilis.mortality',
#                                value = 'rate.syphilis.mortality.primary')
# register.model.quantity.subset(SHIELD.SPECIFICATION,
#                                applies.to = list(stage='secondary'),
#                                name = 'rate.syphilis.mortality',
#                                value = 'rate.syphilis.mortality.secondary')
# register.model.quantity.subset(SHIELD.SPECIFICATION,
#                                applies.to = list(stage='early.latent'),
#                                name = 'rate.syphilis.mortality',
#                                value = 'rate.syphilis.mortality.early.latent')
# register.model.quantity.subset(SHIELD.SPECIFICATION,
#                                applies.to = list(stage='late.latent'),
#                                name = 'rate.syphilis.mortality',
#                                value = 'rate.syphilis.mortality.late.latent')
# register.model.quantity.subset(SHIELD.SPECIFICATION,
#                                applies.to = list(stage='tertiary'),
#                                name = 'rate.syphilis.mortality',
#                                value = 'rate.syphilis.mortality.tertiary')
# register.model.quantity.subset(SHIELD.SPECIFICATION,
#                                applies.to = list(stage='cns'),
#                                name = 'rate.syphilis.mortality',
#                                value = 'rate.syphilis.mortality.cns')
# # register mortality:
# register.mortality(SHIELD.SPECIFICATION,
#                    tag = 'syphilis.mortality',
#                    groups = c('infected'), 
#                    mortality.rate.value = 'rate.syphilis.mortality')



#*** AGING *** ----
register.model.element(SHIELD.SPECIFICATION,
                       name = 'rate.general.aging',
                       scale = 'rate',
                       get.functional.form.function = get.empiric.aging.rates,
                       functional.form.from.time = DEFAULT.AGING.START.YEAR)  #2005: the projections remain fix at this year's value for years before. 

register.aging(SHIELD.SPECIFICATION,
               groups = c('uninfected','infected'),
               aging.rate.value = 'rate.general.aging')

#*** MIGRATION *** ----
# immigration/emigration doesn't depend on disease state. It is used to fit the population size but doesn't change the prevalence of the disease
# The MSA priors comes from census reports - This data more represent movements between MSA and not the immigration from other countries
# total immigration/population: prior is some fraction of this distributed equally by age and race
# the mechanism to model migrations in JHEEM is births- we need to decide which compartments newborn go to-null.proportion is used to describe the proportion of births that are concordant with the parent
##---- Immigration ----
register.model.element(SHIELD.SPECIFICATION,
                       name = 'rate.immigration',
                       get.functional.form.function = get.immigration.rates.functional.form,
                       functional.form.from.time = DEFAULT.MIGRATION.START.YEAR,  #2005: the projections remain fix at this year's value for years before. 
                       scale = 'rate')
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'null.proportions', 
                        value = 1)
register.natality(specification = SHIELD.SPECIFICATION,
                  parent.groups = 'uninfected',
                  child.groups = 'uninfected',
                  fertility.rate.value = 'rate.immigration',
                  birth.proportions.value = 'null.proportions', # because we're actually fixing all the strata below 
                  parent.child.concordant.dimensions = c('age','race','sex','profile'), 
                  all.births.into.compartments = list(), 
                  tag = "immigration")
# We use the natality mechanism to model immigration, but shouldnt count them in births
register.natality(specification = SHIELD.SPECIFICATION,
                  parent.groups = 'infected',
                  child.groups = 'infected',
                  fertility.rate.value = 'rate.immigration',
                  birth.proportions.value = 'null.proportions', # because we're actually fixing all the strata below 
                  parent.child.concordant.dimensions = c('age','race','sex','continuum','stage'),
                  all.births.into.compartments = list(),
                  tag = "immigration")

##---- Emigration ----
register.model.element(SHIELD.SPECIFICATION,
                       name = 'rate.emigration',
                       get.functional.form.function = get.emigration.rates.functional.form,
                       functional.form.from.time = DEFAULT.MIGRATION.START.YEAR, #2005: the projections remain fix at this year's value for years before. 
                       scale = 'rate')
# We use the mortality mechanism to model emigrations, but shouldnt count them in deaths
register.mortality(SHIELD.SPECIFICATION,
                   mortality.rate.value = "rate.emigration",
                   groups = c("uninfected","infected"), 
                   tag = "emigration")

#*** TRANSMISSION *** ----
# Transmission has 4 elements: 1.susceptibility, 2.transmissibility, 3.contact, 4.new infection proportion (where does new infection go to? e.g., infected PrEP, infected not on PrEP)
# e.g., model a flat transmission rate that applies to all groups
#each parameter requires a prior distribution
# 1- those that will be calibrated (calibrating dist)
# 2- those that wont be calibrated: e.g., jitters in the future (sampling dist)
register.transmission(SHIELD.SPECIFICATION,
                      contact.value = 'sexual.contact',
                      susceptibility.value = 'sexual.susceptibility',
                      transmissibility.value = 'sexual.transmissibility',
                      new.infection.proportions.value = 'new.infection.proportions',
                      tag = 'sexual.transmission',
                      new.infections.applies.to = list(continuum='undiagnosed',stage='primary'))
##---- Sexual Contact ----
register.model.element(SHIELD.SPECIFICATION,
                       name='global.transmission.rate.msm',
                       scale = 'rate',
                       value = 1 ) #tuned in calib_parameters
register.model.element(SHIELD.SPECIFICATION,
                       name='global.transmission.rate.het',
                       scale = 'rate',
                       value = 1 ) #tuned in calib_parameters

# rate of contact between infected and uninfected
register.model.quantity(SHIELD.SPECIFICATION,
                               name = 'sexual.contact',
                               value = expression(rate.sexual.transmission *
                                                      sexual.contact.matrix)
)
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'sexual.contact.matrix',
                        value = expression(sexual.contact.by.age*
                                               sexual.contact.by.sex*
                                               sexual.contact.by.race ))

##---- Sexual Contact: Transmission Rates ----
# probability of transmission through sexual act, it depends on the recipient, person getting infected
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'rate.sexual.transmission',
                        value = 0)
# "rate.sexual.transmission" has 4 dimensions: sex.from, sex.to, age.to, race.to (last two are built into "transmission.rate.msm" etc. through multiplication steps)
# msm-het_male is men to men behavior
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'rate.sexual.transmission',
                               applies.to = list(sex.from=c('heterosexual_male','msm'),
                                                 sex.to=c('heterosexual_male','msm')),
                               value = expression(global.transmission.rate.msm* transmission.rate.msm) 
                               )

# anys ex between men and women is considered heterosexual:                               
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'rate.sexual.transmission',
                               applies.to = list(sex.from=c('heterosexual_male','msm'),
                                                 sex.to=c('female')),
                               value = expression(global.transmission.rate.het* transmission.rate.heterosexual))
                               
register.model.quantity.subset(SHIELD.SPECIFICATION, #right now it's assuming that female to male is the same as male to female
                               name = 'rate.sexual.transmission',
                               applies.to = list(sex.from=c('female'),
                                                 sex.to=c('heterosexual_male','msm')),
                               value =expression(global.transmission.rate.het *transmission.rate.heterosexual))


#spline models can project negative values - we should truncate to 0
# use the log scale: exponentiate the values # log scale for the knots,
# we define this as a spline with 2 knots, but we have no prior about their values. they will change in calibration
# Future Expnasions: msm.trate.by.race #add more alphas #if we assume the multiplier by black vs other remain the same over time we only need 2
register.model.element(SHIELD.SPECIFICATION,
                       name = 'transmission.rate.msm',
                       scale='rate',
                       functional.form.from.time = 1970, 
                       functional.form = create.natural.spline.functional.form(
                           knot.times =c("1970"=1970, "1990"=1990, "1995"=1995, "2000"=2000, "2010"=2010,"2022"=2022), # Try 2018 instead to give future change mult more data?
                           knot.values =list("1970"=0, "1990"=0, "1995"=0, "2000"=0, "2010"=0,"2022"=0),
                           knots.are.on.transformed.scale = T, #knots on the log scale (value is exp(0))
                           knot.link = 'log',
                           link='identity', #linear projections between the knots     
                           #
                           after.time = 2034, #because the last knot in 2022 is 12 years apart from 2010. This projects a similar 12 year period for the after modifier
                           after.modifier = 0.5, # 2030 = 2020 + delta(2020 vs 2010) * after.modifier IF delta is positive. This gets overwritten by the ~N(0.75, 0.25) fut change multiplier
                           overwrite.modifiers.with.alphas = T, # we sampled after modifier in calibration and he should write over the default value here (not added to it
                           modifiers.apply.to.change = T, # means it multiplies the delta
                           #
                           after.modifier.increasing.change.link = 'identity', #if the delta is >1 (values increasing), we let the changes to grow linearly over time without rescaling them
                           after.modifier.decreasing.change.link = 'log', # if delta is <1 (values decreasing), we risk hiting zero fast, so we model these reductions in the log-scale which will 
                           #slow down the reductions when we transform the value back (assomptotic reductions)
                           # log(2030) = log(2020) + log(delta(2020 vs 2010)) * after.modifier IF delta is negative
                           
                           min=0 #even after using log for knots, value can be negative so we need to truncate
                       )
) 

# log(T2030)= log(T2020) + delta( log(T2020)/log(T2010)) *after_mod


#if we wanted to use a natural spline without log transformation:
# knot.values = list(time0=1,time1=1,time2=1) , knots.are.on.transformed.scale = F, #on the identity scale
#use a log(y) transformation, so that all returned values are positive
# this will also help with data that is skewed to right (long right tail)

register.model.element(SHIELD.SPECIFICATION,
                       name = 'transmission.rate.heterosexual',
                       functional.form.from.time = 1970, 
                       scale='rate',
                       functional.form = create.natural.spline.functional.form(knot.times =c("1970"=1970,"1990"=1990, "1995"=1995, "2000"=2000, "2010"=2010,"2022"=2022),
                                                                               knot.values =list("1970"=0, "1990"=0, "1995"=0, "2000"=0, "2010"=0,"2022"=0),
                                                                               knots.are.on.transformed.scale = T, #knots on the log scale (value is exp(0))
                                                                               min=0,
                                                                               knot.link = 'log',
                                                                               link='identity',
                                                                               after.time = 2034, #because the last knot in 2022 is 12 years apart from 2010. This projects a similar 12 year period for the after modifier
                                                                               after.modifier = 0.5,
                                                                               overwrite.modifiers.with.alphas = T, # we sampled after modifier in calibration and he should write over the default value here (not added to it)
                                                                               modifiers.apply.to.change = T,
                                                                               after.modifier.increasing.change.link = 'identity',
                                                                               after.modifier.decreasing.change.link = 'log'
                                                                              )
)

##---- Sexual Contact: By AGE ----
# builds an empty sexual contact matrix and applies it to each group based on who they have sexual contact with
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'sexual.contact.by.age',
                        value = 0)
# sexual contact by age for females who have sex with male partners
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'sexual.contact.by.age',
                               applies.to = list(sex.to='female',
                                                 sex.from=c('heterosexual_male','msm')),
                               value = get.female.sexual.age.contact.proportions)

# sexual contact by age for males who have sex with male partners
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'sexual.contact.by.age',
                               applies.to = list(sex.to=c('heterosexual_male','msm'),
                                                 sex.from=c('heterosexual_male','msm')),
                               value = get.msm.sexual.age.contact.proportions)
#
# x=get.msm.sexual.age.contact.proportions(specification.metadata = get.specification.metadata('shield',location = 'C.12580'),
#                                        single.year.msm.age.counts = get.msm.single.year.age.counts(location = 'C.12580',specification.metadata = get.specification.metadata('shield',location = 'C.12580'),population.years = 2007),
#                                        single.year.age.sexual.availability = get.sexual.availability(),age.mixing.sd.mult = 1)
# sexual contact by age for males who have sex with female partners
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'sexual.contact.by.age',
                               applies.to = list(sex.to=c('heterosexual_male','msm'),
                                                 sex.from='female'),
                               value = get.heterosexual_male.sexual.age.contact.proportions) # this is using a function to calculate the value of a quantity (subset) at run-time

# from males...to females...
# from (HIV+) to susceptible
# age.from, sex.from, age.to, sex.to
#
# sex.from female. age 19 HIV+
# sex.to hetrosexual male age.to 19
# for each person at risk of HIV infecyon, what proportion of contact sar form diff groups
#> females, msms, het males
#> for female: get.heterosexual_male.sexual.age.contact.proportions
#> msm, males: get.msm.sexual.age.contact.proportions
#what's the number of new trans in each startutm: number of new transmision to each statum * size
# the proportion of partners in this stratum * prev of HIV in this stratum
#all of the components going into a a function for a quantity have to be quantities
# we need this as an input to the get.....sexual.age.contact.proportions functions above
register.model.element(SHIELD.SPECIFICATION,
                       name = 'age.mixing.sd.mult',
                       value = 1,
                       scale='ratio')

# pulls single year age counts for females based on population proportion
register.model.element(SHIELD.SPECIFICATION,
                       name = 'single.year.female.age.counts',
                       get.value.function = get.female.single.year.age.counts,
                       dimension.values = list(age=CENSUS.AGES),
                       resolve.dimension.values.against.model = F,
                       scale='non.negative.number')
register.model.element(SHIELD.SPECIFICATION,
                       name = 'single.year.msm.age.counts',
                       get.value.function = get.msm.single.year.age.counts,
                       dimension.values = list(age=CENSUS.AGES),
                       resolve.dimension.values.against.model = F,
                       scale='non.negative.number')
register.model.element(SHIELD.SPECIFICATION,
                       name = 'single.year.heterosexual_male.age.counts',
                       get.value.function = get.heterosexual_male.single.year.age.counts,
                       dimension.values = list(age=CENSUS.AGES),
                       resolve.dimension.values.against.model = F,
                       scale='non.negative.number')

# pulls proportion of population of people in each age bucket that are sexually available
register.model.element(SHIELD.SPECIFICATION,
                       name = 'single.year.age.sexual.availability',
                       value = get.sexual.availability(),
                       dimension.values = list(age=CENSUS.AGES),
                       resolve.dimension.values.against.model = F,
                       scale='non.negative.number')

##---- Sexual Contact: By SEX ----
# Set up elements
# prp of MSM who are MSMW (have sex with both men and women)
register.model.element(SHIELD.SPECIFICATION,
                       name = 'oe.female.pairings.with.msm',
                       value = 0,#<calibrated parameter>
                       scale = 'ratio')

#prop of Het_male's sexual contacts that are with other men
register.model.element(SHIELD.SPECIFICATION,
                       name = 'fraction.heterosexual_male.pairings.with.male',
                       value = 0,#<calibrated parameter>
                       scale = 'ratio')

#prop of msm's sexual contacts that are with women
register.model.element(SHIELD.SPECIFICATION,
                       name = 'fraction.msm.pairings.with.female',
                       value = 0,#<calibrated parameter>
                       scale = 'ratio')
###
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'fraction.male.male.that.are.with.msm',
                        value = expression(prp.msm.of.male /
                                               (prp.msm.of.male +
                                                    (1-prp.msm.of.male) * fraction.heterosexual_male.pairings.with.male))
)
###
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'sexual.contact.by.sex',
                        value = 0)
# To female from HET_male or MSM
# denom: # of total sexual contacts for females with het_male and msm: (#het_male)+(#MSMW) =(1-prp.msm.of.male +prp.msm.of.male * oe.female.pairings.with.msm)
# To female from het
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'sexual.contact.by.sex',
                               applies.to=list(sex.from='heterosexual_male',
                                               sex.to='female'),
                               value = expression((1-prp.msm.of.male)/
                                                      (1-prp.msm.of.male +
                                                           prp.msm.of.male * oe.female.pairings.with.msm))
)
# To female from msm
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'sexual.contact.by.sex',
                               applies.to=list(sex.from='msm',
                                               sex.to='female'),
                               value = expression(prp.msm.of.male * oe.female.pairings.with.msm/
                                                      (1-prp.msm.of.male +
                                                           prp.msm.of.male * oe.female.pairings.with.msm))
)
# To MSM from female, msm, het male
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'sexual.contact.by.sex',
                               applies.to=list(sex.from='female',
                                               sex.to='msm'),
                               value = 'fraction.msm.pairings.with.female')
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'sexual.contact.by.sex',
                               applies.to=list(sex.from='msm',
                                               sex.to='msm'),
                               value = expression((1-fraction.msm.pairings.with.female) *
                                                      fraction.male.male.that.are.with.msm))
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'sexual.contact.by.sex',
                               applies.to=list(sex.from='heterosexual_male',
                                               sex.to='msm'),
                               value = expression((1-fraction.msm.pairings.with.female) *
                                                      (1-fraction.male.male.that.are.with.msm))
)
# To heterosexual male from female and msm and other het male
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'sexual.contact.by.sex',
                               applies.to=list(sex.from='female',
                                               sex.to='heterosexual_male'),
                               value = expression((1-fraction.heterosexual_male.pairings.with.male))
)
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'sexual.contact.by.sex',
                               applies.to=list(sex.from='msm',
                                               sex.to='heterosexual_male'),
                               value = expression(fraction.heterosexual_male.pairings.with.male *
                                                      fraction.male.male.that.are.with.msm)
)
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'sexual.contact.by.sex',
                               applies.to=list(sex.from='heterosexual_male',
                                               sex.to='heterosexual_male'),
                               value = expression(fraction.heterosexual_male.pairings.with.male *
                                                      (1-fraction.male.male.that.are.with.msm))
)

# Susceptibility of uninfected persons
##---- Sexual Contact: By RACE ----
# oes for racial mixing with the same sex are estiamted from 4 studies. we assume equally likely mixing with other groups
baseline.sexual.oes = array(c(PAIRING.INPUT.MANAGER$oe.sexual.byrace.bb,1,1,
                              1,PAIRING.INPUT.MANAGER$oe.sexual.byrace.hh,1,
                              1,1,PAIRING.INPUT.MANAGER$oe.sexual.byrace.oo),
                            dim = c(race.to=3, race.from=3),
                            dimnames = list(race.to=c('black','hispanic','other'),
                                            race.from=c('black','hispanic','other')))

register.model.element(
    SHIELD.SPECIFICATION,
    name = 'base.race.sexual.oes',
    scale = 'ratio',
    get.functional.form.function = get.geographically.aggregated.race.oes,
    within.county.race.oes = baseline.sexual.oes,
    dimension.values = list(
        race.to   = c('black','hispanic','other'),
        race.from = c('black','hispanic','other')
    )
)

register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'sexual.contact.by.race',
                        value = sexual.oes.to.contact.proportions)


register.model.element(SHIELD.SPECIFICATION,
                       name = 'black.black.sexual.multi',
                       scale = 'ratio',
                       value = 1
)

register.model.element(SHIELD.SPECIFICATION,
                       name = 'hispanic.hispanic.sexual.multi',
                       scale = 'ratio',
                       value = 1)

register.model.element(SHIELD.SPECIFICATION,
                       name = 'other.other.sexual.multi',
                       scale = 'ratio',
                       value = 1)

register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'race.sexual.oes',
                        value = "base.race.sexual.oes")

register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'race.sexual.oes',
                               value = 'black.black.sexual.multi',
                               applies.to = list(race.to = "black", race.from = "black"),
                               apply.function = "multiply")

register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'race.sexual.oes',
                               value = 'hispanic.hispanic.sexual.multi',
                               applies.to = list(race.to = "hispanic", race.from = "hispanic"),
                               apply.function = "multiply")

register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'race.sexual.oes',
                               value = 'other.other.sexual.multi',
                               applies.to = list(race.to = "other", race.from = "other"),
                               apply.function = "multiply")

# The race sub-values
register.model.element(SHIELD.SPECIFICATION,
                       name='race.population.counts',
                       scale = 'non.negative.number',
                       get.value.function = get.race.population.counts)


##--**-- flattened transmission risk ----
# # To track transmission rates as outcome, we need to flatten (such as, to the "sex.to" dimension)
# register.model.quantity(SHIELD.SPECIFICATION,
#                         name = "rate.sexual.transmission.flattened",
#                         value = 0,
#                         ) # one dimension "sex", plug in values for the 3 sexes
# Okay, but how does it do the flattening?
# register.model.quantity.subset(SHIELD.SPECIFICATION,
#                                name = "rate.sexual.transmission.flattened",
#                                value = "rate.sexual.transmission",
#                                applies.to = list(sex.to = "msm"))
# register.model.quantity.subset(SHIELD.SPECIFICATION,
#                                name = "rate.sexual.transmission.flattened",
#                                value = "rate.sexual.transmission",
#                                applies.to = list(sex.to = "heterosexual_male"))
# register.model.quantity.subset(SHIELD.SPECIFICATION,
#                                name = "rate.sexual.transmission.flattened",
#                                value = "rate.sexual.transmission",
#                                applies.to = list(sex.to = "female"))

# register.model.quantity(SHIELD.SPECIFICATION,
#                         name = 'rate.sexual.transmission.flattened',
#                         value = 0)
# register.model.quantity.subset(SHIELD.SPECIFICATION,
#                                name = 'rate.sexual.transmission.flattened',
#                                applies.to = list(sex.to='msm'),
#                                value = expression(global.transmission.rate.msm *transmission.rate.msm *
#                                                       (
#                                         (1-fraction.msm.pairings.with.female) *fraction.male.male.that.are.with.msm + #msm-to-msm
#                                        (1-fraction.msm.pairings.with.female) * (1-fraction.male.male.that.are.with.msm) #msm-het           
#                                        
#                                        ))


# register.model.quantity.subset(SHIELD.SPECIFICATION,
#                                name = 'rate.sexual.transmission.flattened',
#                                applies.to = list(sex.to=c('female','heterosexual_male')),
#                                value = expression(global.transmission.rate.het * transmission.rate.heterosexual))

##---- DOXY PEP ----
# Coverage is the steady state of dC/dt = u(1-C) - rC:  C = u / (u + r)
#   u = uptake rate among non-users = -log(1 - doxy.uptake)   (doxy.uptake is an annual proportion)
#   r = discontinuation rate        = -log(persistence)       (persistence = P(still using after 1 year))
# Interventions that set doxy.coverage directly still override this.
register.model.element(SHIELD.SPECIFICATION,
                       name = 'doxy.uptake',
                       scale = 'proportion',
                       functional.form = get_doxypep_uptake_functional_form(),
                       functional.form.from.time = 2021)  # fixed at the 2021 value (0) before 2021

register.model.element(SHIELD.SPECIFICATION,
                       name = "doxy.discontinuationRate",
                       scale = "rate",
                       value = -log(SHIELD_BASE_PARAMETER_VALUES['doxypep.persistence']))

register.model.quantity(SHIELD.SPECIFICATION,
                        name = "doxy.uptake.rate",
                        scale = "rate",
                        value = expression(-log(1 - doxy.uptake)))

register.model.quantity(SHIELD.SPECIFICATION,
                        name = "doxy.coverage",
                        scale = "proportion",
                        value = expression(doxy.uptake.rate / (doxy.uptake.rate + doxy.discontinuationRate)))

# we are sampling effectiveness & discontinuation in the intervention code from appropriate distributions
register.model.element(SHIELD.SPECIFICATION,
                       name = 'doxy.effectiveness', 
                       scale = 'proportion',
                       value = 0
)

# Doxy impacts susceptibility to our new infections
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'sexual.susceptibility',
                        value = 1
)
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'sexual.susceptibility',
                               applies.to = list(sex="msm", age= SEXUAL.ACTIVITY.AGES),
                               value = expression((1 - doxy.coverage) + doxy.coverage * (1-doxy.effectiveness))
)

# register.model.element(SHIELD.SPECIFICATION,
#                        name = "doxy.persistence",
#                        scale = "proportion",
#                        value= expression(-exp('doxy.discontinuationRate')))

# to calculate the final number fill a prescription, we need to know what proportion of population are eligible for Doxy? (experience the uptake)
# if uptake is 10% and we have 100 MSM > assuming they're all eligible for Doxy > #new fills= 10%*100=10
# assuming 50% all eligible for Doxy > #new fills= 10%*50%*100=5
# this definition here is tied to definition of coverage: when we change the coverage, are we talking about coverage among all MSM or eligible MSM?

register.model.element(SHIELD.SPECIFICATION,
                       name = "doxy.eligibility",
                       scale = "proportion",
                       value=1)
# we will need to inform the output below
register.model.quantity(SHIELD.SPECIFICATION,
                        name = "doxy.uptake.times.eligibility",
                        value = expression(doxy.uptake * doxy.eligibility))
register.model.quantity(SHIELD.SPECIFICATION,
                        name = "doxy.coverage.times.eligibility",
                        value = expression(doxy.coverage * doxy.eligibility))

## Infectiousness ----
# Secondary stage has max infection, the primary and EL infectiousness is set as a ratio relative to secondary
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'sexual.transmissibility',
                        value = 0)
register.model.element(SHIELD.SPECIFICATION,
                       name = 'secondary.transmissibility',
                       scale = 'non.negative.number',
                       value = SHIELD_BASE_PARAMETER_VALUES['secondary.transmissibility'])
register.model.element(SHIELD.SPECIFICATION,
                       name = 'primary.rel.secondary.transmissibility',
                       scale = 'ratio',
                       value = SHIELD_BASE_PARAMETER_VALUES['primary.rel.secondary.transmissibility'])
register.model.element(SHIELD.SPECIFICATION,
                       name = 'el.rel.secondary.transmissibility',
                       scale = 'ratio',
                       value = SHIELD_BASE_PARAMETER_VALUES['el.rel.secondary.transmissibility'])
##apply:
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'sexual.transmissibility',
                               applies.to=list(stage='secondary'),
                               value = 'secondary.transmissibility')
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'sexual.transmissibility',
                               applies.to=list(stage='primary'),
                               value = expression(primary.rel.secondary.transmissibility*secondary.transmissibility))
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'sexual.transmissibility',
                               applies.to=list(stage='early.latent'),
                               value = expression(el.rel.secondary.transmissibility * secondary.transmissibility))

## where do new infections go to? ----
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'new.infection.proportions',
                        value = 1)


##--------------------------------------------------------------------------------------------------------------#


#*** SYPHILIS NATURAL HISTORY *** ----
##---- Stage Transitions ----
###----- Primary > Secondary > EL-----
register.model.element(SHIELD.SPECIFICATION,
                       name = 'duration.primary',
                       scale = 'time',
                       value = SHIELD_BASE_PARAMETER_VALUES['duration.primary'])
register.model.element(SHIELD.SPECIFICATION,
                       name = 'duration.secondary',
                       scale = 'time',
                       value = SHIELD_BASE_PARAMETER_VALUES['duration.secondary'])
register.model.element(SHIELD.SPECIFICATION,
                       name = 'duration.early.latent',
                       scale = 'time',
                       value = SHIELD_BASE_PARAMETER_VALUES['duration.early.latent'])

# progression to next stage:
register.transition(SHIELD.SPECIFICATION,
                    dimension = 'stage',
                    groups = 'infected',
                    from.compartments = 'primary',
                    to.compartments = 'secondary',
                    value =expression(1/duration.primary) , 
                    tag = 'progression.primary.secondary')
register.transition(SHIELD.SPECIFICATION,
                    dimension = 'stage',
                    groups = 'infected',
                    from.compartments = 'secondary',
                    to.compartments = 'early.latent',
                    value = expression(1/duration.secondary),
                    tag = 'progression.secondary.el')

###---- Relapse ---- (Early Latent to Secondary):
register.model.element(SHIELD.SPECIFICATION,
                       name = 'prop.early.latent.to.secondary',
                       scale = 'proportion',
                       value = SHIELD_BASE_PARAMETER_VALUES['prop.early.latent.to.secondary']
)


register.transition(SHIELD.SPECIFICATION,
                    dimension = 'stage',
                    groups = 'infected',
                    from.compartments = 'early.latent',
                    to.compartments = 'secondary',
                    value = expression(prop.early.latent.to.secondary * (1/duration.early.latent)),
                    tag = 'progression.el.secondary'
)

###---- EL to LL Progression -----
register.transition(SHIELD.SPECIFICATION,
                    dimension = 'stage',
                    groups = 'infected',
                    from.compartments = 'early.latent',
                    to.compartments = 'late.latent',
                    value = expression((1-prop.early.latent.to.secondary) * (1/duration.early.latent)),#those who dont relapse
                    tag = 'progression.el.ll'
)

###---- LL to Tertiary (by sex) -----
register.transition(SHIELD.SPECIFICATION,
                    dimension = 'stage',
                    groups = 'infected',
                    from.compartments = 'late.latent',
                    to.compartments = 'tertiary',
                    value = 'rate.late.latent.to.tertiary',
                    tag = 'progression.ll.tertiary'
)
register.model.element(SHIELD.SPECIFICATION,
                       name = 'rate.late.latent.to.tertiary.male',
                       scale = 'rate',
                       value = SHIELD_BASE_PARAMETER_VALUES['rate.late.latent.to.tertiary.male'])
register.model.element(SHIELD.SPECIFICATION,
                       name = 'rate.late.latent.to.tertiary.female',
                       scale = 'rate',
                       value = SHIELD_BASE_PARAMETER_VALUES['rate.late.latent.to.tertiary.female'])
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'rate.late.latent.to.tertiary',
                        value = 'rate.late.latent.to.tertiary.male')  
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'rate.late.latent.to.tertiary',
                               applies.to = list(sex='female'),
                               value = 'rate.late.latent.to.tertiary.female')
###---- EL to CNS (by sex) -----
register.model.element(SHIELD.SPECIFICATION,
                       name = 'rate.early.stage.to.cns',
                       scale = 'rate',
                       value = SHIELD_BASE_PARAMETER_VALUES['rate.early.stage.to.cns']) #* can add multiplier to sample 
register.transition(SHIELD.SPECIFICATION,
                    dimension = 'stage',
                    groups = 'infected',
                    from.compartments = c('primary'),
                    to.compartments = 'cns',
                    value = 'rate.early.stage.to.cns',
                    tag = 'progression.primary.cns')
register.transition(SHIELD.SPECIFICATION,
                    dimension = 'stage',
                    groups = 'infected',
                    from.compartments = c('secondary'),
                    to.compartments = 'cns',
                    value = 'rate.early.stage.to.cns',
                    tag = 'progression.secondary.cns')
register.transition(SHIELD.SPECIFICATION,
                    dimension = 'stage',
                    groups = 'infected',
                    from.compartments = c('early.latent'),
                    to.compartments = 'cns',
                    value = 'rate.early.stage.to.cns',
                    tag = 'progression.el.cns')
###---- LL to CNS (by sex) -----
register.model.element(SHIELD.SPECIFICATION,
                       name = 'rate.late.latent.to.cns.male',
                       scale = 'rate',
                       value = SHIELD_BASE_PARAMETER_VALUES['rate.late.latent.to.cns.male']) 
register.model.element(SHIELD.SPECIFICATION,
                       name = 'rate.late.latent.to.cns.female',
                       scale = 'rate',
                       value = SHIELD_BASE_PARAMETER_VALUES['rate.late.latent.to.cns.female']) 
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'rate.late.latent.to.cns',
                        value = 'rate.late.latent.to.cns.male')  
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'rate.late.latent.to.cns',
                               applies.to = list(sex='female'),
                               value = 'rate.late.latent.to.cns.female')
register.transition(SHIELD.SPECIFICATION,
                    dimension = 'stage',
                    groups = 'infected',
                    from.compartments = 'late.latent',
                    to.compartments = 'cns',
                    value = 'rate.late.latent.to.cns',
                    tag = 'progression.ll.cns')
#*** CONTINUUM TRANSISION *** ----
##---- 1-SYMPTHOMATIC TESTING ----
# Modeling proportions Symptomatic in the primary and secondary stages
# A fraction of symptomatic cases seek care 
# Asymptomatic cases that are diagnosed through screening diagnosed as Early Latent
# Symptomatic cases that are diagnosed through screening diagnosed as PS correctly -#????

###---- Proportion Symptomatic ---- 
# Se these as Elements and read from Base params first. This element is linked to sampled parameter in the Calib Params which will set it's final value in the simulation
register.model.element(SHIELD.SPECIFICATION, 
                       name="prp.symptomatic.primary.msm",
                       scale = "proportion",
                       value=SHIELD_BASE_PARAMETER_VALUES['prp.symptomatic.primary.msm'])
register.model.element(SHIELD.SPECIFICATION,  
                       name="rr.prp.symptomatic.primary.female",
                       scale = "proportion",
                       value=SHIELD_BASE_PARAMETER_VALUES['rr.prp.symptomatic.primary.female'])
register.model.element(SHIELD.SPECIFICATION,  
                       name="rr.prp.symptomatic.primary.heterosexual_male",
                       scale = "ratio",
                       value=SHIELD_BASE_PARAMETER_VALUES['rr.prp.symptomatic.primary.heterosexual_male'])
## Now we build the quantity:
register.model.quantity(SHIELD.SPECIFICATION,
                        name = "prp.symptomatic.primary",
                        scale = "proportion",
                        value = 0)
register.model.quantity.subset(SHIELD.SPECIFICATION, #can we do this as a list? 
                               name = "prp.symptomatic.primary",
                               applies.to = list(sex="msm"),
                               value = "prp.symptomatic.primary.msm")
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = "prp.symptomatic.primary",
                               applies.to = list(sex="female"),
                               value = expression(rr.prp.symptomatic.primary.female *prp.symptomatic.primary.msm))
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = "prp.symptomatic.primary",
                               applies.to = list(sex="heterosexual_male"),
                               value = expression(rr.prp.symptomatic.primary.heterosexual_male *prp.symptomatic.primary.msm))
#
register.model.element(SHIELD.SPECIFICATION,
                       name = "prp.symptomatic.secondary",
                       scale = "proportion",
                       value=SHIELD_BASE_PARAMETER_VALUES['prp.symptomatic.secondary'])

###---- Probability of CareSeeking if Symptomatic ---- 
register.model.element(SHIELD.SPECIFICATION,
                       name = "prob.careseek.if.symptomatic.ps",
                       scale = "proportion",
                       functional.form.from.time = 1970,
                       get.functional.form.function = get_prob_careseek_symptomatic_ps_functional_form)

###---- Rate of Symptomatic Testing -----
# For now, we assume 100% test.sensitivity as well. 
# proportion of symptomatic.testing that are successfully diagnosed: 
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'prp.symtomatic.testing.primary',
                        scale = 'proportion',
                        value = 0 )
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'prp.symtomatic.testing.primary',
                               applies.to = list(stage='primary'),
                               value = expression(prp.symptomatic.primary* prob.careseek.if.symptomatic.ps)) # can also add: *sensitivity of test  
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'prp.symtomatic.testing.secondary',
                        scale = 'proportion',
                        value =0)
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'prp.symtomatic.testing.secondary',
                               applies.to = list(stage='secondary'),
                               value = expression(prp.symptomatic.secondary * prob.careseek.if.symptomatic.ps)) # can also add: *sensitivity of test  

# symptomatic.testing happens "during the PS stages", i.e. during the months of secondary disease. 
# So we need to convert the proportion to a gradual rate of exit for this stage
# p= 1-exp(-rt) -> r=-log(1-p)/t
# we calculate the rate here, and model the transitions below 
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'rate.symptomatic.testing',
                        scale = 'rate',
                        value = 0)
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'rate.symptomatic.testing',
                               applies.to = list(stage='primary'),
                               value = expression(-log(1-prp.symtomatic.testing.primary)/duration.primary))
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'rate.symptomatic.testing',
                               applies.to = list(stage='secondary'),
                               value = expression(-log(1-prp.symtomatic.testing.secondary)/duration.secondary))

# Tertiary state is always symptomatic and care seeking happens after the first month (duration = 1month)
register.model.element(SHIELD.SPECIFICATION,
                       name = 'duration.tertiary',
                       scale = 'time',
                       value =SHIELD_BASE_PARAMETER_VALUES['duration.tertiary'] )
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'rate.symptomatic.testing',
                               applies.to = list(stage=c('tertiary')),
                               value =expression(1/duration.tertiary))
register.model.element(SHIELD.SPECIFICATION,
                       name = 'duration.cns',
                       scale = 'time',
                       value =SHIELD_BASE_PARAMETER_VALUES['duration.cns'] )
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'rate.symptomatic.testing',
                               applies.to = list(stage=c('cns')),
                               value =expression(1/duration.cns))




##---- 2-STI SCREENING ----
# In absence of direct data on STI screening rate, we estimate the initial function using the HIV testing data from BRFSS.
# We then implement multiple parameters to fine tune STI testing in our model (by sex, race, etc) to fit STI diagnosis
# We also calculate the projected HIV testing pattern from simulated STI screening in the model, and fit that against observed data to make sure that we stay true to it

# Make quantities to cover all ages.
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'rate.sti.screening.without.covid',
                        scale = 'rate',
                        value=0)

# HIV testing data (BRFFS) starts from age 18. For 15-19 we scale the 18-24 testing rate by 0.65,
# from CDC-funded HIV test counts (62% of 15-19 tests among 18-19 year olds); see get_sti_screening_functional_form.
# we assume 0 testing in the youngest age-group [0-14].
register.model.element(SHIELD.SPECIFICATION,
                       name = 'rate.sti.screening.over.14.without.covid',
                       scale = 'rate',
                       get.functional.form.function = get_sti_screening_functional_form,
                       functional.form.from.time = 1970,
                       functional.form.scale = 'proportion')

register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = "rate.sti.screening.without.covid", 
                               applies.to = list(age=c("15-19 years" ,"20-24 years" ,"25-29 years" ,"30-34 years", "35-39 years", "40-44 years", "45-49 years" ,"50-54 years", "55-64 years" ,"65+ years")),
                               value = "rate.sti.screening.over.14.without.covid")

##---- ## COVID impact on screening ----
N.COVID.MONTHS = 24
N.COVID.MONTHS.FULL.EFFECT = 12
# binary variable that is on from March 15,2020-2022, marking the covid period
register.model.element(SHIELD.SPECIFICATION,
                       name = 'covid.on',
                       scale = 'proportion',
                       functional.form = create.linear.spline.functional.form(
                           knot.times = c(pre = (2020 + (2.5/12)), # March 15, 2020
                                          start = (2020 + (3/12)), # March 30, 2020
                                          end = (2020 + (3/12) + N.COVID.MONTHS.FULL.EFFECT/12), # starts tapering 
                                          post = (2020 + (3/12) + N.COVID.MONTHS/12) # back to normal 
                           ),
                           knot.values = list(pre = 0,
                                              start = 1,
                                              end = 1,
                                              post = 0)
                       ),
                       functional.form.from.time = 2020)

#Reduced value due to covid: e.g. 1>> no change; 0.8>> 20% reduction during covid
register.model.element(SHIELD.SPECIFICATION,
                       name = 'max.covid.effect.sti.screening.reduction',
                       scale = 'ratio',
                       get.functional.form.function = get.max.covid.effect.sti.screening.reduction)

register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'rate.sti.screening',
                        scale = 'rate',
                        value = expression(
                            rate.sti.screening.without.covid *  (1-(1-max.covid.effect.sti.screening.reduction) * covid.on ))) #add mobility
# max.covid.effect.sti.screening.reduction: reduced.value.post.max.reduction.covid
# **** add CDC. reported HIV tests : ratio of test
# **** add number.of.tests.year.on.year.change.nested.likelihood.instructions
# **** add gonorrhea.year.on.year.change.likelihood.instructions

##---- ## Rate of HIV testing from Syphilis Screening ----
# Model the ratio of syphilis screening to HIV tests as a smooth function 
# we have called is a ratio, but it does not go over 1.
register.model.element(SHIELD.SPECIFICATION,
                       name = 'ratio.syphilis.screening.to.hiv.tests',  
                       scale = "ratio", #can go over 1 but we would expect it  not to
                       get.functional.form.function = get_syphilis_to_hiv_testing_ratio_functional_form,
                       functional.form.from.time = 2010,
                       functional.form.scale = "ratio") 

register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'rate.testing.hiv',
                        scale = "rate",
                        value = expression(rate.sti.screening / ratio.syphilis.screening.to.hiv.tests))

##---- 3-PRENATAL SCREENING FOR PREGNANT WOMEN ----
# prop of pregnant women receiving 'successful' prenatal screening 
#'@PK:TBD: How to model treatment failures that still result in congenital syphilis? 
register.model.element(SHIELD.SPECIFICATION,
                       name = 'B.MODEL.PRENATAL.AND.CS',
                       scale = 'non.negative.number',
                       value = SHIELD_BASE_PARAMETER_VALUES['B.MODEL.PRENATAL.AND.CS']) #Boolean switch to turn on/off prenatal care

register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'prp.received.prenatal.care',
                        scale = 'proportion',
                        value = expression(B.MODEL.PRENATAL.AND.CS*(prp.prenatal.care.first.trimester+prp.prenatal.care.second.trimester+prp.prenatal.care.third.trimester)))
register.model.element(SHIELD.SPECIFICATION,
                       name = 'prp.births.multi.born',
                       scale = 'proportion',
                       value = SHIELD_BASE_PARAMETER_VALUES['prp.births.multi.born'])
# This rate is not applied to fertile women yet. we do that below when we are using it: 
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'rate.prenatal.care',
                        scale = 'rate',
                        value = expression( fertility.rate/(1+prp.births.multi.born) * prp.received.prenatal.care)) # we factor multi-births into this, added zero 

##---- 4- CONTACT TRACING ----
# number of contacts traced among those diagnosed with early syphilis 
# how many diagnosis are generated via contact tracing of a new diagnosis.... variable by age, race... 
# rate of diagnosis through CT= rate of diagnosis at baseline * average number of new diagnosis per index case

# average number of new cases diagnosed treated per index case. + # diagnosed but not treated
# number of people empirically treated (who have syphilis) + number diagnosed/treated 
# number of diagnosis by stage #now  we need to split this by age race sex

#switch to turn off/on:
register.model.element(SHIELD.SPECIFICATION,
                       name = 'B.MODEL.CONTACT.TRACING',
                       scale = 'non.negative.number',
                       value = SHIELD_BASE_PARAMETER_VALUES['B.MODEL.CONTACT.TRACING']) #Boolean switch to turn on/off all contact tracing

# contact tracing cascade: 
register.model.element(SHIELD.SPECIFICATION,
                       name = 'prop.index.cases.reached.for.contact.tracing',
                       scale = 'proportion',
                       value = SHIELD_BASE_PARAMETER_VALUES['prop.index.cases.reached.for.contact.tracing'])
register.model.element(SHIELD.SPECIFICATION,
                       name = 'contacts.diagnosed.treated.per.index.case',
                       scale = 'ratio',
                       value = SHIELD_BASE_PARAMETER_VALUES['contacts.diagnosed.treated.per.index.case'])
register.model.element(SHIELD.SPECIFICATION,
                       name = 'contacts.empirically.treated.infected.per.index.case',
                       scale = 'ratio',
                       value = SHIELD_BASE_PARAMETER_VALUES['contacts.empirically.treated.infected.per.index.case'])

# stage of infection among newly diagnosed contacts: 
register.model.element.values(SHIELD.SPECIFICATION,
                              'prp.infected.contacts.in.primary' = SHIELD_BASE_PARAMETER_VALUES['prp.infected.contacts.in.primary'],
                              'prp.infected.contacts.in.secondary' = SHIELD_BASE_PARAMETER_VALUES['prp.infected.contacts.in.secondary'],
                              'prp.infected.contacts.in.early.latent' = SHIELD_BASE_PARAMETER_VALUES['prp.infected.contacts.in.early.latent'], 
                              scale = 'proportion')
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'prp.infected.contacts.in.late.latent',
                        scale = 'proportion',
                        value = expression(1-prp.infected.contacts.in.primary-prp.infected.contacts.in.secondary-prp.infected.contacts.in.early.latent))

register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'prp.infected.contacts.by.stage',
                        value = 0)
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name ='prp.infected.contacts.by.stage',
                               applies.to = list(stage='primary'),
                               value = 'prp.infected.contacts.in.primary')
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name ='prp.infected.contacts.by.stage',
                               applies.to = list(stage='secondary'),
                               value = 'prp.infected.contacts.in.secondary')
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name ='prp.infected.contacts.by.stage',
                               applies.to = list(stage='early.latent'),
                               value = 'prp.infected.contacts.in.early.latent')
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name ='prp.infected.contacts.by.stage',
                               applies.to = list(stage='late.latent'),
                               value = 'prp.infected.contacts.in.late.latent')

# Calculating index cases diagnosis rates that can trigger contact tracing for those indexes:  
# a function of symptomatic.testing, sti.screening and prenatal.screening.
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'index.case.diagnosis.rate',
                        scale='rate',
                        dimensions = c('location', 'age','race','sex','stage'),
                        value = 0)
register.model.quantity.subset(SHIELD.SPECIFICATION, 
                               name = 'index.case.diagnosis.rate',
                               applies.to = list(sex=c('msm','heterosexual_male'),age='all.ages', stage=c('primary','secondary','early.latent')),
                               value = expression(rate.symptomatic.testing + rate.sti.screening ))
register.model.quantity.subset(SHIELD.SPECIFICATION, 
                               name = 'index.case.diagnosis.rate',
                               applies.to = list(sex=c('female'),age=NON.FERTILE.AGES, stage=c('primary','secondary','early.latent')),
                               value = expression(rate.symptomatic.testing + rate.sti.screening ))
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'index.case.diagnosis.rate',
                               applies.to = list(sex='female',age=FERTILE.AGES,stage=c('primary','secondary','early.latent')),
                               value =expression(rate.symptomatic.testing + rate.sti.screening + rate.prenatal.care))

# Mapping contact tracing rates from index cases to their contacts:
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'rate.of.contacts.per.case',
                        value = get.rate.of.contacts.per.case)
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'rate.infected.contacts.diagnosed.treated',
                        scale='rate',
                        value = expression(
                            B.MODEL.CONTACT.TRACING*
                                rate.of.contacts.per.case * 
                                prop.index.cases.reached.for.contact.tracing* 
                                contacts.diagnosed.treated.per.index.case * 
                                prp.infected.contacts.by.stage
                        ))
register.model.quantity(SHIELD.SPECIFICATION,  
                        name = 'rate.infected.contacts.empirically.treated',
                        scale='rate',
                        value = expression(
                            B.MODEL.CONTACT.TRACING*
                                rate.of.contacts.per.case * 
                                prop.index.cases.reached.for.contact.tracing*
                                contacts.empirically.treated.infected.per.index.case *
                                prp.infected.contacts.by.stage
                        ))

#*** DIAGNOSIS/TREATMENT *** --#----
# Diagnosis is followed by immediate or delayed treatment
# we will track each one separately
# We assume no differences by stage (symptomatic tertiary or CNS are also subject to delayed treatment)

##---- Immediate Treatments ----
# modeling all immediate treatments via #1-testing, 2-sti.screeing, 3-contact tracing
# (prenatal is screening and treatment is separately modeled below)
register.model.element(SHIELD.SPECIFICATION,
                       name = 'prp.treated.immediately.following.screening',
                       scale = 'proportion',
                       value = SHIELD_BASE_PARAMETER_VALUES['prp.treated.immediately.following.screening'])
register.model.element(SHIELD.SPECIFICATION,
                       name = 'prp.treated.immediately.following.symptomatic.testing',
                       scale = 'proportion',
                       value = SHIELD_BASE_PARAMETER_VALUES['prp.treated.immediately.following.symptomatic.testing']) 
# 1-symptomatic.testing
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'rate.diagnosis.immediate.treatment.via.symptomatic.testing',
                        value = expression(rate.symptomatic.testing * prp.treated.immediately.following.symptomatic.testing)
                        )
# 2-sti.screening
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'rate.diagnosis.immediate.treatment.sti.screening',
                        value = expression(    rate.sti.screening * prp.treated.immediately.following.screening)
)
# 3-contact.tracing
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'rate.diagnosis.immediate.treatment.contact.tracing',
                        value ='rate.infected.contacts.diagnosed.treated'
                        )

# 4-prenatal:
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'rate.diagnosis.immediate.treatment.prenatal',
                        value=0)
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name = 'rate.diagnosis.immediate.treatment.prenatal',
                               applies.to = list(sex='female',age=FERTILE.AGES),
                               value= expression(rate.prenatal.care )
)
##---- Remission ---- [infected to uninfected]
# this has 2 components: 
## 1) those diagnosed and immediately treated (including contacts who were diagnosed/treated) 
## 2) those contacts who were empirically treated (but not diagnosed)

## 1) "Diagnosis & Immediate Treatment"
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'remission.prp',
                        value = 1)
# 1-symptomatic testing
register.remission(SHIELD.SPECIFICATION,
                   applies.to = list(continuum = 'undiagnosed'),
                   all.remissions.into.compartments = list(profile = 'diagnosed.treated'),
                   remission.rate.value = 'rate.diagnosis.immediate.treatment.via.symptomatic.testing',
                   remission.proportions.value = 'remission.prp',
                   tag = 'remission.treated.immediately.symptomatic.testing')

# register.remission(SHIELD.SPECIFICATION,
#                    applies.to = list(continuum = 'undiagnosed'),
#                    all.remissions.into.compartments = list(profile = 'diagnosed.treated'),
#                    remission.rate.value = 'rate.diagnosis.immediate.treatment.other',
#                    remission.proportions.value = 'remission.prp',
#                    tag = 'remission.treated.immediately.other')
# 2- STI  screening
register.remission(SHIELD.SPECIFICATION,
                   applies.to = list(continuum = 'undiagnosed'),
                   all.remissions.into.compartments = list(profile = 'diagnosed.treated'),
                   remission.rate.value = 'rate.diagnosis.immediate.treatment.sti.screening',
                   remission.proportions.value = 'remission.prp',
                   tag = 'remission.treated.immediately.sti.screening')
# 3-contact tracing
register.remission(SHIELD.SPECIFICATION,
                   applies.to = list(continuum = 'undiagnosed'),
                   all.remissions.into.compartments = list(profile = 'diagnosed.treated'),
                   remission.rate.value = 'rate.diagnosis.immediate.treatment.contact.tracing',
                   remission.proportions.value = 'remission.prp',
                   tag = 'remission.treated.immediately.contact.tracing')
# 4- prenatal care
register.remission(SHIELD.SPECIFICATION,
                   applies.to = list(continuum = 'undiagnosed'),
                   all.remissions.into.compartments = list(profile = 'diagnosed.treated'),
                   remission.rate.value = 'rate.diagnosis.immediate.treatment.prenatal',
                   remission.proportions.value = 'remission.prp',
                   tag = 'remission.treated.immediately.prenatal')

## 2) "Emperical Treatment without Formal Diagnosis (Contact Tracing)"
register.remission(SHIELD.SPECIFICATION,
                   applies.to = list(continuum = 'undiagnosed'),
                   all.remissions.into.compartments = list(profile = 'diagnosed.treated'),
                   remission.rate.value = 'rate.infected.contacts.empirically.treated',
                   remission.proportions.value = 'remission.prp',
                   tag = 'remission.treated.emperically.post.ct')

##---- Delayed Treatments ----
# only modeled for those diagnosed via symptomatic testing and STI screening
# assuming that all prenatal care results in immediate treatment and those delayed treatment failing to avert congenital syphilis are accounted in the outcome
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'rate.diagnosis.delayed.treatment.symptomatic.testing',
                        value = expression(rate.symptomatic.testing * (1-prp.treated.immediately.following.symptomatic.testing)
                        ))
register.model.quantity(SHIELD.SPECIFICATION,
                        name = 'rate.diagnosis.delayed.treatment.sti.screening',
                        value = expression(rate.sti.screening * (1- prp.treated.immediately.following.screening )
                        ))
#
register.transition(SHIELD.SPECIFICATION,
                    dimension = 'continuum',
                    groups = 'infected',
                    from.compartments =  'undiagnosed',
                    to.compartments = 'diagnosed.untreated',
                    value = 'rate.diagnosis.delayed.treatment.symptomatic.testing',
                    tag='progression.undiagnosed.to.diagnosedUntreated.symptomatic.testing')
register.transition(SHIELD.SPECIFICATION,
                    dimension = 'continuum',
                    groups = 'infected',
                    from.compartments =  'undiagnosed',
                    to.compartments = 'diagnosed.untreated',
                    value = 'rate.diagnosis.delayed.treatment.sti.screening',
                    tag='progression.undiagnosed.to.diagnosedUntreated.sti.screening')

# how long will it take for someone to get treated after a positive diagnosis? 
register.model.element(SHIELD.SPECIFICATION,
                       name = 'rate.treatment.after.delay',
                       scale = 'rate',
                       value = SHIELD_BASE_PARAMETER_VALUES['rate.treatment.after.delay']) 
#
register.remission(SHIELD.SPECIFICATION,
                   applies.to = list(continuum = 'diagnosed.untreated'),
                   all.remissions.into.compartments = list(profile = 'diagnosed.treated'),
                   remission.rate.value = 'rate.treatment.after.delay',
                   remission.proportions.value='remission.prp',
                   tag = 'remission.treated.after.delay' )


#*** CONGENITAL SYPHILIS (CS) *** ----
# P(CS | pregnancy) = P(vertical transmission | stage) × RR(prenatal care timing)
# There are 3 main components:
# 1- prenatal care:  what proportion of births receive prenatal care and at what trimester?
# 2- what is the risk ratio for congenital outcome among mothers receiving prenatal care in each trimester (relative to no prenatal care)
# 3- what is the probability of vertical transmission based on this stage of infection for an untreated mom?
##---- 1-Prenatal Care Coverage ----
register.model.element(SHIELD.SPECIFICATION,
                       name='prp.prenatal.care.first.trimester',
                       scale='proportion', 
                       get.functional.form.function = get.prp.prenatal.care.functional.form.first.trimester,
                       functional.form.from.time = DEFAULT.PRENATAL.CARE.START.YEAR) #1980: the projections remain fix at this year's value for years before. 
#
register.model.element(SHIELD.SPECIFICATION,
                       name='prp.prenatal.care.second.trimester.of.those.not.screened.first',
                       scale='proportion',
                       get.functional.form.function = get.prp.prenatal.care.functional.form.second.trimester.of.those.not.screened.first,
                       functional.form.from.time = DEFAULT.PRENATAL.CARE.START.YEAR) #1980: the projections remain fix at this year's value for years before. 
#
register.model.element(SHIELD.SPECIFICATION,
                       name='prp.prenatal.care.third.trimester.of.those.not.screened.first.second',
                       scale='proportion',
                       get.functional.form.function = get.prp.prenatal.care.functional.form.third.trimester.of.those.not.screened.first.second,
                       functional.form.from.time = DEFAULT.PRENATAL.CARE.START.YEAR) #1980: the projections remain fix at this year's value for years before. 
#
register.model.quantity(SHIELD.SPECIFICATION,
                        name='prp.prenatal.care.second.trimester',
                        scale='proportion',
                        value=expression((1-prp.prenatal.care.first.trimester) * prp.prenatal.care.second.trimester.of.those.not.screened.first))
#
register.model.quantity(SHIELD.SPECIFICATION,
                        name='prp.prenatal.care.third.trimester',
                        scale='proportion',
                        value=expression((1-prp.prenatal.care.first.trimester -prp.prenatal.care.second.trimester) * prp.prenatal.care.third.trimester.of.those.not.screened.first.second))
#
register.model.quantity(SHIELD.SPECIFICATION,
                        name='prp.no.prenatal.care',
                        scale='proportion',
                        value=expression(1- prp.prenatal.care.first.trimester -prp.prenatal.care.second.trimester -prp.prenatal.care.third.trimester))
##---- 2-Risk Ratios for CS after receipt of prenatal care (relative to no care) ----
register.model.element(SHIELD.SPECIFICATION,
                       name='rr.congenital.syphilis.no.prenatal.care', 
                       scale='ratio',
                       value=SHIELD_BASE_PARAMETER_VALUES['rr.congenital.syphilis.no.prenatal.care'])
register.model.element(SHIELD.SPECIFICATION,
                       name='rr.congenital.syphilis.prenatal.care.first.trimester', 
                       scale='ratio',
                       value=SHIELD_BASE_PARAMETER_VALUES['rr.congenital.syphilis.prenatal.care.first.trimester'])
register.model.element(SHIELD.SPECIFICATION,
                       name='rr.congenital.syphilis.prenatal.care.second.trimester',
                       scale='ratio',
                       value=SHIELD_BASE_PARAMETER_VALUES['rr.congenital.syphilis.prenatal.care.second.trimester'])
register.model.element(SHIELD.SPECIFICATION,
                       name='rr.congenital.syphilis.prenatal.care.third.trimester',
                       scale='ratio',
                       value=SHIELD_BASE_PARAMETER_VALUES['rr.congenital.syphilis.prenatal.care.third.trimester'])
# assuming rr.congenital.syphilis.no.prenatal.care =1


##---- 3-Vertical transmission By Stage of infection for untreated moms ----
register.model.element(SHIELD.SPECIFICATION,
                       name='prob.vertical.transmission.mothers.early.syphilis',
                       scale='proportion',
                       value=SHIELD_BASE_PARAMETER_VALUES['prob.vertical.transmission.mothers.early.syphilis']) 
register.model.element(SHIELD.SPECIFICATION,
                       name='prob.vertical.transmission.mothers.late.syphilis',
                       scale='proportion',
                       value=SHIELD_BASE_PARAMETER_VALUES['prob.vertical.transmission.mothers.late.syphilis'])  
register.model.quantity(SHIELD.SPECIFICATION,
                        name='prob.vertical.transmission.by.stage',
                        scale='proportion',
                        value='prob.vertical.transmission.mothers.late.syphilis')
register.model.quantity.subset(SHIELD.SPECIFICATION,
                               name='prob.vertical.transmission.by.stage',
                               applies.to = list(stage=c('primary','secondary','early.latent')),
                               value='prob.vertical.transmission.mothers.early.syphilis')


##-----------------#######----------------#######-----------------##----
#*** OUTPUTS *** --#----
##--------------------------------------------------------------------------------------------------------------#
# !!!for dynamic transitions that change over time (e.g., testing), the anchor points are coded at the begginign of the year 
# (e.g., if transmission changes from 2000 to 2020, these dates represent jan first of those years)

##---- Population ----
track.point.outcome(SHIELD.SPECIFICATION,
                    name='point.population',
                    outcome.metadata = NULL, #we are not saving it
                    scale='non.negative.number',
                    save=F,
                    value=expression(infected+uninfected),
                    keep.dimensions = c('location','age','race','sex') #collapse on stage and continuum for infected and on profile as well
)
track.integrated.outcome(SHIELD.SPECIFICATION,
                         name='population',
                         outcome.metadata = create.outcome.metadata(display.name = 'Population',
                                                                    description = 'Population size',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Persons',
                                                                    units = 'persons',
                                                                    singular.unit = 'person'), #will read the scale from metadata
                         value.to.integrate = 'point.population',
                         corresponding.data.outcome = 'population' ,
                         keep.dimensions = c('location','age','race','sex')
)
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name="population.msm",
                         value = "population",
                         outcome.metadata = create.outcome.metadata(display.name = 'Population of MSM',
                                                                    description = 'Population size among MSM',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Persons',
                                                                    units = 'persons',
                                                                    singular.unit = 'person'),
                         corresponding.data.outcome = NULL,
                         subset.dimension.values = list(sex="msm"),
                         keep.dimensions = c('location', "race")
                         )
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = "population.male",
                         value = "population",
                         outcome.metadata = create.outcome.metadata(display.name = 'Male Population',
                                                                    description = 'Population size among males (MSM + heterosexual males)',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Persons',
                                                                    units = 'persons',
                                                                    singular.unit = 'person'),
                         corresponding.data.outcome = NULL,
                         subset.dimension.values = list(sex = c("msm", "heterosexual_male")),
                         keep.dimensions = c('location', "race")
                         )
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = "proportion.msm",
                         value = expression(population.msm / population.male),
                         denominator.outcome = 'population.male',
                         outcome.metadata = create.outcome.metadata(display.name = 'Proportion MSM',
                                                                    description = 'Proportion of the male population that is MSM',
                                                                    scale = 'proportion',
                                                                    axis.name = 'Proportion',
                                                                    units = '%',
                                                                    singular.unit = '%'),
                         # corresponding.data.outcome = 'proportion.msm',
                         keep.dimensions = c('location', "race")
                         )
 

##---- Fertility Rate ----
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name='fertility.rate',
                         value=expression(births.from/population),
                         denominator.outcome = 'population',
                         keep.dimensions =  c('location','age','race','sex'),
                         subset.dimension.values = list(sex='female'),
                         corresponding.data.outcome = 'fertility.rate',
                         outcome.metadata = create.outcome.metadata(display.name = 'Fertility Rate',
                                                                    description = 'Fertility Rate',
                                                                    scale = 'rate',
                                                                    axis.name = 'Rate',
                                                                    units = 'rate',
                                                                    singular.unit = 'person')
)


##---- Births ----
track.dynamic.outcome(SHIELD.SPECIFICATION, #expensive: may be able to remove and approximate 
                      name='births.from',
                      outcome.metadata = create.outcome.metadata(display.name = 'Births',
                                                                 description = 'Births',
                                                                 scale = 'non.negative.number',
                                                                 axis.name = 'Persons',
                                                                 units = 'persons',
                                                                 singular.unit = 'person'),
                      scale='non.negative.number',
                      dynamic.quantity.name = 'births.from', #model has an internal definition for births  #births from is conditional on parent's characteristics
                      corresponding.data.outcome = 'births',
                      keep.dimensions = c('location','age','race','sex'), #collapse on stage and continuum for infected and on profile as well
                      subset.dimension.values = list(sex='female'), #this seems redundant but it filters all the male rows with 0 values
                      exclude.tags = 'immigration'
)

##---- Deaths ----
track.dynamic.outcome(SHIELD.SPECIFICATION, #expensive
                      name='deaths',
                      outcome.metadata = create.outcome.metadata(display.name = 'Total Deaths',
                                                                 description = 'Total Deaths',
                                                                 scale = 'non.negative.number',
                                                                 axis.name = 'Deaths',
                                                                 units = 'deaths',
                                                                 singular.unit = 'deaths'),
                      scale='non.negative.number',
                      dynamic.quantity.name = 'mortality', #internal JHEEM construct for deaths
                      corresponding.data.outcome = 'deaths',
                      groups = NULL, 
                      keep.dimensions = c('location','age','race','sex'), 
                      exclude.tags = 'emigration',
)

##---- Migration    ----
track.dynamic.outcome(SHIELD.SPECIFICATION,
                      name = 'immigration',
                      outcome.metadata = create.outcome.metadata(display.name = 'Immigration',
                                                                 description = "Number of People Immigrating into the Population in the Past Year",
                                                                 scale = 'non.negative.number',
                                                                 axis.name = 'Number Immigrating',
                                                                 units = 'individuals'),
                      dynamic.quantity.name = 'births',
                      corresponding.data.outcome = 'immigration',
                      include.tags = "immigration",
                      keep.dimensions = c('location','age','race','sex')
)
track.dynamic.outcome(SHIELD.SPECIFICATION,
                      name = 'emigration',
                      outcome.metadata = create.outcome.metadata(display.name = 'Emigration',
                                                                 description = "Number of People Emigrating from the Population in the Past Year",
                                                                 scale = 'non.negative.number',
                                                                 axis.name = 'Number Emigrating',
                                                                 units = 'individuals'),
                      dynamic.quantity.name = 'mortality',
                      corresponding.data.outcome = 'emigration', 
                      include.tags = "emigration",
                      keep.dimensions = c('location','age','race','sex')
)
##---- Prevalence ----
track.integrated.outcome(SHIELD.SPECIFICATION,
                         name='prevalence',
                         outcome.metadata = create.outcome.metadata(display.name = 'Infected Population',
                                                                    description = 'Infected Population size',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Persons',
                                                                    units = 'persons',
                                                                    singular.unit = 'person'),  
                         value.to.integrate = 'infected',
                         keep.dimensions = c('location','age','race','sex','stage','continuum')
)
##---- Sexual Transmission Rates ----
# track.integrated.outcome(SHIELD.SPECIFICATION,
#                          name = "transmission.rates",
#                          outcome.metadata = create.outcome.metadata(display.name = 'Transmission Rates',
#                                                                     description = 'Transmission rates with respect to recipient',
#                                                                     scale = 'rate',
#                                                                     axis.name = 'rate',
#                                                                     units = 'persons',
#                                                                     singular.unit = 'person'),
#                          value.to.integrate = "rate.sexual.transmission.flattened",
#                          denominator.outcome = "population",
#                          dimension.alias.suffix = 'to',
#                          keep.dimensions = c('location','age','race','sex'))

# track.integrated.outcome(EHE.SPECIFICATION,
#                          name = 'sexual.transmission.rates',
#                          corresponding.data.outcome = c('gonorrhea.ratio'), #,'ps.syphilis.ratio'),
#                          outcome.metadata = create.outcome.metadata(display.name = 'Sexual Transmission Rates',
#                                                                     description = "Estimated rates of sexual transmission",
#                                                                     scale = 'rate',
#                                                                     axis.name = 'Rate',
#                                                                     units = '/y',
#                                                                     singular.unit = '/y'),
#                          value.to.integrate = 'flattened.sexual.transmission.rates',
#                          multiply.by = 'sexual.susceptibility.covid.multiplier',
#                          denominator.outcome = 'prep.indications.with.risk',
#                          dimension.alias.suffix = 'to',
#                          keep.dimensions = c('location','age','race','sex')
# )
##---- STI screening -----
track.cumulative.proportion.from.rate(SHIELD.SPECIFICATION,
                                      name = 'sti.screening',
                                      outcome.metadata = create.outcome.metadata(display.name = 'Proportion with STI screening in the Past Year',
                                                                                 description = "The Proportion of General Population who Received STI screening in the Past Year",
                                                                                 scale = 'proportion',
                                                                                 axis.name = 'Proportion Tested',
                                                                                 units = '%'),
                                      rate.value = 'rate.sti.screening',
                                      denominator.outcome =  'population',
                                      keep.dimensions = c('location','age','race','sex') 
)

##---- HIV Testing -----
track.cumulative.proportion.from.rate(SHIELD.SPECIFICATION,
                                      name = 'hiv.testing',
                                      outcome.metadata = create.outcome.metadata(display.name = 'Proportion with HIV Test in the Past Year',
                                                                                 description = "The Proportion of General Population who Received an HIV Test in the Past Year",
                                                                                 scale = 'proportion',
                                                                                 axis.name = 'Proportion Tested',
                                                                                 units = '%'),
                                      rate.value = 'rate.testing.hiv.over.18', # use what we found from above
                                      denominator.outcome =  'population.over.18',
                                      keep.dimensions = c('location','age','race','sex'), 
                                      force.dim.names.to.keep.dimensions = T, #forces to keep the dimensions that we specify  
                                      corresponding.data.outcome = 'proportion.tested.for.hiv', 
                                      subset.dimension.values = list(age=c('15-19 years','20-24 years','25-29 years', '30-34 years','35-39 years','40-44 years', '45-49 years','50-54 years','55-64 years','65+ years')), #we can drop the first agegroup because BRFSS data starts from 18-24
                                      rename.dimension.values = list(age=c('15-19 years'='18-19 years')) #the code is smart to recognize that this agegroup falls within 18-24
)

### RATE.VALUE:
# SHILED agegroups are: ('0-14', '15-19','20-24','25-34','35-44','45-54','55-64','65+')
# BRFSS data includes '18-24','25-29','30-34',....
# we need to calculate the number of tests done among 18-19 year olds in SHIELD and calibrate it to '18-19' in BRFSS
# Here is the Math: 
#RATE(18,19)= nTESTS(18,19)/POP(18,19) : rate of tests done among 18-19 year olds is calculated by dividing the number of tests done among that population
#nTESTS(15-19)= RATE(15-19)* POP(15-19) : number of tests done among 15-19 year olds is calculated by multiplying the rate of tests done among that population
#nTESTS(18-19/15-19)  = nTESTS(15-19) * fraction.hiv.tests.18.19.among.15.19 / POP(18,19)
#                     = RATE(15-19)* POP(15-19) * fraction.hiv.tests.18.19.among.15.19 / POP(18,19)
#                     = fraction.hiv.tests.18.19.among.15.19 * RATE(15-19) * 1/fraction.18.19.among.15.19 
# so we need to compute: fraction.18.19.among.15.19: which is the fraction of 15-19 year olds that are 18-19 years old
# we can estimate fraction.hiv.tests.18.19.among.15.19 from CDC data
#
# what fraction of 15-19 year olds are 18-19 years?
register.model.element(SHIELD.SPECIFICATION,
                       'fraction.population.18.19.among.15.19',  
                       scale = 'proportion',
                       get.value.function = get.fraction.over.age,
                       age = 18,
                       denom.age.bracket.index=2 # sets the denominator to age.index=2 [15-19]
)

#what fraction of CDC supported HIV tests among 15-19 years oldes were done by those age 18-19?
register.model.element(SHIELD.SPECIFICATION,
                       'fraction.hiv.tests.18.19.among.15.19',
                       scale = 'proportion',
                       value = SHIELD_BASE_PARAMETER_VALUES['fraction.hiv.tests.18.19.among.15.19'], 
)  

# Build the quantity that we want to integrate in outputs:
register.model.quantity(SHIELD.SPECIFICATION,
                        'rate.testing.hiv.over.18', 
                        value = 'rate.testing.hiv' )

register.model.quantity.subset(SHIELD.SPECIFICATION,
                               'rate.testing.hiv.over.18',
                               applies.to = list('age'='15-19 years'),
                               value = expression(rate.testing.hiv * fraction.hiv.tests.18.19.among.15.19 / fraction.population.18.19.among.15.19))

### DENOMINATOR.OUTCOME: 
# we need to track the population over age of 18
register.model.element(SHIELD.SPECIFICATION,
                       'fraction.population.over.18',  
                       scale = 'proportion',
                       get.value.function = get.fraction.over.age,
                       age = 18,
                       denom.age.bracket.index=""
) #since we didnt supply a denominator.age.index, it will loop over all ages and returns a vector of fractions

track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = 'population.over.18',
                         value = expression(population * fraction.population.over.18),
                         scale = 'non.negative.number',
                         keep.dimensions = c('location','age','race','sex'),
                         save = F,
                         subset.dimension.values = list(age=c('15-19 years','20-24 years','25-29 years', '30-34 years','35-39 years','40-44 years', '45-49 years','50-54 years','55-64 years','65+ years')), #we can drop the first agegroup because BRFSS data starts from 18-24
                         rename.dimension.values = list(age=c('15-19 years'='18-19 years')), #the code is smart to recognize that this agegroup falls within 18-24
                         outcome.metadata = NULL)

track.point.outcome(
    SHIELD.SPECIFICATION,
    name             = 'adult.point.population',
    outcome.metadata = NULL,            # internal helper; not saved
    scale            = 'non.negative.number',
    save             = F,           # helper only
    value            = expression( (infected + uninfected) * fraction.population.over.18 ),
    keep.dimensions  = c('location','age','race','sex')
)

track.integrated.outcome(
    SHIELD.SPECIFICATION,
    name  = 'adult.population',
    outcome.metadata  = create.outcome.metadata(
        display.name  = 'Adult Population',
        description   = 'Number of individuals aged 18+',
        scale         = 'non.negative.number',
        axis.name     = 'Population',
        units         = 'people',
        singular.unit = 'person'
    ),
    value.to.integrate = 'adult.point.population',
    corresponding.data.outcome = 'adult.population',
    keep.dimensions = c('location','age','race','sex'),
    subset.dimension.values = list(
        age = c('15-19 years','20-24 years','25-29 years','30-34 years',
                '35-39 years','40-44 years','45-49 years','50-54 years',
                '55-64 years','65+ years')
    ),
    rename.dimension.values= list(
        age = c('15-19 years'='18-19 years')
    ),
    save = T
)

##---- Syphilis Incidence ---- 
# (new infections + reinfections)
track.dynamic.outcome(SHIELD.SPECIFICATION,
                      name = 'incidence',
                      outcome.metadata = create.outcome.metadata(display.name = 'Incidence',
                                                                 description = 'Number of Individuals Infected with Syphilis in the Past Year',
                                                                 scale = 'non.negative.number',
                                                                 axis.name = 'Cases',
                                                                 units = 'cases',
                                                                 singular.unit = 'case'),
                      dynamic.quantity.name = 'incidence.from', # use of '.from' helps us track where individuals are coming from (differentiate new vs re-infections)
                      keep.dimensions = c('location','age','race','sex','profile')
)
##---- Syphilis Diagnosis ----
register.model.element(SHIELD.SPECIFICATION,
                       name = 'fraction.el.misclassified.ll',
                       scale = 'proportion',
                       value = SHIELD_BASE_PARAMETER_VALUES['fraction.el.misclassified.ll'],
)  
register.model.element(SHIELD.SPECIFICATION,
                       name = 'fraction.ll.misclassified.el',
                       scale = 'proportion',
                       value = SHIELD_BASE_PARAMETER_VALUES['fraction.ll.misclassified.el'],
)  
### Tracking Diagnosis & Treatment transisions & outcomes ----
#### 1-Undiag > Diagnosed & Treated: Symp Testing ----
track.dynamic.outcome(SHIELD.SPECIFICATION,
                      name = 'diagnosis.immediate.treatment.via.symptomatic.testing',
                      outcome.metadata = create.outcome.metadata(display.name = 'Number of Individuals Diagnosed (via Symptomatic Testing) and Immediately Treated in the Past Year',
                                                                 description = 'Number of Individuals Diagnosed (via Symptomatic Testing) and Immediately Treated in the Past Year',
                                                                 scale = 'non.negative.number',
                                                                 axis.name = 'Cases',
                                                                 units = 'cases',
                                                                 singular.unit = 'case'),
                      scale='non.negative.number',
                      dynamic.quantity.name = 'remission.from', 
                      include.tags=c('remission.treated.immediately.symptomatic.testing'),
                      keep.dimensions = c('location','age','race','sex','stage') 
)
#### 2-Undiag > Diagnosed & Treated: STI Screening ----
track.dynamic.outcome(SHIELD.SPECIFICATION,
                      name = 'diagnosis.immediate.treatment.via.sti.screening',
                      outcome.metadata = create.outcome.metadata(display.name = 'Number of Individuals Diagnosed (Via STI Screening) and Immediately Treated',
                                                                 description = 'Number of Individuals Diagnosed (Via STI Screening) and Immediately Treated in the Past Year',
                                                                 scale = 'non.negative.number',
                                                                 axis.name = 'Cases',
                                                                 units = 'cases',
                                                                 singular.unit = 'case'),
                      scale='non.negative.number',
                      dynamic.quantity.name = 'remission.from', 
                      include.tags=c('remission.treated.immediately.sti.screening'),
                      keep.dimensions = c('location','age','race','sex','stage') 
)
#### 3-Undiag > Diagnosed & Treated: Contact Tracing ----
track.dynamic.outcome(SHIELD.SPECIFICATION,
                      name = 'diagnosis.immediate.treatment.via.contact.tracing',
                      outcome.metadata = create.outcome.metadata(display.name = 'Number of Individuals Diagnosed (Via Contact Tracing) and Immediately Treated',
                                                                 description = 'Number of Individuals Diagnosed (Via Contact Tracing) and Immediately Treated in the Past Year',
                                                                 scale = 'non.negative.number',
                                                                 axis.name = 'Cases',
                                                                 units = 'cases',
                                                                 singular.unit = 'case'),
                      scale='non.negative.number',
                      dynamic.quantity.name = 'remission.from', 
                      include.tags=c('remission.treated.immediately.contact.tracing'),
                      keep.dimensions = c('location','age','race','sex','stage') 
)
#### 4-Undiag > Diagnosed & Treated: Prenatal care ----
track.dynamic.outcome(SHIELD.SPECIFICATION,
                      name = 'diagnosis.immediate.treatment.via.prenatal',
                      outcome.metadata = create.outcome.metadata(display.name = 'Number of Individuals Diagnosed (Via Prenatal Care) and Immediately Treated',
                                                                 description = 'Number of Individuals Diagnosed (Via Prenatal Care) and Immediately Treated in the Past Year',
                                                                 scale = 'non.negative.number',
                                                                 axis.name = 'Cases',
                                                                 units = 'cases',
                                                                 singular.unit = 'case'),
                      scale='non.negative.number',
                      dynamic.quantity.name = 'remission.from', 
                      include.tags=c('remission.treated.immediately.prenatal'),
                      keep.dimensions = c('location','age','race','sex','stage') 
)

# There are 2 paths to diagnosis & delayed treatment
#### 5-Undiag > Diagnosed (not Treated): Sym Testing ----
track.transition(SHIELD.SPECIFICATION,
                 name = 'diagnosis.delayed.treatment.via.symptomatic.testing',
                 outcome.metadata = create.outcome.metadata(display.name = 'Number of Individuals Diagnosed (via Symptomatic Testing) but Remained Untreated in the Past Year',
                                                            description = 'Number of Individuals Diagnosed (via Symptomatic Testing) but Remained Untreated in the Past Year',
                                                            scale = 'non.negative.number',
                                                            axis.name = 'Cases',
                                                            units = 'cases',
                                                            singular.unit = 'case'),
                 dimension = 'continuum',
                 from.compartments = 'undiagnosed',
                 to.compartments = 'diagnosed.untreated',
                 include.tags=c('progression.undiagnosed.to.diagnosedUntreated.symptomatic.testing'),
                 keep.dimensions = c('location','age','race','sex','stage')
)
#### 6-Undiag > Diagnosed (not Treated): STI Screening ----
track.transition(SHIELD.SPECIFICATION,
                 name = 'diagnosis.delayed.treatment.via.sti.screening',
                 outcome.metadata = create.outcome.metadata(display.name = 'Number of Individuals Diagnosed (via STI Screening) but Remained Untreated in the Past Year',
                                                            description = 'Number of Individuals Diagnosed (via STI Screening) but Remained Untreated in the Past Year',
                                                            scale = 'non.negative.number',
                                                            axis.name = 'Cases',
                                                            units = 'cases',
                                                            singular.unit = 'case'),
                 dimension = 'continuum',
                 from.compartments = 'undiagnosed',
                 to.compartments = 'diagnosed.untreated',
                 include.tags=c("progression.undiagnosed.to.diagnosedUntreated.sti.screening"),
                 keep.dimensions = c('location','age','race','sex','stage')
)

### Counting cumulative outcomes -----
###---- ** TOTAL Diagnoses ----
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = 'diagnosis.total', 
                         value = expression(diagnosis.immediate.treatment.via.symptomatic.testing+
                                                diagnosis.immediate.treatment.via.sti.screening+
                                                diagnosis.immediate.treatment.via.contact.tracing+
                                                diagnosis.immediate.treatment.via.prenatal+
                                                diagnosis.delayed.treatment.via.symptomatic.testing+
                                                diagnosis.delayed.treatment.via.sti.screening),
                         outcome.metadata = create.outcome.metadata(display.name = 'Total Diagnosis', # 'Number of Individuals with a Diagnosis of Non-Congenital Syphilis in the Past Year',
                                                                    description = 'Number of Individuals with a Diagnosis of Non-Congenital Syphilis in the Past Year',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Cases',
                                                                    units = 'cases',
                                                                    singular.unit = 'case'),
                         scale='non.negative.number',
                         corresponding.data.outcome = 'total.syphilis.diagnoses',  
                         keep.dimensions = c('location','age','race','sex','stage') 
)


#### 1-Total Diagosis via Symp.Testing -----
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = 'diagnosis.total.via.symptomatic.testing', 
                         value = expression(diagnosis.immediate.treatment.via.symptomatic.testing+
                                                diagnosis.delayed.treatment.via.symptomatic.testing
                         ),
                         outcome.metadata = create.outcome.metadata(display.name = 'Total Diagnosis Via Symptomatic Testing', 
                                                                    description = 'Number of Individuals Diagnosed via Symptomatic Testing in the Past Year',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Cases',
                                                                    units = 'cases',
                                                                    singular.unit = 'case'),
                         scale='non.negative.number',
                         keep.dimensions = c('location','age','race','sex','stage') 
)

#### 2-Total Diagosis via STI screening -----
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = 'diagnosis.total.via.sti.screening', 
                         value = expression(diagnosis.immediate.treatment.via.sti.screening+
                                                diagnosis.delayed.treatment.via.sti.screening
                         ),
                         outcome.metadata = create.outcome.metadata(display.name = 'Total Diagnosis Via STI screening', 
                                                                    description = 'Number of Individuals Diagnosed Via STI screening in the Past Year',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Cases',
                                                                    units = 'cases',
                                                                    singular.unit = 'case'),
                         scale='non.negative.number',
                         keep.dimensions = c('location','age','race','sex','stage') 
)
#### 3-Total Diagosis via Contact Tracing -----
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = 'diagnosis.total.via.contact.tracing', 
                         value = 'diagnosis.immediate.treatment.via.contact.tracing',
                         outcome.metadata = create.outcome.metadata(display.name = 'Total Diagnosis Via Contact Tracing (excluding Emperic Trt)', 
                                                                    description = 'Number of Individuals Diagnosed Via Contact Tracing in the Past Year',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Cases',
                                                                    units = 'cases',
                                                                    singular.unit = 'case'),
                         scale='non.negative.number',
                         keep.dimensions = c('location','age','race','sex','stage') 
)
#### 4-Total Diagosis via via PRENATAL -----
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = 'diagnosis.total.via.prenatal', 
                         value = 'diagnosis.immediate.treatment.via.prenatal',
                         outcome.metadata = create.outcome.metadata(display.name = 'Total Diagnosis Via Prenatal Care', 
                                                                    description = 'Number of Individuals Diagnosed Via Prenatal Care in the Past Year',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Cases',
                                                                    units = 'cases',
                                                                    singular.unit = 'case'),
                         scale='non.negative.number',
                         keep.dimensions = c('location','age','race','sex','stage') 
)
###---- ** PS Diagnosis ----
#### PS cases diagnosed without a symptom can be classified as early latent. We count the number of symptomatic diagnosis separately to model this.
#### a1-Primary Diag Symp ----
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = 'diagnosis.primary.symptomatic',
                         value = expression(diagnosis.total.via.symptomatic.testing+ #all of them are symptomatic
                                                (diagnosis.total.via.sti.screening+ #among those diagnosed via STI screening, contact tracing or prenatal care, only a certain proportion or symptomatic
                                                     diagnosis.total.via.contact.tracing+
                                                     diagnosis.total.via.prenatal) * 
                                                prp.symptomatic.primary),
                         subset.dimension.values = list(stage='primary'),
                         outcome.metadata = create.outcome.metadata(display.name = 'Primary Diagnosis with Symptomatic Disease',
                                                                    description = 'Number of Individuals with a Diagnosis of Symptomatic Primary Syphilis in the Past Year',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Cases',
                                                                    units = 'cases',
                                                                    singular.unit = 'case'),
                         scale='non.negative.number',
                         corresponding.data.outcome = 'primary.syphilis.diagnoses',
                         keep.dimensions = c('location','age','race','sex')
)
#### a2-Primary Diag Asymp ----
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = 'diagnosis.primary.asymptomatic', #those with asymptomatic infections that will be missclassified as EL
                         value = expression((
                             diagnosis.total.via.sti.screening+
                                 diagnosis.total.via.contact.tracing+
                                 diagnosis.total.via.prenatal) * 
                                 (1-prp.symptomatic.primary)
                         ),
                         subset.dimension.values = list(stage='primary'),
                         outcome.metadata = create.outcome.metadata(display.name = 'Primary Diagnosis (Asymptomatic Disease) > Miaclassified as EL',
                                                                    description = 'Number of Individuals with Asymptomatic Primary Syphilis Miaclassified as EL in the Past Year',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Cases',
                                                                    units = 'cases',
                                                                    singular.unit = 'case'),
                         scale='non.negative.number',
                         keep.dimensions = c('location','age','race','sex')
)
#### b1-Secondary Diag Symp ----
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = 'diagnosis.secondary.symptomatic',
                         value = expression(diagnosis.total.via.symptomatic.testing+ #all of them are symptomatic
                                                (diagnosis.total.via.sti.screening+ #among those diagnosed via STI screening, contact tracing or prenatal care, only a certain proportion or symptomatic
                                                     diagnosis.total.via.contact.tracing+
                                                     diagnosis.total.via.prenatal) * 
                                                prp.symptomatic.secondary),
                         subset.dimension.values = list(stage='secondary'),
                         outcome.metadata = create.outcome.metadata(display.name = 'Secondary Diagnosis with Symptomatic Disease',
                                                                    description = 'Number of Individuals with a Diagnosis of Symptomatic Secondary Syphilis in the Past Year',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Cases',
                                                                    units = 'cases',
                                                                    singular.unit = 'case'),
                         scale='non.negative.number',
                         corresponding.data.outcome = 'secondary.syphilis.diagnoses',
                         keep.dimensions = c('location','age','race','sex')
)
#### b2-Secondary Diag Asymp ----
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = 'diagnosis.secondary.asymptomatic', #those with asymptomatic infections that will be missclassified as EL
                         value = expression(
                             (diagnosis.total.via.sti.screening+ #among those diagnosed via STI screening, contact tracing or prenatal care, only a certain proportion or symptomatic
                                  diagnosis.total.via.contact.tracing+
                                  diagnosis.total.via.prenatal) * 
                                 (1-prp.symptomatic.secondary)
                             ),
                         subset.dimension.values = list(stage='secondary'),
                         outcome.metadata = create.outcome.metadata(display.name = 'Secondary Diagnosis (Asymptomatic Disease) > Miaclassified as EL',
                                                                    description = 'Number of Individuals with Asymptomatic Secondary Syphilis Miaclassified as EL in the Past Year',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Cases',
                                                                    units = 'cases',
                                                                    singular.unit = 'case'),
                         scale='non.negative.number',
                         keep.dimensions = c('location','age','race','sex')
)
### PS diagnosis (symptomatic disease)----
# only dose with symptomatic disease are correctly diagnosed as PS
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = 'diagnosis.ps',
                         value = expression(diagnosis.primary.symptomatic + diagnosis.secondary.symptomatic),
                         outcome.metadata = create.outcome.metadata(display.name = 'Primary & Secondary Diagnosis (Symptomatic Disease)',
                                                                    description = 'Number of Individuals with a Diagnosis of Primary and Secondary (Symptomatic) Syphilis in the Past Year',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Cases',
                                                                    units = 'cases',
                                                                    singular.unit = 'case'),
                         scale='non.negative.number', 
                         corresponding.data.outcome = 'ps.syphilis.diagnoses',
                         keep.dimensions = c('location','age','race','sex')
)
### PS diagnosis (among Male) ----
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = 'diagnosis.ps.among.male',
                         value = expression(diagnosis.ps),
                         subset.dimension.values = list(sex=c("heterosexual_male", "msm")),  
                         outcome.metadata = create.outcome.metadata(display.name = 'Primary & Secondary Diagnosis (Symptomatic Disease) among Male',
                                                                    description = 'Number of Males with a Diagnosis of Primary and Secondary (Symptomatic) Syphilis in the Past Year',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Cases',
                                                                    units = 'cases',
                                                                    singular.unit = 'case'),
                         scale='non.negative.number',
                         corresponding.data.outcome = 'ps.syphilis.diagnoses.among.male', # check if changed
                         keep.dimensions = 'location'
)
### PS diagnosis among MSM, unstratified  ----
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = 'diagnosis.ps.among.msm',
                         value = expression(diagnosis.ps),
                         subset.dimension.values = list(sex="msm"),
                         outcome.metadata = create.outcome.metadata(display.name = 'Primary & Secondary Diagnosis (Symptomatic Disease) Among MSM',
                                                                    description = 'Number of MSM with a Diagnosis of Primary and Secondary (Symptomatic) Syphilis in the Past Year',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Cases',
                                                                    units = 'cases',
                                                                    singular.unit = 'case'),
                         scale='non.negative.number',
                         corresponding.data.outcome = 'ps.syphilis.diagnoses.among.msm', # check if changed
                         keep.dimensions = 'location'
)
### Proportion of PS diagnosis for male among MSM, unstratified ----
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name='prop.male.ps.diag.among.msm',
                         value=expression(diagnosis.ps.among.msm/diagnosis.ps.among.male),
                         denominator.outcome = 'diagnosis.ps.among.male',
                         outcome.metadata = create.outcome.metadata(display.name = 'Proportion Male Primary and Secondary (Symptomatic Disease) Among MSM',
                                                                    description = 'Proportion of Male Diagnosis of Primary and Secondary (Symptomatic Disease) That is Among MSM',
                                                                    scale = 'proportion',
                                                                    axis.name = 'Proportion',
                                                                    units = 'percent',
                                                                    singular.unit = 'percent'),
                         corresponding.data.outcome = 'prop.male.ps.diag.among.msm',
                         keep.dimensions =  "location"
)

### Rate of diagnosis among MSM ----
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name='ps.diag.rate.among.msm',
                         value=expression(diagnosis.ps.among.msm/population.msm),
                         denominator.outcome = 'population.msm',
                         outcome.metadata = create.outcome.metadata(display.name = 'Rate of Primary & Secondary (Symptomatic Disease) Among MSM Divided by MSM Population',
                                                                    description = 'Rate of Primary & Secondary (Symptomatic Disease) Among MSM Divided by MSM Population',
                                                                    scale = 'proportion', # had to for nested?
                                                                    axis.name = 'Proportion',
                                                                    display.as.percent = F,
                                                                    units = 'cases per person',
                                                                    singular.unit = 'case per person'),
                         corresponding.data.outcome = 'ps.diag.rate.among.msm',
                         keep.dimensions =  "location"
)

###---- ** Early Latent Syphilis ----
# Just counting those in early stage 
#### 1- true EL ----
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = 'diagnosis.el.true', #all those truely in EL stage 
                         value = expression(diagnosis.total),
                         subset.dimension.values = list(stage='early.latent'),  
                         outcome.metadata = create.outcome.metadata(display.name = 'True EL Diagnosis: those truely in the EL stage', 
                                                                    description = 'Number of Individuals with EL in the Past Year',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Cases',
                                                                    units = 'cases',
                                                                    singular.unit = 'case'),
                         scale='non.negative.number',
                         keep.dimensions = c('location','age','race','sex') 
)
#### 2-True EL + Asym PS ----
# adding those in PS stages who are not symptomatic 
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = 'diagnosis.el1',
                         value = expression(diagnosis.el.true + diagnosis.primary.asymptomatic+ diagnosis.secondary.asymptomatic),
                         # subset.dimension.values = list(stage='early.latent'),  
                         outcome.metadata = create.outcome.metadata(display.name = 'Est. EL Diagnosis: those in the EL stage + Asym PS cases',
                                                                    description = 'Number of Individuals with with EL & Asym PS in the Past Year',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Cases',
                                                                    units = 'cases',
                                                                    singular.unit = 'case'),
                         scale='non.negative.number',
                         keep.dimensions = c('location','age','race','sex') 
)
#### 3-Late Latent Syphilis: True Estimate  ----
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = 'diagnosis.ll.true', 
                         value = expression(diagnosis.total),
                         subset.dimension.values = list(stage='late.latent'),
                         outcome.metadata = create.outcome.metadata(display.name = 'True LL Diagnosis: those truely in the LL stage', 
                                                                    description = 'Number of Individuals with LL in the Past Year',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Cases',
                                                                    units = 'cases',
                                                                    singular.unit = 'case'),
                         scale='non.negative.number',
                         keep.dimensions = c('location','age','race','sex') 
                         )
### Early Latent Syphilis: Misclassified Estimate reported <used in calibration> ----
# miss classified by including asymptomatic, PS cases, and mixing with late late cases
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = 'diagnosis.el.misclassified',
                         value = expression(diagnosis.el1 *(1-fraction.el.misclassified.ll) + 
                                                diagnosis.ll.true * fraction.ll.misclassified.el),
                         outcome.metadata = create.outcome.metadata(display.name = 'Misclassified EL Diagnosis',
                                                                    description = 'Number of Individuals with a Diagnosis of Early Latent Syphilis (including misclassification) in the Past Year',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Cases',
                                                                    units = 'cases',
                                                                    singular.unit = 'case'),
                         force.dim.names.to.keep.dimensions = T,
                         scale='non.negative.number',
                         corresponding.data.outcome = 'early.syphilis.diagnoses',
                         keep.dimensions = c('location','age','race','sex') 
)
### Late Latent Syphilis: Misclassified Estimate in the model ----
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = 'diagnosis.ll.misclassified',
                         value = expression( diagnosis.ll.true *(1- fraction.ll.misclassified.el) + 
                                                 diagnosis.el1 * fraction.el.misclassified.ll),
                         outcome.metadata = create.outcome.metadata(display.name = 'Misclassified LL Diagnosis',
                                                                    description = 'Number of Individuals with a Diagnosis of Late Latent Syphilis (including misclassification) in the Past Year',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Cases',
                                                                    units = 'cases',
                                                                    singular.unit = 'case'),
                         scale='non.negative.number',
                         keep.dimensions = c('location','age','race','sex') 
)
###---- ** Tertiary Diagnosis  ----
# (all cases are symptomatic: no misclassification)
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = 'diagnosis.tertiary',
                         value = expression(diagnosis.total),
                         subset.dimension.values = list(stage=c('tertiary')),
                         outcome.metadata = create.outcome.metadata(display.name = 'Number of Individuals with a Diagnosis of Tertiary Syphilis in the Past Year',
                                                                    description = 'Number of Individuals with a Diagnosis of Tertiary Syphilis in the Past Year',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Cases',
                                                                    units = 'cases',
                                                                    singular.unit = 'case'),
                         scale='non.negative.number',
                         keep.dimensions = c('location','age','race','sex') 
) 

###---- ** CNS diagnosis  ----
#(all cases are symptomatic: no misclassification)
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = 'diagnosis.cns',
                         value = expression(diagnosis.total),
                         subset.dimension.values = list(stage=c('cns')),
                         outcome.metadata = create.outcome.metadata(display.name = 'Number of Individuals with a Diagnosis of CNS Syphilis in the Past Year',
                                                                    description = 'Number of Individuals with a Diagnosis of CNS Syphilis in the Past Year',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Cases',
                                                                    units = 'cases',
                                                                    singular.unit = 'case'),
                         scale='non.negative.number',
                         corresponding.data.outcome = 'cns.syphilis.diagnoses', 
                         keep.dimensions = c('location','age','race','sex') 
) 
### Late Syphilis True ----
# (including LL, Tertirary and CNS): True Estimate
# track.cumulative.outcome(SHIELD.SPECIFICATION,
#                          name = 'diagnosis.late.true', 
#                          value = expression(diagnosis.total),
#                          subset.dimension.values = list(stage='late.stages'),
#                          outcome.metadata = create.outcome.metadata(display.name = 'Late (true) Diagnosis',# 'Number of Individuals with a Diagnosis of Late Stage (Late Latent, Tertiary or CNS) Syphilis in the Past Year',
#                                                                     description = 'Number of Individuals with a Diagnosis of Late Stage (Late Latent, Tertiary or CNS) Syphilis in the Past Year',
#                                                                     scale = 'non.negative.number',
#                                                                     axis.name = 'Cases',
#                                                                     units = 'cases',
#                                                                     singular.unit = 'case'),
#                          scale='non.negative.number',
#                          corresponding.data.outcome = 'unknown.duration.or.late.syphilis.diagnoses', 
#                          keep.dimensions = c('location','age','race','sex')
# )

### Late Syphilis Misclassified (LL+tertiary+cns) <used in calibration> ----
# (including LL, Tertirary and CNS): Misclassified Estimate reported 
track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = 'diagnosis.late.misclassified',
                         value = expression(diagnosis.ll.misclassified +diagnosis.tertiary+diagnosis.cns),
                         outcome.metadata = create.outcome.metadata(display.name = 'Late (misclass) Diagnosis',# 'Number of Individuals with a Diagnosis of Late (Late Latent, Tertiary or CNS) Syphilis (including Misclassification) in the Past Year',
                                                                    description = 'Number of Individuals with a Diagnosis of Late (Late Latent, Tertiary or CNS) Syphilis (including Misclassification) in the Past Year',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Cases',
                                                                    units = 'cases',
                                                                    singular.unit = 'case'),
                         scale='non.negative.number',
                         corresponding.data.outcome = 'unknown.duration.or.late.syphilis.diagnoses',
                         keep.dimensions = c('location','age','race','sex') 
)

### Congenital Diagnoses -----
track.dynamic.outcome(SHIELD.SPECIFICATION,
                      name='diagnosis.congenital',
                      groups = 'infected',
                      subset.dimension.values = list(sex='female',age=FERTILE.AGES),
                      outcome.metadata = create.outcome.metadata(display.name = 'Number of Congenital Syphilis Diagnosis in the Past Year',
                                                                 description = 'Number of Congenital Syphilis Diagnosis in the Past Year',
                                                                 scale = 'non.negative.number',
                                                                 axis.name = 'Persons',
                                                                 units = 'persons',
                                                                 singular.unit = 'person'),
                      scale='non.negative.number',
                      multiply.by = expression(
                          prob.vertical.transmission.by.stage * 
                              B.MODEL.PRENATAL.AND.CS * (
                                  #prp of infected pregnant women whp pass on congenital syphilis to newborn
                                  prp.prenatal.care.first.trimester * rr.congenital.syphilis.prenatal.care.first.trimester +
                                      prp.prenatal.care.second.trimester * rr.congenital.syphilis.prenatal.care.second.trimester  +
                                      prp.prenatal.care.third.trimester * rr.congenital.syphilis.prenatal.care.third.trimester +
                                      prp.no.prenatal.care * rr.congenital.syphilis.no.prenatal.care    
                              ) ), 
                      dynamic.quantity.name = 'births.from',  #model has an internal definition for births  #births from is conditional on parent's characteristics
                      corresponding.data.outcome = 'congenital.syphilis.diagnoses' ,
                      keep.dimensions = c('location') #collapse on stage and continuum for infected and on profile as well
)

track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = 'proportion.births.congenital',
                         value = 'diagnosis.congenital',
                         value.is.numerator = T,
                         denominator.outcome = 'births.from',
                         outcome.metadata = create.outcome.metadata(display.name = 'Proportion of Congenital Syphilis Diagnosis in the Past Year',
                                                                    description = 'Proportion of Congenital Syphilis Diagnosis in the Past Year',
                                                                    scale = 'proportion',
                                                                    axis.name = 'proportion',
                                                                    units = 'percent',
                                                                    singular.unit = 'percent'),
                         corresponding.data.outcome = "proportion.of.congenital.syphilis.births",
                         keep.dimensions = c('location') #collapse on stage and continuum for infected and on profile as well
)

##---- Prenatal.care.coverage.by trimester ---- 
track.integrated.outcome(SHIELD.SPECIFICATION,
                         name = 'prp.prenatal.care.first.trimester',
                         value.to.integrate = "prp.prenatal.care.first.trimester", #the number of births are also time varying but here we are approximating
                         multiply.by = "B.MODEL.PRENATAL.AND.CS",
                         denominator.outcome = "births.from", #or we can define pregnancies= births /births
                         subset.dimension.values = list(sex='female',age=FERTILE.AGES),
                         outcome.metadata = create.outcome.metadata(display.name = 'Proportion of Births Starting Prenatal Care in the First Trimester',
                                                                    description = 'Proportion of Births Starting Prenatal Care in the First Trimester',
                                                                    scale = 'proportion',
                                                                    axis.name = 'Proportion',
                                                                    units = 'proportion',
                                                                    singular.unit = 'proportion'),
                         keep.dimensions = c('location','age','race'),
                         corresponding.data.outcome ="prenatal.care.initiation.first.trimester"
)
track.integrated.outcome(SHIELD.SPECIFICATION,
                         name = 'prp.prenatal.care.second.trimester',
                         value.to.integrate = "prp.prenatal.care.second.trimester",
                         multiply.by = "B.MODEL.PRENATAL.AND.CS",
                         denominator.outcome = "births.from",  
                         subset.dimension.values = list(sex='female',age=FERTILE.AGES),
                         outcome.metadata = create.outcome.metadata(display.name = 'Proportion of Births Starting Prenatal Care in the Second Trimester',
                                                                    description = 'Proportion of Births Starting Prenatal Care in the Second Trimester',
                                                                    scale = 'proportion',
                                                                    axis.name = 'Proportion',
                                                                    units = 'proportion',
                                                                    singular.unit = 'proportion'),
                         keep.dimensions = c('location','age','race'),
                         corresponding.data.outcome ="prenatal.care.initiation.second.trimester"
)                  
track.integrated.outcome(SHIELD.SPECIFICATION,
                         name = 'prp.prenatal.care.third.trimester',
                         value.to.integrate = "prp.prenatal.care.third.trimester",
                         multiply.by = "B.MODEL.PRENATAL.AND.CS",
                         denominator.outcome = "births.from",  
                         subset.dimension.values = list(sex='female',age=FERTILE.AGES),
                         outcome.metadata = create.outcome.metadata(display.name = 'Proportion of Births Starting Prenatal Care in the Third Trimester',
                                                                    description = 'Proportion of Births Starting Prenatal Care in the Third Trimester',
                                                                    scale = 'proportion',
                                                                    axis.name = 'Proportion',
                                                                    units = 'proportion',
                                                                    singular.unit = 'proportion'),
                         keep.dimensions = c('location','age','race'),
                         corresponding.data.outcome ="prenatal.care.initiation.third.trimester")  
track.integrated.outcome(SHIELD.SPECIFICATION,
                         name = 'prp.no.prenatal.care',
                         value.to.integrate = "prp.no.prenatal.care",
                         multiply.by = "B.MODEL.PRENATAL.AND.CS",
                         denominator.outcome = "births.from",  
                         subset.dimension.values = list(sex='female',age=FERTILE.AGES),
                         outcome.metadata = create.outcome.metadata(display.name = 'Proportion of Births with No Prenatal Care',
                                                                    description = 'Proportion of Births with No Prenatal Care',
                                                                    scale = 'proportion',
                                                                    axis.name = 'Proportion',
                                                                    units = 'proportion',
                                                                    singular.unit = 'proportion'),
                         keep.dimensions = c('location','age','race'),
                         corresponding.data.outcome ="no.prenatal.care"
)  
##---- Syphilis Treatment Initiations ----
## Immediate, Delayed and emperical treatment
track.dynamic.outcome(SHIELD.SPECIFICATION,
                      name = 'treatment',
                      outcome.metadata = create.outcome.metadata(display.name = 'Treatments', #
                                                                 description = 'Number of Individuals Receiving Treatment in the Past Year',
                                                                 scale = 'non.negative.number',
                                                                 axis.name = 'Cases',
                                                                 units = 'cases',
                                                                 singular.unit = 'case'),
                      scale='non.negative.number',
                      dynamic.quantity.name = 'remission.from', #where they come from
                      keep.dimensions = c('location','age','race','sex','stage')
)

track.dynamic.outcome(SHIELD.SPECIFICATION,
                      name = 'emperical.treatment',
                      outcome.metadata = create.outcome.metadata(display.name = 'Emperical Trt',# 'Number of Individuals Emperically Treated in the Past Year',
                                                                 description = 'Number of Individuals Emperically Treated in the Past Year',
                                                                 scale = 'non.negative.number',
                                                                 axis.name = 'Cases',
                                                                 units = 'cases',
                                                                 singular.unit = 'case'),
                      scale='non.negative.number',
                      dynamic.quantity.name = 'remission.from', 
                      # corresponding.data.outcome = 'total.syphilis.diagnoses'  , #<just for comparison>
                      exclude.tags = c('remission.treated.immediately','remission.treated.after.delay'), #excluding those with immediate and delayed treatment post-diagnosis
                      keep.dimensions = c('location','age','race','sex','stage') #have to keep these dimensions because they're used for ps and other stages below
)

## Doxy-PEP treatment ----
track.integrated.outcome(SHIELD.SPECIFICATION,
                         name = "doxy.uptake",
                         outcome.metadata = create.outcome.metadata(display.name = 'Doxy-PEP Uptake',
                                                                    description = 'Number of Eligible MSM Starting Doxy-PEP in a Year',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Persons',
                                                                    units = 'persons',
                                                                    singular.unit = 'person'),
                         value.to.integrate = "point.population",
                         multiply.by = "doxy.uptake.times.eligibility",
                         keep.dimensions = c("location", "age", "race", "sex"),
                         subset.dimension.values = list(sex = "msm", age= SEXUAL.ACTIVITY.AGES)
                         )  

track.integrated.outcome(SHIELD.SPECIFICATION,
                         name = "doxy.coverage",
                         outcome.metadata = create.outcome.metadata(display.name = 'Doxy-PEP Coverage',
                                                                    description = 'Number of Eligible MSM Using Doxy-PEP in a Year',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Persons',
                                                                    units = 'persons',
                                                                    singular.unit = 'person'),
                         value.to.integrate = "point.population",
                         multiply.by = "doxy.coverage.times.eligibility",
                         keep.dimensions = c("location", "age", "race", "sex"),
                         subset.dimension.values = list(sex = "msm", age= SEXUAL.ACTIVITY.AGES)
                         )

track.integrated.outcome(SHIELD.SPECIFICATION,
                         name = "population.doxy.eligible",
                         outcome.metadata = create.outcome.metadata(display.name = 'Doxy-PEP Eligible Population',
                                                                    description = 'Number of MSM Eligible for Doxy-PEP',
                                                                    scale = 'non.negative.number',
                                                                    axis.name = 'Persons',
                                                                    units = 'persons',
                                                                    singular.unit = 'person'),
                         value.to.integrate = "point.population",
                         multiply.by = "doxy.eligibility",
                         keep.dimensions = c("location", "age", "race"),
                         subset.dimension.values = list(sex = "msm", age = SEXUAL.ACTIVITY.AGES)
                         )

track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = "prop.doxy.uptake",
                         value = expression(doxy.uptake / population.doxy.eligible),
                         denominator.outcome = 'population.doxy.eligible',
                         outcome.metadata = create.outcome.metadata(display.name = 'Proportion Starting Doxy-PEP',
                                                                    description = 'Proportion of Eligible MSM Starting Doxy-PEP in a Year',
                                                                    scale = 'proportion',
                                                                    axis.name = 'Proportion',
                                                                    units = '%',
                                                                    singular.unit = '%'),
                         keep.dimensions = c("location", "age", "race")
                         )

track.cumulative.outcome(SHIELD.SPECIFICATION,
                         name = "prop.doxy.coverage",
                         value = expression(doxy.coverage / population.doxy.eligible),
                         denominator.outcome = 'population.doxy.eligible',
                         outcome.metadata = create.outcome.metadata(display.name = 'Proportion Using Doxy-PEP',
                                                                    description = 'Proportion of Eligible MSM Using Doxy-PEP',
                                                                    scale = 'proportion',
                                                                    axis.name = 'Proportion',
                                                                    units = '%',
                                                                    singular.unit = '%'),
                         keep.dimensions = c("location", "age", "race")
                         )

# track.cumulative.outcome(SHIELD.SPECIFICATION,
#                          name = 'prop.sexual.susceptibile',
#                          value = expression(sexual.susceptibility * population),
#                          denominator.outcome = 'population',
#                          keep.dimensions = c('location','sex'),
#                          outcome.metadata = create.outcome.metadata(
#                              display.name = 'Fraction Sexual Susceptibile',
#                              description = 'Should be <100% for MSM only when Doxy-PEP active',
#                              scale = 'proportion', 
#                              axis.name = 'Susceptibility',
#                              units = '%',
#                              singular.unit = '%'
#                          )
# )


##** REGISTER THE SPECIFICATION ----
register.model.specification(SHIELD.SPECIFICATION)
# The data managers the specification's functions read, by their names in the
# session's data binding (R/shield_data_managers.R)
if (exists("declare.data.managers", mode = "function"))
    declare.data.managers(SHIELD.SPECIFICATION, c("census", "syphilis"))
#

register.calibrated.parameters.for.version('shield',
                                           distribution = SHIELD.FULL.PARAMETERS.PRIOR,
                                           apply.function = SHIELD.APPLY.PARAMETERS.FN,
                                           sampling.blocks = SHIELD.FULL.PARAMETERS.SAMPLING.BLOCKS,
                                           calibrate.to.year = 2030,
                                           join.with.previous.version = F)
print('Calibration parameters registered for DEMOGRAPHIC model')


print('SHIELD specification sourced successfully!')
cat('*** Shield_specification.R completed! ***\n')


#next steps ----
# miscarriages due to untreated syphilis
# deaths among infants born with congenital syphilis?
# syphilis deaths (tertiary)
# Emigration from US total 

#'@Todd: we have modeled prenatal care coverage for congenital syphilis diagnosis, but we havent counted those new diagnosis and treatments that result for mothers 
#'@Todd: how can we adjust the population size before 2010?
#'@Todd: removing excess compartments/outcomes to speed up
#'
#'
#'@PK: check parameterization: prop immediate diagnosis
#'@PK: check parameterization: prop symptomatic women 