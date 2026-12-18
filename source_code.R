
source('../jheem_analyses/use_jheem2_package_setting.R')

# The file to source to load all necessary packages, cached data, code

library(locations)
library(distributions)

source('../jheem_analyses/commoncode/cache_manager.R')


# This 'source' call is equivalent to loading the jheem2 package

# Make sure that the jheem2 version is up-to-date
# library(jheem2)
if (USE.JHEEM2.PACKAGE)
    library(jheem2)
if (!USE.JHEEM2.PACKAGE)
    source('../jheem2/R/tests/source_jheem2_package.R')

clear.all.managers()
source('../jheem_analyses/commoncode/file_paths.R')
set.jheem.root.directory(ROOT.DIR)

# Set up file paths
# Load the data managers, at the releases the analysis's data_managers.csv names. An analysis
# names its own csv by setting HIV.DATA.MANAGERS.CSV before sourcing this file (EHE26 does);
# otherwise it is applications/EHE/data_managers.csv.
source('../jheem_analyses/commoncode/declared_data_managers.R')
if (!exists('HIV.DATA.MANAGERS.CSV'))
    HIV.DATA.MANAGERS.CSV = '../jheem_analyses/applications/EHE/data_managers.csv'
if (!file.exists(HIV.DATA.MANAGERS.CSV))
    stop("Cannot find '", HIV.DATA.MANAGERS.CSV, "', which HIV.DATA.MANAGERS.CSV names")
HIV.DATA.MANAGERS = declared.data.managers(HIV.DATA.MANAGERS.CSV,
                                           files = c('hiv-surveillance' = 'surveillance.manager.rdata',
                                                     'census' = 'census.manager.rdata'),
                                           latest.aliases = T)
if (!exists('SURVEILLANCE.MANAGER'))
{
    cat("Loading Surveillance Manager (may take a minute or two)...")
    SURVEILLANCE.MANAGER = load.data.manager.from.cache('surveillance.manager.rdata', set.as.default=T,
                                                        release.tag=HIV.DATA.MANAGERS[['hiv-surveillance']])
    cat("Done!\n")
} else
    check.loaded.data.manager(SURVEILLANCE.MANAGER, 'SURVEILLANCE.MANAGER', HIV.DATA.MANAGERS[['hiv-surveillance']],
                              file='surveillance.manager.rdata')
  

if (!exists('CENSUS.MANAGER'))
{
    cat("Loading Census Manager (may take a minute or two)...")
    CENSUS.MANAGER = load.data.manager.from.cache('census.manager.rdata', set.as.default=F,
                                                  release.tag=HIV.DATA.MANAGERS[['census']])
    cat("Done!\n")
} else
    check.loaded.data.manager(CENSUS.MANAGER, 'CENSUS.MANAGER', HIV.DATA.MANAGERS[['census']],
                              file='census.manager.rdata')
  

# Load the data - this will eventually be replaced with jheem2's native data manager
#if (!exists('ALL.DATA.MANAGERS'))
#    load(file.path(JHEEM.CACHE.DIR, 'ALL.DATA.MANAGERS.Rdata'))
#if (!exists('DEFAULT.LOCALE.MAPPING'))
#    load(file.path(JHEEM.CACHE.DIR, 'DEFAULT.LOCALE.MAPPING.Rdata'))
#if (!exists('msa.surveillance'))
#    load(file.path(JHEEM.CACHE.DIR, 'msa.surveillance.Rdata'))
#if (!exists('national.surveillance'))
#  load(file.path(JHEEM.CACHE.DIR, 'national.surveillance.Rdata'))


# These supporting files are hold-overs from the previous version, and will eventually need to be replaced
#source('../jheem_analyses/data_managers/census_manager.R')
#source('../jheem_analyses/data_managers/prep_manager_2.R')
#source('../jheem_analyses/data_managers/continuum_manager_3.R')
#source('../jheem_analyses/data_managers/idu_manager.R')
#source('../jheem_analyses/data_managers/locale_mappings.R')
#source('../jheem_analyses/data_managers/hiv_surveillance_manager.R')
#source('../jheem_analyses/data_managers/mortality_manager.R')
#source('../jheem_analyses/data_managers/natality_manager.R')
#source('../jheem_analyses/data_managers/pairing_manager.R')

# These are the real supporting files that will be in the final version

# Input Managers
source('../jheem_analyses/input_managers/input_helpers.R')
source('../jheem_analyses/input_managers/covid_mobility_manager.R')
source('../jheem_analyses/input_managers/covid_input_manager.R')
source('../jheem_analyses/input_managers/idu_input_manager.R')
source('../jheem_analyses/input_managers/prep_input_manager.R')
source('../jheem_analyses/input_managers/pairing_input_manager.R')
source('../jheem_analyses/input_managers/continuum_input_manager.R')
source('../jheem_analyses/input_managers/idu_sexual_oes.R')

# For the EHE version
source('../jheem_analyses/applications/EHE/ehe_base_parameters.R')
source('../jheem_analyses/applications/EHE/ehe_specification_helpers.R')
source('../jheem_analyses/applications/EHE/ehe_ontology_mappings.R')
source('../jheem_analyses/applications/EHE/ehe_sampled_parameters.R')

# General
source('../jheem_analyses/commoncode/target_populations.R')
source('../jheem_analyses/commoncode/age_mappings.R')
source('../jheem_analyses/commoncode/cache_object_for_version_functions.R')
source('../jheem_analyses/commoncode/logitnorm_helpers.R')

# Data Loads
load(file.path(JHEEM.CACHE.DIR, 'google_mobility_data.Rdata'))
