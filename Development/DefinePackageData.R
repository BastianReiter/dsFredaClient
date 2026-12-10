
library(dplyr)
library(readxl)
library(usethis)


#===============================================================================
# Meta Data transported from dsCCPhos package
#===============================================================================

# Objects <- c("Meta.Tables",
#              "Meta.Features",
#              "Meta.Values",
#              "Proc.EventFeatures",
#              "Proc.TableNormalization",
#              "Set.FeatureObligations",
#              "Set.FeatureTracking",
#              "Set.DataHarmonization",
#              "Set.TransformativeExpressions",
#              "Set.Dictionary",
#              "Set.FuzzyStringMatching")
#
# for (objectname in Objects)
# {
#     Object <- eval(parse(text = paste0("dsCCPhos::", objectname)))
#
#     assign(x = objectname,
#            value = Object)
#
#     # Save data in .rda-file and make it part of the package
#     do.call(use_data, list(as.name(objectname), overwrite = TRUE))
# }


#===============================================================================
# Define Site requirements that are checked before running of CCPhos functions
#===============================================================================

Set.SiteRequirements <- list(#--- Data frame containing names of required packages ---
                                RequiredPackages = data.frame(PackageName = character()) %>%
                                                        add_row(PackageName = "dsBase") %>%
                                                        add_row(PackageName = "dsFreda"),
                                #--- Data frame containing names and types of required functions ---
                                RequiredFunctions = data.frame(FunctionName = character(),
                                                               FunctionType = character()) %>%
                                                        add_row(FunctionName = "GetReportingObjectDS", FunctionType = "aggregate") %>%
                                                        add_row(FunctionName = "EnrichDataDS", FunctionType = "assign") %>%
                                                        add_row(FunctionName = "RefineDataDS", FunctionType = "assign") %>%
                                                        add_row(FunctionName = "ExtractFromListDS", FunctionType = "assign"))

# Save data in .rda-file and make it part of package
use_data(Set.SiteRequirements, overwrite = TRUE)


#===============================================================================
# DataSHIELD Client-side default settings
#===============================================================================

Set.DSSettings <- list(DS.async = TRUE)

use_data(Set.DSSettings, overwrite = TRUE)


#===============================================================================
# Template data frame: Site specifications
#===============================================================================

# Initiate tibble that holds credentials of participating Sites
SiteSpecifications <- tibble(SiteName = character(),
                             URL = character(),
                             ProjectName = character(),
                             Token = character())

# Add site "Sissy"
SiteSpecifications <- add_row(SiteSpecifications,
                              SiteName = "Sissi",
                              URL = "https://Sissi/",
                              ProjectName = "Project",
                              Token = "1234567890")

# Save data in .rda-file and make it part of package
usethis::use_data(SiteSpecifications, overwrite = TRUE)


#===============================================================================
# Module Register
#===============================================================================

Meta.Modules <- list(CCP = "dsCCPhosClient",
                     P21 = "dsFredaP21Client")

use_data(Meta.Modules, overwrite = TRUE)


#===============================================================================
# Data from dsFreda
#===============================================================================

FredaColors <- dsFreda::FredaColors
FredaAlphaPalettes <- dsFreda::FredaAlphaPalettes

use_data(FredaColors, overwrite = TRUE)
use_data(FredaAlphaPalettes, overwrite = TRUE)
