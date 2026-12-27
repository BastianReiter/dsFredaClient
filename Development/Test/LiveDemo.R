
#===============================================================================
#   - Virtual DataSHIELD infrastructure for testing purposes -
#===============================================================================

# Install newest base DataSHIELD packages
#-------------------------------------------------------------------------------
pak::pak("datashield/dsBase")
pak::pak("datashield/dsBaseClient")

# Install own DataSHIELD packages
#-------------------------------------------------------------------------------
pak::pak("BastianReiter/dsCCPhos")
pak::pak("BastianReiter/dsCCPhosClient")
pak::pak("BastianReiter/FredaGUI")

# Install additional Datashield-packages
#-------------------------------------------------------------------------------
install.packages("dsTidyverse")
install.packages("dsTidyverseClient")


#===============================================================================
# Load required packages
#===============================================================================

library(dsFredaClient)
library(dsTidyverseClient)
library(dsBaseClient)
library(resourcer)

# Print DataSHIELD errors right away
options(datashield.errors.print = TRUE)


#===============================================================================
# Establish Connections to virtual Site servers using dsCCPhosClient::ConnectToVirtualCCP()
#===============================================================================

TestData <- readRDS("../Data/CCP/CCPTestData2026.rds")

CCPConnections <- dsCCPhosClient::ConnectToVirtualCCP(CCPData = TestData,
                                                      AddedDsPackages = "dsTidyverse",
                                                      NumberOfSites = 3,
                                                      NumberOfPatientsPerSite = 1000)

#===============================================================================
# Check Site requirements using dsCCPhosClient::CheckSiteRequirements()
#===============================================================================

dsCCPhosClient::CheckSiteRequirements()


#===============================================================================
# Load Source Data Set (SDS) from Opal data base to R sessions on Site servers
#===============================================================================

dsCCPhosClient::CCP.LoadSourceDataSet(SiteSpecifications = NULL)


#===============================================================================
# Optionally: Draw random sample from Source Data Set on Site servers
#===============================================================================

# dsCCPhosClient::ds.CCP.DrawSample(SourceDataSetName = "CCP.SourceDataSet",
#                                   SampleSize = 500,
#                                   SampleName = "SDSSample")

#===============================================================================
# Transform Source Data Set (SDS) into Refined Data Set (RDS)
#===============================================================================

# Transform Source Data Set (SDS) into Refined Data Set (RDS) (using default settings)
ds.RefineData(SourceDataSetName = "CCP.SourceDataSet",
              FREDAModulePointer = "dsCCPhos::FREDAModule.CCP",
              OutputName = "CCP.RefinementOutput")




dsFredaGUI::ds.Widget.DataSetCheck(SDSCheckData = ds.GetDataSetCheck(DataSetName = "CCP.SourceDataSet",
                                                                     FREDAModulePointer = "dsCCPhos::FREDAModule.CCP",
                                                                     Stage = "Source"),
                                   RDSCheckData = ds.GetDataSetCheck(DataSetName = "CCP.RefinedDataSet",
                                                                     FREDAModulePointer = "dsCCPhos::FREDAModule.CCP",
                                                                     Stage = "Refined"))

dsFredaGUI::ds.Widget.RefinementReport(RefinementReport = ds.GetRefinementReport(FREDAModulePointer = "dsCCPhos::FREDAModule.CCP"))



dsFredaGUI::ds.Widget.SiteExplorer()


ds.GetObjectMetaData(ObjectName = "CCP.RDS.Diagnosis")

Test <- dsFredaClient::ExploreFeature(TableName = "CCP.SDS.Diagnosis",
                       FeatureName = "LocalizationSide")









#===============================================================================
# Transform Refined Data Set (RDS) into Enriched Data Set (EDS)
#===============================================================================

# Run ds.EnrichData
dsCCPhosClient::ds.CCP.EnrichData(RefinedDataSetName = "CCP.RefinedDataSet",
                                  MetaDataKey = "26e007815c68f4b3dbb5f9c0c218eb505a3ea1c485e96659",
                                  OutputName = "CCP.EnrichmentOutput")

EDSTableCheck <- ds.GetDataSetCheck(DataSetName = "EnrichedDataSet")




#===============================================================================
# Get overview of objects in Site server workspaces
#===============================================================================
# - Using dsCCPhosClient::GetSiteWorkspaceInfo() and dsCCPhosClient::ds.GetObjectMetaData()
#-------------------------------------------------------------------------------

# Collect comprehensive information about all workspace objects
SiteWorkspaceInfo <- GetSiteWorkspaceInfo()

# Overview of all objects in Site server R sessions
View(SiteWorkspaceInfo$Overview$All)

# Detailed meta data of a particular object (also part of SiteWorkspaceInfo)
ObjectMetaData <- ds.GetObjectMetaData(ObjectName = "RDS_Patient")

# Explore Object meta data: Structural overview
View(ObjectMetaData$SiteA$Structure)

# Get type of feature 'PatientID'
ObjectMetaData$FirstEligible$DataTypes["PatientID"]


#===============================================================================
# Process EDS tables
#===============================================================================


# dsTidyverse
# ds.filter(df.name = "EDS_Patient",
#           tidy_expr = list(CountDiagnoses == 1),
#           newobj = "EDS_Patient_OneDiagnosis")
#
#
# ds.filter(df.name = "EDS_Patient",
#           tidy_expr = list(Gender == "Female"),
#           newobj = "EDS_Patient_OneDiagnosis")




Messages <- ds.JoinTables(TableNameA = "CCP.EDS.Patient",
                          TableNameB = "CCP.EDS.Diagnosis",
                          ByStatement = "PatientID",
                          OutputName = "AnalysisDataSet")



#===============================================================================
# Data Exploration
#===============================================================================

CohortDescription <- ds.GetCohortDescription(DataSetName = "EnrichedDataSet",
                                             CCPDataSetType = "EDS")


# Transform data into display-friendly time series tables using auxiliary function 'DisplayTimeSeries()'
PatientCount_TimeSeries <- DisplayTimeSeries(TimeSeriesData = CohortDescription$CohortSize_OverTime,
                                             TimePointFeature = DiagnosisYear,
                                             ValueFeature = PatientCount,
                                             GroupingFeature = Site,
                                             IncludeMissingTimePoints = TRUE)

Plot <- CohortDescription$CohortSize_OverTime %>%
            filter(Site != "All") %>%
            MakeColumnPlot(XFeature = DiagnosisYear,
                           YFeature = PatientCount,
                           GroupingFeature = Site)


Plot <- CohortDescription$GenderDistribution %>%
            filter(Site != "All") %>%
            MakeColumnPlot(XFeature = Gender,
                           YFeature = N,
                           GroupingFeature = Site)

Plot <- CohortDescription$AgeDistribution %>%
            filter(Site != "All") %>%
            MakeColumnPlot(XFeature = AgeGroup,
                           YFeature = N,
                           GroupingFeature = Site)




ds.GetSampleStatistics(TableName = "CCP.EDS.Diagnosis",
                       FeatureName = "PatientAgeAtDiagnosis",
                       GroupingFeatureName = "TNM.M",
                       DSConnections = CCPConnections)


ds.GetFrequencyTable(TableName = "CCP.EDS.Diagnosis",
                     FeatureName = "TNM.T",
                     GroupingFeatureName = "TNM.M",
                     DSConnections = CCPConnections)


#===============================================================================
# Perform exemplary analyses
#===============================================================================


Test <- ds.GetCrossTab(TableName = "EDS_Patient",
                       FeatureNames = c("Sex", "LastVitalStatus", "CountDiagnoses"),
                       RemoveNA = TRUE)

ds.MutateTable(TableName = "EDS_Diagnosis",
               MutateExpression = "UICCStageClassification = case_when(str_starts(TNM_T, '3') ~ 'III', .default = '<NA>')",
               OutputName = "TestUICC")


ds.names("TestUICC")


Test <- dsBaseClient::ds.corTest(x = "AnalysisDataSet$PatientAgeAtDiagnosis",
                                 y = "AnalysisDataSet$TimeDiagnosisToDeath")



#-------------------------------------------------------------------------------

Test <- ds.GetTTEModel(TableName = "AnalysisDataSet",
                       TimeFeature = "TimeFollowUp",
                       EventFeature = "IsDocumentedDeceased",
                       ModelType = "survfit",
                       CovariateA = "UICCStageCategory",
                       #CovariateB = "UICCStageCategory",
                       MinFollowUpTime = 20)

library(ggplot2)

Plot <- ggplot2::ggplot(Test$All, ggplot2::aes(x = time, y = surv, color = .data[["strata"]])) +
            ggplot2::geom_step() +
            ggplot2::theme_minimal() +
            ggplot2::labs(x = "Time", y = "Survival probability", color = "strata") +
            ggplot2::theme(legend.title = ggplot2::element_text(size = 10), legend.text = ggplot2::element_text(size = 10))



#-------------------------------------------------------------------------------


Test <- ds.GetFeatureInfo(TableName = "AnalysisDataSet",
                          FeatureName = "TNM_T")

Test <- ds.GetSampleStatistics(TableName = "AnalysisDataSet",
                               MetricFeatureName = "PatientAgeAtDiagnosis")

Test <- ds.GetFrequencyTable(TableName = "EDS_Diagnosis",
                             FeatureName = "TNM_T",
                             MaxNumberCategories = 20)

RelativeFrequencies <- Test$RelativeFrequencies %>%
                            mutate(across(-Site, ~ paste0("(", round(.x * 100, 0), "%)")))

TableData <- Test$AbsoluteFrequencies %>%
                  mutate(across(everything(), as.character)) %>%
                  bind_rows(RelativeFrequencies) %>%
                  group_by(Site) %>%
                      summarize(across(everything(), ~ paste0(.x, collapse = "  ")))


library(ggplot2)

PlotData <- Test$AbsoluteFrequencies %>%
                pivot_longer(cols = -Site,
                             names_to = "Value",
                             values_to = "AbsoluteFrequency") %>%
                filter(Site != "All")

Plot <- ggplot(data = as.data.frame(PlotData),
               mapping = aes(fill = Site,
                             x = Value,
                             y = AbsoluteFrequency)) +
            geom_bar(position = "stack",
                     stat = "identity")

Plot <- MakeColumnPlot(DataFrame = PlotData,
                       XFeature = Value,
                       YFeature = AbsoluteFrequency,
                       GroupingFeature = Site)



Test <- ExploreFeature(TableName = "AnalysisDataSet",
                       FeatureName = "TimeDiagnosisToDeath")




ds.GetObjectMetaData(ObjectName = "EnrichmentOutput")


ds.mean(x = "EDS_Patients$PatientAgeAtDiagnosis",
        datasources = CCPConnections)


MetaData_EDS_Patients <- ds.GetObjectMetaData(ObjectName = "EDS_Patients")

View(MetaData_EDS_Patients$SiteA$ContentOverview)


SampleStatistics <- ds.GetSampleStatistics(TableName = "EDS_Patients",
                                           MetricFeatureName = "PatientAgeAtDiagnosis")


TestPlot <- MakeBoxPlot(SampleStatistics = SampleStatistics,
                        AxisTitle_y = "Patient age at diagnosis",
                        FillPalette = c("All" = CCPhosColors$MediumGrey,
                                        "SiteA" = CCPhosColors$Primary,
                                        "SiteB" = CCPhosColors$Secondary,
                                        "SiteC" = CCPhosColors$Tertiary))

TestPlot


# dsSurvivalClient::ds.Surv(time = "EDS_Patients$TimeFollowUp",
#                           event = "EDS_Patients$IsDocumentedDeceased",
#                           objectname = "TestSurv",
#                           datasources = CCPConnections)
#
# dsSurvivalClient::ds.survfit(formula = 'TestSurv',
#                              object = "TestSurvfit")



#===============================================================================
# Log out from all Site servers
#===============================================================================

DSI::datashield.logout(CCPConnections)






# Generate synthetic data using package dsSynthetic (which in turn makes use of packages synthpop and simstudy)

# library(dsSyntheticClient)
#
# SyntheticData <- ds.syn(data = "Diagnosis")
#
#                         method = "cart",
#                         m = 1,
#                         seed = 123)
#
# SyntheticData <- SyntheticData$SiteTotal$Warning
#
#
# SyntheticData



#OpalDB_A <- dsCCPhos::MakeTestDB(CCPTestData_A)
#res_CCPTestData_A <- resourcer::newResource(name = "CCPTest")
#resourcer::PostgresResourceConnector$new()

# res_CCPTestData_A <- resourcer::newResource(name = "CCPTestData",
#                                             url = "file://./Development/Data/RealData/CCPTestData_A.RData",
#                                             format = "list")

#Test <- resourcer::FileResourceGetter$new()
