
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#   - Virtual DataSHIELD infrastructure for testing purposes -
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Install newest base DataSHIELD packages
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# devtools::install_github(repo = "datashield/dsBase")
# devtools::install_github(repo = "datashield/dsBaseClient")

# Install own DataSHIELD packages
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# devtools::install_github(repo = "BastianReiter/dsCCPhos")
# devtools::install_github(repo = "BastianReiter/dsCCPhosClient")
# devtools::install_github(repo = "BastianReiter/CCPhosApp")

# Install additional Datashield-packages
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# install.packages("dsTidyverse")
# install.packages("dsTidyverseClient")
#
# devtools::install_github("tombisho/dsSynthetic", dependencies = TRUE)
# devtools::install_github("tombisho/dsSyntheticClient", dependencies = TRUE)
#
# devtools::install_github("neelsoumya/dsSurvival")
# devtools::install_github("neelsoumya/dsSurvivalClient")



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Load required packages
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

library(dsFredaClient)
library(dsTidyverseClient)
library(dsBaseClient)
library(resourcer)

# Print DataSHIELD errors right away
options(datashield.errors.print = TRUE)


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Establish Connections to virtual Site servers using dsCCPhosClient::ConnectToVirtualCCP()
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#TestData <- readRDS("../dsCCPhos/Development/Data/RealData/CCPRealData_Frankfurt.rds")
TestData <- readRDS("../Data/CCP/CCPTestData2024.rds")

# Using test data from servers
# TestDataReal <- readRDS("../dsFreda/Development/Test/ServersTestData.Real.rds") %>% purrr::pluck("Berlin")
# TableNameLookup <- dsCCPhos::Meta.Tables %>% select(TableName.Refined, TableName.Source) %>% tibble::deframe()
# names(TestDataReal) <- TableNameLookup[names(TestDataReal)]
#
# TestDataReal <- TestDataReal %>%
#                   imap(function(Table, tablename)
#                        {
#                           # Create named vector to look up matching feature names in meta data ('OldName' = 'NewName')
#                           Lookup <- dsCCPhos::Meta.Features %>% filter(TableName.Source == tablename) %>% pull(FeatureName.Refined)
#                           names(Lookup) <- dsCCPhos::Meta.Features %>% filter(TableName.Source == tablename) %>% pull(FeatureName.Source)
#
#                           if (length(Table) > 0)
#                           {
#                               # Rename feature names according to look-up vector
#                               return(Table %>% rename(any_of(Lookup)))      # Returns a tibble
#
#                           } else {
#
#                               # Create empty data.frame with pre-defined column names
#                               EmptyTable <- data.frame(matrix(nrow = 0,
#                                                               ncol = length(names(Lookup)))) %>%
#                                                 setNames(names(Lookup)) %>%
#                                                 mutate(across(everything(), ~ as.character(.x)))
#
#                               return(EmptyTable)
#                           }
#                        })



# Definition of test resource, exemplary with local csv-file
# TestResource <- resourcer::newResource(name = "TestResource",
#                                        #url = "file://./Development/Test/DummyData.csv",
#                                        url = "file://localhost/C:/Users/Basti/ARBEIT Lokal/dsCCPhosClient/Development/Test/DummyData.csv",
#                                        format = "csv")


CCPConnections <- dsCCPhosClient::ConnectToVirtualCCP(CCPData = TestData,
                                                      AddedDsPackages = "dsTidyverse",
                                                      NumberOfSites = 3,
                                                      NumberOfPatientsPerSite = 1000)
                                                      #Resources = list(TestResource = TestResource))


# QuickProcessingRun()


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Check Site server requirements using dsCCPhosClient::CheckSiteRequirements()
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

dsCCPhosClient::CheckSiteRequirements()


# datashield.pkg_status(conns = CCPConnections)
# datashield.method_status(conns = CCPConnections)
# datashield.methods(conns = CCPConnections, type = "assign")


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Load Source Data Set (SDS) from Opal data base to R sessions on Site servers
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

dsCCPhosClient::CCP.LoadSourceDataSet(SiteSpecifications = NULL)


#Test <- DSLite::getDSLiteData(CCPConnections, "CCP.SourceDataSet")

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Optionally load additional data from a Resource to R sessions on Site servers
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# List all resources at Site servers
DSI::datashield.resources(conns = CCPConnections)

# Status/Accessibility of a specific resource
DSI::datashield.resource_status(conns = CCPConnections,
                                resource = "TestResource")

# We know that there is a resource (class 'resource') on the Site servers pointing to a local csv-file
# Note: Currently, if unknown, there is no way to find out from client-side what exactly a specific resource points at (CSV, DB, Computational resource...)
# First step is to create a 'ResourceClient' on the Site servers to handle the resource:

DSI::datashield.assign.resource(conns = CCPConnections,
                                symbol = "TestResourceClient",
                                resource = "TestResource")

# The first step requires a suitable 'ResourceResolver' to be registered on the Site servers. For csv-files this is already given by loading the 'resourcer' package.

# Then we can actually load the data of the resource into the Site server R session by calling 'as.resource.data.frame' on it
datashield.assign.expr(conns = CCPConnections,
                       symbol = "TestDataFrame",
                       expr = quote(as.resource.data.frame(TestResourceClient,
                                                           strict = 'TRUE')))
                                                           #col_types = cols(.default = 'c'))))



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Check SDS tables for existence and completeness
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

SDSTableCheck <- ds.GetDataSetCheck(DataSetName = "CCP.SourceDataSet",
                                    FREDAModulePointer = "dsCCPhos::FREDAModule.CCP",
                                    Stage = "Source")

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Validate SDS data
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# SDSValidationReports <- ds.GetSDSValidationReport()

# ValidationSummaries <- SDSValidationReports %>%
#                             map(function(Site)
#                                 {
#                                     map()
#                                 })summary(report))


# ValidationReportTables <- ValidationSummaries %>%
#                               map(\(summary) as.data.frame(summary, check.names = FALSE))



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Optionally: Draw random sample from Source Data Set on Site servers
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

dsCCPhosClient::ds.CCP.DrawSample(SourceDataSetName = "CCP.SourceDataSet",
                                  SampleSize = 500,
                                  SampleName = "SDSSample")



# CurrentTestData <- DSLite::getDSLiteData(CCPConnections, "CCP.SourceDataSet")
#
# saveRDS(CurrentTestData, file = "FailingTestData.rds")

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Transform Source Data Set (SDS) into Refined Data Set (RDS)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Transform Source Data Set (SDS) into Refined Data Set (RDS) (using default settings)
ds.RefineData(SourceDataSetName = "CCP.SourceDataSet",
              FREDAModulePointer = "dsCCPhos::FREDAModule.CCP",
              OutputName = "CCP.RefinementOutput")

RDSTableCheck <- ds.GetDataSetCheck(DataSetName = "CCP.RefinedDataSet",
                                    FREDAModulePointer = "dsCCPhos::FREDAModule.CCP",
                                    Stage = "Refined")

# Integrated in ds.RefineData: Make tables from Refined Data Set directly addressable by unpacking them into Site R server session
# ds.UnpackRefinedDataSet(RefinedDataSetName = "RefinedDataSet")

# Get Refinement reports
RefinementReport <- ds.GetRefinementReport(FREDAModulePointer = "dsCCPhos::FREDAModule.CCP")

dsFredaGUI::ds.Widget.RefinementReport(RefinementReport = RefinementReport,
                                       FREDAModulePointer = "dsCCPhos::FREDAModule.CCP")


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Plot data on value eligibility for exemplary table in RDS
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# - Restructure eligibility overview table to meet requirements of plot function
# - Create separate data frames for each 'Feature' value
# - Columns in final object:
#   - 'Feature': contains names of features
#   - 'data': plot data for feature-specific plot
#-------------------------------------------------------------------------------

PlotData <- RefinementReports$All$Transformation$EligibilityOverviews$Staging %>%
                select(-ends_with("_Proportional")) %>%
                pivot_longer(cols = c(Source, Harmonized, Recoded, Final),
                             names_to = "Stage",
                             values_to = "Count") %>%
                pivot_wider(names_from = "Eligibility",
                            values_from = "Count") %>%
                nest(.by = Feature)      # 'Split' the whole table into smaller data frames for each 'Feature' value


library(plotly)

plot_ly(data = filter(PlotData, Feature == "UICCStage")$data[[1]],
        x = ~Stage,
        y = ~Eligible,
        type = "bar",
        name = "Eligible",
        color = I(dsCCPhosClient::CCPhosColors$Green)) %>%
    add_trace(y = ~Ineligible,
              name = "Ineligible",
              color = I(dsCCPhosClient::CCPhosColors$Red)) %>%
    add_trace(y = ~Missing,
              name = "Missing",
              color = I(dsCCPhosClient::CCPhosColors$MediumGrey)) %>%
    layout(xaxis = list(categoryorder = "array",
                        categoryarray = c("Source", "Harmonized", "Recoded", "Final")),
           yaxis = list(title = "Count"),
           barmode = "stack")



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Transform Refined Data Set (RDS) into Enriched Data Set (EDS)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Run ds.EnrichData
dsCCPhosClient::ds.CCP.EnrichData(RefinedDataSetName = "CCP.RefinedDataSet",
                                  OutputName = "CCP.EnrichmentOutput")

EDSTableCheck <- ds.GetDataSetCheck(DataSetName = "EnrichedDataSet")




#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Get overview of objects in Site server workspaces
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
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


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Process EDS tables
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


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



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Data Exploration
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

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


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Perform exemplary analyses
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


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



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Log out from all Site servers
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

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
# SyntheticData <- SyntheticData$ServerTotal$Warning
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
