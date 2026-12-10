
#' ConnectToVirtualNetwork
#'
#' Sets up a virtual DataSHIELD infrastructure that enables trying out real dsFreda functionality on test data.
#'
#' @param TestData \code{Named list} of \code{data.frames} - Test data
#' @param NumberOfSites \code{integer} - The number of virtual Site servers to install
#' @param NumberOfPatientsPerSite \code{integer} - Optional value to restrict size of data set for faster testing - Default: NULL
#' @param AddedDsPackages \code{character vector} - Server-side DataSHIELD packages to be added to default (dsBase, dsFreda) - Default: NULL
#' @param Resources \code{Named list} of \code{resourcer::Resource} objects - Default: NULL
#' @param WorkingDirectory \code{string} - Optional custom working directory for virtual Site servers - Default: Hidden folder in R session's temporary directory (see \code{?DSLite::newDSLiteServer()})
#'
#' @return A \code{list} of \code{DSConnection}-objects
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
ConnectToVirtualNetwork <- function(TestData,
                                    NumberOfSites = 1,
                                    NumberOfPatientsPerSite = NULL,
                                    AddedDsPackages = NULL,
                                    Resources = NULL,
                                    WorkingDirectory = file.path(tempdir(), ".dslite"))
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  #--- For Testing Purposes ---
  # TestData <- TestData
  # NumberOfSites <- 3
  # NumberOfPatientsPerSite <- 2000
  # AddedDsPackages <- NULL
  # Resources <- list(TestResource = resourcer::newResource(name = "TestResource",
  #                                                         url = "file:///Development/Test/TestResource.csv",
  #                                                         format = "csv"))

  # --- Argument Validation ---

#-------------------------------------------------------------------------------

  # Check value of NumberOfSites
  if (NumberOfSites > 26) { stop("Maximum value for 'NumberOfSites' is 26.", call. = FALSE) }

  # Determine names of virtual Sites (here: SiteA, SiteB, ...)
  SiteNames <- paste0("Site", LETTERS[1:NumberOfSites])

  # Returns an environment
  LoginBuilder <- DSI::newDSLoginBuilder(.silent = FALSE)

  # Calculate auxiliary variables
  AllPatientIDs <- TestData$patient$"_id"
  # AllPatientIDs <- TestData$Patient$PatientID
  CountTotalPatients <- n_distinct(AllPatientIDs)
  PatientsPerSite <- floor(CountTotalPatients / NumberOfSites)

  # Check if NumberOfPatientsPerSite has a feasible value and adopt it for PatientsPerSite
  if (!is.null(NumberOfPatientsPerSite))
  {
      if (NumberOfPatientsPerSite > PatientsPerSite)
      {
          stop(paste0("Not enough patients in test data for entered 'NumberOfPatientsPerSite'. Proposal value is equal or lower than ", PatientsPerSite, ". Alternatively reduce 'NumberOfSites'."), call. = FALSE)

      } else {

          PatientsPerSite <- NumberOfPatientsPerSite
      }
  }


  for (i in 1:NumberOfSites)
  {
      # 1) Prepare Site data
      #~~~~~~~~~~~~~~~~~~~~~~~

      # Get a random sample of PatientIDs
      SitePatientIDs <- sample(AllPatientIDs,
                               size = PatientsPerSite)

      # Get data subsets that relate to sampled PatientIDs
      SiteTestData <- list(sample = as.data.frame(filter(TestData$sample, TestData$sample$"patient-id" %in% SitePatientIDs)),
                           diagnosis = as.data.frame(filter(TestData$diagnosis, TestData$diagnosis$"patient-id" %in% SitePatientIDs)),
                           GeneralPerformance = NULL,
                           histology = as.data.frame(filter(TestData$histology, TestData$histology$"patient-id" %in% SitePatientIDs)),
                           metastasis = as.data.frame(filter(TestData$metastasis, TestData$metastasis$"patient-id" %in% SitePatientIDs)),
                           "molecular-marker" = NULL,
                           OtherClassification = NULL,
                           patient = as.data.frame(filter(TestData$patient, TestData$patient$"_id" %in% SitePatientIDs)),
                           progress = as.data.frame(filter(TestData$progress, TestData$progress$"patient-id" %in% SitePatientIDs)),
                           "radiation-therapy" = as.data.frame(filter(TestData$"radiation-therapy", TestData$"radiation-therapy"$"patient-id" %in% SitePatientIDs)),
                           tnm = as.data.frame(filter(TestData$tnm, TestData$tnm$"patient-id" %in% SitePatientIDs)),
                           surgery = as.data.frame(filter(TestData$surgery, TestData$surgery$"patient-id" %in% SitePatientIDs)),
                           "system-therapy" = as.data.frame(filter(TestData$"system-therapy", TestData$"system-therapy"$"patient-id" %in% SitePatientIDs)),
                           TherapyRecommendation = NULL)

      # # Get data subsets that relate to sampled PatientIDs
      # SiteTestData <- list(BioSampling = NULL,
      #                      Diagnosis = as.data.frame(filter(TestData$Diagnosis, TestData$Diagnosis$PatientID %in% SitePatientIDs)),
      #                      GeneralPerformance = NULL,
      #                      Histology = as.data.frame(filter(TestData$Histology, TestData$Histology$PatientID %in% SitePatientIDs)),
      #                      Metastasis = as.data.frame(filter(TestData$Metastasis, TestData$Metastasis$PatientID %in% SitePatientIDs)),
      #                      MolecularDiagnostics = NULL,
      #                      OtherClassification = NULL,
      #                      Patient = as.data.frame(filter(TestData$Patient, TestData$Patient$PatientID %in% SitePatientIDs)),
      #                      Progress = as.data.frame(filter(TestData$Progress, TestData$Progress$PatientID %in% SitePatientIDs)),
      #                      RadiationTherapy = as.data.frame(filter(TestData$RadiationTherapy, TestData$RadiationTherapy$PatientID %in% SitePatientIDs)),
      #                      Staging = as.data.frame(filter(TestData$Staging, TestData$Staging$PatientID %in% SitePatientIDs)),
      #                      Surgery = as.data.frame(filter(TestData$Surgery, TestData$Surgery$PatientID %in% SitePatientIDs)),
      #                      SystemicTherapy = as.data.frame(filter(TestData$SystemicTherapy, TestData$SystemicTherapy$PatientID %in% SitePatientIDs)),
      #                      TherapyRecommendation = NULL)

      # # *** TEMPORARY fix *** until table names are clear
      # names(SiteTestData) <- c("sample",
      #                          "diagnosis",
      #                          "GeneralPerformance",
      #                          "histology",
      #                          "metastasis",
      #                          "molecular-marker",
      #                          "OtherClassification",
      #                          "patient",
      #                          "progress",
      #                          "radiation-therapy",
      #                          "tnm",
      #                          "surgery",
      #                          "system-therapy",
      #                          "TherapyRecommendation")


      # 2) Build virtual Site server in global environment
      #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      assign(x = paste0("Site_", SiteNames[i]),
             value = DSLite::newDSLiteServer(tables = SiteTestData,
                                             resources = Resources,
                                             config = DSLite::defaultDSConfiguration(include = c("dsBase",
                                                                                                 "resourcer",
                                                                                                 "dsCCPhos",
                                                                                                 AddedDsPackages)),
                                     home = WorkingDirectory),
             envir = .GlobalEnv)


      # 3) Add login data to login builder
      #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      LoginBuilder$append(server = SiteNames[i],
                          url = paste0("Site_", SiteNames[i]),
                          driver = "DSLiteDriver")


      # 4) Update AllPatientIDs: Delete used-up PatientIDs
      #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      AllPatientIDs <- AllPatientIDs[!(AllPatientIDs %in% SitePatientIDs)]
  }


  # Returns a data.frame of login data
  LoginData <- LoginBuilder$build()

  # Get list of DSConnection objects of all Site servers
  DSConnections <- DSI::datashield.login(logins = LoginData,
                                         assign = TRUE)

  return(DSConnections)
}
