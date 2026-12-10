
#' ds.CreateSurvObject
#'
#' Create a \code{survival::Surv()} object on Site servers
#'
#' Linked to server-side \code{ASSIGN} function \code{CreateSurvObjectDS()}.
#'
#' @param TableName \code{string} - Name of the table containing the features of concern
#' @param TimeFeature \code{string} - Name of time feature
#' @param EventFeature \code{string} - Name of event feature
#' @param MinFollowUpTime \code{integer} - Optional minimum of observed follow up time
#' @param OutputName \code{string} - Assigned symbol name on Site servers
#' @param DSConnections \code{list} of \code{DSConnection} objects. This argument may be omitted if such an object is already uniquely specified in the global environment.
#' @param DS.async \code{logical} - Value of argument 'async' in \code{DSI::datashield.assign()} / \code{DSI::datashield.aggregate()} - Default: \code{dsFredaClient::Set.DSSettings$DS.async}
#'
#' @return A \code{list}
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
ds.CreateSurvObject <- function(TableName,
                                TimeFeature,
                                EventFeature,
                                MinFollowUpTime = 1,
                                OutputName = "SurvObject",
                                DSConnections = NULL,
                                DS.async = FALSE)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # TableName <- "EDS.Patients"
  # TimeFeature <- "TimeFollowUp"
  # EventFeature <- "IsDocumentedDeceased"
  # MinFollowUpTime <- 20
  # DSConnections <- CCPConnections
  # DS.async <- FALSE

  # --- Argument Validation ---
  assert_that(is.string(TableName),
              is.string(TimeFeature),
              is.string(EventFeature),
              is.count(MinFollowUpTime),
              is.string(OutputName),
              is.flag(DS.async))

  # Check validity of 'DSConnections' or find them programmatically if none are passed
  DSConnections <- CheckDSConnections(DSConnections)

#-------------------------------------------------------------------------------

#-------------------------------------------------------------------------------
# Check if addressed objects (Table and Feature) are eligible
#-------------------------------------------------------------------------------

  # Get meta data of table object
  TableMetaData <- ds.GetObjectMetaData(ObjectName = TableName,
                                        DSConnections = DSConnections,
                                        DS.async = DS.async)

  if (is.null(TableMetaData$FirstEligible$Class)) { stop("Error: The referred table object does not seem to exist on any site.", call. = FALSE)}
  if (TableMetaData$FirstEligible$Class != "data.frame") { stop("Error: The referred table object does not seem to be a data.frame.", call. = FALSE)}


#-------------------------------------------------------------------------------
# Site returns
#-------------------------------------------------------------------------------

  SiteReturns <- DSI::datashield.assign(conns = DSConnections,
                                          symbol = OutputName,
                                          value = call("CreateSurvObjectDS",
                                                       TableName.S = TableName,
                                                       TimeFeature.S = TimeFeature,
                                                       EventFeature.S = EventFeature,
                                                       MinFollowUpTime.S = MinFollowUpTime),
                                          async = dsFredaClient::Set.DSSettings$DS.async)

#-------------------------------------------------------------------------------
  return(NULL)
}
