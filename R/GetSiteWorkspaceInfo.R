
#' GetSiteWorkspaceInfo
#'
#' `r lifecycle::badge("experimental")` \cr\cr
#' Check which objects live in server-side R sessions and collect meta data about them.
#'
#' @param DSConnections \code{list} of \code{DSConnection} objects. This argument may be omitted if such an object is already uniquely specified in the global environment.
#' @param MetaDataSources \code{list} providing FREDA Module sources and similar meta data sources
#' @param DS.async \code{logical} - Value of argument 'async' in \code{DSI::datashield.assign()} / \code{DSI::datashield.aggregate()} - Default: Taken from \code{dsFredaClient::Set.DSSettings$DS.async}
#'
#' @return A \code{list} containing overview and details of server-side workspace objects
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GetSiteWorkspaceInfo <- function(DSConnections = NULL,
                                 MetaDataSources = list("CCP" = list(FREDAModulePointer = "dsCCPhos::FREDAModule.CCP",
                                                                     EDSMetaDataPointer = "dsCCPhos::Meta.EDS"),
                                                        "P21" = list(FREDAModulePointer = "dsFredaP21::FREDAModule.P21",
                                                                     EDSMetaDataPointer = "dsFredaP21::Meta.EDS")),
                                 DS.async = dsFredaClient::Set.DSSettings$DS.async)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # DSConnections <- CCPConnections
  # MetaDataSources <- list("CCP" = list(FREDAModulePointer = "dsCCPhos::FREDAModule.CCP",
  #                                      EDSMetaDataPointer = "dsCCPhos::Meta.EDS"),
  #                         "P21" = list(FREDAModulePointer = "dsFredaP21::FREDAModule.P21",
  #                                      EDSMetaDataPointer = "dsFredaP21::Meta.EDS"))
  # DS.async <- FALSE

  assert_that(is.list(MetaDataSources),
              is.flag(DS.async))

  # Check validity of 'DSConnections' or find them programmatically if none are passed
  DSConnections <- CheckDSConnections(DSConnections)

#-------------------------------------------------------------------------------

  # Get Site names (sorted alphabetically)
  SiteNames <- sort(names(DSConnections))


# Get the names of all objects living in the server-side R sessions and check whether they occur on every Site
#-------------------------------------------------------------------------------

  SiteObjectNames <- DSI::datashield.symbols(conns = DSConnections)

  # Get all uniquely occurring object names across Sites (although usually the set of symbol names should be the same on all Sites)
  UniqueObjectNames <- sort(unique(unlist(SiteObjectNames)))

  # If the Site workspaces are completely empty, stop function and return NULL
  if (length(UniqueObjectNames) == 0) { return(NULL) }

  # Initiate objects
  Overview <- list()
  ObjectDetails <- list()

  for (sitename in SiteNames)
  {
      SiteOverview <- tibble(Object = UniqueObjectNames) %>%
                            mutate(Exists = Object %in% SiteObjectNames[[sitename]])

      # Collect meta data about existing objects and attach some of it to 'ObjectInfo'
      #-------------------------------------------------------------------------
      ExistingObjects <- SiteOverview %>%
                              filter(Exists == TRUE)

      # Get meta data
      MetaData <- ExistingObjects %>%
                      pull(Object) %>%
                      map(function(objectname)
                          {
                              ObjectMetaData <- ds.GetObjectMetaData(ObjectName = objectname,
                                                                     DSConnections = DSConnections[sitename],
                                                                     DS.async = DS.async)
                              return(ObjectMetaData[[sitename]])
                          }) %>%
                      stats::setNames(ExistingObjects$Object)

      # Add some meta data to 'SiteOverview'
      SiteOverview <- SiteOverview %>%
                            rowwise() %>%
                            mutate(Class = ifelse(!is.null(MetaData[[Object]]$Class), MetaData[[Object]]$Class, NA),
                                   Length = as.character(ifelse(!is.null(MetaData[[Object]]$Length), MetaData[[Object]]$Length, NA)),
                                   RowCount = ifelse(!is.null(MetaData[[Object]]$RowCount), MetaData[[Object]]$RowCount, NA),
                                   .after = Object) %>%
                            ungroup() %>%
                            mutate(SiteName = sitename, .before = 1)

      # Extract structural details from object meta data
      SiteObjectDetails <- MetaData %>%
                                  map(\(ObjectMetaData) ObjectMetaData$Structure)

      # Add Site-specific overview table and object details to overall lists
      Overview[[sitename]] <- SiteOverview
      ObjectDetails[[sitename]] <- SiteObjectDetails
  }


#-------------------------------------------------------------------------------
# Summarize Site-specific overviews in 'Overview.All'
#-------------------------------------------------------------------------------

  Overview.All <- Overview %>%
                      list_rbind() %>%
                      group_by(Object) %>%
                      summarize(SiteName = "All",
                                Exists.Info = case_when(n_distinct(Exists) == 1 ~ "Uniform",
                                                        .default = "Varied"),
                                Exists = case_when(all(Exists == TRUE) ~ TRUE,
                                                   .default = NA),
                                Class.Info = case_when(n_distinct(Class) == 1 ~ "Uniform",
                                                       .default = "Varied"),
                                Class = case_when(n_distinct(Class) == 1 ~ first(Class),
                                                  .default = "Varied"),
                                Length.Info = case_when(n_distinct(Length) == 1 ~ "Uniform",
                                                        .default = paste0("Varied (", min(Length, na.rm = TRUE), " - ", max(Length, na.rm = TRUE), ")")),
                                Length = case_when(n_distinct(Length) == 1 ~ first(Length),
                                                   n_distinct(Length) > 1 ~ paste0(min(Length, na.rm = TRUE), " - ", max(Length, na.rm = TRUE)),
                                                   .default = NA),
                                RowCount = sum(RowCount, na.rm = TRUE)) %>%
                      ungroup() %>%
                      relocate(SiteName, .before = Object)

  # Row-bind cumulative and Site-specific overview data.frames
  Overview <- c(list(All = Overview.All),
                Overview)


#-------------------------------------------------------------------------------
# Object details
#-------------------------------------------------------------------------------

  # For easier handling
  ObjectDetails <- ObjectDetails %>%
                      list_transpose(simplify = FALSE)

  # For all objects that are not of class 'data.frame', summarize Site-specific object details
  NonTableDetails <- Overview.All %>%
                          filter(!(Class == "data.frame")) %>%
                          pull(Object, name = Object) %>%
                          map(function(objectname)
                              {
                                  # Row-bind all Site-specific tables containing object structure details
                                  ObjectDetails.All <- ObjectDetails[[objectname]] %>%     # This is a list with Site-specific structural details for the current object
                                                            list_rbind()
                                                            #{ if (!is.data.frame(.) & !is.vector(.)) { list_rbind(.) } }

                                  if (!length(ObjectDetails.All) == 0)
                                  {
                                      # Create a summarizing structure table
                                      ObjectDetails.All <- ObjectDetails.All %>%
                                                                group_by(Element) %>%
                                                                    summarize(ExistsEverywhere = case_when(n() == length(SiteNames) ~ TRUE,
                                                                                                           .default = FALSE),
                                                                              Type = case_when(length(unique(Type)) == 1 ~ Type[1],
                                                                                               .default = "Varied")) %>%
                                                                ungroup()

                                  } else { ObjectDetails.All <- NULL }

                                  return(c(list(All = ObjectDetails.All),
                                           ObjectDetails[[objectname]]))
                              })

  # For all objects of class 'data.frame' use 'ds.GetTableCheck' to get more meta data
  TableDetails <- Overview.All %>%
                      filter(Class == "data.frame") %>%
                      pull(Object, name = Object) %>%
                      map(function(objectname)
                          {
                              ds.GetTableCheck(TableName = objectname,
                                               DSConnections = DSConnections) %>%
                                  pluck("FeatureCheckOverview")
                          })

  # Re-consolidate in 'ObjectDetails'
  ObjectDetails <- c(NonTableDetails, TableDetails) %>%
                        list_transpose()


#-------------------------------------------------------------------------------
# Get eligible value sets from module-specific meta data
#-------------------------------------------------------------------------------

  # Use separate_wider_regex() to identify module and transformation stage ('Source' / 'Refined' / 'Enriched') for every object that has a name of the form 'Module.Stage.TableName'
  EligibleValues <- Overview.All %>%
                        filter(Class == "data.frame") %>%
                        select(Object) %>%
                        separate_wider_regex(cols = Object,
                                             patterns = c("ModuleIdentifier" = "[^.]+",      # Everything up to the first '.'
                                                          "\\.",
                                                          "DSType" = paste0("(?:", paste(c("SDS", "RDS", "EDS"), collapse = "|"), ")"),
                                                          "\\.",
                                                          "TableName" = ".*"),
                                             too_few = "align_start",
                                             cols_remove = FALSE) %>%
                        filter(if_all(everything(), ~ !is.na(.x)))

  # Get sets of eligible values from data-model-specific meta data
  EligibleValues.SDS.RDS <- EligibleValues %>%
                                filter(DSType %in% c("SDS", "RDS")) %>%
                                base::split(., .$ModuleIdentifier) %>%
                                imap(function(CurrentEligibleValues, moduleidentifier)
                                     {
                                        # Get FREDA Module from module identifier and passed list 'MetaDataSources'
                                        CurrentFREDAModule <- eval(parse(text = MetaDataSources[[moduleidentifier]][["FREDAModulePointer"]]), envir = parent.frame())

                                        # Get eligible values from FREDA Module
                                        CurrentEligibleValues %>%
                                            left_join(CurrentFREDAModule$MetaData$Values, by = join_by(TableName == Table), relationship = "many-to-many") %>%
                                            mutate(Feature = case_when(DSType == "SDS" ~ FeatureName.Refined,      # Per current default in module-specific functions, feature names are directly recoded into 'Refined' form upon SDS loading
                                                                       DSType == "RDS" ~ FeatureName.Refined,
                                                                       .default = NA),
                                                   Value = case_when(DSType == "SDS" ~ Value.Source,
                                                                     DSType == "RDS" ~ Value.Refined,
                                                                     .default = NA),
                                                   Label = case_when(DSType == "SDS" ~ Label.Source,
                                                                     DSType == "RDS" ~ Label.Refined,
                                                                     .default = NA)) %>%
                                            filter(!is.na(Feature) & !is.na(Value)) %>%
                                            select(Object,
                                                   Feature,
                                                   Value,
                                                   Label)
                                     }) %>%
                                  list_rbind(names_to = "ModuleIdentifier")

  EligibleValues.EDS <- EligibleValues %>%
                            filter(DSType == "EDS") %>%
                            base::split(., .$ModuleIdentifier) %>%
                            imap(function(CurrentEligibleValues, moduleidentifier)
                                 {
                                    # Get meta data about Enriched Data Set (EDS) from module identifier and passed list 'MetaDataSources'
                                    CurrentEDSMetaData <- eval(parse(text = MetaDataSources[[moduleidentifier]][["EDSMetaDataPointer"]]), envir = parent.frame())

                                    CurrentEligibleValues %>%
                                        left_join(CurrentEDSMetaData, by = join_by(TableName == TableName), relationship = "many-to-many") %>%
                                        rename("Feature" = "FeatureName") %>%
                                        filter(!is.na(Value)) %>%
                                        select(Object,
                                               Feature,
                                               Value,
                                               Label)
                                  }) %>%
                              list_rbind(names_to = "ModuleIdentifier")

  EligibleValues <- EligibleValues.SDS.RDS %>%
                        bind_rows(EligibleValues.EDS) %>%
                        base::split(., .$Object) %>%
                        map(\(PerObject) base::split(PerObject, PerObject$Feature))


#-------------------------------------------------------------------------------
  return(list(Overview = Overview,
              ObjectDetails = ObjectDetails,
              EligibleValues = EligibleValues))
}
