
#' GetSiteOpalDBInfo
#'
#' `r lifecycle::badge("experimental")` \cr\cr
#' Check if tables are available in Site Opal data bases.
#'
#' @param SiteSpecifications \code{data.frame} - Same data frame used for login. Used here only for akquisition of Site-specific project names (in case they are differing). - Default: NULL for virtual project
#' @param OpalTableNames.Required \code{character} - The table names expected/required in Site Opal data base
#' @param OpalTableNames.Dictionary Optional \code{list} of named \code{character vectors} - To enable Site-specific mapping of deviating to required Opal data base table names. Names of list elements must match Site names. For rules that should be applied on all Site servers, choose form \code{list(All = c('LookupName' = 'RequiredName'))}.
#' @param DSConnections \code{list} of \code{DSConnection} objects. This argument may be omitted if such an object is already uniquely specified in the global environment.
#'
#' @return A \code{list}:
#'            \itemize{ \item OpalTables.Available (\code{tibble})
#'                      \item OpalTables.Required (\code{tibble})
#'                      \item Summary (\code{tibble}) }
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GetSiteOpalDBInfo <- function(SiteSpecifications = NULL,
                              OpalTableNames.Required = NULL,
                              OpalTableNames.Dictionary = NULL,
                              DSConnections = NULL)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # SiteSpecifications = NULL
  # OpalTableNames.Required <- dsCCPhosClient::Meta.Tables$TableName.Source
  # OpalTableNames.Dictionary <- NULL
  # DSConnections = CCPConnections

  # --- Argument Validation ---
  if (!is.null(SiteSpecifications)) { assert_that(is.data.frame(SiteSpecifications)) }
  if (!is.null(OpalTableNames.Required)) { assert_that(is.character(OpalTableNames.Required)) }
  if (!is.null(OpalTableNames.Dictionary)) { assert_that(is.list(OpalTableNames.Dictionary)) }

  # Check validity of 'DSConnections' or find them programmatically if none are passed
  DSConnections <- CheckDSConnections(DSConnections)

#-------------------------------------------------------------------------------

  # Get Site names (sorted alphabetically)
  SiteNames <- sort(names(DSConnections))

  # Create 'SiteSpecifications' tibble for virtual setting
  if (is.null(SiteSpecifications)) { SiteSpecifications <- tibble(SiteName = SiteNames,
                                                                  URL = "Virtual",
                                                                  ProjectName = "Virtual",
                                                                  Token = NA) }

  # Create tibble containing Site-specific Opal table name mapping based on optionally passed dictionaries
  if (!is.null(OpalTableNames.Dictionary))
  {
      # Turn passed list into a data.frame enabling subsequent mapping. Lookups stated in Site-specific character vectors are privileged (overruling lookups stated in "All" vector)
      OpalTableNames.Dictionary <- OpalTableNames.Dictionary %>%
                                        map(\(Vector) tibble::enframe(Vector, name = "Lookup", value = "OpalTableName.Generic")) %>%
                                        list_rbind(names_to = "Site") %>%
                                        mutate(IsPrimary = ifelse(Site == "All", FALSE, TRUE),
                                               Site = ifelse(Site == "All", list(SiteNames), Site)) %>%
                                        unnest(Site) %>%
                                        arrange(Site, Lookup, desc(IsPrimary)) %>%      # This makes sure that Site-specific lookups overrule generic lookups stated in list element "All"
                                        distinct(Site, Lookup, .keep_all = TRUE) %>%
                                        select(-IsPrimary)
  } else {

      OpalTableNames.Dictionary <- tibble(Site = SiteNames,
                                          Lookup = NA,
                                          OpalTableName.Generic = NA)
  }

  # Get overview of available (not necessarily required) Opal table names on Site servers and their name processing
  OpalTables.Available <- DSI::datashield.tables(conns = DSConnections) %>%
                              tibble::enframe(name = "Site", value = "OpalTableName") %>%
                              unnest(OpalTableName) %>%
                              left_join(select(SiteSpecifications, c(SiteName, ProjectName)),
                                        by = join_by(Site == SiteName)) %>%
                              mutate(OpalTableName.Stripped = str_remove(OpalTableName, pattern = paste0(ProjectName, "."))) %>%
                              left_join(OpalTableNames.Dictionary,
                                        by = join_by(Site, OpalTableName.Stripped == Lookup)) %>%
                              mutate(OpalTableName.Generic = coalesce(OpalTableName.Generic, OpalTableName.Stripped),
                                     IsAvailable = TRUE)

  # If no OpalTableNames.Required are passed, just take all available (generic) Opal table names
  if (is.null(OpalTableNames.Required)) { OpalTableNames.Required <- unique(OpalTables.Available$OpalTableName.Generic) }

  # Create data.frame containing info about required Opal table availability
  OpalTables.Required <- crossing(Site = SiteNames,      # Get all combinations of Site names and required Opal table names
                                  OpalTableName.Generic = OpalTableNames.Required) %>%
                             left_join(OpalTables.Available, by = join_by(Site, OpalTableName.Generic)) %>%
                             mutate(IsAvailable = replace_na(IsAvailable, FALSE),
                                    IsRequired = TRUE)

  # Create data.frame summarizing availability of required Opal tables on all Site servers
  Summary <- OpalTables.Required %>%
                 select(Site,
                        OpalTableName.Generic,
                        IsAvailable) %>%
                 rename(c("TableName" = "OpalTableName.Generic")) %>%
                 pivot_wider(names_from = Site,
                             values_from = IsAvailable) %>%
                 rowwise() %>%
                 mutate(IsAvailableEverywhere = all(c_across(all_of(SiteNames)) == TRUE),
                        NotAvailableAt = ifelse(IsAvailableEverywhere == FALSE,
                                                paste0(SiteNames[c_across(all_of(SiteNames)) == FALSE], collapse = ", "),
                                                NA),
                        .after = TableName) %>%
                 ungroup()

#-------------------------------------------------------------------------------
  return(list(OpalTables.Available = OpalTables.Available,
              OpalTables.Required = OpalTables.Required,
              Summary = Summary))
}
