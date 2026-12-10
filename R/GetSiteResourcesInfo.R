
#' GetSiteResourcesInfo
#'
#' `r lifecycle::badge("experimental")` \cr\cr
#' Check if tables are available in Site server Opal data bases.
#'
#' @param SiteSpecifications Optional \code{data.frame} - Same data frame used for login. Used here only for akquisition of Site-specific project names (in case they are differing). - Default: NULL for virtual project
#' @param ResourceNames.Required Optional \code{character} - The resource names expected/required to be on Site servers. If none are passed all available resources are assumed to be required.
#' @param ResourceNames.Dictionary Optional \code{list} of named \code{character vectors} - To enable Site-specific mapping of deviating to required resource names. Names of list elements must match Site names. For rules that should be applied on all Site servers, choose form \code{list(All = c('LookupName' = 'RequiredName'))}.
#' @param DSConnections \code{list} of \code{DSConnection} objects. This argument may be omitted if such an object is already uniquely specified in the global environment.
#'
#' @return A \code{list}:
#'            \itemize{ \item Resources.Available (\code{tibble})
#'                      \item Resources.Required (\code{tibble})
#'                      \item Summary (\code{tibble}) }
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GetSiteResourcesInfo <- function(SiteSpecifications = NULL,
                                 ResourceNames.Required = NULL,
                                 ResourceNames.Dictionary = NULL,
                                 DSConnections = NULL)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # SiteSpecifications <- NULL
  # SiteSpecifications <- read.csv(file = "SiteSpecs_Test.csv")
  # ResourceNames.Required <- dsFredaP21Client::Meta.Tables$TableName.Source
  # ResourceNames.Dictionary <- NULL
  # ResourceNames.Dictionary <- list(All = c("FAB" = "fab", "ICD" = "ice"),
  #                                  SiteA = c("FAB" = "fabeee"))
  # DSConnections <- CCPConnections

  # --- Argument Validation ---
  if (!is.null(SiteSpecifications)) { assert_that(is.data.frame(SiteSpecifications)) }
  if (!is.null(ResourceNames.Required)) { assert_that(is.character(ResourceNames.Required)) }
  if (!is.null(ResourceNames.Dictionary)) { assert_that(is.list(ResourceNames.Dictionary)) }

  # Check validity of 'DSConnections' or find them programmatically if none are passed
  DSConnections <- dsFredaClient::CheckDSConnections(DSConnections)

#-------------------------------------------------------------------------------

  # Get Site names (sorted alphabetically)
  SiteNames <- sort(names(DSConnections))

  # Create 'SiteSpecifications' tibble for virtual setting
  if (is.null(SiteSpecifications)) { SiteSpecifications <- tibble(SiteName = SiteNames,
                                                                  URL = "Virtual",
                                                                  ProjectName = "Virtual",
                                                                  Token = NA) }

  # Create tibble containing Site-specific resource name mapping based on optionally passed dictionaries
  if (!is.null(ResourceNames.Dictionary))
  {
      ResourceNames.Dictionary <- ResourceNames.Dictionary %>%
                                      map(\(Vector) tibble::enframe(Vector, name = "Lookup", value = "ResourceName.Generic")) %>%
                                      list_rbind(names_to = "Site") %>%
                                      mutate(IsPrimary = ifelse(Site == "All", FALSE, TRUE),
                                             Site = ifelse(Site == "All", list(SiteNames), Site)) %>%
                                      unnest(Site) %>%
                                      arrange(Site, Lookup, desc(IsPrimary)) %>%      # This makes sure that Site-specific lookups overrule generic lookups stated in list element "All"
                                      distinct(Site, Lookup, .keep_all = TRUE) %>%
                                      select(-IsPrimary)

  } else {

      ResourceNames.Dictionary <- tibble(Site = SiteNames,
                                         Lookup = NA,
                                         ResourceName.Generic = NA)
  }

  # Get overview of available (not necessarily required) resources on Site servers and their name processing
  Resources.Available <- DSI::datashield.resources(conns = DSConnections) %>%
                              tibble::enframe(name = "Site", value = "ResourceName") %>%
                              unnest(ResourceName) %>%
                              left_join(select(SiteSpecifications, c(SiteName, ProjectName)),
                                        by = join_by(Site == SiteName)) %>%
                              mutate(ResourceName.Stripped = str_remove(ResourceName, pattern = paste0(ProjectName, "."))) %>%
                              left_join(ResourceNames.Dictionary,
                                        by = join_by(Site, ResourceName.Stripped == Lookup)) %>%
                              mutate(ResourceName.Generic = coalesce(ResourceName.Generic, ResourceName.Stripped),
                                     IsAvailable = TRUE)

  # If no ResourceNames.Required are passed, just take all available (generic) resource names
  if (is.null(ResourceNames.Required)) { ResourceNames.Required <- unique(Resources.Available$ResourceName.Generic) }

  # Create data.frame containing info about required resource availability
  Resources.Required <- crossing(Site = SiteNames,      # Get all combinations of Site names and required resource names
                                 ResourceName.Generic = ResourceNames.Required) %>%
                            left_join(Resources.Available, by = join_by(Site, ResourceName.Generic)) %>%
                            mutate(IsAvailable = replace_na(IsAvailable, FALSE),
                                   IsRequired = TRUE)

  # Create data.frame summarizing availability of required resources on all Site servers
  Summary <- Resources.Required %>%
                 select(Site,
                        ResourceName.Generic,
                        IsAvailable) %>%
                 rename(c("ResourceName" = "ResourceName.Generic")) %>%
                 pivot_wider(names_from = Site,
                             values_from = IsAvailable) %>%
                 rowwise() %>%
                 mutate(IsAvailableEverywhere = all(c_across(all_of(SiteNames)) == TRUE),
                        NotAvailableAt = ifelse(IsAvailableEverywhere == FALSE,
                                                paste0(SiteNames[c_across(all_of(SiteNames)) == FALSE], collapse = ", "),
                                                NA),
                        .after = ResourceName) %>%
                 ungroup()

#-------------------------------------------------------------------------------
  return(list(Resources.Available = Resources.Available,
              Resources.Required = Resources.Required,
              Summary = Summary))
}
