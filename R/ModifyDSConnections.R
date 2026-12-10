
#' ModifyDSConnections
#'
#' Modifies given \code{list} of \code{DSConnection} objects created by DataSHIELD functionality.
#'
#' @param SitesToBeRemoved \code{character vector} of Site names to be removed from \code{DSConnections}
#' @param DSConnections \code{list} of \code{DSConnection} objects. This argument may be omitted if such an object is already uniquely specified in the global environment.
#'
#' @return A (modified) \code{list} of \code{DSConnection} objects
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
ModifyConnections <- function(SitesToBeRemoved = NULL,
                              DSConnections = NULL)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # Check validity of 'DSConnections' or find them programmatically if none are passed
  DSConnections <- CheckDSConnections(DSConnections)

#-------------------------------------------------------------------------------

  # Remove DSConnection list elements according to 'SitesToBeRemoved' vector
  ModifiedDSConnections <- DSConnections[names(DSConnections) %in% SitesToBeRemoved == FALSE]

  # Return DSConnection objects
  return(ModifiedDSConnections)
}
