
#' ds.GetObjectStatus
#'
#' `r lifecycle::badge("stable")` \cr\cr
#' Checks if an object exists on every Site server in a valid form and returns appropriate messages.
#'
#' Linked to server-side \code{AGGREGATE} method \code{GetObjectStatusDS()}
#'
#' @param ObjectName \code{string} - Name of object on Site server
#' @param DSConnections \code{list} of \code{DSConnection} objects. This argument may be omitted if such an object is already uniquely specified in the global environment.
#' @param DS.async \code{flag} - Value of argument 'async' in \code{DSI::datashield.assign()} / \code{DSI::datashield.aggregate()} - Default: \code{dsFredaClient::Set.DSSettings$DS.async}
#'
#' @return \code{list} of messages
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
ds.GetObjectStatus <- function(ObjectName,
                               DSConnections = NULL,
                               DS.async = dsFredaClient::Set.DSSettings$DS.async)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # ObjectName <- "RDS_GeneralCondition"
  # DSConnections <- CCPConnections
  # DS.async <- FALSE

  # --- Argument Validation ---
  assert_that(is.string(ObjectName),
              is.flag(DS.async))

  # Check validity of 'DSConnections' or find them programmatically if none are passed
  DSConnections <- CheckDSConnections(DSConnections)

#-------------------------------------------------------------------------------

#-------------------------------------------------------------------------------
# Call GetObjectStatusDS() on every Site server
#-------------------------------------------------------------------------------

  ObjectStatus <- DSI::datashield.aggregate(conns = DSConnections,
                                            expr = call("GetObjectStatusDS",
                                                        ObjectName.S = ObjectName),
                                            async = DS.async)


#-------------------------------------------------------------------------------
# Inspect object status info and return message
#-------------------------------------------------------------------------------

  # Initiate output messaging objects
  Messages <- list()
  Messages$ObjectExistence <- character()
  Messages$ObjectValidity <- character()


  CountSources <- length(ObjectStatus)

  ObjectExistsEverywhere <- TRUE
  ObjectNotNullEverywhere <- TRUE

  for (i in 1:CountSources)
  {
  	  if (!ObjectStatus[[i]]$ObjectExists)
  	  {
  		    ObjectExistsEverywhere <- FALSE
  		}
  	  if (is.null(ObjectStatus[[i]]$ObjectClass) || ("ABSENT" %in% ObjectStatus[[i]]$ObjectClass))
  	  {
  		    ObjectNotNullEverywhere <- FALSE
  		}
  }

  # Return message in case non-null object has been created on all Site servers
  MessageExistence <- MakeFunctionMessage(Text = paste0("The object '", ObjectName, "' has been created on all specified Site servers."),
                                          IsClassSuccess = TRUE)

  # ...and in case object creation did not succeed on all Site servers
  if (!(ObjectExistsEverywhere && ObjectNotNullEverywhere))
  {
      MessageExistence <- MakeFunctionMessage(Text = paste0("Error: A valid data object '", ObjectName, "' does NOT exist on ALL specified sites. ",
                                                            "It is either ABSENT and/or has no valid content/class, see return.info above. ",
                                                            "Please use ds.ls() to identify sites where the object is missing."),
                                              IsClassWarning = TRUE)
  }

  # Add message to list
  Messages$ObjectExistence <- MessageExistence


#-------------------------------------------------------------------------------
# Look for messages linked to object on Site server to check for possible errors
#-------------------------------------------------------------------------------

  # Call dsBase::messageDS() to get possible server-side message about object
  SiteMessage <- DSI::datashield.aggregate(conns = DSConnections,
                                             expr = call("messageDS", ObjectName),
                                             async = DS.async)

  NoErrors <- TRUE

  for (i in 1:CountSources)
  {
      if (SiteMessage[[i]] != "ALL OK: there are no studysideMessage(s) on this datasource")      # This is a string defined in dsBase::messageDS()
      {
  		    NoErrors <- FALSE
  		}
  }

  if (NoErrors == TRUE)
  {
      ValidityMessage <- MakeFunctionMessage(Text = paste0("'", ObjectName, "' appears valid on all Site servers."),
                                             IsClassSuccess = TRUE)

      Messages$ObjectValidity <- ValidityMessage

      return(Messages)
  }

  if (NoErrors == FALSE)
  {
  	  ValidityMessage <- MakeFunctionMessage(Text = paste0("'", ObjectName, "' seems to be invalid in at least one source."),
  	                                         IsClassWarning = TRUE)

  	  Messages$ObjectValidity <- ValidityMessage

  	  Messages$SiteMessage <- SiteMessage

  	  return(Messages)
  }
}
