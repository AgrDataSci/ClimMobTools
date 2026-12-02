#' Get ClimMob data
#'
#' Fetch the data from a ClimMob project using an application 
#'  programming interface (API) key
#'
#' @rdname getDataCM
#' @family GET functions
#' @author Kauê de Sousa
#' @param project character, the project id
#' @param userowner character, username of project's owner
#' @param as.data.frame logical, to return a data frame, as.data.frame = FALSE returns a list
#' @param as.text logical, to return a text file that can be parsed to json
#' @param ... additional arguments passed to methods. See details
#' @inheritParams getProjectsCM
#' @return An object of class 'CM_list' or a text file or 
#'  a data.frame with class "CM_df" with the variables:
#' \item{id}{the participant's package id}
#' \item{moment}{the data collection moment}
#' \item{variable}{the variable name}
#' \item{value}{the value for each variable}
#' @details 
#' \code{server}: the default server is "climmob3" used for clients of 
#' \url{https://climmob.net/climmob3/}, other options are "1000farms",
#' "avisa", "rtb", "testing", or the URL of another ClimMob server.
#' 
#' ClimMob builds a project's data export the first time it is requested, or after new data arrive. While it does so, the function waits and asks again, up to \code{getOption("ClimMobTools.tries", 10)} times with \code{getOption("ClimMobTools.wait", 30)} seconds between requests.
#' 
#' A project without registered participants has no data to export. When ClimMob answers with the notice that the export is being built, the function checks once whether the project has registered participants, from its registration status and its registry. When it has none, the function returns an empty list with a message instead of waiting. The project list used for this check is kept for \code{getOption("ClimMobTools.cache", 600)} seconds, so a loop over many projects requests it only once.
#' 
#' When the export is still not ready after all attempts, the function stops with an error. For loops over many projects, set \code{options(ClimMobTools.on_timeout = "try-error")}. The function then returns the same object as \code{try(getDataCM(...), silent = TRUE)}, with a message, and the loop moves on. Find these projects afterwards with \code{inherits(x, "try-error")}.
#' 
#' @examplesIf interactive()
#' 
#' # This function only works with an API key
#' # the API key can be obtained from your ClimMob account
#'  
#' library("ClimMobTools")
#' # a demo key with read access to the public 'breadwheat' project;
#' # for your own projects use Sys.getenv("CLIMMOB_KEY")
#' my_key = "d39a3c66-5822-4930-a9d4-50e7da041e77"
#' 
#' getDataCM(key = my_key,
#'           project = "breadwheat",
#'           userowner = "gosset",
#'           server = "climmob3")
#'           
#' # get in the long format
#' 
#' getDataCM(key = my_key,
#'           project = "breadwheat",
#'           userowner = "gosset",
#'           server = "climmob3",
#'           pivot.wider = FALSE)
#' 
#' # in a loop over many projects, return a try-error instead of
#' # stopping when ClimMob does not finish an export in time
#' options(ClimMobTools.on_timeout = "try-error")
#' 
#' x = getDataCM(key = my_key,
#'               project = "breadwheat",
#'               userowner = "gosset",
#'               server = "climmob3")
#' 
#' inherits(x, "try-error")
#' 
#' options(ClimMobTools.on_timeout = "error")
#' 
#' @importFrom httr accept_json content RETRY
#' @importFrom jsonlite fromJSON
#' @export
getDataCM = function(key, 
                     project,
                     userowner,
                     as.data.frame = TRUE, 
                     as.text = FALSE,
                     server = "climmob3", ...){
  
  
  dots = list(...)
  
  url = .set_url(server, extension = "readDataOfProject?Body={}&Apikey={}")
  
  cmdata = .get_cm_json(url,
                        query = list(Body = .request_body(project, userowner),
                                     Apikey = key),
                        has_data = function() {
                          .project_has_data(key, project, userowner, server)
                        })
  
  # export not ready after all tries and options(ClimMobTools.on_timeout = "try-error")
  if (inherits(cmdata, "try-error")) {
    return(cmdata)
  }
  
  # no registered participants, so the project has no data to export
  if (is.null(cmdata)) {
    message("Project '", project, "' was found but has no associated data. \n")
    return(list())
  }
  
  if (as.text) {
    return(cmdata)
  }
  
  cmdata = jsonlite::fromJSON(cmdata)
  
  # check if the given project has data
  # if not then return a warning message
  if (length(cmdata) < 7) {
    pstring = paste0("'", project, "'")
    message("Project ", pstring, " was found but has no associated data. \n")
    return(list())
  }
  
  class(cmdata) = union("CM_list", class(cmdata))
  
  # if required, coerce to a data frame
  if (isTRUE(as.data.frame)) {
    cmdata = as.data.frame(x = cmdata, ...)
  }
  
  return(cmdata)
  
}


