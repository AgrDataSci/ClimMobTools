#' Retrieve survey questions from a ClimMob project
#'
#' Retrieves the list of survey questions associated with a ClimMob project
#' using the ClimMob API endpoint \code{getListOfQuestionsByProject}, and
#' returns them as a data frame.
#'
#' This function is useful for extracting questionnaire structures used in
#' ClimMob projects, which can then be used for documentation, translation,
#' validation, or integration into analysis pipelines.
#'
#' @family GET functions
#' @inheritParams getDataCM
#' @param language character, the language code of the questionnaire,
#'  for example \code{"en"}
#' @return A data frame with the survey questions of the project in the
#'  requested language. Returns \code{NULL}, with a message, when the request
#'  fails, for example for an invalid project, an unsupported language or a
#'  server error.
#'
#' @details
#' \code{server}: the default server is "climmob3" used for clients of
#' \url{https://climmob.net/climmob3/}, other options are "1000farms",
#' "avisa", "rtb", "testing", or the URL of another ClimMob server.
#'
#' @examplesIf interactive()
#' # This function only works with an API key
#' # the API key can be obtained from your ClimMob account
#'
#' library("ClimMobTools")
#' # a demo key with read access to the public 'breadwheat' project;
#' # for your own projects use Sys.getenv("CLIMMOB_KEY")
#' my_key = "d39a3c66-5822-4930-a9d4-50e7da041e77"
#'
#' getSurvey(key = my_key,
#'           project = "breadwheat",
#'           userowner = "gosset",
#'           language = "en",
#'           server = "climmob3")
#'
#' @importFrom jsonlite toJSON fromJSON
#' @export
getSurvey = function(key, project, userowner, language, server = "climmob3") {

  url = .set_url(server, extension = "getListOfQuestionsByProject")

  body = jsonlite::toJSON(list(user_owner = userowner,
                               project_cod = project,
                               lang_code = language),
                          auto_unbox = TRUE)

  r = tryCatch(.cm_get(url, query = list(Apikey = key, Body = body)),
               error = function(e) {
                 message("Could not reach ClimMob: ", conditionMessage(e))
                 NULL
               })

  if (is.null(r)) {
    return(NULL)
  }

  if (r$status >= 400) {
    message("ClimMob returned HTTP ", r$status, ": ",
            substr(trimws(r$txt), 1, 200))
    return(NULL)
  }

  if (nchar(r$txt) == 0 || !isTRUE(jsonlite::validate(r$txt))) {
    message("ClimMob returned an unexpected response: ",
            substr(trimws(r$txt), 1, 200))
    return(NULL)
  }

  data = jsonlite::fromJSON(r$txt, flatten = TRUE)

  if (!is.data.frame(data) && !is.list(data)) {
    message("ClimMob returned an unexpected JSON format.")
    return(NULL)
  }

  as.data.frame(data)

}
