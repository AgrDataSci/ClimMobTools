#' Set data.frame into long format
#' 
#' @param object a data.frame in the wide format
#' @param id a character for the id
#' @return a data.frame in the long format
#' @examples
#' data = data.frame(
#'   id = 1:10,
#'   x = LETTERS[1:10],
#'   y = letters[11:20],
#'   z = colors()[1:10],
#'   w = colors()[401:410]
#' )
#' 
#' .set_long(data, "id")
#' @noRd
.set_long = function(object, id) {
  
  object = split(object, object[, id])
  
  object = lapply(object, function(x){
    
    x = t(x)
    
    x = cbind(row.names(x), x)
    
    i = x[id, 2]
    
    x = cbind(x, id = i)
    
    x = x[ x[,1] != id , ]
    
    x = as.data.frame(x, stringsAsFactors = FALSE)
    
    names(x) = c("variable", "value", "id")
    
    x = x[ ,c("id", "variable", "value")]
    
    return(x)
    
  })
  
  object = do.call("rbind", object)
  
  object = as.data.frame(object, stringsAsFactors = FALSE)
  
  object = with(object, object[order(as.integer(id)), ])
  
  rownames(object) = 1:nrow(object)
  
  return(object)
  
}


#' Set a data.frame into wide format
#' 
#' @param object a data.frame in the long format
#' @param id a character for the id
#' @return a data.frame in the wide format
#' @examples
#' data = data.frame(
#'   id = 1:10,
#'   x = LETTERS[1:10],
#'   y = letters[11:20],
#'   z = colors()[1:10],
#'   w = colors()[401:410]
#' )
#' 
#' data_l = .set_long(data, "id")
#' 
#' .set_wide(data_l, "id")
#' @noRd
.set_wide = function(object, id) {
  
  object = split(object, object[, id])
  
  object = lapply(object, function(x){
    
    x = t(x)
    
    i = as.integer(x[1, 1])
    
    nams = c("id", x[2, ])
    
    val = as.vector(c(i, x[3, ]))
    
    names(val) = nams
    
    return(val)
    
  })
  
  object = do.call("rbind", object)
  
  object = as.data.frame(object, stringsAsFactors = FALSE)
  
  object = with(object, object[order(as.integer(id)), ])
  
  return(object)
}


#' Capitalize for title case sentence
#' 
#' @param x a character
#' @return \code{x} as a capitalized character
#' @examples 
#' zz = c("try this")
#' .title_case(zz)
#' @noRd
.title_case = function(x) {
  gsub("(^|[[:space:]])([[:alpha:]])", "\\1\\U\\2", 
       x, 
       perl = TRUE)
}

#' Pluralize
#' @param x a character
#' @param p a character to be use in the plural
#' @return \code{x} as a pluralized character
#' @examples 
#' zz = c("observer")
#' .pluralize(zz)
#' @noRd
.pluralize = function(x, p = "s") {
  
  pl = matrix(c("variety","varieties",
                "variedad","variedades",
                "opcion", "optiones"), 
              nrow = 3, ncol = 2, byrow = TRUE)
  
  is_here = x %in% pl[,1]
  if (isTRUE(is_here)) {
    x = pl[pl[,1] %in% x, 2]
  }
  
  if (isFALSE(is_here)) {
    x = paste0(x, p)
  }
  
  return(x)
  
}

#' Is a tibble object
#' @param object an object to have its class tested
#' @return a logical value where TRUE indicates that the 
#' object is of class "tbl_df"
#' @examples
#' .is_tibble(airquality)
#' @noRd
.is_tibble = function(object) {
  
  c("tbl_df") %in% class(object)
  
}

#' Decode rankings
#' @param items a matrix with items
#' @param rankings a matrix with rankings
#' @return a matrix with decoded rankings 
#' @examples
#' i = as.data.frame(matrix(NA, nrow = 10, ncol = 5))
#' names(i) = paste0("Item",1:5)
#' 
#' r = as.data.frame(matrix(NA, nrow = 10, ncol = 5))
#' names(r) = paste0("Position_Item",1:5)
#' 
#' for(s in 1:10) {
#'   i[s,] = sample(LETTERS[1:5])
#'   r[s,] = sample(1:5)
#' }
#' 
#' .decode_ranking(i, r)
#' @noRd
.decode_ranking = function(items, rankings) {
  
  nc = ncol(rankings)
  nr = nrow(rankings)
  
  rankings = split(rankings, rownames(rankings))
  
  index = lapply(rankings, function(y) {
    
    order(y, na.last = NA)
    
  })
  
  index = do.call("rbind", index)
  
  ranks = matrix(NA, nrow = nr, ncol = nc)
  
  for (z in seq_len(nc)) {
    
    ranks[, z ] = items[cbind(1:nr, index[, z])]
    
  }
  
  return(ranks)
  
}

#' JSON body for project requests
#' Built with jsonlite so that quotes or other special characters in
#' project codes or user names cannot break the request
#' @noRd
.request_body = function(project, userowner) {
  jsonlite::toJSON(list(project_cod = project, user_owner = userowner),
                   auto_unbox = TRUE)
}

#' Stop with a clear message when the server does not return success
#' @noRd
.check_status = function(status) {
  if (status == 401 || status == 403) {
    stop("ClimMob refused the request (HTTP ", status, "). ",
         "Check the API key and that you have access to this project.", call. = FALSE)
  }
  if (status == 404) {
    stop("ClimMob could not find the project or user (HTTP 404). ",
         "Check the project code and the user owner.", call. = FALSE)
  }
  if (status >= 400) {
    stop("ClimMob returned HTTP ", status, ". Try again later or check the server name.",
         call. = FALSE)
  }
  invisible(TRUE)
}

#' Send one GET request to the ClimMob API
#' @param url the API url
#' @param query a list with the query parameters
#' @return a list with the HTTP status and the body as text
#' @noRd
.cm_get = function(url, query) {
  response = httr::RETRY(verb = "GET",
                         url = url,
                         query = query,
                         httr::accept_json(),
                         terminate_on = c(401, 403, 404))
  list(status = httr::status_code(response),
       txt = httr::content(response, as = "text", encoding = "UTF-8"))
}

#' Send one GET request and return the body, stop when the server refuses it
#' @noRd
.cm_request = function(url, query) {
  r = .cm_get(url, query)
  .check_status(r$status)
  r$txt
}

#' Request JSON from ClimMob and wait while the export is being built
#' ClimMob builds a project's data export the first time it is requested,
#' or after new data arrive. While it does so the server answers with a
#' plain-text notice instead of JSON. This helper waits and asks again
#' until the JSON is ready, then returns it as text
#' @param url the API url
#' @param query a list with the query parameters
#' @param tries maximum number of requests
#' @param wait seconds to wait between requests
#' @param has_data optional function without arguments, called once after
#'  the first notice. When it returns FALSE the project has nothing to
#'  export, the helper stops waiting and returns NULL
#' @param on_timeout what to do when the export is still not ready after
#'  all tries. "error" stops, "try-error" returns the object that
#'  \code{try()} would return, so loops over many projects keep going
#' @noRd
.get_cm_json = function(url, query,
                        tries = getOption("ClimMobTools.tries", 10),
                        wait = getOption("ClimMobTools.wait", 30),
                        has_data = NULL,
                        on_timeout = getOption("ClimMobTools.on_timeout", "error")) {
  on_timeout = .check_on_timeout(on_timeout)
  for (attempt in seq_len(tries)) {
    txt = .cm_request(url, query)
    if (isTRUE(jsonlite::validate(txt))) {
      return(txt)
    }
    if (!.is_generating(txt)) {
      stop("ClimMob returned an unexpected response: ",
           substr(trimws(txt), 1, 200), call. = FALSE)
    }
    # a project without registered participants has nothing to export,
    # ClimMob keeps sending the notice and waiting would never end
    if (attempt == 1 && is.function(has_data) && isFALSE(has_data())) {
      return(NULL)
    }
    if (attempt < tries) {
      message("ClimMob is still preparing the data. Trying again in ",
              wait, " seconds (attempt ", attempt, " of ", tries, ")")
      Sys.sleep(wait)
    }
  }
  msg = paste0("ClimMob is still preparing the data after ", tries,
               " attempts. Try again in a few minutes, or raise ",
               "options(ClimMobTools.tries) or options(ClimMobTools.wait).")
  if (on_timeout == "try-error") {
    message(msg, " Returning a try-error and moving on.")
    return(.as_try_error(msg))
  }
  stop(msg, call. = FALSE)
}

#' Validate the ClimMobTools.on_timeout option
#' @noRd
.check_on_timeout = function(x) {
  if (!is.character(x) || length(x) != 1 || !x %in% c("error", "try-error")) {
    stop("options(ClimMobTools.on_timeout) must be \"error\" or \"try-error\".",
         call. = FALSE)
  }
  x
}

#' Build the object that try() returns for an error with this message
#' so that inherits(x, "try-error") and attr(x, "condition") work as usual
#' @noRd
.as_try_error = function(msg) {
  cond = simpleError(msg)
  structure(paste0("Error : ", msg, "\n"),
            class = "try-error",
            condition = cond)
}

# Session cache for the project list, so that a loop over many projects
# asks ClimMob for it once and not once per project
.cm_cache = new.env(parent = emptyenv())

#' Registration status of all projects a key can access
#' @return a data.frame with project_code, user_owner and
#'  registration_status, or NULL when the server does not report it.
#'  Kept in the session cache for getOption("ClimMobTools.cache", 600)
#'  seconds
#' @noRd
.registration_status = function(key, server) {
  id = paste(key, tolower(server))
  hit = .cm_cache[[id]]
  ttl = getOption("ClimMobTools.cache", 600)
  if (!is.null(hit) && difftime(Sys.time(), hit$time, units = "secs") < ttl) {
    return(hit$status)
  }
  url = .set_url(server, extension = "readProjects?Apikey=")
  dat = jsonlite::fromJSON(.get_cm_json(url, query = list(Apikey = key),
                                        on_timeout = "error"))
  status = NULL
  if (length(dat) > 0 && "project_regstatus" %in% names(dat)) {
    status = data.frame(project_code = dat$project_cod,
                        user_owner = dat$owner$user_name,
                        registration_status = as.integer(dat$project_regstatus),
                        stringsAsFactors = FALSE)
  }
  assign(id, list(time = Sys.time(), status = status), envir = .cm_cache)
  status
}

#' Number of participants registered in a project
#' Reads the registry, which ClimMob serves straight from its database
#' and not through the export that readDataOfProject waits for
#' @return the number of registered participants, 0 when registration
#'  has not started, NA when this cannot be told
#' @noRd
.registry_count = function(key, project, userowner, server) {
  url = .set_url(server, extension = "readRegistryData?Body={}&Apikey={}")
  r = .cm_get(url, query = list(Body = .request_body(project, userowner),
                                Apikey = key))
  if (r$status == 401 && grepl("not started", r$txt, ignore.case = TRUE)) {
    return(0L)
  }
  if (r$status != 200 || !isTRUE(jsonlite::validate(r$txt))) {
    return(NA_integer_)
  }
  x = jsonlite::fromJSON(r$txt, simplifyVector = FALSE)
  if (!"data" %in% names(x)) {
    return(NA_integer_)
  }
  length(x$data)
}

#' Does a project have any data to export?
#' Checks first the registration status in the cached project list, then
#' the number of registered participants
#' @return FALSE when the project has no registered participants, TRUE
#'  when it has, and NA when this cannot be told
#' @noRd
.project_has_data = function(key, project, userowner, server) {
  status = tryCatch(.registration_status(key, server),
                    error = function(e) NULL)
  if (!is.null(status)) {
    i = which(status$project_code == project & status$user_owner == userowner)
    if (length(i) > 0 && isTRUE(status$registration_status[i[1]] == 0)) {
      return(FALSE)
    }
  }
  n = tryCatch(.registry_count(key, project, userowner, server),
               error = function(e) NA_integer_)
  if (is.na(n)) {
    return(NA)
  }
  n > 0
}

#' Is the server response the notice that the export is being built?
#' @noRd
.is_generating = function(txt) {
  grepl("generat", txt, ignore.case = TRUE)
}
