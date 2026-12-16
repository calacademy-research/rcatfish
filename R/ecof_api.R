######################################################################################################################################
######################################################################################################################################
#
# ECoF Data API
#
######################################################################################################################################

#' Base URL of the ECoF Data API
#'
#' @details Internal function. The URL is taken from the option rcatfish.api_url, then the environment variable ECOF_API_URL, then the California Academy of Sciences server.
#' @return Character vector of length one without a trailing slash
#' @noRd

ecof_api_url <- function() {
  url <- getOption("rcatfish.api_url", Sys.getenv("ECOF_API_URL"))
  if (!nzchar(url)) {
    url <- "https://collections.calacademy.org/ecof/data"
  }
  return(sub("/+$", "", url))
}

#' ECoF Data API key
#'
#' @details Internal function. The key is taken from the option rcatfish.api_key, then the environment variable ECOF_API_KEY.
#' @return Character vector of length one
#' @noRd

ecof_api_key <- function() {
  key <- getOption("rcatfish.api_key", Sys.getenv("ECOF_API_KEY"))
  if (!nzchar(key)) {
    stop("No ECoF Data API key found. Request a key at ", ecof_api_url(), "/ and set it in the environment variable ECOF_API_KEY, e.g. Sys.setenv(ECOF_API_KEY = \"ecof_...\"). See vignette('rcatfish-vignette').", call. = FALSE)
  }
  return(key)
}

#' Stop on an ECoF Data API error
#'
#' @param response An httr response with a status of 400 or more.
#' @details Internal function. Stops with the HTTP status and the message returned by the API.
#' @noRd

ecof_stop <- function(response) {
  status <- httr::status_code(response)
  error <- tryCatch(jsonlite::fromJSON(httr::content(response, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)$error,
                    error = function(cond) {return(NULL)})
  msg <- paste0("ECoF Data API request failed (HTTP ", status, "): ", error$message)
  if (status == 401) {
    msg <- paste0(msg, " Request a key at ", ecof_api_url(), "/ and set it in the environment variable ECOF_API_KEY.")
  }
  if (status == 429) {
    retry <- as.numeric(error$retry_after)
    available <- ifelse(is.null(error$available_on), format(Sys.time() + retry, "%Y-%m-%d %H:%M:%S %Z"), error$available_on)
    msg <- paste0(msg, " Retry in ", retry, " seconds (", available, ").")
  }
  stop(msg, call. = FALSE)
}

#' Send a GET request to the ECoF Data API
#'
#' @param path Character. Endpoint below /v1/, e.g. "species" or "references/2787".
#' @param query Named list of query parameters.
#' @param missing.ok Logical. Should NULL be returned if the API has no record with that id (HTTP 404)?
#' @details Internal function. When the last request allowed in the current minute has been used, the function waits for the next minute before returning.
#' @return The parsed JSON response as a list
#' @noRd

ecof_get <- function(path, query = list(), missing.ok = FALSE) {
  response <- httr::GET(url = paste0(ecof_api_url(), "/v1/", path), query = query,
                        httr::add_headers(`X-API-Key` = ecof_api_key()),
                        httr::user_agent(paste0("rcatfish/", utils::packageVersion("rcatfish"))))
  if (httr::status_code(response) == 404 && missing.ok == TRUE) {
    return(NULL)
  }
  if (httr::status_code(response) >= 400) {
    ecof_stop(response)
  }
  limits <- httr::headers(response)
  if (identical(limits[["x-ratelimit-remaining"]], "0")) {
    wait <- as.numeric(limits[["x-ratelimit-reset"]]) - as.numeric(Sys.time()) + 1
    message(paste0("Limit of ", limits[["x-ratelimit-limit"]], " requests per minute reached, waiting ", ceiling(wait), " seconds"))
    Sys.sleep(max(wait, 0))
  }
  return(jsonlite::fromJSON(httr::content(response, as = "text", encoding = "UTF-8"), simplifyVector = FALSE))
}

#' Retrieve every page of a list from the ECoF Data API
#'
#' @param path Character. Endpoint below /v1/ that returns its records in pages, e.g. "species" or "journals".
#' @param query Named list of query parameters.
#' @param per.page Numeric. Records per request. The API allows 500, or 200 for full species and genus records.
#' @return List with one element per record
#' @noRd

ecof_get_all <- function(path, query = list(), per.page = 500) {
  results <- list()
  page <- 1
  repeat {
    current <- ecof_get(path, query = c(query, list(page = page, per_page = per.page)))
    results <- c(results, current$results)
    if (length(current$results) == 0 || length(results) >= current$total) {
      break
    }
    page <- page + 1
  }
  return(results)
}

#' Convert a field of an ECoF Data API record to character
#'
#' @param x A field of a parsed JSON record.
#' @param italics Logical. Should the asterisks the API places around names in italics be kept? Default is FALSE.
#' @return Character vector of length one, NA if the field is null or empty
#' @noRd

ecof_field <- function(x, italics = FALSE) {
  if (is.null(x) || !nzchar(trimws(x))) {
    return(NA_character_)
  }
  x <- trimws(as.character(x))
  if (italics == FALSE) {
    x <- gsub("\\*(.+?)\\*", "\\1", x)
  }
  return(x)
}

#' Paste the fields of a record that are not NA
#' 
#' @param x Character vector.
#' @param sep Character. Separator placed between the fields.
#' @return Character vector of length one, NA if every field is NA
#' @noRd

paste_fields <- function(x, sep = " ") {
  x <- x[!is.na(x)]
  if (length(x) == 0) {
    return(NA_character_)
  }
  return(paste(x, collapse = sep))
}

#' Format the edition date of the catalog as the catalog's pages print it
#'
#' @param edition Character. Edition date returned by the ECoF Data API, e.g. "2026-12-15".
#' @return Character vector of length one, e.g. "15 Dec. 2026"
#' @noRd

format_edition <- function(edition) {
  edition <- as.POSIXlt(as.Date(edition))
  month <- month.abb[edition$mon + 1]
  return(paste0(edition$mday, " ", month, ifelse(month == "May", "", "."), " ", edition$year + 1900))
}
