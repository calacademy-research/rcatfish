#' Search for references in Eschmeyer's Catalog of Fishes
#' 
#' @description Search for references in the Catalog of Fishes by keyword or reference number.
#' @param query Either a character vector of keywords to search for or a numeric vector with reference numbers
#' @param type Either "RefNo" if searching for a reference number or "keyword" if searching by keywords
#' reference numbers.
#' @param sleep.time Numeric. Time in seconds to sleep between queries. Default is 0, as the ECoF Data API enforces its own request limits.
#' @param verbose Logical. Should query progress be messaged to the screen? Default is TRUE.
#' @details This function searches Catalog of Fishes references through the ECoF Data API, which requires
#' an API key (see \code{vignette("rcatfish-vignette")}). Users can supply either a keyword 
#' (i.e. cichlidae, revision, etc.) or a reference number to retrieve reference information. A keyword is
#' matched against the titles and the author names of the references. It is not matched against journal
#' names or remarks, as the API has no search of the full text of a reference.
#' @return A data.frame containing columns for the query, reference number, and full citation.
#' @examplesIf interactive()
#' \donttest{
#' #Perform a search of references that contain the keyword Amphilophus.
#' my.refs<-rcatfish_references(query = "Amphilophus", type = "keyword")
#' #Perform a search of references based on a Catalog of Fishes reference number
#' my.refs<-rcatfish_references(query = 2787, type = "RefNo")
#' }
#' @author Samuel R. Borstein, Brian C. O'Meara
#' @references 
#' Fricke, R. (Year Accessed). Eschmeyer's Catalog of Fishes: References. https://researcharchive.calacademy.org/research/ichthyology/catalog/fishcatmain.asp
#' 
#' ECoF Data API. California Academy of Sciences. https://collections.calacademy.org/ecof/data/docs
#' @export
#' 
rcatfish_references<-function(query, type, sleep.time = 0, verbose = TRUE){
  if(length(type) > 1){#Check length of type. Must be 1.
    stop("Length of argument type must be 1")
  }
  
  stopifnot("Argument type must be either RefNo or keyword" = type %in% c("RefNo", "keyword"))#Error if type is not a valid option
  
  ResTable<-data.frame(Query = character(0), RefNo = character(0), Reference = character(0), stringsAsFactors = FALSE)
  for(query.index in seq_along(query)){
    if (verbose == TRUE) {
      message(paste0("Now on query ",query.index, " of ", length(query), ", ",query[query.index]))
    }
    if(type == "RefNo"){
      local.results <- list(ecof_get(paste0("references/", query[query.index]), missing.ok = TRUE)$result)#Retrieve the reference by its number
      local.results <- local.results[lengths(local.results) > 0]
    }else{
      local.results <- c(ecof_get_all("references", list(title = query[query.index])),
                         ecof_get_all("references", list(author = query[query.index])))#Search titles and authors
      local.results <- local.results[!duplicated(sapply(local.results, function(x) x$id))]
    }
    if(length(local.results)==0){
      warning(paste0("No results found for supplied query ",query[query.index]))
      next
    }
    current.res <- data.frame(Query = as.character(query[query.index]),
                              RefNo = sapply(local.results, function(x) as.character(x$id)),
                              Reference = sapply(local.results, format_reference), stringsAsFactors = FALSE)
    ResTable<-rbind(ResTable,current.res)
    if (query.index != length(query)) {
      Sys.sleep(sleep.time)#Sleep between queries
    }
  }
  return(ResTable)
}

#' Format a reference returned by the ECoF Data API as a citation
#' 
#' @param reference List. A reference record returned by the ECoF Data API.
#' @return Character vector of length one with the authors, year, date, title, journal, volume, pages, figures and remarks
#' @author Samuel R. Borstein
#' @noRd

format_reference <- function(reference){
  fields <- lapply(reference, ecof_field)
  date <- ifelse(is.na(fields$date), "", paste0(" (", fields$date, ")"))
  source <- paste_fields(c(fields$journal, fields$volume), sep = " ")
  source <- paste_fields(c(source, fields$pages), sep = ": ")
  source <- paste_fields(c(source, fields$figures), sep = ", ")
  citation <- c(paste0(fields$authors, " ", fields$year, date, "."), fields$title, ifelse(is.na(source), NA, paste0(source, ".")), fields$remarks)
  return(paste_fields(citation, sep = " "))
}
