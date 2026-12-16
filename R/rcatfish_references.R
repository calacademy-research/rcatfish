#' Search for references in Eschmeyer's Catalog of Fishes
#' 
#' @description Search for references in the Catalog of Fishes by keyword or reference number.
#' @param query Either a character vector of keywords to search for or a numeric vector with reference numbers
#' @param type Either "RefNo" if searching for a reference number or "keyword" if searching by keywords
#' reference numbers.
#' @param sleep.time Numeric. Time in seconds to sleep between queries. Default is 0, as the ECoF Data API enforces its own request limits.
#' @param verbose Logical. Should query progress be messaged to the screen? Default is TRUE.
#' @details This function searches Catalog of Fishes references through the Eschmeyer's Catalog of Fishes (ECoF) Data API, which requires
#' an API key (see \code{vignette("rcatfish-vignette")}). Users can supply either a keyword 
#' (i.e. cichlidae, revision, etc.) or a reference number to retrieve reference information.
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
  raw.query <- query
  ifelse(type=="RefNo",query<-paste("\"ref. ",query,"\"",sep=""),query<-query)
  for(query.index in seq_along(query)){
    if (verbose == TRUE) {
      message(paste0("Now on query ",query.index, " of ", length(query), ", ",raw.query[query.index]))
    }
    if(type == "RefNo"){
      local.results <- list(ecof_get(paste0("references/", raw.query[query.index]), missing.ok = TRUE)$result)#Retrieve the reference by its number
      local.results <- local.results[lengths(local.results) > 0]
    }else{
      local.results <- ecof_get_all("references", list(q = query[query.index]))#Perform search
    }
    if(length(local.results)==0){
      warning(paste0("No results found for supplied query ",query[query.index]))
      next
    }
    #Make reference from the citation, which holds the reference number between the date and the title
    current.res <- data.frame(Query = query[query.index],
                              RefNo = sapply(local.results, function(x) as.character(x$id)),
                              Reference = sapply(local.results, function(x) str_replace(ecof_field(x$citation), " \\[ref\\. \\d+\\] ", ". ")), stringsAsFactors = FALSE)
    ResTable<-rbind(ResTable,current.res)
    if (query.index != length(query)) {
      Sys.sleep(sleep.time)#Sleep between queries
    }
  }
  return(ResTable)
}
