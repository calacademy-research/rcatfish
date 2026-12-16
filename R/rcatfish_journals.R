#' Search for journals in the Catalog of Fishes
#' @param query Character vector to search for.
#' @param phrase Logical. Should query be passed as a quoted phrase (e.g. "Journal of Zoology"). Default is FALSE.
#' @param sleep.time Numeric. Time in seconds to sleep between queries. Default is 0, as the ECoF Data API enforces its own request limits.
#' @param verbose Logical. Should query progress be messaged to the screen? Default is TRUE.
#' @return Two column data frame. The first column contains the name of the query and the second column contains information on the journal.
#' @details This function returns information on the journals cited in the Eschmeyer's Catalog of Fishes. The data are read from the Eschmeyer's Catalog of Fishes (ECoF) Data API, which requires an API key (see \code{vignette("rcatfish-vignette")}).
#' @examplesIf interactive()
#' \donttest{
#' my.journals<-rcatfish_journals(query="Cichlid")
#' my.journals<-rcatfish_journals(query="Evolution")
#' }
#' @author Samuel R. Borstein
#' @references 
#' Fricke, R. & Eschmeyer, W.N. (Year Accessed). Eschmeyer’s Catalog of Fishes: Journals. https://researcharchive.calacademy.org/research/ichthyology/catalog/journals.asp
#' 
#' 
#' ECoF Data API. California Academy of Sciences. https://collections.calacademy.org/ecof/data/docs
#' @export

rcatfish_journals<-function(query, phrase = FALSE,sleep.time = 0, verbose = TRUE){
  journal.dat <- data.frame(Query = character(0), Journals = character(0), stringsAsFactors = FALSE)
  for(query.index in seq_along(query)){
    if (verbose == TRUE) {
      message(paste0("Now on query ",query.index, " of ", length(query), ", ",query[query.index]))
    }
    local.results <- ecof_get_all("journals", list(q = query[query.index], phrase = tolower(phrase == TRUE)))#Perform search
    if(length(local.results)==0){
      warning(paste0("No results found for supplied query ",query[query.index]))
      next
    }
    refs <- sapply(local.results, function(x) paste_fields(c(ecof_field(x$name), ecof_field(x$full_name), ecof_field(x$remarks))))#Journal name and remarks
    current.refs<-data.frame(Query = query[query.index], Journals = refs,stringsAsFactors = FALSE)
    journal.dat <- rbind.data.frame(journal.dat,current.refs,stringsAsFactors = FALSE)
    if (query.index != length(query)) {
      Sys.sleep(sleep.time)#Sleep between queries
    }
  }
  return(journal.dat)
}
