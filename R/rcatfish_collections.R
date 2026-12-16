#' Accesses the Eschmeyer's Catalog of Fishes Guide to Fish Collections
#' 
#' @param query Character Vector of search terms to search for. Default is NULL.
#' @param abbreviation Character vector containing the musuem collection code(s). Default is NULL. 
#' @param country Character vector of country names to search for. Default is NULL.
#' @param phrase Logical. Should query be passed as a quoted phrase (e.g. "Museum of Zoology"). Default is FALSE. A query of more than one word requires phrase = TRUE, as the ECoF Data API matches the query as a phrase within the names of a collection.
#' @param sleep.time Numeric. Time in seconds to sleep between queries. Default is 0, as the ECoF Data API enforces its own request limits.
#' @param verbose Logical. Should query progress be messaged to the screen? Default is TRUE.
#' @return Data frame, in which each row is a natural history collection and each column the corresponding collection information (see itemized list below).
#' \itemize{
#'   \item Code - Character. Natural history collection abbreviation code.
#'   \item Name  - Character. Full name of the natural history collection.
#'   \item Country  - Character. Country of the natural history collection.
#'   \item OtherAbbr - Character. Other and previous abbreviation(s) used for that natural history collection.
#'   \item OldName - Character. Previous name(s) used by the natural history.
#'   \item NewName - Character. New name(s) of the natural history collection.
#'   \item WebPage - Character. URL for the webpage of the natural history collection if one exists.
#'   \item CollectionDB - Character. URL for accessing the collection database of the natural history collection if one exists.
#'   \item TypesDB - Character. URL for accessing the type database of the natural history collection if one exists.
#'   \item Remarks - Character. Additional information about the natural history collection (e.g. includes specimens from other collections, closed, etc.).
#'   \item Publications - Character. Comma separated character vector of Eschmeyer's Catalog of Fishes reference numbers citing the natural history collection.
#' }
#' @details This function retrieves and parses natural history collection data from the Eschmeyer's Catalog of
#' Fishes. Returned information includes the collection abbreviation, country, alternate abbreviations,
#' old and new collection names, websites and databases associated with the collection, remarks, and
#' publications associated with the collection. The data are read from the Eschmeyer's Catalog of Fishes (ECoF) Data API, which requires an API key (see \code{vignette("rcatfish-vignette")}).
#' 
#' It is important that search criteria match exactly how they are on the Catalog of Fishes, otherwise
#' data will not be found (case must match, spelling, etc.). Users wishing to query more than one query
#' mixed with either a country or abbreviation should note that all parameters must be of equal length, so if searching
#' two queries both in U.S.A., the country should be supplied twice (see the final example in the examples below).
#' @examplesIf interactive()
#' #Search Museum Code For UMMZ (University of Michigan Museum of Zoology)
#' my.collections <- rcatfish_collections(abbreviation = "UMMZ", country = NULL, 
#' query = NULL, verbose = TRUE)
#' \donttest{
#' #Search For Collections in France
#' my.collections <- rcatfish_collections(abbreviation = NULL, country = "France", query = NULL)
#' #Search For Collections in The United States that are in Illinois
#' my.collections <- rcatfish_collections(abbreviation = NULL, country = "U.S.A.", query = "Illinois")
#' #Search For Collections in the United States that are in California & Alaska.
#' my.collections <- rcatfish_collections(abbreviation = NULL, country = rep("U.S.A.",2), 
#' query = c("California","Alaska"), sleep.time = 10)
#' #Search for Collections with Museum of Zoology in the name
#' my.collections <- rcatfish_collections(query = "Museum of Zoology", phrase = TRUE)
#' }
#' @author Samuel R. Borstein
#' @references 
#' Fricke, R. & Eschmeyer, W.N. (Year Accessed). Eschmeyer's Catalog of Fishes: Guide to Fish Collections. https://researcharchive.calacademy.org/research/ichthyology/catalog/collections.asp.
#' 
#' ECoF Data API. California Academy of Sciences. https://collections.calacademy.org/ecof/data/docs
#' @export

rcatfish_collections <- function(query = NULL, abbreviation = NULL, country = NULL, phrase = FALSE, sleep.time = 0, verbose = TRUE){
  if(phrase == FALSE && any(grepl("\\s", trimws(query)))){
    stop("A query of more than one word is matched as a phrase by the ECoF Data API. Set phrase = TRUE to search for it")
  }
  collection.columns <- c("Code","Name","Country","OtherAbbr","OldName","NewName","WebPage","CollectionDB","TypesDB","Remarks","Publications")
  collections.final<- data.frame(matrix(NA_character_, ncol = 11,nrow = 0),stringsAsFactors = FALSE)
  colnames(collections.final)<-collection.columns
  max.length<-max(length(abbreviation), length(country), length(query))
  for(query.index in seq_len(max.length)){
    if (verbose == TRUE) {
      message(paste0("Now on query ",query.index, " of ", max.length))
    }
    search <- list(code = abbreviation[query.index], country = country[query.index], name = query[query.index])#Add in search values
    search <- search[!sapply(search, function(x) is.null(x) || is.na(x))]
    local.result <- ecof_get_all("collections", search)#Retrieve the collections
    current.dat<- data.frame(matrix(NA_character_, ncol = 11,nrow = length(local.result)),stringsAsFactors = FALSE)
    colnames(current.dat)<-collection.columns
    for(record.index in seq_along(local.result)){
      current.result <- local.result[[record.index]]
      current.dat$Code[record.index] <- ecof_field(current.result$code)
      current.dat$Name[record.index] <- ecof_field(current.result$name)
      current.dat$Country[record.index] <- ecof_field(current.result$country)
      current.dat$OtherAbbr[record.index] <- paste_fields(unlist(current.result$other_codes), sep = ", ")
      current.dat$OldName[record.index] <- ecof_field(current.result$old_name)
      current.dat$NewName[record.index] <- ecof_field(current.result$new_name)
      current.dat$WebPage[record.index] <- ecof_field(current.result$web_site)
      current.dat$CollectionDB[record.index] <- ecof_field(current.result$collection_database)
      current.dat$TypesDB[record.index] <- ecof_field(current.result$type_database)
      current.dat$Remarks[record.index] <- ecof_field(current.result$remarks)
      current.dat$Publications[record.index] <- ecof_field(current.result$type_catalog_references)
    }
    collections.final<-rbind.data.frame(collections.final,current.dat)
    if (query.index != max.length) {
      Sys.sleep(sleep.time)#Sleep between queries
    }
  }
    return(collections.final)
}
