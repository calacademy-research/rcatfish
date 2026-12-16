######################################################################################################################################
######################################################################################################################################
#
# Helper Functions
#
######################################################################################################################################


######################################################################################################################################
## Resolve Names
######################################################################################################################################
Resolve_Names <- function(NameInput){
  #Below pings the Global Names Verifier API to perform a query
  VerifyNames <- httr::POST("https://verifier.globalnames.org/api/v1/verifications", 
                            config = httr::add_headers(accept = "application/json", `Content-Type` = "application/json"),
                            body = jsonlite::toJSON(list(nameStrings=c(NameInput))))
  #Convert to machine readable
  VerifyNames.Res <- jsonlite::fromJSON(rawToChar(VerifyNames$content))
  if(!VerifyNames.Res$names$matchType=="NoMatch"){#if result is anything other than no match, proceed
    if(VerifyNames.Res$names$cardinality == VerifyNames.Res$names$bestResult$matchedCardinality){#Check cardinality match
      return(VerifyNames.Res$names$bestResult$matchedCanonicalFull)
    }else{
      message(paste0("Unable to resolve query ", NameInput))
    }
  }else{
    message(paste0("Unable to resolve query ", NameInput))
  }
}

######################################################################################################################################
## Get Scientific Names From Common Names
######################################################################################################################################
GetSci <- function(query = query, language = language){
  message(paste0("Now matching common names to scientific names"))
  SciNames <- data.frame(matrix(nrow = 0, ncol = 3))
  colnames(SciNames) <- c("Query","Species","ComName")
  for(i in 1:length(query)){
    NameQuery <- rfishbase::common_to_sci(query[i], Language = language)
    Current.Dat <- cbind.data.frame(rep(query[i],dim(NameQuery)[1]),NameQuery$Species,NameQuery$ComName)
    SciNames <- rbind.data.frame(SciNames,Current.Dat)
  }
  return(SciNames)
}

######################################################################################################################################
## Search Catalog to Retrieve local.result
######################################################################################################################################
catalog_search <- function(query, type, unavailable = FALSE, resolve = FALSE, phrase = FALSE) {
  path <- ifelse(type == "Species", "species", "genera")

  ##### Obtain Data from Cal Acad #####
  search <- list(phrase = tolower(phrase == TRUE), available_only = tolower(unavailable == FALSE), detail = "true")
  local.result <- ecof_get_all(path, c(list(q = query), search), per.page = 200)

  ##### Resolve Names if Necessary #####
  if((length(local.result) == 0) && (resolve == TRUE)){
    resolved.names <- Resolve_Names(NameInput = query)#Try fuzzy searching and resolving names
    if(length(resolved.names) > 0) {
      message(paste0("No results found for supplied taxon ", query, ".", " Trying the best resolved name ", resolved.names, "."))
      local.result <- ecof_get_all(path, c(list(q = resolved.names), search), per.page = 200)
    }
  }

  return(local.result)
}

######################################################################################################################################
## Parse Status Data
######################################################################################################################################
get_current_status <- function(local.result) {
  result <- ecof_field(local.result$current_status_text, italics = TRUE) #Status as the catalog's pages word it, e.g. "Valid as *Salmo trutta* Linnaeus 1758."
  status <- str_remove(trimws(str_extract(result, "^[^*]*")), "\\.$") #The wording before the name in italics
  return(status)
}

######################################################################################################################################
## Get Focal Taxon Name, Author of Description, and Infrasubspecific Tag
######################################################################################################################################
get_focal_name <- function(local.result){
  described.in <- ecof_field(local.result$described_in)
  epithet <- ecof_field(local.result$epithet)
  Author <- paste_fields(c(ecof_field(local.result$author), ecof_field(local.result$qualification), ecof_field(local.result$year)))
  RefPage <- paste_fields(c(ecof_field(local.result$original_description$pages), ecof_field(local.result$original_description$illustrations)), sep = ", ")
  return(c(NominalTaxa = paste_fields(c(described.in, epithet)), Author = Author, DescriptionRef = ecof_field(local.result$reference_id),
           RefPage = RefPage, DescriptionYear = ecof_field(local.result$year), Infrasubspecific = ecof_field(local.result$infrasubspecific_rank)))
}

######################################################################################################################################
## Parse Type Information
######################################################################################################################################
get_types <- function(local.result){
  type.vec<-rep(NA_character_,8)#make vector to store type information
  names(type.vec)<-c("Holotype","Paratype","Lectotype","Paralectotype","Neotype","Syntype", "NoTypes", "Other")#name types
  
  primary.kind <- ecof_field(local.result$primary_type$kind)
  primary <- ecof_field(local.result$primary_type$specimens)
  primary.type <- str_extract(primary.kind, "^Holotype|^Lectotype|^Neotype")
  if (!is.na(primary.type)) {
    type.vec[primary.type] <- primary
  } else if (is.na(primary.kind) && grepl("^No types? known\\.?$", primary)) {
    type.vec["NoTypes"] <- primary
  } else {
    type.vec["Other"] <- paste_fields(c(primary.kind, primary), sep = ": ")#Primary types of another kind are kept for the Miscellaneous column
  }
  
  other <- ecof_field(local.result$other_types)
  other.type <- str_extract(other, "^(Paratype|Paralectotype|Syntype)(?=s?:)")
  if (!is.na(other.type)) {
    type.vec[other.type] <- trimws(str_remove(other, "^.*?:"))
  } else {
    type.vec["Other"] <- paste_fields(c(type.vec["Other"], other))
  }
  type.vec[1:7] <- str_remove(type.vec[1:7], "\\.$")
  return(type.vec)
}

######################################################################################################################################
## Parse Taxon History
######################################################################################################################################
get_taxon_history <- function(local.result) {
  history.dat <- data.frame(Status = character(0), RecognizedNomenclature = character(0), Authority = character(0), RefNo = character(0), Notes = character(0), stringsAsFactors = FALSE)

  for (change in local.result$status_history_list) { # Process each record one by one
    if (!isTRUE(change$parsed)) {next} # Skip remarks that do not state a status
    tax.status <- trimws(str_extract(ecof_field(change$text, italics = TRUE), "^.*?(?=\\*| --|$)")) # Obtain taxa status as worded, which comes before the name in italics
    authority <- sapply(change$citations, function(x) ecof_field(x$authority))
    ref.no <- sapply(change$citations, function(x) ecof_field(x$reference_id))
    if (length(change$citations) == 0) {
      authority <- ref.no <- NA_character_
    }
    current.history <- data.frame(Status = ifelse(nzchar(tax.status), tax.status, NA), RecognizedNomenclature = ecof_field(change$name),
                                  Authority = authority, RefNo = ref.no, Notes = ecof_field(change$note), stringsAsFactors = FALSE)
    history.dat <- rbind(history.dat, current.history)
  }
  return(history.dat)
}
