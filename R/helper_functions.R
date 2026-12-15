######################################################################################################################################
######################################################################################################################################
#
# Helper Functions
#
######################################################################################################################################


######################################################################################################################################
## Get IUCN Notes
######################################################################################################################################
get_iucn <- function(local.result) {
  tryCatch(
    expr = {
      result <- stringr::str_extract(local.result, "[Ii][Uu][Cc][Nn].*?:.*?\\.")
      if (grepl(".*?:.*?\\(", result)) {
        result <- stringr::str_extract(local.result, "[Ii][Uu][Cc][Nn].*?:.*?\\(.*?\\).*?\\.")
      }
      result <- trimws(gsub(pattern = "Habitat:.*", replacement = "", x = result))
      result <- gsub("[Ii][Uu][Cc][Nn]|\\.|<i>|<\\/i>", "", result)
      year <- stringr::str_extract(result, "\\d{4}")
      result <- str_remove(result, "^.*?:")
      result <- str_remove(result, ",$")
      status <- trimws(gsub("\\d{4}", "", result))
      status <- trimws(str_remove(status, "^\\(\\)[; ]"))
      return(matrix(data = c(year, status), nrow = length(year), ncol = 2))},
    
    error = function(cond) {return(c("Error parsing IUCN year", "Error parsing IUCN status"))})
}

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
## Build the ECoF Data API Search Parameters for a Query
######################################################################################################################################
catalog_query <- function(query, type) {
  words <- unlist(strsplit(trimws(query), "\\s+"))
  if (length(words) == 1 && grepl("idae$|inae$", words)) {
    return(list(family = words)) #Family or subfamily
  }
  if (type == "Genus") {
    return(list(genus = query))
  }
  if (length(words) > 1) {
    return(list(genus = paste(utils::head(words, -1), collapse = " "), species = utils::tail(words, 1))) #Binomial or trinomial
  }
  if (grepl("^[[:upper:]]", words)) {
    return(list(genus = words))
  }
  return(list(species = words)) #Specific epithet
}

######################################################################################################################################
## Search Catalog to Retrieve local.result 
######################################################################################################################################
catalog_search <- function(query, type, unavailable = FALSE, resolve = FALSE) {
  path <- ifelse(type == "Species", "species", "genera")
  
  ##### Obtain Matching Names from Cal Acad #####
  local.result <- ecof_get_all(path, catalog_query(query, type))
  
  ##### Resolve Names if Necessary #####
  if((length(local.result) == 0) && (resolve == TRUE)){
    resolved.names <- Resolve_Names(NameInput = query)#Try fuzzy searching and resolving names
    if(length(resolved.names) > 0) {
      message(paste0("No results found for supplied taxon ", query, ".", " Trying the best resolved name ", resolved.names, "."))
      local.result <- ecof_get_all(path, catalog_query(resolved.names, type))
    }
  }
  
  ##### Remove Unavailable Names #####
  if (unavailable == FALSE) {
    local.result <- local.result[vapply(local.result, function(x) isTRUE(x$available), logical(1))]
  }
  
  ##### Retrieve the Full Record of Each Name #####
  local.result <- lapply(local.result, function(x) ecof_get(paste0(path, "/", x$id))$result)
  return(local.result)
}

######################################################################################################################################
## Get Focal Taxon Name, Author of Description, and Infrasubspecific Tag
######################################################################################################################################
get_focal_name <- function(local.result){
  described.in <- ecof_field(local.result$described_in)
  epithet <- ecof_field(local.result$epithet)
  infrasub <- ecof_field(local.result$name) #Name is the original genus (and species), infrasubspecific tag, and epithet
  if (!is.na(described.in) && startsWith(infrasub, described.in)) {infrasub <- substring(infrasub, nchar(described.in) + 1)}
  if (!is.na(epithet) && endsWith(infrasub, epithet)) {infrasub <- substring(infrasub, 1, nchar(infrasub) - nchar(epithet))}
  Author <- paste_fields(c(ecof_field(local.result$author), ecof_field(local.result$qualification), ecof_field(local.result$year)))
  RefPage <- paste_fields(c(ecof_field(local.result$original_description$pages), ecof_field(local.result$original_description$illustrations)), sep = ", ")
  return(c(NominalTaxa = paste_fields(c(described.in, epithet)), Author = Author, DescriptionRef = ecof_field(local.result$reference_id),
           RefPage = RefPage, DescriptionYear = ecof_field(local.result$year), Infrasubspecific = ecof_field(infrasub)))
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
  history <- ecof_field(local.result$status_history, italics = TRUE)
  if (is.na(history)) {
    return(history.dat)
  }
  changes <- trimws(unlist(str_split(history, "\\u258c"))) # Split history records on their markers
  changes <- changes[nzchar(changes)]
  changes <- gsub("et al,","et al.",changes) # Handle issues of commas in et al.
  
  changes <- changes[grepl("\\*| --", changes)] # Keep records with a name or a list of references

  for (change.index in seq_along(changes)) { # Process each record one by one
    statement <- str_remove(changes[change.index], " -- \\(.*") # Status and name, which come before the list of references
    tax.status <- trimws(str_extract(statement, "^[^*]*")) # Obtain taxa status, which comes before the name in italics
    nom.status <- str_match_all(statement, "\\*(.+?)\\*")[[1]][,2] # Obtain the names in italics
    if (grepl("[Hh]ybrid", tax.status) && length(nom.status) > 1) {
      nom.status <- paste(nom.status[1], "x", nom.status[2])
    }
    # Find any notes between the authorship of the name and the list of references
    notes <- trimws(gsub(pattern = "^[12]\\d\\d\\d\\)?\\,?| --|\\*", replacement = "",
                         x = str_extract(string = changes[change.index], pattern = "[12]\\d\\d\\d\\)?.* --")))
    references <- tax_hist_changes(changes[change.index])
    current.history <- data.frame(Status = ifelse(nzchar(tax.status), tax.status, NA), RecognizedNomenclature = nom.status[1],
                                  Authority = references[[1]], RefNo = references[[2]], Notes = ifelse(nzchar(notes), notes, NA), stringsAsFactors = FALSE)
    history.dat <- rbind(history.dat, current.history)
  }
  return(history.dat)
}

######################################################################################################################################
## Parse Taxon History Changes
######################################################################################################################################
tax_hist_changes <- function(changes) {
  ref.dat <- str_match(changes, "-- \\((.*)\\)")[,2] # References are listed in parentheses after two hyphens
  if (is.na(ref.dat)) {
    return(list(NA_character_, NA_character_))
  }
  split.refs <- trimws(unlist(str_split(ref.dat, ",")))
  
  nom.refs <- c()
  for (i in seq_along(split.refs)) {
    last <- length(nom.refs)
    if (last > 0 && (!grepl(":|\\[ref\\.", nom.refs[last]) || grepl("^[0-9]", split.refs[i]))) {
      nom.refs[last] <- paste(nom.refs[last], split.refs[i], sep = ", ") # Handle cases when authors or pages contain a comma
    } else {
      nom.refs <- c(nom.refs, split.refs[i])
    }
  }
  
  nom.ref.no <- str_match(nom.refs, "\\[ref\\. ?(\\d+)\\]")[,2] # Extract the reference number
  nom.ref <- trimws(str_remove(str_remove(nom.refs, "\\[ref\\..*?\\]"), ":.*")) # Author and year, stopping before the page number
  nom.ref[grepl("^[0-9]*$", nom.ref)] <- NA # If no author, set to NA
  return(list(nom.ref, nom.ref.no))
}
