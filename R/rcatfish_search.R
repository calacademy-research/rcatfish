#' Search for genera and species in the Eschmeyer's Catalog of Fishes
#' 
#' @param query Character or Character Vector containing the name or names of the taxon to search. A name can be a genus, a species (binomial or trinomial), a specific epithet (lower case), or a family or subfamily. Note, you can not mix common and scientific names as a query.
#' @param type Character either "Genus" or "Species" to search for genera and species respectively.
#' Note that only one of these options can be chosen.
#' @param unavailable Logical. Should the query be run with unavailable names include? Default is FALSE.
#' @param taxon.history Should a detailed history of taxonomic changes per taxa be returned (i.e. synonymization, raised to validity, authority, etc.). Default is FALSE.
#' @param resolve Logical. If a match for the query isn't found, should an attempt be made to resolve the name using taxize?
#' @param sleep.time Numeric. Time in seconds to sleep between queries. Default is 0, as the ECoF Data API enforces its own request limits.
#' @param phrase Logical. Not supported, as the ECoF Data API has no search of the full text of the catalog. The function stops if this is set to TRUE. Default is FALSE.
#' @param verbose Logical. Should query progress be messaged to the screen? Default is TRUE.
#' @param common.name Is the query a common name? Common names will be converted to scientific names for searching through rfishbase. Note, you can not mix common and scientific names as a query. This likely will only work for species searches. Default is FALSE.
#' @param language Language to perform common name search. Default is English.
#' @details This function searches for genera or species in the Catalog of Fishes through the ECoF Data API, which requires
#' an API key (see \code{vignette("rcatfish-vignette")}), and returns its
#' valid status, synonyms, and taxonomic history as well as reference numbers for the authority of
#' the citations. By default, the function returns basic information on a taxon, such as who described it, its current taxonomic status, type locality,
#' gender of the name, etc. If users choose taxon.history = TRUE, a detailed list of taxonomic information regarding nomenclature acts associated with the taxa is also returned.
#'
#' The query is matched against names, not against the full text of the catalog entries. A genus returns the names described in that genus or currently placed in it
#' (for type = "Genus", the genus and its synonyms). A binomial returns the name as described and every name whose current name is that species.
#' A family or subfamily returns its species or genera. The function makes one request to list the matching names and one request for each name returned,
#' and waits when the API's limit of requests per minute is reached, so a query that returns several hundred names takes several minutes.
#'
#' One problem a user may encounter is that the input taxon name must match directly to a name in the database
#' or the database will not return any information. While this remains true using this package, users can attempt to resolve names by setting resolve = TRUE.
#' When resolve = TRUE, rcatfish_search will use the Global Names Verifier (GNverifier) in an attempt to resolve the name, which will then be passed to downstream function calls.
#' This is meant to be useful, but we recommend using this option be cautious about what the GNverifier returns. A message will print to the screen notifying you what 
#' name the GNverifier resolved to be the best match and will be used, though we strongly recommend users check the resolved name does not deviate from their expectations (i.e. a homonym or similar name for a different group is not returned).
#' @return Data frames. If taxon.history = TRUE, a list of two data frames. In this case, the first data frame TaxonSummary contains information on the description and current
#' status of the taxa in the query, references to descriptions, and information on the type locality, types, family/subfamily, distribution, and habitat for species and type species
#' gender, status, and authorities for genera searches. The second data frame, TaxonHistory contains detailed information on the taxonomic history 
#' of a taxon, such as which authorities have viewed it as a synonym or valid since its description. An itemized list describing the contents in the columns of the data returned is described below.
#' \itemize{
#'   \item Query - Character. The submitted query.
#'   \item Nominal Taxa - Character. Nominal taxonomic names.
#'   \item Author - Character. Authorship of the species/Genus description.
#'   \item DescriptionRef - Character. Eschmeyer Catalog of Fishes reference number for the genus or species description.
#'   \item DescriptionYear - Numeric. Year in which taxon was described.
#'   \item Status - Character. Current status of the nominal taxon (Valid, Synonym, Uncertain, or Unknown).
#'   \item CurrentNomenclature - Character. Currently recognized taxonomic name of the taxon.
#'   \item CurrentAuthority - Character. Current authority for the valid name of the taxon.
#'   \item Holotype - Character. Catalog number of the holotype.
#'   \item Paratype - Character. Catalog number(s) of the paratypes.
#'   \item Lectotype - Character. Catalog number of the lectotype.
#'   \item Paralectotype - Character. Catalog number(s) of the paralectotype.
#'   \item Neotype - Character. Catalog number of the neotype.
#'   \item Syntype - Character. Catalog number(s) of the syntypes.
#'   \item NoTypes - Character. Specifies entries with currently no known types.
#'   \item TypeLocality - Character. Type locality of the taxon.
#'   \item Family - Character. Family the taxon belongs to.
#'   \item Subfamily - Character. Subfamily the taxon belongs to.
#'   \item Distribution - Character. Distribution of the species.
#'   \item Fresh - Numeric. Presence (1) in freshwater, otherwise NA.
#'   \item Brackish - Numeric. Presence (1) in brackish water, otherwise NA.
#'   \item Marine - Numeric. Presence (1) in marine water, otherwise NA.
#'   \item IUCNYear - Numeric. Year in which IUCN status was assessed.
#'   \item IUCNStatus - Character. Status in the IUCN list of threatened species.
#'   \item NomenclatureNotes - Character. Descriptive tags identifying status as a homonym, hybrid, nomen protectum, etc.
#'   \item TypeSpecies - Character. Type Species of the genus.
#'   \item Gender - Character. Gender of the taxon.
#'   \item TypeBy - Character. Type designation.
#'   \item Notes - Character. Any notes related to the taxon or taxonomic history (e.g. treated as a subspecies, availability of name, authorship issues, etc.).
#'   \item AsSubgenus - Character. If the taxon was described as a subgenus of another genus, provides information on the genus.
#'   \item Infrasubspecific - Character. Infrasubspecific designation if it exists. 
#'   \item Miscellaneous - Character. Additional information not captured in other columns (other type material, type catalogs, and comments).
#'   \item ResultCode - Character. A unique identifier for each nominal taxa, useful for linking table rows when homonyms are present.
#' }
#' @examplesIf interactive()
#' #An API key is required. Please see the vignette on how to get one with vignette('rcatfish-vignette').
#'
#' #Search for Abactochromis
#' my.search <- rcatfish_search(type = "Species", query = "Abactochromis",
#'   taxon.history = FALSE, resolve = FALSE)
#'
#' #Search for the genera Astatheros and Gasteropelecidae
#' \donttest{
#' my.search <- rcatfish_search(type = "Genus", query = c("Astatheros","Gasteropelecidae"),
#'   taxon.history = TRUE, resolve = FALSE)
#'
#' #Perform a species search for two different taxa
#' my.search<-rcatfish_search(type = "Species", query = c("Ctenopharynx",
#'   "Pseudocrenilabrus multicolor victoriae"), taxon.history = TRUE, resolve = FALSE)
#' }
#'
#' @references 
#' Fricke, R., Eschmeyer, W.N. & van der Laan, R. (Year Accessed). Eschmeyer's Catalog of Fishes: Genera, Species, References. https://researcharchive.calacademy.org/research/ichthyology/catalog/fishcatmain.asp
#'
#' ECoF Data API. California Academy of Sciences. https://collections.calacademy.org/ecof/data/docs
#' 
#' Mozzherin, D. (2025). GNverifier -- a reconciler and resolver of scientific names against more than 100 data sources. (v1.3.0). Zenodo. https://doi.org/10.5281/zenodo.17245658
#' @author Samuel R. Borstein, Brandon E. Dominy, Brian C. O'Meara 
#' @export

rcatfish_search<-function(query, type, unavailable = FALSE, taxon.history = FALSE, resolve = FALSE, sleep.time = 0, phrase = FALSE, verbose = TRUE, common.name = FALSE, language = "English"){
  if(length(type) > 1){#Check length of type. Must be 1.
    stop("Length of argument type must be 1")
  }

  stopifnot("Argument type must be either Genus or Species" = type %in% c("Species", "Genus", "species", "genus"))#Error if type is not a valid option
  type <- paste(toupper(substr(type, 1, 1)), substr(type, 2, nchar(type)), sep="")#force lower case first letter to upper so it works.

  if(type != "Species" && common.name == TRUE) {
    stop("Common names can only be searched by species")
  }

  if(phrase == TRUE) {
    stop("Phrase searches are not supported: the ECoF Data API matches the query against genus, species, family and subfamily names and has no search of the full text of the catalog")
  }

  if(type == "Species") {
    output <- rcatfish_search_species(query, unavailable, taxon.history, resolve, sleep.time, verbose, common.name, language)
  } else if (type == "Genus") {
    output <- rcatfish_search_genus(query, unavailable, taxon.history, resolve, sleep.time, verbose)
  }
  return(output)
}

####################################################################################
####################################################################################
####################################################################################
#
#  rcatfish_search_species
#
####################################################################################
####################################################################################
####################################################################################

rcatfish_search_species <- function(query, unavailable = FALSE, taxon.history = FALSE, resolve = FALSE, sleep.time = 0, verbose = TRUE, common.name = FALSE, language = "English") {
  ##### Retrieve Scientific Names from Common Names #####
  if (common.name == T) {
    all.common.names <- as.data.frame(GetSci(query = query, language = language))
    colnames(all.common.names) <- c("Query", "Species", "CommonName")
    query <- unique(all.common.names$Species)
    if(length(query)==0){
      stop("No scientific names found for common name(s) in query")
    }
  }

  #Make Tables to store results
  tax_sum_columns <- c("Query",	"NominalTaxa",	"Author",	"DescriptionRef", "RefPage", "DescriptionYear", "Status", "CurrentNomenclature", "CurrentAuthority",	"Holotype",	"Paratype",	"Lectotype",	"Paralectotype",	"Neotype",	"Syntype", "NoTypes", "TypeLocality",	"Family","Subfamily",	"Distribution", "Fresh","Brackish", "Marine", "IUCNYear", "IUCNStatus", "NomenclatureNotes", "Infrasubspecific", "Miscellaneous", "ResultCode")
  all.tax.sum <- data.frame(matrix(nrow = 0, ncol = length(tax_sum_columns)),stringsAsFactors = FALSE)
  colnames(all.tax.sum) <- tax_sum_columns

  tax_hist_columns <- c("Query","NominalTaxa","Status","RecognizedNomenclature","Authority","RefNo","Notes", "ResultCode")
  all.taxon.history <- data.frame(matrix(nrow = 0, ncol = length(tax_hist_columns)))
  colnames(all.taxon.history) <- tax_hist_columns

  for (TaxonIndex in seq_along(query)){
    if (verbose == TRUE) {
      message(paste0("Now on query ",TaxonIndex, " of ", length(query), " ",query[TaxonIndex]))
    }

    local.result  <- catalog_search(query[TaxonIndex], type = "Species", unavailable, resolve)
    if (length(local.result) > 0) {

      current.query.dat <- data.frame(matrix(NA_character_, nrow = length(local.result),ncol = length(tax_sum_columns)),stringsAsFactors = FALSE)#Set up data storage
      colnames(current.query.dat) <- tax_sum_columns
      current.query.dat[, c("Fresh", "Brackish", "Marine")] <- NA_real_

      current.query.dat$Query <- query[TaxonIndex]#Fill current query information
      for(result.index in 1:length(local.result)){
        #loop through results and fill in data
        current.result <- local.result[[result.index]]
        distribution <- ecof_field(current.result$distribution)
        types <- get_types(local.result = current.result)#obtain type information
        current.query.dat[result.index, c("NominalTaxa", "Author", "DescriptionRef", "RefPage", "DescriptionYear", "Infrasubspecific")] <- get_focal_name(local.result = current.result)#Obtain focal species, author, year, description reference, and infrasubspecific tag
        current.query.dat$Status[result.index] <- ecof_field(current.result$status)#status of taxon
        current.query.dat$CurrentNomenclature[result.index] <- ecof_field(current.result$current_name)
        current.query.dat$CurrentAuthority[result.index] <- ecof_field(current.result$current_author)
        current.query.dat[result.index, 10:16] <- types[1:7]#store type information
        current.query.dat$TypeLocality[result.index] <- str_remove(ecof_field(current.result$type_locality), "\\.$")#type locality
        current.query.dat$Family[result.index] <- ecof_field(current.result$family)
        current.query.dat$Subfamily[result.index] <- ecof_field(current.result$subfamily)
        current.query.dat$Distribution[result.index] <- trimws(str_remove(distribution, "[Ii][Uu][Cc][Nn].*?:.*?\\.(?= |$)"))#distribution without the IUCN status
        current.query.dat[result.index, c("Fresh", "Brackish", "Marine")] <- ifelse(unlist(current.result$habitat[c("freshwater", "brackish", "marine")]), 1, NA)#habitat data
        current.query.dat[result.index, 24:25] <- get_iucn(local.result = distribution) #Get IUCN date and status
        current.query.dat$NomenclatureNotes[result.index] <- ecof_field(current.result$status_detail) #Get nomenclature notes (homonym, nomen nudum, etc.)
        current.query.dat$Miscellaneous[result.index] <- str_remove(paste_fields(c(types["Other"], ecof_field(current.result$type_catalog), ecof_field(current.result$comments))), "\\.$")
        current.query.dat$ResultCode[result.index] <- paste(TaxonIndex, result.index, sep = "_")
      }
      all.tax.sum <- rbind.data.frame(all.tax.sum,current.query.dat)#store current data in data to return

      if (taxon.history == TRUE) {
        for (result.index in seq_along(local.result)) {
          ##### Process Nominal and Current Taxon History #####
          if (is.na(current.query.dat$Status[result.index])) {
            current.status <- "Currently no status"
          } else if (current.query.dat$Status[result.index] %in% c("Uncertain", "Unknown", "Synonym") && is.na(current.query.dat$CurrentNomenclature[result.index])) {
            current.status <- paste("Currently", tolower(current.query.dat$Status[result.index]))
          } else {
            current.status <- "Current"
          }
          taxon.history.dat <- combine_taxon_history(current.query.dat[result.index,], get_taxon_history(local.result[[result.index]]), current.status)
          all.taxon.history <- rbind.data.frame(all.taxon.history, taxon.history.dat)#combine current history with all history to be returned
        }
      }
    } else if (length(local.result) == 0) {
      warning(paste0("No results found for supplied taxon ",query[TaxonIndex]))#Warn users if query is not found
    }
    if (TaxonIndex != length(query)) {Sys.sleep(sleep.time)} #System sleep between queries
  }

  if (taxon.history == TRUE) {
    if (common.name == TRUE) {
      all.results <- list(all.tax.sum, all.taxon.history, all.common.names)
      names(all.results) <- c("TaxonSummary", "TaxonHistory", "CommonNames")
      return(all.results)
    } else if (common.name == FALSE) {
      all.results <- list(all.tax.sum, all.taxon.history)
      names(all.results) <- c("TaxonSummary", "TaxonHistory")
      return(all.results)
    }
  } else if (common.name == TRUE) {
    all.results <- list(all.tax.sum, all.common.names)
    names(all.results) <- c("TaxonSummary", "CommonNames")
    return(all.results)
  } else {
    return(all.tax.sum)
  }

}

####################################################################################
####################################################################################
####################################################################################
#
#  rcatfish_search_genus
#
####################################################################################
####################################################################################
####################################################################################

rcatfish_search_genus <- function(query, unavailable = FALSE, taxon.history = FALSE, resolve = FALSE, sleep.time = 0, verbose = TRUE) {
  #Make Tables to store results
  tax_sum_columns <- c("Query",	"NominalTaxa",	"Author",	"DescriptionRef", "DescriptionYear", "Status", "CurrentNomenclature", "CurrentAuthority",	"TypeSpecies", "Gender", "TypeBy",	"Family","Subfamily","Notes", "NomenclatureNotes", "AsSubgenus", "ResultCode")
  all.tax.sum <- data.frame(matrix(nrow = 0, ncol = length(tax_sum_columns)),stringsAsFactors = FALSE)
  colnames(all.tax.sum) <- tax_sum_columns

  tax_hist_columns <- c("Query","NominalTaxa","Status","RecognizedNomenclature","Authority","RefNo","Notes", "ResultCode")
  all.taxon.history <- data.frame(matrix(nrow = 0, ncol = length(tax_hist_columns)))
  colnames(all.taxon.history) <- tax_hist_columns

  genders <- c(m = "Masc.", f = "Fem.", n = "Neut.")

  for (TaxonIndex in seq_along(query)) {
    if (verbose == TRUE) {
      message(paste0("Now on query ",TaxonIndex, " of ", length(query), " ",query[TaxonIndex]))
    }

    local.result  <- catalog_search(query[TaxonIndex], type = "Genus", unavailable, resolve)

    if (length(local.result) > 0) {
      current.query.dat <- data.frame(matrix(NA_character_, nrow = length(local.result),ncol = length(tax_sum_columns)),stringsAsFactors = FALSE)#Set up data storage
      colnames(current.query.dat) <- tax_sum_columns

      current.query.dat$Query <- query[TaxonIndex]#Fill current query information
      for(result.index in 1:length(local.result)){
        #loop through results and fill in data
        current.result <- local.result[[result.index]]
        subgenus <- ecof_field(current.result$described_as_subgenus_of)
        type.by <- ecof_field(current.result$type_designation)
        current.query.dat$NominalTaxa[result.index] <- ecof_field(current.result$name)#add in the focal genus, author and year
        current.query.dat$Author[result.index] <- paste_fields(c(ecof_field(current.result$author), ecof_field(current.result$qualification), ecof_field(current.result$year)))
        current.query.dat$DescriptionRef[result.index] <- ecof_field(current.result$reference_id)
        current.query.dat$DescriptionYear[result.index] <- ecof_field(current.result$year)
        current.query.dat$Status[result.index] <- ecof_field(current.result$status)#get genus status
        current.query.dat$CurrentNomenclature[result.index] <- ecof_field(current.result$current_genus)
        current.query.dat$CurrentAuthority[result.index] <- ecof_field(current.result$current_author)
        current.query.dat$TypeSpecies[result.index] <- ecof_field(current.result$type_species$name)#get type species of genus
        current.query.dat$Gender[result.index] <- unname(genders[ecof_field(current.result$gender)])#get the gender of the genus
        current.query.dat$TypeBy[result.index] <- ifelse(is.na(type.by), NA, paste0(type.by, "."))#get what the type is by
        current.query.dat$Family[result.index] <- ecof_field(current.result$family)
        current.query.dat$Subfamily[result.index] <- ecof_field(current.result$subfamily)
        current.query.dat$Notes[result.index] <- ecof_field(current.result$comments)#Get notes on genus
        current.query.dat$NomenclatureNotes[result.index] <- ecof_field(current.result$status_detail) #Add in nomenclature notes (homonym, nomen nudum, etc.)
        current.query.dat$AsSubgenus[result.index] <- ifelse(is.na(subgenus), NA, paste("subgenus of", subgenus))
        current.query.dat$ResultCode[result.index] <- paste(TaxonIndex, result.index, sep = "_")
      }
      all.tax.sum <- rbind.data.frame(all.tax.sum,current.query.dat)#store current data in data to return

      if (taxon.history == TRUE) {
        for (result.index in seq_along(local.result)) {
          taxon.history.dat <- combine_taxon_history(current.query.dat[result.index,], get_taxon_history(local.result[[result.index]]), "Current")
          all.taxon.history <- rbind.data.frame(all.taxon.history, taxon.history.dat)#combine current history with all history to be returned
        }
      }
    } else if (length(local.result) == 0) {
      warning(paste0("No results found for supplied taxon ",query[TaxonIndex]))#Warn users if query is not found
    }
    if (TaxonIndex != length(query)) {Sys.sleep(sleep.time)} #System sleep between queries
  }
  if (taxon.history == TRUE) {
    all.results <- list(all.tax.sum, all.taxon.history)
    names(all.results) <- c("TaxonSummary", "TaxonHistory")
    return(all.results)
  } else {
    return(all.tax.sum)
  }
}

####################################################################################
####################################################################################
####################################################################################
#
#  combine_taxon_history
#
####################################################################################
####################################################################################
####################################################################################

#Combine the nominal status, the parsed taxon history, and the current status of one taxon
combine_taxon_history <- function(summary.dat, history.dat, current.status) {
  taxon.history.status <- data.frame(Status = c("Nominal Species", current.status), # Add status types
                                     RecognizedNomenclature = c(summary.dat$NominalTaxa, summary.dat$CurrentNomenclature), # Add in recognized nomenclature
                                     Authority = c(summary.dat$Author, summary.dat$CurrentAuthority), # Add authority info
                                     RefNo = c(summary.dat$DescriptionRef, NA), # Add in description ref
                                     Notes = NA_character_, stringsAsFactors = FALSE)
  taxon.history.dat <- rbind(taxon.history.status[1,], history.dat, taxon.history.status[2,])#combine taxon history with current/nominal data
  taxon.history.dat <- cbind(Query = summary.dat$Query, NominalTaxa = summary.dat$NominalTaxa, taxon.history.dat, ResultCode = summary.dat$ResultCode, stringsAsFactors = FALSE)
  rownames(taxon.history.dat) <- NULL
  return(taxon.history.dat)
}
