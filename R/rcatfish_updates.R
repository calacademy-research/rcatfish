
#' Access catalog changes and additions
#' 
#' @description This function is used to access the Eschmeyer's Catalog of Fishes Summary of Changes and Additions.
#' 
#' @param changes Logical. Should the function return the table of changes to the catalog? Default is TRUE.
#' @param author.changes Logical. Should the function return the table of author and year changes to the catalog? Default is TRUE.
#' @param spell.changes Logical. Should the function return the table of spelling changes to the catalog? Default is TRUE.
#' @param added.genera Logical. Should the function return genera added to the catalog? Default is TRUE.
#' @param added.species Logical. Should the function return species added to the catalog? Default is TRUE.
#' @details This function displays the information on the "Changes and Additions" tab of Eschmeyer's Catalog of Fishes. The catalog updates this information monthly with changes to the catalog, new genus information, and new species information. Each updates removes the last month's information, so data obtained through this function is only representative of the changes and additions made since the previous update. The data are read from the Eschmeyer's Catalog of Fishes (ECoF) Data API, which requires an API key (see \code{vignette("rcatfish-vignette")}).
#' @return A named list. Names include UpdateDate, Changes, AuthorshipChanges, AddedGenera, and AddedSpecies. UpdateDate will always be returned and is a character string of the date the catalog was updated. Changes, AddedGenera, and AddedSpecies summarize changes to the catalog, changes to authorship information, genera added to the catalog, and species added to the catalog respectively. The elements returned are based on which parameters are set to TRUE. An itemized list describing the contents in the columns of the data returned is described below.
#' \itemize{
#'   \item Original.Taxon - Character. The original taxonomic name in the database.
#'   \item Was - Character. Previous status of the taxon in the database.
#'   \item Previous.Taxon - Character. Previous taxonomic name in the database.
#'   \item Now - Character. Current status of the taxon in the database following the update.
#'   \item Current.Taxon - Character. Current taxonomic name in the database for the taxon following the update.
#'   \item Taxon - Character. Taxon (of any rank) whose citation was updated.
#'   \item Previous.Author - Character. Authorship information of the citation before the update.
#'   \item Current.Author - Character. Authorship information of the citation following the update.
#'   \item Species.Name - Character. Current taxonomic name in the database for the taxon following the update.
#'   \item Genus.Name - Character. Name of the new genus added to the database following the update.
#'   \item Authors - Character. Authorship for new taxonomic names added to the database following the update.
#'   \item Year   - Character. Year for new taxonomic names added to the database following the update.
#'   \item Region - Character. Region new taxa added to the database are known to occur in.
#'   \item Was.Spelled - Character. Previous spelling of the taxon in the database.
#'   \item Now.Spelled - Character. Revised spelling of the taxon in the database.
#'   }
#' @examplesIf interactive()
#' \donttest{
#' # return all available data
#' myList <- rcatfish_updates(changes = TRUE, added.genera = TRUE, added.species = TRUE)
#' }
#' @author Brandon E. Dominy, Samuel R. Borstein
#' @references 
#' Fricke, R., van der Laan, R. & Fong, J.D. (Year Accessed). Eschmeyer’s Catalog of Fishes: Changes and Additions. https://researcharchive.calacademy.org/research/ichthyology/catalog/ChangeSummary.asp.
#' 
#' ECoF Data API. California Academy of Sciences. https://collections.calacademy.org/ecof/data/docs
#' @export
#' @import stringr

rcatfish_updates <- function(changes = TRUE, author.changes = TRUE, spell.changes = TRUE, added.genera = TRUE, added.species = TRUE) {
  
  if(any(c(is.logical(changes), is.logical(author.changes), is.logical(spell.changes),is.logical(added.genera),is.logical(added.species))==FALSE)){
    stop("'changes', 'author.changes', 'added.genera', and 'added.species' must be provided as logical values")
  }
  
  fields <- function(records, field) {as.character(sapply(records, field))} # One value per record
  
  ########################### Accessing Catalog Changes ###########################
  updates <- ecof_get("changes")
  
  ###################### Retrieve Date of Catalog Update #######################        
  updatedOn <- paste("Updated on", format_edition(updates$catalog_edition))
  
  ######################## Retrieve Changes and Authorship Updates to Catalog #########################         
  blank <- function(x) {ifelse(is.na(ecof_field(x)), "", ecof_field(x))} # Missing authors are returned as empty text
  tbl.changes.split.author <- data.frame(Original.Taxon = fields(updates$status_changes, function(x) ecof_field(x$name)),
                                         Was = fields(updates$status_changes, function(x) ecof_field(x$was$status)),
                                         Previous.Taxon = fields(updates$status_changes, function(x) ecof_field(x$was$name)),
                                         Previous.Author = fields(updates$status_changes, function(x) blank(x$was$author)),
                                         Now = fields(updates$status_changes, function(x) ecof_field(x$now$status)),
                                         Current.Taxon = fields(updates$status_changes, function(x) ecof_field(x$now$name)),
                                         Current.Author = fields(updates$status_changes, function(x) blank(x$now$author)), stringsAsFactors = FALSE)
  changesAuthor <- data.frame(Taxon = fields(updates$author_changes, function(x) ecof_field(x$name)),
                              Previous.Author = fields(updates$author_changes, function(x) ecof_field(x$was_author)),
                              Current.Author = fields(updates$author_changes, function(x) ecof_field(x$now_author)), stringsAsFactors = FALSE)
  changesSpelling <- data.frame(Was.Spelled = fields(updates$spelling_changes, function(x) ecof_field(x$was)),
                                Now.Spelled = fields(updates$spelling_changes, function(x) ecof_field(x$now)), stringsAsFactors = FALSE)
  
  if (nrow(changesAuthor) == 0) {author.changes <- FALSE} # If there are no authorship changes, do not return author data
  if (nrow(changesSpelling) == 0) {spell.changes <- FALSE} # If there are no spelling changes, do not return spelling data
  
  ######################## Retrieve Genera and Species Added to Catalog #########################
  if (length(updates$added_genera) == 0) { # If there are no added genera, fill table with NA values
    newGenera <- data.frame(Genus.Name = NA, Authors = NA, Year = NA)
  } else {
    author <- fields(updates$added_genera, function(x) ecof_field(x$author)) # Authors followed by the year
    newGenera <- data.frame(Genus.Name = fields(updates$added_genera, function(x) ecof_field(x$name)),
                            Authors = trimws(str_remove(author, "\\d{4}.*$")),
                            Year = as.numeric(str_extract(author, "\\d{4}")), stringsAsFactors = FALSE)
  }
  if (length(updates$added_species) == 0) { # If there are no added species, fill table with NA values
    newSpecies <- data.frame(Species.Name = NA, Authors = NA, Year = as.numeric(NA), Region = NA)
  } else {
    author <- fields(updates$added_species, function(x) ecof_field(x$author)) # Authors followed by the year
    newSpecies <- data.frame(Species.Name = fields(updates$added_species, function(x) ecof_field(x$name)),
                             Authors = trimws(str_remove(author, "\\d{4}.*$")),
                             Year = as.numeric(str_extract(author, "\\d{4}")),
                             Region = str_remove(fields(updates$added_species, function(x) ecof_field(x$distribution)), "\\.$"), stringsAsFactors = FALSE)
  }
  
  ############################## Build Output List ##############################
  outputList <- list(updatedOn) # Always add date of update to output list
  names(outputList) <- "UpdateDate"
  if (changes) { # If changes == TRUE, add catalog changes to output list
    outputList$Changes <- tbl.changes.split.author
  }
  if (author.changes) { # If author.changes == TRUE, add authorship changes to output list
    outputList$AuthorshipChanges <- changesAuthor
  }
  if (spell.changes) { # If spell.changes == TRUE, add spelling changes to output list
    outputList$SpellingChanges <- changesSpelling
  }
  if (added.genera) { # If added.genera == TRUE, add new genera to output list
    outputList$AddedGenera <- newGenera
  }
  if (added.species) { # If added.species == TRUE, add new species to output list
    outputList$AddedSpecies <- newSpecies
  }
  
  return(outputList) # Return output list
}
