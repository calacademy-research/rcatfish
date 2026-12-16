#' Retrieve the current version Number of the Eschmeyer's Catalog of Fishes Being Used
#' 
#' @description Returns the current version of Catalog of Fishes being used in the R session
#' @details The date of the edition of the catalog is read from the Eschmeyer's Catalog of Fishes (ECoF) Data API, which requires an API key (see \code{vignette("rcatfish-vignette")}).
#' @return Character Vector length of one with the Catalog of Fishes version
#' @examplesIf interactive()
#' \donttest{
#' #' my.version <- rcatfish_version()
#' }
#' @author Samuel R. Borstein
#' @references 
#' Fricke, R., Eschmeyer, W.N. & van der Laan, R. (Year Accessed). Eschmeyer's Catalog of Fishes: Genera, Species, References. https://researcharchive.calacademy.org/research/ichthyology/catalog/fishcatmain.asp.
#' @export

rcatfish_version<-function(){
  cof_version <- paste("version of", format_edition(ecof_get("version")$catalog_edition))
  return(cof_version)
}
