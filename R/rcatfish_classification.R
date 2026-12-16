#' Access the Eschmeyer's Catalog of Fishes Classification
#' 
#' @description This function is used to access the Eschmeyer's Catalog of Fishes classification of fishes
#' 
#' @details This function displays the classification tab of Eschmeyer's Catalog of Fishes. The data are returned in a tabular framework that progresses from most to least inclusive from left to right. The function will return the class, order, suborder, family, subfamily, author, and common name of the family or subfamily. The data are read from the Eschmeyer's Catalog of Fishes (ECoF) Data API, which requires an API key (see \code{vignette("rcatfish-vignette")}).
#' @return A dataframe with seven columns. From left to right (and most inclusive to least inclusive), the columns represent class, order, suborder, family, subfamily, author, and the common name of the family or subfamily.
#' @examplesIf interactive()
#' #Obtain the Eschmeyer's Catalog of Fishes Classification
#' \donttest{
#' myClassification <- rcatfish_classification()
#' }
#' @author Samuel R. Borstein
#' @references 
#' van der Laan, R., Fricke, R. & Eschmeyer, W.N. (Year Accessed). Eschmeyer's Catalog of Fishes: Classification. https://www.calacademy.org/scientists/catalog-of-fishes-classification/.
#' 
#' ECoF Data API. California Academy of Sciences. https://collections.calacademy.org/ecof/data/docs
#' @export

rcatfish_classification <- function() {
  entries <- ecof_get_all("classification") # Rows of the classification in the order of the catalog
  
  results <- data.frame(matrix(NA_character_, nrow = length(entries), ncol = 7), stringsAsFactors = FALSE) #Create dataframe to store data
  colnames(results) <- c("Class", "Order", "Suborder", "Family", "Subfamily", "Author","CommonName")
  
  for (i in seq_along(entries)) {
    results$Class[i] <- ecof_field(entries[[i]]$class)
    results$Order[i] <- ecof_field(entries[[i]]$order)
    results$Suborder[i] <- ecof_field(entries[[i]]$suborder)
    results$Family[i] <- ecof_field(entries[[i]]$family)
    results$Subfamily[i] <- ecof_field(entries[[i]]$subfamily)
    if (entries[[i]]$rank %in% c("family", "subfamily")) { # Author and common name are given for families and subfamilies
      results$Author[i] <- ecof_field(entries[[i]]$author_date)
      results$CommonName[i] <- ecof_field(entries[[i]]$common_name)
    }
  }
  
  return(results)
}
