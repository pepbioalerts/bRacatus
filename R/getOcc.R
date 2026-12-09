#' getOcc
#'
#' Downloads GBIF records iterating when necessary to overcome the limitation 
#' of 100,000 records per query imposed by the GBIF search API
#'
#' @importFrom rgbif occ_search
#' @param  species character, species binomial name
#' @return This function downloads all records for a species from GBIF that 
#' have coordinates info. If necessary it loops several times (per decade, 
#' year and month) to overcome the limit of 100,000 occurrences per query 
#' imposed by the GBIF search API. It returns a data.frame.
#' @examples
#' \donttest{
#' sps_occurrence <- getOcc("Babiana tubulosa")
#' }
#' @export
getOcc <- function(species) {
  gbif_rec <- try(suppressWarnings(occ_search(scientificName = species,
                                              limit = gbifMax(), 
                                              hasCoordinate = TRUE)),
                  silent = TRUE)
  
  if(inherits(gbif_rec, "try-error")){
   
    message("GBIF database not accessible due to connection issues.
            Please try again later.")
      return(NULL)
    
  }
  
  gbif <- gbif_rec$data
  
  if (!is.null(gbif) && nrow(gbif) == gbifMax()) {
    # if there are more than 100,000 records, download them per parts
    gbif <- getGbifDecade(species)
  }
  
  if (is.null(gbif)) {
    message(paste0("No GBIF records with coordinates found for ", species, "."))
    return(NULL)
  }
  
  return(as.data.frame(gbif))
}
