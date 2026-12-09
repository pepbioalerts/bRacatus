#' rangeMaps
#'
#' Prepares range maps input by the user to be used as reference regions
#'
#' @importFrom sf st_as_sf
#' @param  range range map of the species, as an \code{sf} object, a 
#' \code{SpatVector} (terra) or a \code{SpatialPolygonsDataFrame} (sp).
#' @param  biogeo character, name of the column containing information on 
#' biogeographic status of features
#' @param  native character, entries in biogeo column representing the native 
#' range of the species
#' @param  alien character, entries in biogeo column representing the alien 
#' range of the species
#' @return This function returns a list containing three shapefiles derived 
#' from information supplied by the species range map in a shapefile format. 
#' "regs" includes all the features corresponding to regions where the species 
#' has been listed as present. "regs_native" includes all the features 
#' corresponding to regions where the species has been listed as native. 
#' And "regs_alien" includes all the features corresponding to regions where 
#' the species has been listed as alien.
#' @examples
#' range_map_reference_regions <- rangeMaps(Range_Phalanger_orientalis)
#' @export
rangeMaps <- function(range, 
                      biogeo = "legend",
                      native = "Extant (resident)",
                      alien = "Introduced") {
  
  range <- asSf(range)
  
  if (!biogeo %in% names(range)) {
    stop(paste0("Column '", biogeo, "' not found in range."))
  }
  
  range_native <- range[which(range[[biogeo]] %in% native), ]
  range_alien <- range[which(range[[biogeo]] %in% alien), ]
  
  #rasterise the range map at 2 degrees, counting also very small features
  range5 <- gridCover(range, res = 2, threshold = 0.01)
  
  if(nrow(range_native) > 0){
    range_native5 <- gridCover(range_native, res = 2, threshold = 0.01)
  }else{
    range_native5 <- range5[0, ]
  }
  
  if(nrow(range_alien) > 0){
    range_alien5 <- gridCover(range_alien, res = 2, threshold = 0.01)
  }else{
    range_alien5 <- range5[0, ]
  }
  
  range_list <- list(range5, range_native5, range_alien5)
  names(range_list) <- c("Presence", "Native", "Alien")
  return(range_list)
}
