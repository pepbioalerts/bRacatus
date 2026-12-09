#' glonafRegions
#'
#' Gets regions listed by GloNAF for plant species
#'
#' @importFrom sf st_area st_as_sf st_is_valid
#' @param species character, species binomial name
#' @param native character, source for the native reference regions. Options 
#' are "gift", "wcvp", "range map", or "checklist". If "gift" or "wcvp" is
#' chosen, the function will automatically download native regions listed by 
#' GIFT or by the World Checklist of Vascular Plants for the species. If
#' "range map" or "checklist" is chosen, the user must provide a shapefile with 
#' either the species range map, or the features representing regions where it 
#' has been listed as native. Default is "gift".
#' @param nat_ref_reg shapefile containing either the species native range map
#' or checklist. The user must inform which reference region data type is being
#' provided in the parameter "native".
#' @return This function returns a list containing three shapefiles derived by 
#' information supplied by GloNAF for the alien reference regions, and the
#' chosen source for the native reference regions. "regs" includes all the 
#' features corresponding to regions where the species has been listed as 
#' present. "regs_native" includes all the features corresponding to regions 
#' where the species has been listed as native. And "regs_alien" includes all 
#' the features corresponding to regions where the species has been listed as 
#' alien.
#' @examples
#' \donttest{
#' glonaf_reference_regions <- glonafRegions("Ambrosia grayi")
#' }
#' @export
glonafRegions <- function(species, native = "gift", nat_ref_reg = NULL){
  
  native <- match.arg(native, c("gift", "wcvp", "range map", "checklist"))
  
  if(native == "gift"){
    regs_nat <- giftRegions(species)
    regs_nat2 <- if (is.null(regs_nat)) NULL else regs_nat$Native
  }
  
  if(native == "wcvp"){
    regs_nat <- wcvpRegions(species)
    regs_nat2 <- if (is.null(regs_nat)) NULL else regs_nat$Native
  }
  
  if(native %in% c("range map", "checklist")){
    if(is.null(nat_ref_reg)){
      stop("Provide shapefile containing the species's native range.")
    }
    if(native == "range map"){
      #rasterise the range map, counting also very small features
      regs_nat2 <- gridCover(nat_ref_reg, res = 2, threshold = 0.05)
    }else{
      regs_nat2 <- makeValidLonLat(asSf(nat_ref_reg))
      regs_nat2$area <- areaKm2(regs_nat2)
    }
  }
  
  #get glonaf information
  
  genus <- gsub("(^.*) (.*$)","\\1",species)  #get genus
  epithet <- gsub("(^.*) (.*$)","\\2",species)  #get epithet
  
  glonaf_table <- readRemoteRDS(paste0(
    giftServer(), "/bracatus/glonaf/species/", genus, "%20", epithet))
  
  if(inherits(glonaf_table, "try-error")){
    
  message("GloNAF database currently not accessible due to server issues.
        Please try again later.")
    return(NULL)
    
  }
  
  if(is.null(glonaf_table) || nrow(glonaf_table) == 0){
    warning(paste0("GloNAF does not have checklists for ", species, "."))
    return("Species not listed in GloNAF")
  }
  
  alien_list <- list()
  for(i in seq_len(nrow(glonaf_table)))
  {
    #download the shapefile for each region
    a <- readRemoteGeojson(paste0(giftServer(), "/bracatus/glonaf/geojson/",
                                  glonaf_table$OBJIDsic[i], ".geojson"))
    if(!inherits(a, "try-error")){
      alien_list[[length(alien_list) + 1]] <- a
    }
  }
  
  if(length(alien_list) == 0){
    return("Species not listed in GloNAF")
  }
  
  #keep only features sharing the columns of the first one
  cols <- names(alien_list[[1]])
  alien_list <- alien_list[vapply(alien_list, function(x) 
    identical(names(x), cols), logical(1))]
  alien <- do.call(rbind, alien_list)
  
  #include area into the attribute table
  alien$area <- areaKm2(alien)
  
  if(is.null(regs_nat2) || nrow(regs_nat2) == 0){
    nat <- alien[0, ]
  }else{
    nat <- regs_nat2
  }
  
  #change the attribute tables of the alien and native regions to show only 
  #area
  nat_2 <- nat[, "area"]
  alien_2 <- sf::st_transform(alien[, "area"], sf::st_crs(nat_2))
  sf::st_geometry(nat_2) <- "geometry"
  sf::st_geometry(alien_2) <- "geometry"
  
  presence <- rbind(nat_2, alien_2)
  regs_list <- list(presence, nat, alien)
  names(regs_list) <- c("Presence", "Native", "Alien")
  return(regs_list)
}
