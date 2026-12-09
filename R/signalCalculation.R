#' signalCalculation
#'
#' Calculates signals sent from reference regions to point records.
#'
#' @param ref_reg a list of shapefiles containing checklist regions as 
#' "presence", "native", and "alien" categories. These can be original 
#' checklists, or checklists derived from range maps.
#' @param pts data.frame containing the point records and their coordinates.
#' @param biogeo logical, whether the biogeographical status indices should 
#' be calculated or not. Default is true, however at least the native 
#' reference regions must be included in the data. 
#' @return The data.frame of species occurrences with extra columns containing
#' the location ID and presence signals for each point. If biogeo=TRUE, the 
#' data.frame also includes the nativeness and alienness indices.
#'
#' @export
signalCalculation <- function(ref_reg, pts, biogeo = TRUE) {
  
  ref_reg_rast <- rasteriseChecklists (ref_reg)
  ref_reg_ID <- valueID (ref_reg_rast)
  occ_ID <- occID (pts)
  
  unique_IDs <- unique(occ_ID$ID_points)
  
  if (anyNA(unique_IDs)) {
    stop("Some records have missing or out of range coordinates.")
  }
  
  #reference regions sending signals: presence, and native / alien if needed
  sets <- if (biogeo == TRUE) c("Presence", "Native", "Alien") else "Presence"
  
  #signal received by each cell with records, per reference region set
  idx <- lapply(sets, function(k) {
    cellSignals(unique_IDs, ref_reg_ID[[k]]$cell_ID, ref_reg_ID[[k]]$prob)
  })
  names(idx) <- sets
  
  #assign the signal of each cell to the records in it
  m <- match(occ_ID$ID_points, unique_IDs)
  pr_index <- idx$Presence[m]
  
  signal32_10 <- pr_index/max(pr_index)
  
  df <- data.frame(signal32_10 = signal32_10)
  
  if (biogeo == TRUE) {
    nat_index <- idx$Native[m]
    alien_index <- idx$Alien[m]
    signal_native32_10 <- nat_index/max(nat_index)
    signal_alien32_10 <- alien_index/max(alien_index)
    df <- data.frame(signal32_10 = signal32_10, 
                     signal_native32_10 = signal_native32_10, 
                     signal_alien32_10 = signal_alien32_10)
  }
  
  output <- cbind(occ_ID, df)
  return(output)
}
