#' @importFrom data.table rbindlist
#' @importFrom terra rast ext crop rasterize cellFromXY xyFromCell ncell vect
#' @importFrom terra values as.polygons expanse aggregate is.valid makeValid
#' @importFrom sf st_as_sf st_crs st_transform st_make_valid st_zm
#' @importFrom utils download.file
#'
NULL

# ---------------------------------------------------------------------------
# Remote resources
# ---------------------------------------------------------------------------

# Base URL of the GIFT server. All resources are served over https: the old
# http:// links answer with a "301 Moved Permanently" redirect that R
# connections do not follow, which broke giftRegions, glonafRegions and
# signalCalculation.
giftServer <- function() "https://gift.uni-goettingen.de"

# GIFT extended API (v3.x, taxonomy standardised against WCVP).
giftApi <- function(GIFT_version) {
  paste0(giftServer(), "/api/extended/index", GIFT_version, ".php")
}

# Latest stable version of GIFT, as reported by the GIFT API.
giftLatestVersion <- function() {
  v <- jsonlite::read_json(paste0(giftServer(), "/api/index.php?query=versions"),
                           simplifyVector = TRUE)
  v[nrow(v), "version"]
}

# Read a gzipped RDS file from a URL, returning a try-error on failure.
readRemoteRDS <- function(url) {
  con <- gzcon(url(url, open = "rb"))
  on.exit(close(con))
  try(suppressWarnings(readRDS(con)), silent = TRUE)
}

# Read a remote geojson file as an sf object, returning a try-error on failure.
readRemoteGeojson <- function(url) {
  try({
    tmp <- tempfile(fileext = ".geojson")
    on.exit(unlink(tmp))
    suppressWarnings(utils::download.file(url, tmp, quiet = TRUE,
                                          mode = "wb"))
    x <- sf::st_read(tmp, quiet = TRUE)
    makeValidLonLat(sf::st_zm(x))
  }, silent = TRUE)
}

# Repairs invalid geometries with GEOS (planar), which is more tolerant than
# s2 for the self-intersecting polygons found in some regional datasets, and
# clips coordinates to the valid longitude / latitude range.
makeValidLonLat <- function(x) {
  old_s2 <- suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(old_s2)))
  if (is.na(sf::st_crs(x))) sf::st_crs(x) <- 4326
  if (!all(sf::st_is_valid(x), na.rm = TRUE)) x <- sf::st_make_valid(x)
  bb <- sf::st_bbox(x)
  if (bb["xmin"] < -180 || bb["xmax"] > 180 || 
      bb["ymin"] < -90 || bb["ymax"] > 90) {
    x <- suppressWarnings(suppressMessages(sf::st_crop(
      x, sf::st_bbox(c(xmin = -180, ymin = -90, xmax = 180, ymax = 90),
                     crs = sf::st_crs(x)))))
  }
  x
}

# Geodesic area of each feature, in km2 (computed with terra, which is robust
# to geometries that are invalid on the sphere).
areaKm2 <- function(x) {
  terra::expanse(terra::vect(x), unit = "km")
}

# ---------------------------------------------------------------------------
# Spatial helpers
# ---------------------------------------------------------------------------

# Coerce sp / terra / sf inputs to an sf object in geographic coordinates.
asSf <- function(x) {
  if (inherits(x, "sf")) {
    out <- x
  } else if (inherits(x, "SpatVector")) {
    out <- sf::st_as_sf(x)
  } else if (inherits(x, "Spatial")) {
    out <- sf::st_as_sf(x)
  } else if (inherits(x, "sfc")) {
    out <- sf::st_as_sf(x)
  } else {
    stop("Spatial object must be of class 'sf', 'SpatVector' or 'Spatial'.")
  }
  if (is.na(sf::st_crs(out))) {
    sf::st_crs(out) <- 4326
  } else if (!isTRUE(sf::st_is_longlat(out))) {
    out <- sf::st_transform(out, 4326)
  }
  out
}

# Global, empty lon/lat grid with the given resolution (degrees). Cell
# numbering is identical to the one used by the old 'raster' implementation
# (row-wise, starting at the north-west corner), which the remote distance
# matrices rely on.
globalGrid <- function(res) {
  terra::rast(nrows = 180 / res, ncols = 360 / res,
              xmin = -180, xmax = 180, ymin = -90, ymax = 90,
              crs = "EPSG:4326")
}

# Rasterise polygons on a regular global grid and return the grid cells they
# cover as polygons ('sf'), keeping cells whose covered fraction is at least
# 'threshold'. Used to transform range maps into checklist-like features.
gridCover <- function(x, res = 2, threshold = 0.01) {
  x <- asSf(x)
  v <- terra::vect(x)
  if (!all(terra::is.valid(v))) v <- terra::makeValid(v)
  v <- terra::aggregate(v)   # dissolve, so overlapping features count once
  grid <- globalGrid(res)
  grid <- terra::crop(grid, terra::ext(v) + res, snap = "out")
  cover <- terra::rasterize(v, grid, cover = TRUE)
  names(cover) <- "layer"
  polys <- terra::as.polygons(cover, aggregate = FALSE, values = TRUE,
                              na.rm = TRUE)
  polys <- polys[which(polys$layer != 0 & polys$layer >= threshold), ]
  polys$data <- 1
  polys$area <- terra::expanse(polys, unit = "km")
  sf::st_as_sf(polys)
}

# Cell IDs (half degree global grid) of each occurrence record.
occID <- function(occ) {
  ID <- globalGrid(0.5)
  occ$ID_points <- terra::cellFromXY(ID, cbind(occ$decimalLongitude,
                                               occ$decimalLatitude))
  return(occ)
}

# Indices of the half degree cells covered by one feature.
featureCells <- function(feature, grid) {
  v <- terra::vect(feature)
  if (!all(terra::is.valid(v))) v <- terra::makeValid(v)
  e <- terra::ext(v) + 2
  local <- try(terra::crop(grid, e, snap = "out"), silent = TRUE)
  if (inherits(local, "try-error")) return(integer(0))
  cov <- terra::rasterize(v, local, cover = TRUE)
  cells_local <- which(terra::values(cov, mat = FALSE) > 0)
  if (length(cells_local) == 0) return(integer(0))
  terra::cellFromXY(grid, terra::xyFromCell(local, cells_local))
}

# Calculates, for each half degree cell, the prior confidence of occurrence
# according to the formula p = 1 - (pn1 * pn2 ... pnn), where pni is the
# probability of the species *not* occurring in the cell according to feature
# i, i.e. 1 - 1 / (number of cells covered by feature i).
rasteriseChecklists <- function(checklists) {
  grid <- globalGrid(0.5)
  n <- terra::ncell(grid)
  checklists_raster <- list()
  for (i in seq_along(checklists)) {
    not_prob <- rep(1, n)
    feats <- checklists[[i]]
    if (!is.null(feats) && inherits(feats, c("sf", "Spatial", "SpatVector")) &&
        nrow(feats) != 0) {
      feats <- asSf(feats)
      for (j in seq_len(nrow(feats))) {
        cells <- featureCells(feats[j, ], grid)
        if (length(cells) > 0) {
          not_prob[cells] <- not_prob[cells] * (1 - 1 / length(cells))
        }
      }
    }
    r <- grid
    terra::values(r) <- 1 - not_prob
    checklists_raster[[i]] <- r
  }
  names(checklists_raster) <- names(checklists)
  return(checklists_raster)
}

valueID <- function(checklists_raster) {
  ID_prob <- list()
  for (i in seq_along(checklists_raster)) {
    vals <- terra::values(checklists_raster[[i]], mat = FALSE)
    cell_ID <- which(vals != 0)
    ID_prob[[i]] <- data.frame(cell_ID = cell_ID, prob = vals[cell_ID])
  }
  names(ID_prob) <- names(checklists_raster)
  return(ID_prob)
}

# Bounding box of an sf object, returned as c(xmin, xmax, ymin, ymax) (the
# order used by the old raster::extent).
bboxVec <- function(x) {
  b <- sf::st_bbox(x)
  unname(c(b["xmin"], b["xmax"], b["ymin"], b["ymax"]))
}

# ---------------------------------------------------------------------------
# GBIF helpers
# ---------------------------------------------------------------------------

# Maximum number of records the GBIF search API returns per query.
gbifMax <- function() 1e+05

gbifData <- function(species, ...) {
  rgbif::occ_search(scientificName = species, limit = gbifMax(),
                    hasCoordinate = TRUE, ...)$data
}

getGbifDecade <- function(species) {
  pts_1001_1900 <- gbifData(species, year = "1001,1900")
  if (!is.null(pts_1001_1900) && nrow(pts_1001_1900) == gbifMax()) {
    warning(paste0("There are more than ", gbifMax(), " records available ",
                   "between 1001 and 1900. Not all have been downloaded."))
  }
  pts_decade <- list()
  n_decades <- ceiling((as.numeric(format(Sys.time(), "%Y")) - 1900) / 10)
  for (k in seq_len(n_decades)) {
    y0 <- 1891 + 10 * k
    y1 <- 1890 + 10 * k + 10
    pts_decade[[k]] <- gbifData(species, year = paste0(y0, ",", y1))
    if (!is.null(pts_decade[[k]]) && nrow(pts_decade[[k]]) == gbifMax()) {
      pts_decade[[k]] <- getGbifYear(species, y0, y1)
    }
  }
  rbindlist(c(list(pts_1001_1900), pts_decade), fill = TRUE)
}

getGbifYear <- function(species, year_0, year_1) {
  #this function loops though year_0 to year_1 downloading all GBIF
  #records for a species
  pts_year <- list()
  for (l in seq_len(year_1 - year_0 + 1)) {
    yr <- year_0 - 1 + l
    pts_year[[l]] <- gbifData(species, year = paste(yr))
    if (!is.null(pts_year[[l]]) && nrow(pts_year[[l]]) == gbifMax()) {
      pts_year[[l]] <- getGbifMonth(species, yr)
    }
  }
  rbindlist(pts_year, fill = TRUE)
}

getGbifMonth <- function(species, year) {
  #this function loops though each month downloading GBIF
  #records for a species for a given year
  pts_month <- list()
  for (m in 1:12) {
    pts_month[[m]] <- gbifData(species, year = year, month = m)
    if (!is.null(pts_month[[m]]) && nrow(pts_month[[m]]) == gbifMax()) {
      warning(paste0("There are more than ", gbifMax(),
                     " occurrences for the month ", m, "/", year,
                     ". Not all have been downloaded"))
    }
  }
  rbindlist(pts_month, fill = TRUE)
}
