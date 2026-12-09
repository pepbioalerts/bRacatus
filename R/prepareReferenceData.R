#' prepareReferenceData
#'
#' Downloads, in one go, all the reference data needed to process many species
#'
#' When working with many species, retrieving the reference regions species
#' by species is slow: every call to \code{giftRegions()} queries the GIFT
#' API, and every reference region is converted into half degree grid cells
#' again for each species where it is listed. This function downloads all the
#' data of the chosen databases once, and stores them in the package cache
#' (see \code{options(bRacatus.cache_dir)}):
#' \itemize{
#'   \item "wcvp": the latest release of the World Checklist of Vascular
#'   Plants and the WGSRPD level 3 polygons (as used by \code{wcvpRegions()}).
#'   \item "gift": all the checklists of vascular plants in GIFT (all species,
#'   ~3 million records, ~1 GB to download, stored as a ~30 MB table) and the
#'   polygons of all GIFT regions with checklists.
#'   \item "glonaf": the GloNAF regions of the species listed in
#'   \code{species} (GloNAF has no bulk download).
#' }
#' In addition, every region is converted once into the half degree grid
#' cells it covers, so that \code{signalCalculation()} does not need to
#' rasterise them again.
#'
#' Afterwards, \code{giftRegions()}, \code{wcvpRegions()},
#' \code{glonafRegions()} and \code{signalCalculation()} use the prepared data
#' automatically, without querying the remote servers, and give the same
#' results. One difference: with the prepared GIFT data, \code{giftRegions()}
#' finds the records of a species by its accepted name in WCVP (the taxonomy
#' used by GIFT), so records listed in GIFT under synonyms are also included.
#'
#' Downloads are resumable: if the function is interrupted, or some files fail
#' to download, run it again and only the missing files will be downloaded.
#'
#' @param databases character, one or more of "wcvp", "gift" and "glonaf".
#' Default is c("wcvp", "gift").
#' @param species character vector of species binomial names. Only used for
#' "glonaf".
#' @param GIFT_version character, version of GIFT to be prepared (e.g. "3.2").
#' Default is "latest", which uses the latest stable version.
#' @param update logical, whether data already prepared should be downloaded
#' and prepared again. Default is FALSE.
#' @return Invisibly, a data.frame summarising the prepared data (database,
#' item, number of elements and location).
#' @examples
#' \dontrun{
#' # once (takes from minutes to about an hour, depending on the connection)
#' prepareReferenceData(c("wcvp", "gift"))
#'
#' # then, for each species, no further downloads are needed
#' regs <- giftRegions("Babiana tubulosa")
#' }
#' @export
prepareReferenceData <- function(databases = c("wcvp", "gift"),
                                 species = NULL,
                                 GIFT_version = "latest",
                                 update = FALSE) {

  databases <- match.arg(databases, c("wcvp", "gift", "glonaf"),
                         several.ok = TRUE)
  summary <- list()

  if ("wcvp" %in% databases) {
    summary[["wcvp"]] <- prepareWcvp(update)
  }
  if ("gift" %in% databases) {
    summary[["gift"]] <- prepareGift(GIFT_version, update)
  }
  if ("glonaf" %in% databases) {
    if (is.null(species)) {
      stop("GloNAF has no bulk download. Provide the species to prepare in ",
           "'species'.")
    }
    summary[["glonaf"]] <- prepareGlonaf(species, update)
  }

  out <- do.call(rbind, summary)
  rownames(out) <- NULL
  invisible(out)
}

# ---------------------------------------------------------------------------
# WCVP
# ---------------------------------------------------------------------------

prepareWcvp <- function(update) {
  dir <- cacheDir("wcvp")
  message("Preparing WCVP...")
  wcvp <- wcvpData(dir, update)
  level3 <- wgsrpdLevel3(dir, update)
  cells_file <- file.path(dir, "wgsrpd_cells.rds")
  if (update || !file.exists(cells_file)) {
    message("Converting ", nrow(level3), " WGSRPD regions into grid cells...")
    cells <- regionCells(level3, paste0("wgsrpd:", level3$LEVEL3_COD))
    saveRDS(cells, cells_file)
  }
  loadCellIndex(cells_file)
  data.frame(database = "wcvp",
             item = c("names", "distribution records", "regions"),
             n = c(nrow(wcvp$names), nrow(wcvp$distribution), nrow(level3)),
             location = dir)
}

# ---------------------------------------------------------------------------
# GIFT
# ---------------------------------------------------------------------------

prepareGift <- function(GIFT_version, update) {

  if (GIFT_version == "latest") GIFT_version <- giftLatestVersion()
  dir <- cacheDir("gift", GIFT_version)
  api <- giftApi(GIFT_version)
  message("Preparing GIFT ", GIFT_version, "...")

  #all the checklists of vascular plants
  dist_file <- file.path(dir, "distribution.rds")
  if (update || !file.exists(dist_file)) {
    lists <- jsonlite::read_json(paste0(api, "?query=lists"),
                                 simplifyVector = TRUE)
    taxonomy <- jsonlite::read_json(paste0(api, "?query=taxonomy"),
                                    simplifyVector = TRUE)
    taxon_ID <- taxonomy$taxon_ID[which(taxonomy$taxon_name ==
                                          "Tracheophyta")][1]
    list_IDs <- unique(as.integer(lists$list_ID))

    raw_dir <- cacheDir("gift", GIFT_version, "checklists_raw")
    message("Downloading ", length(list_IDs), " GIFT checklists (~1 GB). ",
            "This can take a while...")
    files <- fetchFiles(paste0(api, "?query=checklists&listid=", list_IDs,
                               "&taxonid=", taxon_ID, "&namesmatched=0"),
                        file.path(raw_dir, paste0(list_IDs, ".json")))
    if (anyNA(files)) {
      stop(sum(is.na(files)), " GIFT checklists could not be downloaded. ",
           "Run prepareReferenceData() again to resume the download.")
    }

    message("Building the GIFT distribution table...")
    cols <- c("work_ID", "work_species", "entity_ID", "native", "naturalized")
    dist <- lapply(files, function(f) {
      x <- jsonlite::fromJSON(f)
      if (length(x) == 0 || NROW(x) == 0) return(NULL)
      x <- as.data.frame(x)[, intersect(cols, names(x)), drop = FALSE]
      x
    })
    dist <- rbindlist(dist, fill = TRUE)
    dist <- unique(dist)
    for (k in c("work_ID", "entity_ID", "native", "naturalized")) {
      data.table::set(dist, j = k, value = as.integer(dist[[k]]))
    }
    data.table::setkeyv(dist, "work_species")
    saveRDS(dist, dist_file)
    unlink(raw_dir, recursive = TRUE)
  }
  dist <- giftBulk(GIFT_version)

  #polygons of all the regions with checklists
  poly_file <- file.path(dir, "polygons.rds")
  entities <- sort(unique(dist$entity_ID))
  if (update || !file.exists(poly_file)) {
    message("Downloading ", length(entities), " GIFT region polygons...")
    urls <- paste0(giftServer(), "/geojson/geojson_smaller", GIFT_version,
                   "/", entities, ".geojson")
    geo <- readRemoteGeojsons(urls, file.path("gift", GIFT_version))
    failed <- vapply(geo, inherits, logical(1), "try-error")
    #some regions have checklists but no polygon on the server
    geo <- lapply(which(!failed), function(i) {
      a <- geo[[i]][, intersect(c("geo_entity", "area"), names(geo[[i]]))]
      a$entity_ID <- entities[i]
      sf::st_geometry(a) <- "geometry"
      a
    })
    polys <- do.call(rbind, geo)
    polys$area <- as.numeric(polys$area)
    saveRDS(polys, poly_file)
    if (any(failed)) {
      message(sum(failed), " GIFT regions have no polygon available.")
    }
  }
  polys <- giftPolygons(GIFT_version)

  #grid cells of each region
  cells_file <- file.path(dir, "cells.rds")
  if (update || !file.exists(cells_file)) {
    message("Converting ", nrow(polys), " GIFT regions into grid cells...")
    cells <- regionCells(polys, giftCellKey(GIFT_version, polys$entity_ID))
    saveRDS(cells, cells_file)
  }
  loadCellIndex(cells_file)

  #metadata for reproducibility (see reproducibilityInfo())
  info_file <- file.path(dir, "info.rds")
  if (update || !file.exists(info_file)) {
    v <- try(jsonlite::read_json(
      paste0(giftServer(), "/api/index.php?query=versions"),
      simplifyVector = TRUE), silent = TRUE)
    v <- if (inherits(v, "try-error")) NULL else 
      v[which(v$version == GIFT_version), ]
    saveRDS(list(version = GIFT_version, 
                 prepared = Sys.Date(),
                 description = if (length(v)) v$description else NA,
                 taxonomy = if (length(v)) v$taxonomy else NA,
                 records = nrow(dist),
                 species = length(unique(dist$work_species)),
                 regions = nrow(polys),
                 regions_without_polygon = length(entities) - nrow(polys)),
            info_file)
  }
  
  data.frame(database = "gift",
             item = c("distribution records", "species", "regions"),
             n = c(nrow(dist), length(unique(dist$work_species)),
                   nrow(polys)),
             location = dir)
}

# ---------------------------------------------------------------------------
# GloNAF
# ---------------------------------------------------------------------------

prepareGlonaf <- function(species, update) {
  species <- unique(gsub("\\s+", " ", trimws(species)))
  message("Preparing GloNAF for ", length(species), " species...")
  sp_dir <- cacheDir("glonaf", "species")
  urls <- paste0(giftServer(), "/bracatus/glonaf/species/",
                 gsub(" ", "%20", species))
  dest <- file.path(sp_dir, paste0(species, ".rds"))
  if (update) unlink(dest)
  files <- fetchFiles(urls, dest)
  tabs <- lapply(files[!is.na(files)], function(f) {
    x <- try(readRDS(f), silent = TRUE)
    if (inherits(x, "try-error")) NULL else x
  })
  obj <- unique(unlist(lapply(tabs, function(x) x$OBJIDsic)))

  geo <- readRemoteGeojsons(paste0(giftServer(), "/bracatus/glonaf/geojson/",
                                   obj, ".geojson"),
                            file.path("glonaf", "geojson"))
  ok <- !vapply(geo, inherits, logical(1), "try-error")

  #grid cells of each region, added to the cell index
  cells_file <- file.path(cacheDir("glonaf"), "cells.rds")
  old <- if (file.exists(cells_file) && !update) readRDS(cells_file) else
    list()
  todo <- which(ok & !paste0("glonaf:", obj) %in% names(old))
  if (length(todo) > 0) {
    polys <- do.call(rbind, lapply(geo[todo], function(a) {
      a <- a[, 0]
      sf::st_geometry(a) <- "geometry"
      a
    }))
    new <- regionCells(polys, paste0("glonaf:", obj[todo]))
    saveRDS(c(old, new), cells_file)
  }
  loadCellIndex(cells_file)

  data.frame(database = "glonaf",
             item = c("species requested", "species listed", "regions"),
             n = c(length(species),
                   sum(vapply(tabs, function(x) NROW(x) > 0, logical(1))),
                   sum(ok)),
             location = cacheDir("glonaf"))
}

# ---------------------------------------------------------------------------
# Access to prepared data
# ---------------------------------------------------------------------------

# Key identifying the grid cells of a GIFT region
giftCellKey <- function(GIFT_version, entity_ID) {
  paste0("gift", GIFT_version, ":", entity_ID)
}

# Prepared GIFT distribution table (NULL if not prepared)
giftBulk <- function(GIFT_version) {
  f <- file.path(cacheDir("gift", GIFT_version), "distribution.rds")
  sessionCached(paste0("gift_dist_", GIFT_version), f)
}

# Prepared GIFT polygons (NULL if not prepared)
giftPolygons <- function(GIFT_version) {
  f <- file.path(cacheDir("gift", GIFT_version), "polygons.rds")
  sessionCached(paste0("gift_poly_", GIFT_version), f)
}

# Versions of GIFT with prepared data
giftPreparedVersions <- function() {
  d <- cacheDir("gift")
  v <- list.dirs(d, full.names = FALSE, recursive = FALSE)
  v[file.exists(file.path(d, v, "distribution.rds"))]
}

# Reads an RDS file once per session (NULL if the file does not exist)
sessionCached <- function(name, file) {
  key <- paste0(name, "|", file)
  if (!is.null(bracatusCache[[key]])) return(bracatusCache[[key]])
  if (!file.exists(file)) return(NULL)
  x <- readRDS(file)
  bracatusCache[[key]] <- x
  x
}

# GIFT distribution (one row per region) of a species from the prepared table
giftDistributionBulk <- function(bulk, species) {
  rows <- bulk[list(species), on = "work_species", nomatch = NULL]
  if (nrow(rows) == 0) {
    #the name may be a synonym: resolve it with WCVP if it is available
    acc <- wcvpAcceptedName(species)
    if (!is.null(acc) && acc != species) {
      rows <- bulk[list(acc), on = "work_species", nomatch = NULL]
    }
  }
  if (nrow(rows) == 0) return(NULL)
  agg <- lapply(split(as.data.frame(rows), rows$entity_ID), function(x) {
    nat <- if (1 %in% x$native) 1 else if (0 %in% x$native) 0 else NA
    natu <- if (1 %in% x$naturalized) 1 else
      if (0 %in% x$naturalized) 0 else NA
    data.frame(entity_ID = x$entity_ID[1], native = nat, naturalized = natu)
  })
  do.call(rbind, agg)
}

# Accepted name of a species in WCVP, if WCVP has been downloaded (or NULL)
wcvpAcceptedName <- function(species) {
  dir <- cacheDir("wcvp")
  if (!file.exists(file.path(dir, "wcvp_slim.rds"))) return(NULL)
  w <- wcvpData(dir)
  hits <- w$names[list(species), on = "taxon_name", nomatch = NULL]
  if (nrow(hits) == 0) return(NULL)
  if ("Accepted" %in% hits$taxon_status) return(species)
  acc <- unique(stats::na.omit(hits$accepted_plant_name_id))
  if (length(acc) != 1) return(NULL)
  w$names$taxon_name[match(acc, w$names$plant_name_id)]
}

# ---------------------------------------------------------------------------
# Cell index: half degree cells covered by each region, cached per session
# and, when prepared, on disk.
# ---------------------------------------------------------------------------

cellMemo <- function() {
  if (is.null(bracatusCache$cells)) {
    bracatusCache$cells <- new.env(hash = TRUE, parent = emptyenv())
  }
  bracatusCache$cells
}

# Loads a prepared cell index (named list) into the session memo, once
loadCellIndex <- function(file) {
  if (!file.exists(file)) return(invisible(FALSE))
  loaded <- bracatusCache$cell_files
  stamp <- paste(file, file.mtime(file))
  if (stamp %in% loaded) return(invisible(TRUE))
  idx <- readRDS(file)
  list2env(idx, envir = cellMemo())
  bracatusCache$cell_files <- c(loaded, stamp)
  invisible(TRUE)
}

# Grid cells of each feature of an sf object, as a named list
regionCells <- function(x, keys) {
  grid <- globalGrid(0.5)
  out <- vector("list", nrow(x))
  for (j in seq_len(nrow(x))) {
    out[[j]] <- as.integer(featureCells(x[j, ], grid))
  }
  names(out) <- keys
  out
}
