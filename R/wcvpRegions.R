#' wcvpRegions
#'
#' Gets regions listed by the World Checklist of Vascular Plants (WCVP) for
#' plant species
#'
#' The function uses the latest release of the World Checklist of Vascular
#' Plants, downloaded from the Royal Botanic Gardens, Kew
#' (\url{https://sftp.kew.org/pub/data-repositories/WCVP/}), and the polygons
#' of the level 3 "botanical countries" of the World Geographical Scheme for
#' Recording Plant Distributions (WGSRPD,
#' \url{https://github.com/tdwg/wgsrpd}). The data are downloaded the first
#' time the function is called and cached in \code{wcvp_dir}, so the
#' following calls do not need an internet connection. Use \code{update = TRUE}
#' to download the latest release again.
#'
#' Synonyms are resolved to their accepted name according to WCVP, and the
#' distribution of accepted infraspecific taxa is included in the distribution
#' of the species. A region is considered native if the species (or any of its
#' infraspecific taxa) is native there, and alien if it is only listed as
#' introduced.
#'
#' @importFrom sf st_read st_make_valid st_crop sf_use_s2
#' @importFrom data.table fread
#' @param species character, species binomial name.
#' @param wcvp_dir character, folder where the WCVP data and the WGSRPD
#' polygons are cached. Default is the user cache directory of the package.
#' @param include_doubtful logical, whether occurrences flagged as doubtful by
#' WCVP should be included. Default is FALSE.
#' @param include_extinct logical, whether occurrences flagged as extinct by
#' WCVP should be included. Default is FALSE.
#' @param update logical, whether the WCVP data should be downloaded again,
#' even if a cached copy exists. Default is FALSE.
#' @return This function returns a list containing three \code{sf} objects
#' derived from the information supplied by WCVP. "Presence" includes all the
#' features corresponding to regions where the species has been listed as
#' present. "Native" includes all the features corresponding to regions where
#' the species has been listed as native. And "Alien" includes all the
#' features corresponding to regions where the species has been listed as
#' introduced. Returns NULL if the data cannot be accessed or the species is
#' not found.
#' @examples
#' \donttest{
#' wcvp_reference_regions <- wcvpRegions("Babiana tubulosa",
#'                                       wcvp_dir = tempdir())
#' }
#' @export
wcvpRegions <- function(species,
                        wcvp_dir = cacheDir("wcvp"),
                        include_doubtful = FALSE,
                        include_extinct = FALSE,
                        update = FALSE){

  species <- gsub("\\s+", " ", trimws(species))

  wcvp <- try(wcvpData(wcvp_dir, update), silent = TRUE)
  if(inherits(wcvp, "try-error")){
    message("WCVP data currently not accessible due to connection issues.
         Please try again later.")
    return(NULL)
  }

  level3 <- try(wgsrpdLevel3(wcvp_dir, update), silent = TRUE)
  if(inherits(level3, "try-error")){
    message("WGSRPD polygons currently not accessible due to connection issues.
         Please try again later.")
    return(NULL)
  }

  nms <- wcvp$names

  #resolve the name to an accepted WCVP taxon
  hits <- as.data.frame(nms[list(species), on = "taxon_name", nomatch = NULL])
  if(nrow(hits) == 0){
    warning(paste0(species, " was not found in WCVP."))
    return(NULL)
  }
  accepted <- hits[which(hits$taxon_status == "Accepted"), ]
  if(nrow(accepted) > 0){
    acc_ID <- unique(accepted$plant_name_id)
  }else{
    acc_ID <- unique(stats::na.omit(hits$accepted_plant_name_id))
    if(length(acc_ID) == 0){
      warning(paste0(species, " has no accepted name in WCVP (status: ",
                     paste(unique(hits$taxon_status), collapse = ", "), ")."))
      return(NULL)
    }
    acc_names <- nms[list(acc_ID), on = "plant_name_id"]$taxon_name
    message(paste0(species, " is treated as a synonym of ",
                   paste(acc_names, collapse = ", "), " in WCVP."))
  }
  if(length(acc_ID) > 1){
    warning(paste0(species, " matches more than one accepted taxon in WCVP. ",
                   "Using the first one."))
    acc_ID <- acc_ID[1]
  }

  #include accepted infraspecific taxa
  infra <- as.data.frame(nms[list(acc_ID), on = "parent_plant_name_id",
                             nomatch = NULL])
  infra_ID <- infra$plant_name_id[which(infra$taxon_status == "Accepted")]

  dist <- as.data.frame(wcvp$distribution[list(c(acc_ID, infra_ID)), 
                                          on = "plant_name_id", 
                                          nomatch = NULL])
  if(!include_doubtful) dist <- dist[which(dist$location_doubtful == 0), ]
  if(!include_extinct) dist <- dist[which(dist$extinct == 0), ]
  dist <- dist[which(!is.na(dist$area_code_l3) & dist$area_code_l3 != ""), ]

  if(nrow(dist) == 0){
    warning(paste0("WCVP does not have distribution data for ", species, "."))
    return(NULL)
  }

  #native if native in any record, alien if only listed as introduced
  status <- tapply(dist$introduced, dist$area_code_l3, function(x)
    as.numeric(all(x == 1)))

  regs <- level3[match(names(status), level3$LEVEL3_COD), ]
  regs <- regs[which(!is.na(regs$LEVEL3_COD)), ]
  regs$native <- 1 - as.numeric(status[regs$LEVEL3_COD])
  regs$naturalised <- as.numeric(status[regs$LEVEL3_COD])
  regs$cell_key <- paste0("wgsrpd:", regs$LEVEL3_COD)
  loadCellIndex(file.path(wcvp_dir, "wgsrpd_cells.rds"))

  missing <- setdiff(names(status), regs$LEVEL3_COD)
  if(length(missing) > 0){
    warning(paste0("No polygon found for WGSRPD region(s): ",
                   paste(missing, collapse = ", ")))
  }

  regs_native <- regs[which(regs$native == 1), ]
  regs_alien <- regs[which(regs$native == 0), ]
  regs_list <- list(regs, regs_native, regs_alien)
  names(regs_list) <- c("Presence", "Native", "Alien")
  return(regs_list)
}

# URL of the latest WCVP release
wcvpUrl <- function() {
  "https://sftp.kew.org/pub/data-repositories/WCVP/wcvp.zip"
}

# URL of the WGSRPD level 3 polygons
wgsrpdUrl <- function() {
  "https://raw.githubusercontent.com/tdwg/wgsrpd/master/geojson/level3.geojson"
}

# Session cache, to avoid reading the WCVP files from disk at every call.
bracatusCache <- new.env(parent = emptyenv())

# Downloads (if needed) and loads a slim version of WCVP: the columns of the
# names and distribution tables used by wcvpRegions.
wcvpData <- function(wcvp_dir, update = FALSE) {

  slim <- file.path(wcvp_dir, "wcvp_slim.rds")

  if (!update && !is.null(bracatusCache$wcvp) &&
      identical(bracatusCache$wcvp_file, slim)) {
    return(bracatusCache$wcvp)
  }

  if (update || !file.exists(slim)) {
    dir.create(wcvp_dir, showWarnings = FALSE, recursive = TRUE)
    zip <- file.path(wcvp_dir, "wcvp.zip")
    message("Downloading the World Checklist of Vascular Plants (~90 MB) ",
            "to ", wcvp_dir, ". This is only done once.")
    old_timeout <- getOption("timeout")
    on.exit(options(timeout = old_timeout), add = TRUE)
    options(timeout = max(3600, old_timeout))
    utils::download.file(wcvpUrl(), zip, mode = "wb", quiet = TRUE)
    on.exit(unlink(zip), add = TRUE)
    #release date of WCVP: date of the data files inside the zip
    zip_files <- utils::unzip(zip, list = TRUE)
    release <- as.Date(max(zip_files$Date[grepl("^wcvp_.*csv$", 
                                                zip_files$Name)]))
    md5 <- unname(tools::md5sum(zip))

    tmp <- file.path(tempdir(), "bRacatus_wcvp")
    dir.create(tmp, showWarnings = FALSE)
    on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
    utils::unzip(zip, files = c("wcvp_names.csv", "wcvp_distribution.csv"),
                 exdir = tmp)

    nms <- data.table::fread(
      file.path(tmp, "wcvp_names.csv"), sep = "|", quote = "",
      encoding = "UTF-8", showProgress = FALSE,
      select = c("plant_name_id", "taxon_rank", "taxon_status", "taxon_name",
                 "accepted_plant_name_id", "parent_plant_name_id"))
    dist <- data.table::fread(
      file.path(tmp, "wcvp_distribution.csv"), sep = "|", quote = "",
      encoding = "UTF-8", showProgress = FALSE,
      select = c("plant_name_id", "area_code_l3", "introduced", "extinct",
                 "location_doubtful"))

    wcvp <- list(names = as.data.frame(nms),
                 distribution = as.data.frame(dist),
                 downloaded = Sys.Date(),
                 release = release,
                 source = wcvpUrl(),
                 md5 = md5)
    saveRDS(wcvp, slim)
  } else {
    wcvp <- readRDS(slim)
  }

  #keyed tables for fast lookups
  wcvp$names <- data.table::as.data.table(wcvp$names)
  data.table::setkeyv(wcvp$names, "taxon_name")
  data.table::setindexv(wcvp$names, "plant_name_id")
  data.table::setindexv(wcvp$names, "parent_plant_name_id")
  wcvp$distribution <- data.table::as.data.table(wcvp$distribution)
  data.table::setkeyv(wcvp$distribution, "plant_name_id")
  
  bracatusCache$wcvp <- wcvp
  bracatusCache$wcvp_file <- slim
  recordUse("wcvp", slim)
  wcvp
}

# Downloads (if needed) and loads the WGSRPD level 3 polygons.
wgsrpdLevel3 <- function(wcvp_dir, update = FALSE) {
  f <- file.path(wcvp_dir, "wgsrpd_level3.geojson")
  if (update || !file.exists(f)) {
    dir.create(wcvp_dir, showWarnings = FALSE, recursive = TRUE)
    utils::download.file(wgsrpdUrl(), f, mode = "wb", quiet = TRUE)
  }
  key <- paste0("wgsrpd|", f)
  if (!update && !is.null(bracatusCache[[key]])) return(bracatusCache[[key]])
  recordUse("wgsrpd", f)
  level3 <- makeValidLonLat(sf::st_read(f, quiet = TRUE))
  level3$area <- areaKm2(level3)
  bracatusCache[[key]] <- level3
  level3
}
