#' reproducibilityInfo
#'
#' Reports the metadata needed to make an analysis reproducible
#'
#' Lists the versions of bRacatus, R and the packages it relies on, the
#' versions and download dates of the reference databases stored in the cache
#' (WCVP, WGSRPD, GIFT, GloNAF), the databases actually used in the current R
#' session, the settings of the method, and the references that should be
#' cited. Run it at the end of an analysis and keep its output (e.g. with
#' \code{file}) together with the results, or report it in the methods
#' section of a publication.
#'
#' @param file character, optional path of a file where the information is
#' saved, as text (".txt") or JSON (".json").
#' @param check_online logical, whether to query the GIFT server for the
#' latest available version of GIFT, to report whether the data used are up
#' to date. Default is FALSE.
#' @return Invisibly, a list of class "bRacatusInfo" with the elements
#' "software", "data", "session", "methods" and "citations". The information
#' is also printed.
#' @examples
#' info <- reproducibilityInfo()
#' \dontrun{
#' reproducibilityInfo(file = "bRacatus_reproducibility.txt")
#' }
#' @export
reproducibilityInfo <- function(file = NULL, check_online = FALSE) {

  info <- list(
    software = softwareInfo(),
    data = dataInfo(check_online),
    session = sessionUse(),
    methods = methodsInfo(),
    citations = citationsInfo(),
    date = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
    cache_dir = cacheDir()
  )
  class(info) <- "bRacatusInfo"

  print(info)

  if (!is.null(file)) {
    if (grepl("\\.json$", file, ignore.case = TRUE)) {
      jsonlite::write_json(unclass(info), file, pretty = TRUE,
                           auto_unbox = TRUE, na = "null")
    } else {
      writeLines(utils::capture.output(print(info)), file)
    }
    message("Saved to ", file)
  }

  invisible(info)
}

#' @export
print.bRacatusInfo <- function(x, ...) {
  line <- function(...) cat(..., "\n", sep = "")
  none <- function(df) is.null(df) || nrow(df) == 0
  line("bRacatus reproducibility information (", x$date, ")")
  
  line("\nSoftware")
  line("  ", paste(paste(x$software$component, x$software$version), 
                   collapse = ", "))
  
  line("\nReference data in the cache (", x$cache_dir, ")")
  if (none(x$data)) line("  (none)")
  for (i in seq_len(NROW(x$data))) {
    d <- x$data[i, ]
    line("  ", d$database, " ", d$version, " (", d$date, ")")
    line("    ", d$details)
    line("    source: ", d$location)
  }
  
  line("\nUsed in this R session")
  if (none(x$session)) line("  (none)")
  for (i in seq_len(NROW(x$session))) {
    line("  ", x$session$database[i], ": ", x$session$used[i])
  }
  
  line("\nMethod settings")
  for (i in seq_len(nrow(x$methods))) {
    line("  ", x$methods$setting[i], ": ", x$methods$value[i])
  }
  
  line("\nPlease cite")
  for (cit in x$citations) line("  - ", cit)
  invisible(x)
}

# ---------------------------------------------------------------------------

pkgVersion <- function(p) {
  if (requireNamespace(p, quietly = TRUE)) {
    as.character(utils::packageVersion(p))
  } else {
    NA_character_
  }
}

softwareInfo <- function() {
  pkgs <- c("bRacatus", "terra", "sf", "rgbif", "data.table", "curl",
            "jsonlite", "rnaturalearth", "rnaturalearthdata")
  gdal <- try(sf::sf_extSoftVersion()[c("GEOS", "GDAL", "PROJ")],
              silent = TRUE)
  data.frame(
    component = c("R", pkgs, if (!inherits(gdal, "try-error")) names(gdal)),
    version = c(paste(R.version$major, R.version$minor, sep = "."),
                vapply(pkgs, pkgVersion, character(1)),
                if (!inherits(gdal, "try-error")) unname(gdal)),
    stringsAsFactors = FALSE)
}

dataInfo <- function(check_online = FALSE) {
  rows <- list()
  add <- function(database, version, date, details, location) {
    rows[[length(rows) + 1]] <<- data.frame(
      database = database, version = as.character(version),
      date = as.character(date), details = details, location = location,
      stringsAsFactors = FALSE)
  }

  #WCVP
  wdir <- cacheDir("wcvp")
  slim <- file.path(wdir, "wcvp_slim.rds")
  if (file.exists(slim)) {
    w <- if (identical(bracatusCache$wcvp_file, slim)) bracatusCache$wcvp else
      readRDS(slim)
    rel <- if (!is.null(w$release)) format(w$release) else 
      paste("unknown: run prepareReferenceData(\"wcvp\", update = TRUE)",
            "to record it")
    add("WCVP", paste0("release of ", rel),
        paste0("downloaded ", format(w$downloaded)),
        paste0(nrow(w$names), " names, ", nrow(w$distribution),
               " distribution records",
               if (!is.null(w$md5)) paste0(", md5 ", w$md5) else ""),
        wcvpUrl())
  }

  #WGSRPD
  wf <- file.path(wdir, "wgsrpd_level3.geojson")
  if (file.exists(wf)) {
    add("WGSRPD level 3", "TDWG wgsrpd (GitHub, master)",
        paste0("downloaded ", format(as.Date(file.mtime(wf)))),
        "369 botanical countries", wgsrpdUrl())
  }

  #GIFT
  latest <- NA
  if (check_online) {
    latest <- try(giftLatestVersion(), silent = TRUE)
    if (inherits(latest, "try-error")) latest <- NA
  }
  for (v in giftPreparedVersions()) {
    f <- file.path(cacheDir("gift", v), "info.rds")
    i <- if (file.exists(f)) readRDS(f) else
      list(prepared = as.Date(file.mtime(
        file.path(cacheDir("gift", v), "distribution.rds"))))
    det <- if (!is.null(i$records)) {
      paste0(i$records, " records, ", i$species, " taxa, ", i$regions,
             " regions; taxonomy: ", i$taxonomy)
    } else "prepared data"
    if (!is.na(latest) && latest != v) {
      det <- paste0(det, " (latest version available: ", latest, ")")
    }
    add("GIFT", v, paste0("prepared ", format(i$prepared)), det,
        paste0(giftServer(), "/api/extended/index", v, ".php"))
  }

  #GIFT regions downloaded species by species (not prepared)
  gdirs <- list.dirs(cacheDir("gift"), full.names = FALSE, recursive = FALSE)
  for (v in setdiff(gdirs, giftPreparedVersions())) {
    files <- list.files(cacheDir("gift", v), pattern = "geojson$",
                        full.names = TRUE)
    if (length(files) > 0) {
      add("GIFT", v, paste0("regions downloaded ",
                            format(min(as.Date(file.mtime(files)))), " to ",
                            format(max(as.Date(file.mtime(files))))),
          paste0("regions: ", length(files), " (queried species by species)"),
          paste0(giftServer(), "/api/extended/index", v, ".php"))
    }
  }

  #GloNAF
  gl <- list.files(cacheDir("glonaf"), recursive = TRUE,
                   pattern = "(rds|geojson)$", full.names = TRUE)
  gl <- gl[!grepl("cells.rds$", gl)]
  if (length(gl) > 0) {
    d <- as.Date(file.mtime(gl))
    add("GloNAF", "as served by the bRacatus GIFT server",
        paste0("server files dated ", format(min(d)), " to ", format(max(d))),
        paste0("species: ", sum(grepl("species", gl)), ", regions: ",
               sum(grepl("geojson$", gl))),
        paste0(giftServer(), "/bracatus/glonaf/"))
  }

  if (length(rows) == 0) return(NULL)
  do.call(rbind, rows)
}

# Records which reference data were used in the session
recordUse <- function(database, what) {
  used <- bracatusCache$used
  key <- paste(database, what)
  if (!key %in% names(used)) {
    used[[key]] <- data.frame(database = database, used = what,
                              stringsAsFactors = FALSE)
    bracatusCache$used <- used
  }
  invisible(NULL)
}

sessionUse <- function() {
  if (length(bracatusCache$used) == 0) return(NULL)
  out <- do.call(rbind, unname(bracatusCache$used))
  rownames(out) <- NULL
  out
}

methodsInfo <- function() {
  data.frame(
    setting = c("Grid", "Distances between cells", "Signal",
                "Range maps", "Models"),
    value = c("0.5 degree global grid (EPSG:4326)",
              paste("great-circle distance between cell centres",
                    "(radius 6371 km), in units of 100 km, rounded"),
              paste("sum of prior * (1 - distance / 200)^32,",
                    "plus 9 * prior of the cell of the record"),
              "gridded at 2 degrees, cells with >= 1% cover",
              "Model_accuracy and Model_biogeo (Arle et al. 2021)"),
    stringsAsFactors = FALSE)
}

citationsInfo <- function() {
  c(paste("Arle, E. et al. (2021) bRacatus: A method to estimate the accuracy",
          "and biogeographical status of georeferenced biological data.",
          "Methods in Ecology and Evolution, 12, 1609-1619.",
          "doi:10.1111/2041-210X.13629"),
    paste("WCVP (if used): Govaerts, R. et al. (2021) The World Checklist of",
          "Vascular Plants, a continuously updated resource for exploring",
          "global plant diversity. Scientific Data, 8, 215.",
          "doi:10.1038/s41597-021-00997-6"),
    paste("GIFT (if used): Weigelt, P., Konig, C. & Kreft, H. (2020) GIFT -",
          "A Global Inventory of Floras and Traits for macroecology and",
          "biogeography. Journal of Biogeography, 47, 16-43.",
          "doi:10.1111/jbi.13623"),
    paste("GloNAF (if used): van Kleunen, M. et al. (2019) The Global",
          "Naturalized Alien Flora (GloNAF) database. Ecology, 100, e02542.",
          "doi:10.1002/ecy.2542"),
    paste("WGSRPD (if WCVP is used): Brummitt, R.K. (2001) World Geographical",
          "Scheme for Recording Plant Distributions, 2nd edition. TDWG."))
}
