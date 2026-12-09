#' giftRegions
#'
#' Gets regions listed by GIFT for plant species
#'
#' Since version 3.0, the taxonomy of the Global Inventory of Floras and
#' Traits (GIFT) is standardised according to the World Checklist of Vascular
#' Plants (WCVP). The species name provided is looked up in GIFT and all the
#' names standardised to the same WCVP taxon are used to retrieve the
#' checklists in which the species is listed.
#'
#' @importFrom jsonlite read_json
#' @importFrom sf st_as_sf
#' @param species character, species binomial name
#' @param min_size numeric, minimum size of checklists (in km2) to be included
#' in the analysis.
#' @param max_size numeric, maximum size of checklists (in km2) to be included
#' in the analysis.
#' @param GIFT_version character, version of GIFT to be queried (e.g. "3.2").
#' Default is "latest", which uses the latest stable version.
#' @return This function returns a list containing three shapefiles derived by
#' information supplied by GIFT. "regs" includes all the features corresponding
#' to regions where the species has been listed as present. "regs_native"
#' includes all the features corresponding to regions where the species has
#' been listed as native. And "regs_alien" includes all the features
#' corresponding to regions where the species has been listed as alien.
#' @examples
#' \donttest{
#' gift_reference_regions <- giftRegions("Babiana tubulosa")
#' }
#' @export
giftRegions <- function(species, min_size = 1000, max_size = 100000000000,
                        GIFT_version = "latest"){

  species <- trimws(species)
  genus <- gsub("(^.*) (.*$)","\\1",species)  #get genus
  epithet <- gsub("(^.*) (.*$)","\\2",species)  #get epithet

  jdata <- try(suppressWarnings({
    if (GIFT_version == "latest") GIFT_version <- giftLatestVersion()
    api <- giftApi(GIFT_version)

    #look up the species name in GIFT (names standardised according to WCVP)
    taxnames <- jsonlite::read_json(
      paste0(api, "?query=names_matched_unique&genus=",
             utils::URLencode(genus, reserved = TRUE), "&epithet=",
             utils::URLencode(epithet, reserved = TRUE)),
      simplifyVector = TRUE)

    giftDistribution(taxnames, genus, epithet, api)
  }), silent = TRUE)

  if(inherits(jdata, "try-error")){

    message("GIFT database currently not accessible due to server issues.
         Please try again later.")
    return(NULL)

  }

  if(is.null(jdata) || nrow(jdata) == 0){
    warning(paste0("GIFT does not have checklists for ", species, "."))
    return(NULL)
  }

  #download the shapefile for each region (in parallel, cached)
  geo <- readRemoteGeojsons(
    paste0(giftServer(), "/geojson/geojson_smaller", GIFT_version, "/",
           jdata$entity_ID, ".geojson"),
    file.path("gift", GIFT_version))
  
  regs_l <- list()
  for(i in seq_len(nrow(jdata)))
  {
    a <- geo[[i]]
    if(!inherits(a, "try-error") && nrow(a) > 0){
      a <- a[, intersect(c("entity_ID", "geo_entity", "area"), names(a))]
      a$entity_ID <- jdata$entity_ID[i]
      a$native <- jdata$native[i]
      a$naturalised <- jdata$naturalized[i]
      regs_l[[length(regs_l) + 1]] <- a
    }
  }
  
  if(length(regs_l) == 0){
    message("GIFT regions could not be downloaded. Please try again later.")
    return(NULL)
  }

  regs <- do.call(rbind, regs_l)
  regs$area <- as.numeric(regs$area)
  regs <- regs[which(regs$area > min_size), ]
  regs <- regs[which(regs$area < max_size), ]
  regs_native <- regs[which(regs$native == 1), ]
  regs_alien <- regs[which(regs$native == 0), ]
  regs_list <- list(regs, regs_native, regs_alien)
  names(regs_list) <- c("Presence", "Native", "Alien")
  return(regs_list)
}

# Retrieves the GIFT distribution (one row per GIFT region) of the WCVP taxon
# corresponding to genus + epithet.
giftDistribution <- function(taxnames, genus, epithet, api){

  if(length(taxnames) == 0 || nrow(taxnames) == 0) return(NULL)

  #names exactly matching the binomial and resolved to a WCVP taxon
  exact <- taxnames[which(taxnames$genus == genus &
                            taxnames$species_epithet == epithet &
                            !is.na(taxnames$work_ID)), ]
  if(nrow(exact) == 0) return(NULL)

  #prefer the name without infraspecific rank and the best matching score
  exact <- exact[order(!is.na(exact$subtaxon), -as.numeric(exact$overallscore)),]
  work_ID <- exact$work_ID[1]

  #all names in GIFT standardised to this WCVP taxon
  name_IDs <- unique(taxnames$name_ID[which(taxnames$work_ID == work_ID)])

  lists <- lapply(name_IDs, function(id){
    jsonlite::read_json(paste0(api, "?query=species_distr&nameid=",
                               as.integer(id)), simplifyVector = TRUE)
  })
  lists <- lists[vapply(lists, function(x) length(x) > 0 && NROW(x) > 0,
                        logical(1))]
  if(length(lists) == 0) return(NULL)

  lists <- as.data.frame(rbindlist(lists, fill = TRUE))
  lists$entity_ID <- as.numeric(lists$entity_ID)
  lists$native <- as.numeric(lists$native)
  lists$naturalized <- as.numeric(lists$naturalized)

  #aggregate the floristic status per region: native if listed as native in
  #any checklist, alien if only listed as non-native
  agg <- lapply(split(lists, lists$entity_ID), function(x){
    nat <- if (1 %in% x$native) 1 else if (0 %in% x$native) 0 else NA
    natu <- if (1 %in% x$naturalized) 1 else
      if (0 %in% x$naturalized) 0 else NA
    data.frame(entity_ID = x$entity_ID[1], native = nat, naturalized = natu)
  })
  do.call(rbind, agg)
}
