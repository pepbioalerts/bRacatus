bRacatus 2.1.0 (2026-12-09)
=========================

### MAJOR IMPROVEMENTS
  * Replaced the retired 'raster' and 'sp' packages by 'terra' and 'sf'. The 
    half degree grid and its cell numbering are unchanged, so results are 
    consistent with previous versions. Coverage of grid cells is now computed 
    exactly (terra) instead of approximately (raster), so `rangeMaps()` no 
    longer keeps a few cells whose real coverage is below the 1% threshold.
  * `giftRegions()` now uses the current GIFT API (v3.x, taxonomy standardised
    according to the World Checklist of Vascular Plants), with a new 
    `GIFT_version` argument. The old API (`/api/?query=species_distr`) has 
    been retired.
  * New function `wcvpRegions()` to build reference regions from the latest 
    release of the World Checklist of Vascular Plants (Kew) and the WGSRPD 
    level 3 polygons. Data are downloaded once and cached. Synonyms are 
    resolved to accepted names.
  * New function `prepareReferenceData()` to download, once, all the data 
    needed to process many species: WCVP, all GIFT checklists of vascular 
    plants (~3.6 million records) and region polygons, and GloNAF regions for
    a list of species. Every region is also converted once into the grid 
    cells it covers. Afterwards `giftRegions()`, `wcvpRegions()`, 
    `glonafRegions()` and `signalCalculation()` use the prepared data 
    automatically (and work offline), retrieving and gridding the reference 
    regions of a species in ~0.05 s instead of ~3 s (50,000 species: under 1
    hour instead of ~2 days, before computing the signals of the records).
  * New function `reproducibilityInfo()` reporting the metadata needed to 
    reproduce an analysis: versions of R, bRacatus and its dependencies 
    (including GEOS, GDAL and PROJ), versions and dates of the reference 
    data in the cache (WCVP release date and checksum, GIFT version and 
    taxonomy, GloNAF and WGSRPD file dates), the databases used in the 
    current session, the settings of the method and the references to cite.
    It can save this information as text or JSON.
  * `glonafRegions()` gains `native = "wcvp"` and a working 
    `native = "checklist"` option.
  * All links to the GIFT server now use https (the http links are 
    redirected, which R connections do not follow, breaking `giftRegions()`,
    `glonafRegions()` and `signalCalculation()`).

  * `signalCalculation()` computes the distances between cells locally 
    (great-circle distance between cell centres, in units of 100 km, rounded)
    instead of downloading one 259,200-value file from the GIFT server per 
    cell with records. Results are identical to the server values, and the 
    function is 50 to 700 times faster and no longer needs internet access. 
    About 3% of the server files had a NaN distance from a cell to itself, so 
    for records in those cells the signal of their own cell was ignored; it is
    now always included (differences of up to ~1% in the signals of the 
    affected records).
  * Region polygons (GIFT, GloNAF) are downloaded in parallel and cached on 
    disk between sessions (`options(bRacatus.cache_dir = ...)`, by default 
    `tools::R_user_dir("bRacatus", "cache")`). Downloads are retried, and html
    error pages served with status 200 are no longer read as data. Files that
    do not exist on the server are remembered and not requested again.
  * The grid cells covered by each GIFT, WCVP and GloNAF region are computed
    once per session and reused for all species.

### MINOR IMPROVEMENTS
  * `occSpatialPoints()` returns an `sf` object instead of a 
    `SpatialPointsDataFrame`.
  * `rangeMaps()` accepts `sf`, `SpatVector` and `Spatial` objects.
  * Example data sets `H_mirandae_sp` and `Range_Phalanger_orientalis` are now
    `sf` objects; `ID_raster` is a `PackedSpatRaster` (use `terra::unwrap()`).
    The previous `ID_raster` only pointed to a file on the author's computer.
  * `getOcc()` uses the 100,000 records limit of the GBIF search API (the 
    previous 200,000 limit was never reached, so large data sets were 
    truncated), and fixed a bug in the per-decade download.
  * `plotOcc()` uses the medium scale Natural Earth map (the large scale 
    required 'rnaturalearthhires', which is not on CRAN).
  * Remote connections are always closed, also on failure.
  * Removed dependencies: raster, sp, geojsonio. Added: curl.
  * Added a real test suite (the tests were not run before).


bRacatus 1.1.1 (2024-04-25)
=========================
  
### MAJOR IMPROVEMENTS
  * Adapted all functions plotting maps to deal with the sf problem of 'edge crosses edge'
  

bRacatus 1.1.0 (2023-10-25)
=========================
  
### MAJOR IMPROVEMENTS
  * Adapted all functions using the spatial packages rgdal, rgeos, and maptools to work without these dependencies. 
  

bRacatus 1.0.11 (2022-12-21)
=========================
  
### MINOR IMPROVEMENTS
  * Functions getOcc and signalCalculation now fail gracefully if the internet connection to the database is unavailable. 


bRacatus 1.0.10 (2022-12-20)
=========================

### MINOR IMPROVEMENTS
  * Changed authors e-mail, and cleaned code to avoid lines with more than 80 characters. 
  

bRacatus 1.0.9 (2022-09-16)
=========================
  
### MINOR IMPROVEMENTS
  * Fixed bug in function glonafRegions, that were producing errors due to a change in the GIFT database. 
  

bRacatus 1.0.8 (2022-08-09)
=========================
  
### MINOR IMPROVEMENTS
  * Fixed bug in functions rangeMap and biogeoStatus, that were producing errors when no alien range was provided. 
  

bRacatus 1.0.7 (2021-12-07)
=========================
  
### MINOR IMPROVEMENTS
  * Fixed the problem in that was preventing the vignette from being built and causing some tests to fail. 


bRacatus 1.0.6 (2021-11-09)
=========================
  
### MINOR IMPROVEMENTS
  * Changed the error message in the functions that use internet resources to an informative message, according to requirements made by CRAN. 


bRacatus 1.0.5 (2021-10-21)
=========================

### MAJOR IMPROVEMENTS
  * function glonafRegions included in the package to automatically retrieve data from GloNAF database.
  
### MINOR IMPROVEMENTS
  * fix in the function countryChecklist to allow plotting of the results by function plotRefReg.


bRacatus 1.0.4 (2021-05-28)
=========================

### MAJOR IMPROVEMENTS
  * Changed the "closeAllConnections()" in signalCalculation function to closing only the connections that were open, according to instructions received from CRAN staff. 
  * Fixed bug reported by user in accuracy function.


bRacatus 1.0.3 (2021-04-17)
=========================

### MAJOR IMPROVEMENTS
  * Function giftRegion, which caused the tests to fail, is now working.


bRacatus 1.0.2 (2021-01-15)
=========================

### MAJOR IMPROVEMENTS
  * Fixed bugs reported by users
  
### MINOR IMPROVEMENTS
  * Edited citations


bRacatus 1.0.1 (2020-12-10)
=========================

### MAJOR IMPROVEMENTS
  * Reformulated code according to comments from CRAN staff
  * Made the changes suggested by reviewers


bRacatus 1.0.0 (2020-08-18)
=========================

### MAJOR IMPROVEMENTS
  * Added a README.md
  * Added vignette
  * Added NEWS.md
  * Added Travis integration
  * Adapted code to good practice
  
### MINOR IMPROVEMENTS
  * Added citation
  * Added CRAN comments
  * Added travis badge to README
  * reformatted code
  
