test_that("rasteriseChecklists reuses the cells of keyed regions", {
  cl <- countryChecklist(c("Uruguay", "Paraguay"), c("native", "alien"))
  plain <- bRacatus:::valueID(bRacatus:::rasteriseChecklists(cl))
  key <- paste0("test:", format(Sys.time(), "%OS6"), runif(1))
  cl2 <- lapply(cl, function(x) { x$cell_key <- paste0(key, x$name); x })
  first <- bRacatus:::valueID(bRacatus:::rasteriseChecklists(cl2))
  expect_equal(first, plain)
  memo <- bRacatus:::cellMemo()
  expect_true(exists(paste0(key, "Uruguay"), envir = memo))
  # the stored cells are used (not recomputed): overwrite them and check
  assign(paste0(key, "Uruguay"), c(1L, 2L), envir = memo)
  hacked <- bRacatus:::valueID(bRacatus:::rasteriseChecklists(cl2))
  expect_equal(sort(hacked$Native$cell_ID), c(1L, 2L))
})

test_that("giftDistributionBulk aggregates the status per region", {
  bulk <- data.table::data.table(
    work_ID = 1L, work_species = "Aus bus",
    entity_ID = c(10L, 10L, 20L, 30L, 40L),
    native = c(1L, 0L, 0L, NA, 1L), naturalized = c(0L, 1L, 1L, NA, NA))
  data.table::setkeyv(bulk, "work_species")
  d <- bRacatus:::giftDistributionBulk(bulk, "Aus bus")
  expect_equal(d$entity_ID, c(10, 20, 30, 40))
  expect_equal(d$native, c(1, 0, NA, 1))
  expect_null(bRacatus:::giftDistributionBulk(bulk, "Aus cus"))
})

test_that("prepareReferenceData checks its arguments", {
  expect_error(prepareReferenceData("glonaf"), "species")
  expect_error(prepareReferenceData("gbif"))
})

test_that("prepared data give the same results as remote queries", {
  # Run prepareReferenceData(c("wcvp", "gift")) with 
  # options(bRacatus.cache_dir = <dir>) and set BRACATUS_PREPARED_DIR = <dir>
  skip_on_cran()
  prep <- Sys.getenv("BRACATUS_PREPARED_DIR")
  skip_if(prep == "", "BRACATUS_PREPARED_DIR not set")
  skip_if_offline("gift.uni-goettingen.de")
  old <- options(bRacatus.cache_dir = prep)
  on.exit(options(old))
  
  for (sp in c("Hakea sericea", "Ambrosia grayi", "Babiana tubulosa")) {
    bulk <- giftRegions(sp)
    # the same query through the API (empty cache, no prepared data)
    options(bRacatus.cache_dir = tempfile())
    api <- giftRegions(sp)
    options(bRacatus.cache_dir = prep)
    b <- sf::st_drop_geometry(bulk$Presence)
    a <- sf::st_drop_geometry(api$Presence)
    # the bulk data also include records under synonyms: a superset
    expect_true(all(a$entity_ID %in% b$entity_ID))
    shared <- match(a$entity_ID, b$entity_ID)
    expect_equal(b$native[shared], a$native)
    expect_equal(b$area[shared], a$area, tolerance = 1e-6)
    # identical cells from the prepared index and from rasterising
    expect_equal(
      bRacatus:::valueID(bRacatus:::rasteriseChecklists(api)),
      bRacatus:::valueID(bRacatus:::rasteriseChecklists(
        lapply(bulk, function(x) x[x$entity_ID %in% a$entity_ID, ]))))
  }
  
  w <- wcvpRegions("Opuntia ficus-indica", wcvp_dir = file.path(prep, "wcvp"))
  expect_gt(nrow(w$Alien), 10)
  sig <- signalCalculation(w, data.frame(species = "x", 
    decimalLongitude = c(-99, 15, 147), decimalLatitude = c(19, 37, -33)))
  expect_equal(nrow(sig), 3)
  # Mexico (native) is more native than Sicily and Australia (introduced)
  bio <- biogeoStatus(sig)
  expect_gt(bio$biogeoStatus[1], max(bio$biogeoStatus[2:3]))
})
