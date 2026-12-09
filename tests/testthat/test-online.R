test_that("giftRegions retrieves reference regions from the GIFT API", {
  skip_if_no_gift()
  # native in Australia, alien in South Africa, Europe and New Zealand
  regs <- giftRegions("Hakea sericea")
  expect_ref_regions(regs)
  expect_gt(nrow(regs$Native), 0)
  expect_gt(nrow(regs$Alien), 0)
  expect_true(all(c("entity_ID", "native", "naturalised") %in% 
                    names(regs$Presence)))
  expect_true(all(regs$Presence$area > 1000))
})

test_that("giftRegions reuses cached polygons", {
  skip_if_no_gift()
  first <- giftRegions("Ambrosia grayi")
  t_cached <- system.time(second <- giftRegions("Ambrosia grayi"))
  expect_equal(sf::st_drop_geometry(first), sf::st_drop_geometry(second))
  expect_equal(nrow(first$Presence), nrow(second$Presence))
})

test_that("local distances match the distance files on the GIFT server", {
  skip_if_no_gift()
  for (id in c(100L, 129241L, 200000L)) {
    srv <- bRacatus:::readRemoteRDS(paste0(bRacatus:::giftServer(), 
                                           "/bracatus/distances/", id),
                                    "test_distances")
    expect_false(inherits(srv, "try-error"))
    loc <- bRacatus:::cellDistances(id, seq_len(259200))[1, ]
    ok <- !is.na(srv)   # a few server values are NaN (numerical artefacts)
    expect_gt(mean(ok), 0.999)
    expect_equal(loc[ok], srv[ok])
  }
})

test_that("giftRegions returns NULL for unknown species", {
  skip_if_no_gift()
  expect_warning(x <- giftRegions("Notaplant nonexistens"), "GIFT does not")
  expect_null(x)
})

test_that("glonafRegions retrieves reference regions from GloNAF", {
  skip_if_no_gift()
  regs <- glonafRegions("Ambrosia grayi")
  expect_ref_regions(regs)
  expect_gt(nrow(regs$Alien), 0)
})

test_that("signalCalculation works end to end with GIFT regions", {
  skip_if_no_gift()
  regs <- giftRegions("Babiana tubulosa")
  expect_ref_regions(regs)
  sig <- signalCalculation(regs, pts)
  expect_equal(nrow(sig), nrow(pts))
  acc <- accuracy(sig)
  expect_true(all(acc$accuracy >= 0 & acc$accuracy <= 1))
})

test_that("signalCalculation gives sensible biogeographic status", {
  skip_if_no_gift()
  # Babiana tubulosa is endemic to South Africa
  regs <- countryChecklist(c("South Africa", "Australia"), 
                           c("native", "alien"))
  sig <- signalCalculation(regs, pts)
  expect_equal(nrow(sig), nrow(pts))
  expect_true(all(c("ID_points", "signal32_10", "signal_native32_10",
                    "signal_alien32_10") %in% names(sig)))
  expect_equal(max(sig$signal32_10), 1)
  acc <- accuracy(sig)
  bio <- biogeoStatus(sig)
  expect_true(all(acc$accuracy >= 0 & acc$accuracy <= 1))
  expect_true(all(bio$biogeoStatus >= 0 & bio$biogeoStatus <= 1))
  # most records of a South African endemic in South Africa are native
  expect_gt(mean(bio$biogeoStatus > 0.5), 0.8)
})

test_that("getOcc downloads GBIF records", {
  skip_on_cran()
  skip_if_offline("api.gbif.org")
  occ <- getOcc("Hemitriccus mirandae")
  expect_s3_class(occ, "data.frame")
  expect_gt(nrow(occ), 0)
  expect_true(all(c("decimalLongitude", "decimalLatitude") %in% names(occ)))
})

test_that("wcvpRegions builds reference regions from WCVP", {
  # Downloads ~90 MB the first time. Set BRACATUS_WCVP_DIR to a folder to run.
  skip_on_cran()
  wcvp_dir <- Sys.getenv("BRACATUS_WCVP_DIR")
  skip_if(wcvp_dir == "", "BRACATUS_WCVP_DIR not set")
  regs <- wcvpRegions("Babiana tubulosa", wcvp_dir = wcvp_dir)
  expect_ref_regions(regs)
  expect_true("CPP" %in% regs$Native$LEVEL3_COD)  # Cape Provinces
  # a species with a well known introduced range
  regs2 <- wcvpRegions("Opuntia ficus-indica", wcvp_dir = wcvp_dir)
  expect_ref_regions(regs2)
  expect_gt(nrow(regs2$Alien), 10)
  expect_true(any(regs2$Alien$LEVEL2_COD == 50))  # introduced in Australia
  # synonyms are resolved to the accepted name
  expect_message(wcvpRegions("Opuntia vulgaris", wcvp_dir = wcvp_dir), 
                 "synonym")
  expect_warning(expect_null(wcvpRegions("Notaplant nonexistens", 
                                         wcvp_dir = wcvp_dir)), "not found")
  # end to end: records of a South African endemic are native
  skip_if_offline("gift.uni-goettingen.de")
  sig <- signalCalculation(regs, pts)
  bio <- biogeoStatus(sig)
  expect_gt(mean(bio$biogeoStatus > 0.5), 0.8)
})
