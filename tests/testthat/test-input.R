test_that("giveOcc standardises column names", {
  occ <- example_occ()
  expect_true(all(c("species", "decimalLongitude", "decimalLatitude") %in%
                    names(occ)))
  expect_equal(nrow(occ), 10)
})

test_that("occSpatialPoints returns sf points in WGS84", {
  pts_sf <- occSpatialPoints(example_occ())
  expect_s3_class(pts_sf, "sf")
  expect_equal(nrow(pts_sf), 10)
  expect_equal(sf::st_crs(pts_sf)$epsg, 4326L)
  expect_true(all(sf::st_geometry_type(pts_sf) == "POINT"))
})

test_that("bundled spatial data use sf / terra classes", {
  expect_s3_class(Range_Phalanger_orientalis, "sf")
  expect_s3_class(H_mirandae_sp, "sf")
  id <- terra::unwrap(ID_raster)
  expect_s4_class(id, "SpatRaster")
  expect_equal(terra::ncell(id), 259200)
  expect_equal(terra::values(id, mat = FALSE), seq_len(259200))
})

test_that("countryChecklist builds reference regions", {
  cl <- countryChecklist(c("Brazil", "Argentina", "Uruguay", "Paraguay"),
                         c("native", "alien", "unknown", "native"))
  expect_ref_regions(cl)
  expect_equal(nrow(cl$Presence), 4)
  expect_equal(nrow(cl$Native), 2)
  expect_equal(nrow(cl$Alien), 1)
  expect_error(countryChecklist("Brazil", c("native", "alien")))
  expect_error(countryChecklist("Atlantis", "native"), "not found")
})

test_that("rangeMaps grids a range map at 2 degrees", {
  rm <- rangeMaps(Range_Phalanger_orientalis)
  expect_ref_regions(rm)
  expect_gt(nrow(rm$Native), 0)
  expect_gt(nrow(rm$Alien), 0)
  # every feature is a 2 x 2 degree cell with at least 1% cover
  bb <- vapply(sf::st_geometry(rm$Presence),
               function(g) diff(sf::st_bbox(g)[c(1, 3)]), numeric(1))
  expect_true(all(abs(bb - 2) < 1e-6))
  expect_true(all(rm$Presence$layer >= 0.01))
  # each 2 degree cell near the equator is ~ 49,000 km2
  expect_true(all(rm$Presence$area > 40000 & rm$Presence$area < 50000))
})

test_that("rangeMaps accepts sp and terra inputs", {
  skip_if_not_installed("sp")
  ref <- rangeMaps(Range_Phalanger_orientalis)
  sp_in <- sf::as_Spatial(Range_Phalanger_orientalis)
  expect_equal(nrow(rangeMaps(sp_in)$Presence), nrow(ref$Presence))
  tv_in <- terra::vect(Range_Phalanger_orientalis)
  expect_equal(nrow(rangeMaps(tv_in)$Presence), nrow(ref$Presence))
})
