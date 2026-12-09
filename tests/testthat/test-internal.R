test_that("occID uses the same half degree cell numbering as before", {
  occ <- data.frame(decimalLongitude = c(-179.75, 179.75, 0.1, -0.1),
                    decimalLatitude  = c(89.75, -89.75, 0.1, -0.1))
  id <- bRacatus:::occID(occ)$ID_points
  # row 180 / col 361 and row 181 / col 360 of a 360 x 720 grid
  expect_equal(id, c(1, 259200, 179 * 720 + 361, 180 * 720 + 360))
})

test_that("occID reproduces the cell IDs stored in the example data", {
  expect_equal(bRacatus:::occID(signals_3)$ID_points, signals_3$ID_points)
})

test_that("rasteriseChecklists spreads probability over covered cells", {
  cl <- countryChecklist(c("Uruguay", "Paraguay"), c("native", "alien"))
  rr <- bRacatus:::rasteriseChecklists(cl)
  expect_named(rr, c("Presence", "Native", "Alien"))
  ids <- bRacatus:::valueID(rr)
  # a single feature has probability 1 / n cells in each of its n cells
  expect_equal(sum(ids$Native$prob), 1)
  expect_equal(length(unique(ids$Native$prob)), 1)
  # two non-overlapping features keep their own probabilities
  expect_equal(nrow(ids$Presence), nrow(ids$Native) + nrow(ids$Alien))
  expect_true(all(ids$Presence$prob > 0 & ids$Presence$prob <= 1))
})

test_that("rasteriseChecklists handles empty reference regions", {
  cl <- countryChecklist("Uruguay", "native")
  rr <- bRacatus:::rasteriseChecklists(cl)
  expect_equal(nrow(bRacatus:::valueID(rr)$Alien), 0)
})

test_that("accuracy and biogeoStatus run on example signals", {
  acc <- accuracy(signals)
  expect_true("accuracy" %in% names(acc))
  expect_true(all(acc$accuracy >= 0 & acc$accuracy <= 1))
  bio <- biogeoStatus(signals)
  expect_true("biogeoStatus" %in% names(bio))
  expect_true(all(bio$biogeoStatus >= 0 & bio$biogeoStatus <= 1))
})
