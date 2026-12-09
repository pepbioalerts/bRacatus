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

test_that("cellDistances computes great-circle distances in 100 km units", {
  grid <- bRacatus:::globalGrid(0.5)
  eq <- terra::cellFromXY(grid, cbind(c(0.25, 0.25, 180 - 0.25), 
                                      c(0.25, 10.25, -0.25)))
  d <- bRacatus:::cellDistances(eq[1], eq)
  expect_equal(dim(d), c(1L, 3L))
  expect_equal(d[1, 1], 0)                               # same cell
  expect_equal(d[1, 2], round(2 * pi * 6371 / 36 / 100)) # 10 degrees
  expect_equal(d[1, 3], 200)                             # antipode
  # symmetric, and works with several cells on both sides
  m <- bRacatus:::cellDistances(eq, eq)
  expect_equal(m, t(m))
})

test_that("cellSignals matches an explicit loop and handles empty sets", {
  cells <- c(129241, 129250, 140000)
  ref <- c(129241, 129242, 129962)
  prob <- c(0.5, 0.3, 0.2)
  expected <- vapply(cells, function(u) {
    prox <- 1 - bRacatus:::cellDistances(u, ref)[1, ] / 200
    sum(prob * prox^32) + 9 * sum(prob[ref == u])
  }, numeric(1))
  expect_equal(bRacatus:::cellSignals(cells, ref, prob), expected)
  # chunking does not change the result
  expect_equal(bRacatus:::cellSignals(cells, ref, prob, chunk_size = 1),
               expected)
  expect_equal(bRacatus:::cellSignals(cells, integer(0), numeric(0)),
               c(0, 0, 0))
})

test_that("signalCalculation works offline and is deterministic", {
  cl <- countryChecklist(c("South Africa", "Australia"), c("native", "alien"))
  s1 <- signalCalculation(cl, pts)
  s2 <- signalCalculation(cl, pts)
  expect_identical(s1, s2)
  expect_equal(nrow(s1), nrow(pts))
  expect_equal(max(s1$signal32_10), 1)
  bio <- biogeoStatus(s1)
  expect_gt(mean(bio$biogeoStatus > 0.5), 0.8)
  # presence only
  s3 <- signalCalculation(cl, pts, biogeo = FALSE)
  expect_equal(s3$signal32_10, s1$signal32_10)
  expect_false("signal_native32_10" %in% names(s3))
})

test_that("fetchFiles returns NA for failed downloads and keeps no partials", {
  skip_on_cran()
  skip_if_offline("gift.uni-goettingen.de")
  d <- tempfile(); dir.create(d)
  urls <- c("https://gift.uni-goettingen.de/geojson/geojson_smaller3.2/10.geojson",
            "https://gift.uni-goettingen.de/no/such/file.geojson")
  f <- bRacatus:::fetchFiles(urls, file.path(d, c("a.geojson", "b.geojson")),
                             retries = 2)
  expect_true(file.exists(f[1]))
  expect_true(is.na(f[2]))
  # missing files are remembered, not retried
  expect_equal(sort(list.files(d)), c("a.geojson", "b.geojson.missing"))
  t <- system.time(f2 <- bRacatus:::fetchFiles(
    urls, file.path(d, c("a.geojson", "b.geojson"))))[["elapsed"]]
  expect_equal(f2, f)
  expect_lt(t, 1)
})
