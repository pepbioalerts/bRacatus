skip_if_no_gift <- function() {
  skip_on_cran()
  skip_if_offline("gift.uni-goettingen.de")
}

example_occ <- function() {
  test_data <- data.frame(
    sps = rep("Equus acephalus", 10),
    lon = c(-43.2, -58.4, -56, -44, -54.5, -57.4, -60.1, -68.5, -71.3, -47.5),
    lat = c(-22.9, -34.6, -34.8, -20, -25.5, -25.2, -3, -32.5, -41.1, -15.5))
  giveOcc(test_data, "sps", "lon", "lat")
}

expect_ref_regions <- function(x) {
  expect_type(x, "list")
  expect_named(x, c("Presence", "Native", "Alien"))
  for (k in names(x)) expect_s3_class(x[[k]], "sf")
  expect_gt(nrow(x$Presence), 0)
  expect_true("area" %in% names(x$Presence))
}

# keep downloads made by the tests out of the user cache
options(bRacatus.cache_dir = file.path(tempdir(), "bRacatus_cache"))
