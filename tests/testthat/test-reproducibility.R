test_that("reproducibilityInfo reports software, methods and citations", {
  out <- utils::capture.output(info <- reproducibilityInfo())
  expect_s3_class(info, "bRacatusInfo")
  expect_named(info, c("software", "data", "session", "methods", 
                       "citations", "date", "cache_dir"))
  expect_true(all(c("R", "bRacatus", "terra", "sf") %in% 
                    info$software$component))
  expect_equal(info$software$version[info$software$component == "bRacatus"],
               as.character(utils::packageVersion("bRacatus")))
  expect_true(any(grepl("10.1111/2041-210X.13629", info$citations)))
  expect_true(any(grepl("Please cite", out)))
})

test_that("reproducibilityInfo saves text and json files", {
  txt <- tempfile(fileext = ".txt")
  json <- tempfile(fileext = ".json")
  suppressMessages(utils::capture.output(reproducibilityInfo(file = txt)))
  suppressMessages(utils::capture.output(reproducibilityInfo(file = json)))
  expect_true(any(grepl("Method settings", readLines(txt))))
  j <- jsonlite::read_json(json, simplifyVector = TRUE)
  expect_true("bRacatus" %in% j$software$component)
})

test_that("reproducibilityInfo reports prepared data and session use", {
  skip_on_cran()
  prep <- Sys.getenv("BRACATUS_PREPARED_DIR")
  skip_if(prep == "", "BRACATUS_PREPARED_DIR not set")
  old <- options(bRacatus.cache_dir = prep)
  on.exit(options(old))
  w <- wcvpRegions("Hakea sericea", wcvp_dir = file.path(prep, "wcvp"))
  g <- giftRegions("Hakea sericea", GIFT_version = "3.2")
  utils::capture.output(info <- reproducibilityInfo())
  expect_true(all(c("WCVP", "GIFT") %in% info$data$database))
  expect_equal(info$data$version[info$data$database == "GIFT"], "3.2")
  expect_true("3.2 (prepared data)" %in% info$session$used)
  expect_true("wcvp" %in% info$session$database)
})
