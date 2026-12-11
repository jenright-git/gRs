test_that("the bundled example data matches the chemistry schema", {
  expect_identical(check_grs_schema(gRs_data, error = FALSE), character())
  expect_invisible(check_grs_schema(gRs_data))
  expect_identical(check_grs_schema(gRs_data), gRs_data)
})

test_that("missing columns are named", {
  problems <- check_grs_schema(gRs_data[, setdiff(names(gRs_data), c("prefix", "chem_name"))],
                               error = FALSE)
  expect_match(problems, "missing column\\(s\\): prefix, chem_name", all = FALSE)
  expect_error(check_grs_schema(data.frame(location_code = "LOC_01")),
               "does not match the gRs chemistry schema")
})

test_that("column types and flag values are checked", {
  bad <- gRs_data[1:3, ]
  bad$concentration <- as.character(bad$concentration)
  bad$sampled_date_time <- format(bad$sampled_date_time)
  bad$detect_flag <- c("Y", "N", "maybe")
  bad$prefix <- c("<", NA, "=")
  problems <- check_grs_schema(bad, error = FALSE)
  expect_length(problems, 4)
  expect_match(problems, "`concentration` must be numeric", all = FALSE)
  expect_match(problems, "`sampled_date_time` must be a date-time", all = FALSE)
  expect_match(problems, "`detect_flag` may only hold", all = FALSE)
  expect_match(problems, "`prefix` may only hold", all = FALSE)
})

test_that("an all-missing text column is accepted whatever its type", {
  detects <- gRs_data[gRs_data$detect_flag == "Y", ]
  detects$prefix <- NA
  expect_identical(check_grs_schema(detects, error = FALSE), character())
})

test_that("water level tables are checked", {
  wl <- data.frame(
    site_id = "example",
    location_code = c("MW01", "MW02"),
    sampled_date_time = as.POSIXct(c("2024-01-01 09:00", "2024-01-01 10:00"), tz = "UTC"),
    water_depth = c(2.1, 3.4)
  )
  expect_identical(check_grs_schema(wl, type = "water_level", error = FALSE), character())

  no_measure <- wl[, c("site_id", "location_code", "sampled_date_time")]
  expect_match(check_grs_schema(no_measure, type = "water_level", error = FALSE),
               "no water level measurement column")

  wl$water_depth <- as.character(wl$water_depth)
  expect_match(check_grs_schema(wl, type = "water_level", error = FALSE),
               "`water_depth` must be numeric")
})

test_that("non data frames are refused", {
  expect_error(check_grs_schema(list(a = 1)), "must be a data frame")
})
