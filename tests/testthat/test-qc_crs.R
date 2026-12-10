test_that("qc_crs chooses one projection from the campaign extent", {
  set.seed(1)
  lat <- c(runif(500, -40, -36), 10)   # one erroneous location
  lon <- runif(501, 140, 150)
  p <- qc_crs(lon, lat)
  expect_identical(p, aniMotum::auto_crs(lon[lat < 0], lat[lat < 0]))
  expect_match(p, "\\+units=km")
  expect_error(qc_crs(NA_real_, NA_real_), "No valid locations")
})

test_that("qc_write_proj replaces only proj null in the config file", {
  f <- tempfile(fileext = ".json")
  on.exit(unlink(f))
  writeLines(c('[{"model":', '\t{', '\t"proj":null,',
               '\t"barrier":null', '\t}', '}]'), f)
  expect_true(qc_write_proj(f, "+proj=merc +lon_0=145 +units=km"))
  txt <- readLines(f)
  expect_identical(txt[3], '\t"proj":"+proj=merc +lon_0=145 +units=km",')
  expect_identical(txt[4], '\t"barrier":null')
  conf <- jsonlite::read_json(f, simplifyVector = TRUE)
  expect_identical(conf$model$proj, "+proj=merc +lon_0=145 +units=km")

  ## no proj null left: warn and leave the file unchanged
  expect_warning(ok <- qc_write_proj(f, "+proj=merc"), "Set \"proj\" there by hand")
  expect_false(ok)
  expect_identical(readLines(f), txt)
})
