## map file names, the DM QC run record and the checks made by dm_upload()

test_that("delayed-mode maps are overwritten and near real-time maps are dated", {
  expect_equal(basename(qc_map_file("maps", cid = "ct189", QCmode = "dm")), "map_ct189.png")
  expect_equal(basename(qc_map_file("maps", cid = "ct189", QCmode = "nrt")),
               paste0("map_ct189_", Sys.Date(), ".png"))
  expect_equal(basename(qc_map_file("maps", cid = "ct189")),
               paste0("map_ct189_", Sys.Date(), ".png"))
  expect_equal(basename(qc_map_file("maps", cid = NULL, QCmode = "dm")), "map.png")
})

## a working directory with the files of one DM QC run, and its run record
dm_test_run <- function(dir, cid = "ct999") {
  dir.create(file.path(dir, "qc/aodn"), recursive = TRUE)
  dir.create(file.path(dir, "qc/diag"), recursive = TRUE)
  dir.create(file.path(dir, "qc/maps"), recursive = TRUE)
  started <- Sys.time() - 60
  csv <- file.path(dir, "qc/aodn", paste0("IMOS_ATF-SATTAG_Location-QC_diag_", cid, "_dm.csv"))
  readr::write_csv(data.frame(ref = c("ct999-001-24", "ct999-003-24"), lat = c(-50, -51)), csv)
  zf <- file.path(dir, "qc/aodn", paste0(cid, "_dm.zip"))
  utils::zip(zf, csv, flags = "-jq")
  unlink(csv)
  plots <- c(paste0("qc/maps/map_", cid, ".png"),
             paste0("qc/diag/", c("lat", "lon"), "_coverage_", cid, ".jpg"))
  for (p in plots) writeLines("plot", file.path(dir, p))
  run <- list(cid = cid,
              qc_started = format(started, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
              zip = paste0("qc/aodn/", cid, "_dm.zip"),
              zip_md5 = dm_qc_md5(zf),
              map = plots[1],
              coverage = plots[2:3],
              upload = c("ct999-001-24", "ct999-003-24"),
              not_uploaded = "ct999-002-24",
              blocked = FALSE,
              no_animal_metadata = "ct999-003-24",
              registry = file.path(dir, "dm_not_uploaded.csv"),
              local.dir = file.path(dir, "qc/dm_all"),
              uploaded = NULL)
  dm_qc_write_run(run, dm_qc_run_file(dir, cid))
  dm_qc_registry(file = run$registry, cid = cid, meta = NULL, dropped = "ct999-002-24")
  invisible(run)
}

test_that("the run record reads back and its files pass the checks", {
  dir <- withr::local_tempdir()
  dm_test_run(dir)
  run <- jsonlite::read_json(dm_qc_run_file(dir, "ct999"), simplifyVector = TRUE)
  expect_equal(run$upload, c("ct999-001-24", "ct999-003-24"))
  expect_equal(run$coverage, c("qc/diag/lat_coverage_ct999.jpg", "qc/diag/lon_coverage_ct999.jpg"))
  expect_null(run$uploaded)
  expect_equal(dm_qc_check_run(run, dir), character(0))
})

test_that("a changed zip file, an old plot or a missing plot fails the checks", {
  dir <- withr::local_tempdir()
  run <- dm_test_run(dir)
  ## plot from an earlier run
  old <- file.path(dir, run$coverage[1])
  Sys.setFileTime(old, Sys.time() - 3600)
  expect_match(dm_qc_check_run(run, dir), "plot older than the run")
  ## missing plot
  unlink(file.path(dir, run$map))
  expect_true(any(grepl("plot not found", dm_qc_check_run(run, dir))))
  ## changed zip file
  cat("x", file = file.path(dir, run$zip), append = TRUE)
  expect_true(any(grepl("zip file changed", dm_qc_check_run(run, dir))))
})

test_that("dm_upload() checks the run and needs an interactive session to upload", {
  skip_if(interactive(), "dm_upload() would ask to upload")
  dir <- withr::local_tempdir()
  run <- dm_test_run(dir)
  out <- NULL
  utils::capture.output(out <- suppressMessages(dm_upload("ct999", dir, open = FALSE)))
  expect_false(out)
  log <- readLines(file.path(dir, "qc/diag/ct999_dm_log.txt"))
  expect_true(any(grepl("Upload skipped", log)))
  ## a changed zip file stops it
  cat("x", file = file.path(dir, run$zip), append = TRUE)
  expect_error(suppressMessages(dm_upload("ct999", dir, open = FALSE)), "do not match")
})

test_that("dm_upload() stops without a run record and does nothing without a zip file", {
  dir <- withr::local_tempdir()
  expect_error(dm_upload("ct998", dir, open = FALSE), "Run imos_smru_dm_qc\\(\\) first")
  dir.create(file.path(dir, "qc/diag"), recursive = TRUE)
  dm_qc_write_run(list(cid = "ct998", qc_started = "2026-12-08 12:00:00", zip = NULL,
                       blocked = TRUE), dm_qc_run_file(dir, "ct998"))
  expect_false(suppressMessages(dm_upload("ct998", dir, open = FALSE)))
  log <- readLines(file.path(dir, "qc/diag/ct998_dm_log.txt"))
  expect_true(any(grepl("upload blocked", log)))
})
