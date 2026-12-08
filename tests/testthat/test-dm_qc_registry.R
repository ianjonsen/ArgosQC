## registry of deployments not uploaded to AODN, and the zip file check
##  (imos_smru_dm_qc() helpers)

test_meta <- function() {
  data.frame(device_id = c("ct999-001-24", "ct999-002-24", "ct999-003-24"),
             ptt = c(1L, 2L, 3L),
             body = c(11L, 12L, 13L),
             device_wmo_ref = c("Q1", NA, "Q3"),
             tag_type = "CTD",
             species = "Mirounga leonina",
             release_site = c("Kerguelen", "Kerguelen", NA),
             release_date = as.Date(c("2024-01-01", "2024-01-02", "2024-01-03")),
             stringsAsFactors = FALSE)
}

test_that("registry lists each deployment once, with its reason", {
  dir <- withr::local_tempdir()
  f <- file.path(dir, "dm_not_uploaded.csv")
  out <- dm_qc_registry(file = f, cid = "ct999", meta = test_meta(),
                        built = c("ct999-002-24", "ct999-004-24"),
                        not_qcd = "ct999-005-24",
                        dropped = c("ct999-004-24", "ct999-006-24"),
                        drop_file = "ct999_dropIDs.csv",
                        run_time = as.POSIXct("2026-12-08 12:00:00", tz = "UTC"),
                        version = "0.10-2.9005")
  reg <- readr::read_csv(f, col_types = readr::cols(.default = readr::col_character()),
                         progress = FALSE)
  expect_equal(reg$ref, c("ct999-002-24", "ct999-004-24", "ct999-005-24", "ct999-006-24"))
  expect_equal(reg$reason[reg$ref == "ct999-002-24"],
               "not in IMOS metadata file; QC'd, not uploaded")
  expect_equal(reg$reason[reg$ref == "ct999-004-24"],
               "dropIDs file (ct999_dropIDs.csv); not QC'd")
  expect_equal(reg$reason[reg$ref == "ct999-005-24"], "not in IMOS metadata file; not QC'd")
  expect_equal(reg$qc_output[reg$ref == "ct999-002-24"], "qc/dm_all")
  expect_true(is.na(reg$qc_output[reg$ref == "ct999-005-24"]))
  expect_equal(reg$ptt[reg$ref == "ct999-002-24"], "2")
  expect_equal(reg$release_date[reg$ref == "ct999-002-24"], "2024-01-02")
  expect_true(is.na(reg$ptt[reg$ref == "ct999-006-24"]))
  expect_true(all(reg$dm_qc_run == "2026-12-08 12:00:00"))
  expect_true(all(reg$argosqc_version == "0.10-2.9005"))
})

test_that("a repeated run replaces only that campaign's rows", {
  dir <- withr::local_tempdir()
  f <- file.path(dir, "dm_not_uploaded.csv")
  dm_qc_registry(file = f, cid = "ct998", meta = NULL, dropped = "ct998-001-23")
  dm_qc_registry(file = f, cid = "ct999", meta = test_meta(),
                 built = c("ct999-001-24", "ct999-002-24"))
  ## ct999-001-24 has since been added to the metadata file
  dm_qc_registry(file = f, cid = "ct999", meta = test_meta(), built = "ct999-002-24")
  reg <- readr::read_csv(f, col_types = readr::cols(.default = readr::col_character()),
                         progress = FALSE)
  expect_equal(reg$cid, c("ct998", "ct999"))
  expect_equal(reg$ref, c("ct998-001-23", "ct999-002-24"))
})

test_that("a campaign with nothing to record removes its earlier rows", {
  dir <- withr::local_tempdir()
  f <- file.path(dir, "dm_not_uploaded.csv")
  dm_qc_registry(file = f, cid = "ct999", meta = test_meta(), built = "ct999-002-24")
  dm_qc_registry(file = f, cid = "ct999", meta = test_meta())
  reg <- readr::read_csv(f, col_types = readr::cols(.default = readr::col_character()),
                         progress = FALSE)
  expect_equal(nrow(reg), 0)
})

test_that("zip file check finds deployments that must not be uploaded", {
  skip_if(!nzchar(Sys.which("zip")), "zip is not available")
  dir <- withr::local_tempdir()
  diag <- file.path(dir, "IMOS_ATF-SATTAG_Location-QC_diag_ct999_dm.csv")
  meta <- file.path(dir, "IMOS_ATF-SATTAG_Location-QC_metadata_ct999_dm.csv")
  readr::write_csv(data.frame(ref = c("ct999-001-24", "ct999-003-24"), lat = c(-50, -51)), diag)
  readr::write_csv(data.frame(device_id = c("ct999-001-24", "ct999-002-24")), meta)
  zf <- file.path(dir, "ct999_dm.zip")
  utils::zip(zf, c(diag, meta), flags = "-jq")
  expect_equal(dm_qc_zip_check(zf, c("ct999-002-24", "ct999-003-24", "ct999-009-24")),
               c("ct999-002-24", "ct999-003-24"))
  expect_equal(dm_qc_zip_check(zf, "ct999-009-24"), character(0))
  expect_equal(dm_qc_zip_check(zf, character(0)), character(0))
})
