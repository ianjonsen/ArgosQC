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
                        blocked = c("ct999-002-24", "ct999-004-24"),
                        not_qcd = "ct999-005-24",
                        dropped = c("ct999-004-24", "ct999-006-24"),
                        drop_file = "ct999_dropIDs.csv",
                        run_time = as.POSIXct("2026-12-08 12:00:00", tz = "UTC"),
                        version = "0.10-2.9005")
  reg <- readr::read_csv(f, col_types = readr::cols(.default = readr::col_character()),
                         progress = FALSE)
  expect_equal(reg$ref, c("ct999-002-24", "ct999-004-24", "ct999-005-24", "ct999-006-24"))
  expect_equal(reg$reason[reg$ref == "ct999-002-24"],
               "QC'd; campaign has no sex, age class or animal measurements; not uploaded")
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
                 blocked = c("ct999-001-24", "ct999-002-24"))
  ## ct999-001-24 is no longer blocked
  dm_qc_registry(file = f, cid = "ct999", meta = test_meta(), blocked = "ct999-002-24")
  reg <- readr::read_csv(f, col_types = readr::cols(.default = readr::col_character()),
                         progress = FALSE)
  expect_equal(reg$cid, c("ct998", "ct999"))
  expect_equal(reg$ref, c("ct998-001-23", "ct999-002-24"))
})

test_that("a campaign with nothing to record removes its earlier rows", {
  dir <- withr::local_tempdir()
  f <- file.path(dir, "dm_not_uploaded.csv")
  dm_qc_registry(file = f, cid = "ct999", meta = test_meta(), blocked = "ct999-002-24")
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

test_that("metadata flags: WMO ID, and sex, age class or any measurement", {
  dir <- withr::local_tempdir()
  f <- file.path(dir, "IMOS_ATF-SATTAG_Location-QC_metadata_ct999_dm.csv")
  readr::write_csv(data.frame(
    device_id = c("ct999-001-24", "ct999-002-24", "ct999-003-24", "ct999-004-24", "ct999-005-24"),
    sex = c("f", NA, NA, NA, NA),
    age_class = c(NA, "adult", NA, NA, NA),
    length = c(NA, NA, 2.3, NA, NA),
    estimated_mass = c(NA, NA, NA, 300, NA),
    actual_mass = c(NA, NA, NA, NA, NA),
    device_wmo_ref = c("Q1", NA, "Q3", " ", "Q5"),
    release_site = c("Iles Kerguelen", "Iles Kerguelen", NA, "Davis", "Davis")), f, na = "NA")
  a <- dm_qc_meta_flags(f)
  expect_equal(a$device_id, c("ct999-001-24", "ct999-002-24", "ct999-003-24", "ct999-004-24",
                              "ct999-005-24"))
  expect_equal(a$has_animal_metadata, c(TRUE, TRUE, TRUE, TRUE, FALSE))
  expect_equal(a$has_wmo, c(TRUE, FALSE, TRUE, FALSE, TRUE))
  expect_equal(a$has_release_site, c(TRUE, TRUE, FALSE, TRUE, TRUE))
  ## no table: no deployments
  expect_equal(nrow(dm_qc_meta_flags(file.path(dir, "absent.csv"))), 0)
  ## a campaign with none of these at all
  readr::write_csv(data.frame(device_id = c("ct998-001-24", "ct998-002-24"), sex = NA, age_class = NA,
                              length = NA, estimated_mass = NA, actual_mass = NA), f, na = "NA")
  expect_false(any(dm_qc_meta_flags(f)$has_animal_metadata))
})

test_that("registry records deployments with no WMO ID", {
  dir <- withr::local_tempdir()
  f <- file.path(dir, "dm_not_uploaded.csv")
  dm_qc_registry(file = f, cid = "ct999", meta = test_meta(), no_wmo = "ct999-002-24",
                 blocked = c("ct999-002-24", "ct999-003-24"), dropped = "ct999-004-24")
  reg <- readr::read_csv(f, col_types = readr::cols(.default = readr::col_character()),
                         progress = FALSE)
  expect_equal(reg$ref, c("ct999-002-24", "ct999-003-24", "ct999-004-24"))
  expect_equal(reg$reason[reg$ref == "ct999-002-24"], "no WMO ID; QC'd, not uploaded")
  expect_equal(reg$qc_output[reg$ref == "ct999-002-24"], "qc/dm_all")
  expect_match(reg$reason[reg$ref == "ct999-003-24"], "no sex, age class")
})

test_that("WMO IDs are required except for tu116, tu117 and tu120", {
  req <- formals(imos_smru_dm_qc)$require.wmo
  for (cid in c("tu116", "tu117", "tu120")) expect_false(eval(req, list(cid = cid)))
  for (cid in c("tu123", "tu126", "ct96", "wd04")) expect_true(eval(req, list(cid = cid)))
})

test_that("built deployments with no release site take the campaign's one site, or stop", {
  review <- data.frame(device_id = c("ct999-001-24", "ct999-002-24", "ct999-003-24"),
                       release_site = c("Iles Kerguelen", NA, NA),
                       site_source = c("nearest known site", "REVIEW", "REVIEW"))
  ## one site in the campaign: filled
  r <- dm_fill_release_site(review, campaign_sites = c("Iles Kerguelen", "Iles Kerguelen"),
                            cid = "ct999")
  expect_equal(r$release_site, rep("Iles Kerguelen", 3))
  expect_match(r$site_source[2], "campaign release site")
  ## the single site may come from built rows only
  r <- dm_fill_release_site(review, campaign_sites = character(0), cid = "ct999")
  expect_equal(r$release_site, rep("Iles Kerguelen", 3))
  ## no site at all: stop
  review$release_site[1] <- NA
  expect_error(dm_fill_release_site(review, campaign_sites = NA_character_, cid = "ct999"),
               "No release site for any deployment")
  ## several sites: stop
  expect_error(dm_fill_release_site(review, campaign_sites = c("Seal Bay", "Nuyts Reef"),
                                    cid = "ct999"), "several release sites")
  ## nothing missing: unchanged
  ok <- data.frame(device_id = "a", release_site = "Davis", site_source = "x")
  expect_identical(dm_fill_release_site(ok, "Casey", "ct999"), ok)
})
