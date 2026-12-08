## SSM choice (rw, crw, ou), Kinéis error radius by location, and psi fixing

test_that("qc_check_model accepts rw, crw and ou only", {
  expect_identical(qc_check_model("rw"), "rw")
  expect_identical(qc_check_model("crw"), "crw")
  expect_identical(qc_check_model("ou"), "ou")
  expect_error(qc_check_model("mp"), "must be one of")
  expect_error(qc_check_model("OU"), "must be one of")
  expect_error(qc_check_model(NULL), "got nothing")
  expect_error(qc_check_model(c("rw", "crw")), "must be one of")
})

test_that("qc_fix_psi estimates psi unless fix.psi is set", {
  ids <- c("a", "b", "c")
  expect_identical(qc_fix_psi(ids), c(FALSE, FALSE, FALSE))
  expect_identical(qc_fix_psi(ids, fix.psi = TRUE), c(TRUE, TRUE, TRUE))
  expect_identical(qc_fix_psi(ids, fix.psi = FALSE), c(FALSE, FALSE, FALSE))
  expect_error(qc_fix_psi(ids, fix.psi = "yes"), "must be true or false")
})

test_that("SMRU Kinéis error radius is set location by location", {
  ## one tag with legacy Argos Kalman filter ellipses, then Kinéis (circular)
  ##  ellipses, and one Argos least-squares location (no ellipse)
  n <- 6
  smru <- list(diag = data.frame(
    ref = "ct999-001-24",
    d_date = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 6 * (seq_len(n) - 1),
    lq = c(2, 1, 0, 3, 3, -9),
    lon = 70 + seq_len(n) * 0.1,
    lat = -49 - seq_len(n) * 0.1,
    semi_major_axis = c(1200, 2500, 900, 450, 300, NA),
    semi_minor_axis = c(300, 400, 150, 450, 300, NA),
    ellipse_orientation = c(45, 120, 80, 0, 0, NA)
  ))
  meta <- data.frame(device_id = "ct999-001-24")
  d <- smru_prep_loc(smru, meta, QCmode = "dm")$d_sf[[1]]
  expect_equal(d$error.radius, c(NA, NA, NA, 450, 300, NA))
})

test_that("grab_QC returns velocity estimates from an ou fit", {
  skip_if_not_installed("aniMotum", minimum_version = "1.5-0.9004")
  data("ellie", package = "aniMotum", envir = environment())
  fit <- suppressWarnings(suppressMessages(
    aniMotum::fit_ssm(ellie[1:150, ], model = "ou", time.step = 24,
                      control = aniMotum::ssm_control(verbose = 0))))
  skip_if(!isTRUE(fit$converged[1]), "ou fit to the ellie subset did not converge")
  for (w in c("fitted", "predicted")) {
    out <- grab_QC(fit, what = w, as_sf = FALSE)
    expect_true(nrow(out) > 0)
    expect_true(all(c("x.se", "y.se", "u", "v", "u.se", "v.se") %in% names(out)))
    out_sf <- grab_QC(fit, what = w, as_sf = TRUE)
    expect_true(all(c("u", "v") %in% names(out_sf)))
  }
})
