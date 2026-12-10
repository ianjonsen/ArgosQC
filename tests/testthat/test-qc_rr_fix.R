test_that("qc_rr_fix reverts only implausible re-routed locations", {
  skip_if_not_installed("aniMotum")
  d <- aniMotum::ellie[1:200, ]
  fit <- suppressWarnings(suppressMessages(
    aniMotum::fit_ssm(d, model = "rw", time.step = 6, control = aniMotum::ssm_control(verbose = 0))))

  ## re-routed locations: the predicted locations, with 4 locations moved
  p <- fit$ssm[[1]]$predicted
  rr <- p[, c("id", "date", "x.se", "y.se")]
  rr$on_land <- FALSE
  xy <- sf::st_coordinates(rr)
  pxy <- xy
  xy[20, 2] <- xy[20, 2] + 500   # 1) spike, moved by re-routing: reverted
  xy[40, 2] <- xy[40, 2] + 500   # 2) spike, kept on land: not checked
  rr$on_land[40] <- TRUE
  xy[60, 1] <- xy[60, 1] + 1     # 3) moved 1 km: plausible
  xy[80, 2] <- xy[80, 2] + 500   # 4) spike in the SSM-predicted locations,
  pxy[80, 2] <- pxy[80, 2] + 500 #    not moved by re-routing: kept
  sf::st_geometry(fit$ssm[[1]]$predicted) <- sf::st_sfc(lapply(seq_len(nrow(pxy)), function(i)
    sf::st_point(pxy[i, 1:2])), crs = sf::st_crs(p))
  sf::st_geometry(rr) <- sf::st_sfc(lapply(seq_len(nrow(xy)), function(i)
    sf::st_point(xy[i, 1:2])), crs = sf::st_crs(p))
  fit$ssm[[1]]$rerouted <- rr

  out <- qc_rr_fix(fit, vmax = 2)
  fx <- attr(out, "rr_fixed")
  new <- sf::st_coordinates(out$ssm[[1]]$rerouted)

  expect_equal(nrow(fx), 1)
  expect_equal(fx$date, rr$date[20])
  expect_gt(fx$speed_prev_ms, 4)
  expect_equal(unname(new[20, 1:2]), unname(pxy[20, 1:2]))
  expect_true(out$ssm[[1]]$rerouted$on_land[20])
  expect_equal(unname(new[40, 2]), unname(xy[40, 2]))
  expect_equal(unname(new[60, 1]), unname(xy[60, 1]))
  expect_equal(unname(new[80, 2]), unname(xy[80, 2]))

  ## nothing implausible: no rows, fit unchanged
  fit$ssm[[1]]$rerouted <- fit$ssm[[1]]$predicted[, c("id", "date", "x.se", "y.se")]
  fit$ssm[[1]]$rerouted$on_land <- FALSE
  out2 <- qc_rr_fix(fit, vmax = 2)
  expect_equal(nrow(attr(out2, "rr_fixed")), 0)

  ## report: file written, then removed when a later run reverts nothing
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  f <- suppressMessages(qc_rr_report(out, dir, "ct0"))
  expect_true(file.exists(f))
  expect_equal(nrow(read.csv(f)), 1)
  expect_null(qc_rr_report(out2, dir, "ct0"))
  expect_false(file.exists(f))
})
