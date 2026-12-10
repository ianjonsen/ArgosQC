##' @title Revert implausible re-routed locations to their SSM estimates
##'
##' @description Re-routing off land ([aniMotum::route_path()]) can occasionally
##' move a location to an implausible position, far from the locations before and
##' after it. Such a location is returned to its SSM-predicted position at the
##' same time.
##'
##' @details A re-routed location is implausible when it was moved by
##' re-routing (its position differs from the SSM-predicted location at that
##' time) and both legs, to the previous and to the next location, are:
##'  1) longer than `dist` km; or
##'  2) faster than `2 * vmax` m/s.
##' The first and last locations of a track are not checked. Locations kept on
##' land by re-routing are not checked. Each implausible location takes the
##' position of the SSM-predicted location at that time, and `on_land` is set to
##' TRUE, as re-routing judged that position to be on land. The standard errors
##' are those of the SSM-predicted location already. Locations are checked once,
##' against the re-routed track.
##'
##' @param fit an aniMotum `ssm_df` fit object with re-routed locations
##' @param vmax the maximum travel speed (m/s) used in the SSM fit
##' @param dist the leg length (km) above which a leg is implausible
##'
##' @return `fit`, with implausible re-routed locations reverted, and attribute
##' `rr_fixed`: a data frame with one row per reverted location (id, date,
##' re-routed and SSM-predicted lon and lat, both leg lengths in km and both leg
##' speeds in m/s). It has no rows when nothing was reverted.
##'
##' @importFrom sf st_coordinates st_crs st_geometry st_sfc st_point st_transform
##'
##' @keywords internal

qc_rr_fix <- function(fit, vmax, dist = 1000) {

  out <- vector("list", nrow(fit))

  for (i in seq_len(nrow(fit))) {
    s <- fit$ssm[[i]]
    if (inherits(s, "try-error") || is.null(s$rerouted) || is.null(s$predicted)) next
    rr <- s$rerouted
    n <- nrow(rr)
    if (n < 3) next

    ## projection units to km
    u <- sf::st_crs(rr)$units
    k <- if (identical(u, "km")) 1 else if (identical(u, "m")) 1e-3 else
      stop("qc_rr_fix(): re-routed locations must be projected in km or m", call. = FALSE)

    o <- order(rr$date)
    rr <- rr[o, ]
    xy <- sf::st_coordinates(rr)[, 1:2, drop = FALSE]
    j <- match(rr$date, s$predicted$date)
    pxy <- sf::st_coordinates(s$predicted)[j, 1:2, drop = FALSE]

    ## moved by re-routing, and not kept on land
    moved <- sqrt(rowSums((xy - pxy)^2)) * k > 1e-6
    moved[is.na(moved)] <- FALSE
    if ("on_land" %in% names(rr)) moved <- moved & !rr$on_land %in% TRUE
    if (!any(moved[2:(n - 1)])) next

    ## legs: length (km) and speed (m/s)
    d <- sqrt(rowSums(diff(xy)^2)) * k
    v <- d * 1000 / as.numeric(diff(rr$date), units = "secs")
    m <- 2:(n - 1)
    bad <- rep(FALSE, n)
    bad[m] <- moved[m] &
      ((d[m - 1] > dist & d[m] > dist) | (v[m - 1] > 2 * vmax & v[m] > 2 * vmax))
    if (!any(bad)) next

    b <- which(bad)
    ll <- function(z) {
      sf::st_coordinates(sf::st_transform(
        sf::st_sfc(lapply(seq_len(nrow(z)), function(r) sf::st_point(z[r, ])),
                   crs = sf::st_crs(rr)), 4326))
    }
    llr <- ll(xy[b, , drop = FALSE])
    llp <- ll(pxy[b, , drop = FALSE])
    out[[i]] <- data.frame(id = fit$id[i],
                           date = rr$date[b],
                           lon_rerouted = llr[, 1],
                           lat_rerouted = llr[, 2],
                           lon_ssm = llp[, 1],
                           lat_ssm = llp[, 2],
                           leg_prev_km = d[b - 1],
                           leg_next_km = d[b],
                           speed_prev_ms = v[b - 1],
                           speed_next_ms = v[b])

    ## revert to the SSM-predicted locations
    xy[b, ] <- pxy[b, ]
    sf::st_geometry(rr) <- sf::st_sfc(lapply(seq_len(n), function(r) sf::st_point(xy[r, ])),
                                      crs = sf::st_crs(rr))
    if ("on_land" %in% names(rr)) rr$on_land[b] <- TRUE
    s$rerouted <- rr
    fit$ssm[[i]] <- s
  }

  fixed <- do.call(rbind, out)
  if (is.null(fixed)) {
    fixed <- data.frame(id = character(0), date = as.POSIXct(character(0), tz = "UTC"),
                        lon_rerouted = numeric(0), lat_rerouted = numeric(0),
                        lon_ssm = numeric(0), lat_ssm = numeric(0),
                        leg_prev_km = numeric(0), leg_next_km = numeric(0),
                        speed_prev_ms = numeric(0), speed_next_ms = numeric(0))
  }
  attr(fit, "rr_fixed") <- fixed
  fit
}


##' @title Report re-routed locations reverted to their SSM estimates
##'
##' @description Writes the locations reverted by [qc_rr_fix()] to
##' `<diag.dir>/<cid>_rerouted_reverted.csv` and reports how many there were.
##' When none were reverted, nothing is written, and the file from an earlier
##' run, if any, is removed.
##'
##' @param fit the fit object returned by [redo_multi_filter()]
##' @param path the diagnostics directory
##' @param cid the campaign id, used in the file name
##'
##' @return the path to the file written, or NULL
##'
##' @importFrom utils write.csv
##'
##' @keywords internal

qc_rr_report <- function(fit, path, cid) {
  rr <- attr(fit, "rr_fixed")
  f <- file.path(path, paste0(cid, "_rerouted_reverted.csv"))
  ## no reverted locations: remove the file from an earlier run, if any
  if (is.null(rr) || nrow(rr) == 0) {
    if (file.exists(f)) unlink(f)
    return(invisible(NULL))
  }
  rr$date <- format(rr$date, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  write.csv(rr, f, row.names = FALSE)
  message(nrow(rr), " implausible re-routed location(s) in ", length(unique(rr$id)),
          " track(s) reverted to their SSM-predicted locations: see ", f)
  invisible(f)
}
