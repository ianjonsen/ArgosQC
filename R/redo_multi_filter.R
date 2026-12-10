##' @title redo failed multi-filter cases
##'
##' @description re-apply SSM filter to diag data for id's that failed to converge. parallelized
##'
##' @param fit aniMotum fit object from first round of filtering
##' @param diag_sf \code{sf}-projected diag to be used
##' @param model model argument ("rw", "crw" or "ou") for \code{aniMotum::fit_ssm}
##' @param ts time.step argument for \code{aniMotum::fit_ssm}
##' @param vmax threshold travel speed (m/s) to apply during track pre-filtering
##' @param ang sdafilter argument
##' @param distlim sdafilter argument
##' @param min.dt min.dt argument for \code{aniMotum::fit_ssm}
##' @param map params to fix
##' @param reroute (logical) should SSM-predicted locations be re-routed off of
##' land (default is TRUE)
##' @param dist the distance (in km) to buffer around predicted locations. This
##' buffer allows a larger portion of coastline to be selected for rerouting any
##' locations that are on land. More coastline polygon data can help rerouting, but
##' too much will make computation very slow.
##' @param barrier add a custom POLYGON/MULTIPOLYGON shapefile to use as a land
##' barrier. Default (NULL) reverts to the `aniMotum` default land barrier.
##' @param verbose turn on/off furrr::future_map progress indicator
##' @param onland on-land intervals (data frame with `id`, `start`, `end`),
##' from haul-out and dive records; SSM-estimated locations within them are not
##' re-routed off land (see `aniMotum::route_path()`)
##' @param ... additional arguments to `aniMotum::route_path`
##'
##' @importFrom dplyr filter %>% bind_rows slice ungroup left_join select mutate
##' @importFrom tidyr nest
##' @importFrom future plan
##' @importFrom furrr future_map furrr_options
##' @importFrom aniMotum fit_ssm ssm_control route_path
##' @importFrom sf st_read
##'
##' @export
##'

redo_multi_filter <-
  function(fit,
           diag_sf,
           model = "crw",
           ts = 3,
           vmax = 2,
           ang = c(15, 25),
           distlim = c(1500, 5000),
           min.dt = 180,
           map = NULL,
           reroute = TRUE,
           dist = 500,
           barrier = NULL,
           onland = NULL,
           verbose = TRUE,
           ...) {

  ## re-routing: locations within on-land intervals (onland) stay on land.
  ##  Re-routed locations moved implausibly far or fast (both legs > 1000 km
  ##  or > 2 * vmax) are reverted to their SSM-predicted locations
  ##  Needs an aniMotum version whose route_path() has the `onland` argument
  rp <- function(f) {
    args <- list(f, what = "predicted", map_scale = 10, dist = dist, barrier = barrier, ...)
    if ("onland" %in% names(formals(aniMotum::route_path))) {
      args$onland <- onland
    } else if (!is.null(onland) && nrow(onland) > 0) {
      warning("The installed aniMotum route_path() has no `onland` argument; ",
              "haul-out locations are re-routed off land. Update aniMotum.",
              call. = FALSE)
    }
    ## implausible re-routed locations back to their SSM estimates (qc_rr_fix())
    qc_rr_fix(do.call(aniMotum::route_path, args), vmax = vmax)
  }

  oc <- which(sapply(fit$ssm, inherits, "try-error"))
  sprintf("%d optimiser crashes", length(oc))
  nc <- which(!fit$converged)
  sprintf("%d failed to converge", length(nc))
  tmp <- aniMotum::grab(fit, what = "p")
  ids <- unique(tmp$id[is.na(tmp$x.se) | is.na(tmp$y.se)])
  NA.se <- which(fit$id %in% ids)

  if(!is.null(barrier) & reroute) barrier <- st_read(barrier, quiet = TRUE)

  if(length(nc) > 0 | length(oc) > 0 | length(NA.se) > 0) {

    d <- sort(unique(c(oc,nc,NA.se)))
    fit.f <- fit %>% ungroup() %>% slice(d)
    fit.s <- fit %>% ungroup() %>% slice(-d)

    ## get data for fit failures
    if("ref" %in% names(diag_sf)) {
      ## SMRU data
      fail_dat <- diag_sf %>%
        filter(ref %in% fit.f$id)

    } else if ("DeploymentID" %in% names(diag_sf)) {
      ## WC ATN data
      fail_dat <- diag_sf %>%
        filter(DeploymentID %in% fit.f$id)

    } else if ("irapID" %in% names(diag_sf)) {
      ## WC IRAP data
      fail_dat <- diag_sf %>%
        filter(irapID %in% fit.f$id)
    }



    ## Refit Stage 1 - refit with a bigger min.dt
    fit_fail <- fail_dat$d_sf %>%
      future_map( ~ try(fit_ssm(
        x = .x,
        model = model,
        time.step = ts,
        min.dt = min.dt,
        vmax = vmax,
        ang = ang,
        distlim = distlim,
        map = map,
        control = ssm_control(verbose = 0)
      ), silent = TRUE),
      .progress = verbose,
      .options = furrr_options(seed = TRUE)
      ) %>%
      do.call(rbind, .)

    ## add successes onto original successful fits
    fit.s <- bind_rows(fit.s, fit_fail[fit_fail$converged, ])

    ## Refit Stage 2 - attempt to fix by truncating with end of ctd data & and use rw model
    if(nrow(fit.s) < nrow(fit)) {
      fit.f <- which(!fit_fail$converged)
      if(length(fit.f) > 0){
        fail_dat <- fail_dat %>%
          slice(fit.f)

        fit_fail <- fail_dat$d_sf %>%
          future_map(~ try(fit_ssm(
            x = .x,
            model = model,
            time.step = ifelse(ts==3, ts * 2, ts),
            min.dt = min.dt * 2,
            vmax = vmax,
            ang = ang,
            distlim = distlim,
            map = map,
            control = ssm_control(verbose = 0)
          ), silent = TRUE),
          .progress = verbose,
          .options = furrr_options(seed = TRUE)
          ) %>%
          do.call(rbind, .)

        fit.s <- bind_rows(fit.s, fit_fail[fit_fail$converged, ])
      }
    }
    sprintf("%d convergence failures remain", sum(!fit_fail$converged))

    if(reroute) {
      fit.s <- rp(fit.s)
    }

    return(fit.s)
  } else {

    if(reroute) {
      fit <- rp(fit)
    }

    return(fit)
  }


}
