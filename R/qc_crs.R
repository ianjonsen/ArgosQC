##' @title Choose one projection for a campaign
##'
##' @description Chooses one projection for all the tracks of a campaign, with
##' [aniMotum::auto_crs()], when the config `proj` is null. Fitting every track
##' in the same projection keeps the projected locations and the SSM parameter
##' estimates comparable among the tracks of a campaign.
##'
##' @details [aniMotum::auto_crs()] chooses a conformal projection from the
##' extent of all the locations: Mercator, Lambert conformal conic, polar
##' stereographic or oblique stereographic. The extent is the full range of
##' latitudes, so a single erroneous location could change the choice. The
##' locations outside the 0.5% and 99.5% quantiles of latitude are therefore
##' left out of the choice. They are still projected and QC'd.
##'
##' @param lon longitudes of all the locations of the campaign, in degrees
##' @param lat latitudes of all the locations of the campaign, in degrees
##' @param p the lower and upper quantiles of latitude kept for the choice
##'
##' @return a proj4string, with units of km
##'
##' @importFrom stats quantile
##' @importFrom aniMotum auto_crs
##'
##' @keywords internal

qc_crs <- function(lon, lat, p = c(0.005, 0.995)) {

  ok <- is.finite(lon) & is.finite(lat)
  lon <- lon[ok]
  lat <- lat[ok]
  if (length(lat) == 0)
    stop("No valid locations from which to choose a projection.", call. = FALSE)

  q <- quantile(lat, p, names = FALSE)
  keep <- lat >= q[1] & lat <= q[2]

  aniMotum::auto_crs(lon[keep], lat[keep], units = "km")
}


##' @title Write the chosen projection into the config file
##'
##' @description Replaces `"proj": null` in the config file with the projection
##' chosen by [qc_crs()], so later runs of the campaign, near real-time or
##' delayed-mode, use the same projection. Only that one value is changed; the
##' rest of the file is kept as written.
##'
##' @param config path to the JSON config file
##' @param proj the proj4string to write
##'
##' @return TRUE if the config file was changed, otherwise FALSE with a warning
##'
##' @keywords internal

qc_write_proj <- function(config, proj) {

  txt <- readLines(config, warn = FALSE)
  pat <- '("proj"[[:space:]]*:[[:space:]]*)null'
  hit <- grepl(pat, txt)

  if (sum(hit) != 1) {
    warning("Could not find a single \"proj\": null in ", config,
            ". Set \"proj\" there by hand to keep the projection for later runs: ",
            proj, call. = FALSE)
    return(invisible(FALSE))
  }

  txt[hit] <- sub(pat, paste0("\\1\"", proj, "\""), txt[hit])
  writeLines(txt, config)
  invisible(TRUE)
}
