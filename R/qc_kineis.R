##' @title Decide, for each tag, whether to fix the aniMotum psi parameter
##'
##' @description `psi` is estimated for all tags unless `fix.psi` is set in the
##' `model` block of the config file, which fixes (`true`) or estimates
##' (`false`) it for all tags in the first-pass SSM fit. Kinéis locations need
##' no special handling here: `aniMotum` fits them with the Kinéis (KI)
##' observation model, which does not use `psi`. `psi` scales Argos error
##' ellipses only, so `aniMotum` drops it for tracks with only KI locations,
##' and estimates it from the Argos ellipses of tracks with both.
##'
##' @param ids tag identifiers, in the order of the tracks to be fitted
##' @param fix.psi optional logical from the config file
##'
##' @return a logical vector aligned with `ids`
##'
##' @keywords internal

qc_fix_psi <- function(ids, fix.psi = NULL) {
  ids <- as.character(ids)
  if (!is.null(fix.psi)) {
    if (!is.logical(fix.psi) || length(fix.psi) != 1 || is.na(fix.psi)) {
      stop("'fix.psi' in the config model block must be true or false", call. = FALSE)
    }
    return(rep(fix.psi, length(ids)))
  }
  rep(FALSE, length(ids))
}
