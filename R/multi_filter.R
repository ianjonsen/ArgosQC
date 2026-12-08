##' @title multi-filter
##'
##' @description apply SSM filter to diag data across multiple processors
##'
##' @param x \code{sf}-projected diag file of locations to be filtered
##' @param vmax for prefilter
##' @param model \code{aniMotum} SSM: "rw", "crw" or "ou"
##' @param ts \code{foieGrsa} time.step
##' @param verbose turn on/off furrr::future_map progress indicator
##' @param fix.psi optional logical vector, one element per track (row of
##' \code{x}): \code{TRUE} fixes the \code{aniMotum} error ellipse scaling
##' parameter \code{psi} at 1 for that track (see \code{qc_fix_psi()}).
##' \code{NULL} (default) estimates \code{psi} for all tracks.
##'
##' @importFrom dplyr %>% filter
##' @importFrom future plan
##' @importFrom furrr future_map future_map2 furrr_options
##' @importFrom aniMotum fit_ssm ssm_control
##'
##' @export
##'

multi_filter <- function(x,
                         vmax = 4,
                         model = "rw",
                         ts = 6,
                         verbose = FALSE,
                         fix.psi = NULL) {

  plan("multisession")
  if (is.null(fix.psi)) fix.psi <- rep(FALSE, nrow(x))
  if (length(fix.psi) != nrow(x)) stop("fix.psi must have one element per track")

  fit <-
    future_map2(x$d_sf, fix.psi, ~ try(fit_ssm(
      x = .x,
      model = model,
      time.step = ts,
      vmax = vmax,
      map = if (isTRUE(.y)) list(psi = factor(NA)) else NULL,
      control = ssm_control(verbose = ifelse(verbose, 1, 0))
    ), silent = TRUE),
    .progress = verbose,
    .options = furrr_options(seed = TRUE)
    ) %>%
    do.call(rbind, .)

  return(fit)
}


##' @title Check the SSM named in the config file
##'
##' @description Stops with a clear message unless `model` is one of the
##' `aniMotum` SSMs used for the location QC: "rw" (random walk), "crw"
##' (correlated random walk) or "ou" (Ornstein-Uhlenbeck velocity). Without this
##' check, an unsupported model makes every `aniMotum::fit_ssm()` call fail
##' inside `try()`, with no message.
##'
##' @param model the config `model` block `model` entry
##'
##' @md
##' @keywords internal

qc_check_model <- function(model) {
  ok <- c("rw", "crw", "ou")
  if (is.null(model) || length(model) != 1 || is.na(model) || !model %in% ok) {
    stop("The config model block 'model' must be one of \"rw\", \"crw\" or \"ou\"; got ",
         if (is.null(model) || length(model) == 0) "nothing" else
           paste0("\"", paste(model, collapse = "\", \""), "\""), ".", call. = FALSE)
  }
  invisible(model)
}
