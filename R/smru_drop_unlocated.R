##' @title Drop SMRU event records with no count and no location
##'
##' @description Delayed-mode QC only. Drops dive, haul-out and cruise records
##' with a missing `cnt` and a missing `lat` and `lon`, and summary periods with
##' a missing `cnt` and no SSM-estimated location (`ssm_lon` and `ssm_lat`
##' missing; the summary table has no `lat` or `lon`). AODN does not accept a
##' missing `cnt`. Such records are usually from a reactivated or redeployed
##' tag, or misdated (for example, ct152-F781-BAT-19: a 2019 track, with dive,
##' summary and haul-out records from February 2022, in another format, with no
##' `cnt`, `lat` or `lon`). Records with a missing `cnt` and a location are
##' dropped next, by `smru_aodn_required()`. The CTD, diag and gps tables are not changed.
##'
##' @param smru_ssm the SSM-appended SMRU tables, from `smru_append_ssm()`
##' @param path directory for the record of dropped records (`diag.dir`)
##' @param cid campaign ID(s), for the file name
##'
##' @return `smru_ssm`, with the records dropped. The dropped records are
##' counted, by deployment and table, in `<path>/<cid>_unlocated_records.csv`
##' (the file is removed when none are dropped).
##'
##' @keywords internal

smru_drop_unlocated <- function(smru_ssm, path = NULL, cid = NULL) {

  ## table, the date that places each record in time, and the location
  ##  columns that must all be missing, with cnt, for a record to be dropped
  tabs <- list(dive = list(date = "de_date", loc = c("lat", "lon")),
               haulout = list(date = "s_date", loc = c("lat", "lon")),
               cruise = list(date = "s_date", loc = c("lat", "lon")),
               ssummary = list(date = "s_date", loc = c("ssm_lon", "ssm_lat")))

  dropped <- list()
  for (tb in intersect(names(tabs), names(smru_ssm))) {
    x <- smru_ssm[[tb]]
    cols <- c("cnt", tabs[[tb]]$loc)
    if (is.null(x) || nrow(x) == 0 || !all(cols %in% names(x))) next
    drop <- Reduce(`&`, lapply(x[cols], is.na))
    if (!any(drop)) next
    dv <- tabs[[tb]]$date
    d <- data.frame(ref = as.character(x$ref[drop]),
                    table = ifelse(tb == "ssummary", "summary", tb),
                    date = if (dv %in% names(x)) x[[dv]][drop] else NA,
                    stringsAsFactors = FALSE)
    dropped[[tb]] <- d
    smru_ssm[[tb]] <- x[!drop, ]
  }

  f <- if (!is.null(path) && !is.null(cid)) {
    file.path(path, paste0(paste(cid, collapse = "_"), "_unlocated_records.csv"))
  } else NULL

  if (length(dropped) == 0) {
    if (!is.null(f) && file.exists(f)) unlink(f)
    return(smru_ssm)
  }

  dropped <- do.call(rbind, dropped)
  fmt <- function(x) format(x, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  rep <- do.call(rbind, lapply(split(dropped, list(dropped$ref, dropped$table), drop = TRUE),
                               function(d) data.frame(
    ref = d$ref[1],
    table = d$table[1],
    n_dropped = nrow(d),
    first_date = fmt(suppressWarnings(min(d$date, na.rm = TRUE))),
    last_date = fmt(suppressWarnings(max(d$date, na.rm = TRUE))),
    stringsAsFactors = FALSE)))
  rep <- rep[order(rep$ref, rep$table), ]
  rownames(rep) <- NULL

  if (!is.null(f)) write.csv(rep, f, row.names = FALSE)

  message(sum(rep$n_dropped), " record(s) with no cnt and no location dropped (",
          paste0(rep$ref, " ", rep$table, ": ", rep$n_dropped, collapse = "; "), ")",
          if (!is.null(f)) paste0(": see ", f) else "")

  smru_ssm
}
