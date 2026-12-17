##' @title Conform SMRU event records to the fields AODN requires
##'
##' @description Delayed-mode QC only, after `smru_drop_unlocated()`. AODN
##' rejects a file with a missing value in a required field (see the internal
##' `.aodn_required`). Haul-out records with a missing `haulout_number` (for
##' example, 3 haul-outs of ct139-PCA078-16) are dropped. Dive, haul-out and
##' summary records with a missing `cnt` are dropped, also those with a
##' location (those with no location are already dropped by
##' `smru_drop_unlocated()`). For example, every haul-out and summary record of
##' 8 ct6 deployments (ct6-10006-05 to ct6-10021-05) has no `cnt`; their dives
##' have one. The CTD, diag and gps tables are not changed.
##'
##' @param smru_ssm the SSM-appended SMRU tables, from `smru_append_ssm()`
##' @param path directory for the record of changes (`diag.dir`)
##' @param cid campaign ID(s), for the file name
##'
##' @return `smru_ssm`, conformed. The changes are counted, by deployment,
##' table and action, in `<path>/<cid>_aodn_required.csv` (the file is removed
##' when there are none).
##'
##' @keywords internal

smru_aodn_required <- function(smru_ssm, path = NULL, cid = NULL) {

  log <- list()
  add_log <- function(ref, table, action) {
    n <- table(ref)
    data.frame(ref = names(n), table = table, action = action, n = as.integer(n),
               stringsAsFactors = FALSE)
  }

  ## haul-outs with no haulout_number dropped
  if ("haulout" %in% names(smru_ssm)) {
    x <- smru_ssm$haulout
    if (!is.null(x) && nrow(x) > 0 && "haulout_number" %in% names(x)) {
      drop <- is.na(x$haulout_number)
      if (any(drop)) {
        smru_ssm$haulout <- x[!drop, ]
        log[[length(log) + 1]] <- add_log(as.character(x$ref[drop]), "haulout",
                                          "dropped (no haulout_number)")
      }
    }
  }

  ## dive, haul-out and summary records with no cnt dropped
  for (tb in intersect(c("dive", "haulout", "ssummary"), names(smru_ssm))) {
    x <- smru_ssm[[tb]]
    if (is.null(x) || nrow(x) == 0 || !"cnt" %in% names(x)) next
    drop <- is.na(x$cnt)
    if (any(drop)) {
      smru_ssm[[tb]] <- x[!drop, ]
      log[[length(log) + 1]] <- add_log(as.character(x$ref[drop]),
                                        ifelse(tb == "ssummary", "summary", tb),
                                        "dropped (no cnt)")
    }
  }

  f <- if (!is.null(path) && !is.null(cid)) {
    file.path(path, paste0(paste(cid, collapse = "_"), "_aodn_required.csv"))
  } else NULL

  if (length(log) == 0) {
    if (!is.null(f) && file.exists(f)) unlink(f)
    return(smru_ssm)
  }

  log <- do.call(rbind, log)
  log <- log[order(log$ref, log$table, log$action), ]
  rownames(log) <- NULL
  if (!is.null(f)) write.csv(log, f, row.names = FALSE)

  message("Records conformed to the fields AODN requires (",
          paste0(log$ref, " ", log$table, ": ", log$action, " ", log$n, collapse = "; "), ")",
          if (!is.null(f)) paste0(": see ", f) else "")

  smru_ssm
}
