##' @title Conform SMRU event records to the fields AODN requires
##'
##' @description Delayed-mode QC only, after `smru_drop_unlocated()`. AODN
##' rejects a file with a missing value in a required field (see the internal
##' `.aodn_required`). Haul-out records with a missing `haulout_number` (for
##' example, 3 haul-outs of ct139-PCA078-16) are dropped.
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
