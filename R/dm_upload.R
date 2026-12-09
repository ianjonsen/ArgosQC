##' @title Review and upload the delayed-mode QC files of one IMOS SMRU campaign
##'
##' @description After [imos_smru_dm_qc()], opens the QC map and the latitude
##' and longitude coverage plots for review, lists the deployments to be
##' uploaded and those that are not, and uploads the zip file to AODN by sftp
##' after the operator confirms. [imos_smru_dm_qc()] calls this function when
##' `upload = TRUE`; call it directly to review and upload a campaign QC'd
##' with `upload = FALSE`.
##'
##' @details
##' The run record. [imos_smru_dm_qc()] writes `qc/diag/<cid>_dm_run.json`
##' after it has written and checked the zip file. It records the start of the
##' QC, the zip file and its MD5 checksum, the map and coverage plots, the
##' deployments to upload and those not uploaded, and those with no sex, age
##' class or animal measurements. Before anything is opened or
##' uploaded, `dm_upload()` checks that:
##' 1) the zip file is unchanged since the run (same MD5 checksum);
##' 2) the map and both coverage plots exist and were written during the run,
##'    so the plots reviewed are those of the QC in the zip file;
##' 3) the zip file holds no deployment that must not be uploaded.
##' If any check fails, it stops: run [imos_smru_dm_qc()] again.
##'
##' Before the upload question, `dm_upload()` lists the deployments to upload,
##' those among them with no sex, age class, length, estimated mass or actual
##' mass, and the campaign's deployments in `registry` (not uploaded). A
##' campaign whose upload [imos_smru_dm_qc()] blocked, because none of its
##' deployments has any of these, has no zip file: `dm_upload()` says so.
##'
##' The upload needs an interactive session. Its outcome is written to
##' `qc/diag/<cid>_dm_log.txt`, and the upload time to the run record.
##'
##' @param cid the SMRU campaign id, e.g. `"ct155"`
##' @param wd the working directory for the campaign's DM QC (as in
##'   [imos_smru_dm_qc()])
##' @param aodn.user the AODN sftp username. If blank, it is asked for at
##'   upload time
##' @param aodn.path the AODN sftp directory for DM QC files
##' @param open logical; open the map and coverage plots for review (default
##'   `TRUE`)
##'
##' @return invisibly, `TRUE` if the zip file was uploaded, otherwise `FALSE`
##'
##' @examples
##' \dontrun{
##' dm <- "/Volumes/work/R/imos/imos_sat/seals/past_qc/dm_qc"
##' mf <- file.path(dm, "IMOS_metadata.csv")
##' imos_smru_dm_qc(cid = "ct155", wd = dm, meta.file = mf, review = FALSE, upload = FALSE)
##' dm_upload(cid = "ct155", wd = dm)
##' }
##'
##' @importFrom jsonlite read_json
##' @importFrom readr read_csv cols col_character
##' @importFrom utils menu
##'
##' @md
##' @export

dm_upload <- function(cid,
                      wd,
                      aodn.user = "",
                      aodn.path = "/data/IMOS/AATAMS/ANIMAL_TRACKING_SATTAG_QC/dm/",
                      open = TRUE) {

  if (!is.character(cid) || length(cid) != 1 || !nzchar(cid)) {
    stop("`cid` must be a single campaign id, e.g. \"ct155\".", call. = FALSE)
  }
  if (!dir.exists(wd)) stop("Working directory `wd` does not exist: ", wd, call. = FALSE)
  wd <- normalizePath(wd)
  run_file <- dm_qc_run_file(wd, cid)
  if (!file.exists(run_file)) {
    stop("No DM QC run record for ", cid, " (", run_file, "). Run imos_smru_dm_qc() first.",
         call. = FALSE)
  }
  run <- read_json(run_file, simplifyVector = TRUE)
  for (v in c("upload", "not_uploaded", "coverage", "no_animal_metadata")) {
    run[[v]] <- as.character(unlist(run[[v]]))
  }
  note <- dm_qc_logger(file.path(wd, "qc/diag", paste0(cid, "_dm_log.txt")))

  if (is.null(run$zip) || all(is.na(run$zip))) {
    note("dm_upload(): nothing to upload for ", cid,
         if (isTRUE(run$blocked)) paste0(": upload blocked, as no deployment has sex, age ",
                                         "class, length, estimated mass or actual mass")
         else " (no zip file)", type = "review")
    return(invisible(FALSE))
  }

  ## the zip file and plots are those of the recorded run
  problems <- dm_qc_check_run(run, wd)
  if (length(problems) > 0) {
    note("dm_upload() stopped: the files do not match the DM QC run of ", run$qc_started,
         " UTC:\n", paste0("  ", problems, collapse = "\n"), type = "stop")
    stop("The files of ", cid, " do not match its DM QC run:\n",
         paste0("  ", problems, collapse = "\n"), "\nRun imos_smru_dm_qc() again.",
         call. = FALSE)
  }
  zip_file <- file.path(wd, run$zip)
  blocked <- dm_qc_zip_check(zip_file, run$not_uploaded)
  if (length(blocked) > 0) {
    note("dm_upload() stopped: deployment(s) that must not be uploaded are in the zip file: ",
         paste(blocked, collapse = ", "), type = "stop")
    stop("Zip file check failed for ", cid, ": ", paste(blocked, collapse = ", "), call. = FALSE)
  }

  ## review: map and coverage plots, and what is and is not uploaded
  if (open && interactive()) {
    for (f in c(run$map, run$coverage)) dm_qc_open(file.path(wd, f))
  }
  cat("\nDM QC of ", cid, " (QC started ", run$qc_started, " UTC)\n", sep = "")
  cat("Review: ", paste(file.path(wd, c(run$map, run$coverage)), collapse = "\n        "),
      "\n\n", sep = "")
  cat(length(run$upload), " deployment(s) to upload: ", paste(sort(run$upload), collapse = ", "),
      "\n", sep = "")
  if (length(run$no_animal_metadata) > 0) {
    cat(length(run$no_animal_metadata), " of them with no sex, age class, length, estimated mass ",
        "or actual mass: ", paste(run$no_animal_metadata, collapse = ", "), "\n", sep = "")
  }
  reg <- if (!is.null(run$registry) && file.exists(run$registry)) {
    read_csv(run$registry, col_types = cols(.default = col_character()), progress = FALSE)
  } else NULL
  reg <- if (!is.null(reg)) reg[reg$cid == cid, , drop = FALSE] else NULL
  if (!is.null(reg) && nrow(reg) > 0) {
    cat(nrow(reg), " deployment(s) not uploaded (shown in the plots if QC'd):\n", sep = "")
    cat(paste0("  ", format(reg$ref), "  ", reg$reason), sep = "\n")
  } else {
    cat("No deployment of ", cid, " is excluded from the upload.\n", sep = "")
  }
  if (!is.null(run$uploaded)) {
    cat("Note: this zip file was already uploaded on ", run$uploaded, ".\n", sep = "")
  }
  cat("\n")

  ## upload
  if (!interactive()) {
    note("Upload skipped: the upload must be confirmed in an interactive session. ",
         "Run dm_upload(cid = \"", cid, "\", wd = \"", wd, "\") interactively.", type = "stop")
    return(invisible(FALSE))
  }
  ans <- menu(c(paste0("Upload ", basename(zip_file), " to AODN (", aodn.path, ")"),
                "Do not upload"),
              title = paste0("Upload the DM QC files for ", cid, " (", length(run$upload),
                             " deployment(s))?"))
  if (ans != 1) {
    note("Upload declined by the operator", type = "stop")
    return(invisible(FALSE))
  }
  if (!nzchar(aodn.user)) aodn.user <- trimws(readline("AODN sftp username: "))
  if (!nzchar(aodn.user)) {
    note("Upload skipped: no AODN sftp username given", type = "stop")
    return(invisible(FALSE))
  }
  host <- paste0(aodn.user, "@sftp.aodn.org.au")
  batch_file <- tempfile(fileext = ".sftp")
  on.exit(unlink(batch_file), add = TRUE)
  writeLines(c(paste("cd", aodn.path),
               paste("put", shQuote(zip_file)),
               "quit"),
             batch_file)
  ## the SSH key passphrase is supplied by the SSH agent (macOS Keychain)
  response <- system2("sftp", args = c("-v", "-b", batch_file, host),
                      stdout = TRUE, stderr = TRUE)
  cat(response, sep = "\n")
  status <- attr(response, "status")
  if (!is.null(status)) {
    note("AODN sftp upload FAILED (status ", status, ")", type = "stop")
    stop("AODN sftp upload FAILED for ", cid, " (status ", status, ")", call. = FALSE)
  }
  note("Uploaded ", basename(zip_file), " to ", aodn.path, " (", length(run$upload),
       " deployment(s))", type = "done")
  run$uploaded <- format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
  dm_qc_write_run(run, run_file)
  invisible(TRUE)
}


## ---- helpers (internal) ----

## the run record written by imos_smru_dm_qc() and read by dm_upload()
dm_qc_run_file <- function(wd, cid) file.path(wd, "qc/diag", paste0(cid, "_dm_run.json"))

dm_qc_write_run <- function(x, file) {
  dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
  jsonlite::write_json(x, file, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null",
                       digits = NA)
  invisible(file)
}

## MD5 checksum of a file
dm_qc_md5 <- function(f) {
  con <- file(f, open = "rb")
  on.exit(close(con), add = TRUE)
  as.vector(unclass(as.character(openssl::md5(con))))
}

## problems with the files of a run record (character(0) if none): the zip
##  file must be unchanged since the run, and the map and coverage plots must
##  exist and have been written during the run. Paths are relative to wd.
dm_qc_check_run <- function(run, wd) {
  problems <- character(0)
  zf <- file.path(wd, run$zip)
  if (!file.exists(zf)) {
    problems <- c(problems, paste0("zip file not found: ", zf))
  } else if (!identical(dm_qc_md5(zf), run$zip_md5)) {
    problems <- c(problems, paste0("zip file changed since the run: ", zf))
  }
  started <- as.POSIXct(run$qc_started, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
  for (f in c(run$map, run$coverage)) {
    p <- file.path(wd, f)
    if (!file.exists(p)) {
      problems <- c(problems, paste0("plot not found: ", p))
    } else if (!is.na(started) && file.mtime(p) < started - 1) {
      problems <- c(problems, paste0("plot older than the run: ", p))
    }
  }
  problems
}

## log file (labelled text) and console (labelled, coloured; see qc_messages.R)
dm_qc_logger <- function(log_file) {
  function(..., type = "progress") {
    txt <- paste0(format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), "  ", qc_text(type, ...))
    cat(txt, "\n", file = log_file, append = TRUE, sep = "")
    qc_msg(type, ...)
  }
}
