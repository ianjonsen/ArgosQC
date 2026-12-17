##' @title Delayed-mode QC of one IMOS SMRU tag campaign, from config file to AODN upload
##'
##' @description Runs the whole delayed-mode (DM) QC of one IMOS SMRU tag
##' campaign (seals or turtles) and records it:
##' 1) writes, or checks and updates, the campaign config file;
##' 2) suggests track end dates with [smru_suggest_trim()] and opens the review
##'    PDF;
##' 3) asks the operator to accept, edit or reject the suggested end dates;
##' 4) runs [smru_qc()] on every deployment in the campaign .mdb file, except
##'    those in the dropIDs file;
##' 5) saves the full QC output to `local.dir`;
##' 6) zips the AODN output of every QC'd deployment with a WMO ID;
##' 7) records the deployments that are not uploaded in the `registry` file;
##' 8) with `upload = TRUE`, calls [dm_upload()], which opens the map and
##'    coverage plots for review and uploads the zip file to AODN by sftp, after
##'    the operator confirms. With `upload = FALSE`, run [dm_upload()] later.
##'
##' @details
##' Deployments QC'd and uploaded. Every deployment with Argos locations in the
##' campaign .mdb file is QC'd, except those in the dropIDs file. Deployments in
##' the IMOS metadata file keep every field of their metadata file entry
##' (animal measurements, release date, time and position); only ptt, body, WMO
##' ID and tag type are replaced by SMRU data server values where they differ.
##' Deployments not in the metadata file are QC'd with metadata built from
##' external sources (see `build.meta`), which cannot supply sex, age class or
##' animal measurements. All QC'd deployments with a WMO ID are uploaded to
##' AODN, whether their metadata come from the metadata file or were built.
##' Every deployment uploaded needs a release site, which AODN requires. A built
##' deployment with no known site within 50 km takes the campaign's release
##' site where the campaign has exactly one. Otherwise the run stops, before the
##' QC, and the operator adds the release site to the metadata file.
##'
##' Deployments with no WMO ID (SMRU server value, or metadata file value where
##' the server has none) are QC'd but not uploaded: their QC output is kept in
##' `local.dir`, and they are recorded in `registry`. The exceptions are the
##' turtle campaigns tu116, tu117 and tu120 (see `require.wmo`).
##'
##' Deployments with none of sex, age class, length, estimated mass or actual
##' mass are uploaded, and listed for review before the upload. Before upload,
##' the zip file is checked:
##' the run stops, and the zip file is removed, if it holds any deployment that
##' should not be uploaded (a dropIDs deployment, or one with no WMO ID), or if
##' a file has a missing value in a field that AODN requires (see the internal
##' `.aodn_required`: `cnt` in the summary, dive and haul-out files,
##' `haulout_number` in the haul-out file, and the deployment, PTT and date
##' fields of every file).
##'
##' Dive, haul-out, cruise and summary records with a missing `cnt` and no
##' location are dropped by `smru_qc()` (see `smru_drop_unlocated()`), and
##' listed in the log and in `<diag.dir>/<cid>_unlocated_records.csv`.
##' Haul-out records with no `haulout_number`, and dive, haul-out and summary
##' records with no `cnt` (with or without a location), are dropped (see
##' `smru_aodn_required()`), and listed in the log and in
##' `<diag.dir>/<cid>_aodn_required.csv`.
##'
##' Registry. `registry` is one .csv file for all DM QC'd campaigns, with one
##' row for each deployment not uploaded to AODN, and the reason: no WMO ID
##' (QC'd); not in the metadata file and not QC'd; or in the dropIDs file (not
##' QC'd). Each run replaces the
##' campaign's rows, so a deployment leaves the registry when its campaign is
##' run again and it is uploaded.
##'
##' Config file. If `config` exists, it is read and these settings are applied:
##' `"QCmode": "dm"`; `"diag.dir": "qc/diag"`; for seals, sea lions and fur
##' seals, the species `"time.step"` and `"min.gap"` (h): 6 and 168 for southern
##' elephant seals, 6 and 72 for Weddell seals, 2 and 24 for Australian sea
##' lions and fur seals (turtle configs keep their own); the `meta` section
##' derived as below;
##' and any `meta.file`, `dropIDs`, `smru.usr`, `smru.pwd`, `download` and
##' `model.args` supplied. Every change is listed and must be confirmed before
##' the file is rewritten (confirmed automatically with `ask = FALSE`). If
##' `config` does not exist, it is built from the species defaults and the
##' arguments.
##'
##' The `meta` section. `species` and `release_site` are taken, in order of
##' precedence, from the arguments, from the IMOS metadata file (the `Species`
##' and `Location` of the campaign's deployments) and from the existing config
##' file. `common_name` comes from the argument or else from the species
##' lookup table. `state_country` comes from the argument or else from the
##' release site lookup table. With a metadata file, `release_site` lists every
##' site of the campaign, most common first, joined by "; ", and
##' `state_country` lists their states or countries the same way. These
##' entries are a record only: the output metadata take the release site, state
##' or country, and species of each deployment from the metadata file.
##' `species` (the most common) still selects the model settings.
##'
##' Track truncation review (`review = TRUE`). The choices are:
##' 1) accept all suggested end dates ([accept_trim_dates()]);
##' 2) edit `<cid>_trimIDs_draft.csv`, save it, then continue
##'    ([accept_trim_dates()] checks it and copies it to `<cid>_trimIDs.csv`);
##' 3) use an existing `<cid>_trimIDs.csv` unchanged;
##' 4) truncate no tracks;
##' 5) stop.
##'
##' With `review = FALSE`, the `trimIDs` file already set in the config file is
##' used, or no track is truncated if none is set. Use it to repeat a run with
##' the recorded config file and track truncation file.
##'
##' Records. Each run writes:
##' 1) the config file as used;
##' 2) `<cid>_trimIDs.csv` (if any track is truncated);
##' 3) `qc/diag/<cid>_dm_log.txt`, appended on each run, with the ArgosQC and
##'    aniMotum versions (and git commits where available), the review
##'    decision, the deployments not uploaded, the files zipped and the sftp
##'    outcome;
##' 4) the campaign's rows in the `registry` file;
##' 5) `qc/diag/<cid>_dm_run.json`, the run record read by [dm_upload()]: the
##'    zip file and its MD5 checksum, the map and coverage plots, and the
##'    deployments uploaded and not uploaded.
##'
##' The map is `<maps.dir>/map_<cid>.png`, overwritten on each run (near
##' real-time QC maps are dated).
##'
##' @param cid the SMRU campaign id, e.g. `"ct155"`
##' @param wd the working directory for the campaign's DM QC
##' @param config the config file name (relative to `wd`) or path. Default:
##'   `config_<cid>.json`
##' @param meta.file the IMOS metadata .csv file. If `NULL`, the file named in
##'   an existing config file is used. Delayed-mode QC requires a metadata file:
##'   the function stops if there is none. It also stops if the file has no
##'   deployments for `cid`, unless `build.meta = TRUE`. Each deployment's ptt,
##'   body, WMO ID and tag type are checked against the SMRU data server, whose
##'   values are used where they differ; the QC stops if the server cannot be
##'   reached. Set `"server.check": false` in the config setup block to skip the
##'   SMRU server check for one campaign: ptt, body, WMO ID and tag type are then
##'   taken from the metadata file unchecked, and no metadata can be built. If
##'   the campaign then has deployments that are not in the metadata file, the
##'   operator chooses to QC only the deployments in the metadata file (the
##'   others are recorded in `registry` as not QC'd) or to stop
##' @param species the species scientific name. Required only if it cannot be
##'   read from `meta.file` or an existing config file
##' @param common_name the species common name. Default: from the species
##'   lookup table
##' @param release_site the release site. Default: the metadata `Location`, or
##'   the existing config value
##' @param state_country the country or territory of the release site.
##'   Default: from the release site lookup table
##' @param dropIDs a .csv file of deployments to exclude from the QC. Default:
##'   the existing config value, or an existing `<cid>_dropIDs.csv` in `wd`.
##'   Deployments are QC'd whether or not they have a WMO ID
##' @param build.meta logical (default `TRUE`); QC deployments that are in the
##'   tag data but not in the metadata file, with metadata built from the SMRU
##'   data server (ptt,
##'   body, WMO ID, tag type), the Argos locations (release date and position,
##'   after any pre-deployment test transmissions), the .mdb deployments table
##'   `LOCATION` (release site, used if within 50 km of the estimated release
##'   position; otherwise a known site within 10 km of the daily median
##'   position on any of the first 7 days; otherwise the nearest known site
##'   within 50 km, or the config `meta` release site within 50 km) and the config `meta` block (species). The built
##'   metadata are listed for confirmation and recorded in
##'   `qc/diag/<cid>_built_metadata.csv`. Built metadata have no animal
##'   measurements. With `FALSE`, deployments not in the metadata file are not
##'   QC'd, and are recorded in `registry` as not QC'd. The value used is
##'   written to the config setup block
##' @param model.args a named list of `model` settings that replace the
##'   species defaults or the existing config values, e.g. `list(dist = 50)`
##' @param smru.usr,smru.pwd the SMRU data server login. Required for a new
##'   config file
##' @param p2mdbtools the path to the mdbtools binaries, used for a new config
##'   file
##' @param download logical; download the campaign .mdb file from the SMRU
##'   server before the QC, replacing the local copy. `NULL` (default) uses
##'   `"download"` in the config file (`false` for a new config file). The .mdb
##'   file is always downloaded if there is no local copy. It is downloaded once
##'   per run, so the trim review and the QC use the same data
##' @param review logical; review the suggested track end dates interactively
##'   (`TRUE`), or use the `trimIDs` file set in the config file (`FALSE`)
##' @param ask logical (default `TRUE`); ask the operator to confirm config
##'   file changes, built metadata, and QC of only the deployments in the
##'   metadata file when the SMRU server check is off. With `FALSE`, each is
##'   answered "yes" (menu choice 1) without asking, also outside an interactive
##'   session, and the answer is logged. It does not apply to the track end date
##'   review (use `review = FALSE`) or to the upload (see [dm_upload()])
##' @param upload logical; review and upload the zip file with [dm_upload()]
##'   once the QC is done. The upload always needs confirmation in an
##'   interactive session. With `FALSE`, call [dm_upload()] later
##' @param local.dir the directory, relative to `wd`, for the full QC output of
##'   every QC'd deployment. Default: `"qc/dm_all"`
##' @param registry the .csv file of deployments not uploaded to AODN, for all
##'   DM QC'd campaigns (relative to `wd`, or a path). Default:
##'   `"dm_not_uploaded.csv"`
##' @param require.wmo logical; upload only the deployments with a WMO ID
##'   (`TRUE`). The default is `TRUE` for every campaign except tu116, tu117 and
##'   tu120, the turtle campaigns accepted by AODN without WMO IDs. With
##'   `FALSE`, deployments with no WMO ID are uploaded too
##' @param aodn.user the AODN sftp username. If blank, it is asked for at
##'   upload time
##' @param aodn.path the AODN sftp directory for DM QC files
##' @param ... further arguments passed to [smru_suggest_trim()]
##'
##' @return invisibly, a list with the config file path, the `trimIDs` file
##'   path (or `NULL`), the full output directory, the zip file path (`NULL` if
##'   there is nothing to upload), the deployments not uploaded, the registry
##'   file path, whether the upload succeeded, and the value returned by
##'   [smru_qc()]
##'
##' @examples
##' \dontrun{
##' ## first run: review the suggested track end dates interactively
##' imos_smru_dm_qc(cid = "ct155",
##'                 wd = "/Volumes/work/R/imos/imos_sat/seals/past_qc/dm_qc",
##'                 aodn.user = "user@example.org")
##'
##' ## repeat a run with the recorded config and track truncation files
##' imos_smru_dm_qc(cid = "ct155",
##'                 wd = "/Volumes/work/R/imos/imos_sat/seals/past_qc/dm_qc",
##'                 review = FALSE)
##' }
##'
##' @importFrom jsonlite read_json toJSON
##' @importFrom readr read_csv write_csv cols col_character
##' @importFrom stringr str_extract regex
##' @importFrom utils menu packageVersion packageDescription unzip browseURL
##'
##' @md
##' @export

imos_smru_dm_qc <- function(cid,
                            wd,
                            config = NULL,
                            meta.file = NULL,
                            species = NULL,
                            common_name = NULL,
                            release_site = NULL,
                            state_country = NULL,
                            dropIDs = NULL,
                            build.meta = TRUE,
                            model.args = list(),
                            smru.usr = NULL,
                            smru.pwd = NULL,
                            p2mdbtools = "/opt/homebrew/Cellar/mdbtools/1.0.1/bin/",
                            download = NULL,
                            review = TRUE,
                            ask = TRUE,
                            upload = TRUE,
                            local.dir = "qc/dm_all",
                            registry = "dm_not_uploaded.csv",
                            require.wmo = !cid %in% c("tu116", "tu117", "tu120"),
                            aodn.user = "",
                            aodn.path = "/data/IMOS/AATAMS/ANIMAL_TRACKING_SATTAG_QC/dm/",
                            ...) {

  ## ---- checks and set-up ----
  if (!is.character(cid) || length(cid) != 1 || !nzchar(cid)) {
    stop("`cid` must be a single campaign id, e.g. \"ct155\".", call. = FALSE)
  }
  if (!dir.exists(wd)) stop("Working directory `wd` does not exist: ", wd, call. = FALSE)
  wd <- normalizePath(wd)
  if (review && !interactive()) {
    stop("review = TRUE needs an interactive R session. ",
         "Use review = FALSE to repeat a recorded run.", call. = FALSE)
  }
  if (!is.list(model.args) || (length(model.args) > 0 && is.null(names(model.args)))) {
    stop("`model.args` must be a named list, e.g. list(dist = 50).", call. = FALSE)
  }
  for (a in c("build.meta", "require.wmo")) {
    v <- get(a)
    if (!is.logical(v) || length(v) != 1 || is.na(v)) {
      stop("`", a, "` must be TRUE or FALSE.", call. = FALSE)
    }
  }

  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)

  resolve <- function(f) if (grepl("^(/|~)", f)) path.expand(f) else file.path(wd, f)
  if (is.null(config)) config <- paste0("config_", cid, ".json")
  config_path <- resolve(config)

  diag_dir <- "qc/diag"
  dir.create(file.path(wd, diag_dir), showWarnings = FALSE, recursive = TRUE)
  log_file <- file.path(wd, diag_dir, paste0(cid, "_dm_log.txt"))
  ## log file (labelled text) and console (labelled, coloured; see qc_messages.R)
  note <- dm_qc_logger(log_file)

  versions <- c(dm_qc_pkg_info("ArgosQC"), dm_qc_pkg_info("aniMotum"))
  cat("\n", strrep("=", 72), "\n", file = log_file, append = TRUE, sep = "")
  note("imos_smru_dm_qc() started for ", cid, " in ", wd)
  note("Package versions: ", paste(versions, collapse = "; "))

  ## ---- config file ----
  new_config <- !file.exists(config_path)
  if (new_config) {
    conf <- NULL
  } else {
    conf0 <- read_json(config_path, simplifyVector = FALSE)
    conf <- if (is.null(names(conf0))) conf0[[1]] else conf0
    if (!identical(as.character(conf$harvest$cid), cid)) {
      stop(config_path, " is for campaign ", conf$harvest$cid, ", not ", cid, ".", call. = FALSE)
    }
  }

  ## build metadata for deployments missing from the metadata file? Building
  ##  needs the SMRU server check. With the check switched off, the operator is
  ##  asked what to do once the tag data show deployments missing from the
  ##  metadata file (see below), and no metadata are built
  server_check <- !isFALSE(as.logical(conf$setup$server.check))
  ask_unlisted <- build.meta && !server_check
  bm <- build.meta && server_check

  ## metadata file
  mf <- meta.file
  if (is.null(mf) && !is.null(conf$setup$meta.file)) mf <- conf$setup$meta.file
  if (is.null(mf)) {
    stop("Delayed-mode QC requires a deployment metadata file: supply `meta.file`, ",
         "or set \"meta.file\" in ", config_path, ".", call. = FALSE)
  }
  meta_rows <- NULL
  if (!is.null(mf)) {
    mf_path <- resolve(mf)
    if (!file.exists(mf_path)) stop("Metadata file not found: ", mf_path, call. = FALSE)
    md <- suppressWarnings(suppressMessages(
      read_csv(mf_path, col_types = cols(.default = col_character()), progress = FALSE)))
    names(md) <- trimws(names(md))
    if (all(c("SMRU_Ref", "Species", "Location") %in% names(md))) {
      prog <- str_extract(md$SMRU_Ref, regex("[a-z]+[0-9]+[a-z]?", ignore_case = TRUE))
      meta_rows <- md[!is.na(prog) & prog == cid, ]
      if (nrow(meta_rows) == 0 && !bm) {
        stop("No deployments for ", cid, " in ", mf_path, ". To QC a campaign that is not ",
             "in the metadata file, use build.meta = TRUE.", call. = FALSE)
      }
      if (nrow(meta_rows) == 0) {
        note("No deployments for ", cid, " in the metadata file; their metadata will be built ",
             "from the SMRU data server, the .mdb file and the config meta block", type = "built")
      }
    } else {
      stop("The metadata file ", mf_path, " has no SMRU_Ref, Species and Location ",
           "columns; delayed-mode QC requires an IMOS deployment metadata file.",
           call. = FALSE)
    }
  }

  ## species, common name, release site, state or country
  sp <- species
  if (is.null(sp) && !is.null(meta_rows)) sp <- dm_qc_most_common(meta_rows$Species, "Species")
  if (is.null(sp) && !is.null(conf$meta$species)) sp <- conf$meta$species
  if (is.null(sp)) {
    stop("The species is unknown: supply `species` (scientific name).", call. = FALSE)
  }
  spi <- match(imos_norm(sp), imos_norm(.imos_species$species))
  if (is.na(spi) || !.imos_species$species[spi] %in% names(.imos_dm_model)) {
    stop("No DM QC defaults for species \"", sp, "\". Species with defaults: ",
         paste(names(.imos_dm_model), collapse = ", "), ".", call. = FALSE)
  }
  sp <- .imos_species$species[spi]
  cn <- if (is.null(common_name)) .imos_species$common_name[spi] else common_name

  ## release site and state or country. With a metadata file, the output
  ##  metadata take these per deployment from the file (smru_clean_meta_imos()),
  ##  so the config's meta section only records them: every site, most common
  ##  first, joined by "; "
  rs <- release_site
  sc <- state_country
  ## with build.meta, the config meta block holds single values: the fallback
  ##  release site and the species of deployments built from the SMRU server
  if (bm) {
    if (is.null(rs) && !is.null(conf$meta$release_site) &&
        !grepl(";", conf$meta$release_site, fixed = TRUE)) {
      rs <- conf$meta$release_site
    }
    if (is.null(rs) && !is.null(meta_rows) && nrow(meta_rows) > 0) {
      rs <- dm_qc_most_common(meta_rows$Location, "Location")
    }
    if (is.null(sc) && !is.null(conf$meta$state_country) &&
        !grepl(";", conf$meta$state_country, fixed = TRUE) && !is.null(rs) &&
        identical(imos_site(rs), imos_site(conf$meta$release_site))) {
      sc <- conf$meta$state_country
    }
  }
  if (!bm && is.null(rs) && !is.null(meta_rows) && nrow(meta_rows) > 0) {
    loc <- trimws(gsub("[[:space:]]+", " ", meta_rows$Location))
    loc <- loc[!is.na(loc) & loc != ""]
    if (length(loc) > 0) {
      tb <- sort(table(imos_site(loc)), decreasing = TRUE)
      sites <- names(tb)
      rs <- paste(sites, collapse = "; ")
      if (is.null(sc)) {
        scs <- imos_state_country(sites)
        unknown <- sites[is.na(scs)]
        scs[is.na(scs)] <- "Unknown"
        sc <- paste(unique(scs), collapse = "; ")
        if (length(unknown) > 0) {
          note("Release site(s) not in the site lookup table: ", paste(unknown, collapse = ", "),
               ". Their state_country in the output metadata will be \"Unknown\".", type = "review")
        }
      }
      if (length(sites) > 1) {
        note(length(sites), " release sites for ", cid, ": ",
             paste0(sites, " [", tb, "]", collapse = ", "), ".", type = "sites")
      }
      note("Release site, state or country, and species are taken per deployment from the ",
           "metadata file; the config meta section records them only.", type = "sites")
    }
  }
  if (is.null(rs) && !is.null(conf$meta$release_site)) rs <- conf$meta$release_site
  if (is.null(rs)) stop("The release site is unknown: supply `release_site`.", call. = FALSE)
  if (!grepl(";", rs, fixed = TRUE)) rs <- imos_site(rs)

  if (is.null(sc)) {
    sc <- imos_state_country(rs)
    if (is.na(sc)) sc <- NULL
  }
  if (is.null(sc)) {
    stop("No state_country for release site \"", rs, "\": supply `state_country`. ",
         "Known release sites: ", paste(.imos_sites$release_site, collapse = ", "), ".",
         call. = FALSE)
  }

  ## build or update the config
  if (new_config) {
    if (is.null(smru.usr) || is.null(smru.pwd)) {
      stop("A new config file needs `smru.usr` and `smru.pwd` (the SMRU data server login).",
           call. = FALSE)
    }
    new <- list(
      setup = list(program = "imos",
                   data.dir = "qc/mdb",
                   meta.file = mf,
                   maps.dir = "qc/maps",
                   diag.dir = diag_dir,
                   output.dir = "qc/aodn",
                   return.R = TRUE,
                   build.meta = bm),
      harvest = list(download = isTRUE(download),
                     cid = cid,
                     smru.usr = smru.usr,
                     smru.pwd = smru.pwd,
                     timeout = 600,
                     dropIDs = dropIDs,
                     trimIDs = NULL,
                     p2mdbtools = p2mdbtools),
      model = c(.imos_dm_model[[sp]], list(QCmode = "dm")),
      meta = list()
    )
  } else {
    new <- conf
    new$setup$diag.dir <- diag_dir
    new$setup$build.meta <- bm
    if (!is.null(meta.file)) new$setup$meta.file <- meta.file
    if (!is.null(download)) new$harvest$download <- isTRUE(download)
    if (!is.null(dropIDs)) new$harvest$dropIDs <- dropIDs
    if (!is.null(smru.usr)) new$harvest$smru.usr <- smru.usr
    if (!is.null(smru.pwd)) new$harvest$smru.pwd <- smru.pwd
    if (!"trimIDs" %in% names(new$harvest)) {
      pos <- match("dropIDs", names(new$harvest))
      if (is.na(pos)) pos <- length(new$harvest)
      new$harvest <- append(new$harvest, list(trimIDs = NULL), after = pos)
    }
    new$model$QCmode <- "dm"
    ## seals, sea lions and fur seals: the agreed DM QC time.step and min.gap
    ##  for the species replace any in the existing config
    if (sp %in% .imos_dm_pinnipeds) {
      new$model$time.step <- .imos_dm_model[[sp]]$time.step
      new$model$min.gap <- .imos_dm_model[[sp]]$min.gap
    }
  }
  for (n in names(model.args)) new$model[n] <- list(model.args[[n]])
  new$meta <- list(common_name = cn,
                   species = sp,
                   release_site = rs,
                   state_country = sc)

  ## ---- deployments to drop ----
  ## the dropIDs file is the one supplied, or the one named in the config, or
  ##  an existing <cid>_dropIDs.csv in wd that the config does not name.
  ##  Deployments are QC'd whether or not they have a WMO ID
  drop_file <- new$harvest$dropIDs
  if (is.null(drop_file) || all(is.na(drop_file))) {
    drop_file <- if (file.exists(file.path(wd, paste0(cid, "_dropIDs.csv")))) {
      paste0(cid, "_dropIDs.csv")
    } else NULL
  }
  drop_ids <- character(0)
  if (!is.null(drop_file)) {
    dp <- resolve(drop_file)
    if (!file.exists(dp)) stop("dropIDs file not found: ", dp, call. = FALSE)
    dd <- read_csv(dp, col_types = cols(.default = col_character()), progress = FALSE)
    if (!"ref" %in% names(dd)) stop(dp, " must have a 'ref' column.", call. = FALSE)
    drop_ids <- unique(qc_clean_ref(dd$ref[!is.na(dd$ref)]))
    new$harvest$dropIDs <- drop_file
  }
  drop_chg <- character(0)
  write_drops <- function() invisible(NULL)

  if (new_config) {
    if (length(drop_chg) > 0) cat("\n", paste(drop_chg, collapse = "\n"), "\n\n", sep = "")
    write_drops()
    dm_qc_write_config(new, config_path)
    note("Config file written: ", config_path, type = "done")
  } else {
    a <- dm_qc_flatten(conf)
    b <- dm_qc_flatten(new)
    keys <- union(names(a), names(b))
    av <- unname(a[keys]); av[is.na(av)] <- "(absent)"
    bv <- unname(b[keys]); bv[is.na(bv)] <- "(absent)"
    changed <- av != bv
    if (any(changed) || length(drop_chg) > 0) {
      chg <- c(if (any(changed)) paste0("  ", keys[changed], ": ", av[changed], " -> ",
                                       bv[changed]),
               drop_chg)
      cat("\nChanges to ", config_path, " and the dropIDs file:\n",
          paste(chg, collapse = "\n"), "\n\n", sep = "")
      if (ask && !interactive()) {
        stop("The config file needs changes, which must be confirmed in an interactive session ",
             "(or use ask = FALSE).", call. = FALSE)
      }
      ans <- if (ask) {
        menu(c("Write these changes", "Stop"),
             title = "Update the config file and the dropIDs file?")
      } else {
        note("Config file changes confirmed automatically (ask = FALSE)", type = "review")
        1L
      }
      if (ans != 1) {
        note("Stopped by the operator: config file changes declined", type = "stop")
        return(invisible(NULL))
      }
      write_drops()
      dm_qc_write_config(new, config_path)
      note("Config file updated: ", config_path, "\n", paste(chg, collapse = "\n"), type = "done")
    } else {
      note("Config file unchanged: ", config_path)
    }
  }

  ## ---- tag data: download the .mdb file if asked to, or if it is missing ----
  ##  the download goes to a temporary folder first, so a failed download leaves
  ##  any local copy untouched
  mdb <- file.path(wd, new$setup$data.dir, paste0(cid, ".mdb"))
  if (isTRUE(as.logical(new$harvest$download)) || !file.exists(mdb)) {
    note("Downloading ", cid, ".mdb from the SMRU server",
         if (file.exists(mdb)) " (replacing the local copy)" else "")
    dir.create(dirname(mdb), showWarnings = FALSE, recursive = TRUE)
    tmp_dir <- tempfile("mdb_")
    dir.create(tmp_dir)
    on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
    download_data(dest = tmp_dir,
                  source = "smru",
                  cid = cid,
                  user = new$harvest$smru.usr,
                  pwd = new$harvest$smru.pwd,
                  timeout = new$harvest$timeout)
    tmp_mdb <- file.path(tmp_dir, paste0(cid, ".mdb"))
    if (!file.exists(tmp_mdb)) {
      stop("Download failed: ", cid, ".mdb was not received from the SMRU server.", call. = FALSE)
    }
    if (!file.copy(tmp_mdb, mdb, overwrite = TRUE)) stop("Could not write ", mdb, call. = FALSE)
  }
  note("Tag data file: ", mdb, " (modified ", format(file.mtime(mdb), "%Y-%m-%d %H:%M:%S"), ")")

  ## ---- deployment metadata: references, SMRU server values, built metadata ----
  ##  checked here before the track review, so the log records every reference
  ##  match, SMRU server value used and deployment excluded, and a server that
  ##  cannot be reached stops the run early
  if (server_check) {
    note("Checking the deployment metadata against the tag data and the SMRU server")
  } else {
    note("SMRU server check switched off in the config file (server.check = false): ",
         "ptt, body, WMO ID and tag type are taken from the metadata file unchecked",
         type = "review")
  }
  mdb_dir <- file.path(wd, new$setup$data.dir)
  smru_b <- suppressMessages(smru_pull_tables(cids = cid, path2mdb = mdb_dir,
                                              p2mdbtools = new$harvest$p2mdbtools))
  meta_b <- suppressMessages(
    smru_clean_meta_imos(cid = cid, smru = smru_b, dropIDs = drop_ids, file = mf_path,
                         server = server_check, user = new$harvest$smru.usr,
                         pwd = new$harvest$smru.pwd, build.meta = bm,
                         meta.args = new$meta, path2mdb = mdb_dir,
                         p2mdbtools = new$harvest$p2mdbtools))
  ## dropIDs: report each entry, in the SMRU spelling, and any not in the tag data
  if (length(drop_ids) > 0) {
    tag_refs <- qc_tag_refs(smru_b)
    drop_smru <- qc_match_refs(drop_ids, tag_refs)
    note("dropIDs (", drop_file, "): ", paste(drop_smru, collapse = ", "), type = "excluded")
    not_found <- drop_ids[!drop_smru %in% tag_refs]
    if (length(not_found) > 0) {
      note("dropIDs entries not found in the tag data (check the spelling in ", drop_file, "): ",
           paste(not_found, collapse = ", "), type = "review")
    }
    drop_ids <- drop_smru
  }
  nt <- attr(meta_b, "notes")
  for (i in seq_along(nt)) note(nt[[i]], type = names(nt)[i])

  ## deployments with Argos locations in the tag data that will not be QC'd:
  ##  not in the metadata file and no metadata built (build.meta = FALSE, or
  ##  the SMRU server check switched off)
  not_qcd <- setdiff(dm_qc_tag_refs(smru_b, cid), c(meta_b$device_id, drop_ids))
  if (ask_unlisted && length(not_qcd) > 0) {
    cat("\nThe SMRU server check is switched off (server.check = false), so no metadata can be ",
        "built.\n", length(not_qcd), " deployment(s) in the tag data are not in the metadata ",
        "file: ", paste(sort(not_qcd), collapse = ", "), "\n\n", sep = "")
    if (ask && !interactive()) {
      stop("Deployments not in the metadata file, with the SMRU server check switched off: ",
           "choose what to do in an interactive session (or use ask = FALSE).", call. = FALSE)
    }
    ans <- if (!ask) {
      note("QC of only the deployments in the metadata file confirmed automatically ",
           "(ask = FALSE)", type = "review")
      1L
    } else menu(c(paste0("QC only the deployments in the metadata file; record the others in ",
                         "the registry as not QC'd"),
                  "Stop"),
                title = paste0("Deployments not in the metadata file for ", cid, ":"))
    if (ans != 1) {
      note("Stopped by the operator: deployments not in the metadata file, with the SMRU ",
           "server check switched off", type = "stop")
      return(invisible(NULL))
    }
    note("Operator chose to QC only the deployments in the metadata file (SMRU server check ",
         "switched off)", type = "review")
  }
  if (length(not_qcd) > 0) {
    note("Deployment(s) not in the metadata file, not QC'd: ",
         paste(sort(not_qcd), collapse = ", "), type = "excluded")
  }
  note(nrow(meta_b), " deployment(s) of ", cid, " will be QC'd: ",
       paste(sort(meta_b$device_id), collapse = ", "), type = "done")
  if (bm) {
    rv <- attr(meta_b, "built")
    if (!is.null(rv) && nrow(rv) > 0) {
      show <- data.frame(device_id = rv$device_id,
                         start = format(rv$release_date, "%Y-%m-%d"),
                         position = paste0(rv$est_lat, ", ", rv$est_lon),
                         tests = rv$tests_dropped,
                         mdb_LOCATION = rv$mdb_location,
                         LOCATION_km = rv$location_km,
                         nearest = paste0(rv$nearest_site, " (", rv$nearest_km, " km)"),
                         release_site = ifelse(is.na(rv$release_site), "-", rv$release_site),
                         source = rv$site_source,
                         mdb_SPECIES = rv$mdb_species,
                         species = rv$species)
      cat("\nMetadata to be built for ", nrow(rv), " deployment(s) not in the metadata file.\n",
          "Start and position: the first day of Argos locations after any pre-deployment ",
          "test transmissions ('tests' dropped).\n",
          "Release site, in order: the .mdb LOCATION if within 50 km of that position; ",
          "a known site within 10 km of the daily\nmedian position on any of the first 7 days; ",
          "the nearest known site within 50 km; the config meta site within 50 km.\n\n", sep = "")
      print(show, row.names = FALSE, right = FALSE)
      cat("\n")
      cat("These deployments have no sex, age class or animal measurements. They are ",
          "uploaded to AODN with the rest of the campaign.\n", sep = "")
      cat("If a deployment is in the metadata file under a misspelt SMRU_Ref, stop and correct ",
          "the metadata file, so its measurements are kept.\n\n", sep = "")
      if (any(is.na(rv$release_site))) {
        cat("Deployments marked '-' have no known release site within 50 km. Add them to the ",
            "metadata file, or add the site to the site lookup table.\n\n", sep = "")
      }
      rec <- file.path(wd, diag_dir, paste0(cid, "_built_metadata.csv"))
      write_csv(rv, rec, na = "")
      if (ask && !interactive()) {
        stop("Built metadata must be confirmed in an interactive session (or use ask = FALSE). ",
             "Review ", rec, ".", call. = FALSE)
      }
      ans <- if (ask) {
        menu(c("Use this metadata", "Stop"),
             title = paste0("Use the built metadata for ", cid, "?"))
      } else {
        note("Built metadata confirmed automatically (ask = FALSE)", type = "review")
        1L
      }
      if (ans != 1) {
        note("Stopped by the operator: built metadata declined (", rec, ")", type = "stop")
        return(invisible(NULL))
      }
      note("Built metadata accepted for ", nrow(rv), " deployment(s); record: ", rec, type = "built")
    }
  }

  ## ---- track truncation ----
  trim_file <- paste0(cid, "_trimIDs.csv")
  draft_file <- paste0(cid, "_trimIDs_draft.csv")
  set_trimIDs <- function(value) {
    cur <- read_json(config_path, simplifyVector = FALSE)
    cur <- if (is.null(names(cur))) cur[[1]] else cur
    cur$harvest["trimIDs"] <- list(value)
    dm_qc_write_config(cur, config_path)
  }

  if (review) {
    note("Suggesting track end dates")
    trim <- smru_suggest_trim(wd = wd, config = config_path, ...)
    setwd(wd)
    pdf_file <- file.path(wd, diag_dir, paste0("trim_review_", cid, ".pdf"))
    dm_qc_open(pdf_file)

    sug <- trim[!is.na(trim$end_date), c("ref", "end_date", "rule")]
    cat("\n", nrow(trim), " deployments; ", nrow(sug), " with a suggested end date:\n", sep = "")
    if (nrow(sug) > 0) {
      cat(paste0("  ", format(sug$ref), "  ", format(sug$end_date), "  ", sug$rule), sep = "\n")
    }
    cat("Review plots: ", pdf_file, "\n", sep = "")

    has_trim <- file.exists(file.path(wd, trim_file))
    choices <- c(accept = "Accept all suggested end dates",
                 edit = paste0("Edit the end dates in ", draft_file, ", then continue"),
                 zoom = "Zoom in on part of a deployment's time series (trim_zoom())",
                 existing = paste0("Use the existing ", trim_file, " unchanged"),
                 none = "Truncate no tracks",
                 stop = "Stop without running the QC")
    if (!has_trim) choices <- choices[names(choices) != "existing"]

    decision <- NULL
    while (is.null(decision)) {
      ans <- menu(choices, title = paste0("Track end dates for ", cid, ":"))
      pick <- if (ans == 0) "stop" else names(choices)[ans]

      if (pick == "accept") {
        accept_trim_dates(wd = wd, config = config_path, overwrite = TRUE,
                          set_download_false = FALSE)
        decision <- paste0("Accepted all suggested end dates (", nrow(sug), " tracks truncated); ",
                           trim_file, " written")

      } else if (pick == "edit") {
        dm_qc_open(file.path(wd, draft_file))
        cat("Edit ", file.path(wd, draft_file), ": keep, change or delete each end_date,\n",
            "or add one. Save it as a .csv file with dates as YYYY-MM-DD HH:MM:SS.\n", sep = "")
        ans2 <- readline("Press Enter when it is saved, or type 'back' to return to the menu: ")
        if (tolower(trimws(ans2)) == "back") next
        ok <- tryCatch({
          accept_trim_dates(wd = wd, config = config_path, overwrite = TRUE,
                          set_download_false = FALSE)
          TRUE
        }, error = function(e) {
          message("The edited draft could not be used: ", conditionMessage(e))
          FALSE
        })
        if (ok) {
          d <- read_csv(file.path(wd, trim_file), col_types = cols(.default = col_character()),
                        progress = FALSE)
          decision <- paste0("Edited end dates (", sum(!is.na(d$end_date)), " tracks truncated); ",
                             trim_file, " written")
        }

      } else if (pick == "zoom") {
        zrefs <- names(attr(trim, "plot_data"))
        cat(paste0("  ", seq_along(zrefs), ": ", zrefs), sep = "\n")
        zi <- suppressWarnings(as.integer(readline("Deployment number: ")))
        if (is.na(zi) || zi < 1 || zi > length(zrefs)) {
          cat("No deployment chosen.\n")
          next
        }
        za <- readline("From (YYYY-MM-DD or YYYY-MM-DD HH:MM, UTC; Enter for the start of the track): ")
        zb <- readline("To (YYYY-MM-DD or YYYY-MM-DD HH:MM, UTC; Enter for the end of the track): ")
        tryCatch(trim_zoom(trim, zrefs[zi], from = za, to = zb,
                           draft = file.path(wd, draft_file)),
                 error = function(e) message("trim_zoom() failed: ", conditionMessage(e)))
        cat("\nTo change dates, choose the edit option; the draft dates are drawn on the next zoom.\n")
        next

      } else if (pick == "existing") {
        set_trimIDs(trim_file)
        decision <- paste0("Existing ", trim_file, " used unchanged")

      } else if (pick == "none") {
        set_trimIDs(NULL)
        decision <- "No tracks truncated"

      } else {
        note("Stopped by the operator at the track end date review", type = "stop")
        return(invisible(NULL))
      }
    }
    note("Track truncation decision: ", decision, type = "done")

  } else {
    cur <- read_json(config_path, simplifyVector = TRUE)
    if (is.null(cur$harvest$trimIDs) || all(is.na(cur$harvest$trimIDs))) {
      decision <- "No tracks truncated (no trimIDs file set in the config file)"
    } else {
      tf <- resolve(cur$harvest$trimIDs)
      if (!file.exists(tf)) stop("trimIDs file not found: ", tf, call. = FALSE)
      decision <- paste0("Recorded track truncation file used: ", cur$harvest$trimIDs)
    }
    note("Track truncation decision: ", decision, type = "done")
  }

  ## ---- remove dropped deployments from the trimIDs file ----
  cur <- read_json(config_path, simplifyVector = TRUE)
  if (length(drop_ids) > 0 && !is.null(cur$harvest$trimIDs) && !all(is.na(cur$harvest$trimIDs))) {
    tf <- resolve(cur$harvest$trimIDs)
    tr <- read_csv(tf, col_types = cols(.default = col_character()), progress = FALSE)
    gone <- trimws(tr$ref) %in% drop_ids
    if (any(gone)) {
      write_csv(tr[!gone, ], tf, na = "")
      note("Removed dropped deployments from ", tf, ": ", paste(tr$ref[gone], collapse = ", "), type = "excluded")
    }
  }

  ## ---- QC ----
  note("smru_qc() started")
  qc_started <- Sys.time()
  ## the .mdb file was downloaded above if required; the QC uses that copy
  qc <- tryCatch(smru_qc(wd = wd, config = config_path, download = FALSE),
                 error = function(e) {
                   note("smru_qc() FAILED: ", conditionMessage(e), type = "stop")
                   stop(e)
                 })
  setwd(wd)
  note("smru_qc() completed", type = "done")
  ## records with no cnt and no location, dropped by smru_drop_unlocated()
  ##  in smru_qc()
  ev_file <- file.path(wd, diag_dir, paste0(cid, "_unlocated_records.csv"))
  if (file.exists(ev_file) && file.mtime(ev_file) >= qc_started) {
    ev <- read.csv(ev_file, stringsAsFactors = FALSE)
    note(sum(ev$n_dropped), " record(s) with no cnt and no location: ",
         paste0(ev$ref, " ", ev$table, " ", ev$n_dropped, " (", substr(ev$first_date, 1, 10),
                " to ", substr(ev$last_date, 1, 10), ")", collapse = "; "),
         "; record: ", ev_file, type = "excluded")
  }
  ## haul-outs with no haulout_number, dropped by smru_aodn_required() in
  ##  smru_qc()
  rq_file <- file.path(wd, diag_dir, paste0(cid, "_aodn_required.csv"))
  if (file.exists(rq_file) && file.mtime(rq_file) >= qc_started) {
    rq <- read.csv(rq_file, stringsAsFactors = FALSE)
    note("Records conformed to the fields AODN requires: ",
         paste0(rq$ref, " ", rq$table, " ", rq$action, " ", rq$n, collapse = "; "),
         "; record: ", rq_file, type = "review")
  }
  ## the smru_qc() results identify the deployments to upload
  if (!is.list(qc) || is.null(qc$meta)) {
    stop("smru_qc() returned no results: set \"return.R\": true in the config setup block.",
         call. = FALSE)
  }

  ## ---- full QC output, saved locally ----
  ##  smru_qc() wrote every QC'd deployment to output.dir. The full set is
  ##  copied to local.dir, after removing the campaign's files of any earlier
  ##  run (so no table from an earlier run is kept)
  fin <- read_json(config_path, simplifyVector = TRUE)
  out_dir <- file.path(wd, fin$setup$output.dir)
  all_dir <- resolve(local.dir)
  if (identical(normalizePath(all_dir, mustWork = FALSE), normalizePath(out_dir, mustWork = FALSE))) {
    stop("`local.dir` must not be the config output.dir (", fin$setup$output.dir, ").", call. = FALSE)
  }
  dir.create(all_dir, showWarnings = FALSE, recursive = TRUE)
  out_pattern <- paste0("_", cid, "_dm\\.csv$")
  unlink(list.files(all_dir, pattern = out_pattern, full.names = TRUE))
  qc_files <- list.files(out_dir, pattern = out_pattern, full.names = TRUE)
  if (!all(file.copy(qc_files, all_dir, overwrite = TRUE))) {
    stop("Could not copy the QC output files to ", all_dir, call. = FALSE)
  }
  note("Full QC output saved: ", all_dir, "\n", paste0("  ", basename(qc_files), collapse = "\n"),
       type = "done")

  ## ---- deployments to upload: WMO ID and animal metadata ----
  ##  read from the metadata table written for AODN (after its
  ##  standardisation: SMRU server WMO IDs, AODN age classes)
  ##  1) deployments with no WMO ID are not uploaded: their QC output is kept in
  ##     local.dir only;
  ##  2) of the rest, every deployment is uploaded, whether its metadata come
  ##     from the metadata file or were built. Each must have a release site,
  ##     or the run stops. Deployments with none of sex, age class, length,
  ##     estimated mass or actual mass are listed, but uploaded
  built_ids <- intersect(as.character(attr(meta_b, "built")$device_id), qc$meta$device_id)
  meta_out <- list.files(out_dir, pattern = paste0("_metadata_", cid, "_dm\\.csv$"),
                         full.names = TRUE)
  flags <- dm_qc_meta_flags(meta_out)
  if (!require.wmo) {
    if (any(!flags$has_wmo)) {
      note("WMO ID not required for ", cid, " (require.wmo = FALSE): ", sum(!flags$has_wmo),
           " deployment(s) with no WMO ID will be uploaded", type = "review")
    }
    flags$has_wmo <- TRUE
  }
  no_wmo <- sort(flags$device_id[!flags$has_wmo])
  flags <- flags[flags$has_wmo, , drop = FALSE]
  upload_ids <- sort(flags$device_id)
  no_site <- sort(flags$device_id[!flags$has_release_site])
  if (length(no_site) > 0) {
    note("Stopped: no release site for ", paste(no_site, collapse = ", "),
         ". AODN does not accept a missing release site.", type = "stop")
    stop("No release site for ", length(no_site), " deployment(s) of ", cid, " to upload: ",
         paste(no_site, collapse = ", "), ". Add their release site (Location) to the ",
         "metadata file, then run again.", call. = FALSE)
  }
  no_animal <- sort(flags$device_id[!flags$has_animal_metadata])
  if (length(no_wmo) > 0) {
    note(length(no_wmo), " deployment(s) with no WMO ID, saved in ", all_dir,
         " only (not uploaded to AODN): ", paste(no_wmo, collapse = ", "), type = "excluded")
  }
  if (length(upload_ids) > 0) {
    built_up <- intersect(built_ids, upload_ids)
    if (length(built_up) > 0) {
      note(length(built_up), " deployment(s) not in the metadata file (built metadata) ",
           "will be uploaded: ", paste(sort(built_up), collapse = ", "))
    }
    if (length(no_animal) > 0) {
      note(length(no_animal), " of ", length(upload_ids), " deployment(s) to upload have no ",
           "sex, age class, length, estimated mass or actual mass: ",
           paste(no_animal, collapse = ", "), type = "review")
    }
  }
  not_uploaded <- no_wmo

  ## AODN output without the deployments with no WMO ID: the tables are written
  ##  again from the smru_qc() results, with those deployments added to
  ##  dropIDs. Every table writer applies dropIDs, so the remaining rows are
  ##  written exactly as in the full output
  if (length(no_wmo) > 0 && length(upload_ids) > 0) {
    if (is.null(qc$smru_ssm) || is.null(qc$fit2)) {
      stop("The smru_qc() results are needed to write the AODN output: set \"return.R\": true ",
           "in the config setup block.", call. = FALSE)
    }
    unlink(qc_files)
    smru_write_csv(smru_ssm = qc$smru_ssm,
                   fit = qc$fit2,
                   what = if (isTRUE(as.logical(fin$model$reroute))) "r" else "p",
                   meta = qc$meta,
                   program = fin$setup$program,
                   proj = fin$model$proj,
                   path = out_dir,
                   dropIDs = unique(c(qc$dropIDs, drop_ids, no_wmo)),
                   suffix = "_dm")
  }

  ## ---- registry of deployments not uploaded to AODN ----
  registry_path <- resolve(registry)
  dm_qc_registry(file = registry_path,
                 cid = cid,
                 meta = qc$meta,
                 no_wmo = no_wmo,
                 not_qcd = not_qcd,
                 dropped = drop_ids,
                 drop_file = drop_file,
                 local.dir = local.dir)
  n_reg <- length(unique(c(not_uploaded, not_qcd, drop_ids)))
  note("Registry updated: ", registry_path, " (", n_reg, " deployment(s) of ", cid,
       " not uploaded)", type = "done")

  ## ---- zip the AODN output files ----
  zip_file <- file.path(out_dir, paste0(cid, "_dm.zip"))
  ## remove the previous zip file, so no file from an earlier run is kept in it
  if (file.exists(zip_file)) file.remove(zip_file)
  if (length(upload_ids) == 0) {
    zip_file <- NULL
    note(paste0("No deployment of ", cid, " to upload to AODN (none with a WMO ID)"),
         ": no zip file written", type = "review")
  } else {
    push_2_aodn(cids = cid, path = out_dir, nopush = TRUE, suffix = "_dm")
    system(paste0("zip -d ", shQuote(zip_file), " __MACOSX/\\*"),
           ignore.stdout = TRUE, ignore.stderr = TRUE)
    if (!file.exists(zip_file)) stop("Zip file not written: ", zip_file, call. = FALSE)
    zipped <- unzip(zip_file, list = TRUE)$Name
    note("Zip file written: ", zip_file, "\n", paste0("  ", zipped, collapse = "\n"), type = "done")

    ## check that no deployment that should not be uploaded is in the zip file
    blocked <- dm_qc_zip_check(zip_file, c(drop_ids, no_wmo))
    if (length(blocked) > 0) {
      file.remove(zip_file)
      note("Zip file check FAILED: deployment(s) that must not be uploaded are in the zip file: ",
           paste(blocked, collapse = ", "), ". Zip file removed.", type = "stop")
      stop("Zip file check failed for ", cid, ": ", paste(blocked, collapse = ", "),
           call. = FALSE)
    }
    note("Zip file checked: only deployments to upload (", length(upload_ids), ")", type = "done")

    ## AODN rejects a file with a missing value in a required field
    na_req <- dm_qc_na_check(zip_file)
    if (nrow(na_req) > 0) {
      file.remove(zip_file)
      msg <- paste0(na_req$table, " ", na_req$field, " ", na_req$ref, ": ", na_req$n,
                    collapse = "; ")
      note("Zip file check FAILED: missing values in fields required by AODN (table field ",
           "deployment: rows): ", msg, ". Zip file removed. Check the tag data of these ",
           "deployments.", type = "stop")
      stop("Missing values in fields required by AODN in the output of ", cid, ": ", msg,
           call. = FALSE)
    }
    note("Zip file checked: no missing values in fields required by AODN", type = "done")
  }

  ## ---- run record, read by dm_upload() ----
  ##  the zip file (with its MD5 checksum) and the map and coverage plots of
  ##  this run, so dm_upload() can check that the plots reviewed are those of
  ##  the QC in the zip file
  rel <- function(p) {
    pre <- paste0(wd, "/")
    ifelse(startsWith(p, pre), substring(p, nchar(pre) + 1), p)
  }
  run <- list(cid = cid,
              qc_started = format(qc_started, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
              zip = if (is.null(zip_file)) NULL else rel(zip_file),
              zip_md5 = if (is.null(zip_file)) NULL else dm_qc_md5(zip_file),
              map = rel(qc_map_file(resolve(fin$setup$maps.dir), cid = cid, QCmode = "dm")),
              coverage = rel(file.path(resolve(fin$setup$diag.dir),
                                       paste0(c("lat", "lon"), "_coverage_", cid, ".jpg"))),
              upload = sort(upload_ids),
              not_uploaded = sort(unique(c(not_uploaded, drop_ids))),
              no_wmo = no_wmo,
              no_animal_metadata = no_animal,
              registry = registry_path,
              local.dir = all_dir,
              uploaded = NULL)
  dm_qc_write_run(run, dm_qc_run_file(wd, cid))

  ## ---- review and upload to AODN (see dm_upload()) ----
  uploaded <- FALSE
  upload_call <- paste0("dm_upload(cid = \"", cid, "\", wd = \"", wd, "\")")
  if (is.null(zip_file)) {
    note("Nothing to upload")
  } else if (!upload) {
    note("Upload not requested (upload = FALSE). To review the map and coverage plots and ",
         "upload: ", upload_call)
  } else if (!interactive()) {
    note("Upload skipped: the upload must be confirmed in an interactive session. To review ",
         "and upload: ", upload_call, type = "stop")
  } else {
    uploaded <- dm_upload(cid = cid, wd = wd, aodn.user = aodn.user, aodn.path = aodn.path)
  }

  note("imos_smru_dm_qc() completed for ", cid, type = "done")

  invisible(list(config = config_path,
                 trimIDs = if (is.null(fin$harvest$trimIDs) || all(is.na(fin$harvest$trimIDs))) NULL
                           else resolve(fin$harvest$trimIDs),
                 local.dir = all_dir,
                 zip = zip_file,
                 not_uploaded = sort(unique(c(not_uploaded, not_qcd, drop_ids))),
                 registry = registry_path,
                 uploaded = uploaded,
                 qc = qc))
}


## ---- lookup tables (internal) ----

## DM QC model settings by species, as used in the IMOS DM config files
.imos_dm_model <- local({
  seal <- list(model = "rw",
               vmax = 2,
               time.step = 6,
               proj = "+proj=stere +lat_0=-90 +lat_ts=-71 +lon_0=100 +k=1 +ellps=WGS84 +units=km +no_defs",
               reroute = TRUE,
               dist = 20,
               barrier = NULL,
               buffer = 0.5,
               centroids = TRUE,
               cut = FALSE,
               min.gap = 168)
  ## agreed DM QC min.gap (h): southern elephant seals 168, Weddell seals 72,
  ##  Australian sea lions and fur seals 24
  weddell <- seal
  weddell$proj <- "+proj=stere +lat_0=-90 +lat_ts=-71 +lon_0=160 +k=1 +ellps=WGS84 +units=km +no_defs"
  weddell$min.gap <- 72
  ## Australian sea lion and fur seals: shorter time step and gaps for short
  ##  foraging trips. Fur seals: proj = NULL lets smru_qc() choose one
  ##  projection for the campaign from all its locations (see qc_crs()) and
  ##  write it into the config file.
  ##  Australian sea lion: one Lambert conformal conic projection for the
  ##  South Australian coast, so x and y are comparable across deployments
  otariid <- seal
  otariid["proj"] <- list(NULL)
  otariid$time.step <- 2
  otariid$min.gap <- 24
  otariid$dist <- 10
  sea_lion <- otariid
  sea_lion$proj <- "+proj=lcc +lat_1=-33 +lat_2=-37 +lon_0=135 +units=km +ellps=WGS84 +no_defs"
  turtle <- list(model = "rw",
                 vmax = 2,
                 time.step = 3,
                 proj = "+proj=merc +ellps=WGS84 +units=km +no_defs",
                 reroute = TRUE,
                 dist = 100,
                 barrier = NULL,
                 buffer = 0.5,
                 centroids = TRUE,
                 cut = TRUE,
                 min.gap = 72)
  list("Mirounga leonina" = seal,
       "Leptonychotes weddellii" = weddell,
       "Neophoca cinerea" = sea_lion,
       "Arctocephalus forsteri" = otariid,
       "Arctocephalus pusillus" = otariid,
       "Lepidochelys olivacea" = turtle,
       "Natator depressus" = turtle,
       "Chelonia mydas" = turtle)
})

## species whose DM QC time.step and min.gap are always set from .imos_dm_model
.imos_dm_pinnipeds <- c("Mirounga leonina", "Leptonychotes weddellii",
                        "Neophoca cinerea", "Arctocephalus forsteri",
                        "Arctocephalus pusillus")


## ---- helpers (internal) ----

## most frequent non-blank value, with a message if there is more than one
dm_qc_most_common <- function(x, what) {
  x <- trimws(gsub("[[:space:]]+", " ", x))
  x <- x[!is.na(x) & x != ""]
  if (length(x) == 0) return(NULL)
  tb <- sort(table(x), decreasing = TRUE)
  if (length(tb) > 1) {
    message("More than one metadata ", what, " for this campaign (",
            paste0(names(tb), " [", tb, "]", collapse = ", "), "); using \"", names(tb)[1], "\".")
  }
  names(tb)[1]
}

## flatten a config list to "section$key" = JSON value strings, for comparison
dm_qc_flatten <- function(x, prefix = "") {
  out <- character(0)
  for (n in names(x)) {
    key <- if (prefix == "") n else paste0(prefix, "$", n)
    v <- x[[n]]
    if (is.list(v) && !is.null(names(v))) {
      out <- c(out, dm_qc_flatten(v, key))
    } else {
      out[key] <- if (is.null(v)) "null" else
        as.character(toJSON(v, auto_unbox = TRUE, null = "null", na = "null", digits = NA))
    }
  }
  out
}

## write a config list as a JSON array of one object (the form smru_qc() reads),
##  after checking that it reads back
dm_qc_write_config <- function(x, path) {
  txt <- toJSON(list(x), auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null", digits = NA)
  tmp <- tempfile(fileext = ".json")
  on.exit(unlink(tmp), add = TRUE)
  writeLines(txt, tmp)
  chk <- tryCatch(read_json(tmp, simplifyVector = TRUE), error = function(e) NULL)
  if (is.null(chk) || !identical(as.character(chk$model$QCmode), "dm") ||
      !identical(as.character(chk$harvest$cid), as.character(x$harvest$cid))) {
    stop("The config file failed its check before writing; ", path, " is unchanged.", call. = FALSE)
  }
  if (!file.copy(tmp, path, overwrite = TRUE)) stop("Could not write ", path, call. = FALSE)
  invisible(path)
}

## package version, with the git commit (source tree) or remote commit (installed)
dm_qc_pkg_info <- function(pkg) {
  v <- tryCatch(as.character(packageVersion(pkg)), error = function(e) NA_character_)
  if (is.na(v)) return(paste(pkg, "not installed"))
  p <- tryCatch(find.package(pkg), error = function(e) "")
  sha <- NA_character_
  if (nzchar(p) && dir.exists(file.path(p, ".git"))) {
    sha <- tryCatch(suppressWarnings(
      system2("git", c("-C", shQuote(p), "rev-parse", "--short", "HEAD"),
              stdout = TRUE, stderr = FALSE)), error = function(e) character(0))
    sha <- if (length(sha) == 1) sha else NA_character_
    if (!is.na(sha)) {
      dirty <- tryCatch(suppressWarnings(
        system2("git", c("-C", shQuote(p), "status", "--porcelain", "--untracked-files=no"),
                stdout = TRUE, stderr = FALSE)), error = function(e) character(0))
      if (length(dirty) > 0) sha <- paste0(sha, ", with uncommitted changes")
      sha <- paste0("source tree, commit ", sha)
    }
  } else {
    d <- suppressWarnings(packageDescription(pkg))
    if (is.list(d) && !is.null(d$RemoteSha)) sha <- paste0("installed, commit ", substr(d$RemoteSha, 1, 7))
  }
  paste0(pkg, " ", v, if (!is.na(sha)) paste0(" (", sha, ")"))
}

## the campaign's deployments with Argos locations in the tag data (as in
##  smru_meta_dm())
dm_qc_tag_refs <- function(smru, cid) {
  refs <- unique(as.character(smru$diag$ref[!is.na(smru$diag$lat)]))
  refs[smru_cid(refs) %in% cid]
}

## update the registry of deployments not uploaded to AODN: one .csv file for
##  all DM QC'd campaigns. The campaign's rows are replaced, so a repeated run
##  leaves one set of rows per campaign
##  no_wmo: QC'd deployments with no WMO ID, not uploaded
##  not_qcd: deployments not in the metadata file and not QC'd
##  dropped: deployments in the dropIDs file (not QC'd)
dm_qc_registry <- function(file, cid, meta, no_wmo = character(0), not_qcd = character(0),
                           dropped = character(0), drop_file = NULL,
                           local.dir = "qc/dm_all", run_time = Sys.time(),
                           version = tryCatch(as.character(utils::packageVersion("ArgosQC")),
                                              error = function(e) NA_character_)) {
  cols <- c("cid", "ref", "reason", "qc_output", "ptt", "body", "device_wmo_ref",
            "tag_type", "species", "release_site", "release_date", "dm_qc_run",
            "argosqc_version")
  rows <- function(ref, reason, qc_output) {
    n <- length(ref)
    out <- as.data.frame(matrix(NA_character_, nrow = n, ncol = length(cols),
                                dimnames = list(NULL, cols)), stringsAsFactors = FALSE)
    if (n == 0) return(out)
    out$cid <- cid
    out$ref <- ref
    out$reason <- reason
    out$qc_output <- qc_output
    out
  }
  ## a deployment is listed once: dropIDs, then not QC'd, then no WMO ID
  dropped <- unique(as.character(dropped))
  not_qcd <- setdiff(unique(as.character(not_qcd)), dropped)
  no_wmo <- setdiff(unique(as.character(no_wmo)), c(dropped, not_qcd))
  drop_reason <- if (is.null(drop_file)) "dropIDs file; not QC'd" else
    paste0("dropIDs file (", drop_file, "); not QC'd")
  new <- rbind(rows(no_wmo, "no WMO ID; QC'd, not uploaded", local.dir),
               rows(not_qcd, "not in IMOS metadata file; not QC'd", NA_character_),
               rows(dropped, drop_reason, NA_character_))
  ## identifiers and built metadata of the QC'd deployments
  if (length(no_wmo) > 0 && !is.null(meta)) {
    i <- match(new$ref, as.character(meta$device_id))
    for (v in intersect(cols[5:11], names(meta))) {
      x <- meta[[v]][i]
      new[[v]] <- ifelse(is.na(i), NA_character_, as.character(x))
    }
  }
  new$dm_qc_run <- rep(format(run_time, "%Y-%m-%d %H:%M:%S", tz = "UTC"), nrow(new))
  new$argosqc_version <- rep(version, nrow(new))

  old <- if (file.exists(file)) {
    read_csv(file, col_types = cols(.default = col_character()), progress = FALSE)
  } else NULL
  if (!is.null(old)) {
    old <- as.data.frame(old, stringsAsFactors = FALSE)
    for (v in setdiff(cols, names(old))) old[[v]] <- NA_character_
    old <- old[old$cid != cid, cols, drop = FALSE]
  }
  out <- rbind(old, new)
  out <- out[order(out$cid, out$ref), , drop = FALSE]
  dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
  write_csv(out, file, na = "")
  invisible(out)
}

## for each deployment in the AODN metadata table: whether it has a WMO ID
##  (device_wmo_ref), whether it has any of sex, age class, length, estimated
##  mass or actual mass, and whether it has a release site (a value that is
##  neither NA nor blank). Returns a data.frame with device_id, has_wmo,
##  has_animal_metadata and has_release_site; no rows if the table is missing
dm_qc_meta_flags <- function(file) {
  empty <- data.frame(device_id = character(0), has_wmo = logical(0),
                      has_animal_metadata = logical(0), has_release_site = logical(0))
  if (length(file) != 1 || !file.exists(file)) return(empty)
  d <- read_csv(file, col_types = cols(.default = col_character()), progress = FALSE)
  if (!"device_id" %in% names(d) || nrow(d) == 0) return(empty)
  filled <- function(x) !is.na(x) & nzchar(trimws(x))
  vars <- intersect(c("sex", "age_class", "length", "estimated_mass", "actual_mass"), names(d))
  has <- if (length(vars) == 0) rep(FALSE, nrow(d)) else
    apply(as.matrix(d[vars]), 1, function(x) any(filled(x)))
  wmo <- if ("device_wmo_ref" %in% names(d)) filled(d$device_wmo_ref) else rep(FALSE, nrow(d))
  site <- if ("release_site" %in% names(d)) filled(d$release_site) else rep(FALSE, nrow(d))
  data.frame(device_id = d$device_id, has_wmo = as.logical(wmo),
             has_animal_metadata = as.logical(has), has_release_site = as.logical(site))
}

## the deployments in a zip file of QC output .csv files that are in `refs`.
##  Reads the ref or device_id column of every .csv file in the zip file
dm_qc_zip_check <- function(zip_file, refs) {
  refs <- unique(as.character(refs))
  if (length(refs) == 0) return(character(0))
  tmp <- tempfile("zipcheck_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  files <- unzip(zip_file, exdir = tmp)
  files <- files[grepl("\\.csv$", files)]
  found <- unlist(lapply(files, function(f) {
    d <- suppressWarnings(suppressMessages(
      read_csv(f, col_types = cols(.default = col_character()),
               col_select = dplyr::any_of(c("ref", "device_id")), progress = FALSE)))
    unlist(d, use.names = FALSE)
  }))
  sort(intersect(refs, unique(found)))
}

## fields AODN requires (a missing value fails its incoming checks), by AODN
##  table. cnt and haulout_number are known from AODN's constraint errors
##  (ft13, ct139); the deployment, PTT and date fields are filled in every
##  file uploaded to date
.aodn_required <- list(
  summary = c("ref", "ptt", "cnt", "s_date", "e_date"),
  dive = c("ref", "ptt", "cnt", "de_date"),
  haulout = c("ref", "ptt", "s_date", "e_date", "haulout_number", "cnt"),
  ctd = c("ref", "ptt", "end_date"),
  diag = c("ref", "ptt", "d_date"),
  ssmoutputs = c("ref", "date", "lon", "lat"),
  metadata = c("device_id", "ptt")
)

## the rows with a missing value in a field AODN requires (.aodn_required), by
##  table, field and deployment, in the .csv files of a zip file of QC output
dm_qc_na_check <- function(zip_file, required = .aodn_required) {
  out <- data.frame(table = character(0), field = character(0), ref = character(0),
                    n = integer(0))
  tmp <- tempfile("nacheck_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  files <- unzip(zip_file, exdir = tmp)
  files <- files[grepl("\\.csv$", files)]
  for (f in files) {
    tb <- sub("^.*QC_([a-z]+)_.*$", "\\1", basename(f))
    req <- required[[tb]]
    if (is.null(req)) next
    id <- if (tb == "metadata") "device_id" else "ref"
    d <- suppressWarnings(suppressMessages(
      read_csv(f, col_types = cols(.default = col_character()), na = character(),
               col_select = dplyr::any_of(unique(c(id, req))), progress = FALSE)))
    ## a required field absent from the file is missing in every row
    for (v in setdiff(req, names(d))) d[[v]] <- NA_character_
    for (v in req) {
      miss <- is.na(d[[v]]) | d[[v]] %in% c("", "NA")
      if (!any(miss)) next
      ids <- if (id %in% names(d)) d[[id]][miss] else rep(NA_character_, sum(miss))
      n <- table(ids, useNA = "ifany")
      out <- rbind(out, data.frame(table = tb, field = v, ref = names(n), n = as.integer(n)))
    }
  }
  out
}

## open a file with the system's default application
dm_qc_open <- function(f) {
  if (!file.exists(f)) return(invisible(FALSE))
  if (identical(Sys.info()[["sysname"]], "Darwin")) {
    system2("open", shQuote(f), wait = FALSE)
  } else {
    browseURL(f)
  }
  invisible(TRUE)
}
