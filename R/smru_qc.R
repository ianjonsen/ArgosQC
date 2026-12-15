##' @title SMRU SRDL QC workflow
##'
##' @description Wrapper function that executes the complete SMRU QC workflow from data
##' download to SSM-appended tag data files output as CSV files. All settings are
##' specified in a JSON config file, including program - currently, IMOS, ATN or OTN.
##' The program field determines the specific ArgosQC workflow functions called
##' within the wrapper fn.
##'
##' @param wd the path to the working directory that contains: 1) the data directory
##' where tag data files are stored (if `harvest$download` = FALSE) or downloaded to
##' (if `harvest$download` = TRUE); 2) the metadata directory where all metadata
##' files are stored; and 3) the destination directory for QC outputs.
##' @param config a hierarchical JSON configuration file containing the following
##' blocks, each with a set of block-specific parameters:
##' * `setup` config block specifies paths to required data, metadata & output
##' directories:
##'   * `program` the national (or other) program of which the data is a part.
##'   Current options are: `imos`, `atn`, or `otn`.
##'   * `data.dir` the name of the data directory. Must reside within the `wd`.
##'   * `meta.file` the metadata filename. Must reside within the `wd`. Required
##'   for delayed-mode QC (`QCmode = "dm"`). For near real-time QC only, it can be
##'   NULL, in which case the `meta` config block (see below) must be present &
##'   tag-specific metadata are scraped from the SMRU data server. The first
##'   run on a campaign writes them, with each deployment start (T0), to
##'   `<cid>_metadata_provisional.csv` in `wd`, and later runs read that file:
##'   the SMRU server is used only for new deployments, and for a weekly refresh
##'   of ptt, body, WMO ID and tag type during the first 8 weeks after T0. T0 is
##'   recalculated daily until the tag has transmitted for 7 days after it, then
##'   kept (`t0_status` "final"). Hand edits to the file are kept; delete it to
##'   rebuild it from the SMRU server. Its first 19 columns are the AODN metadata
##'   columns; the `t0_` and `prov_` columns never reach the AODN files.
##'   In delayed-mode QC with an IMOS metadata file, each deployment's ptt,
##'   body, WMO ID and tag type are checked against the SMRU data server, whose
##'   values are used where they differ; the QC stops if the server cannot be
##'   reached.
##'   * `build.meta` optional; delayed-mode QC only (default `false`). If `true`,
##'   deployments in the tag data but not in the metadata file are QC'd, with
##'   metadata built from the SMRU data server, the .mdb deployments table, the
##'   Argos locations and the `meta` config block. If `false`, they are excluded.
##'   * `maps.dir` the directory path to write diagnostic maps of QC'd tracks.
##'   * `diag.dir` the directory path to write diagnostic time-series plots of
##'   QC'd lon & lat.
##'   * `output.dir` the directory path to write QC output CSV files. Must reside
##'   within the `wd`.
##'   * `return.R` logical; should the function return a list of QC-generated
##'   objects to the R works pace. This results in a single large object
##'   containing the following elements:
##'     * `cid` the SMRU campaign ID
##'     * `dropIDs` the SMRU Reference ID's droppped from the QC process
##'     * `smru` the SMRU tag data tables extracted from the downloaded .mdb file
##'     * `meta` the working metadata
##'     * `locs_sf` the projected location data to be passed as input to the SSM
##'     * `fit1` the initial SSM output fit object
##'     * `fit2` the final SSM output fit object including re-routed locations if
##'     specified.
##'     * `smru_ssm` the SSM-annotated SMRU tag data tables.
##'   This output object can be useful for troubleshooting undesirable results
##'   during supervised or delayed-mode QC workflows.
##'
##' * `harvest` config block specifies data harvesting parameters:
##'   * `download` a logical indicating whether tag data are to be downloaded from
##'   the SMRU data server or read from the local `data.dir`.
##'   * `cid` SMRU campaign ID.
##'   * `smru.usr` SMRU data server username as a string.
##'   * `smru.pwd` SMRU data server password as a string.
##'   * `timeout` extends the download timeout period a specified number of
##'   seconds for slower internet connections.
##'   * `dropIDs` the SMRU ref ID's that are to be ignored during the QC process.
##'   SMRU ref ID's must be supplied as a .CSV file `dropIDs.csv` with a single
##'   variable named `ref`. Can be NULL.
##'   * `trimIDs` (optional; delayed-mode QC only) a .CSV file of per-deployment
##'   track truncation dates, with a `ref` column and an `end_date` and/or
##'   `start_date` column (UTC). See `trim_locs()`; draft files can be made with
##'   `smru_suggest_trim()`. Can be NULL or absent. The QC stops if `trimIDs` is
##'   set and `QCmode` is not `dm`.
##'   * `p2mdbtools` (optional) provides the path to the mdbtools library if it
##'   is installed in a non-standard location (e.g., on Macs when installed via
##'   Homebrew).
##'
##' * `model` config block specifies model- and data-specific parameters:
##'   * `model` the aniMotum SSM used for the location QC: `rw` (random walk),
##'   `crw` (correlated random walk) or `ou` (Ornstein-Uhlenbeck velocity). Any of
##'   the three can be used with any location data (Argos, Kinéis, GPS).
##'   * `vmax` for SSM fitting; max travel rate (m/s) to identify implausible
##'   locations
##'   * `time.step` the prediction interval (in decimal hours) to be used by the
##'   SSM
##'   * `proj` the proj4string to be used for the location data & for the
##'   SSM-estimated locations. Every track of the campaign is projected with it.
##'   Can be null, in which case one projection for the whole campaign is chosen
##'   on the first run by [aniMotum::auto_crs()], from all the campaign's
##'   locations (see [qc_crs()]). The chosen projection is written into the
##'   config file in place of null, so later runs use the same projection.
##'   * `reroute` a logical; whether QC'd tracks should be re-routed off of land
##'   (default is FALSE). Note, in some circumstances this can substantially
##'   increase processing time. Default land polygon data are sourced from the
##'   `ropensci/rnaturalearthhires` R package. A re-routed location moved
##'   implausibly far or fast (both legs, to the previous and the next
##'   location, longer than 1000 km or faster than 2 x `vmax`) is reverted to
##'   its SSM-predicted location (see [qc_rr_fix()]). Reverted locations are
##'   listed in `<diag.dir>/<cid>_rerouted_reverted.csv`.
##'   * `dist` the distance in km from outside the convex hull of observed
##'   locations from which to select land polygon data for re-routing. Ignored
##'   if `reroute = FALSE`.
##'   * `barrier` the file path (must be within the working directory) for a
##'   shapefile to use for the land barrier. If NULL (default) then the default
##'   `rnaturalearth` coastline polygon data is used.
##'   * `buffer` the distance in km to buffer rerouted locations from the
##'   coastline. Ignored if `reroute = FALSE`.
##'   * `centroids` whether centroids are to be included in the visibility graph
##'   mesh used by the rerouting algorithm. See `?pathroutr::prt_visgraph` for
##'   details. Ignored if `reroute = FALSE`.
##'   * `ho.gap` optional; hours (default 6). Haul-out records less than
##'   `ho.gap` h apart, with no dive record between them, form one on-land
##'   interval. SSM-estimated locations within on-land intervals, and locations
##'   on land at the start or end of a track, are not re-routed off land.
##'   Seals, sea lions and fur seals: every haul-out record is used. Turtles:
##'   only haul-out records within 21 days of the deployment start and within
##'   5 km of the deployment position (a return to the nesting beach). Other
##'   species: none. The species is taken from the config `meta` block, or
##'   from the deployment metadata. Ignored if `reroute = FALSE`.
##'   * `cut` logical; should predicted locations be dropped if they lie within
##'   in a large data gap (default is FALSE).
##'   * `min.gap` the minimum data gap duration (h) to be used for cutting
##'   predicted locations (default is 72 h)
##'   * `QCmode` one of either `nrt` for Near Real-Time QC or `dm` for Delayed
##'   Mode QC.
##'   * `fix.psi` optional; `true` or `false`. Fixes (or estimates) the
##'   `aniMotum` error ellipse scaling parameter `psi` in the first-pass SSM
##'   fit for all tags. If absent, `psi` is estimated from the Argos error
##'   ellipses. Kinéis (KI) locations are fitted with the KI observation
##'   model, which does not use `psi`.
##'   * `inactive.days` optional; near real-time QC only. If no tag has
##'   transmitted (Argos location or GPS fix) for more than this many days, the
##'   QC stops with an error before any output is written (default is 7 days).
##'
##' * `meta` config block specifies species and deployment location information.
##' This config block is only necessary when no metadata file is provided in the
##' `setup` config block.
##'   * `common_name` the species common name (e.g., "southern elephant seal")
##'   * `species` the species scientific name (e.g., "Mirounga leonina")
##'   * `release_site` the location where tags were deployed (e.g., "Iles Kerguelen")
##'   * `state_country` the country/territory name (e.g., "French Overseas Territory")
##' @param download optional logical; overrides `"download"` in the config file.
##'   `NULL` (default) uses the config value
##'
##' @importFrom stringr str_split str_length
##' @importFrom jsonlite read_json
##'
##' @md
##' @export

smru_qc <- function(wd,
                    config,
                    download = NULL) {

  if(!file.exists(wd)) stop("Working directory `wd` does not exist")
  else setwd(wd)

  conf <- read_json(config, simplifyVector = TRUE)

  ## define metadata source
  if(is.na(conf$setup$meta.file)) {
    if (identical(as.character(conf$model$QCmode), "dm")) {
      stop("Delayed-mode QC requires a deployment metadata file: set 'meta.file' in ",
           config, ". Metadata are built from the SMRU server for near real-time QC only.",
           call. = FALSE)
    }
    conf$setup$meta.file <- NULL
    meta.source <- "smru"
  } else {
    meta.source <- conf$setup$program
  }

  ## Create output dirs if they do not exits
  dir.create(file.path(wd, conf$setup$data.dir),
             showWarnings = FALSE,
             recursive = TRUE)
  dir.create(file.path(wd, conf$setup$maps.dir),
             showWarnings = FALSE,
             recursive = TRUE)
  dir.create(file.path(wd, conf$setup$diag.dir),
             showWarnings = FALSE,
             recursive = TRUE)
  dir.create(file.path(wd, conf$setup$output.dir),
             showWarnings = FALSE,
             recursive = TRUE)

  ## Set parameters from JSON NA to R NULL
  if(is.na(conf$harvest$dropIDs)) conf$harvest$dropIDs <- NULL

  if(any(!"p2mdbtools" %in% names(conf$harvest),
     is.na(conf$harvest$p2mdbtools))) {
    conf$harvest$p2mdbtools <- NULL
  }

  if(is.na(conf$model$proj)) conf$model$proj <- NULL
  if(is.na(conf$model$barrier)) conf$model$barrier <- NULL

  if(is.null(conf$harvest$dropIDs)) {
    dropIDs <- c("")
  } else {
    dropIDs <- qc_clean_ref(suppressMessages(readr::read_csv(conf$harvest$dropIDs)$ref))
  }

  ## per-deployment track truncation (delayed-mode QC only)
  if (is.null(conf$harvest$trimIDs) || all(is.na(conf$harvest$trimIDs))) {
    conf$harvest$trimIDs <- NULL
  } else if (!identical(as.character(conf$model$QCmode), "dm")) {
    stop("'trimIDs' is set in ", config, " but QCmode is \"", conf$model$QCmode, "\". ",
         "Track truncation can only be used in delayed-mode QC (QCmode = \"dm\").",
         call. = FALSE)
  }

  ## Define the QC locations - p = predicted; r = rerouted
  ## the aniMotum SSM used for the QC: "rw", "crw" or "ou"
  qc_check_model(conf$model$model)

  what <- "p"
  if(conf$model$reroute) what <- "r"


  ## Conditionally download data from SMRU server
  if (!is.null(download)) conf$harvest$download <- isTRUE(download)
  if(isTRUE(as.logical(conf$harvest$download))) {
    message("\nDownloading tag data from SMRU server...")
    #   system(paste0("rm ", file.path(conf$setup$datadir, "*.mdb")))
    ## download tag data from SMRU server
    download_data(
      dest = file.path(wd, conf$setup$data.dir),
      source = "smru",
      cid = conf$harvest$cid,
      user = conf$harvest$smru.usr,
      pwd = conf$harvest$smru.pwd,
      timeout = conf$harvest$timeout
    )

  }

  message("Reading tag data from .mdb file...")
  ## Read SMRU tag file data from .mdb/source files
  ## Pull tables (diag, gps*, haulout*, ctd, dive*, cruise* & summary) from .mdb files
  ##    * if present
  if (is.null(conf$harvest$cid)) {
    fs <- list.files(conf$setup$data.dir)
    fs <- fs[grep("\\.mdb", fs)]
    cid <- str_split(fs, "\\.", simplify = TRUE)[, 1]
  }

  smru <- smru_pull_tables(cids = conf$harvest$cid,
                          path2mdb = conf$setup$data.dir,
                          p2mdbtools = conf$harvest$p2mdbtools)

  ## dropIDs in the SMRU spelling ("-" and "_" equivalent; see qc_refs.R)
  dropIDs <- qc_match_refs(dropIDs, qc_tag_refs(smru))

  ## near real-time QC: stop if no tag has transmitted for more than
  ##  inactive.days (default 7)
  if (!identical(as.character(conf$model$QCmode), "dm")) {
    inactive.days <- conf$model$inactive.days
    if (is.null(inactive.days) || all(is.na(inactive.days))) inactive.days <- 7
    smru_check_active(smru,
                      cid = conf$harvest$cid,
                      config = config,
                      dropIDs = dropIDs,
                      inactive.days = as.numeric(inactive.days))
  }

  if(!is.null(conf$setup$meta.file)) message("Pulling deployment metadata from file...")
  else if (any(file.exists(prov_file(wd, conf$harvest$cid)))) {
    message("Reading provisional deployment metadata (", paste0(conf$harvest$cid,
            "_metadata_provisional.csv", collapse = ", "), ")...")
  } else message("Building deployment metadata from SMRU Portal...")
  ## Download or load metadata
  meta <- get_metadata(
      source = meta.source,
      tag_data = smru,
      cid = conf$harvest$cid,
      user = conf$harvest$smru.usr,
      pwd = conf$harvest$smru.pwd,
      dropIDs = dropIDs,
      file = conf$setup$meta.file,
      meta.args = conf$meta,
      QCmode = conf$model$QCmode,
      build.meta = isTRUE(as.logical(conf$setup$build.meta)),
      server.check = !isFALSE(as.logical(conf$setup$server.check)),
      path2mdb = conf$setup$data.dir,
      p2mdbtools = conf$harvest$p2mdbtools,
      prov.dir = if (meta.source == "smru") wd else NULL
    ) |>
      suppressMessages()

  ## delayed-mode QC: report SMRU server values used in place of metadata file
  ##  values, metadata built for deployments missing from the metadata file,
  ##  and deployments excluded for lack of metadata
  qc_msg_notes(attr(meta, "notes"))

  ## deployment start (T0) of each deployment: from the metadata file where
  ##  consistent with the data, otherwise calculated from the locations. Records
  ##  before T0 are removed from the tag data, so from the SSM input and every
  ##  output file (see smru_deployment_start())
  ## all tag locations, before the deployment start is applied (shown in the
  ##  coverage plots)
  obs <- smru_clean_diag(smru, dropIDs = dropIDs)

  message("Finding deployment start times...")
  prov <- attr(meta, "prov")
  ds <- smru_deployment_start(smru, meta,
                              from_file = qc_meta_from_file(meta, meta.source),
                              fixed = prov_fixed_starts(prov))
  qc_msg_notes(ds$notes)

  ## near real-time QC without a metadata file: update and write the
  ##  provisional metadata (deployment starts, final after 7 days of
  ##  transmissions; see smru_meta_provisional())
  if (!is.null(prov)) {
    pu <- prov_update(prov, ds, smru, dir = wd)
    qc_msg_notes(pu$notes)
  }
  smru <- ds$smru
  meta <- ds$meta

  message("Preparing location data for QC...")
  ## Prepare location data
  locs_sf <- smru_prep_loc(
    smru,
    meta,
    dropIDs = dropIDs,
    crs = conf$model$proj,
    QCmode = conf$model$QCmode
  )

  ## no projection in the config: keep the one chosen for the campaign from all
  ##  its locations (see qc_crs()) and write it into the config file, so later
  ##  runs use the same projection
  if (is.null(conf$model$proj)) {
    conf$model$proj <- attr(locs_sf, "crs")
    message("No projection set in ", config, ". Using ", conf$model$proj,
            ", chosen from all the campaign's locations by aniMotum::auto_crs().")
    if (qc_write_proj(config, conf$model$proj)) message("Projection written to ", config, ".")
  }

  ## truncate individual tracks (delayed-mode QC only; see trim_locs())
  if (!is.null(conf$harvest$trimIDs)) {
    message("Truncating tracks listed in ", conf$harvest$trimIDs, "...")
    locs_sf <- trim_locs(locs_sf, file = conf$harvest$trimIDs, QCmode = conf$model$QCmode)
  }

  ## on-land intervals from the haul-out and dive records: SSM-estimated
  ##  locations within them are not re-routed off land (see qc_onland.R)
  ho.gap <- conf$model$ho.gap
  if (is.null(ho.gap) || all(is.na(ho.gap))) ho.gap <- 6
  id_col <- intersect(c("device_id", "DeploymentID"), names(meta))[1]
  onland <- smru_onland(smru, ho.gap = as.numeric(ho.gap),
                        taxon = qc_meta_taxon(meta, id_col, conf$meta),
                        starts = ds$starts)

  message("Fitting QC SSM - first pass...")

  ## FIT QC SSM in 2 passes
  ## First pass SSM-filter
  ## psi is estimated unless fixed by fix.psi in the config model block; the
  ##  KI observation model for Kinéis locations does not use it (see qc_fix_psi())
  fix_psi <- qc_fix_psi(locs_sf$ref, fix.psi = conf$model$fix.psi)
  if (any(fix_psi)) message("psi fixed for ", sum(fix_psi), " of ", length(fix_psi), " tags")

  fit1 <- multi_filter(
    locs_sf,
    vmax = conf$model$vmax,
    model = conf$model$model,
    ts = conf$model$time.step,
    fix.psi = fix_psi
  ) |> suppressWarnings()

  if(conf$model$reroute) message("Fitting QC SSM - second pass & rerouting locations off land...")
  else message("Fitting QC SSM - second pass...")

  ## Second pass SSM-filter
  fit2 <- redo_multi_filter(
    fit1,
    locs_sf,
    vmax = conf$model$vmax,
    model = conf$model$model,
    ts = conf$model$time.step,
    ## most common SSM failure point when fitting to Argos locs w error ellipse info
    map = list(psi = factor(NA)),
    reroute = conf$model$reroute,
    dist = conf$model$dist,
    barrier = conf$model$barrier,
    onland = onland,
    buffer = conf$model$buffer,
    centroids = conf$model$centroids
  ) |> suppressWarnings()

  if(conf$model$reroute) message("QC'd locations estimated & rerouted...")
  else message("QC'd locations estimated...")

  ## re-routed locations reverted to their SSM estimates (see qc_rr_fix())
  if (isTRUE(as.logical(conf$model$reroute))) {
    qc_rr_report(fit2, path = conf$setup$diag.dir, cid = paste(conf$harvest$cid, collapse = "_"))
  }

## Mark SSM track segments for removal in data gaps > min.gap hours long
##  predicted & rerouted locations are 'marked' with a `keep` column
## (TRUE = keep, FALSE = ignore). Executed only if conf$model$cut = TRUE
if (conf$model$cut) {
  fit2 <- ssm_mark_gaps(fit2, min.gap = conf$model$min.gap)
}

message("Appending QC'd locations to tag data files...")
## Append SSM locations to SMRU tag data files at observation times
smru_ssm <- smru_append_ssm(
  smru = smru,
  fit = fit2,
  what = what,
  meta = meta,
  cut = conf$model$cut,
  dropIDs = dropIDs
)

## delayed-mode QC: drop dive, haul-out, cruise and summary records with no
##  cnt and no location (not accepted by AODN; usually records of a
##  reactivated tag, or misdated records; see smru_drop_unlocated())
if (identical(as.character(conf$model$QCmode), "dm")) {
  smru_ssm <- smru_drop_unlocated(smru_ssm,
                                  path = conf$setup$diag.dir,
                                  cid = conf$harvest$cid)
  ## haul-outs with no haulout_number dropped (a field AODN requires; see
  ##  smru_aodn_required())
  smru_ssm <- smru_aodn_required(smru_ssm,
                                 path = conf$setup$diag.dir,
                                 cid = conf$harvest$cid)
}


## Generate SSM fit diagnostics & SSM-predicted track map
message("Generating QC diagnostic plots...")
diagnostics(
  fit = fit2,
  fit1 = fit1,
  what = what,
  cut = conf$model$cut,
  data = obs,
  ssm = smru_ssm,
  meta = meta,
  mpath = file.path(conf$setup$maps.dir),
  dpath = file.path(conf$setup$diag.dir),
  QCmode = conf$model$QCmode,
  tag_mfr = "smru",
  cid = conf$harvest$cid
)

## write SSM-appended files to CSV
message("Writing QC'd data files to .csv...")
smru_write_csv(
  smru_ssm = smru_ssm,
  fit = fit2,
  what = what,
  meta = meta,
  program = conf$setup$program,
  proj = conf$model$proj,
  path = file.path(wd, conf$setup$output.dir),
  dropIDs = dropIDs,
  suffix = paste0("_", conf$model$QCmode)
)

message("QC workflow completed")

if (as.logical(conf$setup$return.R)) {
  return(list(config=conf,
              dropIDs=dropIDs,
              smru=smru,
              meta=meta,
              locs_sf=locs_sf,
              fit1=fit1,
              fit2=fit2,
              smru_ssm=smru_ssm))
}

}
