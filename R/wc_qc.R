##' @title WC tag QC workflow
##'
##' @description Wrapper function that executes the complete workflow from data
##' download to SSM-appended tag data files output as CSV files.
##'
##' @param wd the path to the working directory that contains: 1) the data
##' directory where tag data files are stored (if source = `local`); 2) the
##' metadata directory where all metadata files are stored; and 3) the
##' destination directory for QC output.
##' @param config a hierarchical JSON configuration file containing the following
##' blocks, each with a set of block-specific parameters:
##' * `setup` config block specifies paths to required data, metadata & output
##' directories:
##'   * `program` the national (or other) program of which the data is a part.
##'   Current options are: `atn`, or `irap`.
##'   * `data.dir` the name of the data directory. Must reside within the `wd`.
##'   * `meta.file` the metadata filename. Must reside within the `wd`. Can be NULL,
##'   in which case, the `meta` config block (see below) must be present &
##'   tag-specific metadata are taken from the Wildlife Computers Portal. In
##'   near real-time QC, the first run writes them, with each deployment start
##'   (T0), to `<name>_metadata_provisional.csv` in `wd` (`<name>` is the config
##'   file name without "config_" and ".json"), and later runs read that file:
##'   the Portal metadata are used only for new deployments, and for a weekly
##'   refresh of the Portal fields during the first 8 weeks after T0. T0
##'   (`t0_date`, `t0_latitude`, `t0_longitude`) is recalculated daily until the
##'   tag has transmitted for 7 days after it, then kept (`t0_status` "final").
##'   Hand edits to the file are kept; delete it to rebuild it. The `t0_` and
##'   `prov_` columns never reach the output files.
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
##'   the WC data portal (TRUE) or read from the local `data.dir` (FALSE).
##'   * `collab.id` (optional) the WC data owner ID associated with the data to
##'   be downloaded. Ignored (if provided) when `harvest$download`:FALSE.
##'   * `wc.akey` (optional) the WC access key for API access to the data portal.
##'   Ignored (if provided) when `harvest$download`:FALSE.
##'   * `wc.skey` (optional) the WC secret key for API access to the data portal.
##'   Ignored (if provided) when `harvest$download`:FALSE.
##'   * `dropIDs` the WC UUID(s) for specific tag data set(s) that is/are to be
##'   ignored during the QC process. UUID's are supplied as a .CSV file
##'   `dropIDs.csv` with a single variable named `uuid`. Can be NULL.
##'   * `trimIDs` (optional; delayed-mode QC only) a .CSV file of per-deployment
##'   track truncation dates, with a `ref` column holding the DeploymentID and an
##'   `end_date` and/or `start_date` column (UTC). See `trim_locs()`. Can be NULL
##'   or absent. The QC stops if `trimIDs` is set and `QCmode` is not `dm`.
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
##'   * `pred.int` the prediction interval (h) to use for sub-sampling predicted
##'   locations in near real-time QC. Ignored in delayed-mode QC, where
##'   predicted locations are output at the SSM `time.step`.
##'
##'
##' @importFrom stringr str_split str_length
##' @importFrom jsonlite read_json
##' @importFrom testthat skip_if is_testing
##'
##' @md
##' @export

wc_qc <- function(wd,
                      config) {

  if(!file.exists(wd)) stop("Working directory `wd` does not exist")
  else setwd(wd)

#  skip_if(is_testing(), "Skipping - test in development")

  conf <- read_json(config, simplifyVector = TRUE)

  ## define metadata source - if no metadata file supplied in config file then
  ##  build deployment metadata from WC Data Portal xml dump
  if(is.na(conf$setup$meta.file)) {
    conf$setup$meta.file <- NULL
    meta.source <- "wc"

  } else {
    ## specifies program-specific metadata
    meta.source <- conf$setup$program
  }


  ## check for metadata file, throw error if missing as there's currently no
  ##    alternative for WC data
#  if(is.na(conf$setup$meta.file)) stop("A metadata file must be provided")

  ## Create output dirs if they do not exist
  ##    NOTE: dir names can NOT include spaces or _
  ##    as these will mess up data download &/or file extraction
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
  if(is.na(conf$harvest$wc.akey)) conf$harvest$wc.akey <- NULL
  if(is.na(conf$harvest$wc.skey)) conf$harvest$wc.skey <- NULL
  if(is.na(conf$harvest$tag.list)) conf$harvest$tag.list <- NULL
  if(is.na(conf$harvest$dropIDs)) conf$harvest$dropIDs <- NULL
  if(is.na(conf$model$proj)) conf$model$proj <- NULL
  if(is.na(conf$model$barrier)) conf$model$barrier <- NULL


  if(is.null(conf$harvest$dropIDs)) {
    dropIDs <- c("")
  } else {
    dropIDs <- suppressMessages(readr::read_csv(conf$harvest$dropIDs)$uuid)
  }

  ## per-deployment track truncation (delayed-mode QC only)
  if (is.null(conf$harvest$trimIDs) || all(is.na(conf$harvest$trimIDs))) {
    conf$harvest$trimIDs <- NULL
  } else if (!identical(as.character(conf$model$QCmode), "dm")) {
    stop("'trimIDs' is set in ", config, " but QCmode is \"", conf$model$QCmode, "\". ",
         "Track truncation can only be used in delayed-mode QC (QCmode = \"dm\").",
         call. = FALSE)
  }

  ## the aniMotum SSM used for the QC: "rw", "crw" or "ou"
  qc_check_model(conf$model$model)

  what <- "p"
  if(conf$model$reroute) what <- "r"

  if (all(!is.null(conf$harvest$owner.id),
          !is.null(conf$harvest$wc.akey),
          !is.null(conf$harvest$wc.skey))){
    if(conf$harvest$download)
      message("\nDownloading tag data from Wildlife Computers Data Portal...")
    ## Conditionally download from WC Portal API
    wc.meta <- download_data(
      dest = file.path(wd, conf$setup$data.dir),
      source = "wc",
      unzip = TRUE,
      wc.akey = conf$harvest$wc.akey,
      wc.skey = conf$harvest$wc.skey,
      subset.ids = conf$harvest$tag.list,
      download = conf$harvest$download,
      owner.id = conf$harvest$owner.id
    )
  }

  message("Reading tag data files...")
  ## read SMRU tag file data from .mdb/source files
  wc <- wc_pull_data(path2data = conf$setup$data.dir,
                      subset.ids = conf$harvest$tag.list)


  ## get metadata
  if(!is.null(conf$setup$meta.file)) message("Pulling deployment metadata from file...")
  else if (file.exists(wc_prov_file(wd, wc_prov_name(config)))) {
    message("Reading provisional deployment metadata (",
            basename(wc_prov_file(wd, wc_prov_name(config))), ")...")
  } else message("Building deployment metadata from WC Portal...")
  meta <- get_metadata(source = meta.source,
                       tag_data = wc,
                       tag_mfr = "wc",
                       dropIDs = dropIDs,
                       file = file.path(wd, conf$setup$meta.file),
                       subset.ids = conf$harvest$tag.list,
                       wc.meta = wc.meta,
                       meta.args = conf$meta,
                       prov.dir = if (meta.source == "wc") wd else NULL,
                       prov.name = wc_prov_name(config)
  )
  qc_msg_notes(attr(meta, "notes"))

  ## deployment start (T0) of each deployment: from the metadata file where
  ##  consistent with the data, otherwise calculated from the locations. The QC
  ##  starts at T0 (or a later manual QC start) and records before it are
  ##  removed from every output file (see wc_deployment_start())
  ## all tag locations, before the deployment start is applied (shown in the
  ##  coverage plots)
  locs_all <- wc$Locations

  message("Finding deployment start times...")
  prov <- attr(meta, "prov")
  ds <- wc_deployment_start(wc, meta, from_file = meta.source != "wc",
                            fixed = wc_prov_fixed_starts(prov))
  qc_msg_notes(ds$notes)

  ## near real-time QC without a metadata file: update and write the
  ##  provisional metadata (deployment starts, final after 7 days of
  ##  transmissions; see wc_meta_provisional())
  if (!is.null(prov)) {
    pu <- wc_prov_update(prov, ds, locs_all, dir = wd, name = wc_prov_name(config))
    qc_msg_notes(pu$notes)
  }
  wc <- ds$wc
  meta <- ds$meta

  ## on-land intervals from the haul-out and dive records: SSM-estimated
  ##  locations within them are not re-routed off land (see qc_onland.R)
  ho.gap <- conf$model$ho.gap
  if (is.null(ho.gap) || all(is.na(ho.gap))) ho.gap <- 6
  onland <- wc_onland(wc, ho.gap = as.numeric(ho.gap),
                      taxon = qc_meta_taxon(meta, "DeploymentID", conf$meta),
                      starts = ds$starts)

  ## prepare location data
  message("Preparing location data for QC...")
  locs_sf <- wc_prep_loc(
    wc,
    meta,
    dropIDs = dropIDs,
    crs = conf$model$proj,
    program = conf$setup$program,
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


  ## FIT QC SSM in 2 passes
  ## First pass SSM-filter
  message("Fitting QC SSM - first pass...")
  ## psi is estimated unless fixed by fix.psi in the config model block; the
  ##  KI observation model for Kinéis locations does not use it (see qc_fix_psi())
  fix_psi <- qc_fix_psi(locs_sf$DeploymentID, fix.psi = conf$model$fix.psi)
  if (any(fix_psi)) message("psi fixed for ", sum(fix_psi), " of ", length(fix_psi), " tags")

  fit1 <- multi_filter(locs_sf,
                       vmax = conf$model$vmax,
                       model = conf$model$model,
                       ts = conf$model$time.step,
                       fix.psi = fix_psi) |>
    suppressWarnings()


  ## Second pass SSM-filter - separately by species
  if(conf$model$reroute) message("Fitting QC SSM - second pass & rerouting locations off land...")
  else message("Fitting QC SSM - second pass...")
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
  ) |>
    suppressWarnings()

  if(conf$model$reroute) message("QC'd locations estimated & rerouted...")
  else message("QC'd locations estimated...")

  ## re-routed locations reverted to their SSM estimates (see qc_rr_fix())
  if (isTRUE(as.logical(conf$model$reroute))) {
    qc_rr_report(fit2, path = conf$setup$diag.dir, cid = conf$setup$program)
  }

  ## Mark SSM track segments for removal in data gaps > min.gap hours long
  ##  predicted & rerouted locations are 'marked' with a `keep` column
  ## (TRUE = keep, FALSE = ignore). Executed only if conf$model$cut = TRUE
  if (conf$model$cut) {
    fit2 <- ssm_mark_gaps(fit2, min.gap = conf$model$min.gap)
  }


  ## Append SSM-estimated locations to tag datafiles
  message("Appending QC'd locations to tag data files...")
  wc_ssm <- wc_append_ssm(
    wc = wc,
    fit = fit2,
    what = what,
    meta = meta,
    cut = conf$model$cut,
    dropIDs = dropIDs
  )



  ## Diagnostic plots
  message("Generating QC diagnostic plots...")
  diagnostics(
    fit2,
    fit1,
    what = what,
    cut = conf$model$cut,
    data = locs_all,
    ssm = wc_ssm,
    meta = meta,
    lines = TRUE,
    obs = FALSE,
    mpath = file.path(conf$setup$maps.dir),
    dpath = file.path(conf$setup$diag.dir),
    QCmode = conf$model$QCmode,
    tag_mfr = "wc",
    cid = NULL
  )


  ## write SSM-annotated datafiles to .csv
  message("Writing QC'd data files to .csv...")
  wc_write_csv(
    wc_ssm = wc_ssm,
    fit = fit2,
    what = what,
    meta,
    program = conf$setup$program,
    path = file.path(wd, conf$setup$output.dir),
    dropIDs = dropIDs,
    suffix = paste0("_", conf$model$QCmode),
    pred.int = conf$model$pred.int
  )

  message("QC workflow completed")

  if (conf$setup$return.R) {
    return(list(dropIDs=dropIDs,
                wc=wc,
                meta=meta,
                locations_sf=locs_sf,
                fit1=fit1,
                fit2=fit2,
                wc_ssm=wc_ssm))
  }
}
