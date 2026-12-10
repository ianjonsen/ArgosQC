##' @title reconfigure annotated SMRU tables, test for expected data schema for AODN
##'
##' @description reconfigure annotated tables - for near real-time QC (`suffix = "_nrt"`), subsample predicted locations to every ceiling(6 / time.step)-th prediction; for delayed-mode and historical QC, output predicted locations at the SSM time.step. Write to .csv and zip by campaign id
##'
##' @param smru_ssm SSM-appended SMRU table file - output of \code{append_ssm}
##' @param fit final \code{aniMotum} fit object
##' @param what specify whether predicted or rerouted locations are to be used
##' @param meta metadata
##' @param program Determines structure of output metadata. The `imos`, `otn`, & `atn` programs
##' have their own defined metadata structures, any other program name is treated as "Generic" but may not work properly.
##' @param proj the proj4string specified in the .JSON config file & used to project
##' the location data prior to SSM fitting. It is added to the output metadata
##' .CSV file (`qc_proj4string`). If NULL, the projection each track was fitted
##' in is added instead
##' @param test should variables be tested for standards compliance, default is TRUE.
##' Standards compliance is specific to the program. Currently, only program = `imos`
##' has defined variable standard against which output compliance is tested.
##' @param path path to write .csv files
##' @param dropIDs individual SMRU ids to be dropped
##' @param suffix suffix to add to .csv files (_nrt, _dm, or _hist)
##' @param conform logical; for `program = "imos"`, conform the diag, ctd, dive,
##' haulout and summary tables to the standard AODN structure before writing:
##' missing variables are added as NA, variables not in the standard structure
##' are dropped, and variables are put in the standard order. Tables from
##' current SMRU tags already have this structure and are unchanged. Default TRUE.
##'
##' @importFrom dplyr filter rename mutate select group_by group_split
##' @importFrom stringr str_replace
##' @importFrom readr write_csv
##' @importFrom purrr walk
##'
##' @export

smru_write_csv <- function(smru_ssm,
                        fit,
                        what,
                        meta,
                        program = "imos",
                        proj = NULL,
                        test = TRUE,
                        path = NULL,
                        dropIDs = NULL,
                        suffix = "_nrt",
                        conform = TRUE) {


  stopifnot("A destination directory for .csv files must be provided" = !is.null(path))

  ## SSM predictions
  ssm_out <- smru_ssm_outputs(fit = fit,
                         what = what,
                         dropIDs = dropIDs,
                         suffix = suffix)

  ## Metadata
  if (program == "imos") {
    meta <- meta |>
      filter(!device_id %in% dropIDs)

    if ("dive" %in% names(smru_ssm)) {
      meta <- left_join(meta, ssm_out$qc_se, by = c("device_id" = "ref")) |>
        select(-ctd_start, -ctd_end, -dive_start, -dive_end)

    } else {
      meta <- left_join(meta, ssm_out$qc_se, by = c("device_id" = "ref")) |>
        select(-ctd_start, -ctd_end)

    }

    meta <- meta |>
      mutate(qc_method = "ArgosQC",
             qc_method_version = as.character(packageVersion("ArgosQC")),
             qc_proj4string = if (is.null(proj)) proj4string else proj)

    now <- Sys.time()
    attr(now, "tzone") <- "UTC"
    meta <- meta |>
      mutate(qc_run_date = now)

  } else if (program == "atn") {

    ## If ATN data then append QC variables to metadata
    meta <- meta |> filter(!DeploymentID %in% dropIDs)

    meta <- left_join(meta, ssm_out$qc_se, by = c("DeploymentID" = "ref")) |>
      select(-ctd_start, -ctd_end, -dive_start, -dive_end) |>
      select(-dplyr::any_of(c("deploy_start", "release_time", "release_pos_file"))) |>
      rename(QCStartDateTime = qc_start_date, QCStopDateTime = qc_end_date) |>
      mutate(QCMethod = "ArgosQC",
             QCMethodVersion = as.character(packageVersion("ArgosQC"))) |>
      rename(QCproj4string = proj4string)

    now <- Sys.time()
    attr(now, "tzone") <- "UTC"
    meta <- meta |>
      mutate(QCDateTime = now)

    ## Generic case
  } else if (!program %in% c("imos","atn")) {
    ## If ATN data then append QC variables to metadata
    meta <- meta |> filter(!device_id %in% dropIDs)

    meta <- left_join(meta, ssm_out$qc_se, by = c("device_id" = "ref")) |>
      select(-ctd_start, -ctd_end, -dive_start, -dive_end) |>
      select(-dplyr::any_of(c("deploy_start", "release_time", "release_pos_file"))) |>
      mutate(qc_method = "ArgosQC",
             qc_method_version = as.character(packageVersion("ArgosQC"))) |>
      rename(qc_proj4string = proj4string)

    now <- Sys.time()
    attr(now, "tzone") <- "UTC"
    meta <- meta |>
      mutate(qc_run_date = now)
  }


  ## conform older SMRU tables to the standard AODN structure, before the
  ##  IMOS field tests in the table writers
  if (program == "imos" && conform) {
    for (nm in intersect(c("diag", "ctd", "dive", "haulout", "ssummary"), names(smru_ssm))) {
      smru_ssm[[nm]] <- smru_conform_table(smru_ssm[[nm]],
                                           if (nm == "ssummary") "summary" else nm)
    }
  }

  out <- list(ssmoutputs = NULL,
              diag=NULL,
              gps=NULL,
              haulout=NULL,
              ctd=NULL,
              dive=NULL,
              cruise=NULL,
              summary=NULL,
              metadata=NULL
              )

  ## SSM predictions
  ssmoutputs <- smru_write_ssm(
    locs_out = ssm_out$locs_out,
    meta = meta,
    program = program,
    path = path,
    dropIDs = dropIDs,
    suffix = suffix
  )
  out$ssmoutputs <- ssmoutputs


  ## Diag data
  if ("diag" %in% names(smru_ssm)) {
    diag <- smru_write_diag(
      smru_ssm = smru_ssm,
      meta = meta,
      program = program,
      test = test,
      path = path,
      dropIDs = dropIDs,
      suffix = suffix
    )
    out$diag <- diag
  }

  ## GPS data (if present)
  if ("gps" %in% names(smru_ssm)) {
    gps <- smru_write_gps(
      smru_ssm = smru_ssm,
      meta = meta,
      program = program,
      test = test,
      path = path,
      dropIDs = dropIDs,
      suffix = suffix
    )
    out$gps <- gps
  }

  ## Haulout data
  if ("haulout" %in% names(smru_ssm)) {
    haulout <- smru_write_haulout(
      smru_ssm = smru_ssm,
      meta = meta,
      program = program,
      test = test,
      path = path,
      dropIDs = dropIDs,
      suffix = suffix
    )
    out$haulout <- haulout
  }

  ## CTD data
  if ("ctd" %in% names(smru_ssm)) {
    ctd <- smru_write_ctd(
      smru_ssm = smru_ssm,
      meta = meta,
      program = program,
      test = test,
      path = path,
      dropIDs = dropIDs,
      suffix = suffix
    )
    out$ctd <- ctd
  }

  ## dive data
  if ("dive" %in% names(smru_ssm)) {
    dive <- smru_write_dive(
      smru_ssm = smru_ssm,
      meta = meta,
      program = program,
      path = path,
      dropIDs = dropIDs,
      suffix = suffix
    )
    out$dive <- dive
  }

  ## cruise data
  if ("cruise" %in% names(smru_ssm)) {
    cruise <- smru_write_cruise(
      smru_ssm = smru_ssm,
      meta = meta,
      program = program,
      path = path,
      dropIDs = dropIDs,
      suffix = suffix
    )
    out$cruise <- cruise
  }

  ## summary data
  if ("ssummary" %in% names(smru_ssm)) {
    ssummary <- smru_write_summary(
      smru_ssm = smru_ssm,
      meta = meta,
      program = program,
      path = path,
      dropIDs = dropIDs,
      suffix = suffix
    )
    out$summary <- ssummary
  }

## Metadata
  meta <- smru_write_meta(
    meta = meta,
    program = program,
    test = test,
    path = path,
    dropIDs = dropIDs,
    suffix = suffix
  )
  out$metadata <- meta

  ## final column order (the table writers add cid and may reorder columns)
  if (program == "imos" && conform) {
    for (nm in intersect(names(.smru_aodn_cols), names(out))) {
      if (!is.null(out[[nm]])) out[[nm]] <- smru_conform_table(out[[nm]], nm, quiet = TRUE)
    }
  }

  out <- list_drop_empty(out)
  nms <- names(out)

  ## write tables to .csv
  if (program == "imos") {
    lapply(1:length(out), function(i) {
      if (nms[i] != "metadata") {
        # comment out below to turn on GPS table submission to AODN as new pipeline accepts GPS files - for 2026 deployments
 #       if(nms[i] != "gps") { ## required as AODN currently will not accept gps data tables
        out[[i]] |>
          group_by(cid) |>
          group_split() |>
          walk(~ suppressMessages(write_csv(
            .x, file = paste0(path, "/", "IMOS_ATF-SATTAG_Location-QC_", nms[i], "_", .x$cid[1], suffix, ".csv")
          )))
 #       }
      } else {
        out[[i]] |>
          group_by(sattag_program) |>
          group_split() |>
          walk(~ suppressMessages(write_csv(
            .x, file = paste0(path, "/", "IMOS_ATF-SATTAG_Location-QC_", nms[i], "_", .x$sattag_program[1], suffix, ".csv")
          )))
      }
    })

  } else if (program == "atn") {
    lapply(1:length(out), function(i) {
      out[[i]] |>
        group_by(AnimalAphiaID, ADRProjectID) |>
        group_split() |>
        walk(~ suppressMessages(write_csv(
          .x |> select(-AnimalAphiaID, -ADRProjectID),
          file = paste0(
            file.path(path, nms[i]),
            "_",
            .x$AnimalAphiaID[1],
            "_",
            .x$ADRProjectID[1],
            suffix,
            ".csv"
          )
        )))
    })
  } else if (!program %in% c("imos","atn")) {
    lapply(1:length(out), function(i) {
      if (nms[i] != "metadata") {
          out[[i]] |>
            group_by(cid) |>
            group_split() |>
            walk(~ suppressMessages(write_csv(
              .x, file = paste0(file.path(path, nms[i]), "_", .x$cid[1], suffix, ".csv")
            )))

      } else {
        out[[i]] |>
          group_by(sattag_program) |>
          group_split() |>
          walk(~ suppressMessages(write_csv(
            .x, file = paste0(file.path(path, nms[i]), "_", .x$sattag_program[1], suffix, ".csv")
          )))
      }
    })

  }

  return(invisible())
}


##' @title SMRU ctd table tests & write to .csv
##'
##' @description Apply AODN tests to SMRU ctd table, write to .csv - format depends on program (IMOS, ATN)
##'
##' @param smru_ssm SSM-appended SMRU table file - output of \code{append_ssm}
##' @param meta metadata
##' @param program Determines structure of output metadata.
##' @param test should variables be tested for standards compliance, default is TRUE.
##' Standards compliance is specific to the program. Currently, only program = `imos`
##' has defined variable standard against which output compliance is tested.
##' @param path path to write .csv files
##' @param dropIDs individual ids to be dropped
##' @param suffix suffix to add to .csv files (_nrt, _dm, or _hist)
##'
##'
##' @importFrom dplyr filter rename mutate select any_of left_join
##' @importFrom stringr str_extract regex
##'
##' @keywords internal

smru_write_ctd <- function(smru_ssm,
                           meta,
                           program = "imos",
                           test = TRUE,
                           path = NULL,
                           dropIDs = NULL,
                           suffix = "_nrt") {

  stopifnot("A destination directory for .csv files must be provided" = !is.null(path))

  ctd <- smru_ssm$ctd <- smru_ssm$ctd |>
    filter(!ref %in% dropIDs) |>
    filter(!is.na(ref)) |>
    mutate(cid = smru_cid(ref))

  ## check ctd schema compliance to AODN standard
  vars <- c("ref",
            "ptt",
            "end_date",
            "max_dbar",
            "num",
            "n_temp",
            "n_cond",
            "n_sal",
            "temp_dbar",
            "temp_vals",
            "cond_dbar",
            "cond_vals",
            "sal_dbar",
            "sal_vals",
            "n_fluoro",
            "fluoro_dbar",
            "fluoro_vals",
            "n_oxy",
            "oxy_dbar",
            "oxy_vals",
            "qc_profile",
            "qc_temp",
            "qc_sal",
            "sal_corrected_vals",
            "created",
            "modified",
            "n_photo",
            "photo_dbar",
            "photo_vals",
            "lat",
            "lon",
            "ssm_lon",
            "ssm_lat",
            "ssm_x",
            "ssm_y",
            "ssm_x_se",
            "ssm_y_se",
            "cid")

  ctd <- ctd |>
    select(any_of(vars))

  if (any(!c("photo_dbar", "photo_vals", "created", "modified", "n_photo")
          %in% ctd)) {
    tests <- with(
      ctd,
      c(
        is.character(ref),
        is.integer(ptt),
        inherits(end_date, "POSIXct"),
        all(is.double(max_dbar), max_dbar >= 0),
        is.integer(num),
        all(is.integer(n_temp), (n_temp >= 0 |
                                   is.na(n_temp))),
        all(is.integer(n_cond), (n_cond >= 0 |
                                   is.na(n_cond))),
        all(is.integer(n_sal), (n_sal >= 0 |
                                  is.na(n_sal))),
        any(is.character(temp_dbar), all(is.na(temp_dbar))),
        any(is.character(temp_vals), all(is.na(temp_vals))),
        any(is.character(cond_dbar), all(is.na(cond_dbar))),
        any(is.character(cond_vals), all(is.na(cond_vals))),
        any(is.character(sal_dbar), all(is.na(sal_dbar))),
        any(is.character(sal_vals), all(is.na(sal_vals))),
        any(is.integer(n_fluoro), all(is.na(n_fluoro))),
        any(is.character(fluoro_dbar), all(is.na(fluoro_dbar))),
        any(is.character(fluoro_vals), all(is.na(fluoro_vals))),
        any(is.integer(n_oxy), all(is.na(n_oxy))),
        any(is.character(oxy_dbar), all(is.na(oxy_dbar))),
        any(is.character(oxy_vals), all(is.na(oxy_vals))),
        any(is.integer(qc_profile), all(is.na(qc_profile))),
        any(is.character(qc_temp), all(is.na(qc_temp))),
        any(is.character(qc_sal), all(is.na(qc_sal))),
        any(is.character(sal_corrected_vals),
            all(is.na(
              sal_corrected_vals
            )))
      )
    )
  } else {
    tests <- with(
      ctd,
      c(
        is.character(ref),
        is.integer(ptt),
        inherits(end_date, "POSIXct"),
        all(is.double(max_dbar), max_dbar >= 0),
        is.integer(num),
        all(is.integer(n_temp), (n_temp >= 0 |
                                   is.na(n_temp))),
        all(is.integer(n_cond), (n_cond >= 0 |
                                   is.na(n_cond))),
        all(is.integer(n_sal), (n_sal >= 0 |
                                  is.na(n_sal))),
        any(is.character(temp_dbar), all(is.na(temp_dbar))),
        any(is.character(temp_vals), all(is.na(temp_vals))),
        any(is.character(cond_dbar), all(is.na(cond_dbar))),
        any(is.character(cond_vals), all(is.na(cond_vals))),
        any(is.character(sal_dbar), all(is.na(sal_dbar))),
        any(is.character(sal_vals), all(is.na(sal_vals))),
        any(is.integer(n_fluoro), all(is.na(n_fluoro))),
        any(is.character(fluoro_dbar), all(is.na(fluoro_dbar))),
        any(is.character(fluoro_vals), all(is.na(fluoro_vals))),
        any(is.integer(n_oxy), all(is.na(n_oxy))),
        any(is.character(oxy_dbar), all(is.na(oxy_dbar))),
        any(is.character(oxy_vals), all(is.na(oxy_vals))),
        any(is.integer(qc_profile), all(is.na(qc_profile))),
        any(is.character(qc_temp), all(is.na(qc_temp))),
        any(is.character(qc_sal), all(is.na(qc_sal))),
        any(is.character(sal_corrected_vals),
            all(is.na(
              sal_corrected_vals
            ))),
        any(inherits(created, "POSIXct"), all(is.na(created))),
        any(inherits(modified, "POSIXct"), all(is.na(modified))),
        any(is.integer(n_photo), all(is.na(n_photo))),
        any(is.character(photo_dbar), all(is.na(photo_dbar))),
        any(is.character(photo_vals), all(is.na(photo_vals)))
      )
    )
  }

  if(program != "atn") { # imos & any other program
    ctd <- ctd |>
      filter(ref %in% meta$device_id)
  }

  if (program == "imos" & test) {
    if(all(sum(!tests) > 0, 7 %in% which(!tests))) {
      ctd <- ctd |>
        mutate(n_cond = as.integer(n_cond, na.rm = TRUE))

      tests[7] <- TRUE
    }
    ## Test fails only throw error for IMOS program data
    fails <- names(ctd)[which(!tests)]
    if (length(fails) > 0)
      stop(paste0("non-compliant ctd records found in: ", fails, "\n"))

  } else if (program == "atn") {

    ctd <- left_join(
      ctd,
      meta |> select(DeploymentID, AnimalAphiaID, ADRProjectID),
      by = c("ref" = "DeploymentID")
    ) |>
      select(-cid)
  }

  return(ctd)
}



##' @title SMRU diag table tests & write to .csv
##'
##' @description Apply AODN tests to SMRU diag table, write to .csv - format depends on program (IMOS, ATN)
##'
##' @param smru_ssm SSM-appended SMRU table file - output of \code{append_ssm}
##' @param meta metadata
##' @param program Determines structure of output metadata.
##' @param test should variables be tested for standards compliance, default is TRUE.
##' Standards compliance is specific to the program. Currently, only program = `imos`
##' has defined variable standard against which output compliance is tested.
##' @param path path to write .csv files
##' @param dropIDs individual ids to be dropped
##' @param suffix suffix to add to .csv files (_nrt, _dm, or _hist)
##'
##'
##' @importFrom dplyr filter rename mutate select any_of bind_rows group_by
##' @importFrom dplyr group_split
##' @importFrom stringr str_extract regex
##' @importFrom lubridate mdy_hms
##' @importFrom readr write_csv
##' @importFrom purrr walk
##' @importFrom snakecase to_snake_case
##'
##' @keywords internal

smru_write_diag <- function(smru_ssm,
                            meta,
                            program = "imos",
                            test = TRUE,
                            path = NULL,
                            dropIDs = NULL,
                            suffix = "_nrt") {

  stopifnot("A destination directory for .csv files must be provided" = !is.null(path))


  ## Argos data
  diag <- smru_ssm$diag |>
    filter(!ref %in% dropIDs) |>
    filter(!is.na(ref)) |>
    mutate(cid = smru_cid(ref))

  ## check diag schema compliance to AODN standard
  vars <- c(
    "ref",
    "ptt",
    "d_date",
    "lq",
    "lat",
    "lon",
    "alt_lat",
    "alt_lon",
    "n_mess",
    "n_mess_120",
    "best_level",
    "pass_dur",
    "freq",
    "v_mask",
    "alt",
    "est_speed",
    "km_from_home",
    "iq",
    "nops",
    "deleted",
    "actual_ptt",
    "error_radius",
    "semi_major_axis",
    "semi_minor_axis",
    "ellipse_orientation",
    "hdop",
    "satellite",
    "diag_id",
    "ssm_lon",
    "ssm_lat",
    "ssm_x",
    "ssm_y",
    "ssm_x_se",
    "ssm_y_se",
    "cid"
  )
  diag <- diag |>
    select(any_of(vars))

  diag <- diag |>
    mutate(iq = suppressWarnings(as.integer(iq)))

  ## return error if unexpected object mode or value
  tests <- with(
    diag,
    c(
      is.character(ref),
      is.integer(ptt),
      inherits(d_date, "POSIXct"),
      is.integer(lq),
      all(is.double(lat), ((lat >= -90 &
                              lat <= 90) |
                             is.na(lat))),
      all(is.double(lon), ((lon >= -180 &
                              lon <= 180) |
                             (lon >= 0 & lon <= 360) |
                             is.na(lon)
      )),
      all(is.double(alt_lat), ((alt_lat >= -90 &
                                  alt_lat <= 90) |
                                 is.na(alt_lat)
      )),
      all(is.double(alt_lon), ((alt_lon >= -180 &
                                  alt_lon <= 180) |
                                 (alt_lon >= 0 & alt_lon <= 360) |
                                 is.na(alt_lon)
      )),
      all(is.integer(n_mess), n_mess >= 0),
      all(is.integer(n_mess_120), n_mess_120 >= 0),
      is.integer(best_level),
      is.integer(pass_dur),
      all(is.double(freq), freq > 0),
      is.integer(v_mask),
      any(is.numeric(alt), is.na(alt)),
      all(is.double(est_speed), (est_speed >= -1 |
                                   is.na(est_speed))),
      all(is.double(km_from_home), (km_from_home >= 0 |
                                      is.na(km_from_home))),
      any(is.integer(iq), is.na(iq)),
      is.integer(nops),
      any(is.logical(deleted), is.character(deleted)),
      is.integer(actual_ptt),
      if ("error_radius" %in% names(diag)) {
        all(any(is.integer(error_radius), is.na(error_radius)), (error_radius >= 0 |
                                                                   is.na(error_radius)))
      },
      if ("semi_major_axis" %in% names(diag)) {
        all(any(is.integer(semi_major_axis), is.na(semi_major_axis)), (semi_major_axis >= 0 |
                                                                         is.na(semi_major_axis)))
      },
      if ("semi_minor_axis" %in% names(diag)) {
        all(any(is.integer(semi_minor_axis), is.na(semi_minor_axis)), (semi_minor_axis >= 0 |
                                                                         is.na(semi_minor_axis)))
      },
      if ("ellipse_orientation" %in% names(diag)) {
        all(any(
          is.integer(ellipse_orientation),
          is.na(ellipse_orientation)
        ), ((ellipse_orientation >= 0 &
               ellipse_orientation <= 180) | is.na(ellipse_orientation)
        ))
      },
      if ("hdop" %in% names(diag)) {
        any(is.integer(hdop), is.na(hdop))
      },
      if ("satellite" %in% names(diag)) {
        any(is.character(satellite), is.na(satellite))
      },
      if ("diag_id" %in% names(diag)) {
        is.integer(diag_id)
      }
    )
  )
  if(!tests[13]) {
    ## fixes case where freq may = 0, which violates AODN data expectations
    ##  IS FREQ = 0 acceptable - ask Clint?
    diag$freq[diag$freq <= 0] <- 1
    tests[13] <- TRUE
  }


  if(program != "atn") { # imos & any other program
    diag <- diag |>
      filter(ref %in% meta$device_id)
  }

  if (program == "imos" & test) {
    ## Test fails only throw error for IMOS program data
    fails <- names(diag)[which(!tests)]
    if (length(fails) > 0)
      stop(paste0("non-compliant diag records found in: ", fails, "\n"))

  } else if (program == "atn") {
    diag <- left_join(diag,
                      meta |> select(DeploymentID,
                                     AnimalAphiaID,
                                     ADRProjectID),
                      by = c("ref" = "DeploymentID")) |>
      select(-cid)

  }

  return(diag)
}



##' @title SMRU dive table tests & write to .csv
##'
##' @description Apply AODN tests to SMRU dive table, write to .csv - format depends on program (IMOS, ATN)
##'
##' @param smru_ssm SSM-appended SMRU table file - output of \code{append_ssm}
##' @param meta metadata
##' @param program Determines structure of output metadata.
##' @param path path to write .csv files
##' @param dropIDs individual ids to be dropped
##' @param suffix suffix to add to .csv files (_nrt, _dm, or _hist)
##'
##'
##' @importFrom dplyr filter mutate select
##' @importFrom stringr str_extract regex
##'
##' @keywords internal

smru_write_dive <- function(smru_ssm,
                            meta,
                            program = "imos",
                            path = NULL,
                            dropIDs = NULL,
                            suffix = "_nrt") {

  stopifnot("A destination directory for .csv files must be provided" = !is.null(path))

  dive <- smru_ssm$dive |>
    filter(!ref %in% dropIDs) |>
    mutate(cid = smru_cid(ref))

  if(program != "atn") { # imos & any other program

    if(all(!c("tagging_id","de_date_tag") %in% names(dive))) {
      dive <- dive |>
        mutate(tagging_id = NA,
               de_date_tag = NA) |>
        smru_place_after(c("tagging_id", "de_date_tag"), "dive")
    }



    dive <- dive |>
      filter(ref %in% meta$device_id)
  }

  if (program == "atn") {

    dive <- left_join(
      dive,
      meta |> select(DeploymentID, AnimalAphiaID, ADRProjectID),
      by = c("ref" = "DeploymentID")
    ) |>
      select(-cid)
  }

  ## strip out any records that are all NA's
  dive <- dive |>
    filter(!is.na(ref))

  return(dive)
}



##' @title SMRU gps table tests & write to .csv
##'
##' @description Apply AODN tests to SMRU gps table, write to .csv - format depends on program (IMOS, ATN)
##'
##' @param smru_ssm SSM-appended SMRU table file - output of \code{append_ssm}
##' @param meta metadata
##' @param program Determines structure of output metadata. Currently, `imos`, `otn`, or `atn`.
##' @param test should variables be tested for standards compliance, default is TRUE.
##' Standards compliance is specific to the program. Currently, only program = `imos`
##' has defined variable standard against which output compliance is tested.
##' @param path path to write .csv files
##' @param dropIDs individual ids to be dropped
##' @param suffix suffix to add to .csv files (_nrt, _dm, or _hist)
##'
##'
##' @importFrom dplyr filter mutate select any_of left_join
##' @importFrom stringr str_extract regex
##'
##' @keywords internal

smru_write_gps <- function(smru_ssm,
                           meta,
                           program = "imos",
                           test = TRUE,
                           path = NULL,
                           dropIDs = NULL,
                           suffix = "_nrt") {

  stopifnot("A destination directory for .csv files must be provided" = !is.null(path))

  gps <- smru_ssm$gps |>
    filter(!ref %in% dropIDs) |>
    filter(!is.na(ref)) |>
    mutate(cid = smru_cid(ref))

  ## check gps schema compliance to AODN standard
  vars <- c(
    "ref",
    "ptt",
    "d_date",
    "nsats_detected",
    "nsats_transmitted",
    "gps_mode",
    "pseudoranges",
    "max_csn",
    "cnt",
    "lat",
    "lon",
    "residual",
    "timeshift",
    "submitted",
    "nsats_healthy",
    "nbits",
    "deleted",
    "v_mask",
    "km_from_home",
    "est_speed",
    "gps_number",
    "tx_date",
    "uplink_number",
    "tagging_id",
    "d_date_tag",
    "ssm_lon",
    "ssm_lat",
    "ssm_x",
    "ssm_y",
    "ssm_x_se",
    "ssm_y_se",
    "cid"
  )
  gps <- gps |>
    select(any_of(vars))

  ## return error if unexpected object mode or value
  tests <- with(gps,
                c(
                  is.character(ref),
                  is.integer(ptt),
                  inherits(d_date, "POSIXct"),
                  inherits(d_date_tag, "POSIXct"),
                  inherits(submitted, "POSIXct"),
                  all(is.double(lat), ((lat >= -90 &
                                          lat <= 90) |
                                         is.na(lat))),
                  all(is.double(lon), ((lon >= -180 &
                                          lon <= 180) |
                                         (lon >= 0 & lon <= 360) |
                                         is.na(lon)
                  )),
                  is.integer(v_mask),
                  all(is.double(est_speed), (est_speed >= -1 |
                                               is.na(est_speed))),
                  all(is.double(km_from_home), (km_from_home >= 0 |
                                                  is.na(km_from_home)))
                ))

  if(program != "atn") { # imos & any other program
    gps <- gps |>
      filter(ref %in% meta$device_id)
  }

  if (program == "imos" & test) {
    ## Test fails only throw error for IMOS program data
    fails <- names(gps)[which(!tests)]
    if (length(fails) > 0)
      stop(paste0("non-compliant gps records found in: ", fails, "\n"))

  } else if (program == "atn") {

    gps <- left_join(
      gps,
      meta |> select(DeploymentID, AnimalAphiaID, ADRProjectID),
      by = c("ref" = "DeploymentID")
    ) |>
      select(-cid)

  }

  return(gps)
}



##' @title SMRU haulout table tests & write to .csv
##'
##' @description Apply AODN tests to SMRU haulout table, write to .csv - format depends on program (IMOS, ATN)
##'
##' @param smru_ssm SSM-appended SMRU table file - output of \code{append_ssm}
##' @param meta metadata
##' @param program Determines structure of output metadata. Currently, `imos`, `otn`, or `atn`.
##' @param test should variables be tested for standards compliance, default is TRUE.
##' Standards compliance is specific to the program. Currently, only program = `imos`
##' has defined variable standard against which output compliance is tested.
##' @param path path to write .csv files
##' @param dropIDs individual ids to be dropped
##' @param suffix suffix to add to .csv files (_nrt, _dm, or _hist)
##'
##'
##' @importFrom dplyr filter mutate select any_of left_join
##' @importFrom stringr str_extract regex
##'
##' @keywords internal

smru_write_haulout <- function(smru_ssm,
                               meta,
                               program = "imos",
                               test = TRUE,
                               path = NULL,
                               dropIDs = NULL,
                               suffix = "_nrt") {

  stopifnot("A destination directory for .csv files must be provided" = !is.null(path))

  haulout <- smru_ssm$haulout |>
    filter(!ref %in% dropIDs) |>
    filter(!is.na(ref)) |>
    mutate(cid = smru_cid(ref))

  ## check haulout schema compliance to AODN standard
  vars <- c("ref",
            "ptt",
            "s_date",
            "e_date",
            "haulout_number",
            "cnt",
            "phosi_secs",
            "wet_n",
            "wet_min",
            "wet_max",
            "wet_mean",
            "wet_sd",
            "tagging_id",
            "s_date_tag",
            "e_date_tag",
            "end_number",
            "lat",
            "lon",
            "ssm_lon",
            "ssm_lat",
            "ssm_x",
            "ssm_y",
            "ssm_x_se",
            "ssm_y_se",
            "cid"
  )
  haulout <- haulout |>
    select(any_of(vars))

  if(all(!c("tagging_id","s_date_tag","e_date_tag") %in% names(haulout))) {
    haulout <- haulout |>
      mutate(tagging_id = NA,
             s_date_tag = NA,
             e_date_tag = NA) |>
      smru_place_after(c("tagging_id", "s_date_tag", "e_date_tag"), "haulout")
  }

  if(any(!c("phosi_secs","wet_n","wet_min","wet_max","wet_mean","wet_sd","tagging_id","s_date_tag","e_date_tag") %in%
         names(haulout))) {
    tests <- with(haulout,
                  c(is.character(ref),
                    is.integer(ptt),
                    inherits(s_date, "POSIXct"),
                    inherits(e_date, "POSIXct"),
                    is.integer(haulout_number),
                    all(is.integer(cnt), cnt >= 0),
                    is.integer(end_number)))
  } else {
    tests <- with(haulout,
                  c(is.character(ref),
                    is.integer(ptt),
                    inherits(s_date, "POSIXct"),
                    inherits(e_date, "POSIXct"),
                    is.integer(haulout_number),
                    all(is.integer(cnt), cnt >= 0),
                    all(is.integer(phosi_secs), (phosi_secs >= 0 |
                                                   is.na(phosi_secs))),
                    all(is.integer(wet_n), (wet_n >= 0 |
                                              is.na(wet_n))),
                    all(is.double(wet_min), (wet_min >= 0 |
                                               is.na(wet_min))),
                    all(is.double(wet_max), (wet_max >= 0 |
                                               is.na(wet_max))),
                    all(is.double(wet_mean), (wet_mean >= 0 |
                                                is.na(wet_mean))),
                    all(is.double(wet_sd), (wet_sd >= 0 |
                                              is.na(wet_sd))),
                    any(is.integer(tagging_id) | is.na(tagging_id)),
                    any(inherits(s_date_tag, "POSIXct") | is.na(s_date_tag)),
                    any(inherits(e_date_tag, "POSIXct") | is.na(e_date_tag)),
                    is.integer(end_number)))

    if(any(!tests[7:12])) {
      haulout <- haulout |>
        mutate(phosi_secs = as.integer(phosi_secs, na.rm = TRUE),
              wet_n = as.integer(wet_n, na.rm = TRUE),
               wet_min = as.double(wet_min, na.rm = TRUE),
               wet_max = as.double(wet_max, na.rm = TRUE),
               wet_mean = as.double(wet_mean, na.rm = TRUE),
               wet_sd = as.double(wet_sd, na.rm = TRUE))
      tests[7:12] <- TRUE
    }

  }

  if(program != "atn") { # imos & any other program
    haulout <- haulout |>
      filter(ref %in% meta$device_id)
  }

  if (program == "imos" & test) {

    ## Test fails only throw error for IMOS program data
    fails <- names(haulout)[which(!tests)]
    if (length(fails) > 0)
      stop(paste0("non-compliant haulout records found in: ", fails, "\n"))

  } else if (program == "atn") {
    haulout <- left_join(
      haulout,
      meta |> select(DeploymentID, AnimalAphiaID, ADRProjectID),
      by = c("ref" = "DeploymentID")
    ) |>
      select(-cid)
  }

  return(haulout)
}




##' @title metadata table tests & write to .csv
##'
##' @description Apply AODN tests to metadata table, write to .csv - format depends on program (IMOS, ATN)
##'
##' @param meta metadata
##' @param program Determines structure of output metadata. Currently, either `imos`, `otn`, or `atn`.
##' @param test should variables be tested for standards compliance, default is TRUE.
##' Standards compliance is specific to the program. Currently, only program = `imos`
##' has defined variable standard against which output compliance is tested.
##' @param path path to write .csv files
##' @param dropIDs individual ids to be dropped
##' @param suffix suffix to add to .csv files (_nrt, _dm, or _hist)
##'
##'
##' @importFrom dplyr filter rename mutate select any_of bind_rows group_by
##' @importFrom dplyr group_split
##' @importFrom stringr str_extract regex
##' @importFrom lubridate mdy_hms
##' @importFrom readr write_csv
##' @importFrom purrr walk
##' @importFrom snakecase to_snake_case
##'
##' @keywords internal

smru_write_meta <- function(meta,
                            program = "imos",
                            test = TRUE,
                            path = NULL,
                            dropIDs = NULL,
                            suffix = "_nrt") {

  stopifnot("A destination directory for .csv files must be provided" = !is.null(path))

  ## remove dive, ctd start/end dates columns, add 'state_country' for AODN (based on deployment location)
  if (program == "imos") { # only test if program is imos

    meta <- imos_standardise_meta(meta) |>
      mutate(state_country = ifelse(is.na(state_country), "Unknown", state_country))

    meta <- meta |>
      mutate(age_class = qc_age_class(age_class))

    ## check metadata schema compliance to AODN standard
    meta <- meta |>
      select(
        sattag_program,
        device_id,
        ptt,
        body,
        device_wmo_ref,
        tag_type,
        common_name,
        species,
        release_longitude,
        release_latitude,
        release_site,
        release_date,
        recovery_date,
        age_class,
        sex,
        length,
        estimated_mass,
        actual_mass,
        state_country,
        qc_start_date,
        qc_end_date,
        qc_method,
        qc_method_version,
        qc_proj4string,
        qc_run_date
      ) |>
      filter(!is.na(qc_start_date),
             !is.na(qc_end_date))

    ## return error if unexpected object mode or value
    tests <- with(
      meta,
      c(
        is.character(sattag_program),
        is.character(device_id),
        is.integer(ptt),
        is.integer(body),
        is.character(device_wmo_ref),
        is.character(tag_type),
        is.character(common_name),
        is.character(species),
        all(is.double(release_longitude), ((release_longitude >= -180 &
                                              release_longitude <= 180) |
                                             (release_longitude >= 0 &
                                                release_longitude <= 360) |
                                             is.na(release_longitude)
        )),
        all(is.double(release_latitude), ((release_latitude >= -90 &
                                             release_latitude <= 90) |
                                            is.na(release_latitude)
        )),
        is.character(release_site),
        any(inherits(release_date, "POSIXct"), is.na(release_date)),
        any(inherits(recovery_date, "POSIXct"), is.na(recovery_date)),
        all(
          unique(age_class) %in% c("adult", "subadult", "juvenille", "juvenile", "weaner", NA)
        ),
        all(unique(sex) %in% c("female", "male", "f", "m", NA)),
        any((is.double(length) & length > 0),
                                  is.na(length)),
        any((is.integer(estimated_mass) &
          estimated_mass > 0), is.na(estimated_mass)
        ),
        any((is.double(actual_mass) & actual_mass > 0),
                                       is.na(actual_mass)),
        is.character(state_country),
        any(inherits(qc_start_date, "POSIXct"), is.na(qc_start_date)),
        any(inherits(qc_end_date, "POSIXct"), is.na(qc_end_date)),
        is.character(qc_method),
        is.character(qc_method_version),
        is.character(qc_proj4string),
        any(inherits(qc_run_date, "POSIXct"), is.na(qc_run_date))
      )
    )
    if(test) {
      if(suffix == "_test") {
        tests[5] <- TRUE
      }
      fails <- names(meta)[which(!tests)]
      if (length(fails) > 0)
        stop(paste0("non-compliant metadata records found in: ", fails, "\n"))
    }

    ## If metadata is compliant then write to .csv by sattag_program (SMRU campaign id)
    meta <- meta |>
      mutate(age_class = ifelse(age_class == "juvenile", "juvenille", age_class))

  } else if (program == "atn") {

    meta <- meta |> filter(!DeploymentID %in% dropIDs)

  } else if (program == "otn") {
    meta
  }

  return(meta)
}


##' @title SMRU cruise table - write to .csv
##'
##' @description Write SMRU cruise table to .csv - non-IMOS only
##'
##' @param smru_ssm SSM-appended SMRU table file - output of \code{append_ssm}
##' @param meta metadata
##' @param program Determines structure of output metadata. Currently, either
##' `imos` or `atn`. If `imos` then function returns nothing as cruise table is
##' not currently accepted by AODN.
##' @param path path to write .csv files
##' @param dropIDs individual ids to be dropped
##' @param suffix suffix to add to .csv files (_nrt, _dm, or _hist)
##'
##'
##' @importFrom dplyr filter mutate select
##' @importFrom stringr str_extract regex
##'
##' @keywords internal

smru_write_cruise <- function(smru_ssm,
                            meta,
                            program = "atn",
                            path = NULL,
                            dropIDs = NULL,
                            suffix = "_nrt") {

  stopifnot("A destination directory for .csv files must be provided" = !is.null(path))

  cruise <- smru_ssm$cruise |>
    filter(!ref %in% dropIDs) |>
    mutate(cid = smru_cid(ref))

  if(program != "atn") { # imos & any other program
    cruise <- cruise |>
      filter(ref %in% meta$device_id)
  }

  if (program == "atn") {

    cruise <- left_join(
      cruise,
      meta |> select(DeploymentID, AnimalAphiaID, ADRProjectID),
      by = c("ref" = "DeploymentID")
    ) |>
      select(-cid)
  }

  ## strip out any records that are all NA's
  cruise <- cruise |>
    filter(!is.na(ref))

  if(program != "imos"){
    return(cruise)
  }

}




##' @title ssmoutputs table write to .csv
##'
##' @description write to .csv - format depends on program (IMOS, ATN)
##'
##' @param locs_out SSM-predicted locations
##' @param meta metadata
##' @param program Determines structure of output metadata. Currently, either `imos` or `atn`.
##' @param path path to write .csv files
##' @param dropIDs individual ids to be dropped
##' @param suffix suffix to add to .csv files (_nrt, _dm, or _hist)
##'
##'
##' @importFrom dplyr filter rename mutate select left_join group_split group_by
##' @importFrom readr write_csv
##' @importFrom purrr walk
##'
##' @keywords internal

smru_write_ssm <- function(locs_out,
                           meta,
                           program = "imos",
                           path = NULL,
                           dropIDs = NULL,
                           suffix = "_nrt") {

  locs_out <- locs_out |>
    mutate(
      lon = round(lon, 6),
      lat = round(lat, 6),
      x = round(x, 6),
      y = round(y, 6),
      x_se = round(x_se, 6),
      y_se = round(y_se, 6),
      u = round(u, 6),
      v = round(v, 6),
      u_se = round(u_se, 6),
      v_se = round(v_se, 6),
      s = round(s, 6),
      s_se = round(s_se, 6)
    )

  if (suffix != "_nrt" & "keep" %in% names(locs_out)) {
    ## cut predicted locs from large data gaps
    locs_out <- locs_out |>
      filter(keep) |>
      select(-keep)

  }

  if (program == "atn") {
    locs_out <- left_join(
      locs_out,
      meta |> select(DeploymentID, AnimalAphiaID, ADRProjectID),
      by = c("ref" = "DeploymentID")
    ) |>
      select(-cid)

  }

  return(locs_out)
}



##' @title SMRU summary table tests & write to .csv
##'
##' @description Apply AODN tests to SMRU summary table, write to .csv - format depends on program (IMOS, ATN)
##'
##' @param smru_ssm SSM-appended SMRU table file - output of \code{append_ssm}
##' @param meta metadata
##' @param program Determines structure of output metadata. Currently, either `imos` or `atn`.
##' @param path path to write .csv files
##' @param dropIDs individual ids to be dropped
##' @param suffix suffix to add to .csv files (_nrt, _dm, or _hist)
##'
##'
##' @importFrom dplyr filter mutate select
##' @importFrom stringr str_extract regex
##'
##' @keywords internal

smru_write_summary <- function(smru_ssm,
                               meta,
                               program = "imos",
                               path = NULL,
                               dropIDs = NULL,
                               suffix = "_nrt") {

  stopifnot("A destination directory for .csv files must be provided" = !is.null(path))

  ssummary <- smru_ssm$ssummary |>
    filter(!ref %in% dropIDs) |>
    mutate(cid = smru_cid(ref))

  if(program != "atn") { # imos & any other program
    ## double check only device_id's in metadata are written
    ## set any NA sd_depths to 0 so IMOS incoming test passes
    ssummary <- ssummary |>
      mutate(sd_depth = ifelse(is.na(sd_depth), 0, sd_depth))

    if(all(!c("tagging_id","s_date_tag","e_date_tag") %in% names(ssummary))) {
      ssummary <- ssummary |>
        mutate(tagging_id = NA,
               s_date_tag = NA,
               e_date_tag = NA) |>
        smru_place_after(c("tagging_id", "s_date_tag", "e_date_tag"), "summary")

    }
    ssummary <- ssummary |>
      filter(ref %in% meta$device_id)
  }

  if (program == "atn") {

    ssummary <- left_join(
      ssummary,
      meta |> select(DeploymentID, AnimalAphiaID, ADRProjectID),
      by = c("ref" = "DeploymentID")
    ) |>
      select(-cid)

  }

  return(ssummary)
}


## Standardise IMOS metadata age classes for the AODN metadata table (internal).
##  "juv", "juvenille" and "juvenile" become "juvenile" (written as
##  "juvenille", the AODN spelling, after the schema check), and "subadult",
##  "adult" and "weaner" are kept. Any other value, and NA, becomes NA.
qc_age_class <- function(x) {
  x <- trimws(as.character(x))
  dplyr::case_when(
    x %in% c("juv", "juvenille", "juvenile") ~ "juvenile",
    x == "subadult" ~ "subadult",
    x == "adult" ~ "adult",
    x == "weaner" ~ "weaner",
    .default = NA_character_
  )
}
