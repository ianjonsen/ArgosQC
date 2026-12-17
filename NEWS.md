# ArgosQC 0.11-1

* Delayed-mode QC: `smru_qc()` now drops dive, haul-out and cruise records with a missing `cnt` and a missing `lat` and `lon`, and summary periods with a missing `cnt` and no SSM-estimated location (the summary table has no `lat` or `lon`), with the new internal `smru_drop_unlocated()`. AODN does not accept these records. Records with a missing `cnt` and a location are dropped next, by `smru_aodn_required()` (see below). The dropped records are counted by deployment and table in `<diag.dir>/<cid>_unlocated_records.csv`, and listed in the `imos_smru_dm_qc()` log. Previously they were kept: ct152-F781-BAT-19 (track ending November 2019) kept 947 dives, 51 summary periods and 2 haul-outs from February 2022 with no `cnt`, `lat` or `lon`, and AODN rejected the ct152 summary, dive and haul-out files. The CTD, diag and gps tables are not changed. Near real-time QC is unchanged.

* `imos_smru_dm_qc()`: the zip file check now also stops the run, and removes the zip file, if a file has a missing value in a field that AODN requires (new internal `dm_qc_na_check()` and `.aodn_required`): `cnt` in the summary, dive and haul-out files, `haulout_number` in the haul-out file, and the deployment, PTT and date fields of every file. AODN rejected ft13 (missing `cnt` in all summary, dive and haul-out records of ft13-628_recov-12 and ft13-633_recov-12) and ct139 (missing `haulout_number` in 3 haul-outs of ct139-PCA078-16). Of the 88 DM QC zip files, the check flags only these two.

* Delayed-mode QC: `smru_qc()` now drops haul-out records with a missing `haulout_number`, a field AODN requires (3 haul-outs of ct139-PCA078-16), after `smru_drop_unlocated()`, with the new internal `smru_aodn_required()`. The dropped records are counted in `<diag.dir>/<cid>_aodn_required.csv` and listed in the `imos_smru_dm_qc()` log.

* Delayed-mode QC: `smru_aodn_required()` now also drops dive, haul-out and summary records with a missing `cnt` that have a location (those with no location are dropped by `smru_drop_unlocated()`). AODN requires `cnt`, so these records previously failed the zip file check and stopped the run. Every haul-out and summary record of 8 ct6 deployments (ct6-10006-05, ct6-10010-05, ct6-10015-05 to ct6-10018-05, ct6-10020-05, ct6-10021-05: 200 haul-outs, 3,459 summary periods) has no `cnt`; their dives have one. The dropped records are counted in `<diag.dir>/<cid>_aodn_required.csv` and listed in the `imos_smru_dm_qc()` log.

* `smru_qc()`: a gps table that exists in the .mdb file but has no rows is now dropped by `smru_pull_tables()`, and `smru_prep_loc()` skips a gps table with no rows. Previously `aniMotum::format_data()` failed on the empty table with "replacement has 1 row, data has 0" (ct6, ct11).

* `imos_smru_dm_qc()`: the agreed delayed-mode QC `min.gap` (h) by species is now used in every run: 168 for southern elephant seals (was 72), 72 for Weddell seals (was 48), 24 for Australian sea lions and fur seals (unchanged). `time.step` stays 6 h for southern elephant and Weddell seals and 2 h for sea lions and fur seals. When an existing config is rewritten, these species values now replace its `time.step` and `min.gap` for all seals, sea lions and fur seals (previously only Weddell seals were reset, to 48). Turtle configs keep their own values. `model.args` still overrides both.

* Re-routing off land can move a location to an implausible position. A re-routed location is now reverted to its SSM-predicted location when it was moved by re-routing and both legs, to the previous and the next location, are longer than 1000 km or faster than 2 x `vmax` (new internal `qc_rr_fix()`, applied after `aniMotum::route_path()` in `redo_multi_filter()`, for `smru_qc()` and `wc_qc()`). Locations kept on land by re-routing are not checked. Reverted locations are listed in `<diag.dir>/<cid>_rerouted_reverted.csv` (`<program>_rerouted_reverted.csv` for `wc_qc()`).

* `imos_smru_dm_qc()`: new argument `ask` (default `TRUE`). With `ask = FALSE`, the confirmations of config file changes, built metadata, and QC of only the deployments in the metadata file (SMRU server check off) are answered "yes" without asking, also outside an interactive session, and each is logged. Combined with `review = FALSE` and `upload = FALSE`, a recorded delayed-mode QC run can be repeated unattended. A missing release site still stops the run.

# ArgosQC 0.10-2

* When the config `proj` is null, `smru_qc()` and `wc_qc()` now project every track of a campaign with one projection, chosen by `aniMotum::auto_crs()` from all the campaign's locations (new internal `qc_crs()`). Previously each track got its own projection (equidistant conic, oblique stereographic, or none within 25 degrees of the equator), so projected locations and SSM parameter estimates could not be compared among tracks. Locations outside the 0.5% and 99.5% quantiles of latitude are left out of the choice, so a single erroneous location cannot change it. The chosen projection replaces `"proj": null` in the config file, so later runs, near real-time or delayed-mode, use the same projection. Configs with a `proj` set are unchanged.

* `smru_prep_loc()` and `wc_prep_loc()` return the projection used in attribute `crs`.

* Fixed: with a null `proj`, `smru_write_csv()` failed for IMOS (`qc_proj4string` did not exist). The IMOS AODN metadata table records the `proj` given, as before; with a null `proj`, it records the projection each track was fitted in.

* `imos_smru_dm_qc()`: the upload is no longer blocked when no deployment has sex, age class, length, estimated mass or actual mass. Only two rules hold deployments back from AODN: no WMO ID (except tu116, tu117 and tu120; see `require.wmo`), and no release site (the run stops). Deployments with none of sex, age class, length, estimated mass or actual mass are uploaded, and still listed in the log and by `dm_upload()` for review. The registry no longer has the "campaign has no sex, age class or animal measurements" reason, and the run record no longer has `blocked`.

* `imos_smru_dm_qc()`: AODN does not accept a missing release site. A built deployment with no known release site within 50 km now takes the campaign's release site, where the campaign has exactly one (metadata file rows and built rows), and its site source in the built metadata review says so. Where the campaign has no release site at all, or several, the run stops before the QC and asks the operator to add the release site to the metadata file (see the internal `dm_fill_release_site()`). As a final check, the run also stops before the zip file is written if any deployment to upload has no release site.

* `imos_smru_dm_qc()`: deployments with no WMO ID in the AODN metadata table (SMRU server value, or the metadata file value where the server has none) are QC'd but not uploaded to AODN. Their QC output is kept in `local.dir`, and they are recorded in the registry ("no WMO ID; QC'd, not uploaded"). The AODN output is written again without them, and the zip file check stops the run if any is in the zip file. The upload rule for sex, age class and animal measurements applies to the deployments with a WMO ID. The run record lists the deployments with no WMO ID. The turtle campaigns tu116, tu117 and tu120, accepted by AODN without WMO IDs, are exempt: the new `require.wmo` argument defaults to `FALSE` for them and `TRUE` for every other campaign.

* Fixed: in the IMOS AODN metadata table, the age class `juvenile` (correctly spelt) and `weaner` from the IMOS metadata file were written as NA. All IMOS age classes (`juv`, `juvenille`, `juvenile`, `subadult`, `adult`, `weaner`) are now kept, by the new internal `qc_age_class()`. Juveniles are still written as `juvenille`, the AODN spelling. Campaigns already uploaded with juveniles (ct134, ct148, ct149, ct78, ct78d, ft24) need re-uploading to restore 64 age classes.

* `imos_smru_dm_qc()` now uploads every QC'd deployment to AODN, whether its metadata come from the IMOS metadata file or were built from the SMRU data server. A campaign's upload is blocked only when none of its deployments has any of sex, age class, length, estimated mass or actual mass in the AODN metadata table: then no zip file is written, and its deployments are recorded in the registry. Otherwise, the deployments with none of these are listed in the log and by `dm_upload()` before the upload. The `upload.built` argument and the rewrite of the AODN output without built deployments are removed.

* The registry reasons are now: QC'd in a campaign with no sex, age class or animal measurements (not uploaded); not in the IMOS metadata file and not QC'd; or in the dropIDs file (not QC'd).

* The run record read by `dm_upload()` now holds whether the upload was blocked and the deployments with no sex, age class or animal measurements.

* New `dm_upload()`: opens the map and latitude and longitude coverage plots of a delayed-mode QC run for review, lists the deployments to be uploaded and those not uploaded (with their registry reasons), and uploads the zip file to AODN by sftp after the operator confirms. `imos_smru_dm_qc()` calls it when `upload = TRUE`; with `upload = FALSE`, run it later. It reads the run record `qc/diag/<cid>_dm_run.json`, written by `imos_smru_dm_qc()`, and stops unless the zip file is unchanged since the run (MD5 checksum) and the map and coverage plots were written during that run.

* Delayed-mode QC maps are now named `map_<cid>.png` and overwritten on each run. Near real-time QC maps keep the date in the file name (`map_<cid>_<date>.png`).

* The `aniMotum` Ornstein-Uhlenbeck velocity SSM (`"ou"`) can now be used for the location QC of any data, alongside `"rw"` and `"crw"`: set `"model": "ou"` in the config `model` block. `grab_QC()` returns the `ou` velocity and speed estimates as it does for `crw`.

* `smru_qc()` and `wc_qc()` stop with a clear message unless the config `model` is `"rw"`, `"crw"` or `"ou"` (see `qc_check_model()`). Previously, an unsupported model made every SSM fit fail with no message.

* Requires `aniMotum` (>= 1.5-0.9004), the development version (`Remotes: ianjonsen/aniMotum@dev`), for the Kinéis (KI) observation model and the `ou` model.

* SMRU Kinéis locations are now identified location by location (circular error ellipse: semi-major axis equal to semi-minor axis, orientation 0), not tag by tag. A tag with both Argos and Kinéis locations has each fitted with its own `aniMotum` observation model. Previously, the Kinéis locations of such SMRU tags were fitted as Argos locations.

* `psi` is no longer fixed automatically for tags with Kinéis locations. `aniMotum` fits Kinéis locations with the KI observation model, which does not use `psi`, so fits of tags with only Kinéis locations are unchanged. For tags with both Argos and Kinéis locations, `psi` is now estimated from the Argos error ellipses; Wildlife Computers tags of this kind previously had `psi` fixed. A first-pass fit that fails is refitted with `psi` fixed, as before. The optional config `fix.psi` entry still fixes (or estimates) `psi` for all tags. `qc_kineis_tags()` is removed.

* `imos_smru_dm_qc()` now QCs every deployment with Argos locations in the campaign .mdb file (except those in the dropIDs file), and uploads to AODN only the deployments in the IMOS metadata file. Deployments in the metadata file keep their animal measurements and release date, time and position; deployments not in it are QC'd with built metadata, which have no animal measurements. `build.meta` now defaults to `TRUE`.

* The full QC output of every QC'd deployment is saved in `local.dir` (default `qc/dm_all`). The AODN output is written again from the `smru_qc()` results with the deployments not in the metadata file added to dropIDs, so the uploaded rows are written exactly as in the full output.

* New `upload.built` argument (default `FALSE`): include deployments not in the metadata file in the AODN upload. Use only with AODN's approval.

* New registry file (`registry`, default `dm_not_uploaded.csv` in `wd`): one row per deployment not uploaded to AODN, for all DM QC'd campaigns, with the reason (not in the metadata file and QC'd; not in the metadata file and not QC'd; dropIDs file). Each run replaces the campaign's rows.

* Before upload, the zip file is checked for deployments that must not be uploaded; the run stops and the zip file is removed if any is found.

* With `"server.check": false`, deployments not in the metadata file can no longer stop the run: the operator chooses to QC only the deployments in the metadata file (the others are recorded in the registry as not QC'd) or to stop.

* `smru_meta_dm()` notes a possible SMRU_Ref mismatch when a campaign has metadata file rows with no tag data and tag data deployments missing from the metadata file.

* Kinéis locations are now fitted with the `aniMotum` Kinéis (KI) observation model: the error radius (m) is passed to `aniMotum` as `error.radius`. SMRU: taken from the circular error ellipse (semi-major axis = semi-minor axis, orientation 0) of tags identified as Kinéis by `qc_kineis_tags()`. Wildlife Computers: taken from `Error radius` for locations with `Type` "Kineis", or from a circular error ellipse where `Error radius` is missing. Requires the development version of `aniMotum` with the KI observation model.

* Kinéis locations: the `aniMotum` error ellipse scaling parameter `psi` is now fixed in the first-pass SSM fit for tags with Kinéis locations, in both near real-time and delayed-mode QC. Kinéis errors are serially correlated through CLS Kalman smoothing, and estimating `psi` collapses it towards zero and makes the SSM standard errors severely overconfident. Tags without Kinéis locations are fitted as before, with `psi` estimated.

* Kinéis tags are identified from the data (`qc_kineis_tags()`): for SMRU tags, every error ellipse is a circle (semi-major axis equal to semi-minor axis, orientation 0), which is how SMRU encodes the Kinéis error radius; for Wildlife Computers tags, any location with `Type` "Kineis" in the Locations file.

* New optional `fix.psi` entry in the config `model` block (true or false) overrides the Kinéis detection for all tags.

* `multi_filter()` gains a `fix.psi` argument: a logical vector with one element per track.

# ArgosQC 0.9-1

* Wildlife Computers QC workflow can now download tag deployment metadata via WC API

# ArgosQC 0.8-5

* QC workflow details specified via .JSON config files

* simplified functions common to both tag data types


# ArgosQC 0.7-2

* handles both SMRU & WC tag data files

* single function calls to QC either SMRU or WC tag data

* vignettes added


# ArgosQC 0.5-10

* initial working build
