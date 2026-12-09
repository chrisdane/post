# r

# Climatologies/seasonal cycles/zonal means of obs data products, for comparison with
# namelist.post_fesom_recom_eval.r's FESOM/REcoM output. Uses post.r's job engine.

rm(list=ls()); graphics.off()

force <- F # redo existing fout
mc_cores <- 4 # run jobs in parallel (shared login node -- stay moderate); jobs vary hugely in cost
cdo_nthreads <- 4 # shared login node -- stay moderate

hostname <- Sys.info()["nodename"]
if (grepl("levante|^l[0-9]{5}", hostname)) { # levante; compute nodes: l12345
    stop("hostname \"", hostname, "\" unknown: set `cdo` and `pathpost` for it")
} else if (grepl("albedo|^prod-[0-9]+$", hostname)) { # albedo; login nodes: albedo1/2; compute nodes: prod-123
    cdo <- "/albedo/home/cdanek/sw/cdo/cdo-2.6.6_1/install/bin/cdo"
    pathout <- "/albedo/work/user/cdanek/post" # shared with namelist.post_fesom_recom_eval.r's model-side output
} else {
    stop("hostname \"", hostname, "\" unknown: set `cdo` and `pathpost` for it")
}


depths_wanted_m <- c(0, 50, 100, 200, 500, 1000)

cdo_match_levels <- function(f, want) { # find nearest level
    cmd <- paste0(cdo, " --pedantic -s showlevel ", f)
    lev <- trimws(strsplit(paste(system(cmd, intern=T), collapse=" "), "[[:space:]]+")[[1]])
    lev <- lev[nzchar(lev)]
    if (length(lev) == 0) stop("cdo_match_levels(\"", f, "\"): `", cmd, "` returned no levels -- zaxis not properly defined?")
    levn <- as.numeric(lev)
    if (anyNA(levn)) stop("cdo_match_levels(\"", f, "\"): `", cmd, "` returned non-numeric level value(s): ", paste(lev[is.na(levn)], collapse=", "))
    idx <- sort(unique(sapply(want, function(w) which.min(abs(levn - w)))))
    paste(lev[idx], collapse=",") # e.g. "0,50,100,200,500,1000"
}

# expand every "*_fldmean"-named entry of `modes` (timmean_fldmean/ymonmean_fldmean/yseasmean_fldmean) with
# 10 extra siblings -- the same field masked to each reccap2 (5) and gregor_etal_2019/g19 (5) ocean region,
# via `-ifthen <mask> <original cdo_pre>` -- mirrors namelist.post_fesom_recom_eval.r's masking of
# `timmean_fldmean`. The new siblings are appended unnamed (so `modes` ends up with duplicate names by
# design) and carry their own explicit `mode_name`/`area` -- the per-block iteration loop below is
# index-based (not `names(modes)`-lookup-based) specifically so these duplicates aren't silently dropped
add_region_masks <- function(modes, reccap2_mask, g19_mask) {
    for (key in grep("_fldmean$", names(modes), value=T)) {
        base <- modes[[key]]
        pre0 <- if (is.null(base$cdo_pre)) "" else base$cdo_pre
        for (rn in names(reccap2_mask)) {
            new <- base; new$mode_name <- key; new$area <- rn
            new$cdo_pre <- paste0("-ifthen ", reccap2_mask[[rn]], " ", pre0)
            modes[[length(modes) + 1]] <- new
        }
        for (gn in names(g19_mask)) {
            new <- base; new$mode_name <- key; new$area <- gn
            new$cdo_pre <- paste0("-ifthen ", g19_mask[[gn]], " ", pre0)
            modes[[length(modes) + 1]] <- new
        }
    }
    modes
}

#####################################################################

jobs <- list()

# buitenhuis_etal_2013 -- vs FESOM/REcoM DiaC/PhyCalc/HetC/Zoo2C/Zoo3C (Phaeocystis has no REcoM PFT counterpart)
if (F) {
    setup <- "buitenhuis_etal_2013"
    fsin <- list.files(file.path("~/work/data/buitenhuis_etal_2013/data"), pattern="\\.nc$", full.names=T)
    if (length(fsin) == 0) stop("found zero files")
    vars <- "BIOMASS"
    levels_wanted <- cdo_match_levels(fsin[1], depths_wanted_m)
    modes <- list("timmean_fldmean"  = list(mode="fldmean", cdo_pre="-timmean -setgrid,r360x180"),
                  "ymonmean_fldmean" = list(mode="fldmean", cdo_pre="-ymonmean -setgrid,r360x180"),
                  "timmean"          = list(mode="timmean", cdo_pre="-setgrid,r360x180"),
                  "ymonmean"         = list(mode="ymonmean", cdo_pre="-setgrid,r360x180"),
                  "timmean_zonmean"  = list(mode="zonmean",  cdo_pre="-timmean -setgrid,r360x180"),
                  "ymonmean_zonmean" = list(mode="zonmean",  cdo_pre="-ymonmean -setgrid,r360x180"))
    reccap2_mask <- list( # buitenhuis's own `-setgrid,r360x180` is lon-from-0, like `lon_from_0`
        "reccap2-atlantic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_lon_from_0_open_ocean_1_atlantic.nc",
        "reccap2-pacific"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_lon_from_0_open_ocean_2_pacific.nc",
        "reccap2-indian"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_lon_from_0_open_ocean_3_indian.nc",
        "reccap2-arctic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_lon_from_0_open_ocean_4_arctic.nc",
        "reccap2-southern"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_lon_from_0_open_ocean_5_southern.nc")
    g19_mask <- list(
        "g19-NH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_dx1_dy1_lon_from_0_bio23_5_1.nc",
        "g19-NH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_dx1_dy1_lon_from_0_bio23_5_2.nc",
        "g19-EQU"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_dx1_dy1_lon_from_0_bio23_5_3.nc",
        "g19-SH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_dx1_dy1_lon_from_0_bio23_5_4.nc",
        "g19-SH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_dx1_dy1_lon_from_0_bio23_5_5.nc")
    modes <- add_region_masks(modes, reccap2_mask, g19_mask)
    for (fi in seq_along(fsin)) {
        model <- tools::file_path_sans_ext(basename(fsin[fi])) # e.g. MarEDat20120216Macrozooplankton
        variant <- sub("^MarEDat([0-9]{8}).*$", "\\1", basename(fsin[fi])) # MarEDat's per-file release date
        for (vari in seq_along(vars)) {
            mode_keys <- names(modes)
            for (mode_i in seq_along(modes)) {
                m <- modes[[mode_i]]; mode_name <- if (is.null(m$mode_name)) mode_keys[mode_i] else m$mode_name
                levels <- if (any(mode_name == c("timmean", "ymonmean"))) levels_wanted else NULL
                tmp <- list(setup=setup, model=model, variant=variant,
                            pathin=dirname(fsin[fi]), fpattern=basename(fsin[fi]),
                            varnamein=vars[vari],
                            mode=m$mode, mode_name=mode_name, area=m$area, mode_args=m$mode_args, cdo_pre=m$cdo_pre,
                            level=levels,
                            pathout=pathout)
                jobs <- c(jobs, list(tmp))
            } # for mode_name
        } # for vari
    } # for fi
} # if (F)

# cmems -- ocean-colour products: total Chl (3 L4 products, global+Arctic) vs FESOM/REcoM Chl
# (DiaChl+PhyChl); PP vs NPP=NPPn+NPPd. DIATO/MICRO/NANO/PICO have no REcoM counterpart, provided as-is.
if (F) {
    setup <- "cmems"
    path <- file.path("~/work/data/cmems/data")
    cmems_from <- 1998; cmems_to <- 2025 # all 4 products start 1997-09 and end partway through 2026 -- full years only for timstat
    datas <- list("OC-CCI"=list(model="OC-CCI_OCEANCOLOUR_ARC_BGC_L4_MY_009_124", # CNR-GOS, built on ESA OC-CCI v6 (`sensor` attr) via their own CIAO algorithm -- not a GlobColour product
                                path=paste0(path, "/OCEANCOLOUR_ARC_BGC_L4_MY_009_124/cmems_obs-oc_arc_bgc-plankton_my_l4-multi-4km_P1M"),
                                fpattern="<year_from><mon_from><day_from>-<year_to><mon_to><day_to>_cmems_obs-oc_arc_bgc-plankton_my*_l4-multi-4km_P1M.nc",
                                vars="CHL",
                                variant="v202506", # file `product_version`; not stable -- the newest file has "v202311" instead
                                cdo_setgrid=paste0("-setgrid,", path, "/OCEANCOLOUR_ARC_BGC_L4_MY_009_124/cmems_obs-oc_arc_bgc-plankton_my_l4-multi-4km_P1M/griddes_cmems_obs-oc_arc_bgc-plankton_my_l4-multi-4km_P1M.txt")),
                  "GlobColour"=list(model="GlobColour_OCEANCOLOUR_GLO_BGC_L4_MY_009_104",
                                    path=paste0(path, "/OCEANCOLOUR_GLO_BGC_L4_MY_009_104/cmems_obs-oc_glo_bgc-plankton_my_l4-multi-4km_P1M"),
                                    fpattern="<year_from><mon_from><day_from>-<year_to><mon_to><day_to>_cmems_obs-oc_glo_bgc-plankton_my*_l4-multi-4km_P1M.nc",
                                    vars=c("CHL", "DIATO", "MICRO", "NANO", "PICO"),
                                    variant="v2019.0"), # file's own `software_version` (GlobColour processor) at this product's 1997 start; drifts over time (e.g. "2022.2" by 2026), no `product_version` attribute exists
                  "GlobColour"=list(model="GlobColour_OCEANCOLOUR_GLO_BGC_L4_MY_009_104",
                                    path=paste0(path, "/OCEANCOLOUR_GLO_BGC_L4_MY_009_104/cmems_obs-oc_glo_bgc-pp_my_l4-multi-4km_P1M"),
                                    fpattern="<year_from><mon_from><day_from>-<year_to><mon_to><day_to>_cmems_obs-oc_glo_bgc-pp_my*_l4-multi-4km_P1M.nc",
                                    vars="PP",
                                    variant="v2019.0"), # same caveat as the plankton product above
                  "ESA CCI"=list(model="ESA-CCI_OCEANCOLOUR_GLO_BGC_L4_MY_009_108",
                                 path=paste0(path, "/OCEANCOLOUR_GLO_BGC_L4_MY_009_108/c3s_obs-oc_glo_bgc-plankton_my_l4-multi-4km_P1M"),
                                 fpattern="<year_from><mon_from><day_from>-<year_to><mon_to><day_to>_c3s_obs-oc_glo_bgc-plankton_my*_l4-multi-4km_P1M.nc",
                                 vars="CHL",
                                 variant="v5")) # file `product_version`; stable across the whole series, unlike the other 3 products above
    for (di in seq_along(datas)) { # 2D (surface); timmean_fldmean kept to just "_ymon" (no plain timmean_fldmean/yseasmean_fldmean)
        d <- datas[[di]]
        if (names(datas)[di] == "OC-CCI") {
            modes <- list(timmean = list(mode="timmean", cdo_post=paste("-remapycon,r720x360", d$cdo_setgrid), env=list(REMAP_AREA_MIN="0.5"), grid="r720x360"), # gappy curvilinear data
                          ymonmean = list(mode="ymonmean", cdo_post=paste("-remapycon,r720x360", d$cdo_setgrid), env=list(REMAP_AREA_MIN="0.5"), grid="r720x360"), # gappy curvilinear data
                          timmean_zonmean = list(mode="zonmean", mode_args="zonal_1", cdo_pre=paste0(d$cdo_setgrid, " -timmean")),
                          ymonmean_zonmean = list(mode="zonmean", mode_args="zonal_1", cdo_pre=paste0(d$cdo_setgrid, " -ymonmean")),
                          ymonmean_fldmean = list(mode="fldmean", cdo_pre=paste0(d$cdo_setgrid, " -ymonmean")))
            reccap2_mask <- list( # OC-CCI's own Arctic curvilinear grid
                "reccap2-atlantic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_cmems_arc_4km_open_ocean_1_atlantic.nc",
                "reccap2-pacific"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_cmems_arc_4km_open_ocean_2_pacific.nc",
                "reccap2-indian"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_cmems_arc_4km_open_ocean_3_indian.nc",
                "reccap2-arctic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_cmems_arc_4km_open_ocean_4_arctic.nc",
                "reccap2-southern"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_cmems_arc_4km_open_ocean_5_southern.nc")
            g19_mask <- list(
                "g19-NH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_cmems_arc_4km_bio23_5_1.nc",
                "g19-NH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_cmems_arc_4km_bio23_5_2.nc",
                "g19-EQU"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_cmems_arc_4km_bio23_5_3.nc",
                "g19-SH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_cmems_arc_4km_bio23_5_4.nc",
                "g19-SH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_cmems_arc_4km_bio23_5_5.nc")
            modes <- add_region_masks(modes, reccap2_mask, g19_mask)
        } else {
            modes <- list(timmean = list(mode="timmean"),
                          ymonmean = list(mode="ymonmean"),
                          timmean_zonmean = list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
                          ymonmean_zonmean = list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
                          ymonmean_fldmean = list(mode="fldmean", cdo_pre="-ymonmean"))
            reccap2_mask <- list( # shared GlobColour/ESA-CCI global 4km grid
                "reccap2-atlantic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_cmems_glo_4km_open_ocean_1_atlantic.nc",
                "reccap2-pacific"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_cmems_glo_4km_open_ocean_2_pacific.nc",
                "reccap2-indian"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_cmems_glo_4km_open_ocean_3_indian.nc",
                "reccap2-arctic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_cmems_glo_4km_open_ocean_4_arctic.nc",
                "reccap2-southern"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_cmems_glo_4km_open_ocean_5_southern.nc")
            g19_mask <- list(
                "g19-NH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20220620_cmems_obs-oc_glo_bgc-plankton_my_l4-gapfree-multi-4km_P1D_globcolour_bio23_5_1.nc",
                "g19-NH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20220620_cmems_obs-oc_glo_bgc-plankton_my_l4-gapfree-multi-4km_P1D_globcolour_bio23_5_2.nc",
                "g19-EQU"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20220620_cmems_obs-oc_glo_bgc-plankton_my_l4-gapfree-multi-4km_P1D_globcolour_bio23_5_3.nc",
                "g19-SH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20220620_cmems_obs-oc_glo_bgc-plankton_my_l4-gapfree-multi-4km_P1D_globcolour_bio23_5_4.nc",
                "g19-SH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20220620_cmems_obs-oc_glo_bgc-plankton_my_l4-gapfree-multi-4km_P1D_globcolour_bio23_5_5.nc")
            modes <- add_region_masks(modes, reccap2_mask, g19_mask)
        }
        for (var in d$vars) {
            mode_keys <- names(modes)
            for (mode_i in seq_along(modes)) {
                m <- modes[[mode_i]]; mode_name <- if (is.null(m$mode_name)) mode_keys[mode_i] else m$mode_name
                tmp <- list(setup=setup,
                            pathin=d$path, fpattern=d$fpattern, from=cmems_from, to=cmems_to,
                            varnamein=var, model=d$model, variant=d$variant, grid=m$grid,
                            mode=m$mode, mode_name=mode_name, area=m$area, mode_args=m$mode_args, cdo_pre=m$cdo_pre, cdo_post=m$cdo_post, env=m$env,
                            pathout=pathout)
                jobs <- c(jobs, list(tmp))
            } # for mode_name
        } # for var
    } # for di
} # if (F)

# de_boyer_montegut_etal_2023 -- vs FESOM/REcoM MLD3
if (F) {
    setup <- "de_boyer_montegut_etal_2023"
    variant <- "v2023"
    path <- file.path("~/work/data/de_boyer_montegut_etal_2023/data/v2023")
    fpattern <- "mld_dr003_ref10m_v2023.nc"
    # broken time dim (0000-00-00) -> set to 1970-2021 clim mean. `cdo_pre` (incl. this `settaxis`) only
    # runs *after* post.r's own `-select` already merged the job's matched input file(s) -- fine here only
    # because `fpattern` matches exactly 1 static file (nothing for `-select` to need a real time axis to
    # merge in the first place); the same pattern on a *multi*-file job would silently merge down to 1 file
    # (`-select` collapses several files that all still look like "the same" undated timestep) -- see
    # ocean_productivity's own files, further below, which hit exactly this and fix it by giving each raw
    # file a real time axis *before* it ever reaches post.r's job engine
    settaxis <- format(mean(seq.POSIXt(from=as.POSIXct("1970-1-1", tz="UTC"), to=as.POSIXct("2021-12-31", tz="UTC"), length.out=2)), "%Y-%m-%d")
    settaxis <- paste0("-settaxis,", settaxis, ",00:00:00,1mon")
    modes <- list("timmean"          = list(mode="timmean", cdo_pre=settaxis),
                  "ymonmean"         = list(mode="ymonmean", cdo_pre=settaxis),
                  "timmean_zonmean"  = list(mode="zonmean", cdo_pre=paste0("-timmean ", settaxis)),
                  "ymonmean_zonmean" = list(mode="zonmean", cdo_pre=paste("-ymonmean", settaxis)))
    mode_keys <- names(modes)
    for (mode_i in seq_along(modes)) {
        m <- modes[[mode_i]]; mode_name <- if (is.null(m$mode_name)) mode_keys[mode_i] else m$mode_name
        tmp <- list(setup=setup, variant=variant,
                    pathin=path, fpattern=fpattern,
                    varnamein="mld_dr003",
                    mode=m$mode, mode_name=mode_name, area=m$area, mode_args=m$mode_args, cdo_pre=m$cdo_pre,
                    pathout=pathout)
        jobs <- c(jobs, list(tmp))
    } # for mode_name
} # if (F)

# glodap -- vs FESOM/REcoM
if (F) {
    setup <- "glodap"
    variant <- "v2.2016b"
    path <- file.path("~/work/data/glodap")
    # glodap does not have depths properly set (33 woa standard levels)
    depths_woa33_m <- c(0, 10, 20, 30, 50, 75, 100, 125, 150, 200, 250, 300, 400, 500, 600, 700, 800, 900, 1000, 1100, 1200, 1300,
                        1400, 1500, 1750, 2000, 2500, 3000, 3500, 4000, 4500, 5000, 5500)
    levels_wanted <- match(depths_wanted_m, depths_woa33_m)
    if (anyNA(levels_wanted)) stop("did not find all `depths_wanted_m` = ", paste(depths_wanted_m, collapse=","))
    levels_wanted <- depths_woa33_m[levels_wanted]
    sellevel <- paste0("-sellevel,", paste(levels_wanted, collapse=","))
    # no time dim at all (a plain depth/lat/lon climatology) -- tag it with a representative 1972-2013 clim-mean
    # date. `cdo_pre` (incl. this `settaxis`) only runs *after* post.r's own `-select` already merged the
    # job's matched input file(s) -- fine here only because each `vars[[...]]$fpattern` below is a single
    # static file per job (1 file per variable, not a multi-file glob); see the de_boyer_montegut_etal_2023
    # block above and ocean_productivity further below for what goes wrong (and the fix) when it's not
    settaxis <- format(mean(seq.POSIXt(from=as.POSIXct("1972-1-1", tz="UTC"), to=as.POSIXct("2013-12-31", tz="UTC"), length.out=2)), "%Y-%m-%d")
    settaxis <- paste0("-settaxis,", settaxis)
    if (F) { # µmol kg-1
        model <- "mumol_kg-1"
        fzaxis <- list.files(paste0(path, "/data/GLODAPv2.2016b"), pattern="GLODAPv2.2016b_zaxis_33.txt", full.names=T)
        if (length(fzaxis) == 0) stop("could not find glodap zaxis")
        setzaxis <- paste0("-setzaxis,", fzaxis)
        vars <- list("NO3"     =list(path=paste0(path, "/data/GLODAPv2.2016b"), fpattern="GLODAPv2.2016b.NO3.nc", varnamein="NO3"),
                     "PI_TCO2" =list(path=paste0(path, "/data/GLODAPv2.2016b"), fpattern="GLODAPv2.2016b.PI_TCO2.nc", varnamein="PI_TCO2"),
                     "PO4"     =list(path=paste0(path, "/data/GLODAPv2.2016b"), fpattern="GLODAPv2.2016b.PO4.nc", varnamein="PO4"),
                     "TAlk"    =list(path=paste0(path, "/data/GLODAPv2.2016b"), fpattern="GLODAPv2.2016b.TAlk.nc", varnamein="TAlk"),
                     "oxygen"  =list(path=paste0(path, "/data/GLODAPv2.2016b"), fpattern="GLODAPv2.2016b.oxygen.nc", varnamein="oxygen"),
                     "silicate"=list(path=paste0(path, "/data/GLODAPv2.2016b"), fpattern="GLODAPv2.2016b.silicate.nc", varnamein="silicate"))
    } else if (T) { # mmol m-3 based on in-situ density
        model <- "mmol_m-3_in-situ"
        setzaxis <- "" # already applied
        vars <- list("NO3"     =list(path=paste0(path, "/post/GLODAPv2.2016b"), fpattern="GLODAPv2.2016b.NO3_mmol_m-3.nc", varnamein="NO3"),
                     "PI_TCO2" =list(path=paste0(path, "/post/GLODAPv2.2016b"), fpattern="GLODAPv2.2016b.PI_TCO2_mmol_m-3.nc", varnamein="PI_TCO2"),
                     "PO4"     =list(path=paste0(path, "/post/GLODAPv2.2016b"), fpattern="GLODAPv2.2016b.PO4_mmol_m-3.nc", varnamein="PO4"),
                     "TAlk"    =list(path=paste0(path, "/post/GLODAPv2.2016b"), fpattern="GLODAPv2.2016b.TAlk_mmol_m-3.nc", varnamein="TAlk"),
                     "oxygen"  =list(path=paste0(path, "/post/GLODAPv2.2016b"), fpattern="GLODAPv2.2016b.oxygen_mmol_m-3.nc", varnamein="oxygen"),
                     "silicate"=list(path=paste0(path, "/post/GLODAPv2.2016b"), fpattern="GLODAPv2.2016b.silicate_mmol_m-3.nc", varnamein="silicate"))
    } else if (F) { # mmol m-3 based on potential density
        model <- "mmol_m-3_pot"
        setzaxis <- "" # already applied
        vars <- list("NO3"     =list(path=paste0(path, "/post/GLODAPv2.2016b"), fpattern="GLODAPv2.2016b.NO3_mmol_m-3.nc", varnamein="NO3_rho_pot", varnameout="NO3"),
                     "PI_TCO2" =list(path=paste0(path, "/post/GLODAPv2.2016b"), fpattern="GLODAPv2.2016b.PI_TCO2_mmol_m-3.nc", varnamein="PI_TCO2_rho_pot", varnameout="PI_TCO2"),
                     "PO4"     =list(path=paste0(path, "/post/GLODAPv2.2016b"), fpattern="GLODAPv2.2016b.PO4_mmol_m-3.nc", varnamein="PO4_rho_pot", varnameout="PO4"),
                     "TAlk"    =list(path=paste0(path, "/post/GLODAPv2.2016b"), fpattern="GLODAPv2.2016b.TAlk_mmol_m-3.nc", varnamein="TAlk_rho_pot", varnameout="TAlk"),
                     "oxygen"  =list(path=paste0(path, "/post/GLODAPv2.2016b"), fpattern="GLODAPv2.2016b.oxygen_mmol_m-3.nc", varnamein="oxygen_rho_pot", varnameout="oxygen"),
                     "silicate"=list(path=paste0(path, "/post/GLODAPv2.2016b"), fpattern="GLODAPv2.2016b.silicate_mmol_m-3.nc", varnamein="silicate_rho_pot", varnameout="silicate"))
    }
    fsin <- file.path(sapply(vars, "[[", "path"), sapply(vars, "[[", "fpattern"))
    if (!all(file.exists(fsin))) stop("did not find all files: ", paste(fsin[!file.exists(fsin)], collapse=", "))
    modes <- list(timmean_fldmean = list(mode="fldmean", cdo_pre=paste0(setzaxis, " ", settaxis)),
                  timmean = list(mode="timmean", cdo_pre=paste0(sellevel, " ", setzaxis, " ", settaxis)),
                  timmean_zonmean = list(mode="zonmean", cdo_pre=paste0(setzaxis, " ", settaxis)))
    reccap2_mask <- list( # glodap's own grid (lon from 20.5) -- reccap2 side only exists at v20220620
        "reccap2-atlantic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20220620_GLODAPv2.2016b_open_ocean_1_atlantic.nc",
        "reccap2-pacific"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20220620_GLODAPv2.2016b_open_ocean_2_pacific.nc",
        "reccap2-indian"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20220620_GLODAPv2.2016b_open_ocean_3_indian.nc",
        "reccap2-arctic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20220620_GLODAPv2.2016b_open_ocean_4_arctic.nc",
        "reccap2-southern"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20220620_GLODAPv2.2016b_open_ocean_5_southern.nc")
    g19_mask <- list(
        "g19-NH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_GLODAPv2.2016b_bio23_5_1.nc",
        "g19-NH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_GLODAPv2.2016b_bio23_5_2.nc",
        "g19-EQU"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_GLODAPv2.2016b_bio23_5_3.nc",
        "g19-SH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_GLODAPv2.2016b_bio23_5_4.nc",
        "g19-SH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_GLODAPv2.2016b_bio23_5_5.nc")
    modes <- add_region_masks(modes, reccap2_mask, g19_mask)
    for (vi in seq_along(vars)) {
        v <- vars[[vi]]
        mode_keys <- names(modes)
        for (mode_i in seq_along(modes)) {
            m <- modes[[mode_i]]; mode_name <- if (is.null(m$mode_name)) mode_keys[mode_i] else m$mode_name
            tmp <- list(setup=setup, model=model, variant=variant,
                        pathin=v$path, fpattern=v$fpattern,
                        varnamein=v$varnamein, varnameout=v$varnameout,
                        mode=m$mode, mode_name=mode_name, area=m$area, mode_args=m$mode_args, cdo_pre=m$cdo_pre,
                        pathout=pathout)
            jobs <- c(jobs, list(tmp))
        } # for mode_name
    } # for vi
} # if (F)

# gregor_and_fay_2021 -- vs FESOM/REcoM CO2f (fgco2), pCO2s (spco2); 2D -- no timmean_fldmean
if (F) {
    setup <- "gregor_and_fay_2021"
    variant <- "v2021.04.03_5482547"
    path <- file.path("~/work/data/gregor_and_fay_2021/data")
    gregor_vars <- list(
        list(fpattern=paste0(variant, "/SeaFlux_v2021.04_fgco2_1990-2019_ensmean_exclude_wind_NCEP.nc"), varnamein="fgco2"),
        list(fpattern=paste0(variant, "/SeaFlux_v2021.04_spco2_SOCOM_unfilled_ensmean_1982-2019.nc"), varnamein="spco2")
    )
    modes <- list(timmean = list(mode="timmean"),
                  ymonmean = list(mode="ymonmean"),
                  timmean_zonmean = list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
                  ymonmean_zonmean = list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"))
    for (v in gregor_vars) {
        mode_keys <- names(modes)
        for (mode_i in seq_along(modes)) {
            m <- modes[[mode_i]]; mode_name <- if (is.null(m$mode_name)) mode_keys[mode_i] else m$mode_name
            tmp <- list(setup=setup, variant=variant,
                        pathin=path, fpattern=v$fpattern,
                        varnamein=v$varnamein,
                        mode=m$mode, mode_name=mode_name, area=m$area, mode_args=m$mode_args, cdo_pre=m$cdo_pre,
                        pathout=pathout)
            jobs <- c(jobs, list(tmp))
        } # for mode_name
    } # for v
} # if (F)

# huang_etal_2022 -- vs FESOM/REcoM DFe. dFe_RF_annual (already time-mean) for timmean/timmean_zonmean/timmean_fldmean;
# dFe_RF (monthly) for ymonmean/ymonmean_zonmean/ymonmean_fldmean
if (F) { # done; flip to T for a rerun
    setup <- "huang_etal_2022"
    variant <- "Huang2021" # the file's own embedded tag (dataset name's "2022" is the publication year, not this)
    path <- file.path("~/work/data/huang_etal_2022/data")
    fsin <- list.files(path, pattern="Monthly_dFe_Huang2021.nc", full.names=T)
    if (length(fsin) != 1) stop("so far only 1 file known")
    fpattern <- basename(fsin)
    lev <- cdo_match_levels(fsin, depths_wanted_m) # own non-standard 31-level axis (shallowest = 11 m, not 0 m)
    modes <- list(timmean_fldmean = list(mode="fldmean", varnamein="dFe_RF_annual"),
                  ymonmean_fldmean = list(mode="fldmean", cdo_pre="-ymonmean", varnamein="dFe_RF"),
                  timmean = list(mode="select", varnamein="dFe_RF_annual"),
                  ymonmean = list(mode="ymonmean", varnamein="dFe_RF"),
                  timmean_zonmean = list(mode="zonmean", mode_args="zonal_1", varnamein="dFe_RF_annual"),
                  ymonmean_zonmean = list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean", varnamein="dFe_RF"))
    reccap2_mask <- list(
        "reccap2-atlantic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_huang_etal_2022_open_ocean_1_atlantic.nc",
        "reccap2-pacific"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_huang_etal_2022_open_ocean_2_pacific.nc",
        "reccap2-indian"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_huang_etal_2022_open_ocean_3_indian.nc",
        "reccap2-arctic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_huang_etal_2022_open_ocean_4_arctic.nc",
        "reccap2-southern"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_huang_etal_2022_open_ocean_5_southern.nc")
    g19_mask <- list(
        "g19-NH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_huang_etal_2022_bio23_5_1.nc",
        "g19-NH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_huang_etal_2022_bio23_5_2.nc",
        "g19-EQU"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_huang_etal_2022_bio23_5_3.nc",
        "g19-SH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_huang_etal_2022_bio23_5_4.nc",
        "g19-SH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_huang_etal_2022_bio23_5_5.nc")
    modes <- add_region_masks(modes, reccap2_mask, g19_mask)
    mode_keys <- names(modes)
    for (mode_i in seq_along(modes)) {
        m <- modes[[mode_i]]; mode_name <- if (is.null(m$mode_name)) mode_keys[mode_i] else m$mode_name
        tmp <- list(setup=setup, variant=variant,
                    pathin=path, fpattern=fpattern,
                    varnamein=m$varnamein, varnameout="dFe",
                    mode=m$mode, mode_name=mode_name, area=m$area, mode_args=m$mode_args, cdo_pre=m$cdo_pre,
                    level=if (any(mode_name == c("timmean_fldmean", "ymonmean_fldmean", "timmean_zonmean", "ymonmean_zonmean"))) NULL else lev,
                    pathout=pathout)
        jobs <- c(jobs, list(tmp))
    } # for mode_name
} # if (F)

# johnson_etal_2013 -- vs FESOM/REcoM DiaChl+PhyChl=Chl (Southern Ocean, south of 30S). 2 sensors
# (aqua=MODIS-Aqua, seawifs=SeaWiFS), kept separate. Both start mid-year (aqua 2002-07, seawifs 1997-09)
# -- full years only for timstat, i.e. aqua 2003-2011, seawifs 1998-2010. NB: seawifs is also missing its
# 2008-02, 2008-03 and 2009-05 files (real AODN gap) -- post.r's completeness check `stop()`s on this job.
if (F) {
    setup <- "johnson_etal_2013"
    variant <- "v2013.1" # file's own (outer, stable) `processing_version`
    path <- file.path("~/work/data/johnson_etal_2013/raw/1m")
    johnson_vars <- list( # `model=` disambiguates aqua/seawifs in post.r's auto `fout` (both share varnamein="chlorophyll")
        list(model="aqua_chl", fpattern="aqua/A<year_from><doy_from><year_to><doy_to>.L3m_MO_SO_Chl_9km.Johnson_SO_Chl.nc", from=2003, to=2011), # full years
        list(model="seawifs_chl", fpattern="seawifs/S<year_from><doy_from><year_to><doy_to>.L3m_MO_SO_Chl_9km.Johnson_SO_Chl.nc", from=1998, to=2010) # full years
    )
    modes <- list(timmean = list(mode="timmean"),
                  ymonmean = list(mode="ymonmean"),
                  timmean_zonmean = list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
                  ymonmean_zonmean = list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
                  ymonmean_fldmean = list(mode="fldmean", cdo_pre="-ymonmean"))
    reccap2_mask <- list(
        "reccap2-atlantic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_johnson_etal_2013_open_ocean_1_atlantic.nc",
        "reccap2-pacific"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_johnson_etal_2013_open_ocean_2_pacific.nc",
        "reccap2-indian"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_johnson_etal_2013_open_ocean_3_indian.nc",
        "reccap2-arctic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_johnson_etal_2013_open_ocean_4_arctic.nc",
        "reccap2-southern"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_johnson_etal_2013_open_ocean_5_southern.nc")
    g19_mask <- list(
        "g19-NH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_johnson_etal_2013_bio23_5_1.nc",
        "g19-NH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_johnson_etal_2013_bio23_5_2.nc",
        "g19-EQU"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_johnson_etal_2013_bio23_5_3.nc",
        "g19-SH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_johnson_etal_2013_bio23_5_4.nc",
        "g19-SH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_johnson_etal_2013_bio23_5_5.nc")
    modes <- add_region_masks(modes, reccap2_mask, g19_mask)
    for (v in johnson_vars) {
        mode_keys <- names(modes)
        for (mode_i in seq_along(modes)) {
            m <- modes[[mode_i]]; mode_name <- if (is.null(m$mode_name)) mode_keys[mode_i] else m$mode_name
            tmp <- list(setup=setup, model=v$model, variant=variant,
                        pathin=path, fpattern=v$fpattern, from=v$from, to=v$to,
                        varnamein="chlorophyll",
                        mode=m$mode, mode_name=mode_name, area=m$area, mode_args=m$mode_args, cdo_pre=m$cdo_pre,
                        pathout=pathout)
            jobs <- c(jobs, list(tmp))
        } # for mode_name
    } # for v
} # if (F)

# keppler_etal_2020 -- vs FESOM/REcoM DIC (2nd, independent DIC climatology besides glodap)
# todo: convert µmol kg-1 --> mmol m-3; --> not possible: no T/S/rho given
if (F) {
    setup <- "keppler_etal_2020"
    variant <- "v2020"
    path <- file.path("~/work/data/keppler_etal_2020/data/v2020")
    fpattern <- "MOBO-DIC_MPIM_monthly_clim.nc"
    lev <- cdo_match_levels(file.path(path, fpattern), depths_wanted_m)
    modes <- list(timmean_fldmean = list(mode="fldmean", cdo_pre="-timmean"),
                  ymonmean_fldmean = list(mode="fldmean", cdo_pre="-ymonmean"),
                  timmean = list(mode="timmean"),
                  ymonmean = list(mode="ymonmean"),
                  timmean_zonmean = list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
                  ymonmean_zonmean = list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"))
    reccap2_mask <- list(
        "reccap2-atlantic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_keppler_etal_2020_open_ocean_1_atlantic.nc",
        "reccap2-pacific"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_keppler_etal_2020_open_ocean_2_pacific.nc",
        "reccap2-indian"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_keppler_etal_2020_open_ocean_3_indian.nc",
        "reccap2-arctic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_keppler_etal_2020_open_ocean_4_arctic.nc",
        "reccap2-southern"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_keppler_etal_2020_open_ocean_5_southern.nc")
    g19_mask <- list(
        "g19-NH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_keppler_etal_2020_bio23_5_1.nc",
        "g19-NH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_keppler_etal_2020_bio23_5_2.nc",
        "g19-EQU"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_keppler_etal_2020_bio23_5_3.nc",
        "g19-SH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_keppler_etal_2020_bio23_5_4.nc",
        "g19-SH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_keppler_etal_2020_bio23_5_5.nc")
    modes <- add_region_masks(modes, reccap2_mask, g19_mask)
    mode_keys <- names(modes)
    for (mode_i in seq_along(modes)) {
        m <- modes[[mode_i]]; mode_name <- if (is.null(m$mode_name)) mode_keys[mode_i] else m$mode_name
        tmp <- list(setup=setup, variant=variant,
                    pathin=path, fpattern=fpattern,
                    varnamein="DIC",
                    mode=m$mode, mode_name=mode_name, area=m$area, mode_args=m$mode_args, cdo_pre=m$cdo_pre,
                    level=if (any(mode_name == c("timmean_fldmean", "ymonmean_fldmean", "timmean_zonmean", "ymonmean_zonmean"))) NULL else lev,
                    pathout=pathout)
        jobs <- c(jobs, list(tmp))
    } # for mode_name
} # if (F)

# lewis_etal_2022 -- vs FESOM/REcoM DiaChl+PhyChl=Chl (Arctic). 2 sensors (A=MODIS/Aqua 2003-2021,
# S=SeaWiFS 1998-2007), kept separate. Curvilinear grid has no cell bounds -- `-setgrid,<griddes>` fixes it.
if (F) {
    setup <- "lewis_etal_2022"
    variant <- "version1"
    path <- file.path("~/work/data/lewis_etal_2022/data/version1")
    griddes <- paste0(path, "/griddes.nc")
    lewis_vars <- list( # 2D (surface chl); timmean_fldmean kept to just "_ymon" (no plain timmean_fldmean/yseasmean_fldmean)
        list(model="A_arctic_chlor_a", fpattern="A<year>_arctic.L3m_8D_CHL.AOReg.emp.nc", from=2003, to=2021), # full years
        list(model="S_arctic_chlor_a", fpattern="S<year>_arctic.L3m_8D_CHL.AOReg.emp.nc", from=1998, to=2007) # full years
    )
    modes <- list(timmean = list(mode="timmean", cdo_post=paste0("-remapycon,r720x360 -setgrid,", griddes), env=list(REMAP_AREA_MIN="0.5"), grid="r720x360"), # gappy curvilinear data
                  ymonmean = list(mode="ymonmean", cdo_post=paste0("-remapycon,r720x360 -setgrid,", griddes), env=list(REMAP_AREA_MIN="0.5"), grid="r720x360"), # gappy curvilinear data
                  timmean_zonmean = list(mode="zonmean", mode_args="zonal_1", cdo_pre=paste0("-timmean -setgrid,", griddes)),
                  ymonmean_zonmean = list(mode="zonmean", mode_args="zonal_1", cdo_pre=paste0("-ymonmean -setgrid,", griddes)),
                  ymonmean_fldmean = list(mode="fldmean", cdo_pre=paste0("-ymonmean -setgrid,", griddes)))
    reccap2_mask <- list( # Arctic curvilinear grid
        "reccap2-atlantic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_lewis_etal_2022_open_ocean_1_atlantic.nc",
        "reccap2-pacific"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_lewis_etal_2022_open_ocean_2_pacific.nc",
        "reccap2-indian"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_lewis_etal_2022_open_ocean_3_indian.nc",
        "reccap2-arctic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_lewis_etal_2022_open_ocean_4_arctic.nc",
        "reccap2-southern"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_lewis_etal_2022_open_ocean_5_southern.nc")
    g19_mask <- list(
        "g19-NH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_lewis_etal_2022_bio23_5_1.nc",
        "g19-NH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_lewis_etal_2022_bio23_5_2.nc",
        "g19-EQU"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_lewis_etal_2022_bio23_5_3.nc",
        "g19-SH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_lewis_etal_2022_bio23_5_4.nc",
        "g19-SH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_lewis_etal_2022_bio23_5_5.nc")
    modes <- add_region_masks(modes, reccap2_mask, g19_mask)
    for (v in lewis_vars) { # `model=` disambiguates A/S in post.r's auto `fout` (both share varnamein="chlor_a")
        mode_keys <- names(modes)
        for (mode_i in seq_along(modes)) {
            m <- modes[[mode_i]]; mode_name <- if (is.null(m$mode_name)) mode_keys[mode_i] else m$mode_name
            tmp <- list(setup=setup, model=v$model, variant=variant,
                        pathin=path, fpattern=v$fpattern, from=v$from, to=v$to,
                        varnamein="chlor_a", grid=m$grid,
                        mode=m$mode, mode_name=mode_name, area=m$area, mode_args=m$mode_args, cdo_pre=m$cdo_pre, cdo_post=m$cdo_post, env=m$env,
                        pathout=pathout)
            jobs <- c(jobs, list(tmp))
        } # for mode_name
    } # for v
} # if (F)

# nsidc -- hemispheric scalar sea ice area/extent time series. vs FESOM/REcoM a_ice. Data starts 1978-10/11
# and is still ongoing (through 2026) -- both partial, so full years only for timstat (1979-2025); `fpattern`
# is a single static (year-less) file covering the whole series, so `from`/`to` can't be derived from (or
# used to pick between) files the way the other datasets' year-matching `fpattern`s do -- but post.r still
# accepts them here (both given, nothing to derive) and applies them as a `-select,...,year=from/to` filter
# on that one file's own time axis, same mechanism as the other datasets.
if (F) {
    setup <- "nsidc"
    variant <- "v4.0"
    path <- file.path("~/work/data/nsidc/G02135/post/v4.0")
    nsidc_from <- 1979; nsidc_to <- 2025 # full years
    modes <- list(list(mode_name="ymonmean_fldint", mode="ymonmean")) # input is already fldint
    for (hem in c("N", "S")) {
        nsidc_vars <- list(
            list(fpattern=paste0(hem, "_seaice_area_monthly_v4.0.nc"), varnamein=paste0("siarea", tolower(hem))),
            list(fpattern=paste0(hem, "_seaice_extent_daily_v4.0.nc"), varnamein=paste0("siextent", tolower(hem)))
        )
        for (v in nsidc_vars) {
            for (m in modes) {
                tmp <- list(setup=setup, variant=variant,
                            pathin=path, fpattern=v$fpattern, from=nsidc_from, to=nsidc_to,
                            varnamein=v$varnamein,
                            mode=m$mode, mode_name=m$mode_name,
                            pathout=pathout)
                jobs <- c(jobs, list(tmp))
            } # for m
        } # for v
    } # for hem
} # if (F)

# ocean_productivity -- Oregon State global monthly net primary production (NPP): 3 sensors (modis
# 2002-2024, seawifs 1997-2010, viirs 2012-2024) x 4 algorithms (vgpm, eppley, cbpm, cafe) = 12 products, vs
# FESOM/REcoM NPP=NPPn+NPPd (same "mgC m-2 day-1" units as glodap's PP comparison via cmems
if (F) {
    setup <- "ocean_productivity"
    path <- "~/work/data/ocean_productivity/raw"
    path_post <- "~/work/data/ocean_productivity/post" # ~/work/data/ocean_productivity/post.r's own per-sensor ensmean-over-algorithms output
    griddes <- "~/work/data/ocean_productivity/griddes.txt"
    cdo_setmissval <- "-setmissval,-9999" # applies to all
    datas <- list(
        "modis_vgpm"=list(model="modis_vgpm", path=file.path(path, "modis", "vgpm"), fpattern="vgpm.<year><doy>.nc", variant="r2022", from=2003, to=2023), # full years only
        "modis_eppley"=list(model="modis_eppley", path=file.path(path, "modis", "eppley"), fpattern="eppley.<year><doy>.nc", variant="r2022", from=2003, to=2023),
        "modis_cbpm"=list(model="modis_cbpm", path=file.path(path, "modis", "cbpm"), fpattern="cbpm.<year><doy>.nc", variant="r2022", from=2003, to=2021),
        "modis_cafe"=list(model="modis_cafe", path=file.path(path, "modis", "cafe"), fpattern="cafe.<year><doy>.nc", variant="r2022", from=2003, to=2023),
        "modis_ens"=list(model="modis_ens", path=file.path(path_post, "modis"), fpattern="ens_vgpm_eppley_cbpm_cafe.<year><doy>.nc", variant="ens", from=2003, to=2023),
        "seawifs_vgpm"=list(model="seawifs_vgpm", path=file.path(path, "seawifs", "vgpm"), fpattern="vgpm.<year><doy>.nc", variant="r2022", from=1998, to=2007),
        "seawifs_eppley"=list(model="seawifs_eppley", path=file.path(path, "seawifs", "eppley"), fpattern="eppley.<year><doy>.nc", variant="r2014", from=1998, to=2007),
        "seawifs_cbpm"=list(model="seawifs_cbpm", path=file.path(path, "seawifs", "cbpm"), fpattern="cbpm.<year><doy>.nc", variant="r2022", from=1998, to=2007),
        "seawifs_cafe"=list(model="seawifs_cafe", path=file.path(path, "seawifs", "cafe"), fpattern="cafe.<year><doy>.nc", variant="r2022", from=1998, to=2007),
        "seawifs_ens"=list(model="seawifs_ens", path=file.path(path_post, "seawifs"), fpattern="ens_vgpm_eppley_cbpm_cafe.<year><doy>.nc", variant="ens", from=1998, to=2007),
        "viirs_vgpm"=list(model="viirs_vgpm", path=file.path(path, "viirs", "vgpm"), fpattern="vgpm.<year><doy>.nc", variant="r2022", from=2012, to=2023),
        "viirs_eppley"=list(model="viirs_eppley", path=file.path(path, "viirs", "eppley"), fpattern="eppley.<year><doy>.nc", variant="r2022", from=2012, to=2023),
        "viirs_cbpm"=list(model="viirs_cbpm", path=file.path(path, "viirs", "cbpm"), fpattern="cbpm.<year><doy>.nc", variant="r2022", from=2012, to=2023),
        "viirs_cafe"=list(model="viirs_cafe", path=file.path(path, "viirs", "cafe"), fpattern="cafe.<year><doy>.nc", variant="r2022", from=2012, to=2023),
        "viirs_ens"=list(model="viirs_ens", path=file.path(path_post, "viirs"), fpattern="ens_vgpm_eppley_cbpm_cafe.<year><doy>.nc", variant="ens", from=2012, to=2023))

    reccap2_mask <- list( # shared grid across all sensor/algorithm products
        "reccap2-atlantic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_ocean_productivity_open_ocean_1_atlantic.nc",
        "reccap2-pacific"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_ocean_productivity_open_ocean_2_pacific.nc",
        "reccap2-indian"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_ocean_productivity_open_ocean_3_indian.nc",
        "reccap2-arctic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_ocean_productivity_open_ocean_4_arctic.nc",
        "reccap2-southern"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_ocean_productivity_open_ocean_5_southern.nc")
    g19_mask <- list(
        "g19-NH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_ocean_productivity_bio23_5_1.nc",
        "g19-NH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_ocean_productivity_bio23_5_2.nc",
        "g19-EQU"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_ocean_productivity_bio23_5_3.nc",
        "g19-SH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_ocean_productivity_bio23_5_4.nc",
        "g19-SH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_ocean_productivity_bio23_5_5.nc")
    for (di in seq_along(datas)) {
        d <- datas[[di]]
        if (grepl("modis", d$model)) cdo_settaxis <- paste0("-settaxis,2002-07-01,00:00:00,1mon")
        if (grepl("seawifs", d$model)) cdo_settaxis <- paste0("-settaxis,1997-10-01,00:00:00,1mon")
        if (grepl("viirs", d$model)) cdo_settaxis <- paste0("-settaxis,2012-01-01,00:00:00,1mon")
        modes <- list(ymonmean_fldmean = list(mode="fldmean", cdo_pre=paste0("-setgrid,", griddes, " -ymonmean ", cdo_settaxis, " ", cdo_setmissval)),
                      timmean      = list(mode="timmean", cdo_pre=paste0("-setgrid,", griddes, " ", cdo_settaxis, " ", cdo_setmissval)),
                      ymonmean     = list(mode="ymonmean", cdo_pre=paste0("-setgrid,", griddes, " ", cdo_settaxis, " ", cdo_setmissval)),
                      timmean_zonmean      = list(mode="zonmean", mode_args="zonal_1", cdo_pre=paste0("-setgrid,", griddes, " -timmean ", cdo_settaxis, " ", cdo_setmissval)),
                      ymonmean_zonmean = list(mode="zonmean", mode_args="zonal_1", cdo_pre=paste0("-setgrid,", griddes, " -ymonmean ", cdo_settaxis, " ", cdo_setmissval)))
        modes <- add_region_masks(modes, reccap2_mask, g19_mask)
        mode_keys <- names(modes)
        for (mode_i in seq_along(modes)) {
            m <- modes[[mode_i]]; mode_name <- if (is.null(m$mode_name)) mode_keys[mode_i] else m$mode_name
            tmp <- list(setup=setup, model=d$model, variant=d$variant,
                        pathin=d$path, fpattern=d$fpattern, from=d$from, to=d$to,
                        varnamein="npp",
                        mode=m$mode, mode_name=mode_name, area=m$area, mode_args=m$mode_args, cdo_pre=m$cdo_pre,
                        pathout=pathout)
            jobs <- c(jobs, list(tmp))
        } # for mode_name
    } # for di
} # if (F)

# steele_etal_2001 -- vs FESOM/REcoM temp, salt. Land cells are literal NaN, not _FillValue -- need
# `-setmissval,nan` or timmean_zonmean/timmean get silently corrupted.
if (F) {
    setup <- "steele_etal_2001"
    variant <- "v3.0" # PHC3.0
    path <- file.path("~/work/data/steele_etal_2001/data")
    fpat_tm <- "phc3.0_annual.nc"; fpat_mon <- "phc3.0_monthly.nc"
    lev <- cdo_match_levels(file.path(path, fpat_tm), depths_wanted_m)
    cdo_missval <- "-setmissval,nan"
    modes <- list(timmean_fldmean = list(mode="fldmean", fpattern=fpat_tm, cdo_pre=cdo_missval),
                  ymonmean_fldmean = list(mode="fldmean", fpattern=fpat_mon, cdo_pre=paste("-ymonmean", cdo_missval)),
                  timmean = list(mode="select", fpattern=fpat_tm, cdo_pre=cdo_missval),
                  ymonmean = list(mode="ymonmean", fpattern=fpat_mon, cdo_pre=cdo_missval),
                  timmean_zonmean = list(mode="zonmean", fpattern=fpat_tm, mode_args="zonal_1", cdo_pre=cdo_missval),
                  ymonmean_zonmean = list(mode="zonmean", fpattern=fpat_mon, mode_args="zonal_1", cdo_pre=paste("-ymonmean", cdo_missval)))
    reccap2_mask <- list( # PHC3.0's own grid (lon from 0.5)
        "reccap2-atlantic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_lon_from_0.5_open_ocean_1_atlantic.nc",
        "reccap2-pacific"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_lon_from_0.5_open_ocean_2_pacific.nc",
        "reccap2-indian"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_lon_from_0.5_open_ocean_3_indian.nc",
        "reccap2-arctic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_lon_from_0.5_open_ocean_4_arctic.nc",
        "reccap2-southern"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_lon_from_0.5_open_ocean_5_southern.nc")
    g19_mask <- list(
        "g19-NH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_dx1_dy1_lon_from_0.5_bio23_5_1.nc",
        "g19-NH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_dx1_dy1_lon_from_0.5_bio23_5_2.nc",
        "g19-EQU"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_dx1_dy1_lon_from_0.5_bio23_5_3.nc",
        "g19-SH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_dx1_dy1_lon_from_0.5_bio23_5_4.nc",
        "g19-SH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_dx1_dy1_lon_from_0.5_bio23_5_5.nc")
    modes <- add_region_masks(modes, reccap2_mask, g19_mask)
    for (var in c("temp", "salt")) {
        mode_keys <- names(modes)
        for (mode_i in seq_along(modes)) {
            m <- modes[[mode_i]]; mode_name <- if (is.null(m$mode_name)) mode_keys[mode_i] else m$mode_name
            tmp <- list(setup=setup, variant=variant,
                        pathin=path, fpattern=m$fpattern,
                        varnamein=var,
                        mode=m$mode, mode_name=mode_name, area=m$area, mode_args=m$mode_args, cdo_pre=m$cdo_pre,
                        level=if (any(mode_name == c("timmean_fldmean", "ymonmean_fldmean", "timmean_zonmean", "ymonmean_zonmean"))) NULL else lev, # timmean_zonmean(_ymon) use every
                        # available depth too, like timmean_fldmean(_ymon) -- `lev`'s `depths_wanted_m`-nearest subset is only meant for the map family (timmean/ymonmean)
                        pathout=pathout)
            jobs <- c(jobs, list(tmp))
        } # for mode_name
    } # for var
} # if (F)

# woa (2023) -- vs FESOM/REcoM temp/salt (2nd climatology besides steele_etal_2001/PHC3.0) and DIN/DSi/O2.
# p (phosphate) and O (percent O2 saturation) have no REcoM counterpart and are skipped.
if (T) {
    setup <- "woa"
    variant <- "v2023"
    path <- "~/work/data/woa/2023/post"
    path_raw <- "~/work/data/woa/2023/data"
    reccap2_mask <- list( # woa23's own grid (lon from -179.5)
        "reccap2-atlantic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_lon_from_-179.5_open_ocean_1_atlantic.nc",
        "reccap2-pacific"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_lon_from_-179.5_open_ocean_2_pacific.nc",
        "reccap2-indian"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_lon_from_-179.5_open_ocean_3_indian.nc",
        "reccap2-arctic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_lon_from_-179.5_open_ocean_4_arctic.nc",
        "reccap2-southern"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_lon_from_-179.5_open_ocean_5_southern.nc")
    g19_mask <- list(
        "g19-NH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_dx1_dy1_lon_from_-179.5_bio23_5_1.nc",
        "g19-NH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_dx1_dy1_lon_from_-179.5_bio23_5_2.nc",
        "g19-EQU"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_dx1_dy1_lon_from_-179.5_bio23_5_3.nc",
        "g19-SH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_dx1_dy1_lon_from_-179.5_bio23_5_4.nc",
        "g19-SH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_dx1_dy1_lon_from_-179.5_bio23_5_5.nc")

    # shared by both unit cases below -- returns the jobs for 1 variable (`name`/`d`); `model` (like
    # glodap's `model`) tags the output filename only for the vars where it's ambiguous (DIN/DSi/O2), left
    # NULL (i.e. omitted) for temp/salt, which have no kg-1/m-3 distinction and are built only once
    add_woa_jobs <- function(name, d, model=NULL) {
        new_jobs <- list()
        if (is.null(d$path_annual)) d$path_annual <- d$path # temp/salt: same `path` as the monthly file
        lev <- cdo_match_levels(paste0(d$path, "/", d$fpattern), depths_wanted_m) # different levels per variable
        has_deep <- !is.null(d$fpattern_annual) # all 5 variables now
        has_seasonal <- !is.null(d$fpattern_seasonal) # temp/salt only
        modes <- list(timmean_fldmean = if (has_deep) list(mode="fldmean", path=d$path_annual, fpattern=d$fpattern_annual) else list(mode="fldmean", cdo_pre="-timmean"),
                      ymonmean_fldmean = list(mode="fldmean", cdo_pre="-ymonmean"),
                      timmean = list(mode="timmean", level=lev),
                      ymonmean = list(mode="ymonmean", level=lev),
                      timmean_zonmean = if (has_deep) list(mode="zonmean", mode_args="zonal_1", path=d$path_annual, fpattern=d$fpattern_annual) else list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
                      ymonmean_zonmean = list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"))
        if (has_seasonal) {
            modes$yseasmean_fldmean <- list(mode="fldmean", fpattern=d$fpattern_seasonal)
            modes$yseasmean_zonmean <- list(mode="zonmean", mode_args="zonal_1", fpattern=d$fpattern_seasonal)
        }
        modes <- add_region_masks(modes, reccap2_mask, g19_mask)
        mode_keys <- names(modes)
        for (mode_i in seq_along(modes)) {
            m <- modes[[mode_i]]; mode_name <- if (is.null(m$mode_name)) mode_keys[mode_i] else m$mode_name
            tmp <- list(setup=setup, model=model, variant=variant,
                        pathin=if (!is.null(m$path)) m$path else d$path, fpattern=if (!is.null(m$fpattern)) m$fpattern else d$fpattern,
                        # `d$var` is "<x>_an" (kg-1 case) or "<x>_an_rho_pot" (m-3 case) -- `varnameout` strips
                        # any "_rho_pot" so both cases keep writing the same "<x>_an" name (distinguished by
                        # `model` in the filename instead, as in the glodap block), matching what
                        # namelist.plot_fesom_recom_eval.r already looks up (varname="n_an" etc.)
                        varnamein=d$var, varnameout=sub("_rho_pot$", "", d$var),
                        mode=m$mode, mode_name=mode_name, area=m$area, mode_args=m$mode_args, cdo_pre=m$cdo_pre,
                        level=m$level,
                        pathout=pathout)
            new_jobs <- c(new_jobs, list(tmp))
        } # for mode_name
        new_jobs
    } # add_woa_jobs

    # temp/salt: no kg-1/m-3 distinction -- built once, outside the unit-case loop below
    jobs <- c(jobs, add_woa_jobs("temp", list(path=path, fpattern="woa23_6522_t_monthly.nc", var="t_an", fpattern_annual="woa23_6522_t00_01.nc", fpattern_seasonal="woa23_6522_t_seasonal.nc")))
    jobs <- c(jobs, add_woa_jobs("salt", list(path=path, fpattern="woa23_6522_s_monthly.nc", var="s_an", fpattern_annual="woa23_6522_s00_01.nc", fpattern_seasonal="woa23_6522_s_seasonal.nc")))

    # DIN/DSi/O2: distinguish kg-1 (WOA's native units) vs m-3 (converted with potential density)
    for (model in c("mumol_kg-1", "mmol_m-3_in-situ", "mmol_m-3_pot")) {
        if (model == "mumol_kg-1") { # original WOA units, no conversion
            datas <- list("DIN"=list(path=path, fpattern="woa23_6522_n_monthly.nc", var="n_an", path_annual=path_raw, fpattern_annual="woa23_all_n00_01.nc"), # nitrate
                          "DSi"=list(path=path, fpattern="woa23_6522_i_monthly.nc", var="i_an", path_annual=path_raw, fpattern_annual="woa23_all_i00_01.nc"), # silicate
                          "O2"=list(path=path, fpattern="woa23_6522_o_monthly.nc", var="o_an", path_annual=path_raw, fpattern_annual="woa23_all_o00_01.nc") # dissolved oxygen
                          #"O2sat"=list(path=path, fpattern="woa23_6522_O_monthly.nc", var="O_an"),
                          #"PO4"=list(path=path, fpattern="woa23_6522_p_monthly.nc", var="p_an")
                          )
        } else if (model == "mmol_m-3_in-situ") { # converted via in-situ density; `path`/`path_annual` are the
            datas <- list("DIN"=list(path=path, fpattern="woa23_6522_n_monthly_mmol_m-3.nc", var="n_an", path_annual=path, fpattern_annual="woa23_6522_n00_01_mmol_m-3.nc"),
                          "DSi"=list(path=path, fpattern="woa23_6522_i_monthly_mmol_m-3.nc", var="i_an", path_annual=path, fpattern_annual="woa23_6522_i00_01_mmol_m-3.nc"),
                          "O2"=list(path=path, fpattern="woa23_6522_o_monthly_mmol_m-3.nc", var="o_an", path_annual=path, fpattern_annual="woa23_6522_o00_01_mmol_m-3.nc"))
        } else if (model == "mmol_m-3_pot") { # converted via potential density; `path`/`path_annual` are the
            datas <- list("DIN"=list(path=path, fpattern="woa23_6522_n_monthly_mmol_m-3.nc", var="n_an_rho_pot", path_annual=path, fpattern_annual="woa23_6522_n00_01_mmol_m-3.nc"),
                          "DSi"=list(path=path, fpattern="woa23_6522_i_monthly_mmol_m-3.nc", var="i_an_rho_pot", path_annual=path, fpattern_annual="woa23_6522_i00_01_mmol_m-3.nc"),
                          "O2"=list(path=path, fpattern="woa23_6522_o_monthly_mmol_m-3.nc", var="o_an_rho_pot", path_annual=path, fpattern_annual="woa23_6522_o00_01_mmol_m-3.nc"))
        }
        for (name in names(datas)) jobs <- c(jobs, add_woa_jobs(name, datas[[name]], model=model))
    } # for model
} # if (T)

message("run `source(\"~/scripts/r/post/post.r\")` ...")
source("~/scripts/r/post/post.r")

