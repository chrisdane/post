# r

rm(list=ls()); graphics.off()

mc_cores <- 8 # run jobs in parallel (shared login node -- stay moderate)
cdo_nthreads <- 2 # per-job cdo thread count; post.r's own auto-default is 0.75*nproc (192 on this 256-core
                  # login node) -- with 8 `mc_cores` in parallel that oversubscribes the node badly enough
                  # for `libgomp: Thread creation failed` to corrupt cdo's state and segfault
force <- F

# which setting
setup <- "AWI-ESM-3-REcoM"
griddes <- "/albedo/work/user/cdanek/mesh/fesom2/core3/griddes_core3_node.nc" # actually not needed due to xios-routed fesom output
reccap2_mask <- list(
    "reccap2-atlantic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_core3_nodes_open_ocean_1_atlantic.nc",
    "reccap2-pacific"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_core3_nodes_open_ocean_2_pacific.nc",
    "reccap2-indian"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_core3_nodes_open_ocean_3_indian.nc",
    "reccap2-arctic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_core3_nodes_open_ocean_4_arctic.nc",
    "reccap2-southern"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_core3_nodes_open_ocean_5_southern.nc"
)
g19_mask <- list(
    "g19-NH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_core3_nodes_bio23_5_1.nc",
    "g19-NH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_core3_nodes_bio23_5_2.nc",
    "g19-EQU"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_core3_nodes_bio23_5_3.nc",
    "g19-SH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_core3_nodes_bio23_5_4.nc",
    "g19-SH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_core3_nodes_bio23_5_5.nc"
)
if (F) { # leg 1: 380 years 1850-2229 (1-380)
    experiment <- "AWI-ESM3-CC-LR-CMIP7-Spinup"
    from <- 1850
    to <- 2229
    pathin_fesom <- paste0("/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.0-cc/", experiment, "/outdata/fesom")
} else if (F) { # leg 2: 460 years 2230-2689 (381-840)
                # -> from year 2541 (692) CH4 included in C-cycle
    experiment <- "AWI-ESM3-CC-LR-CMIP7-Spinup_v351_from2230"
    from <- 2230
    to <- 2689
    pathin_fesom <- paste0("/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.1-cc/", experiment, "/outdata/fesom")
} else if (T) { # leg 3: 160 years 2690-2849 (841-1000)
    experiment <- "AWI-ESM3-CC-LR-CMIP7-Spinup_v352_from2690"
    #from <- 2690
    from <- 2750 # last 100
    to <- 2849
    pathin_fesom <- paste0("/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.2-cc/", experiment, "/outdata/fesom")
}

pathout <- "/albedo/work/user/cdanek/post"
depths_wanted_m <- c(0, 50, 100, 200, 500, 1000) # m; nearest available FESOM level kept for each

# nearest-level values (as cdo prints them, for exact `-select,...,level=` matching) in `f`'s vertical axis
level_str_nearest <- function(f, want) {
    lev <- trimws(strsplit(paste(system(paste0("cdo -s showlevel ", f), intern=T), collapse=" "), "[[:space:]]+")[[1]])
    lev <- lev[nzchar(lev)]
    levn <- as.numeric(lev)
    idx <- sort(unique(sapply(want, function(w) which.min(abs(levn - w)))))
    paste(lev[idx], collapse=",")
}

# all REcoM 3D tracers + temp/salt share the same 47-level vertical axis -> compute the level string once
level_str_3d <- level_str_nearest(paste0(pathin_fesom, "/DIC.fesom.", from, ".nc"), depths_wanted_m)
message("3D level selection (nearest to ", paste(depths_wanted_m, collapse=","), " m): ", level_str_3d)

# vars: 1 named entry per FESOM variable, itself a named list of every mode it gets -- each mode's cdo
# job parameters (mode/mode_args/cdo_pre/level) spelled out directly, right there, not inferred from an
# is3d flag or looked up from a shared table. `level` omitted -> "" (every available depth) for every
# mode, including timmean/ymonmean -- depth-row selection for the map family is left entirely to
# namelist.plot_fesom_recom_eval.r's own `depths_wanted_m`-nearest matching at plot time
vars <- list(
    "a_ice"=list(model="fesom", # vs nsidc: `fldint`
        "timmean"=list(mode="timmean", mode_name="timmean", area="NH", cdo_pre="-sellonlatbox,-180,180,0,90"),
        "timmean"=list(mode="timmean", mode_name="timmean", area="SH", cdo_pre="-sellonlatbox,-180,180,-90,0"),
        "ymonmean"=list(mode="ymonmean", mode_name="ymonmean", area="NH", cdo_pre="-sellonlatbox,-180,180,0,90"),
        "ymonmean"=list(mode="ymonmean", mode_name="ymonmean", area="SH", cdo_pre="-sellonlatbox,-180,180,-90,0"),
        "timmean_zonmean"=list(mode="zonmean", mode_name="zonmean", mode_args="zonal_1", area="NH", cdo_pre="-timmean -sellonlatbox,-180,180,0,90"),
        "timmean_zonmean"=list(mode="zonmean", mode_name="zonmean", mode_args="zonal_1", area="SH", cdo_pre="-timmean -sellonlatbox,-180,180,-90,0"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_name="zonmean_ymon", mode_args="zonal_1", area="NH", cdo_pre="-ymonmean -sellonlatbox,-180,180,0,90"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_name="zonmean_ymon", mode_args="zonal_1", area="SH", cdo_pre="-ymonmean -sellonlatbox,-180,180,-90,0"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_name="zonmean_yseas", mode_args="zonal_1", area="NH", cdo_pre="-yseasmean -sellonlatbox,-180,180,0,90"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_name="zonmean_yseas", mode_args="zonal_1", area="SH", cdo_pre="-yseasmean -sellonlatbox,-180,180,-90,0"),
        "fldint"=list(mode="fldint", mode_name="fldint", area="NH", cdo_pre="-sellonlatbox,-180,180,0,90"),
        "fldint"=list(mode="fldint", mode_name="fldint", area="SH", cdo_pre="-sellonlatbox,-180,180,-90,0"),
        "ymonmean_fldint"=list(mode="fldint", mode_name="fldint_ymon", area="NH", cdo_pre="-ymonmean -sellonlatbox,-180,180,0,90"),
        "ymonmean_fldint"=list(mode="fldint", mode_name="fldint_ymon", area="SH", cdo_pre="-ymonmean -sellonlatbox,-180,180,-90,0"))
    ,
    "Alk"=list(model="recom", # vs glodap TAlk
        "timmean"=list(mode="timmean", level=level_str_3d),
        "ymonmean"=list(mode="ymonmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-atlantic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-atlantic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-pacific", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-pacific"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-indian", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-indian"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-arctic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-arctic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-southern", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-southern"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-HL"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-EQU", cdo_pre=paste0("-ifthen ", g19_mask[["g19-EQU"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-HL"]], " -timmean")),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    ),
    "CO2f"=list(model="recom", # vs gregor_and_fay_2021 (SeaFlux fgco2), cmems; 2D -- same as MLD3
        "timmean"=list(mode="timmean"),
        "ymonmean"=list(mode="ymonmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean")
    ),
    "DFe"=list(model="recom", # vs huang_etal_2022
        "timmean"=list(mode="timmean", level=level_str_3d),
        "ymonmean"=list(mode="ymonmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-atlantic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-atlantic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-pacific", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-pacific"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-indian", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-indian"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-arctic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-arctic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-southern", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-southern"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-HL"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-EQU", cdo_pre=paste0("-ifthen ", g19_mask[["g19-EQU"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-HL"]], " -timmean")),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    ),
    "DiaC"=list(model="recom", # vs buitenhuis_etal_2013 Diatoms
        "timmean"=list(mode="timmean", level=level_str_3d),
        "ymonmean"=list(mode="ymonmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-atlantic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-atlantic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-pacific", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-pacific"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-indian", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-indian"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-arctic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-arctic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-southern", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-southern"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-HL"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-EQU", cdo_pre=paste0("-ifthen ", g19_mask[["g19-EQU"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-HL"]], " -timmean")),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    ),
    "DiaChl"=list(model="recom", # + PhyChl summed below = total Chl, vs lewis_etal_2022 (Arctic)/sathyendranath_etal_2019/cmems (global)
        "timmean"=list(mode="timmean", level=level_str_3d),
        "ymonmean"=list(mode="ymonmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-atlantic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-atlantic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-pacific", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-pacific"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-indian", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-indian"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-arctic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-arctic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-southern", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-southern"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-HL"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-EQU", cdo_pre=paste0("-ifthen ", g19_mask[["g19-EQU"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-HL"]], " -timmean")),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    ),
    "DIC"=list(model="recom", # vs glodap TCO2, keppler_etal_2020 MOBO-DIC
        "timmean"=list(mode="timmean", level=level_str_3d),
        "ymonmean"=list(mode="ymonmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-atlantic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-atlantic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-pacific", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-pacific"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-indian", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-indian"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-arctic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-arctic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-southern", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-southern"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-HL"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-EQU", cdo_pre=paste0("-ifthen ", g19_mask[["g19-EQU"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-HL"]], " -timmean")),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    ),
    "DIN"=list(model="recom", # vs woa (WOA2023 nitrate)
        "timmean"=list(mode="timmean", level=level_str_3d),
        "ymonmean"=list(mode="ymonmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-atlantic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-atlantic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-pacific", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-pacific"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-indian", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-indian"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-arctic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-arctic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-southern", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-southern"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-HL"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-EQU", cdo_pre=paste0("-ifthen ", g19_mask[["g19-EQU"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-HL"]], " -timmean")),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    ),
    "DSi"=list(model="recom", # vs woa (WOA2023 silicate)
        "timmean"=list(mode="timmean", level=level_str_3d),
        "ymonmean"=list(mode="ymonmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-atlantic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-atlantic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-pacific", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-pacific"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-indian", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-indian"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-arctic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-arctic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-southern", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-southern"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-HL"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-EQU", cdo_pre=paste0("-ifthen ", g19_mask[["g19-EQU"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-HL"]], " -timmean")),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    ),
    "HetC"=list(model="recom", # vs buitenhuis_etal_2013 Microzooplankton
        "timmean"=list(mode="timmean", level=level_str_3d),
        "ymonmean"=list(mode="ymonmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-atlantic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-atlantic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-pacific", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-pacific"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-indian", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-indian"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-arctic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-arctic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-southern", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-southern"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-HL"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-EQU", cdo_pre=paste0("-ifthen ", g19_mask[["g19-EQU"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-HL"]], " -timmean")),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    ),
    "MLD3"=list(model="fesom", # vs de_boyer_montegut_etal_2023 (mld_dr003 density criterion); 2D -- no fldmean/fldmean_yseas,
                # just fldmean_ymon (a profile-less obs comparison)
        "timmean"=list(mode="timmean"),
        "ymonmean"=list(mode="ymonmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean")
    ),
    "NPPd"=list(model="recom", # + NPPn summed below = NPP, vs cmems (OCEANCOLOUR_*_BGC_L4_MY_*-pp PP) -- fldmean_ymon needed
                # on both so the derived "NPP" sum (below) can find and add them; 2D -- same as MLD3
        "timmean"=list(mode="timmean"),
        "ymonmean"=list(mode="ymonmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean")
    ),
    "NPPn"=list(model="recom",
        "timmean"=list(mode="timmean"),
        "ymonmean"=list(mode="ymonmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean")
    ),
    "O2"=list(model="recom", # vs woa (WOA2023 dissolved oxygen)
        "timmean"=list(mode="timmean", level=level_str_3d),
        "ymonmean"=list(mode="ymonmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-atlantic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-atlantic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-pacific", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-pacific"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-indian", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-indian"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-arctic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-arctic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-southern", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-southern"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-HL"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-EQU", cdo_pre=paste0("-ifthen ", g19_mask[["g19-EQU"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-HL"]], " -timmean")),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    ),
    "pCO2s"=list(model="recom", # vs gregor_and_fay_2021 (SeaFlux spco2); NOT the 3D, full-water-column `pCO2`; 2D -- same as MLD3
        "timmean"=list(mode="timmean"),
        "ymonmean"=list(mode="ymonmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean")
    ),
    "PhyCalc"=list(model="recom", # vs buitenhuis_etal_2013 Coccolithophores (calcite proxy)
        "timmean"=list(mode="timmean", level=level_str_3d),
        "ymonmean"=list(mode="ymonmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-atlantic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-atlantic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-pacific", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-pacific"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-indian", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-indian"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-arctic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-arctic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-southern", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-southern"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-HL"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-EQU", cdo_pre=paste0("-ifthen ", g19_mask[["g19-EQU"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-HL"]], " -timmean")),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    ),
    "PhyChl"=list(model="recom",
        "timmean"=list(mode="timmean", level=level_str_3d),
        "ymonmean"=list(mode="ymonmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-atlantic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-atlantic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-pacific", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-pacific"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-indian", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-indian"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-arctic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-arctic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-southern", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-southern"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-HL"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-EQU", cdo_pre=paste0("-ifthen ", g19_mask[["g19-EQU"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-HL"]], " -timmean")),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    ),
    "salt"=list(model="fesom", # vs steele_etal_2001 (PHC3.0), woa (WOA2023, independent)
        "timmean"=list(mode="timmean", level=level_str_3d),
        "ymonmean"=list(mode="ymonmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-atlantic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-atlantic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-pacific", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-pacific"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-indian", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-indian"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-arctic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-arctic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-southern", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-southern"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-HL"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-EQU", cdo_pre=paste0("-ifthen ", g19_mask[["g19-EQU"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-HL"]], " -timmean")),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    ),
    "temp"=list(model="fesom", # vs steele_etal_2001 (PHC3.0), woa (WOA2023, independent)
        "timmean"=list(mode="timmean", level=level_str_3d),
        "ymonmean"=list(mode="ymonmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-atlantic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-atlantic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-pacific", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-pacific"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-indian", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-indian"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-arctic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-arctic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-southern", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-southern"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-HL"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-EQU", cdo_pre=paste0("-ifthen ", g19_mask[["g19-EQU"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-HL"]], " -timmean")),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    ),
    "Zoo2C"=list(model="recom", # vs buitenhuis_etal_2013 Mesozooplankton
        "timmean"=list(mode="timmean", level=level_str_3d),
        "ymonmean"=list(mode="ymonmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-atlantic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-atlantic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-pacific", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-pacific"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-indian", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-indian"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-arctic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-arctic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-southern", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-southern"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-HL"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-EQU", cdo_pre=paste0("-ifthen ", g19_mask[["g19-EQU"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-HL"]], " -timmean")),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    ),
    "Zoo3C"=list(model="recom", # vs buitenhuis_etal_2013 Macrozooplankton
        "timmean"=list(mode="timmean", level=level_str_3d),
        "ymonmean"=list(mode="ymonmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-atlantic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-atlantic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-pacific", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-pacific"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-indian", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-indian"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-arctic", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-arctic"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="reccap2-southern", cdo_pre=paste0("-ifthen ", reccap2_mask[["reccap2-southern"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-HL"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-NH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-NH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-EQU", cdo_pre=paste0("-ifthen ", g19_mask[["g19-EQU"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-ST", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-ST"]], " -timmean")),
        "timmean_fldmean"=list(mode="fldmean", area="g19-SH-HL", cdo_pre=paste0("-ifthen ", g19_mask[["g19-SH-HL"]], " -timmean")),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    )
)

jobs <- list()
for (v in names(vars)) {
    model <- vars[[v]][["model"]]
    mode_keys <- names(vars[[v]])
    for (i in seq_along(vars[[v]])) {
        key <- mode_keys[i]
        if (key == "model") next
        md <- vars[[v]][[i]]
        jobs[[length(jobs)+1]] <- list(setup=setup, model=model, experiment=experiment, pathin=pathin_fesom,
                                       varnamein=v, fpattern=paste0(v, ".fesom.<year>.nc"),
                                       from=from, to=to,
                                       area=md$area,
                                       level=if (is.null(md$level)) "" else md$level,
                                       mode=md$mode, mode_name=if (is.null(md$mode_name)) key else md$mode_name,
                                       mode_args=md$mode_args, cdo_pre=md$cdo_pre,
                                       pathout=pathout)
    }
}

message("run `source(\"~/scripts/r/post/post.r\")` ...")
source("~/scripts/r/post/post.r")

#####################################################################################################
# derived sums: REcoM splits some quantities that obs products report as 1 total --
# - Chl = DiaChl + PhyChl (REcoM splits chlorophyll by PFT; data products report total Chl)
# - NPP = NPPd + NPPn (REcoM splits net primary production into day/night; cmems PP is a daily total)

derived_sums <- list(list(out="Chl", a="DiaChl", b="PhyChl"), list(out="NPP", a="NPPd", b="NPPn"))
for (ds in derived_sums) {
    for (mode_name in c("timmean", "ymonmean", "timmean_zonmean", "ymonmean_zonmean", "timmean_fldmean", "ymonmean_fldmean")) { # NPP's
                        # inputs (NPPd/NPPn) are 2D -- no fldmean -- "skip" messages below for those are expected
        # `dtin` distinguishes post.r's own 2 fout variants of a sub-annual job (ymonmean/zonmean_ymon/
        # fldmean_ymon's 12-step output): the full "_mon_..." climatology itself, and (via `save_fout_an`,
        # default T) its collapsed annual-mean "_year_..." sibling. A bare "_*_" wildcard there used to match
        # *both* and make `fa`/`fb` ambiguous (2 matches); sum both variants explicitly instead, wherever
        # they exist -- timmean/zonmean/fldmean are already single-timestep, so only "_mon_" exists for
        # those (no `save_fout_an` output), and the "_year_" iteration there finds nothing, silently
        for (dtin in c("mon", "year")) {
            fa <- Sys.glob(file.path(pathout, setup, mode_name, ds$a, paste0(ds$a, "_", dtin, "_", mode_name, "_*_", from, "-", to, ".nc")))
            fb <- Sys.glob(file.path(pathout, setup, mode_name, ds$b, paste0(ds$b, "_", dtin, "_", mode_name, "_*_", from, "-", to, ".nc")))
            if (length(fa) == 0 && length(fb) == 0 && dtin == "year") next # expected whenever `mode_name` has no sub-annual (`save_fout_an`) output -- not an error
            if (length(fa) != 1 || length(fb) != 1) {
                message("skip ", ds$out, " = ", ds$a, " + ", ds$b, " sum for \"", dtin, "_", mode_name, "\": found ", length(fa), " ", ds$a,
                         " and ", length(fb), " ", ds$b, " match(es) (expected 1 each)")
                next
            }
            fout <- file.path(pathout, setup, mode_name, ds$out, paste0(ds$out, "_", dtin, "_", mode_name, "_", setup, "_recom_", experiment, "_r1i1p1f1_gn_", from, "-", to, ".nc"))
            if (!file.exists(fout)) {
                dir.create(dirname(fout), recursive=T, showWarnings=F)
                cmd <- paste0("cdo -O -s -setname,", ds$out, " -add ", fa, " ", fb, " ", fout)
                message("run `", cmd, "` ...")
                if (system(cmd) != 0) stop("cdo failed")
                message("--> done: \"", fout, "\"")
            }
        }
    }
}
