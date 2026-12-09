# r

rm(list=ls()); graphics.off()

mc_cores <- 8 # run jobs in parallel (shared login node -- stay moderate)
cdo_nthreads <- 2 # per-job cdo thread count; post.r's own auto-default is 0.75*nproc (192 on this 256-core
                  # login node) -- with 8 `mc_cores` in parallel that oversubscribes the node badly enough
                  # for `libgomp: Thread creation failed` to corrupt cdo's state and segfault
force <- F

hostname <- Sys.info()["nodename"]
if (grepl("albedo|^prod-[0-9]+$", hostname)) { # albedo; login nodes: albedo1/2; compute nodes: prod-123
    cdo <- "/albedo/home/cdanek/sw/cdo/cdo-2.6.6_1/install/bin/cdo"
    pathout <- "/albedo/work/user/cdanek/post"
} else {
    stop("hostname \"", hostname, "\" unknown: set `cdo` and `pathout` for it")
}


# nearest-level values (as cdo prints them, for exact `-select,...,level=` matching) in `f`'s vertical axis
level_str_nearest <- function(f, want) {
    lev <- trimws(strsplit(paste(system(paste0("cdo -s showlevel ", f), intern=T), collapse=" "), "[[:space:]]+")[[1]])
    lev <- lev[nzchar(lev)]
    levn <- as.numeric(lev)
    idx <- sort(unique(sapply(want, function(w) which.min(abs(levn - w)))))
    paste(lev[idx], collapse=",")
}

# which setting
setup <- "AWI-ESM-3-REcoM"
if (setup == "AWI-ESM-3-REcoM") {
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
    } else if (F) { # E-driven leg 1: 300 years 2850-3149 (1001-1300)
        experiment <- "AWI-ESM3-CC-LR-CMIP7-ED-Spinup_from2850"
        from <- 2850
        to <- 3149
        pathin_fesom <- paste0("/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.2-cc/", experiment, "/outdata/fesom")
    } else if (F) { # esm-piControl: 70 years (so far, ongoing) 3150-3219 (1301-1370)
        experiment <- "AWI-ESM3-CC-LR-CMIP7-esm-piControl"
        from <- 3150
        to <- 3219
        pathin_fesom <- paste0("/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.2-cc/", experiment, "/outdata/fesom")
    }

    depths_wanted_m <- c(0, 50, 100, 200, 500, 1000) # m; nearest available FESOM level kept for each

    # all REcoM 3D tracers + temp/salt share the same 47-level vertical axis -> compute the level string once
    depths_wanted_m_nearest <- level_str_nearest(paste0(pathin_fesom, "/DIC.fesom.", from, ".nc"), depths_wanted_m)
    message("3D level selection (nearest to ", paste(depths_wanted_m, collapse=","), " m): ", depths_wanted_m_nearest)
} else {
    stop("asdsada")
} # which setting

# expand every mode_name containing "fld" (fldmean/fldint, with or without a timmean/ymonmean/yseasmean
# prefix) with 10 extra siblings -- the same field masked to each reccap2 (5) and gregor_etal_2019/g19 (5)
# ocean region, via `-ifthen <mask> <original cdo_pre>` -- mirrors namelist.post_data_oce.r's own
# add_region_masks(). The new siblings are appended unnamed (so the list ends up with duplicate names by
# design) and carry their own explicit `mode_name`/`area` -- the jobs-building loop below is index-based
# (not names()-lookup-based) specifically so these duplicates aren't silently dropped
add_region_masks <- function(modes, reccap2_mask, g19_mask) {
    for (key in grep("fld", names(modes), value=T)) {
        base <- modes[[key]]
        pre0 <- if (is.null(base$cdo_pre)) "" else base$cdo_pre
        # `-setgrid,<griddes>` right after `-ifthen <mask>`, before the data's own cdo_pre: the mask's
        # lon/lat (double, read from a griddes-derived file) and the data's lon/lat (float, xios-routed)
        # otherwise differ at the last few significant digits on some nodes -> `ifthen (Warning):
        # Geographic location of some grid points differ!`, and occasionally (not always -- still seen
        # even with this fix) a `cdo` segfault under `-P`. Re-pinning the data to the canonical grid before
        # masking fixes the usual case; it is not a complete guarantee against the segfault
        for (rn in names(reccap2_mask)) {
            new <- base; new$mode_name <- key; new$area <- rn
            new$cdo_pre <- paste0("-ifthen ", reccap2_mask[[rn]], " -setgrid,", griddes, if (nzchar(pre0)) paste0(" ", pre0) else "")
            modes[[length(modes) + 1]] <- new
        }
        for (gn in names(g19_mask)) {
            new <- base; new$mode_name <- key; new$area <- gn
            new$cdo_pre <- paste0("-ifthen ", g19_mask[[gn]], " -setgrid,", griddes, if (nzchar(pre0)) paste0(" ", pre0) else "")
            modes[[length(modes) + 1]] <- new
        }
    }
    modes
}

#####################################################################################################################

vars <- list()
# :%s/^if (T)/if (F)/g
# :%s/^if (F)/if (T)/g

if (F) { # a_ice
    vars[["a_ice"]] <- list(model="fesom",
        "timmean"=list(mode="timmean", area="NH", cdo_pre="-sellonlatbox,-180,180,0,90"),
        "timmean"=list(mode="timmean", area="SH", cdo_pre="-sellonlatbox,-180,180,-90,0"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", area="NH", cdo_pre="-timmean -sellonlatbox,-180,180,0,90"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", area="SH", cdo_pre="-timmean -sellonlatbox,-180,180,-90,0"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", area="NH", cdo_pre="-ymonmean -sellonlatbox,-180,180,0,90"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", area="SH", cdo_pre="-ymonmean -sellonlatbox,-180,180,-90,0"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", area="NH", cdo_pre="-yseasmean -sellonlatbox,-180,180,0,90"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", area="SH", cdo_pre="-yseasmean -sellonlatbox,-180,180,-90,0"),
        "fldint"=list(mode="fldint", mode_name="fldint", area="NH", cdo_pre="-sellonlatbox,-180,180,0,90"),
        "fldint"=list(mode="fldint", mode_name="fldint", area="SH", cdo_pre="-sellonlatbox,-180,180,-90,0"),
        "ymonmean_fldint"=list(mode="fldint", area="NH", cdo_pre="-ymonmean -sellonlatbox,-180,180,0,90"),
        "ymonmean_fldint"=list(mode="fldint", area="SH", cdo_pre="-ymonmean -sellonlatbox,-180,180,-90,0"))
}

if (T) { # DetC (input for the expCproxy_100m constant-speed export-flux proxy below
    vars[["DetC"]] <- list(model="recom",
        "timmean"=list(mode="timmean", level_fout="100m", cdo_pre="-intlevel,100"),
        "timmean"=list(mode="timmean", level_fout="1000m", cdo_pre="-intlevel,1000")
    )
}

if (T) { # idetz2c (input for the expCproxy_100m constant-speed export-flux proxy below)
    vars[["idetz2c"]] <- list(model="recom",
        "timmean"=list(mode="timmean", level_fout="100m", cdo_pre="-intlevel,100"),
        "timmean"=list(mode="timmean", level_fout="1000m", cdo_pre="-intlevel,1000")
    )
}

if (F) { # Alk
    vars[["Alk"]] <- list(model="recom", # vs glodap TAlk
        "timmean"=list(mode="timmean", level=depths_wanted_m_nearest),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    )
}

if (F) { # CO2f
    vars[["CO2f"]] <- list(model="recom", # vs gregor_and_fay_2021 (SeaFlux fgco2), cmems; 2D -- same as MLD3
        "timmean"=list(mode="timmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "ymonmean_fldint"=list(mode="fldint", cdo_pre="-ymonmean")
    )
}

if (F) { # DFe
    vars[["DFe"]] <- list(model="recom", # vs huang_etal_2022
        "timmean"=list(mode="timmean", level=depths_wanted_m_nearest),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    )
}

if (F) { # DiaC
    vars[["DiaC"]] <- list(model="recom", # vs buitenhuis_etal_2013 Diatoms
        "timmean"=list(mode="timmean", level=depths_wanted_m_nearest),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    )
}

if (F) { # DiaChl
    vars[["DiaChl"]] <- list(model="recom", # + PhyChl summed below = total Chl, vs lewis_etal_2022 (Arctic)/sathyendranath_etal_2019/cmems (global)
        "timmean"=list(mode="timmean", level=depths_wanted_m_nearest),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    )
}

if (F) { # DIC
    vars[["DIC"]] <- list(model="recom", # vs glodap TCO2, keppler_etal_2020 MOBO-DIC
        "timmean"=list(mode="timmean", level=depths_wanted_m_nearest),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    )
}

if (F) { # DIN
    vars[["DIN"]] <- list(model="recom", # vs woa (WOA2023 nitrate)
        "timmean"=list(mode="timmean", level=depths_wanted_m_nearest),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    )
}

if (F) { # DSi
    vars[["DSi"]] <- list(model="recom", # vs woa (WOA2023 silicate)
        "timmean"=list(mode="timmean", level=depths_wanted_m_nearest),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    )
}

if (F) { # HetC
    vars[["HetC"]] <- list(model="recom", # vs buitenhuis_etal_2013 Microzooplankton
        "timmean"=list(mode="timmean", level=depths_wanted_m_nearest),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    )
}

if (F) { # MLD3
    vars[["MLD3"]] <- list(model="fesom", # vs de_boyer_montegut_etal_2023 (mld_dr003 density criterion); 2D -- no timmean_fldmean/
                # yseasmean_fldmean, just ymonmean_fldmean (a profile-less obs comparison)
        "timmean"=list(mode="timmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean")
    )
}

if (F) { # NPPd
    vars[["NPPd"]] <- list(model="recom", # + NPPn summed below = NPP, vs cmems (OCEANCOLOUR_*_BGC_L4_MY_*-pp PP) -- fldmean_ymon needed
                # on both so the derived "NPP" sum (below) can find and add them; 2D -- same as MLD3
        "timmean"=list(mode="timmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean")
    )
}

if (F) { # NPPn
    vars[["NPPn"]] <- list(model="recom",
        "timmean"=list(mode="timmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean")
    )
}

if (F) { # O2
    vars[["O2"]] <- list(model="recom", # vs woa (WOA2023 dissolved oxygen)
        "timmean"=list(mode="timmean", level=depths_wanted_m_nearest),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    )
}

if (F) { # pCO2s
    vars[["pCO2s"]] <- list(model="recom", # vs gregor_and_fay_2021 (SeaFlux spco2); NOT the 3D, full-water-column `pCO2`; 2D -- same as MLD3
        "timmean"=list(mode="timmean"),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean")
    )
}

if (F) { # PhyCalc
    vars[["PhyCalc"]] <- list(model="recom", # vs buitenhuis_etal_2013 Coccolithophores (calcite proxy)
        "timmean"=list(mode="timmean", level=depths_wanted_m_nearest),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    )
}

if (F) { # PhyChl
    vars[["PhyChl"]] <- list(model="recom",
        "timmean"=list(mode="timmean", level=depths_wanted_m_nearest),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    )
}

if (F) { # salt
    vars[["salt"]] <- list(model="fesom", # vs steele_etal_2001 (PHC3.0), woa (WOA2023, independent)
        "timmean"=list(mode="timmean", level=depths_wanted_m_nearest),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    )
}

if (F) { # temp
    vars[["temp"]] <- list(model="fesom", # vs steele_etal_2001 (PHC3.0), woa (WOA2023, independent)
        "timmean"=list(mode="timmean", level=depths_wanted_m_nearest),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    )
}

if (F) { # Zoo2C
    vars[["Zoo2C"]] <- list(model="recom", # vs buitenhuis_etal_2013 Mesozooplankton
        "timmean"=list(mode="timmean", level=depths_wanted_m_nearest),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    )
}

if (F) { # Zoo3C
    vars[["Zoo3C"]] <- list(model="recom", # vs buitenhuis_etal_2013 Macrozooplankton
        "timmean"=list(mode="timmean", level=depths_wanted_m_nearest),
        "timmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-timmean"),
        "ymonmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-ymonmean"),
        "yseasmean_zonmean"=list(mode="zonmean", mode_args="zonal_1", cdo_pre="-yseasmean"),
        "timmean_fldmean"=list(mode="fldmean", cdo_pre="-timmean"),
        "ymonmean_fldmean"=list(mode="fldmean", cdo_pre="-ymonmean"),
        "yseasmean_fldmean"=list(mode="fldmean", cdo_pre="-yseasmean")
    )
}

# apply the reccap2/g19 region masking to every variable's "fld"-containing modes, except a_ice (its
# NH/SH hemisphere split is its own, separate area concept, not a reccap2/g19 region)
for (v in names(vars)) {
    if (v == "a_ice") next
    vars[[v]] <- add_region_masks(vars[[v]], reccap2_mask, g19_mask)
}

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
                                       level=if (is.null(md[["level"]])) "" else md[["level"]], # `[[` (exact): "level" is now a *prefix* of
                                       level_fout=if (is.null(md[["level_fout"]])) "" else md[["level_fout"]], # "level_fout" -- `$`'s partial
                                       # matching would otherwise silently resolve `md$level` to `md$level_fout` for a DetC/idetz2c entry that
                                       # sets only the latter, setting both fields and tripping post.r's own level/level_fout exclusivity check (see chat)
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
    for (mode_name in c("timmean", "timmean_zonmean", "ymonmean_zonmean", "timmean_fldmean", "ymonmean_fldmean")) { # NPP's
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
            fout <- file.path(pathout, setup, mode_name, ds$out, paste0(ds$out, "_", dtin, "_", mode_name, "_global_", setup, "_recom_", experiment, "_r1i1p1f1_gn_", from, "-", to, ".nc")) # "_global_": post.r's own `area` default -- `fa`/`fb`'s wildcard match is ambiguous (reccap2-/g19-masked siblings too) for any *fldmean/*zonmean `mode_name`, so in practice only "timmean" ever reaches here (single, global-only match)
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

#####################################################################################################
# expCproxy: constant-speed proxy for REcoM's CMIP7 "expC"/"expc_100m" export-production
# diagnostic. REcoM *does* compute the real thing (ExpFlux in recom_sinking.F90, ballasted:
# density/viscosity-dependent sinking speed through a 3rd-order DST/TVD flux limiter, every
# timestep) but it was never added to any <file> in this run's config/xios/file_def_fesom.xml, for
# any of the 3 legs -- so the real field was never archived and can't be recovered from monthly
# means after the fact (the TVD limiter is nonlinear in the sub-monthly tracer field; mean(flux) !=
# flux(mean)). use_ballasting=T in this run, so the actually-applied sinking speed is w_ref1/w_ref2
# (namelist.recom &paballasting) scaled by density/viscosity (and, if depth_scaling1/2 > 0, depth)
# -- NOT namelist.recom &pavariables' own vdet/vdet_zoo2, which are only the inert *non*-ballasted
# fallback this run doesn't use. This proxy instead applies w_ref1/w_ref2 directly (no
# density/viscosity/depth scaling, no max_sinking_velocity cap) to the depth-interpolated detritus
# concentrations:
#   expCproxy(depth) = DetC(depth)*w_ref1 + idetz2c(depth)*w_ref2     [mmolC/m2/d]
# This is NOT comparable to a real CMIP7 expC/expc_100m value -- the omitted density/viscosity/depth
# scaling is exactly why ballasting exists -- it's a cheap, qualitative proxy only. Computed for
# *every* `depth` DetC/idetz2c were both actually produced at -- not hardcoded to "100m": their own
# `if (T)` blocks above now list 2 (100m, 1000m), and a 3rd depth added there needs no matching
# change here.
Wref1 <- 5.0   # m/d; namelist.recom &paballasting w_ref1, identical in all 3 legs
Wref2 <- 200.0 # m/d; namelist.recom &paballasting w_ref2, identical in all 3 legs
# DetC/idetz2c above both use mode_name="timmean" with 1 or more `depth`s -- "timmean_<depth>" still shows
# up in the fout (`mode_name`_`depth`), just not as its own mode_name/directory -- see their own `if (T)` blocks
for (dtin in c("mon", "year")) {
    # every depth DetC/idetz2c actually produced for this `dtin` (not assumed to be "100m" alone) -- the
    # depth token sits between "_timmean_" and the following "_global_" (post.r's own `area` default) in
    # either's own fout; intersected so a depth produced for only 1 of the 2 inputs (e.g. one of them still
    # mid-run, or deliberately only computed at 1 of several depths) is skipped rather than erroring
    depths_of <- function(var) {
        fs <- Sys.glob(file.path(pathout, setup, "timmean", var, paste0(var, "_", dtin, "_timmean_*_global_", setup, "_recom_", experiment, "_r1i1p1f1_gn_", from, "-", to, ".nc")))
        sub(paste0("^", var, "_", dtin, "_timmean_(.*)_global_.*$"), "\\1", basename(fs))
    }
    depths <- intersect(depths_of("DetC"), depths_of("idetz2c"))
    if (length(depths) == 0 && dtin == "year") next # expected -- "timmean" has no sub-annual (`save_fout_an`) output
    if (length(depths) == 0) {
        message("skip expCproxy sum for \"", dtin, "_timmean\": no common DetC/idetz2c depth found")
        next
    }
    for (depth in depths) {
        fa <- file.path(pathout, setup, "timmean", "DetC", paste0("DetC_", dtin, "_timmean_", depth, "_global_", setup, "_recom_", experiment, "_r1i1p1f1_gn_", from, "-", to, ".nc"))
        fb <- file.path(pathout, setup, "timmean", "idetz2c", paste0("idetz2c_", dtin, "_timmean_", depth, "_global_", setup, "_recom_", experiment, "_r1i1p1f1_gn_", from, "-", to, ".nc"))
        if (!file.exists(fa) || !file.exists(fb)) { # shouldn't happen (just derived from `depths_of()` above), but don't trust the glob/regex blindly
            message("skip expCproxy sum for \"", dtin, "_timmean_", depth, "\": DetC exists=", file.exists(fa), ", idetz2c exists=", file.exists(fb))
            next
        }
        # varname is "expCproxy" (not "expCproxy_<depth>") -- same convention as DetC/idetz2c above:
        # `depth` already lands in `fout` via `mode_name`_`depth` ("timmean_<depth>"), so baking it into
        # the varname itself too would just duplicate it (and disagree with data_files()'s own
        # varnameout_dtin_mode_name_depth_area_... convention, which expects a bare varname here)
        fout <- file.path(pathout, setup, "timmean", "expCproxy", paste0("expCproxy_", dtin, "_timmean_", depth, "_global_", setup, "_recom_", experiment, "_r1i1p1f1_gn_", from, "-", to, ".nc")) # "_global_": post.r's own `area` default
        if (!file.exists(fout)) {
            dir.create(dirname(fout), recursive=T, showWarnings=F)
            long_name <- paste0("NOT a real CMIP7 export flux -- proxy = DetC(", depth, ")*w_ref1 + idetz2c(", depth, ")*w_ref2 (density/viscosity/depth ballasting scaling omitted); cdo setattribute treats a comma in the value as a separator between several attributes -- this text must stay comma-free")
            cmd <- paste0("cdo -O -s -setattribute,expCproxy@long_name='", long_name, "' ", # must come after
                          "-setname,expCproxy -setunit,'mmolC m-2 d-1' ", # setname -- cdo applies right-to-left
                          "-add -mulc,", Wref1, " ", fa, " -mulc,", Wref2, " ", fb, " ", fout)
            message("run `", cmd, "` ...")
            if (system(cmd) != 0) stop("cdo failed")
            message("--> done: \"", fout, "\"")
        }
    } # for depth
} # for dtin
