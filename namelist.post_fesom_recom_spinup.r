# r

#cdo <- "/sw/spack-levante/cdo-2.6.0-akkxhz/bin/cdo"
#force <- T # redo existing fout
mc_cores <- 8 # run jobs in parallel (shared login node -- stay moderate)
cdo_nthreads <- 2

mmolC_to_PgC <- "-mulc,1.2011e-17" # mmol C --> PgC (12.011 g mol-1)
mmolC_d1_to_PgC_yr <- "-mulc,1.2011e-17 -muldpy" # mmol C d-1 --> PgC yr-1 (calendar days per year)

#####################################################################################################

if (F) { # levante
    experiments <- list(
        list(experiment="pi_noxios", pathin="/work/ab1095/a270073/out/awiesm3-v3.5.0-cc/pi_noxios/outdata/fesom")
        #,list(experiment="pi_noxios_zstar", pathin="/work/ab1095/a270073/out/awiesm3-v3.5.0-cc/pi_noxios_zstar/outdata/fesom")
    )
    fgriddes <- "/work/ab1095/a270073/mesh/fesom2/core3/griddes_core3_node.nc"
    fnod_area_3d <- "/work/ab1095/a270073/mesh/fesom2/core3/nod_area_3d_core3.nc"
    pathout <- "/work/ab1095/a270073/post"

} else if (T) { # albedo
    experiments <- list(
        # C-driven leg 1: 1850-2229
        list(experiment="AWI-ESM3-CC-LR-CMIP7-Spinup", pathin="/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.0-cc/AWI-ESM3-CC-LR-CMIP7-Spinup/outdata/fesom", from=1850, to=2229) # , from=2060)
        # C-driven leg 2: 2230-2689 (ch4 coupling since 2541)
        ,list(experiment="AWI-ESM3-CC-LR-CMIP7-Spinup_v351_from2230", pathin="/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.1-cc/AWI-ESM3-CC-LR-CMIP7-Spinup_v351_from2230/outdata/fesom", from=2230, to=2689)
        # C-driven leg 4: 2690-2849
        ,list(experiment="AWI-ESM3-CC-LR-CMIP7-Spinup_v352_from2690", pathin="/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.2-cc/AWI-ESM3-CC-LR-CMIP7-Spinup_v352_from2690/outdata/fesom", from=2690, to=2849)
        # E-driven leg 1: 2850-
        #list(experiment="AWI-ESM3-CC-LR-CMIP7-ED-Spinup_from2850", pathin="/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.2-cc/AWI-ESM3-CC-LR-CMIP7-ED-Spinup_from2850/outdata/fesom", from=2850, to=2989)
   )
    fgriddes <- "/albedo/work/user/cdanek/mesh/fesom2/core3/griddes_core3_node.nc"
    fnod_area_3d <- "/albedo/work/user/cdanek/mesh/fesom2/core3/nod_area_3d_core3.nc"
    pathout <- "/albedo/work/user/cdanek/post"

} # which setting

vars <- list()
# fldmean 3d
for (v in c("temp", "salt", "DIC", "Alk", "DIN", "DSi", "DFe", "O2")) {
    vars[[length(vars)+1]] <- list(v=v, mode_name="fldmean", mode="fldmean", cdo_pre=paste0("-genlevelbounds -setgrid,", fgriddes, " -yearmonmean"))
}
# fldint pool 2d
for (v in c("benC", "benCalc")) { # benthos pools [mmol m-2]
    vars[[length(vars)+1]] <- list(v=v, cdo_post=paste0("-setunit,PgC ", mmolC_to_PgC), mode_name="fldint", mode="fldint", cdo_pre=paste0("-setgrid,", fgriddes, " -yearmonmean"))
}
# fldint flux 2d
for (v in c("CO2f", "GPPd", "GPPn", "NPPd", "NPPn")) { # fluxes [mmol m-2 d-1]; CO2f >0: into the ocean
    vars[[length(vars)+1]] <- list(v=v, cdo_post=paste0("-setunit,PgC yr-1 ", mmolC_d1_to_PgC_yr), mode_name="fldint", mode="fldint", cdo_pre=paste0("-setgrid,", fgriddes, " -yearmonmean"))
}
# voliint pool 3d
for (v in c("DetC", "DetCalc", "DiaC", "DIC", "DOC", "HetC", "idetz2c", "idetz2calc", "PhyC", "PhyCalc", "Zoo2C", "Zoo3C")) { # pools [mmol m-3]
    vars[[length(vars)+1]] <- list(v=v, cdo_post=paste0("-setunit,PgC ", mmolC_to_PgC), mode_name="volint", mode="fldint", cdo_pre=paste0("-vertint -genlevelbounds -setgrid,", fgriddes, " -yearmonmean"))
}
# volint flux 3d
for (v in c("calcdiss", "calcif", "docexd", "docexn", "respd", "respmacro", "respmeso", "respmicro", "respn")) { # 3d rates; file says mmolC/m2/d, assumed mmol m-3 d-1
    vars[[length(vars)+1]] <- list(v=v,  cdo_post=paste0("-setunit,PgC yr-1 ", mmolC_d1_to_PgC_yr), mode_name="volint", mode="fldint", cdo_pre=paste0("-vertint -genlevelbounds -setgrid,", fgriddes, " -yearmonmean"))
}

# reccap2 (5 ocean basins) + gregor_etal_2019/g19 (5 latitude biomes) region masks, on the same core3_nodes
# grid as `fgriddes` -- added to every `vars` entry (not just the `fldmean` family, unlike the eval/data_oce
# namelists) as `-ifthen <mask> ` prepended in front of the existing `cdo_pre` (the outermost/last-applied
# step, right before `mode` runs), so each var gets 1 unmasked + 10 masked (area-labeled) siblings
reccap2_mask <- list(
    "reccap2-atlantic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_core3_nodes_open_ocean_1_atlantic.nc",
    "reccap2-pacific"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_core3_nodes_open_ocean_2_pacific.nc",
    "reccap2-indian"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_core3_nodes_open_ocean_3_indian.nc",
    "reccap2-arctic"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_core3_nodes_open_ocean_4_arctic.nc",
    "reccap2-southern"="/albedo/work/user/cdanek/mesh/lsm/reccap2-ocean/RECCAP2_region_masks_all_v20221025_core3_nodes_open_ocean_5_southern.nc")
g19_mask <- list(
    "g19-NH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_core3_nodes_bio23_5_1.nc",
    "g19-NH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_core3_nodes_bio23_5_2.nc",
    "g19-EQU"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_core3_nodes_bio23_5_3.nc",
    "g19-SH-ST"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_core3_nodes_bio23_5_4.nc",
    "g19-SH-HL"="/albedo/work/user/cdanek/mesh/lsm/gregor_etal_2019/gregor_etal_2019_bio23_5_mask_from_reccap2_v20221025_core3_nodes_bio23_5_5.nc")
for (i in seq_len(length(vars))) {
    base <- vars[[i]]
    pre0 <- if (is.null(base$cdo_pre)) "" else base$cdo_pre
    for (rn in names(reccap2_mask)) {
        new <- base; new$area <- rn; new$cdo_pre <- paste0("-ifthen ", reccap2_mask[[rn]], " ", pre0)
        vars[[length(vars) + 1]] <- new
    }
    for (gn in names(g19_mask)) {
        new <- base; new$area <- gn; new$cdo_pre <- paste0("-ifthen ", g19_mask[[gn]], " ", pre0)
        vars[[length(vars) + 1]] <- new
    }
}

#####################################################################################################

jobs <- list()
for (exp in experiments) {
    for (x in vars) {
        jobs[[length(jobs) + 1]] <- list(
            setup      = "AWI-ESM-3-REcoM",
            model      = "recom",
            experiment = exp$experiment,
            pathin     = exp$pathin,
            from       = exp$from,
            to         = exp$to,
            fpattern   = paste0(x$v, ".fesom.<year>.nc"),
            varnamein  = x$v,
            varnameout = x$v,
            cdo_pre    = x$cdo_pre,
            mode       = x$mode, mode_name = x$mode_name, area = x$area,
            dtin       = "year", # cdo_pre's `-yearmonmean` already reduces the monthly input to annual before `fldsum` runs on it
            cdo_post   = x$cdo_post,
            grid       = "gn",
            pathout    = pathout
        )
    }
}

message("run `source(\"~/scripts/r/post/post.r\")` ...")
source("~/scripts/r/post/post.r")

