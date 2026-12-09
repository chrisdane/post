# r

#force <- T # redo existing fout
mc_cores <- 8 # run jobs in parallel (shared login node -- stay moderate)
cdo_nthreads <- 2

mmolC_to_PgC <- "-mulc,1.2011e-17" # mmol C --> PgC (12.011 g mol-1)
mmolC_d1_to_PgC_yr <- "-mulc,1.2011e-17 -muldpy" # mmol C d-1 --> PgC yr-1 (calendar days per year)

#####################################################################################################

hostname <- Sys.info()["nodename"]
if (grepl("levante|^l[0-9]{5}", hostname)) { # levante; compute nodes: l12345
    experiments <- list(
        list(experiment="pi_noxios", pathin="/work/ab1095/a270073/out/awiesm3-v3.5.0-cc/pi_noxios/outdata/fesom")
        #,list(experiment="pi_noxios_zstar", pathin="/work/ab1095/a270073/out/awiesm3-v3.5.0-cc/pi_noxios_zstar/outdata/fesom")
    )
    fgriddes <- "/work/ab1095/a270073/mesh/fesom2/core3/griddes_core3_node.nc"
    fnod_area_3d <- "/work/ab1095/a270073/mesh/fesom2/core3/nod_area_3d_core3.nc"
    pathout <- "/work/ab1095/a270073/post"

} else if (grepl("albedo|^prod-[0-9]+$", hostname)) { # albedo; login nodes: albedo1/2; compute nodes: prod-123
    cdo <- "/albedo/home/cdanek/sw/cdo/cdo-2.6.6_1/install/bin/cdo"
    experiments <- list(
        # C-driven leg 1: 380 years 1850-2229 (1-380)
        list(experiment="AWI-ESM3-CC-LR-CMIP7-Spinup", pathin="/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.0-cc/AWI-ESM3-CC-LR-CMIP7-Spinup/outdata/fesom", from=1850, to=2229) # , from=2060)
        # C-driven leg 2: 460 years 2230-2689 (381-840) (ch4 coupling since 2541)
        ,list(experiment="AWI-ESM3-CC-LR-CMIP7-Spinup_v351_from2230", pathin="/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.1-cc/AWI-ESM3-CC-LR-CMIP7-Spinup_v351_from2230/outdata/fesom", from=2230, to=2689)
        # C-driven leg 4: 160 years 2690-2849 (841-1000)
        ,list(experiment="AWI-ESM3-CC-LR-CMIP7-Spinup_v352_from2690", pathin="/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.2-cc/AWI-ESM3-CC-LR-CMIP7-Spinup_v352_from2690/outdata/fesom", from=2690, to=2849)
        # E-driven leg 1: 300 years 2850-3149 (1001-1300)
        ,list(experiment="AWI-ESM3-CC-LR-CMIP7-ED-Spinup_from2850", pathin="/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.2-cc/AWI-ESM3-CC-LR-CMIP7-ED-Spinup_from2850/outdata/fesom", from=2850, to=3149)
        # esm-piControl: xx years 3150- (1301-
        ,list(experiment="AWI-ESM3-CC-LR-CMIP7-esm-piControl", pathin="/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.2-cc/AWI-ESM3-CC-LR-CMIP7-esm-piControl/outdata/fesom", from=3150, to=3399)
    )
    fgriddes <- "/albedo/work/user/cdanek/mesh/fesom2/core3/griddes_core3_node.nc"
    fnod_area_3d <- "/albedo/work/user/cdanek/mesh/fesom2/core3/nod_area_3d_core3.nc"
    pathout <- "/albedo/work/user/cdanek/post"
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

} else {
    stop("hostname \"", hostname, "\" unknown: set `cdo` and `pathout` for it")
} # which setting

vars <- list()
# fldmean 3d
for (v in c("temp", "salt", "DIC", "Alk", "DIN", "DSi", "DFe", "O2")) {
    vars[[length(vars)+1]] <- list(v=v, mode_name="fldmean", mode="fldmean", cdo_pre=paste0("-genlevelbounds -setgrid,", fgriddes))
}
# fldint pool 2d
for (v in c("benC", "benCalc")) { # benthos pools [mmol m-2]
    vars[[length(vars)+1]] <- list(v=v, cdo_post=paste0("-setunit,PgC ", mmolC_to_PgC), mode_name="fldint", mode="fldint", cdo_pre=paste0("-setgrid,", fgriddes))
}
# fldint flux 2d
for (v in c("CO2f", "GPPd", "GPPn", "NPPd", "NPPn")) { # fluxes [mmol m-2 d-1]; CO2f >0: into the ocean
    vars[[length(vars)+1]] <- list(v=v, cdo_post=paste0("-setunit,'PgC yr-1' ", mmolC_d1_to_PgC_yr), mode_name="fldint", mode="fldint", cdo_pre=paste0("-setgrid,", fgriddes))
}
# volint pool 3d
for (v in c("DetC", "DetCalc", "DiaC", "DIC", "DOC", "HetC", "idetz2c", "idetz2calc", "PhyC", "PhyCalc", "Zoo2C", "Zoo3C")) { # pools [mmol m-3]
    vars[[length(vars)+1]] <- list(v=v, cdo_post=paste0("-setunit,PgC ", mmolC_to_PgC), mode_name="volint", mode="fldint", cdo_pre=paste0("-vertint -genlevelbounds -setgrid,", fgriddes))
}
# volint flux 3d
for (v in c("calcdiss", "calcif", "docexd", "docexn", "respd", "respmacro", "respmeso", "respmicro", "respn")) { # 3d rates; file says mmolC/m2/d, assumed mmol m-3 d-1
    vars[[length(vars)+1]] <- list(v=v,  cdo_post=paste0("-setunit,'PgC yr-1' ", mmolC_d1_to_PgC_yr), mode_name="volint", mode="fldint", cdo_pre=paste0("-vertint -genlevelbounds -setgrid,", fgriddes))
}
# fldint flux 2d at 100m/1000m: inputs for the expCproxy constant-speed export-flux proxy
for (v in c("DetC", "idetz2c")) { # [mmol m-3]
    for (depth in c("100m", "1000m")) {
        depth_m <- sub("m$", "", depth)
        vars[[length(vars)+1]] <- list(v=v, mode_name="fldint", level_fout=depth, mode="fldint", cdo_pre=paste0("-setlevel,0 -intlevel,", depth_m, " -setgrid,", fgriddes), cdo_post=paste0("-setlevel,", depth_m))
    }
}

# add model
for (vi in seq_along(vars)) {
    if (any(vars[[vi]]$v == c("temp", "salt"))) {
        vars[[vi]]$model <- "fesom"
    } else {
        vars[[vi]]$model <- "recom"
    }
} # for vi

# add masks to all fldmean, fldint, volint
if (T) {
    for (i in seq_along(vars)) {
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
} # apply masks or not

#####################################################################################################

jobs <- list()
for (exp in experiments) {
    for (x in vars) {
        jobs[[length(jobs) + 1]] <- list(
            setup      = "AWI-ESM-3-REcoM",
            model      = x$model,
            experiment = exp$experiment,
            pathin     = exp$pathin,
            from       = exp$from,
            to         = exp$to,
            fpattern   = paste0(x$v, ".fesom.<year>.nc"),
            varnamein  = x$v,
            varnameout = x$v,
            cdo_pre    = x$cdo_pre,
            mode       = x$mode, mode_name = x$mode_name, level_fout = x$level_fout, area = x$area,
            #dtin       = "year", # cdo_pre's `-yearmonmean` already reduces the monthly input to annual
            cdo_post   = x$cdo_post,
            grid       = "gn",
            pathout    = pathout
        )
    }
}

message("run `source(\"~/scripts/r/post/post.r\")` ...")
source("~/scripts/r/post/post.r")

#####################################################################################################
# expCproxy: constant-speed proxy for REcoM's CMIP7 "expC"/"expc_100m" export-production
# diagnostic -- see namelist.post_fesom_recom_eval.r for the full derivation and caveats. REcoM's
# real export flux (ExpFlux, ballasted/TVD-limited) is never archived for this run and cannot be
# reconstructed from monthly means. use_ballasting=T in this run, so the actually-applied sinking
# speed is w_ref1/w_ref2 (namelist.recom &paballasting) scaled by density/viscosity/depth -- NOT
# namelist.recom &pavariables' own vdet/vdet_zoo2, which are only the inert *non*-ballasted
# fallback this run doesn't use. This instead applies w_ref1/w_ref2 directly (no
# density/viscosity/depth scaling, no max_sinking_velocity cap) to the depth-interpolated detritus
# concentrations:
#   expCproxy(depth) = DetC(depth)*w_ref1 + idetz2c(depth)*w_ref2     [mmolC/m2/d]
# NOT comparable to a real CMIP7 expC/expc_100m value -- a cheap, qualitative proxy only. Computed
# for *every* `depth` DetC/idetz2c were both actually produced at ("100m", "1000m" above) -- not
# hardcoded to "100m": a 3rd depth added there needs no matching change here.
Wref1 <- 5.0   # m/d; namelist.recom &paballasting w_ref1, identical in all 3 legs
Wref2 <- 200.0 # m/d; namelist.recom &paballasting w_ref2, identical in all 3 legs
areas <- c(NA, names(reccap2_mask), names(g19_mask)) # NA = global
for (exp in experiments) {
    for (area in areas) {
        area_seg <- paste0(if (is.na(area)) "global" else area, "_") # post.r's own `area` default is now "global", never omitted
        for (dtin in c("mon", "year")) {
            # every depth DetC/idetz2c actually produced for this `exp`/`area`/`dtin` (not assumed to be
            # "100m" alone) -- see namelist.post_fesom_recom_eval.r's own analogous `depths_of()` for the
            # "timmean" mode; intersected so a depth produced for only 1 of the 2 inputs is skipped
            depths_of <- function(var) {
                fs <- Sys.glob(file.path(pathout, "AWI-ESM-3-REcoM", "fldint", var,
                                          paste0(var, "_", dtin, "_fldint_*_", area_seg, "AWI-ESM-3-REcoM_recom_", exp$experiment, "_r1i1p1f1_gn_", exp$from, "-", exp$to, ".nc")))
                sub(paste0("^", var, "_", dtin, "_fldint_(.*)_", area_seg, ".*$"), "\\1", basename(fs))
            }
            depths <- intersect(depths_of("DetC"), depths_of("idetz2c"))
            if (length(depths) == 0) next # expected for the mode/dtin/area combination this job type doesn't produce -- not an error
            for (depth in depths) {
                fa <- file.path(pathout, "AWI-ESM-3-REcoM", "fldint", "DetC",
                                 paste0("DetC_", dtin, "_fldint_", depth, "_", area_seg, "AWI-ESM-3-REcoM_recom_", exp$experiment, "_r1i1p1f1_gn_", exp$from, "-", exp$to, ".nc"))
                fb <- file.path(pathout, "AWI-ESM-3-REcoM", "fldint", "idetz2c",
                                 paste0("idetz2c_", dtin, "_fldint_", depth, "_", area_seg, "AWI-ESM-3-REcoM_recom_", exp$experiment, "_r1i1p1f1_gn_", exp$from, "-", exp$to, ".nc"))
                if (!file.exists(fa) || !file.exists(fb)) { # shouldn't happen (just derived from `depths_of()` above), but don't trust the glob/regex blindly
                    message("skip expCproxy sum for \"", exp$experiment, "\", area=", if (is.na(area)) "global" else area, ", dtin=\"", dtin, "\", depth=\"", depth,
                             "\": DetC exists=", file.exists(fa), ", idetz2c exists=", file.exists(fb))
                    next
                }
                # varname is "expCproxy" (not "expCproxy_<depth>") -- same convention as DetC/idetz2c
                # just above: `depth` already lands in `fout` via `mode_name`_`depth` ("fldint_<depth>"),
                # so baking it into the varname itself too would just duplicate it
                fout <- file.path(pathout, "AWI-ESM-3-REcoM", "fldint", "expCproxy",
                                   paste0("expCproxy_", dtin, "_fldint_", depth, "_", area_seg, "AWI-ESM-3-REcoM_recom_", exp$experiment, "_r1i1p1f1_gn_", exp$from, "-", exp$to, ".nc"))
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
    } # for area
} # for exp

