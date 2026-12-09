# r

force <- T
mc_cores <- 8 # run jobs in parallel (shared login node -- stay moderate)
cdo_nthreads <- 2

mmolC_to_PgC <- "-mulc,1.2011e-17" # mmol C --> PgC (12.011 g mol-1)
mmolC_d1_to_PgC_yr <- "-mulc,1.2011e-17 -muldpy" # mmol C d-1 --> PgC yr-1 (calendar days per year)
vars <- list()
for (v in c("co2_ppm", "co2_pgc")) {
    if (any(v == c("co2_ppm", "co2_pgc"))) {
        tmp <- list(v="co2",
                    #f="atm_remapped_1m_pl_co2_1m_pl_<year>-<year>.nc" # old
                    f="atm_remapped_1m_pl_co2_<year>-<year>.nc" # new
                    #f="atmos_mon_ml_co2_<year>-<year>.nc" # new2
                    )
    }
    if (v == "co2_ppm") { tmp$vout="co2_ppm"; tmp$mode_name="volmean"; tmp$mode="fldmean"; tmp$cdo_post="-setunit,ppm -mulc,28.9652 -divc,44.0095 -mulc,1e6"; tmp$cdo_pre="-vertmean -genlevelbounds"; tmp$unit="ppm" }
    if (v == "co2_pgc") { tmp$vout="co2_pgc"; tmp$mode_name="volint"; tmp$mode="fldint"; tmp$cdo_post="-setunit,PgC -mulc,2.72916e-13 -divc,9.80665"; tmp$cdo_pre="-vertint -genlevelbounds"; tmp$unit="PgC" }
    vars[[length(vars)+1]] <- tmp
} # which v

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
        # CD leg 1: 1850-2229 (0-379)
        #list(experiment="AWI-ESM3-CC-LR-CMIP7-Spinup", pathin="/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.0-cc/AWI-ESM3-CC-LR-CMIP7-Spinup/outdata/oifs", from=1850, to=2229) # old: atm_remapped_1m_pl_co2_1m_pl_<year>-<year>.nc"
        # CD leg 2: 2230-2689 (380-839) (ch4 coupling since 2541)
        #,list(experiment="AWI-ESM3-CC-LR-CMIP7-Spinup_v351_from2230", pathin="/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.1-cc/AWI-ESM3-CC-LR-CMIP7-Spinup_v351_from2230/outdata/oifs", from=2230, to=2604) # old: atm_remapped_1m_pl_co2_1m_pl_<year>-<year>.nc"
        #list(experiment="AWI-ESM3-CC-LR-CMIP7-Spinup_v351_from2230", pathin="/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.1-cc/AWI-ESM3-CC-LR-CMIP7-Spinup_v351_from2230/outdata/oifs", from=2605, to=2659) # new: atm_remapped_1m_pl_co2_<year>-<year>.nc
        #,list(experiment="AWI-ESM3-CC-LR-CMIP7-Spinup_v351_from2230", pathin="/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.1-cc/AWI-ESM3-CC-LR-CMIP7-Spinup_v351_from2230/outdata/oifs", from=2660, to=2689) # old: atm_remapped_1m_pl_co2_1m_pl_<year>-<year>.nc"
        # CD leg 4: 2690-2849 (840-999)
        #,list(experiment="AWI-ESM3-CC-LR-CMIP7-Spinup_v352_from2690", pathin="/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.2-cc/AWI-ESM3-CC-LR-CMIP7-Spinup_v352_from2690/outdata/oifs", from=2690, to=2839) # old: atm_remapped_1m_pl_co2_1m_pl_<year>-<year>.nc
        #,list(experiment="AWI-ESM3-CC-LR-CMIP7-Spinup_v352_from2690", pathin="/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.2-cc/AWI-ESM3-CC-LR-CMIP7-Spinup_v352_from2690/outdata/oifs", from=2840, to=2849) # new: atm_remapped_1m_pl_co2_<year>-<year>.nc
        # ED leg 1: 2850-3149 (1000-1299)
        #list(experiment="AWI-ESM3-CC-LR-CMIP7-ED-Spinup_from2850", pathin="/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.2-cc/AWI-ESM3-CC-LR-CMIP7-ED-Spinup_from2850/outdata/oifs", from=2850, to=3149) # old: atm_remapped_1m_pl_co2_1m_pl_<year>-<year>.nc
        # esm-piControl: 3150-3384 (1300-1534)
        list(experiment="AWI-ESM3-CC-LR-CMIP7-esm-piControl", pathin="/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.2-cc/AWI-ESM3-CC-LR-CMIP7-esm-piControl/outdata/oifs", from=3150, to=3384) # new: atm_remapped_1m_pl_co2_<year>-<year>.nc
        #list(experiment="AWI-ESM3-CC-LR-CMIP7-esm-piControl", pathin="/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.2-cc/AWI-ESM3-CC-LR-CMIP7-esm-piControl/outdata/oifs", from=3150, to=3384) # new2: atmos_mon_ml_co2_<year>-<year>.nc
        # esm-hist:
    )
    pathout <- "/albedo/work/user/cdanek/post"

} else {
    stop("hostname \"", hostname, "\" unknown: set `cdo` and `pathout` for it")
} # which setting

#####################################################################################################

jobs <- list()
for (exp in experiments) {
    for (x in vars) {
        jobs[[length(jobs) + 1]] <- list(
            setup      = "AWI-ESM-3-REcoM",
            model      = "oifs",
            experiment = exp$experiment,
            pathin     = exp$pathin,
            from       = exp$from,
            to         = exp$to,
            fpattern   = x$f,
            varnamein  = x$v,
            varnameout = x$vout,
            mode_name  = x$mode_name,
            mode       = x$mode,
            cdo_pre    = x$cdo_pre,
            cdo_post   = x$cdo_post,
            pathout    = pathout
        )
    }
}

message("run `source(\"~/scripts/r/post/post.r\")` ...")
source("~/scripts/r/post/post.r")

