# r

#cdo <- "/sw/spack-levante/cdo-2.6.0-akkxhz/bin/cdo"
force <- T
mc_cores <- 8 # run jobs in parallel (shared login node -- stay moderate)
cdo_nthreads <- 2

mmolC_to_PgC <- "-mulc,1.2011e-17" # mmol C --> PgC (12.011 g mol-1)
mmolC_d1_to_PgC_yr <- "-mulc,1.2011e-17 -muldpy" # mmol C d-1 --> PgC yr-1 (calendar days per year)
vars <- list()
for (v in c("co2")) { # co2 mass mixing ratio kgCO2 kg-1 air
    if (v == "co2") {
        vars[[length(vars)+1]] <- list(v=v, f="atm_remapped_1m_pl_co2_1m_pl_<year>-<year>.nc",
                                       vout="co2_ppm", mode="fldmean", cdo_post="-setunit,ppm -mulc,28.9652 -divc,44.0095 -mulc,1e6", cdo_pre="-vertmean -genlevelbounds", unit="ppm")
        vars[[length(vars)+1]] <- list(v=v, f="atm_remapped_1m_pl_co2_1m_pl_<year>-<year>.nc",
                                       vout="co2_pgc", mode="fldint", cdo_post="-setunit,PgC -mulc,2.72916e-13 -divc,9.80665", cdo_pre="-vertint -genlevelbounds", unit="PgC")
    }
}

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
        # CD leg 1: 1850-2229
        #list(experiment="AWI-ESM3-CC-LR-CMIP7-Spinup", pathin="/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.0-cc/AWI-ESM3-CC-LR-CMIP7-Spinup/outdata/lpj_guess") # , from=2060)
        # CD leg 2: 2230-2689 (ch4 coupling since 2541)
        #list(experiment="AWI-ESM3-CC-LR-CMIP7-Spinup_v351_from2230", pathin="/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.1-cc/AWI-ESM3-CC-LR-CMIP7-Spinup_v351_from2230/outdata/lpj_guess", from=2230, to=2689)
        # CD leg 4: 2690-2849
        #list(experiment="AWI-ESM3-CC-LR-CMIP7-Spinup_v352_from2690", pathin="/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.2-cc/AWI-ESM3-CC-LR-CMIP7-Spinup_v352_from2690/outdata/lpj_guess", from=2690, to=2709),
        # ED leg 1: 2850-
        list(experiment="AWI-ESM3-CC-LR-CMIP7-ED-Spinup_from2850", pathin="/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.2-cc/AWI-ESM3-CC-LR-CMIP7-ED-Spinup_from2850/outdata/oifs", from=2850, to=3149)
   )
    pathout <- "/albedo/work/user/cdanek/post"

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
            mode       = x$mode,
            cdo_pre    = x$cdo_pre,
            cdo_post   = x$cdo_post,
            pathout    = pathout
        )
    }
}

message("run `source(\"~/scripts/r/post/post.r\")` ...")
source("~/scripts/r/post/post.r")

