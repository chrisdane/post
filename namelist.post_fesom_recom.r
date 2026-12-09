# r

# namelist for post.r: activate blocks with `if (T)`; run with `Rscript namelist.post.r`

# config (optional; defaults in post.r)
#cdo <- "/sw/spack-levante/cdo-2.6.0-akkxhz/bin/cdo"
#cdo_nthreads <- 32
#dry <- T # only print the cdo commands
#force <- T # redo existing fout
#clean <- F # keep temporary files
#save_fout_an <- F # no annual mean of sub-annual time series

jobs <- list()

# 1 job per entry of `settings`, merged into `common`; NULL removes a field
expand_jobs <- function(common, settings) lapply(settings, function(d) utils::modifyList(common, d))

hostname <- Sys.info()["nodename"]
if (!grepl("levante|^l[0-9]{5}", hostname)) stop("hostname \"", hostname, "\" unknown: every `pathin`/`pathout` below is levante-specific (DKRZ `/work`, `/pool/data/AWICM`); AWI-ESM-1-REcoM never ran on albedo")

#####################################################################################################

if (F) { # awiesm3 raw fesom/recom
    jobs <- c(jobs, expand_jobs(
        common=list(
            setup   = "AWI-ESM-3-REcoM",
            model   = "fesom",
            #fpattern   = "tra0004.nc",
            fpattern = "ssh.fesom.<year>.nc",
            cdo_pre = "-setgrid,/work/ab0246/a270092/input/fesom2/core3/mesh.nc",
            #cdo_pre = "-setgrid,/work/ab0246/a270092/input/fesom2/core3/mesh.nc -vertint -genlevelbounds",
            #mode    = "select",
            mode    = "fldint",
            #mode    = "fldmean",
            pathout = "/work/ab1095/a270073/post"
        ),
        settings=list(
            #list(experiment="dp_tp2_omp1_y1_r2050_5", pathin="/work/ab1095/a270073/out/awiesm3-develop-cc/dp_tp2_omp1_y1_r2050_5/restart/fesom")
            list(experiment="pi_noxios_zstar_noiceb", pathin="/work/ab1095/a270073/out/awiesm3-v3.5.0-cc/pi_noxios_zstar_noiceb/outdata/fesom")
        )
    ))
}

if (T) { # awiesm1 raw fesom/recom
    if (F) {
        jobs <- c(jobs, expand_jobs(
            common=list(
                setup   = "AWI-ESM-1-REcoM",
                #model   = "fesom",
                model   = "recom",
                #fpattern   = "siarean_fesom_*<year>0101.nc", mode="select",
                #fpattern   = "aCO2_fesom_*<year>0101.nc", mode="select",
                #fpattern   = "pCO2s_fesom_*<year>0101.nc", mode="fldmean",
                fpattern   = "CO2f_fesom_*<year>0101.nc", mode="fldint",
                #cdo_pre    = "-shifttime,-1s"
                cdo_pre    = "-setgrid,/pool/data/AWICM/FESOM1/MESHES/core/griddes.nc",
                #cdo_pre    = "-shifttime,-1s -setgrid,/pool/data/AWICM/FESOM1/MESHES/core/griddes.nc",
                #cdo_post    = "-setgrid,/pool/data/AWICM/FESOM1/MESHES/core/griddes.nc",
                #cdo_post   = "-remapycon,r360x180 -setgrid,/pool/data/AWICM/FESOM1/MESHES/core/griddes.nc",
                pathout = "/work/ab1095/a270073/post"
            ),
            settings=list(
                #list(experiment="piControl_LUtrans1850", pathin="/work/ba1103/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/piControl_LUtrans1850/outdata/recom")
                #list(experiment="esm-piControl", pathin="/work/ba1066/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/esm-piControl/outdata/recom")
                list(experiment="esm-piControl_wout_talk_rest", pathin="/work/ab1095/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/esm-piControl_wout_talk_rest/outdata/recom", to=3207)
                #,list(experiment="esm-ssp126", pathin="/work/{ab1095,ba1103,ba1066}/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/esm-ssp126/outdata/{fesom,recom}")
                #,list(experiment="esm-ssp534-over2", pathin="/work/{ab1095,ba1103,ba1066}/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/esm-ssp534os2/outdata/{fesom,recom}")
                #,list(experiment="esm-ssp585", pathin="/work/{ab1095,ba1103,ba1066}/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/esm-ssp585/outdata/{fesom,recom}", from=2015, to=2039)
            )
        ))
    }

    # arctic (NH) sea ice area [1e6 km2] of raw fesom (raw ssp126, ssp534-over2 and ssp585 fesom output not available anymore --> cmorized block)
    # 1) fesom diagnostic siarean (NH sea ice area) via mode="select"
    # 2) sum of sic [fraction] * cell area over the NH via fldint: -setgrid with the griddes provides its cell_area, which fldint
    #    multiplies with, i.e. fldsum(sic * cell_area) over the NH cells (no mesh node at lat = 0);
    #    = cdo -fldsum -sellonlatbox,-180,180,0,90 -mul [ [ -select,name=cell_area <griddes> ] [ -select,name=sic sic* ] ];
    #    agrees with 1) within 0.1%
    if (T) {
        seaice_raw <- list(
            list(fpattern="siarean_fesom_*<year>0101.nc", varnamein="siarean", mode="select"),
            list(fpattern="sic_fesom_*<year>0101.nc", varnamein="sic", mode="fldint", area="NH",
                 cdo_pre="-sellonlatbox,-180,180,0,90 -setgrid,/pool/data/AWICM/FESOM1/MESHES/core/griddes.nc",
                 cdo_post="-setunit,'1e6 km2' -mulc,1e-12") # m2 --> 1e6 km2
        )
        seaice_exps <- list(
            list(experiment="historical2", pathin="/work/ba1066/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/historical2/outdata/fesom"),
            list(experiment="esm-hist", pathin="/work/ba1066/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/esm-hist/outdata/fesom"),
            list(experiment="esm-ssp126", pathin="/work/ba1066/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/esm-ssp126/outdata/fesom"),
            list(experiment="esm-ssp534os2", pathin="/work/ba1066/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/esm-ssp534os2/outdata/fesom"),
            list(experiment="esm-ssp585", pathin="/work/ba1066/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/esm-ssp585/outdata/fesom")
        )
        jobs <- c(jobs, expand_jobs(
            common=list(setup="AWI-ESM-1-REcoM", model="fesom", pathout="/work/ab1095/a270073/post"),
            settings=unlist(lapply(seaice_exps, function(e) lapply(seaice_raw, function(v) c(e, v))), recursive=F)
        ))
    }

    # spatial sea ice concentration sic [fraction] of raw fesom (select) for ~/proj/carbon/paper_awi-esm/calc_hyst.r;
    # esm-ssp585 until 2039 and esm-ssp534os2 from 2040 are concatenated there (as for pCO2s)
    if (T) {
        jobs <- c(jobs, expand_jobs(
            common=list(setup="AWI-ESM-1-REcoM", model="fesom", pathout="/work/ab1095/a270073/post",
                        fpattern="sic_fesom_*<year>0101.nc", varnamein="sic", mode="select"),
            settings=list(
                list(experiment="esm-ssp126", pathin="/work/ba1066/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/esm-ssp126/outdata/fesom"),
                list(experiment="esm-ssp585", pathin="/work/ba1066/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/esm-ssp585/outdata/fesom", to=2039),
                list(experiment="esm-ssp534os2", pathin="/work/ba1066/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/esm-ssp534os2/outdata/fesom", from=2040)
            )
        ))
    }

    # spatial mixed layer depth mlotst [m, > 0] after holte and talley 2009 (density threshold 0.03 kg m-3; mldHT09 post of
    # ~/scripts/r/mldHT09/calc_mldHT09.r; negative --> positive as cmor_awi12.r) for ~/proj/carbon/paper_awi-esm/calc_hyst.r;
    # esm-ssp585 until 2039 and esm-ssp534os2 from 2040 are concatenated there
    if (T) {
        jobs <- c(jobs, expand_jobs(
            common=list(setup="AWI-ESM-1-REcoM", model="fesom", pathout="/work/ab1095/a270073/post",
                        fpattern="*_so_fesom_mon_<year>0101_levelwise_0-5900m_mldHT09.nc", varnamein="mldepthdensp030_m",
                        varnameout="mlotst", mode="select", cdo_post="-mulc,-1"),
            settings=list(
                list(experiment="esm-ssp126", pathin="/work/ba1066/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/esm-ssp126/outdata/post/fesom/mldHT09"),
                list(experiment="esm-ssp585", pathin="/work/ba1066/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/esm-ssp585/outdata/post/fesom/mldHT09", to=2039),
                list(experiment="esm-ssp534os2", pathin="/work/ba1066/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/esm-ssp534os2/outdata/post/fesom/mldHT09", from=2040)
            )
        ))
    }
} # awiesm1 raw fesom/recom

if (T) { # awiesm1 cmorized
    if (F) {
        jobs <- c(jobs, expand_jobs(
            common=list(
                setup   = "AWI-ESM-1-REcoM", # no `model`: cmorized
                fpattern   = "spco2_Omon_*_<from>01-<to>12.nc",
                mode    = "select",
                #mode    = "fldmean",
                pathout = "/work/ab1095/a270073/post",
                grid    = "gr1"
            ),
            settings=list(
                list(experiment="ssp126", pathin="/work/ik1017/ESGF_Buff/CMIP6/CMIP/AWI/AWI-ESM-1-REcoM_tmp/ScenarioMIP/AWI/AWI-ESM-1-REcoM/ssp126/r1i1p1f1")
                ,list(do=F, experiment="ssp534-over", pathin="/work/ik1017/ESGF_Buff/CMIP6/CMIP/AWI/AWI-ESM-1-REcoM_tmp/ScenarioMIP/AWI/AWI-ESM-1-REcoM/ssp534-over/r1i1p1f1")
                ,list(do=F, experiment="ssp585", pathin="/work/ik1017/ESGF_Buff/CMIP6/CMIP/AWI/AWI-ESM-1-REcoM_tmp/ScenarioMIP/AWI/AWI-ESM-1-REcoM/ssp585/r1i1p1f1", from=2015, to=2039)
            )
        ))
    }

    # arctic (NH) sea ice area [1e6 km2] of cmorized ssp126, ssp534-over and ssp585 (raw fesom output not available anymore)
    # 1) siarean (gn; NH sea ice area) via mode="select"
    # 2) sum of siconc [%] * areacello (gr1 ocean area of the cell) over the NH via fldint with the cell areas set to the
    #    cmorized Ofx areacello of the experiment; agrees with 1) within 0.1%
    #    - masklonlatbox, not sellonlatbox: sellonlatbox makes a new grid and drops the areas of setgridarea
    #    - needs the corrected gr1 areacello (target cell area * ocean fraction; cmor_awi12.r since 2026-11-11)
    if (T) {
        seaice_exps <- c("ssp126"="/work/ik1017/ESGF_Buff/CMIP6/CMIP/AWI/AWI-ESM-1-REcoM_tmp/ScenarioMIP/AWI/AWI-ESM-1-REcoM/ssp126/r1i1p1f1",
                         "ssp534-over2"="/work/ik1017/ESGF_Buff/CMIP6/CMIP/AWI/AWI-ESM-1-REcoM_tmp/ScenarioMIP/AWI/AWI-ESM-1-REcoM/ssp534-over/r1i1p1f1", # name as raw
                         "ssp585"="/work/ik1017/ESGF_Buff/CMIP6/CMIP/AWI/AWI-ESM-1-REcoM_tmp/ScenarioMIP/AWI/AWI-ESM-1-REcoM/ssp585/r1i1p1f1")
        seaice_cmor <- list()
        for (expname in names(seaice_exps)) {
            areacello <- Sys.glob(paste0(seaice_exps[expname], "/Ofx/areacello/gr1/v*/areacello_Ofx_*_gr1.nc"))
            if (length(areacello) != 1) stop("found ", length(areacello), " gr1 areacello files of ", expname, "; must be 1")
            seaice_cmor <- c(seaice_cmor, list(
                list(experiment=expname, pathin=paste0(seaice_exps[expname], "/SImon"),
                     fpattern="siarean_SImon_*_<from>01-<to>12.nc", varnamein="siarean", mode="select", grid="gn"),
                list(experiment=expname, pathin=paste0(seaice_exps[expname], "/SImon"),
                     fpattern="siconc_SImon_*_<from>01-<to>12.nc", varnamein="siconc", varnameout="sic", # as raw fesom
                     mode="fldint", area="NH", grid="gr1",
                     cdo_pre=paste0("-masklonlatbox,-180,180,0,90 -setgridarea,", areacello),
                     cdo_post="-setunit,'1e6 km2' -mulc,1e-14") # % --> fraction; m2 --> 1e6 km2
            ))
        }
        jobs <- c(jobs, expand_jobs(
            common=list(setup="AWI-ESM-1-REcoM", pathout="/work/ab1095/a270073/post"),
            settings=seaice_cmor
        ))
    }

    # spatial sea ice concentration of cmorized siconc [%] --> sic [fraction] as raw fesom (select, gr1) for
    # ~/proj/carbon/paper_awi-esm/calc_hyst.r; ssp585 until 2039 and ssp534-over from 2040 are concatenated there
    if (T) {
        esgf <- "/work/ik1017/ESGF_Buff/CMIP6/CMIP/AWI/AWI-ESM-1-REcoM_tmp/ScenarioMIP/AWI/AWI-ESM-1-REcoM"
        jobs <- c(jobs, expand_jobs(
            common=list(setup="AWI-ESM-1-REcoM", pathout="/work/ab1095/a270073/post", # no `model`: cmorized
                        fpattern="siconc_SImon_*_<from>01-<to>12.nc", varnamein="siconc", varnameout="sic", # as raw fesom
                        mode="select", grid="gr1", cdo_post="-setunit,1 -mulc,0.01"), # % --> fraction
            settings=list(
                list(experiment="ssp126", pathin=paste0(esgf, "/ssp126/r1i1p1f1/SImon")),
                list(experiment="ssp585", pathin=paste0(esgf, "/ssp585/r1i1p1f1/SImon"), to=2039),
                list(experiment="ssp534-over2", pathin=paste0(esgf, "/ssp534-over/r1i1p1f1/SImon"), from=2040) # name as raw
            )
        ))
    }

    # spatial mixed layer depth of cmorized mlotst [m] (= mldHT09 post of cmor_awi12.r) (select, gr1) for
    # ~/proj/carbon/paper_awi-esm/calc_hyst.r; ssp585 until 2039 and ssp534-over from 2040 are concatenated there
    if (T) {
        esgf <- "/work/ik1017/ESGF_Buff/CMIP6/CMIP/AWI/AWI-ESM-1-REcoM_tmp/ScenarioMIP/AWI/AWI-ESM-1-REcoM"
        jobs <- c(jobs, expand_jobs(
            common=list(setup="AWI-ESM-1-REcoM", pathout="/work/ab1095/a270073/post", # no `model`: cmorized
                        fpattern="mlotst_Omon_*_<from>01-<to>12.nc", varnamein="mlotst", mode="select", grid="gr1"),
            settings=list(
                list(experiment="ssp126", pathin=paste0(esgf, "/ssp126/r1i1p1f1/Omon/mlotst/gr1/v20260804")),
                list(experiment="ssp585", pathin=paste0(esgf, "/ssp585/r1i1p1f1/Omon/mlotst/gr1/v20260804"), to=2039),
                list(experiment="ssp534-over2", pathin=paste0(esgf, "/ssp534-over/r1i1p1f1/Omon/mlotst/gr1/v20260804"), from=2040) # name as raw
            )
        ))
    }

    # 4D (lon, lat, lev, time) annual dissic [mol m-3] of cmorized Oyr (select, gr1) of conc and esm runs for
    # ~/proj/carbon/paper_awi-esm/calc_hyst.r; ssp585 until 2039 and ssp534-over from 2040 are concatenated there;
    # large --> saved in ba1066
    if (T) {
        esgf <- "/work/ik1017/ESGF_Buff/CMIP6/CMIP/AWI/AWI-ESM-1-REcoM_tmp/ScenarioMIP/AWI/AWI-ESM-1-REcoM"
        cmor <- "/work/ba1066/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800"
        jobs <- c(jobs, expand_jobs(
            common=list(setup="AWI-ESM-1-REcoM", pathout="/work/ba1066/a270073/post", # no `model`: cmorized
                        fpattern="dissic_Oyr_*_<from>-<to>.nc", varnamein="dissic", mode="select", grid="gr1"),
            settings=list(
                list(experiment="ssp126", pathin=paste0(esgf, "/ssp126/r1i1p1f1/Oyr/dissic/gr1/v20260804")),
                list(experiment="ssp585", pathin=paste0(esgf, "/ssp585/r1i1p1f1/Oyr/dissic/gr1/v20260804"), to=2039),
                list(experiment="ssp534-over2", pathin=paste0(esgf, "/ssp534-over/r1i1p1f1/Oyr/dissic/gr1/v20260804"), from=2040), # name as raw
                list(experiment="esm-ssp126", pathin=paste0(cmor, "/esm-ssp126/outdata/post/cmor/CMIP6/AWI-Edriven/AWI/AWI-ESM-1-REcoM/esm-ssp126/r1i1p1f1/Oyr/dissic/gr1/v20260804")),
                list(experiment="esm-ssp585", pathin=paste0(cmor, "/esm-ssp585/outdata/post/cmor/CMIP6/C4MIP/AWI/AWI-ESM-1-REcoM/esm-ssp585/r1i1p1f1/Oyr/dissic/gr1/v20260804"), to=2039),
                list(experiment="esm-ssp534os2", pathin=paste0(cmor, "/esm-ssp534os2/outdata/post/cmor/CMIP6/CDRMIP/AWI/AWI-ESM-1-REcoM/esm-ssp534-over/r1i1p1f1/Oyr/dissic/gr1/v20260804"), from=2040) # name as raw
            )
        ))
    }

    # 4D (lon, lat, lev, time) annual thetao [degC] and so [psu] of cmorized Omon (no Oyr; annual means via cdo_pre
    # yearmonmean, no monthly 4D files) (select, gr1) of conc and esm runs for ~/proj/carbon/paper_awi-esm/calc_hyst.r;
    # ssp585 until 2039 and ssp534-over from 2040 are concatenated there; large --> saved in ba1066
    if (T) {
        esgf <- "/work/ik1017/ESGF_Buff/CMIP6/CMIP/AWI/AWI-ESM-1-REcoM_tmp/ScenarioMIP/AWI/AWI-ESM-1-REcoM"
        cmor <- "/work/ba1066/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800"
        for (v in c("thetao", "so")) {
            jobs <- c(jobs, expand_jobs(
                common=list(setup="AWI-ESM-1-REcoM", pathout="/work/ba1066/a270073/post", # no `model`: cmorized
                            fpattern=paste0(v, "_Omon_*_<from>01-<to>12.nc"), varnamein=v, mode="select", grid="gr1",
                            cdo_pre="-yearmonmean", dtin="year"),
                settings=list(
                    list(experiment="ssp126", pathin=paste0(esgf, "/ssp126/r1i1p1f1/Omon/", v, "/gr1/v20260804")),
                    list(experiment="ssp585", pathin=paste0(esgf, "/ssp585/r1i1p1f1/Omon/", v, "/gr1/v20260804"), to=2039),
                    list(experiment="ssp534-over2", pathin=paste0(esgf, "/ssp534-over/r1i1p1f1/Omon/", v, "/gr1/v20260804"), from=2040), # name as raw
                    list(experiment="esm-ssp126", pathin=paste0(cmor, "/esm-ssp126/outdata/post/cmor/CMIP6/AWI-Edriven/AWI/AWI-ESM-1-REcoM/esm-ssp126/r1i1p1f1/Omon/", v, "/gr1/v20260804")),
                    list(experiment="esm-ssp585", pathin=paste0(cmor, "/esm-ssp585/outdata/post/cmor/CMIP6/C4MIP/AWI/AWI-ESM-1-REcoM/esm-ssp585/r1i1p1f1/Omon/", v, "/gr1/v20260804"), to=2039),
                    list(experiment="esm-ssp534os2", pathin=paste0(cmor, "/esm-ssp534os2/outdata/post/cmor/CMIP6/CDRMIP/AWI/AWI-ESM-1-REcoM/esm-ssp534-over/r1i1p1f1/Omon/", v, "/gr1/v20260804"), from=2040) # name as raw
                )
            ))
        }
    }
}


if (length(jobs) == 0) stop("no job activated; flip at least one `if (T)`/`if (F)` above to `if (T)`")

message("run `source(\"~/scripts/r/post/post.r\")` ...")
source("~/scripts/r/post/post.r")
