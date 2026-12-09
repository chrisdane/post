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
if (grepl("levante|^l[0-9]{5}", hostname)) { # levante; compute nodes: l12345
    pathout <- "/work/ab1095/a270073/post"
} else {
    stop("hostname \"", hostname, "\" unknown: set `pathout` for it (AWI-ESM-1-REcoM only ever ran on levante)")
}

#####################################################################################################

if (T) { # awiesm1 raw echam/jsbach
    jobs <- c(jobs, expand_jobs(
        common=list(
            setup   = "AWI-ESM-1-REcoM",
            model   = "echam6", varnamein="co2_burden", fpattern="*_<year><mon>.01_co2", code="*_<year><mon>.01_co2.codes", mode="fldmean",
            #model   = "jsbach",
            pathout = pathout
        ),
        settings=list(
            list(
                experiment = "ssp126",
                pathin     = "/work/{ab1095,ba1103,ba1066}/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/ssp126/outdata/{echam,jsbach}"
            )
            ,list(
                experiment = "ssp534-over2",
                pathin     = "/work/{ab1095,ba1103,ba1066}/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/ssp534-over2/outdata/{echam,jsbach}"
            )
            ,list(
                experiment = "ssp585",
                pathin     = "/work/{ab1095,ba1103,ba1066}/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/ssp585/outdata/{echam,jsbach}"
                ,from  = 2015
                ,to    = 2039
            )
            ,list(
                experiment = "esm-ssp126",
                pathin     = "/work/{ab1095,ba1103,ba1066}/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/esm-ssp126/outdata/{echam,jsbach}"
            )
            ,list(
                experiment = "esm-ssp534-over2",
                pathin     = "/work/{ab1095,ba1103,ba1066}/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/esm-ssp534os2/outdata/{echam,jsbach}"
            )
            ,list(
                experiment = "esm-ssp585",
                pathin     = "/work/{ab1095,ba1103,ba1066}/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/esm-ssp585/outdata/{echam,jsbach}"
                ,from  = 2015
                ,to    = 2039
            )
        )
    ))
}


# esm-ssp534os2: global integrals (fldint) of the co2 stream variables used in ~/proj/carbon/paper_awi-esm/plot_awiesm.r;
# from 2040 (the broken Feb 2040 *_co2 file was restored from tape in 2026-11); name as in plot_awiesm.r
if (T) {
    co2_vars <- c("co2_burden", "co2_flx_ocean", "co2_flx_land", "co2_flx_anthro", "co2_flx_lcc", "co2_flx_harvest",
                  "co2_flx_npp", "co2_flx_resp", "co2_flux_corr", "co2_emis",
                  "co2_flx_fire", "co2_flx_herb") # not used in plot_awiesm.r
    jobs <- c(jobs, expand_jobs(
        common=list(setup="AWI-ESM-1-REcoM", model="echam6", experiment="esm-ssp534os2",
                    pathin="/work/ba1066/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/esm-ssp534os2/outdata/echam",
                    fpattern="*_<year><mon>.01_co2", code="*_<year><mon>.01_co2.codes", mode="fldint",
                    from=2040, to=2100, pathout=pathout),
        settings=lapply(co2_vars, function(v) list(varnamein=v))
    ))
}


# co2_flx_ocean and co2_flx_land fields [kg CO2 m-2 s-1; >0: into the atmosphere] (monthly `select`; post.r also writes
# the annual means) for the hysteresis metrics of ~/proj/carbon/paper_awi-esm/calc_hyst.r: ssp126/esm-ssp126 2015-2100,
# ssp585/esm-ssp585 2015-2039 + ssp534-over2/esm-ssp534os2 2040-2100 (concatenated in calc_hyst.r)
if (T) {
    co2_flx_runs <- list(list(experiment="ssp126", from=2015, to=2100),
                         list(experiment="ssp585", from=2015, to=2039),
                         list(experiment="ssp534-over2", from=2040, to=2100),
                         list(experiment="esm-ssp126", from=2015, to=2100),
                         list(experiment="esm-ssp585", from=2015, to=2039),
                         list(experiment="esm-ssp534os2", from=2040, to=2100))
    for (v in c("co2_flx_ocean", "co2_flx_land")) {
        jobs <- c(jobs, expand_jobs(
            common=list(setup="AWI-ESM-1-REcoM", model="echam6", varnamein=v, mode="select",
                        fpattern="*_<year><mon>.01_co2", code="*_<year><mon>.01_co2.codes",
                        pathout=pathout),
            settings=lapply(co2_flx_runs, function(r) c(r, pathin=paste0("/work/{ab1095,ba1103,ba1066}/a270073/out/awicm-1.0-recom/awi-esm-1-1-lr_kh800/",
                                                                         r$experiment, "/outdata/echam")))
        ))
    }
}


if (length(jobs) == 0) stop("no job activated; flip at least one `if (T)`/`if (F)` above to `if (T)`")

message("run `source(\"~/scripts/r/post/post.r\")` ...")
source("~/scripts/r/post/post.r")
