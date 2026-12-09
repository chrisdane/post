# r

# namelist for plot.r: activate blocks with `if (T)`; run with `Rscript namelist.plot.r`

# config (optional; defaults in plot.r)
#dry <- T # only check what would be plotted
#res <- 300
#default_cols <- c("black", "red", "blue")

force <- T # redo existing fout

hostname <- Sys.info()["nodename"]
if (grepl("levante|^l[0-9]{5}", hostname)) { # levante; compute nodes: l12345
    pathpost <- c("/work/ab1095/a270073/post", "/work/ba1103/a270073/post") # search order; derived files go to the 1st
    pathplot <- "/work/ab1095/a270073/plots"
} else if (grepl("albedo|^prod-[0-9]+$", hostname)) { # albedo; login nodes: albedo1/2; compute nodes: prod-123
    cdo <- "/albedo/home/cdanek/sw/cdo/cdo-2.6.6_1/install/bin/cdo"
    pathpost <- "/albedo/work/user/cdanek/post"
    pathplot <- "/albedo/work/user/cdanek/plots"
} else {
    stop("hostname \"", hostname, "\" unknown: set `pathpost` and `pathplot` for it")
}

#####################################################################################################

setup <- "AWI-ESM-3-REcoM"
plots <- list()
if (T) {
    plots[[length(plots)+1]] <- list(
        datas=list(
            list(fin=paste0(setup, "/fldint/CO2f/CO2f_year_fldint_", setup, "_recom_AWI-ESM3-CC-LR-CMIP7-Spinup_v351_from2230_r1i1p1f1_gn_1850-2339.nc"), ylab="flux [PgC/yr] (>0: into ocean)")
        ),
        fout=paste0(pathplot, "/", setup, "/fldint/CO2f/CO2f_year_fldint_", setup, "_recom_AWI-ESM3-CC-LR-CMIP7-Spinup_v351_from2230_1850-2339.png")
    )
}

#####################################################################################################

if (length(plots) == 0) stop("no plot activated; flip at least one `if (T)`/`if (F)` above to `if (T)`")

message("run `source(\"~/scripts/r/post/plot.r\")` ...")
source("~/scripts/r/post/plot.r")

