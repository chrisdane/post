# r

# plot post files from namelist.post_fesom_recom_spinup.r

force <- F # redo existing fout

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

# experiments as in namelist.post_fesom_recom_spinup.r; overlaid in the per-variable plots
if (T) {
    setup <- "AWI-ESM-3-REcoM"
    if (T) { # single
        experiments <- list(
            #list(experiment="pi_noxios", from=1850, to=1858, col="black")
            #list(experiment="AWI-ESM3-CC-LR-CMIP7-Spinup", from=1850, to=2229, col="black")
            #,list(experiment="AWI-ESM3-CC-LR-CMIP7-Spinup_v351_from2230", from=2230, to=2389, col="black")
            list(experiment="AE3CC_CD_pi", from=1850, to=2849, col="black")
            #,list(experiment="AWI-ESM3-CC-LR-CMIP7-ED-Spinup_from2850", from=2850, to=3149, col="black") # E-driven leg 1: 2850-3149 (1001-1300)
            #,list(experiment="AWI-ESM3-CC-LR-CMIP7-esm-piControl", from=3150, to=3399, col="black") # esm-piControl: 3150-3399, ongoing (1301-)
            #list(experiment="AE3CC_ED_pi", from=2850, to=3399, col="black")
        )
    } else if (F) { # several experiments
        experiments <- list(
            list(experiment="AE3CC_CD_pi", from=1850, to=2849, col="black"), # CD pi spinup years 1-1000
            list(experiment="AWI-ESM3-CC-LR-CMIP7-ED-Spinup_from2850", from=2850, to=3149, col=mycols(2)[2])
            #list(experiment="AWI-ESM3-CC-LR-CMIP7-esm-piControl", from=3150, to=3219, col="#009E73") # esm-piControl: 3150-3399, ongoing (1301-
            #list(experiment="AE3CC_ED_pi", from=2850, to=3399, col=mycols(2)[2]), # ED pi spinup years 1-1000
        )
    }

    vars <- list()
    vars[[length(vars)+1]] <- list(v="temp", unit="degC", mode_name="fldmean")
    vars[[length(vars)+1]] <- list(v="salt", unit="psu", mode_name="fldmean")
    for (v in c("DIC", "Alk", "DIN", "DSi", "DFe", "O2")) vars[[length(vars)+1]] <- list(v=v, unit="mmol m-3", mode_name="fldmean")
    for (v in c("benC", "benCalc")) vars[[length(vars)+1]] <- list(v=v, unit="PgC", mode_name="fldint") # fldint pool 2d
    for (v in c("CO2f", "GPPd", "GPPn", "NPPd", "NPPn")) vars[[length(vars)+1]] <- list(v=v, unit="PgC/yr", fac=1, signed=T, mode_name="fldint") # fldint flux 2d; >0: into the ocean, i.e. uptake by biota/ocean
    for (v in c("DetC", "DetCalc", "DiaC", "DIC", "DOC", "HetC", "idetz2c", "idetz2calc", "PhyC", "PhyCalc", "Zoo2C", "Zoo3C")) vars[[length(vars)+1]] <- list(v=v, unit="PgC", mode_name="volint") # volint pool 3d
    for (v in c("calcdiss", "calcif", "docexd", "docexn", "respd", "respmacro", "respmeso", "respmicro", "respn")) { # volint flux 3d; >0: into the ocean, i.e. uptake by biota/ocean; releases (resp, calcdiss) flipped
        vars[[length(vars)+1]] <- list(v=v, unit="PgC/yr", fac=if (grepl("^resp|^calcdiss", v)) -1 else 1, signed=!grepl("^docex", v), mode_name="volint")
    }

} # which setting

#####################################################################################################

# post file `f`: 1st existing in `pathpost`, else in the 1st `pathpost`
ppost <- function(f) unname(sapply(f, function(x) { hits <- file.path(pathpost, x); hits <- hits[file.exists(hits)]; if (length(hits) > 0) hits[1] else file.path(pathpost[1], x) }))
# real post.r variable name -> its own `mode_name` (from `vars`' own tag above)
mode_name_of <- setNames(vapply(vars, function(x) if (is.null(x$mode_name)) "fldint" else x$mode_name, character(1)), vapply(vars, "[[", character(1), "v"))
# `mk()`-derived sums/budget terms below: each tagged by its own real, uniform source components' mode --
# cBiomass/cPOC/cPIC/respPhy/respZoo (all-volint components) and cBenthos/NPP/GPP (all-fldint components).
# `cOcean` is the 1 genuinely mixed sum (every pelagic pool, volint, PLUS `cBenthos`, fldint) -- filed under
# volint, its dominant component; dcOceanDt/cOceanBudgetResidual (both derived straight from `cOcean`) follow
# it. Any name not listed here (there shouldn't be any) keeps the "fldint" default below
mode_name_of <- c(mode_name_of, c(cBiomass="volint", cPOC="volint", cPIC="volint", cBenthos="fldint",
                                  NPP="fldint", GPP="fldint", respPhy="volint", respZoo="volint",
                                  cOcean="volint", dcOceanDt="volint", cOceanBudgetResidual="volint"))
# mirrors namelist.post_fesom_recom_spinup.r's own "add model" loop: temp/salt are FESOM's own physical
# ocean variables, everything else here is a REcoM tracer/diagnostic
model_of <- function(v) ifelse(v %in% c("temp", "salt"), "fesom", "recom") # vectorized: `fin()` is also called with vector `v` (e.g. `p(sums[[s]])`)
fin <- function(v, exp, mode_name=ifelse(v %in% names(mode_name_of), mode_name_of[v], "fldint")) {
    paste0(setup, "/", mode_name, "/", v, "/", v, "_year_", mode_name, "_global_", setup, "_", model_of(v), "_", exp$experiment, "_r1i1p1f1_gn_", exp$from, "-", exp$to, ".nc") # "_global_": post.r's own `area` default
}
exps_str <- paste(sapply(experiments, "[[", "experiment"), collapse="_vs_")
# `mode_name` [o]: which mode's dir this composite/cbudget plot's own fout lands in -- a plot combining
# several differently-moded series (not summed, just overlaid, e.g. cflux_main's fldint GPP/NPP next to
# volint respPhy/respZoo) has no single correct answer and keeps the "fldint" default
fout <- function(name, exp, mode_name="fldint") paste0(pathplot, "/", setup, "/", mode_name, "/cbudget/", name, "_", mode_name, "_", setup, "_recom_", exp$experiment, "_<plot_from>-<plot_to>.", c("png"))
#fout <- function(name, exp, mode_name="fldint") paste0(pathplot, "/", setup, "/", mode_name, "/cbudget/", name, "_", mode_name, "_", setup, "_recom_", exp$experiment, "_<plot_from>-<plot_to>.", c("png", "pdf"))

# sums and budget terms without own recom output, made here with cdo
mk <- function(vout, cmd, exp) {
    f <- ppost(fin(vout, exp))
    if (force || !file.exists(f)) {
        dir.create(dirname(f), recursive=T, showWarnings=F)
        cmd <- paste0("cdo -O -s -setname,", vout, " ", cmd, " ", f)
        message("run `", cmd, "` ...")
        if (system(cmd) != 0) stop("cdo failed")
    }
}
sums <- list(cBiomass=c("PhyC", "DiaC", "HetC", "Zoo2C", "Zoo3C"), # living
             cPOC=c("DetC", "idetz2c"),                            # detritus
             cPIC=c("PhyCalc", "DetCalc", "idetz2calc"),           # calcite in phytoplankton and detritus
             cBenthos=c("benC", "benCalc"),
             NPP=c("NPPd", "NPPn"), GPP=c("GPPd", "GPPn"),
             respPhy=c("respd", "respn"), respZoo=c("respmicro", "respmeso", "respmacro"))
sums$cOcean <- c("DIC", "DOC", sums$cBiomass, sums$cPOC, sums$cPIC, sums$cBenthos)
# `mode_name_of`'s name-indexed lookup (inside `fin()`'s default) only ever returns the 1st match for a
# duplicate `v` -- "DIC" is tagged twice in `vars` above (once "fldmean", a monitoring profile; once
# "volint", the pool actually summed into cOcean below), and the "fldmean" entry comes first, so the
# unqualified lookup silently resolved to the wrong (fldmean, depth-profile) file here, making `cdo
# enssum` combine a fldmean DIC file with volint DOC/cBiomass/cPOC/cPIC/cBenthos pool files -- different
# modes, different dims. Override "DIC" explicitly to "volint" for this sum/budget resolution only
mode_name_of_sum <- mode_name_of
mode_name_of_sum["DIC"] <- "volint"
for (exp in experiments) {
    p <- function(v) ppost(fin(v, exp, mode_name=ifelse(v %in% names(mode_name_of_sum), mode_name_of_sum[v], "fldint")))
    for (s in names(sums)) mk(s, paste0("-enssum ", paste(p(sums[[s]]), collapse=" ")), exp)
    # annual means: the change between 2 years ~ the mean flux of these 2 years (1st year dropped)
    mk("dcOceanDt", paste0("-deltat ", p("cOcean")), exp)
    mk("cOceanBudgetResidual", paste0("-sub ", p("dcOceanDt"), " -runmean,2 ", p("CO2f")), exp)
}

comp_cols <- c("black", "#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7", "grey50", "red")
datas_of <- function(comps, exp, sum=NULL) lapply(seq_along(comps), function(i) {
    # same "DIC" duplicate-name issue as `mode_name_of_sum` above -- these plots are pool-composition
    # overlays (e.g. "DIC"/"cOcean"), so "DIC" always means the volint pool here too
    list(fin=fin(comps[i], exp, mode_name=ifelse(comps[i] %in% names(mode_name_of_sum), mode_name_of_sum[comps[i]], "fldint")),
         label=comps[i], col=if (identical(comps[i], sum)) "black" else comp_cols[i+1], lwd=if (identical(comps[i], sum)) 2 else 1)
})

plots <- list()

if (T) { # per variable: experiments overlaid
    for (x in vars) {
        plots[[length(plots)+1]] <- list(
            datas=lapply(experiments, function(exp) list(fin=fin(x$v, exp, mode_name=x$mode_name), fac=if (is.null(x$fac)) 1 else x$fac, label=exp$experiment, col=exp$col)),
            ylab=paste0(if (identical(x$fac, -1)) "-", x$v, " [", x$unit, "]", if (isTRUE(x$signed)) " (>0: into ocean)"),
            fout=paste0(pathplot, "/", setup, "/", x$mode_name, "/", x$v, "/", x$v, "_year_", x$mode_name, "_", setup, "_", model_of(x$v), "_", exps_str, "_<plot_from>-<plot_to>.png")
        )
    }
}

if (T) { # per experiment: total ocean carbon and dic
    for (exp in experiments) {
        plots[[length(plots)+1]] <- list(datas=datas_of(c("DIC", "cOcean"), exp, sum="cOcean"), ylab="pool [PgC]", fout=fout("cocean_total", exp, mode_name=mode_name_of[["cOcean"]]))
    }
}

if (T) { # per experiment: all pools except dic (sum of all incl. dic = cOcean)
    for (exp in experiments) {
        # mode_name="volint": the dominant component (DOC/cBiomass/cPOC/cPIC); only cBenthos is fldint
        plots[[length(plots)+1]] <- list(datas=datas_of(c("DOC", "cBiomass", "cPOC", "cPIC", "cBenthos"), exp), ylab="pool [PgC]", fout=fout("cocean_pools", exp, mode_name="volint"))
    }
}

if (T) { # per experiment: living biomass per group (sum = cBiomass)
    for (exp in experiments) {
        plots[[length(plots)+1]] <- list(datas=datas_of(c(sums$cBiomass, "cBiomass"), exp, sum="cBiomass"), ylab="pool [PgC]", fout=fout("cbiomass_components", exp, mode_name=mode_name_of[["cBiomass"]]))
    }
}

if (T) { # per experiment: main fluxes (>0: into ocean, i.e. uptake by biota; respiration flipped)
    for (exp in experiments) {
        # 1 color per group; sum solid and thick, components dashed/dotted
        grps <- list(GPP=c("GPP", "GPPd", "GPPn"), NPP=c("NPP", "NPPd", "NPPn"), respPhy=c("respPhy", "respd", "respn"),
                     respZoo=c("respZoo", "respmicro", "respmeso", "respmacro"))
        grp_cols <- c(GPP="#009E73", NPP="#56B4E9", respPhy="#E69F00", respZoo="#CC79A7")
        datas <- list()
        for (g in names(grps)) for (i in seq_along(grps[[g]])) {
            resp <- grepl("^resp", g)
            datas[[length(datas)+1]] <- list(fin=fin(grps[[g]][i], exp), fac=if (resp) -1 else 1, label=paste0(if (resp) "-", grps[[g]][i]),
                                             col=grp_cols[[g]], lty=i, lwd=if (i == 1) 2 else 1)
        }
        plots[[length(plots)+1]] <- list(datas=datas, ylab="flux [PgC/yr] (>0: into ocean)", fout=fout("cflux_main", exp))
    }
}

if (T) { # per experiment: carbon budget: d(cOcean)/dt = CO2f + residual (PgC/yr, >0: into the ocean)
    for (exp in experiments) {
        plots[[length(plots)+1]] <- list(
            datas=list(
                list(fin=fin("dcOceanDt", exp), label="d(cOcean)/dt", col="black"),
                list(fin=fin("CO2f", exp), label="CO2f (air-sea)", col=comp_cols[2]),
                list(fin=fin("cOceanBudgetResidual", exp), label="residual", col="red", lwd=2)
            ),
            ylab="flux [PgC/yr] (>0: into ocean)",
            fout=fout("cocean_budget", exp, mode_name=mode_name_of[["dcOceanDt"]])
        )
    }
}

if (length(plots) == 0) stop("no plot activated; flip at least one `if (T)`/`if (F)` above to `if (T)`")

message("run `source(\"~/scripts/r/post/plot.r\")` ...")
source("~/scripts/r/post/plot.r")

