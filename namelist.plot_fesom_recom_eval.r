# r

hostname <- Sys.info()["nodename"]
if (grepl("levante|^l[0-9]{5}", hostname)) {
    pathpost <- c("/work/ab1095/a270073/post", "/work/ba1103/a270073/post")
    pathplot <- "/work/ab1095/a270073/plots"
} else if (grepl("albedo|^prod-[0-9]+$", hostname)) {
    pathpost <- "/albedo/work/user/cdanek/post"
    pathplot <- "/albedo/work/user/cdanek/plots"
    #cdo <- "/albedo/soft/sw/spack-sw/cdo/2.6.6-q42eljs/bin/cdo"
    cdo <- "/albedo/home/cdanek/sw/cdo/cdo-2.6.6_1/install/bin/cdo" # fixed invertlat
} else {
    stop("hostname \"", hostname, "\" unknown: set `pathpost` and `pathplot` for it")
}

# load defaults
plots <- list()
source("~/scripts/r/post/plot.r")

force <- F
force_remap <- F

# plot options
reccap2_areas <- c("Atlantic"="reccap2-atlantic", "Pacific"="reccap2-pacific", "Indian"="reccap2-indian", "Arctic"="reccap2-arctic", "Southern"="reccap2-southern")
g19_areas <- c("NH-HL"="g19-NH-HL", "NH-ST"="g19-NH-ST", "EQU"="g19-EQU", "SH-ST"="g19-SH-ST", "SH-HL"="g19-SH-HL")
plot_path <- "/albedo/work/user/cdanek/plots/AWI-ESM-3-REcoM/eval"
zlim_quantiles <- c(0.1, 0.9) # default for map colorbars

# which settings
setup <- "AWI-ESM-3-REcoM"
if (setup == "AWI-ESM-3-REcoM") {
    label <- "AE3CC"
    if (F) { # leg 1: 380 years 1850-2229 (1-380)
        experiment <- "AWI-ESM3-CC-LR-CMIP7-Spinup"
        from <- 1850
        to <- 2229
    } else if (F) { # leg 2: 460 years 2230-2689 (381-840); from year 2541 (692) CH4 included in C-cycle
        experiment <- "AWI-ESM3-CC-LR-CMIP7-Spinup_v351_from2230"
        from <- 2230
        to <- 2689
    } else if (T) { # leg 3: 160 years 2690-2849 (841-1000)
        experiment <- "AWI-ESM3-CC-LR-CMIP7-Spinup_v352_from2690"
        #from <- 2690
        from <- 2750 # last 100
        to <- 2849 # last 100
    } else if (F) { # E-driven leg 1: 300 years 2850-3149 (1001-1300)
        experiment <- "AWI-ESM3-CC-LR-CMIP7-ED-Spinup_from2850"
        from <- 2850
        to <- 3149
    } else if (F) { # esm-piControl: 70 years (so far, ongoing) 3150-3219 (1301-1370)
        experiment <- "AWI-ESM3-CC-LR-CMIP7-esm-piControl"
        from <- 3150
        to <- 3219
    }
    fesom_griddes_node <- "/albedo/work/user/cdanek/mesh/fesom2/core3/griddes_core3_node.nc"
    modes <- c("timmean_fldmean", "ymonmean_fldmean", "yseasmean_fldmean", "timmean", "timmean_zonmean", "ymonmean_zonmean", "yseasmean_zonmean", "ymonmean_fldint")
    depths_wanted_m <- c(0, 50, 100, 200, 500, 1000) # m; for timmean
} else {
    stop("asdsa")
}

vars <- list()
# :%s/^if (T)/if (F)/g
# :%s/^if (F)/if (T)/g

if (F) { # Alk
    vars[["Alk"]] <- list(datas=list("glodap"=list(setup="glodap", model="mmol_m-3_in-situ", variant="v2.2016b", varname="TAlk", label="GLODAPv2.2016b", col=mycols(2)[2])),
                          anoms=list(c(label, "glodap"))) # model minus data
}
if (F) { # a_ice_NH
    vars[["a_ice_NH"]] <- list(datas=list("nsidc"=list(setup="nsidc", variant="v4.0", varname="siarean", label="NSIDC", col=mycols(2)[2])),
                               anoms=list(c(label, "nsidc")))
}
if (F) { # a_ice_SH
    vars[["a_ice_SH"]] <- list(datas=list("nsidc"=list(setup="nsidc", variant="v4.0", varname="siareas", label="NSIDC", col=mycols(2)[2])),
                               anoms=list(c(label, "nsidc")))
}
if (F) { # Chl
    vars[["Chl"]] <- list(datas=list("lewis_A"=list(setup="lewis_etal_2022", model="A_arctic_chlor_a", variant="version1", varname="chlor_a", from=2003, to=2021, grid="r720x360", label="Lewis 2013 MODIS", col=mycols(7)[2]),
                                     "lewis_S"=list(setup="lewis_etal_2022", model="S_arctic_chlor_a", variant="version1", varname="chlor_a", from=1998, to=2007, grid="r720x360", label="Lewis 2013 SeaWiFS", col=mycols(7)[2], lty=2),
                                     "johnson_aqua"=list(setup="johnson_etal_2013", model="aqua_chl", variant="v2013.1", varname="chlorophyll", from=2003, to=2011, label="Johnson 2013 MODIS-Aqua", col=mycols(7)[4]),
                                     "johnson_seawifs"=list(setup="johnson_etal_2013", model="seawifs_chl", variant="v2013.1", varname="chlorophyll", from=1998, to=2010, label="Johnson 2013 SeaWiFS", col=mycols(7)[4], lty=2),
                                     "cmems_arc124"=list(setup="cmems", model="OC-CCI_OCEANCOLOUR_ARC_BGC_L4_MY_009_124", variant="v202506", varname="CHL", from=1998, to=2025, grid="r720x360", label="OC-CCI", col=mycols(7)[6]),
                                     "cmems_glo104"=list(setup="cmems", model="GlobColour_OCEANCOLOUR_GLO_BGC_L4_MY_009_104", variant="v2019.0", varname="CHL", from=1998, to=2025, label="GlobColour", col=mycols(7)[7]),
                                     "cmems_glo108"=list(setup="cmems", model="ESA-CCI_OCEANCOLOUR_GLO_BGC_L4_MY_009_108", variant="v5", varname="CHL", from=1998, to=2025, label="ESA-CCI", col=mycols(8)[8])),
                          anoms=list(c(label, "lewis_A"), c(label, "lewis_S"), c(label, "johnson_aqua"), c(label, "johnson_seawifs"),
                                     c(label, "cmems_arc124"), c(label, "cmems_glo104"), c(label, "cmems_glo108")))
}
if (F) { # CO2f
    vars[["CO2f"]] <- list(datas=list("gregor_and_fay_2021"=list(setup="gregor_and_fay_2021", variant="v2021.04.03_5482547", varname="fgco2", fac=-1000/365, label="SeaFlux", col=mycols(2)[2])), # obs molC/m2/yr (>0 into atm) -> FESOM mmolC/m2/d (>0 into ocean): unit conversion + sign flip
                           anoms=list(c(label, "gregor_and_fay_2021")),
                           sign_note=">0 into ocean") # shown in the plot unit label since FESOM's own sign convention isn't obvious from the unit alone
}
if (F) { # DFe
    vars[["DFe"]] <- list(datas=list("huang_etal_2022"=list(setup="huang_etal_2022", variant="Huang2021", varname="dFe", label="Huang 2022", col=mycols(2)[2])), # fac=1 (none applied): FESOM's own "mmol/m3" label for DFe appears wrong, see header note
                          anoms=list(c(label, "huang_etal_2022")))
}
if (F) { # DiaC
    vars[["DiaC"]] <- list(datas=list("buitenhuis_etal_2013"=list(setup="buitenhuis_etal_2013", model="MarEDat20120716Diatoms", variant="20120716", varname="BIOMASS", fac=1/12.01, label="MAREDAT Diatoms", col=mycols(2)[2])),
                           anoms=list(c(label, "buitenhuis_etal_2013")))
}
if (F) { # DIC
    vars[["DIC"]] <- list(datas=list("glodap"=list(setup="glodap", model="mmol_m-3_in-situ", variant="v2.2016b", varname="PI_TCO2", label="GLODAPv2.2016b", col=mycols(3)[2]),
                                     "keppler_etal_2020"=list(setup="keppler_etal_2020", variant="v2020", varname="DIC", label="MOBO-DIC", col=mycols(3)[3])),
                          anoms=list(c(label, "glodap"), c(label, "keppler_etal_2020")))
}
if (F) { # DIN
    vars[["DIN"]] <- list(datas=list("glodap"=list(setup="glodap", model="mmol_m-3_in-situ", variant="v2.2016b", varname="NO3", label="GLODAPv2.2016b", col=mycols(3)[2]),
                                     "woa"=list(setup="woa", model="mmol_m-3_in-situ", variant="v2023", varname="n_an", label="WOA23", col=mycols(3)[3])),
                          ip_opts=list("timmean"=list(anom_colorbar=F)),
                          anoms=list(c(label, "glodap"), c(label, "woa")))
}
if (F) { # DSi
    vars[["DSi"]] <- list(datas=list("glodap"=list(setup="glodap", model="mmol_m-3_in-situ", variant="v2.2016b", varname="silicate", label="GLODAPv2.2016b", col=mycols(3)[2]),
                                     "woa"=list(setup="woa", model="mmol_m-3_in-situ", variant="v2023", varname="i_an", label="WOA23", col=mycols(3)[3])),
                          ip_opts=list("timmean"=list(anom_colorbar=F)),
                          anoms=list(c(label, "glodap"), c(label, "woa")))
}
if (T) { # expCproxy: model-only, no observational product to compare against
    vars[["expCproxy"]] <- list(datas=NULL, level_fout=c("100m", "1000m"))
}
if (F) { # HetC
    vars[["HetC"]] <- list(datas=list("buitenhuis_etal_2013"=list(setup="buitenhuis_etal_2013", model="MarEDat20120424Microzooplankton", variant="20120424", varname="BIOMASS", fac=1/12.01, label="MAREDAT Microzooplankton", col=mycols(2)[2])),
                           anoms=list(c(label, "buitenhuis_etal_2013")))
}
if (F) { # MLD3
    vars[["MLD3"]] <- list(datas=list("de_boyer_montegut_etal_2023"=list(setup="de_boyer_montegut_etal_2023", variant="v2023", varname="mld_dr003", label="de Boyer Montégut 2023", col=mycols(2)[2])),
                           anoms=list(c(label, "de_boyer_montegut_etal_2023")))
}
if (F) { # NPP
    # obs mg C/m2/d -> FESOM mmol C/m2/d
    if (T) { # individual algos per sensor
        vars[["NPP"]] <- list(datas=list("modis_vgpm"=list(setup="ocean_productivity", model="modis_vgpm", variant="r2022", varname="npp", from=2003, to=2023, fac=1/12.01, label="MODIS VGPM", col=mycols(13)[2]),
                                         "modis_eppley"=list(setup="ocean_productivity", model="modis_eppley", variant="r2022", varname="npp", from=2003, to=2023, fac=1/12.01, label="MODIS Eppley", col=mycols(13)[2], lty=2),
                                         "modis_cbpm"=list(setup="ocean_productivity", model="modis_cbpm", variant="r2022", varname="npp", from=2003, to=2021, fac=1/12.01, label="MODIS CbPM", col=mycols(13)[2], lty=3),
                                         "modis_cafe"=list(setup="ocean_productivity", model="modis_cafe", variant="r2022", varname="npp", from=2003, to=2023, fac=1/12.01, label="MODIS CAFE", col=mycols(13)[2], lty=4),
                                         "seawifs_vgpm"=list(setup="ocean_productivity", model="seawifs_vgpm", variant="r2022", varname="npp", from=1998, to=2007, fac=1/12.01, label="SeaWiFS VGPM", col=mycols(13)[3]),
                                         "seawifs_eppley"=list(setup="ocean_productivity", model="seawifs_eppley", variant="r2014", varname="npp", from=1998, to=2007, fac=1/12.01, label="SeaWiFS Eppley", col=mycols(13)[3], lty=2),
                                         "seawifs_cbpm"=list(setup="ocean_productivity", model="seawifs_cbpm", variant="r2022", varname="npp", from=1998, to=2007, fac=1/12.01, label="SeaWiFS CbPM", col=mycols(13)[3], lty=3),
                                         "seawifs_cafe"=list(setup="ocean_productivity", model="seawifs_cafe", variant="r2022", varname="npp", from=1998, to=2007, fac=1/12.01, label="SeaWiFS CAFE", col=mycols(13)[3], lty=4),
                                         "viirs_vgpm"=list(setup="ocean_productivity", model="viirs_vgpm", variant="r2022", varname="npp", from=2012, to=2023, fac=1/12.01, label="VIIRS VGPM", col=mycols(13)[4]),
                                         "viirs_eppley"=list(setup="ocean_productivity", model="viirs_eppley", variant="r2022", varname="npp", from=2012, to=2023, fac=1/12.01, label="VIIRS Eppley", col=mycols(13)[4], lty=2),
                                         "viirs_cbpm"=list(setup="ocean_productivity", model="viirs_cbpm", variant="r2022", varname="npp", from=2012, to=2023, fac=1/12.01, label="VIIRS CbPM", col=mycols(13)[4], lty=3),
                                         "viirs_cafe"=list(setup="ocean_productivity", model="viirs_cafe", variant="r2022", varname="npp", from=2012, to=2023, fac=1/12.01, label="VIIRS CAFE", col=mycols(13)[4], lty=4),
                                         "cmems"=list(setup="cmems", model="GlobColour_OCEANCOLOUR_GLO_BGC_L4_MY_009_104", variant="v2019.0", varname="PP", from=1998, to=2025, fac=1/12.01, label="GlobColour", col=mycols(13)[1])),
                              anoms=list(c(label, "modis_vgpm"), c(label, "modis_eppley"), c(label, "modis_cbpm"), c(label, "modis_cafe"),
                                         c(label, "seawifs_vgpm"), c(label, "seawifs_eppley"), c(label, "seawifs_cbpm"), c(label, "seawifs_cafe"),
                                         c(label, "viirs_vgpm"), c(label, "viirs_eppley"), c(label, "viirs_cbpm"), c(label, "viirs_cafe"),
                                         c(label, "cmems")))
    } else if (F) { # algo-ensemble means: 1 entry per sensor (ens over vgpm/eppley/cbpm/cafe, computed by
                    # ~/work/data/ocean_productivity/post.r), not 12 individual sensor x algo entries
        vars[["NPP"]] <- list(datas=list("cmems"=list(setup="cmems", model="GlobColour_OCEANCOLOUR_GLO_BGC_L4_MY_009_104", variant="v2019.0", varname="PP", from=1998, to=2025, fac=1/12.01, label="GlobColour", col=mycols(4)[1]), # obs mg C/m2/d -> FESOM mmol C/m2/d
                                         "modis_ens"=list(setup="ocean_productivity", model="modis_ens", variant="ens", varname="npp", from=2003, to=2023, fac=1/12.01, label="MODIS algo-ensmean", col=mycols(4)[2]),
                                         "seawifs_ens"=list(setup="ocean_productivity", model="seawifs_ens", variant="ens", varname="npp", from=1998, to=2007, fac=1/12.01, label="SeaWiFS algo-ensmean", col=mycols(4)[3]),
                                         "viirs_ens"=list(setup="ocean_productivity", model="viirs_ens", variant="ens", varname="npp", from=2012, to=2023, fac=1/12.01, label="VIIRS algo-ensmean", col=mycols(4)[4])),
                              anoms=list(c(label, "cmems"), c(label, "modis_ens"), c(label, "seawifs_ens"), c(label, "viirs_ens")))
    }
}
if (F) { # O2
    vars[["O2"]] <- list(datas=list("glodap"=list(setup="glodap", model="mmol_m-3_in-situ", variant="v2.2016b", varname="oxygen", label="GLODAPv2.2016b", col=mycols(3)[2]),
                                    "woa"=list(setup="woa", model="mmol_m-3_in-situ", variant="v2023", varname="o_an", label="WOA23", col=mycols(3)[3])),
                         #ip_opts=list("timmean"=list(zlevels=seq(0, by=35, length.out=11), anom_colorbar=F)), # c(0, 35, 70, 105, 140, 175, 210, 245, 280, 315, 350); 5/95% are 120/320 mmol m-3
                         ip_opts=list("timmean"=list(center_around=70)), # anom colorbar around minimum oxygen value 70 mmol m-3
                         anoms=list(c(label, "glodap"), c(label, "woa")))
}
if (F) { # pCO2s
    vars[["pCO2s"]] <- list(datas=list("gregor_and_fay_2021"=list(setup="gregor_and_fay_2021", variant="v2021.04.03_5482547", varname="spco2", label="SeaFlux", col=mycols(2)[2])),
                            ip_opts=list("timmean"=list(zlevels=c(0, seq(260, 360, by=10)), anom_colorbar=F)), # c(0, 260, 270, 280, 290, 300, 310, 320, 330, 340, 350, 360); 5/95% are 260/360 µatm
                            anoms=list(c(label, "gregor_and_fay_2021")))
}
if (F) { # PhyCalc
    vars[["PhyCalc"]] <- list(datas=list("buitenhuis_etal_2013"=list(setup="buitenhuis_etal_2013", model="MarEDat20130523Coccolithophores", variant="20130523", varname="BIOMASS", fac=1/12.01, label="MAREDAT Coccolithophores", col=mycols(2)[2])),
                              anoms=list(c(label, "buitenhuis_etal_2013")))
}
if (F) { # salt
    vars[["salt"]] <- list(datas=list("woa"=list(setup="woa", variant="v2023", varname="s_an", label="WOA23", col=mycols(2)[2]),
                                      "phc"=list(setup="steele_etal_2001", variant="v3.0", varname="salt", label="PHC3", col=mycols(3)[3])),
                           anoms=list(c(label, "woa"), c(label, "phc")))
}
if (F) { # temp
    vars[["temp"]] <- list(datas=list("woa"=list(setup="woa", variant="v2023", varname="t_an", label="WOA23", col=mycols(2)[2]),
                                      "phc"=list(setup="steele_etal_2001", variant="v3.0", varname="temp", label="PHC3", col=mycols(3)[3])),
                           ip_opts=list("timmean"=list(anom_colorbar=F)),
                           anoms=list(c(label, "woa"), c(label, "phc")))
}
if (F) { # Zoo2C
    vars[["Zoo2C"]] <- list(datas=list("buitenhuis_etal_2013"=list(setup="buitenhuis_etal_2013", model="MarEDat20120524Mesozooplankton", variant="20120524", varname="BIOMASS", fac=1/12.01, label="MAREDAT Mesozooplankton", col=mycols(2)[2])),
                            anoms=list(c(label, "buitenhuis_etal_2013")))
}
if (F) { # Zoo3C
    vars[["Zoo3C"]] <- list(datas=list("buitenhuis_etal_2013"=list(setup="buitenhuis_etal_2013", model="MarEDat20120216Macrozooplankton", variant="20120216", varname="BIOMASS", fac=1/12.01, label="MAREDAT Macrozooplankton", col=mycols(2)[2])),
                            anoms=list(c(label, "buitenhuis_etal_2013")))
}
for (vari in seq_along(vars)) {
    tmp <- list(setup=setup, model=if (names(vars)[vari] %in% c("temp", "salt", "MLD3")) "fesom" else "recom",
                experiment=experiment, varname=names(vars)[vari], from=from, to=to, label=label, col=mycols(1), lwd=2)
    if (tmp$varname == "MLD3") tmp$fac <- -1 # FESOM's MLD3 is negative-down, obs is positive-down
    if (tmp$varname %in% c("a_ice_NH", "a_ice_SH")) { # "a_ice_NH"/"a_ice_SH" are this `vars` list's own
        tmp$area <- sub("^a_ice_", "", tmp$varname)
        tmp$varname <- "a_ice"
    }
    if (!is.null(vars[[vari]][["level_fout"]])) tmp$level_fout <- vars[[vari]][["level_fout"]] # e.g. expCproxy's c("100m", "1000m"), consumed by the model-only timmean block
    vars[[vari]][["datas"]][[label]] <- tmp
} # for vari

###################################################################################

# plot_tmp_dir and every nc_var_dims()/var_units()/nearest_idx()/
# depth_dim_of()/time_dim_of()/time_step_labels()/slice_depth_file()/slice_time_file()/anomaly_file()/
# remap_onto()/map_zlab()/anomaly_zlab_of()/panel_label()/fac_of()/data_files() used below now live in
# plot.r itself (generic, sourced early above) -- only this namelist's own eval-specific glue remains here
plot_tmp_dir <- file.path(plot_path, "tmp") # overrides plot.r's own generic default (picked up by the functions above since they look it up at call time, not at the time they were defined)
if (!dir.exists(plot_tmp_dir)) dir.create(plot_tmp_dir, recursive=T)

model_key <- label # the model's own `datas` entry, added by the `for (vari ...)` loop above, keyed by `label`

# thin wrapper around plot.r's generic `remap_onto()`: looks up `var`'s own FESOM timmean file (this
# namelist's `vars`/`label` data model) and remaps it, named/cached the same way remap_onto() itself would
# if called directly, just with a FESOM-specific tag. `target_d` is `target_f`'s own dataset entry (from
# `datas`), used only for `remap_onto()`'s short `gridname` tag ("<setup>[_<model>]")
remap_fesom_map <- function(var, target_f, target_d, depth_want=NULL) {
    fesom_f <- data_files(vars[[var]]$datas[[label]], "timmean")
    if (length(fesom_f) != 1) {
        # 0 found: data_files() itself already printed the exact fpattern(s) it tried -- nothing more to
        # add here. >1 found: print which files matched, since that's the actually useful bit (duplicates
        # from e.g. 2 pathpost entries, or a from-to overlap) and was previously silently dropped
        message("remap_fesom_map(\"", var, "\"): expected 1 model timmean file, got ", length(fesom_f),
                 if (length(fesom_f) > 0) paste0(":\n", paste0("    ", fesom_f, collapse="\n")))
        return(NULL)
    }
    gridname <- paste0(target_d$setup, if (!is.null(target_d$model)) paste0("_", target_d$model))
    remap_onto(fesom_f, target_f, fesom_griddes_node, gridname, depth_want)
}

lines_1d <- list() # per model variable and mode: all obs and the model, for 1 line plot

for (fesom_var in names(vars)) {
    v <- vars[[fesom_var]]
    zlab_var <- if (!is.null(v$sign_note)) paste0(fesom_var, " (", v$sign_note, ")") else fesom_var # unit-label text only; file/varname lookups below keep using the bare `fesom_var`
    datas <- v$datas
    obs_keys <- setdiff(names(datas), model_key)
    anom_pairs <- v$anoms # list of c(minuend key, subtrahend key); only these pairs get an anomaly --
                           # also gates which obs enter the zonmean/fldmean family's combined comparison
                           # grid below (that family computes its 1 "main + anomaly" job together). Written
                           # order sets the subtraction order: c(model_key, key) -> model minus data (the
                           # usual convention), c(key, model_key) -> data minus model
    anom_col <- if (fesom_var == "temp") F else NULL # sequential colors for temperature, although it has positive and negative values
    # the `anoms` pair for `key` (either order), or NULL if no anomaly was requested for it
    anom_pair_of <- function(key) {
        if (is.null(anom_pairs)) return(NULL)
        Find(function(p) { p <- unname(p); identical(p, c(model_key, key)) || identical(p, c(key, model_key)) }, anom_pairs)
    }
    # TRUE if `key`'s own `anoms` pair was written data-first (c(key, model_key)) -- "data minus model"
    anom_reverse_of <- function(key) {
        ap <- anom_pair_of(key)
        !is.null(ap) && identical(unname(ap)[1], key)
    }

    # --- maps (timmean): 1 combined figure, depths_wanted_m rows x (1 col/obs file + 1 for FESOM/REcoM) ---
    # flatten the group's obs files (1 entry per dataset/sensor/product, e.g. lewis's 2 sensors are 2
    # separate columns) that are depth-resolved (3D) or surface-only (2D) timmean maps
    map3d <- list(); map2d <- list()
    for (key in obs_keys) {
        d <- datas[[key]]
        for (f in data_files(d, "timmean")) {
            f <- remap_onto(f, remap_grid_want=d$remap_grid) # fixes curvilinear (remapycon onto `remap_grid_want`/the global default)/decreasing-axis/lon-convention issues in 1 pass; also fixes the model column wherever this `f` is later used as its own remap target, and normalizes lon convention across all obs + the model (which inherits it via remap_fesom_map()'s target)
            dd <- nc_var_dims(f)
            ndims <- sum(dd$lens > 1)
            if (ndims == 3 && !is.na(depth_dim_of(dd))) {
                map3d[[length(map3d)+1]] <- list(key=key, d=d, f=f, dd=dd)
            } else if (ndims == 2) {
                map2d[[length(map2d)+1]] <- list(key=key, d=d, f=f, dd=dd)
            } else {
                message("skip \"", f, "\" (", ndims, " remaining dims, timmean map wants 2 or 3)")
            }
        }
    }

    # `depths` = depths_wanted_m (3D) or `list(NULL)` (a dummy single "surface" row, 2D); `any_depth` is
    # passed explicitly rather than inferred from `depths` itself, since `is.null(list(NULL))` is FALSE (a
    # list *containing* NULL is not NULL) -- inferring it that way wrongly took the "has depth" branch for 2D
    build_map_grid <- function(entries, depths, any_depth) {
        ncol_obs <- length(entries)
        if (ncol_obs == 0) return(invisible())
        ref_f <- entries[[1]]$f # FESOM remap target grid for the main grid's model column, used for every row
        ref_d <- entries[[1]]$d
        model_d <- datas[[model_key]]
        main_datas <- vector("list", length(depths)*(ncol_obs + 1))
        anom_datas <- vector("list", length(depths)*ncol_obs)
        mi <- 1; ai <- 1
        for (dw in depths) {
            model_f_ref <- remap_fesom_map(fesom_var, ref_f, ref_d, dw)
            if (is.null(model_f_ref)) { # remap_fesom_map() found != 1 model timmean file (a cdo failure
                                        # inside it now stops the whole run instead, see remap_onto()) --
                                        # skip this whole row (not just the model entry) so the n x m grid
                                        # stays aligned (a row missing only its model column would shift
                                        # every later row up by one)
                message("--> remap_fesom_map(\"", fesom_var, "\") found no unique model file for depth ", if (is.null(dw)) "NULL" else dw, " -- skip this row")
                next
            }
            for (ei in seq_along(entries)) {
                e <- entries[[ei]]; d <- e$d; dd <- e$dd
                depth_i <- depth_dim_of(dd)
                k <- if (!is.na(depth_i)) nearest_idx(dd$vals[[depth_i]], dw) else NULL
                idx <- if (!is.na(depth_i)) setNames(list(k), dd$names[depth_i]) else list()
                plabel <- panel_label(d$label, d$varname, depth_m=if (!is.na(depth_i)) dd$vals[[depth_i]][k] else NULL)
                main_datas[[mi]] <- list(fin=e$f, index=idx, fac=fac_of(d), label=plabel)
                mi <- mi + 1

                want_anom <- !is.null(anom_pair_of(e$key))
                if (want_anom) {
                    # the anomaly needs FESOM remapped onto *this entry's own* grid, not `ref_f`'s (used only
                    # for the main grid's shared model column)
                    model_f <- if (identical(e$f, ref_f) && !is.null(model_f_ref)) model_f_ref else remap_fesom_map(fesom_var, e$f, d, dw)
                    obs_slice_f <- slice_depth_file(e$f, k)
                    if (!is.null(model_f) && !is.null(obs_slice_f)) {
                        # `has_level` = T unconditionally, not just when the *data* side has a depth dim (as
                        # before): `remap_fesom_map()` slices to a level whenever *FESOM's own* native variable
                        # has depth, regardless of the data side's own shape (e.g. "Chl" is 3D on FESOM's side
                        # even paired with 2D-only chl products) -- so the cosmetic zaxis-value mismatch `cdo
                        # sub` rejects can occur for a 2D data entry too. `-setlevel,0` is a harmless no-op
                        # metadata normalization when not actually needed, so always applying it is safe.
                        model_plabel <- panel_label(model_d$label, fesom_var, depth_m=if (any_depth) dw else NULL)
                        reverse <- anom_reverse_of(e$key)
                        anom_f <- if (reverse) anomaly_file(obs_slice_f, model_f, fac1=fac_of(d), fac2=fac_of(model_d), has_level=T)
                                  else anomaly_file(model_f, obs_slice_f, fac1=fac_of(model_d), fac2=fac_of(d), has_level=T)
                        anom_label <- if (reverse) paste0(plabel, " minus ", model_plabel) else paste0(model_plabel, " minus ", plabel)
                        if (!is.null(anom_f)) anom_datas[[ai]] <- list(fin=anom_f, label=anom_label)
                    }
                }
                ai <- ai + 1
            } # for ei
            # the model column's own label uses the *requested* target depth `dw` (not any 1 obs entry's
            # own nearest-matched value, which would be arbitrary to pick among several, and isn't
            # available here anyway once the loop above has moved on)
            main_datas[[mi]] <- list(fin=model_f_ref, label=panel_label(model_d$label, fesom_var, depth_m=if (any_depth) dw else NULL), fac=fac_of(model_d)) # e.g. MLD3's sign flip
            mi <- mi + 1
        } # for dw
        main_datas <- main_datas[!sapply(main_datas, is.null)]
        anom_datas <- anom_datas[!sapply(anom_datas, is.null)]
        # `n`/`m` only for the 3D case, where depth rows are a real, meaningful structure (each row =
        # a different requested depth); for 2D (`any_depth` = F, `length(depths)` = 1 always, a dummy
        # single "surface" row) that forced a single, wide row regardless of how many datasets there
        # were (e.g. 1 x 8) -- image.plot.nxm's own default n x m logic instead
        main_nm <- if (any_depth) list(n=length(depths), m=ncol_obs + 1) else list()
        anom_nm <- if (any_depth) list(n=length(depths), m=ncol_obs) else list()
        if (length(main_datas) > 0) {
            fout <- file.path(plot_path, "timmean", fesom_var, paste0(fesom_var, "_timmean_all_data_vs_model.png"))
            main_job <- c(list(datas=main_datas, add_contour=F,
                               zlab=map_zlab(zlab_var, ref_f), zlim_quantiles=zlim_quantiles, anom_colorbar=anom_col, fout=fout), main_nm)
            ip_opts_timmean <- v$ip_opts[["timmean"]] # explicit image.plot.pre() overrides for the mode plot only, never the anomaly plot below
            if (!is.null(ip_opts_timmean)) main_job <- modifyList(main_job, ip_opts_timmean)
            plots[[length(plots)+1]] <<- main_job
        }
        if (length(anom_datas) > 0) {
            fout <- file.path(plot_path, "timmean", fesom_var, paste0(fesom_var, "_timmean_all_data_minus_model_anom.png"))
            plots[[length(plots)+1]] <<- c(list(datas=anom_datas, add_contour=F,
                                               zlab=anomaly_zlab_of(zlab_var, ref_f), zlim_quantiles=zlim_quantiles, anom_colorbar=T, fout=fout), anom_nm)
        }
    } # build_map_grid

    if (length(obs_keys) == 0) { # model-only (no observational product for this var, e.g.
                                  # expCproxy) -- a single map, or depth-rows if the model's own
                                  # field has a depth dim, bypassing the whole obs-driven
                                  # map3d/map2d/build_map_grid machinery above (which needs >=1 obs
                                  # entry purely to know what grid to remap the model onto -- with no
                                  # obs at all there's nothing to remap onto, just plot the model's own
                                  # native file directly)
        # `level_fout_want` [o]: explicit depths (e.g. expCproxy's c("100m", "1000m")) that post.r's own
        # `level_fout` fout tag put in *separate* files rather than a single file's depth dimension -- set
        # directly on this var's own `if (T) { vars[[...]] <- list(...) }` block above (not inferred from
        # whatever `data_files()` happens to match); each depth gets its own exact, 1-match `data_files()`
        # call, same as the no-depth case below, just looped
        level_fout_want <- datas[[model_key]]$level_fout
        if (!is.null(level_fout_want)) {
            main_datas <- list()
            model_f_last <- NULL
            for (lf in level_fout_want) {
                d_lf <- datas[[model_key]]; d_lf$level_fout <- lf
                mf <- data_files(d_lf, "timmean")
                if (length(mf) != 1) {
                    message("data_files(model, \"", fesom_var, "\", \"timmean\", level_fout=\"", lf, "\"): expected 1 match, got ", length(mf))
                    next
                }
                mf <- mf[1]
                dd <- nc_var_dims(mf)
                survive <- dd$lens > 1
                if (sum(survive) == 1 && dd$names[survive] == "nod2") mf <- remap_onto(mf, target=remap_grid, griddes=fesom_griddes_node)
                model_f_last <- mf
                main_datas[[length(main_datas)+1]] <- list(fin=mf, fac=fac_of(datas[[model_key]]),
                                                             label=panel_label(datas[[model_key]]$label, fesom_var, depth_m=as.numeric(sub("m$", "", lf))))
            } # for lf
            if (length(main_datas) > 0) {
                fout <- file.path(plot_path, "timmean", fesom_var, paste0(fesom_var, "_timmean_model.png"))
                model_only_job <- list(datas=main_datas, add_contour=F, zlab=map_zlab(zlab_var, model_f_last),
                                       zlim_quantiles=zlim_quantiles, fout=fout, n=length(main_datas), m=1)
                ip_opts_timmean <- v$ip_opts[["timmean"]]
                if (!is.null(ip_opts_timmean)) model_only_job <- modifyList(model_only_job, ip_opts_timmean)
                plots[[length(plots)+1]] <- model_only_job
            }
        } else {
            model_f0 <- data_files(datas[[model_key]], "timmean")
            if (length(model_f0) == 1) {
                dd0 <- nc_var_dims(model_f0)
                # FESOM's own unstructured horizontal dim (e.g. expCproxy, which has no obs product to
                # remap onto via the map3d/map2d path above) -- not plottable as is (no x/y grid at all, unlike
                # a curvilinear/decreasing obs grid); remap onto the generic `remap_grid` first
                survive0 <- dd0$lens > 1
                if (sum(survive0) == 1 && dd0$names[survive0] == "nod2") {
                    model_f0 <- remap_onto(model_f0, target=remap_grid, griddes=fesom_griddes_node)
                    dd0 <- nc_var_dims(model_f0)
                }
                depth_i0 <- depth_dim_of(dd0)
                has_depth0 <- !is.na(depth_i0)
                depths0 <- if (has_depth0) depths_wanted_m else list(NULL)
                main_datas <- list()
                for (dw in depths0) {
                    idx <- if (has_depth0) setNames(list(nearest_idx(dd0$vals[[depth_i0]], dw)), dd0$names[depth_i0]) else list()
                    depth_m <- if (has_depth0) dd0$vals[[depth_i0]][idx[[1]]] else NULL
                    main_datas[[length(main_datas)+1]] <- list(fin=model_f0, index=idx, fac=fac_of(datas[[model_key]]),
                                                                 label=panel_label(datas[[model_key]]$label, fesom_var, depth_m=depth_m))
                }
                fout <- file.path(plot_path, "timmean", fesom_var, paste0(fesom_var, "_timmean_model.png"))
                nm <- if (has_depth0) list(n=length(depths0), m=1) else list()
                model_only_job <- c(list(datas=main_datas, add_contour=F, zlab=map_zlab(zlab_var, model_f0),
                                         zlim_quantiles=zlim_quantiles, fout=fout), nm)
                ip_opts_timmean <- v$ip_opts[["timmean"]]
                if (!is.null(ip_opts_timmean)) model_only_job <- modifyList(model_only_job, ip_opts_timmean)
                plots[[length(plots)+1]] <- model_only_job
            } else if (length(model_f0) > 1) {
                message("data_files(model, \"", fesom_var, "\", \"timmean\"): expected 1 match, got ", length(model_f0))
            }
        }
    } else {
        build_map_grid(map3d, depths_wanted_m, any_depth=T)
        build_map_grid(map2d, list(NULL), any_depth=F) # 1 "row" (no depth)
    }

    # --- zonmean/zonmean_ymon/fldmean_ymon family: combined grid (1 row x ndataset[+1] cols); fldmean/zonmean
    # (1-dim) overlaid in 1 line plot -- for the *fldmean modes (timmean_fldmean/ymonmean_fldmean/
    # yseasmean_fldmean), additionally 1 panel per reccap2/g19 area: a line-plot panel when the data is
    # already 1D (see `lines_1d`'s consumption below -- e.g. a 2D var's ymonmean_fldmean, or a 3D var's
    # timmean_fldmean, already reduced to a depth profile), or, when a 3D var's ymonmean_fldmean/
    # yseasmean_fldmean keeps *both* depth and month/season (ndims == 2), 1 row per area in the very same
    # kind of (rows x dataset-cols) contour grid the timmean maps above already use (`entries2d_by_area`,
    # keyed by area then by obs `key`, consumed below) -- a 2D var's timmean_fldmean has 0 remaining dims
    # and is skipped entirely, same as before this whole *fldmean area-grid feature
    for (mode_name in setdiff(modes, "timmean")) {
        is_fldmean_mode <- grepl("fldmean$", mode_name) # also loop reccap2/g19 areas for these
        areas <- if (is_fldmean_mode) c("", reccap2_areas, g19_areas) else ""
        entries2d_by_area <- list()
        model_f <- data_files(datas[[model_key]], mode_name)
        if (length(model_f) != 1) {
            if (length(model_f) > 1) message("data_files(model, \"", fesom_var, "\", \"", mode_name, "\"): expected 1 match, got ", length(model_f))
            next
        }
        model_f <- model_f[1]

        if (length(obs_keys) == 0) { # model-only (no observational product for this var) -- build a
                                      # model-only line (1D) or area-grid/single map (2D) directly here,
                                      # bypassing the obs-driven `for (key in obs_keys)` population below
                                      # entirely (which never runs when `obs_keys` is empty, so
                                      # `lines_1d`/`entries2d_by_area` would otherwise just stay empty)
            model_only_rows <- list() # area_key -> list(model_f=, ndims=)
            for (area in areas) {
                model_f_area <- model_f
                if (nzchar(area)) {
                    model_d_area <- datas[[model_key]]; model_d_area$area <- area
                    mf <- data_files(model_d_area, mode_name)
                    if (length(mf) != 1) {
                        if (length(mf) > 1) message("data_files(model, \"", fesom_var, "\", \"", mode_name, "\", area=\"", area, "\"): expected 1 match, got ", length(mf))
                        next
                    }
                    model_f_area <- mf[1]
                }
                ndims0 <- sum(nc_var_dims(model_f_area)$lens > 1)
                if (!(ndims0 %in% 1:2)) next # 0 or >2 remaining dims: nothing sensible to plot, same as the obs-driven path below
                area_key <- if (nzchar(area)) area else "global"
                model_only_rows[[area_key]] <- list(model_f=model_f_area, ndims=ndims0)
            } # for area
            if (length(model_only_rows) == 0) next
            ndims_set <- unique(sapply(model_only_rows, "[[", "ndims"))
            if (length(ndims_set) != 1) {
                message("--> model-only \"", fesom_var, "\"/\"", mode_name, "\": mixed remaining-dim counts across areas (", paste(ndims_set, collapse=", "), ") -- skip")
                next
            }
            if (ndims_set == 1) {
                key_lines <- paste0(fesom_var, "_", mode_name)
                lines_1d[[key_lines]] <- list(var=fesom_var, mode_name=mode_name, is_fldmean_mode=is_fldmean_mode,
                                               model_fac=fac_of(datas[[model_key]]), model_label=panel_label(datas[[model_key]]$label, fesom_var),
                                               ylab=map_zlab(zlab_var, model_f), areas=list())
                for (area_key in names(model_only_rows)) {
                    lines_1d[[key_lines]]$areas[[area_key]] <- list(model_f=model_only_rows[[area_key]]$model_f, model_index=NULL, datas=list())
                }
            } else { # ndims_set == 2
                area_rows <- names(model_only_rows)
                main_datas <- lapply(area_rows, function(ak) list(fin=model_only_rows[[ak]]$model_f, fac=fac_of(datas[[model_key]]),
                                                                   label=panel_label(datas[[model_key]]$label, fesom_var, area=if (ak == "global") NULL else ak)))
                fout <- file.path(plot_path, mode_name, fesom_var, paste0(fesom_var, "_", mode_name, "_model.png"))
                nm <- if (is_fldmean_mode) list(n=length(area_rows), m=1) else list()
                plots[[length(plots)+1]] <- c(list(datas=main_datas, add_contour=F, zlab=map_zlab(zlab_var, model_f),
                                                   zlim_quantiles=zlim_quantiles, fout=fout), nm)
            }
            next # done with this mode_name -- the obs-driven block below is never reached for this var
        }

        for (area in areas) {
            model_f_area <- model_f
            if (nzchar(area)) {
                model_d_area <- datas[[model_key]]; model_d_area$area <- area
                mf <- data_files(model_d_area, mode_name)
                if (length(mf) != 1) {
                    if (length(mf) > 1) message("data_files(model, \"", fesom_var, "\", \"", mode_name, "\", area=\"", area, "\"): expected 1 match, got ", length(mf))
                    next # no model file for this area -- leave that area's panel empty
                }
                model_f_area <- mf[1]
            }
            for (key in obs_keys) {
                if (is.null(anom_pair_of(key))) next # not requested for this var
                d <- datas[[key]]
                if (nzchar(area)) d$area <- area
                for (f in data_files(d, mode_name)) {
                    ndims <- sum(nc_var_dims(f)$lens > 1)
                    if (!(ndims %in% 1:2)) {
                        message("skip \"", f, "\" (", ndims, " remaining dim(s), plot.r draws 1 or 2)")
                        next
                    }
                    if (ndims == 1) { # collected: 1 plot (or, for the *fldmean modes, 1 area-grid panel) per model variable and mode, see below
                        key_lines <- paste0(fesom_var, "_", mode_name)
                        if (is.null(lines_1d[[key_lines]])) {
                            lines_1d[[key_lines]] <- list(var=fesom_var, mode_name=mode_name, is_fldmean_mode=is_fldmean_mode,
                                                           model_fac=fac_of(datas[[model_key]]), model_label=panel_label(datas[[model_key]]$label, fesom_var),
                                                           ylab=map_zlab(zlab_var, model_f), areas=list())
                        }
                        area_key <- if (nzchar(area)) area else "global"
                        if (is.null(lines_1d[[key_lines]]$areas[[area_key]])) {
                            # the data side's own single remaining dim is either depth itself (e.g. steele_etal_2001/
                            # woa's fldmean(_ymon), which deliberately keeps "every depth" -- a profile-vs-profile
                            # comparison, so the model keeps its own full depth profile too, `model_index` = NULL) or
                            # something else entirely (e.g. cmems/lewis_etal_2022/johnson_etal_2013 chlor_a zonmean's
                            # "lat", with no depth axis at all) -- then the model keeps a depth dim the data side
                            # never had, sliced to the surface (nearest depth to 0) once per key, same convention as
                            # the `ndims == 2` case below
                            data_has_depth <- !is.na(depth_dim_of(nc_var_dims(f)))
                            model_dd <- nc_var_dims(model_f_area)
                            model_depth_i <- depth_dim_of(model_dd)
                            model_index <- if (!data_has_depth && !is.na(model_depth_i)) setNames(list(nearest_idx(model_dd$vals[[model_depth_i]], 0)), model_dd$names[model_depth_i]) else NULL
                            lines_1d[[key_lines]]$areas[[area_key]] <- list(model_f=model_f_area, model_index=model_index, datas=list())
                        }
                        a <- lines_1d[[key_lines]]$areas[[area_key]]
                        coli <- length(a$datas) # 0-based index of the entry about to be appended
                        a$datas[[coli+1]] <- list(fin=f, label=panel_label(d$label, d$varname), fac=fac_of(d), col=d$col, lty=d$lty)
                        lines_1d[[key_lines]]$areas[[area_key]] <- a
                        next
                    }
                    # ndims == 2: e.g. FESOM's "Chl" (DiaChl+PhyChl, 3D) paired with a surface-only obs
                    # product (cmems/lewis_etal_2022/johnson_etal_2013 chlor_a, 2D) -- model keeps a depth
                    # dim the data side never had; slice model to the surface (nearest depth to 0) once per
                    # `mode_name`, same convention as the map case above. Or (`is_fldmean_mode`) a 3D var's
                    # ymonmean_fldmean/yseasmean_fldmean, keyed by area below for the area x dataset grid.
                    data_dd <- nc_var_dims(f)
                    data_has_depth <- !is.na(depth_dim_of(data_dd))
                    model_dd <- nc_var_dims(model_f_area)
                    model_depth_i <- depth_dim_of(model_dd)
                    model_index <- NULL
                    if (!data_has_depth && !is.na(model_depth_i)) {
                        k <- nearest_idx(model_dd$vals[[model_depth_i]], 0)
                        model_index <- setNames(list(k), model_dd$names[model_depth_i])
                    }
                    area_key <- if (nzchar(area)) area else "global"
                    if (is.null(entries2d_by_area[[area_key]])) entries2d_by_area[[area_key]] <- list()
                    entries2d_by_area[[area_key]][[key]] <- list(key=key, d=d, f=f, model_index=model_index, model_f=model_f_area)
                } # for f
            } # for key
        } # for area
        if (length(entries2d_by_area) == 0) next

        if (is_fldmean_mode) {
            # area (rows) x dataset (cols: model + every obs `key` found in *any* area, in `obs_keys`' own
            # order) grid, same idea as the timmean maps' depth-rows x dataset-cols grid above -- an area
            # missing its model file, or missing a `key` every *other* area does have, drops that entire row
            # (as the timmean maps already do for a missing model row; `image.plot.nxm`/plot.r's z-mode has
            # no notion of an empty cell mid-grid, only a whole missing row) so every row means the same columns
            col_keys <- obs_keys[obs_keys %in% unique(unlist(lapply(entries2d_by_area, names)))]
            area_rows <- Filter(function(ak) {
                ea <- entries2d_by_area[[ak]]
                !is.null(ea) && !is.null(ea[[1]]$model_f) && all(col_keys %in% names(ea))
            }, c(reccap2_areas, g19_areas, "global"))
            if (length(area_rows) == 0) next
            main_datas <- vector("list", length(area_rows)*(length(col_keys) + 1))
            mi <- 1
            for (area_key in area_rows) {
                ea <- entries2d_by_area[[area_key]]
                # `area` on every cell's own label (not just a row title plot.r's z-mode has no notion of
                # -- see panel_label()'s own `area` argument) so each panel stays identifiable on its own.
                # Obs columns first, model last in each row -- plot.r's own anomaly block needs the *last*
                # entry to be the common reference, and this same ordering doubles as this plot's own
                # visual layout (no separate "main" vs "anomaly" job needed)
                for (key in col_keys) {
                    e <- ea[[key]]
                    main_datas[[mi]] <- list(fin=e$f, label=panel_label(e$d$label, e$d$varname, area=area_key), fac=fac_of(e$d), anom_reverse=anom_reverse_of(e$key))
                    mi <- mi + 1
                }
                model_data_row <- list(fin=ea[[1]]$model_f, label=panel_label(datas[[model_key]]$label, fesom_var, area=area_key), fac=fac_of(datas[[model_key]]))
                if (!is.null(ea[[1]]$model_index)) model_data_row$index <- ea[[1]]$model_index
                main_datas[[mi]] <- model_data_row
                mi <- mi + 1
            } # for area_key
            fout <- file.path(plot_path, mode_name, fesom_var, paste0(fesom_var, "_", mode_name, "_all_data_vs_model_by_area.png"))
            area_job <- list(datas=main_datas, add_contour=F, n=length(area_rows), m=length(col_keys) + 1,
                             zlab=map_zlab(zlab_var, model_f), zlim_quantiles=zlim_quantiles, anom_colorbar=anom_col,
                             anomaly=T, same_units=T, anomaly_zlab=anomaly_zlab_of(zlab_var, model_f), fout=fout)
            ip_opts_mode <- v$ip_opts[[mode_name]] # the mode plot's own overrides only -- `anomaly=T` above computes the anomaly panel's zlim separately, never from this
            if (!is.null(ip_opts_mode)) area_job <- modifyList(area_job, ip_opts_mode)
            plots[[length(plots)+1]] <- area_job
        } else {
            ea <- entries2d_by_area[["global"]]
            # 1 column per obs dataset, then the model last -- plot.r's own anomaly block needs the *last*
            # entry to be the common reference (interpolated onto each other dataset's own axes in turn),
            # and this same ordering doubles as this plot's own visual layout (no separate "main" vs
            # "anomaly" job needed)
            model_data_main <- list(fin=model_f, label=panel_label(datas[[model_key]]$label, fesom_var), fac=fac_of(datas[[model_key]]))
            if (!is.null(ea[[1]]$model_index)) model_data_main$index <- ea[[1]]$model_index
            main_datas <- c(lapply(ea, function(e) list(fin=e$f, label=panel_label(e$d$label, e$d$varname), fac=fac_of(e$d), anom_reverse=anom_reverse_of(e$key))), list(model_data_main))

            fout <- file.path(plot_path, mode_name, fesom_var, paste0(fesom_var, "_", mode_name, "_all_data_vs_model.png"))
            # no explicit n/m: image.plot.nxm's own default n x m logic (unlike the fixed rows x dataset-cols
            # grids above, there's no analogous meaningful row/col split here -- forcing n=1 squeezed every
            # panel into 1 wide row once there were more than a couple datasets)
            global_job <- list(datas=main_datas, add_contour=F,
                              zlab=map_zlab(zlab_var, model_f), zlim_quantiles=zlim_quantiles, anom_colorbar=anom_col,
                              anomaly=T, same_units=T, anomaly_zlab=anomaly_zlab_of(zlab_var, model_f), fout=fout)
            ip_opts_mode <- v$ip_opts[[mode_name]]
            if (!is.null(ip_opts_mode)) global_job <- modifyList(global_job, ip_opts_mode)
            plots[[length(plots)+1]] <- global_job
        } # if is_fldmean_mode
    } # for mode_name
} # for fesom_var

# *fldmean modes (lines_1d$is_fldmean_mode): 1 grid plot per model variable, 3 rows x 5 cols (reccap2 areas,
# g19 areas, global -- the other 10 slots of the 3x5 grid stay empty); every other 1D mode (e.g. zonmean's
# own edge cases, which only ever populate the "global" area): 1 single-panel line plot, as before this
# change. `fac` of each `datas` entry brings all obs to the units of the model; model in black.
area_grid_order <- c(reccap2_areas, g19_areas, "global")
# friendly per-panel titles (the `reccap2_areas`/`g19_areas` names above) where given, else the raw area
# key itself (e.g. "global", which has no friendlier form) -- `area_grid_order`'s own values stay the
# lookup keys into `l$areas` below; only this separate, display-only vector becomes `panel_labels`
area_grid_labels <- ifelse(nzchar(names(area_grid_order)), names(area_grid_order), area_grid_order)
# 3 x 5 (reccap2 areas row, g19 areas row, global row) is specific to exactly this 5-reccap2+5-g19 area
# layout -- only force it when that's actually what's in play; otherwise leave `n`/`m` unset so
# image.plot.nxm() falls back to its own generic default layout for however many panels there really are
area_grid_nm <- if (length(reccap2_areas) == 5 && length(g19_areas) == 5) list(n=3, m=5) else list()
for (l in lines_1d) {
    if (l$is_fldmean_mode) {
        grid_datas <- vector("list", length(area_grid_order))
        for (ai in seq_along(area_grid_order)) {
            a <- l$areas[[area_grid_order[ai]]]
            if (is.null(a)) next # no data for this area -- leave that panel empty
            model_data <- list(fin=a$model_f, label=l$model_label, fac=l$model_fac, col="black", lwd=2)
            if (!is.null(a$model_index)) model_data$index <- a$model_index
            grid_datas[[ai]] <- c(a$datas, list(model_data))
        }
        plots[[length(plots)+1]] <- c(list(grid_datas=grid_datas, panel_labels=area_grid_labels, ylab=l$ylab,
                                         # depth-profile orientation (only "timmean_fldmean" reaches here with
                                         # depth still on it, see the note above) is auto-detected by plot.r
                                         # itself from the data's own dim name -- nothing to pass here for it
                                         fout=file.path(plot_path, l$mode_name, l$var, paste0(l$var, "_", l$mode_name, "_all_data_vs_model_by_area.png"))),
                                      area_grid_nm)
    } else {
        g <- l$areas[["global"]]
        model_data <- list(fin=g$model_f, label=l$model_label, fac=l$model_fac, col="black", lwd=2)
        if (!is.null(g$model_index)) model_data$index <- g$model_index
        plots[[length(plots)+1]] <- list(datas=c(g$datas, list(model_data)), ylab=l$ylab,
                                         fout=file.path(plot_path, l$mode_name, l$var, paste0(l$var, "_", l$mode_name, "_all_data_vs_model.png")))
    }
}

n_pairs <- sum(sapply(vars, function(v) length(setdiff(names(v$datas), model_key))))
message("--> ", length(plots), " comparison plot(s) built from ", n_pairs, " pairing(s) in ", length(vars), " FESOM variable group(s)")

message("run `source(\"~/scripts/r/post/plot.r\")` ...")
source("~/scripts/r/post/plot.r")

