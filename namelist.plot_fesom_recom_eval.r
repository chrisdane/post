# r

hostname <- Sys.info()["nodename"]
if (grepl("levante|^l[0-9]{5}", hostname)) {
    pathpost <- c("/work/ab1095/a270073/post", "/work/ba1103/a270073/post")
    pathplot <- "/work/ab1095/a270073/plots"
} else if (grepl("albedo|^prod-[0-9]+$", hostname)) {
    pathpost <- "/albedo/work/user/cdanek/post"
    pathplot <- "/albedo/work/user/cdanek/plots"
    cdo <- "/albedo/soft/sw/spack-sw/cdo/2.6.0-7vr4w3i/bin/cdo"
} else {
    stop("hostname \"", hostname, "\" unknown: set `pathpost` and `pathplot` for it")
}

# load defaults
plots <- list()
source("~/scripts/r/post/plot.r")

force <- F

# which settings
if (T) {
    setup <- "AWI-ESM-3-REcoM"
    label <- "AE3CC"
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
        from <- 2740 # last 100
        to <- 2839 # last 100
        #to <- 2849
        pathin_fesom <- paste0("/albedo/work/projects/p_awiesm3_cmip7/lahajd001/runtime/awiesm3-v3.5.2-cc/", experiment, "/outdata/fesom")
    }
    fesom_griddes_node <- "/albedo/work/user/cdanek/mesh/fesom2/core3/griddes_core3_node.nc"
    modes <- c("fldmean", "fldmean_ymon", "fldmean_yseas", "timmean", "zonmean", "zonmean_ymon", "zonmean_yseas", "fldint_ymon")
    plot_path <- "/albedo/work/user/cdanek/plots/AWI-ESM-3-REcoM/eval"
    depths_wanted_m <- c(0, 50, 100, 200, 500, 1000) # m; for timmean
    zlim_quantiles <- c(0.1, 0.9) # for map colorbars
    remap_grid <- "r720x360" # lewis_etal_2022/cmems OC-CCI's ocean-colour chl is on a curvilinear polar-stereographic grid
    vars <- list(
        "Alk"=list(datas=list("glodap"=list(setup="glodap", model="mmol_m-3_in-situ", variant="v2.2016b", varname="TAlk", label="GLODAPv2.2016b", col=mycols(2)[2])),
                   anoms=list(c(label, "glodap"))),
        "a_ice_NH"=list(datas=list("nsidc"=list(setup="nsidc", variant="v4.0", varname="siarean", label="NSIDC", col=mycols(2)[2])),
                        anoms=list(c(label, "nsidc"))),
        "a_ice_SH"=list(datas=list("nsidc"=list(setup="nsidc", variant="v4.0", varname="siareas", label="NSIDC", col=mycols(2)[2])),
                        anoms=list(c(label, "nsidc"))),
        "Chl"=list(datas=list("lewis_A"=list(setup="lewis_etal_2022", model="A_arctic_chlor_a", variant="version1", varname="chlor_a", from=2003, to=2021, grid="r720x360", label="Lewis 2013 MODIS", col=mycols(7)[2]),
                              "lewis_S"=list(setup="lewis_etal_2022", model="S_arctic_chlor_a", variant="version1", varname="chlor_a", from=1998, to=2007, grid="r720x360", label="Lewis 2013 SeaWiFS", col=mycols(7)[3]),
                              "johnson_aqua"=list(setup="johnson_etal_2013", model="aqua_chl", variant="v2013.1", varname="chlorophyll", from=2003, to=2011, label="Johnson 2013 MODIS-Aqua", col=mycols(7)[4]),
                              "johnson_seawifs"=list(setup="johnson_etal_2013", model="seawifs_chl", variant="v2013.1", varname="chlorophyll", from=1998, to=2010, label="Johnson 2013 SeaWiFS", col=mycols(7)[5]),
                              "cmems_arc124"=list(setup="cmems", model="OC-CCI_OCEANCOLOUR_ARC_BGC_L4_MY_009_124", variant="v202506", varname="CHL", from=1998, to=2025, grid="r720x360", label="OC-CCI", col=mycols(7)[6]),
                              "cmems_glo104"=list(setup="cmems", model="GlobColour_OCEANCOLOUR_GLO_BGC_L4_MY_009_104", variant="v2019.0", varname="CHL", from=1998, to=2025, label="GlobColour", col=mycols(7)[7]),
                              "cmems_glo108"=list(setup="cmems", model="ESA-CCI_OCEANCOLOUR_GLO_BGC_L4_MY_009_108", variant="v5", varname="CHL", from=1998, to=2025, label="ESA-CCI", col=mycols(8)[8])),
                   anoms=list(c(label, "lewis_A"), c(label, "lewis_S"), c(label, "johnson_aqua"), c(label, "johnson_seawifs"),
                              c(label, "cmems_arc124"), c(label, "cmems_glo104"), c(label, "cmems_glo108"))),
        "CO2f"=list(datas=list("gregor_and_fay_2021"=list(setup="gregor_and_fay_2021", variant="v2021.04.03_5482547", varname="fgco2", fac=-1000/365, label="SeaFlux", col=mycols(2)[2])), # obs molC/m2/yr (>0 into atm) -> FESOM mmolC/m2/d (>0 into ocean): unit conversion + sign flip
                    anoms=list(c(label, "gregor_and_fay_2021"))),
        "DFe"=list(datas=list("huang_etal_2022"=list(setup="huang_etal_2022", variant="Huang2021", varname="dFe", label="Huang 2022", col=mycols(2)[2])), # fac=1 (none applied): FESOM's own "mmol/m3" label for DFe appears wrong, see header note
                   anoms=list(c(label, "huang_etal_2022"))),
        "DiaC"=list(datas=list("buitenhuis_etal_2013"=list(setup="buitenhuis_etal_2013", model="MarEDat20120716Diatoms", variant="20120716", varname="BIOMASS", fac=1/12.01, label="MAREDAT Diatoms", col=mycols(2)[2])),
                    anoms=list(c(label, "buitenhuis_etal_2013"))),
        "DIC"=list(datas=list("glodap"=list(setup="glodap", model="mmol_m-3_in-situ", variant="v2.2016b", varname="PI_TCO2", label="GLODAPv2.2016b", col=mycols(3)[2]),
                              "keppler_etal_2020"=list(setup="keppler_etal_2020", variant="v2020", varname="DIC", label="MOBO-DIC", col=mycols(3)[3])),
                   anoms=list(c(label, "glodap"), c(label, "keppler_etal_2020"))),
        "DIN"=list(datas=list("glodap"=list(setup="glodap", model="mmol_m-3_in-situ", variant="v2.2016b", varname="NO3", label="GLODAPv2.2016b", col=mycols(3)[2]),
                              "woa"=list(setup="woa", variant="v2023", varname="n_an", label="WOA23", col=mycols(3)[3])),
                   anoms=list(c(label, "glodap"), c(label, "woa"))),
        "DSi"=list(datas=list("glodap"=list(setup="glodap", model="mmol_m-3_in-situ", variant="v2.2016b", varname="silicate", label="GLODAPv2.2016b", col=mycols(3)[2]),
                              "woa"=list(setup="woa", variant="v2023", varname="i_an", label="WOA23", col=mycols(3)[3])),
                   anoms=list(c(label, "glodap"), c(label, "woa"))),
        "HetC"=list(datas=list("buitenhuis_etal_2013"=list(setup="buitenhuis_etal_2013", model="MarEDat20120424Microzooplankton", variant="20120424", varname="BIOMASS", fac=1/12.01, label="MAREDAT Microzooplankton", col=mycols(2)[2])),
                    anoms=list(c(label, "buitenhuis_etal_2013"))),
        "MLD3"=list(datas=list("de_boyer_montegut_etal_2023"=list(setup="de_boyer_montegut_etal_2023", variant="v2023", varname="mld_dr003", label="de Boyer Montégut 2023", col=mycols(2)[2])),
                    anoms=list(c(label, "de_boyer_montegut_etal_2023"))),
        "NPP"=list(datas=list("cmems"=list(setup="cmems", model="GlobColour_OCEANCOLOUR_GLO_BGC_L4_MY_009_104", variant="v2019.0", varname="PP", from=1998, to=2025, fac=1/12.01, label="GlobColour", col=mycols(13)[1]), # obs mg C/m2/d -> FESOM mmol C/m2/d
                              "modis_vgpm"=list(setup="ocean_productivity", model="modis_vgpm", variant="r2022", varname="npp", from=2003, to=2023, fac=1/12.01, label="MODIS VGPM", col=mycols(13)[2]),
                              "modis_eppley"=list(setup="ocean_productivity", model="modis_eppley", variant="r2022", varname="npp", from=2003, to=2023, fac=1/12.01, label="MODIS Eppley", col=mycols(13)[3]),
                              "modis_cbpm"=list(setup="ocean_productivity", model="modis_cbpm", variant="r2022", varname="npp", from=2003, to=2021, fac=1/12.01, label="MODIS CbPM", col=mycols(13)[4]),
                              "modis_cafe"=list(setup="ocean_productivity", model="modis_cafe", variant="r2022", varname="npp", from=2003, to=2023, fac=1/12.01, label="MODIS CAFE", col=mycols(13)[5]),
                              "seawifs_vgpm"=list(setup="ocean_productivity", model="seawifs_vgpm", variant="r2022", varname="npp", from=1998, to=2007, fac=1/12.01, label="SeaWiFS VGPM", col=mycols(13)[6]),
                              "seawifs_eppley"=list(setup="ocean_productivity", model="seawifs_eppley", variant="r2014", varname="npp", from=1998, to=2007, fac=1/12.01, label="SeaWiFS Eppley", col=mycols(13)[7]),
                              "seawifs_cbpm"=list(setup="ocean_productivity", model="seawifs_cbpm", variant="r2022", varname="npp", from=1998, to=2007, fac=1/12.01, label="SeaWiFS CbPM", col=mycols(13)[8]),
                              "seawifs_cafe"=list(setup="ocean_productivity", model="seawifs_cafe", variant="r2022", varname="npp", from=1998, to=2007, fac=1/12.01, label="SeaWiFS CAFE", col=mycols(13)[9]),
                              "viirs_vgpm"=list(setup="ocean_productivity", model="viirs_vgpm", variant="r2022", varname="npp", from=2012, to=2023, fac=1/12.01, label="VIIRS VGPM", col=mycols(13)[10]),
                              "viirs_eppley"=list(setup="ocean_productivity", model="viirs_eppley", variant="r2022", varname="npp", from=2012, to=2023, fac=1/12.01, label="VIIRS Eppley", col=mycols(13)[11]),
                              "viirs_cbpm"=list(setup="ocean_productivity", model="viirs_cbpm", variant="r2022", varname="npp", from=2012, to=2023, fac=1/12.01, label="VIIRS CbPM", col=mycols(13)[12]),
                              "viirs_cafe"=list(setup="ocean_productivity", model="viirs_cafe", variant="r2022", varname="npp", from=2012, to=2023, fac=1/12.01, label="VIIRS CAFE", col=mycols(13)[13])),
                   anoms=list(c(label, "cmems"), c(label, "modis_vgpm"), c(label, "modis_eppley"), c(label, "modis_cbpm"), c(label, "modis_cafe"),
                              c(label, "seawifs_vgpm"), c(label, "seawifs_eppley"), c(label, "seawifs_cbpm"), c(label, "seawifs_cafe"),
                              c(label, "viirs_vgpm"), c(label, "viirs_eppley"), c(label, "viirs_cbpm"), c(label, "viirs_cafe"))),
        "O2"=list(datas=list("glodap"=list(setup="glodap", model="mmol_m-3_in-situ", variant="v2.2016b", varname="oxygen", label="GLODAPv2.2016b", col=mycols(3)[2]),
                             "woa"=list(setup="woa", variant="v2023", varname="o_an", label="WOA23", col=mycols(3)[3])),
                  anoms=list(c(label, "glodap"), c(label, "woa"))),
        "pCO2s"=list(datas=list("gregor_and_fay_2021"=list(setup="gregor_and_fay_2021", variant="v2021.04.03_5482547", varname="spco2", label="SeaFlux", col=mycols(2)[2])),
                     anoms=list(c(label, "gregor_and_fay_2021"))),
        "PhyCalc"=list(datas=list("buitenhuis_etal_2013"=list(setup="buitenhuis_etal_2013", model="MarEDat20130523Coccolithophores", variant="20130523", varname="BIOMASS", fac=1/12.01, label="MAREDAT Coccolithophores", col=mycols(2)[2])),
                       anoms=list(c(label, "buitenhuis_etal_2013"))),
        "salt"=list(datas=list("woa"=list(setup="woa", variant="v2023", varname="s_an", label="WOA23", col=mycols(2)[2]),
                               "phc"=list(setup="steele_etal_2001", variant="v3.0", varname="salt", label="PHC3", col=mycols(3)[3])),
                    anoms=list(c(label, "woa"), c(label, "phc"))),
        "temp"=list(datas=list("woa"=list(setup="woa", variant="v2023", varname="t_an", label="WOA23", col=mycols(2)[2]),
                               "phc"=list(setup="steele_etal_2001", variant="v3.0", varname="temp", label="PHC3", col=mycols(3)[3])),
                    anoms=list(c(label, "woa"), c(label, "phc"))),
        "Zoo2C"=list(datas=list("buitenhuis_etal_2013"=list(setup="buitenhuis_etal_2013", model="MarEDat20120524Mesozooplankton", variant="20120524", varname="BIOMASS", fac=1/12.01, label="MAREDAT Mesozooplankton", col=mycols(2)[2])),
                     anoms=list(c(label, "buitenhuis_etal_2013"))),
        "Zoo3C"=list(datas=list("buitenhuis_etal_2013"=list(setup="buitenhuis_etal_2013", model="MarEDat20120216Macrozooplankton", variant="20120216", varname="BIOMASS", fac=1/12.01, label="MAREDAT Macrozooplankton", col=mycols(2)[2])),
                     anoms=list(c(label, "buitenhuis_etal_2013")))
    )
    for (vari in seq_along(vars)) {
        tmp <- list(setup=setup, model="recom", experiment=experiment, varname=names(vars)[vari], from=from, to=to, label=label, col=mycols(1), lwd=2)
        if (tmp$varname == "MLD3") tmp$fac <- -1 # FESOM's MLD3 is negative-down, obs is positive-down
        if (tmp$varname %in% c("a_ice_NH", "a_ice_SH")) { # "a_ice_NH"/"a_ice_SH" are this `vars` list's own
            # keys (so each gets its own model entry/plot), not real FESOM varnames or post.r `area` values
            # -- both actually named "a_ice" on disk, distinguished only by post.r's own `area` field
            tmp$area <- sub("^a_ice_", "", tmp$varname)
            tmp$varname <- "a_ice"
        }
        vars[[vari]][["datas"]][[label]] <- tmp
    } # for vari

} # which setting

###################################################################################

# plot_tmp_dir/remap_grid, and every ensure_*()/nc_var_dims()/var_units()/nearest_idx()/
# depth_dim_of()/time_dim_of()/time_step_labels()/slice_depth_file()/slice_time_file()/anomaly_file()/
# remap_onto()/map_zlab()/anomaly_zlab_of()/panel_label()/fac_of()/data_files() used below now live in
# plot.r itself (generic, sourced early above) -- only this namelist's own eval-specific glue remains here
plot_tmp_dir <- file.path(plot_path, "tmp") # overrides plot.r's own generic default (picked up by the functions above since they look it up at call time, not at the time they were defined)
if (!dir.exists(plot_tmp_dir)) dir.create(plot_tmp_dir, recursive=T)
remap_grid <- "r720x360" # overrides plot.r's own default -- same value, just made explicit here too

model_key <- label # the model's own `datas` entry, added by the `for (vari ...)` loop above, keyed by `label`

# thin wrapper around plot.r's generic `remap_onto()`: looks up `var`'s own FESOM timmean file (this
# namelist's `vars`/`label` data model) and remaps it, named/cached the same way remap_onto() itself would
# if called directly, just with a FESOM-specific tag. `target_d` is `target_f`'s own dataset entry (from
# `datas`), used only for `remap_onto()`'s short `gridname` tag ("<setup>[_<model>]")
remap_fesom_map <- function(var, target_f, target_d, depth_want=NULL) {
    fesom_f <- data_files(vars[[var]]$datas[[label]], "timmean")
    if (length(fesom_f) != 1) {
        message("remap_fesom_map(\"", var, "\"): expected 1 model timmean file, got ", length(fesom_f))
        return(NULL)
    }
    gridname <- paste0(target_d$setup, if (!is.null(target_d$model)) paste0("_", target_d$model))
    remap_onto(fesom_f, target_f, fesom_griddes_node, gridname, depth_want)
}

lines_1d <- list() # per model variable and mode: all obs and the model, for 1 line plot

for (fesom_var in names(vars)) {
    v <- vars[[fesom_var]]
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
            f <- ensure_increasing_grid(f) # also fixes the model column wherever this `f` is later used as its own remap target
            f <- ensure_lon_0_360(f) # normalize to a single lon convention across all obs + the model (which inherits it via remap_fesom_map()'s target)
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
            plots[[length(plots)+1]] <<- c(list(datas=main_datas, add_contour=F,
                                               zlab=map_zlab(fesom_var, ref_f), zlim_quantiles=zlim_quantiles, anom_colorbar=anom_col, fout=fout), main_nm)
        }
        if (length(anom_datas) > 0) {
            fout <- file.path(plot_path, "timmean", fesom_var, paste0(fesom_var, "_timmean_all_data_minus_model_anom.png"))
            plots[[length(plots)+1]] <<- c(list(datas=anom_datas, add_contour=F,
                                               zlab=anomaly_zlab_of(ref_f), zlim_quantiles=zlim_quantiles, anom_colorbar=T, fout=fout), anom_nm)
        }
    } # build_map_grid

    build_map_grid(map3d, depths_wanted_m, any_depth=T)
    build_map_grid(map2d, list(NULL), any_depth=F) # 1 "row" (no depth)

    # --- zonmean/zonmean_ymon/fldmean_ymon family: combined grid (1 row x ndataset[+1] cols); fldmean/zonmean (1-dim) overlaid in 1 line plot ---
    for (mode_name in setdiff(modes, "timmean")) {
        entries2d <- list()
        model_f <- data_files(datas[[model_key]], mode_name)
        if (length(model_f) != 1) {
            if (length(model_f) > 1) message("data_files(model, \"", fesom_var, "\", \"", mode_name, "\"): expected 1 match, got ", length(model_f))
            next
        }
        model_f <- model_f[1]
        for (key in obs_keys) {
            if (is.null(anom_pair_of(key))) next # not requested for this var
            d <- datas[[key]]
            for (f in data_files(d, mode_name)) {
                ndims <- sum(nc_var_dims(f)$lens > 1)
                if (!(ndims %in% 1:2)) {
                    message("skip \"", f, "\" (", ndims, " remaining dim(s), plot.r draws 1 or 2)")
                    next
                }
                if (ndims == 1) { # collected: 1 plot per model variable and mode, see below
                    key_lines <- paste0(fesom_var, "_", mode_name)
                    if (is.null(lines_1d[[key_lines]])) {
                        # the data side's own single remaining dim is either depth itself (e.g. steele_etal_2001/
                        # woa's fldmean(_ymon), which deliberately keeps "every depth" -- a profile-vs-profile
                        # comparison, so the model keeps its own full depth profile too, `model_index` = NULL) or
                        # something else entirely (e.g. cmems/lewis_etal_2022/johnson_etal_2013 chlor_a zonmean's
                        # "lat", with no depth axis at all) -- then the model keeps a depth dim the data side
                        # never had, sliced to the surface (nearest depth to 0) once per key, same convention as
                        # the `ndims == 2` case below
                        data_has_depth <- !is.na(depth_dim_of(nc_var_dims(f)))
                        model_dd <- nc_var_dims(model_f)
                        model_depth_i <- depth_dim_of(model_dd)
                        model_index <- if (!data_has_depth && !is.na(model_depth_i)) setNames(list(nearest_idx(model_dd$vals[[model_depth_i]], 0)), model_dd$names[model_depth_i]) else NULL
                        lines_1d[[key_lines]] <- list(var=fesom_var, mode_name=mode_name, model_f=model_f, model_fac=fac_of(datas[[model_key]]), model_index=model_index,
                                                       model_label=panel_label(datas[[model_key]]$label, fesom_var), ylab=map_zlab(fesom_var, model_f), datas=list())
                    }
                    coli <- length(lines_1d[[key_lines]]$datas) # 0-based index of the entry about to be appended
                    lines_1d[[key_lines]]$datas[[coli+1]] <- list(fin=f, label=panel_label(d$label, d$varname), fac=fac_of(d), col=d$col)
                    next
                }
                # e.g. FESOM's "Chl" (DiaChl+PhyChl, 3D) paired with a surface-only obs product (cmems/
                # lewis_etal_2022/johnson_etal_2013 chlor_a, 2D) -- model keeps a depth dim the data side
                # never had; slice model to the surface (nearest depth to 0) once per `mode_name`, same
                # convention as the map case above
                data_dd <- nc_var_dims(f)
                data_has_depth <- !is.na(depth_dim_of(data_dd))
                model_dd <- nc_var_dims(model_f)
                model_depth_i <- depth_dim_of(model_dd)
                model_index <- NULL
                if (!data_has_depth && !is.na(model_depth_i)) {
                    k <- nearest_idx(model_dd$vals[[model_depth_i]], 0)
                    model_index <- setNames(list(k), model_dd$names[model_depth_i])
                }
                entries2d[[length(entries2d)+1]] <- list(key=key, d=d, f=f, model_index=model_index)
            } # for f
        } # for key
        if (length(entries2d) == 0) next

        ref <- entries2d[[1]]
        # model first, then 1 column per obs dataset -- `anomaly=T` below needs data 1 to be the common
        # reference (interpolated onto each other dataset's own axes in turn), and this same ordering
        # doubles as this plot's own visual layout (no separate "main" vs "anomaly" job needed)
        model_data_main <- list(fin=model_f, label=panel_label(datas[[model_key]]$label, fesom_var), fac=fac_of(datas[[model_key]]))
        if (!is.null(ref$model_index)) model_data_main$index <- ref$model_index
        main_datas <- c(list(model_data_main), lapply(entries2d, function(e) list(fin=e$f, label=panel_label(e$d$label, e$d$varname), fac=fac_of(e$d), anom_reverse=anom_reverse_of(e$key))))

        fout <- file.path(plot_path, mode_name, fesom_var, paste0(fesom_var, "_", mode_name, "_all_data_vs_model.png"))
        # no explicit n/m: image.plot.nxm's own default n x m logic (unlike the fixed depth-rows x
        # dataset-cols grid of the timmean maps above, there's no analogous meaningful row/col split here
        # -- forcing n=1 squeezed every panel into 1 wide row once there were more than a couple datasets)
        plots[[length(plots)+1]] <- list(datas=main_datas, add_contour=F,
                                         zlab=map_zlab(fesom_var, model_f), zlim_quantiles=zlim_quantiles, anom_colorbar=anom_col,
                                         anomaly=T, same_units=T, anomaly_zlab=anomaly_zlab_of(model_f), fout=fout)
    } # for mode_name
} # for fesom_var

# 1 line plot with all obs of a model variable; model in black. `fac` of each `datas` entry brings all obs to the units of the model
for (l in lines_1d) {
    model_data <- list(fin=l$model_f, label=l$model_label, fac=l$model_fac, col="black", lwd=2)
    if (!is.null(l$model_index)) model_data$index <- l$model_index
    job <- list(datas=c(l$datas, list(model_data)), ylab=l$ylab,
                fout=file.path(plot_path, l$mode_name, l$var, paste0(l$var, "_", l$mode_name, "_all_data_vs_model.png")))
    if (l$mode_name == "fldmean") job$mode <- "fldmean"
    plots[[length(plots)+1]] <- job
}

n_pairs <- sum(sapply(vars, function(v) length(setdiff(names(v$datas), model_key))))
message("--> ", length(plots), " comparison plot(s) built from ", n_pairs, " pairing(s) in ", length(vars), " FESOM variable group(s)")

message("run `source(\"~/scripts/r/post/plot.r\")` ...")
source("~/scripts/r/post/plot.r")
