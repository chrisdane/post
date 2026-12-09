# r

# plot netcdf time series/fields (e.g. post.r output); the plot type follows the data shape:
#   1 dim  --> line plot vs that dim
#   2 datasets with 1 dim + mode="pairwise" --> data1 (x) vs data2 (y)
#   2 dims --> contour plot (image.plot.nxm), 1 panel per dataset
# surplus dims are removed via the data's `index`, e.g. index=list(depth=2)
#
# usage: set `plots` (and optional config below) in a namelist and source this file
#
# each element of `plots` is a list with:
#   fout    - output file(s), ".png" and/or ".pdf"; "<plot_from>"/"<plot_to>" are replaced by the plotted years
#   pathout - [optional] output dir, default: dirname(fout)
#   mode    - [optional] "auto" (default) or "pairwise"
#   datas   - list of 1 or more datasets to plot together, each a list with:
#     fin      - netcdf file; a bare file name is searched in `pathpost`
#     varname  - [optional] default: 1st variable of `fin`
#     label    - [optional] default: varname
#     index    - [optional] list(dimname=index) to slice away dims; size-1 dims are dropped anyway
#     fac      - [optional] factor the data is multiplied with, e.g. -1 to flip the sign; default: 1
#     plot_from, plot_to - [optional] overrides the plot-level `plot_from`/`plot_to` (see below) for just this dataset
#     col, lty, lwd - [optional] line plots only
#     ma       - [optional] line plots only; list(nyrs=, align="center"|"right") running mean, overrides `ma_opts`
#   plot_from,
#   plot_to - [optional] calendar-year range to plot; per plot, per dataset or global config
#   width, height, res - [optional] png px and ppi (pdf: width/res, height/res inch); default: plot_sizes()
#   ylab    - [optional] line plots only; default: label and units of the 1st dataset
#   legend_pos - [optional] line plots only; "my_maxempty" (default; "topleft" if it fails),
#             a `legend()` keyword or c(x, y)
#   legend_ncol, legend_cex - [optional] default: 2 and 0.8 if more than 5 datasets, else 1 and 1
#   legend_x_intersp - [optional] space between line and text in character widths; default: 0.5
#   plot_ma - [optional] also save a running-mean version ("_ma<nyrs>" before the extension); default: config `plot_ma`
#   ma_opts - [optional] list(nyrs=, align=) for datasets without own `ma`; overrides config `ma_nyrs`
#   zlim, nlevels, n, m, add_contour - [optional] contour plots only; passed to image.plot.pre()/image.plot.nxm()
#   anom    - [optional] contour plots (2 dims) only; if T, plot every pairwise difference (data_j - data_i,
#             interpolated onto data_i's grid, for all i < j) instead of the datasets themselves
#   zlim_quantiles - [optional] contour plots only; e.g. c(0.1, 0.9): most colors between these quantiles of all panels,
#             with the min and max of the data at the ends of the colorbar
#   anom_colorbar - [optional] contour plots only; F: sequential colors (Spectral) also if zlim includes 0; default: automatic
#   anomaly - [optional] contour plots only; if T: also save the anomaly ("_anom" before the extension).
#             With exactly 2 datasets: "data 2 minus data 1", data 2 interpolated bilinearly to the axes of
#             data 1 (`fields::interp.surface.grid`), NA if any of the 4 surrounding values is NA; no
#             interpolation if the axes are identical; skipped if the units differ. With > 2: "data 1 minus
#             data i" for each i = 2..ndata, each interpolated onto *that* dataset's own axes (not 1 shared
#             grid) and combined into 1 (ndata - 1)-panel plot sharing 1 colorbar; n x m = (ndata - 1) x 1
#             for exactly 2 panels, else image.plot.nxm's own default n x m logic
#   anomaly_zlim - [optional] default: symmetric around 0, from the 99th percentile of the absolute anomaly
#   anomaly_zlab - [optional] colorbar label of the anomaly plot; default: "anomaly [<units of data 1>]"
#   same_units - [optional] if T: the units of both datasets are the same after `fac`, also if the `units` attributes differ
# units in labels are drawn with sub-/superscripts, e.g. "mmolC/m2/d" --> mmolC m^-2 d^-1 (see `fmt_label()`)

message("\n****************** plot.r start ******************")

message("\nload ncdf4, data.table ...")
library(ncdf4)
library(data.table) # frollmean(), for `plot_ma`
message("source myfunctions.r, image.plot.pre.r, image.plot.nxm.r ...")
source("~/scripts/r/functions/myfunctions.r")
source("~/scripts/r/functions/image.plot.pre.r")
source("~/scripts/r/functions/image.plot.nxm.r")

# config; may be set in the namelist
user_set <- function(varname) exists(varname, where=globalenv(), inherits=F)

# not `job$x`: partial matching would return e.g. job$mode for job$m; NULL = not given
job_get <- function(job, field, default=NULL) if (field %in% names(job) && !is.null(job[[field]])) job[[field]] else default
if (!user_set("dry")) dry <- F # if T: do not plot
if (!user_set("force")) force <- F # if T: redo even if fout already exists
if (!user_set("force_remap")) force_remap <- force # if T: also redo remap_onto()'s own expensive full-depth
                                                     # "-remapycon" cache even when it already exists. Defaults
                                                     # to `force` for backwards compatibility, but a caller that
                                                     # sets `force <- T` only to make sure *plots* get redrawn
                                                     # should set `force_remap <- F` explicitly: that full remap
                                                     # is depth-independent (see remap_onto()'s own comment) and
                                                     # is the one genuinely expensive step here (`-P <n>
                                                     # -remapycon` over every depth) -- redoing it once per
                                                     # `depths_wanted_m` row, for every obs product, is the
                                                     # actual cost of a `force <- T` run, while forcing the cheap
                                                     # per-depth `-sellevidx` slice and the `sub` anomaly back in
                                                     # (still gated by plain `force`) is free in comparison
if (!user_set("cdo")) {
    cdo <- suppressWarnings(system("which cdo", intern=T, ignore.stderr=T))
    if (length(cdo) != 1 || !nzchar(cdo)) stop("could not find `cdo` on PATH; set `cdo <- \"/path/to/cdo\"` in the namelist")
}
if (!user_set("plots")) stop("must provide a `plots` list before sourcing plot.r; see namelist.plot.r for an example")
if (!user_set("default_cols")) default_cols <- c("black", "red", "blue", "darkgreen", "orange", "magenta", "cyan", "brown")
if (!user_set("pp")) pp <- plot_sizes()
if (!user_set("line_width")) line_width <- pp$png_width_px # px
if (!user_set("line_height")) line_height <- pp$png_height_px
if (!user_set("contour_width")) contour_width <- 10*pp$png_ppi
if (!user_set("contour_height")) contour_height <- 6*pp$png_ppi
if (!user_set("res")) res <- pp$png_ppi
if (!user_set("family")) family <- "Graphik Regular Trial" # fallback: png "Droid Sans", pdf "sans"
if (!user_set("mgp")) mgp <- c(1.35, 0.5, 0) # lines of axis title (contour plots only), tick labels, axis (default: c(3, 1, 0))
if (!user_set("tcl")) tcl <- -0.3 # tick length (default: -0.5)
if (!user_set("pathpost")) pathpost <- "" # where to search a `fin` given as bare file name
if (!user_set("plot_from")) plot_from <- NULL # calendar-year range of all plots; overridden per plot/dataset
if (!user_set("plot_to")) plot_to <- NULL
if (!user_set("plot_ma")) plot_ma <- F # if T: also save running-mean versions; see header
if (!user_set("ma_nyrs")) ma_nyrs <- 21 # running-mean window in years
if (!user_set("cdo_nthreads")) cdo_nthreads <- max(1, trunc(0.75*as.integer(system("nproc", intern=T)))) # `-P` for any cdo call below that can use several threads; shared login/compute node -- stay moderate
if (!user_set("cdo_nthreads_remapcon")) cdo_nthreads_remapcon <- min(cdo_nthreads, 16) # `-P` specifically for
    # `remapcon`/`remapycon` weight generation (remap_onto()) -- unlike cheap arithmetic
    # cdo calls, YAC's conservative-remap weight generation keeps per-thread working state sized by the
    # *target* grid, so memory cost scales with threads x target-grid-size, not just CPU time; a high-res
    # target (e.g. an 8640x4320 obs grid) at `cdo_nthreads`'s nproc-fraction-based count (e.g. 192 on a
    # 256-core node) can exhaust memory on a shared node even though the exact same command succeeds
    # immediately at a much lower `-P` (confirmed: -P 192 died, -P 4 finished fine, same command/files) --
    # capped to a fixed, modest value here instead, independent of the node's core count
if (!user_set("remap_grid")) remap_grid <- "r360x180" # `remap_onto()`'s fallback remap target when a curvilinear `f` is given no explicit `target`: 1 deg global regular grid, cdo built-in (no grid file needed); a caller's own `remap_grid_want` (e.g. a dataset's own `remap_grid` field) overrides this per call
if (!user_set("plot_tmp_dir")) plot_tmp_dir <- file.path(tempdir(), "plot_tmp") # intermediate files (`remap_onto()`/`slice_*_file()`/`anomaly_file()`) that must not be mistaken for post.r/obs output on a later run -- always under here, never next to their own source file (e.g. a post.r output tree), so a namelist pointing this at `plot_path` keeps every temporary plotting file confined to it
if (!dir.exists(plot_tmp_dir)) dir.create(plot_tmp_dir, recursive=T)

##################################################################################

# time dim names; time goes on the x axis of contour plots
known_time_dimnames <- c("time", "Time", "TIME", "mon")
# depth/level dim names (varies by data source, e.g. glodap's mismatched "depth_surface", FESOM's "nz",
# buitenhuis_etal_2013's upper-case "DEPTH"); depth goes on the inverted y axis of contour plots
# (`mode` = "auto", 2 dims, no time) and is the sole axis of a `mode` = "profile" line plot (1 dim)
known_depth_dimnames <- c("depth", "Depth", "DEPTH", "depth_surface", "nz", "lev", "level", "Level", "LEVEL")
known_lat_dimnames <- c("lat", "Lat", "LAT", "latitude", "Latitude", "LATITUDE")
known_lon_dimnames <- c("lon", "Lon", "LON", "longitude", "Longitude", "LONGITUDE")

##################################################################################

# generic NetCDF/cdo utilities, usable by any namelist (not just comparison-style ones) -- a namelist that
# needs these must `source()` this file once *before* relying on them (e.g. with a placeholder `plots <-
# list()`, then again after `plots` is actually populated, to also run the main loop below); see
# namelist.plot_fesom_recom_eval.r for the pattern.

# `f`'s 1st (real) variable's dims (name, length, values)
nc_var_dims <- function(f) {
    varname <- trimws(strsplit(trimws(system(paste0(cdo, " --pedantic -s showname ", f), intern=T)), "[[:space:]]+")[[1]][1])
    nc <- ncdf4::nc_open(f)
    on.exit(ncdf4::nc_close(nc))
    if (is.null(nc$var[[varname]])) stop("nc_var_dims(\"", f, "\"): variable \"", varname, "\" not found")
    dims <- nc$var[[varname]]$dim
    list(varname=varname, names=sapply(dims, "[[", "name"), lens=sapply(dims, "[[", "len"), vals=lapply(dims, "[[", "vals"))
}
# `varname`'s units attribute in `f`
var_units <- function(f, varname) {
    nc <- ncdf4::nc_open(f); on.exit(ncdf4::nc_close(nc))
    att <- suppressWarnings(ncdf4::ncatt_get(nc, varname, "units")) # in case warnPartialMatchDollar=T && warn=2
    if (att$hasatt) att$value else ""
}
nearest_idx <- function(vals, want) which.min(abs(vals - want))
depth_dim_of <- function(dd) { # index of `dd`'s (a `nc_var_dims()` result) recognized, surviving depth dim; NA if none/ambiguous
    survive <- dd$lens > 1
    i <- which(survive & !is.na(match(dd$names, known_depth_dimnames)))
    if (length(i) == 1) i else NA_integer_
}
time_dim_of <- function(dd) { # index of `dd`'s recognized, surviving time dim; NA if none/ambiguous
    survive <- dd$lens > 1
    i <- which(survive & !is.na(match(dd$names, known_time_dimnames)))
    if (length(i) == 1) i else NA_integer_
}
# `f`'s own time steps as a 1-based month (1-12, `ntime`=12) or season (1-4, JFM/AMJ/JAS/OND, `ntime`=4)
# index per step, from its actual dates -- not assumed to already be in that order (e.g. cdo picks each
# step's *own* mean timestamp, and 2 datasets being compared need not start the same month)
time_step_labels <- function(f, ntime) {
    ts <- system(paste0(cdo, " -s showtimestamp ", f), intern=T)
    ts <- trimws(strsplit(paste(ts, collapse=" "), "[[:space:]]+")[[1]])
    ts <- ts[nzchar(ts)]
    mons <- as.integer(substr(ts, 6, 7))
    if (length(mons) != ntime || anyNA(mons)) stop("time_step_labels(\"", f, "\", ", ntime, "): could not parse ", ntime, " month(s) from timestamps: ", paste(ts, collapse=", "))
    if (ntime == 12) mons else (mons - 1) %/% 3 + 1
}

# a map-plotting namelist's ocean-colour-style curvilinear (2D lon/lat) grid has no cell bounds usable by
# base R's `image()` (used by the map engine below), which requires a plain rectilinear grid with strictly
# increasing 1D lon/lat ("increasing 'x' and 'y' values expected" otherwise) -- any curvilinear file is
# conservatively remapped onto a fixed global regular grid first, see remap_onto() below
is_curvilinear <- function(f) any(grepl("gridtype\\s*=\\s*curvilinear", system(paste0(cdo, " --pedantic griddes ", f), intern=T)))
# `f` sliced to its depth index `k` (NULL: no slicing, used as is) -- a small, real intermediate file for
# feeding into e.g. `anomaly_file()` below, or as an ordinary `plot.r` `data` entry. Written to
# `plot_tmp_dir`, *not* next to `f` itself: `f` normally lives under a post.r output tree that some callers
# (e.g. namelist.plot_fesom_recom_eval.r's `obs_files()`-equivalent) rescan via a blanket
# `list.files(pattern="\\.nc$")` on every run -- a sidecar written there would get picked up as if it were
# a brand new input file on the next run
slice_depth_file <- function(f, k) {
    if (is.null(k)) return(f)
    fout <- file.path(plot_tmp_dir, paste0(tools::file_path_sans_ext(basename(f)), "_levidx", k, ".nc"))
    if (!file.exists(fout) || force) {
        fout_tmp <- paste0(fout, ".tmp_", Sys.getpid())
        cmd <- paste0(cdo, " --pedantic -O -s sellevidx,", k, " ", f, " ", fout_tmp)
        message("\nslice_depth_file(\"", basename(f), "\", levidx=", k, ") ...")
        message("run `", cmd, "` ...")
        if (system(cmd) != 0 || !file.exists(fout_tmp)) { unlink(fout_tmp); stop("slice_depth_file(\"", f, "\", levidx=", k, "): `", cmd, "` failed") }
        file.rename(fout_tmp, fout)
    }
    fout
}
# same idea, for 1 time step (`k`, 1-based) of a month/season climatology -- a real (lat,depth)- or
# (lon,lat)-style 2D slice this file's own data shape otherwise already draws
slice_time_file <- function(f, k) {
    fout <- file.path(plot_tmp_dir, paste0(tools::file_path_sans_ext(basename(f)), "_time", k, ".nc"))
    if (!file.exists(fout) || force) {
        fout_tmp <- paste0(fout, ".tmp_", Sys.getpid())
        cmd <- paste0(cdo, " --pedantic -O -s seltimestep,", k, " ", f, " ", fout_tmp)
        message("\nslice_time_file(\"", basename(f), "\", timestep=", k, ") ...")
        message("run `", cmd, "` ...")
        if (system(cmd) != 0 || !file.exists(fout_tmp)) { unlink(fout_tmp); stop("slice_time_file(\"", f, "\", timestep=", k, "): `", cmd, "` failed") }
        file.rename(fout_tmp, fout)
    }
    fout
}
# `f1` minus `f2` (both optionally pre-scaled by `fac1`/`fac2`) -- as a real small .nc file, so a combined
# comparison grid can reuse `image.plot.nxm` on it as ordinary data, with no further `plot.r` changes
# needed. `has_level`=T: both sides were independently sliced to a single depth whose actual level
# *values* can differ cosmetically even though they represent "the same" depth (e.g. 2 different
# nearest-match searches onto the same target depth) -- `cdo sub` refuses to difference 2 fields with
# different zaxis values, so both are normalized to level 0 right before subtracting, purely to satisfy
# cdo's own zaxis-match check (a caller's own label/row already carries the real depth).
anomaly_file <- function(f1, f2, fac1=1, fac2=1, has_level=F) {
    fout <- file.path(plot_tmp_dir, sub("\\.nc$", "_minus_obs.nc", basename(f1)))
    if (!file.exists(fout) || force) {
        fout_tmp <- paste0(fout, ".tmp_", Sys.getpid())
        setlev <- if (has_level) "-setlevel,0 " else ""
        lhs <- paste0(setlev, if (fac1 != 1) paste0("-mulc,", fac1, " ") else "", f1)
        rhs <- paste0(setlev, if (fac2 != 1) paste0("-mulc,", fac2, " ") else "", f2)
        cmd <- paste0(cdo, " --pedantic -O -s sub ", lhs, " ", rhs, " ", fout_tmp)
        message("\nanomaly_file(): \"", basename(f1), "\" minus \"", basename(f2), "\" (fac1=", fac1, ", fac2=", fac2, ", has_level=", has_level, ") ...")
        message("run `", cmd, "` ...")
        if (system(cmd) != 0 || !file.exists(fout_tmp)) { unlink(fout_tmp); stop("anomaly_file(\"", f1, "\", \"", f2, "\"): `", cmd, "` failed") }
        file.rename(fout_tmp, fout)
    }
    fout
}
# remap `fin` (e.g. an unstructured-mesh model variable, `-setgrid,griddes` gives it a grid cdo can remap
# from) onto `target_f`'s own grid, optionally at the depth index nearest `depth_want`. The expensive part
# of `-remapycon` is generating the horizontal interpolation weights, which is independent of how many
# depths `fin` has -- so that full remap (every depth, done once) is cached under `fin`'s own directory by
# target only, and a later request for a different `depth_want` onto the same target just does a cheap
# `-sellevidx` out of that cache instead of re-running `-remapycon` from scratch (as looping callers, e.g. a
# map grid's several depth rows, used to do once per depth before). `gridname` (e.g. "woa" or
# "buitenhuis_etal_2013_MarEDat20120716Diatoms") is the caller's own short tag for `target_f`'s grid, used
# (instead of `target_f`'s own, often much longer, basename) to keep the cache filename short.
# Returns a plot-ready version of `f`: on a strictly increasing, 0-360 lon/lat axis, and remapped (cdo
# conservative `remapycon`) onto `target`'s own grid whenever `target` is given (the real model-onto-obs use,
# `target` = another file) or `f` itself turns out curvilinear (then onto `remap_grid_want`/the global
# `remap_grid` default instead, just to get `f` itself onto a plottable rectilinear grid). `griddes` [o]:
# assigned to `f` first via `-setgrid` when given (FESOM's own unstructured output has no grid of its own).
# Replaces the former separate ensure_rectilinear()/ensure_increasing_grid()/ensure_lon_0_360() + remap_onto()
# quartet: every applicable cdo operator for a given `f` is chained into 1 pipe and cached as 1 output file
# (under `plot_tmp_dir`, *never* next to `f` itself -- unlike this function's own former self, which wrote its
# remap next to `fin`'s post.r tree; every temporary plotting file now stays confined to `plot_tmp_dir`/
# `plot_path`) instead of writing 1 intermediate file per fix as before.
# `gridname` [o]: a short tag for `target` in the cached filename, needed only when `target` is a file path
# (its own basename would otherwise make an unwieldy/ambiguous cache name); unused when `target` is NULL.
# `depth_want` [o]: only once actually remapped (`target` given, or `f` curvilinear) and `f` has a depth
# dim -- after remapping at every depth (cached once, reused across different `depth_want` calls), also slice
# to the depth nearest `depth_want` (a 2nd, cheap, separately cached step, as before).
remap_onto <- function(f, target=NULL, griddes=NULL, gridname=NULL, depth_want=NULL, remap_grid_want=NULL) {
    do_remap <- !is.null(target) || is_curvilinear(f)
    remap_target <- if (!is.null(target)) target else if (!is.null(remap_grid_want)) remap_grid_want else remap_grid

    # only meaningful (and only checked) when nothing is being remapped: a remap target's own grid (an
    # explicit `target` file, or the always-increasing/0-360 `remap_grid`) is already well-formed, so a
    # curvilinear/decreasing/wrong-lon-convention `f` is fully fixed by the remap alone
    need_invertlat <- F; need_invertlon <- F; need_lonshift <- F
    if (!do_remap) {
        gd <- system(paste0(cdo, " --pedantic griddes ", f), intern=T)
        axinc <- function(name) suppressWarnings(as.numeric(sub(".*=\\s*", "", grep(paste0("^\\s*", name, "\\s*="), gd, value=T)[1])))
        xfirst <- suppressWarnings(as.numeric(sub(".*=\\s*", "", grep("^\\s*xfirst\\s*=", gd, value=T)[1])))
        xinc <- axinc("xinc")
        need_invertlat <- !is.na(axinc("yinc")) && axinc("yinc") < 0
        need_invertlon <- !is.na(xinc) && xinc < 0
        # a regular, increasing, already-"0-360-ish" lonlat grid can still have its own seam sitting
        # somewhere other than lon 0/360 (e.g. GLODAP's native xfirst=20.5, vs. the canonical half-cell
        # start xinc/2=0.5) -- not just the "-180 to 180" case (xfirst<0) the old check alone caught. Both
        # get re-seated onto the same canonical 0.5-359.5-ish start the same way: `sellonlatbox,0,360`
        # on a grid cdo recognizes as cyclic does a real wraparound reorder, not just a clip (confirmed by
        # the existing xfirst<0 case's own cached output), so this also fixes a merely-offset positive start
        canon_first <- if (!is.na(xinc)) abs(xinc)/2 else 0.5
        need_lonshift <- !is.na(xfirst) && !is.na(canon_first) && abs(((xfirst - canon_first + 180) %% 360) - 180) > 1e-6
    }

    # applied left-to-right here; cdo itself chains right-to-left, so the actual command reverses this
    ops <- c(if (!is.null(griddes)) paste0("setgrid,", griddes),
             if (do_remap) paste0("remapycon,", remap_target),
             if (need_invertlat) "invertlat",
             if (need_invertlon) "invertlon",
             if (need_lonshift) "sellonlatbox,0,360,-90,90")

    dd <- nc_var_dims(f)
    depth_i <- depth_dim_of(dd)
    has_depth <- do_remap && !is.na(depth_i) # depth-slicing (below) only ever applied to an actual remap

    if (length(ops) == 0) {
        fout_all <- f # nothing to fix
    } else {
        tag <- if (do_remap) (if (!is.null(gridname)) gridname else if (!is.null(target)) tools::file_path_sans_ext(basename(target)) else remap_target) else NULL
        suffix <- paste(c(if (do_remap) paste0("remapycon_", tag), if (need_invertlat) "invertlat",
                           if (need_invertlon) "invertlon", if (need_lonshift) "lon0360"), collapse="_")
        fout_all <- file.path(plot_tmp_dir, paste0(tools::file_path_sans_ext(basename(f)), "_", suffix, if (has_depth) "_all", ".nc"))
        redo <- if (do_remap) force_remap else force # `force_remap`, not plain `force`, for the expensive
                                                       # remap case -- see its own comment above; the cheap
                                                       # invertlat/invertlon/lon-shift-only case keeps using
                                                       # plain `force`, as it always did
        if (!file.exists(fout_all) || redo) {
            fout_tmp <- paste0(fout_all, ".tmp_", Sys.getpid()) # write-then-rename: a killed run must not leave a
                                                                 # corrupt file that a later run's `file.exists(fout)` mistakes for done
            cmd <- paste0(cdo, " --pedantic -L -O -s -P ", cdo_nthreads_remapcon, " -", paste(rev(ops), collapse=" -"), " ", f, " ", fout_tmp)
            message("\nremap_onto(): \"", basename(f), "\": ", paste(ops, collapse=" | "), " ...")
            message("run `", cmd, "` ...")
            if (system(cmd) != 0 || !file.exists(fout_tmp)) {
                unlink(fout_tmp)
                stop("remap_onto(\"", f, "\"): `", cmd, "` failed")
            }
            file.rename(fout_tmp, fout_all)
        }
    }
    if (!has_depth) return(fout_all) # no remap at all, or a remap with nothing further to slice

    if (is.null(depth_want)) depth_want <- 0
    k <- nearest_idx(dd$vals[[depth_i]], depth_want)
    depth_val <- round(dd$vals[[depth_i]][k], 1)
    fout <- file.path(plot_tmp_dir, paste0(tools::file_path_sans_ext(basename(fout_all)), "_lev", depth_val, ".nc"))
    if (!file.exists(fout) || force) {
        fout_tmp <- paste0(fout, ".tmp_", Sys.getpid())
        cmd <- paste0(cdo, " --pedantic -O -s sellevidx,", k, " ", fout_all, " ", fout_tmp)
        message("\nremap_onto(): slice depth ", depth_val, " (levidx=", k, ") from the cached full-depth remap of \"", basename(f), "\" ...")
        message("run `", cmd, "` ...")
        if (system(cmd) != 0 || !file.exists(fout_tmp)) { unlink(fout_tmp); stop("remap_onto(\"", f, "\"): `", cmd, "` failed") }
        file.rename(fout_tmp, fout)
    }
    fout
}
# a map/contour panel's zlab/label built from a variable's own `varname`/units in `f`, e.g. "salt [psu]"
map_zlab <- function(varlabel, f, varname=NULL) {
    if (is.null(varname)) varname <- nc_var_dims(f)$varname
    units <- var_units(f, varname)
    units <- sub("^\\[(.*)\\]$", "\\1", units) # some files store units already bracketed, e.g. "[mmol/m3]"
    if (nzchar(units)) paste0(varlabel, " [", units, "]") else varlabel
}
anomaly_zlab_of <- function(varlabel, f, varname=NULL) {
    if (is.null(varname)) varname <- nc_var_dims(f)$varname
    units <- var_units(f, varname)
    units <- sub("^\\[(.*)\\]$", "\\1", units)
    paste0(varlabel, " anomaly", if (nzchar(units)) paste0(" [", units, "]"))
}
# a panel's label/zname: "<data product or model label> (<varname>[, <depth> m])"
panel_label <- function(lbl, varname, depth_m=NULL, area=NULL) paste0(lbl, " (", varname, if (!is.null(depth_m)) paste0(", ", round(depth_m), " m") else "", if (!is.null(area)) paste0(", ", area) else "", ")")
# `d`'s own `fac` (e.g. unit conversion, sign flip), or 1 (no-op) if not given
fac_of <- function(d) if (is.null(d$fac)) 1 else d$fac
# 1 dataset entry `d` (e.g. `setup`/`varname`/optionally `model`/`experiment`/`variant`/`from`/`to`)'s
# matching file(s) under `mode_name`, built from post.r's own exact filename convention
# (varnameout_dtin_mode_name_depth_area_setup_model_experiment_variant_grid[_from-to].nc, see post.r's own
# `fout` construction); `dtin`/`depth` (both post.r-chosen, not known in advance here) wildcarded;
# `variant` defaults to post.r's own default ("r1i1p1f1") when not given, same as post.r itself. Searches
# every `pathpost` entry (a single path, or several in search order, e.g. levante's 2) and returns matches
# from all of them combined.
# `d$grid` [o]: most post.r fouts stay on the native/unstructured grid ("gn"), but a few modes (e.g. a
# curvilinear obs product's timmean/ymonmean, pre-remapped at post-time instead of on the fly here) are
# tagged with their actual target grid instead (see namelist.post_data_oce.r's lewis_etal_2022/cmems OC-CCI
# blocks) -- tried as a fallback *after* "gn" comes up empty, so a dataset whose other modes (e.g. zonmean)
# are still plain "gn" keeps finding those too, with no mode-specific entry needed.
# memoized directory listings for data_files() below -- `ddir` (built inside `find_grid()`) depends only on
# pathpost/setup/mode_name/varname, not on area/model/experiment/variant/from/to/grid, but a namelist's own
# area loop (e.g. reccap2/g19) asks data_files() for the *same* ddir many times per obs key/mode, each
# previously paying a fresh `dir.exists()` + `Sys.glob()` filesystem round-trip -- expensive on a
# networked/parallel filesystem. 1 real `list.files()` per distinct ddir (cached here, keyed by ddir, for
# the rest of this R session), every later call for that ddir matching its own pattern against the cached
# listing in memory instead.
data_files_dir_cache <- new.env(parent=emptyenv())
data_files <- function(d, mode_name) {
    find_grid <- function(grid) {
        # each entry: list(hits=<character>, tried=<character>) for 1 `pathpost` entry; combined below --
        # returned rather than accumulated via `<<-`, so this stays an ordinary, side-effect-free closure
        per_path <- lapply(pathpost, function(pp_i) {
            ddir <- file.path(pp_i, d$setup, mode_name, d$varname)
            variant <- if (!is.null(d$variant)) d$variant else "r1i1p1f1"
            # `d$area` [o]: post.r's own `area` job field (e.g. "NH"/"SH") lands in fout right after
            # mode_name[_depth], before setup -- without it, the bare wildcard after mode_name would match
            # every area (and no-area) variant alike, so a caller with >1 area (e.g. a_ice NH vs SH) must
            # set it to disambiguate which one it wants
            # `d$level_fout` [o]: post.r's own `level_fout` job field (e.g. "100m") -- when a var's depths
            # each landed in their own separate file (e.g. expCproxy/DetC/idetz2c), set this to the exact
            # depth wanted instead of the bare wildcard, which would otherwise match every depth variant
            # alike (and be ambiguous about which one came back). Trailing "*" kept after it (not a fully
            # exact "_<level_fout>_<area>...") so the still-unset-by-default `d$area` segment right after
            # it (post.r's own fout always carries an explicit area, "global" when none was requested) is
            # still absorbed the same way the bare wildcard always did -- else this would also need an
            # explicit "_global" fallback whenever `d$area` is NULL
            pattern <- paste0(d$varname, "_*_", mode_name, if (!is.null(d$level_fout)) paste0("_", d$level_fout, "*") else "*",
                               if (!is.null(d$area)) paste0("_", d$area),
                               "_", d$setup,
                               if (!is.null(d$model)) paste0("_", d$model),
                               if (!is.null(d$experiment)) paste0("_", d$experiment),
                               "_", variant, "_", grid,
                               if (!is.null(d$from) && !is.null(d$to)) paste0("_", d$from, "-", d$to),
                               ".nc")
            fpattern <- file.path(ddir, pattern)

            if (!exists(ddir, envir=data_files_dir_cache, inherits=F)) {
                assign(ddir, if (dir.exists(ddir)) list.files(ddir, full.names=T) else character(0), envir=data_files_dir_cache)
            }
            listing <- get(ddir, envir=data_files_dir_cache, inherits=F)
            dir_missing <- length(listing) == 0 && !dir.exists(ddir) # `dir.exists()` here is cheap: only
                                                                       # reached once the cached listing is
                                                                       # already known empty, just to word
                                                                       # the 0-found message correctly
            hits <- if (length(listing) == 0) character(0) else {
                h <- listing[grepl(utils::glob2rx(pattern), basename(listing))]
                # the comment above already notes the bare wildcard matches every area variant alike when
                # `d$area` is unset -- normally harmless (NH/SH-style callers always set `area` on both
                # sides, so this path is never hit for them), but a reccap2-/g19-masked variant now
                # commonly coexists right next to the unmasked (global) file for the *same* dataset/mode
                # (`add_region_masks()` in the post namelists), so an unset `d$area` (wanting *only* the
                # global file) must drop those
                if (is.null(d$area)) h <- h[!grepl("_(reccap2-[a-z]+|g19-[A-Za-z0-9-]+)_", basename(h))]
                h
            }
            list(hits=hits, tried=paste0(fpattern, if (dir_missing) " (dir does not exist)"))
        })
        list(hits=unlist(lapply(per_path, "[[", "hits")), tried=unlist(lapply(per_path, "[[", "tried")))
    }
    r <- find_grid("gn")
    files <- r$hits; tried <- r$tried # every full fpattern actually tried, across pathpost entries and grid
                                        # fallback, for the 0-found message below -- kept even when `ddir`
                                        # doesn't exist, so that case is visible too
    if (length(files) == 0 && !is.null(d$grid)) {
        r2 <- find_grid(d$grid)
        files <- r2$hits; tried <- c(tried, r2$tried)
    }
    if (length(files) == 0) message("--> data_files(): 0 file(s) found for setup=\"", d$setup, "\", mode=\"", mode_name, "\", varname=\"", d$varname, "\"",
                                    if (!is.null(d$model)) paste0(", model=\"", d$model, "\""),
                                    if (!is.null(d$area)) paste0(", area=\"", d$area, "\""),
                                    " (tried grid=\"gn\"", if (!is.null(d$grid)) paste0(" and grid=\"", d$grid, "\""), "):\n",
                                    paste0("    ", tried, collapse="\n"))
    # a caller expecting exactly 1 match (most do) only learns the *count* from `length(files)` -- print
    # which files those actually are too, same as the 0-found case above, so a caller's own "expected 1
    # match, got N" message doesn't have to re-derive or re-print them itself
    if (length(files) > 1) message("--> data_files(): ", length(files), " file(s) found for setup=\"", d$setup, "\", mode=\"", mode_name, "\", varname=\"", d$varname, "\"",
                                    if (!is.null(d$model)) paste0(", model=\"", d$model, "\""),
                                    if (!is.null(d$area)) paste0(", area=\"", d$area, "\""),
                                    ":\n", paste0("    ", files, collapse="\n"))
    files
}

# "a/{x,y}/b" --> c("a/x/b", "a/y/b")
brace_expand <- function(x) {
    out <- c()
    for (p in x) {
        m <- regexpr("\\{[^{}]*\\}", p)
        if (m == -1) {
            out <- c(out, p)
        } else {
            alts <- strsplit(substr(p, m + 1, m + attr(m, "match.length") - 2), ",", fixed=T)[[1]]
            out <- c(out, brace_expand(paste0(substr(p, 1, m - 1), alts, substr(p, m + attr(m, "match.length"), nchar(p)))))
        }
    }
    out
} # brace_expand

# `fin` as is if it exists, else its basename searched for under `pathpost`
resolve_fin <- function(fin, ploti, datai) {
    if (is.null(fin)) stop("plot ", ploti, ", data ", datai, " has no `fin`")
    if (file.exists(fin)) return(fin)
    dirs <- brace_expand(pathpost)
    dirs <- dirs[nzchar(dirs) & dir.exists(dirs)]
    # fast: `fin` relative to `pathpost`
    hits <- file.path(dirs, fin)
    hits <- hits[file.exists(hits)]
    if (length(hits) == 1) return(hits)
    if (length(hits) > 1) stop("plot ", ploti, ", data ", datai, ": `fin` = \"", fin, "\" found more than once under `pathpost`:\n", paste(hits, collapse="\n"))
    # slow: recursive search for its basename
    re <- paste0("^", gsub("([.+^$()|{}\\[\\]\\\\])", "\\\\\\1", basename(fin)), "$")
    if (length(dirs) > 0) message("--> run list.files(recursive=T, full.names=T, pattern=\"", re, "\") in:\n", paste(dirs, collapse="\n"))
    hits <- if (length(dirs) > 0) list.files(dirs, recursive=T, full.names=T, pattern=re) else c()
    if (length(hits) == 0) stop("plot ", ploti, ", data ", datai, ": `fin` = \"", fin, "\" not found (also not under `pathpost` = \"", paste(pathpost, collapse="\", \""), "\")")
    if (length(hits) > 1) stop("plot ", ploti, ", data ", datai, ": `fin` = \"", fin, "\" found more than once under `pathpost`:\n", paste(hits, collapse="\n"))
    hits
} # resolve_fin

# bilinear-style interpolation of a regular-grid `z_src` (dim length(x_src) x length(y_src)) onto
# `x_tgt`/`y_tgt`, as 2 separable 1-dim passes (`approx()` along x, then along y); used by `anom` (see
# header) to difference 2 datasets that are on different, but each individually regular, grids (e.g.
# obs vs FESOM's own zonmean/fldmean lat or depth bins). NA outside `x_src`/`y_src`'s range (no extrapolation).
# exception: a 12-step POSIXct x (a "_ymon" monthly climatology) is matched by *position*, not value --
# cdo's `ymonmean` gives each file its own, mutually non-comparable absolute reference date per month
# (see `month_ticks` below), so value-based interpolation would wrongly see disjoint ranges and return all-NA.
interp_grid <- function(x_src, y_src, z_src, x_tgt, y_tgt) {
    if (inherits(x_src, "POSIXct") && inherits(x_tgt, "POSIXct") && length(x_src) == length(x_tgt)) {
        tmp <- z_src
    } else {
        tmp <- matrix(NA_real_, nrow=length(x_tgt), ncol=length(y_src))
        for (j in seq_along(y_src)) {
            v <- z_src[, j]
            if (sum(!is.na(v)) >= 2) tmp[, j] <- approx(x_src, v, xout=x_tgt)$y # else: leave as NA (e.g. an all-masked row)
        }
    }
    out <- matrix(NA_real_, nrow=length(x_tgt), ncol=length(y_tgt))
    for (i in seq_len(nrow(tmp))) {
        v <- tmp[i, ]
        if (sum(!is.na(v)) >= 2) out[i, ] <- approx(y_src, v, xout=y_tgt)$y
    }
    out
} # interp_grid

# read 1 dataset; `plot_from`/`plot_to` (may be NULL) overridden by those of `d`
read_data <- function(d, ploti, datai, plot_from=NULL, plot_to=NULL) {
    fin <- resolve_fin(job_get(d, "fin"), ploti, datai)
    nc <- ncdf4::nc_open(fin)
    varname <- job_get(d, "varname")
    if (is.null(varname)) {
        cmd <- paste0(cdo, " -s showname ", fin)
        varname <- trimws(system(cmd, intern=T))
        varname <- strsplit(varname, "[[:space:]]+")[[1]][1]
        if (is.na(varname) || !nzchar(varname)) stop("plot ", ploti, ", data ", datai, ": could not determine a variable name via `", cmd, "`")
        message("--> data ", datai, ": `varname` not given --> `", cmd, "` --> \"", varname, "\"")
    }
    if (is.null(nc$var[[varname]])) {
        stop("plot ", ploti, ", data ", datai, ": variable \"", varname, "\" not found in \"", fin, "\". available: ",
             paste(names(nc$var), collapse=", "))
    }
    vardims <- sapply(nc$var[[varname]]$dim, function(dd) dd$name)
    time_dim_ind <- which(!is.na(match(vardims, known_time_dimnames)))
    time_dim_name <- if (length(time_dim_ind) == 1) vardims[time_dim_ind] else NA_character_

    # read only the needed time steps
    plot_from_d <- job_get(d, "plot_from", plot_from)
    plot_to_d <- job_get(d, "plot_to", plot_to)
    if (!is.null(plot_from_d) && !is.null(plot_to_d) && plot_from_d > plot_to_d) {
        stop("plot ", ploti, ", data ", datai, ": `plot_from` = ", plot_from_d, " > `plot_to` = ", plot_to_d)
    }
    start <- count <- i_from <- i_to <- NULL
    if (!is.null(plot_from_d) || !is.null(plot_to_d)) {
        if (length(time_dim_ind) != 1) {
            message("--> data ", datai, ": `plot_from`/`plot_to` given but found ", length(time_dim_ind),
                    " recognized time dim(s) among ", paste(vardims, collapse=", "), " --> ignore `plot_from`/`plot_to`")
        } else {
            tdim <- vardims[time_dim_ind]
            traw <- nc$dim[[tdim]]$vals
            tunits <- if (is.null(nc$dim[[tdim]]$units)) "" else nc$dim[[tdim]]$units
            tvals <- maybe_time_axis(tdim, traw, tunits)
            if (!inherits(tvals, "POSIXct")) {
                message("--> data ", datai, ": `plot_from`/`plot_to` given but dim \"", tdim, "\"'s units = \"", tunits,
                        "\" could not be converted to a time axis --> ignore `plot_from`/`plot_to`")
            } else {
                from_bound <- if (is.null(plot_from_d)) -Inf else as.POSIXct(paste0(plot_from_d, "-01-01 00:00:00"), tz="UTC")
                to_bound <- if (is.null(plot_to_d)) Inf else as.POSIXct(paste0(plot_to_d, "-12-31 23:59:59"), tz="UTC")
                keep <- which(tvals >= from_bound & tvals <= to_bound)
                if (length(keep) == 0) {
                    stop("plot ", ploti, ", data ", datai, ": `plot_from` = ", if (is.null(plot_from_d)) "NULL" else plot_from_d,
                         ", `plot_to` = ", if (is.null(plot_to_d)) "NULL" else plot_to_d, " match no time step of dim \"", tdim,
                         "\" in \"", fin, "\" (", length(tvals), " steps, ", format(tvals[1]), " to ", format(tvals[length(tvals)]), ")")
                }
                if (!all(diff(keep) == 1)) {
                    stop("plot ", ploti, ", data ", datai, ": time steps of dim \"", tdim, "\" matching `plot_from`/`plot_to` ",
                         "are not contiguous -- unexpected, check the file's time axis")
                }
                i_from <- min(keep); i_to <- max(keep)
                start <- rep(1, length(vardims)); count <- rep(-1, length(vardims))
                start[time_dim_ind] <- i_from
                count[time_dim_ind] <- i_to - i_from + 1
                message("--> data ", datai, ": `plot_from`/`plot_to` --> read only time steps ", i_from, "-", i_to,
                        " of ", length(tvals), " (", format(tvals[i_from]), " to ", format(tvals[i_to]), ")")
            }
        }
    }

    arr <- if (is.null(start)) {
        ncdf4::ncvar_get(nc, varname, collapse_degen=F)
    } else {
        ncdf4::ncvar_get(nc, varname, start=start, count=count, collapse_degen=F)
    }
    units_att <- suppressWarnings(ncdf4::ncatt_get(nc, varname, "units"))
    units <- if (units_att$hasatt) units_att$value else ""
    dimvals <- lapply(seq_along(vardims), function(i) {
        vals <- nc$dim[[vardims[i]]]$vals
        if (!is.null(start) && i == time_dim_ind) vals <- vals[i_from:i_to]
        vals
    })
    names(dimvals) <- vardims
    dimunits <- vapply(vardims, function(nm) if (is.null(nc$dim[[nm]]$units)) "" else nc$dim[[nm]]$units, character(1))
    ncdf4::nc_close(nc)

    # time range in calendar years, for "<plot_from>"/"<plot_to>"
    year_from <- year_to <- NA_integer_
    if (length(time_dim_ind) == 1) {
        tv <- maybe_time_axis(vardims[time_dim_ind], dimvals[[time_dim_ind]], dimunits[time_dim_ind])
        if (inherits(tv, "POSIXct") && length(tv) > 0) {
            year_from <- as.integer(format(tv[1], "%Y"))
            year_to <- as.integer(format(tv[length(tv)], "%Y"))
        }
    }

    # apply `index` and drop size-1 dims in 1 `[` call
    orig_dim <- dim(arr)
    index <- job_get(d, "index", list())
    for (nm in names(index)) {
        if (!(nm %in% vardims)) stop("plot ", ploti, ", data ", datai, ": `index` names \"", nm, "\", not among this data's dims: ",
                                      paste(vardims, collapse=", "))
        ind <- index[[nm]]
        di <- which(vardims == nm)
        if (ind < 1 || ind > orig_dim[di]) stop("plot ", ploti, ", data ", datai, ": `index[[\"", nm, "\"]]` = ", ind, " out of range 1..", orig_dim[di])
    }
    idx_args <- rep(list(quote(expr=)), length(vardims))
    for (nm in names(index)) idx_args[[which(vardims == nm)]] <- index[[nm]]
    arr <- do.call(`[`, c(list(arr), idx_args, list(drop=T)))
    survives <- !(vardims %in% names(index)) & (orig_dim > 1)
    vardims <- vardims[survives]

    arr <- arr*job_get(d, "fac", 1)
    label <- job_get(d, "label", varname)
    message("--> data ", datai, ": \"", label, "\" (\"", varname, "\" from \"", fin, "\") --> ", length(vardims), " remaining dim(s): ",
            if (length(vardims) == 0) "(none, scalar)" else paste(vardims, collapse=", "))
    dimvals_out <- dimvals[vardims]
    # `timep`: the time dim's values as POSIXct, alongside its raw values under its own name (`dims`/`dimunits`
    # stay as the actual netcdf dims, so this does not affect anything that counts/uses those, e.g. `length(x$dims)`)
    if (!is.na(time_dim_name) && time_dim_name %in% vardims && inherits(tv, "POSIXct")) dimvals_out$timep <- tv
    list(data=arr, dims=vardims, dimvals=dimvals_out, dimunits=dimunits[vardims], varname=varname, units=units, label=label,
         year_from=year_from, year_to=year_to)
} # read_data

# "mmolC/m2/d", "kg m-2 s-1", "micro-mol kg-1", ... --> data.frame(base, exp); NULL if dimensionless
unit_tokens <- function(u) {
    u <- trimws(u)
    if (!nzchar(u) || u == "1") return(NULL)
    aliases <- c("micro-mol"="umol", "micromol"="umol", "milligram"="mg", "milligrams"="mg", "degrees_celsius"="degC", "degree_celsius"="degC",
                 "degree_C"="degC", "degrees_C"="degC", "celsius"="degC", "Celsius"="degC", "meter"="m", "meters"="m", "metre"="m", "metres"="m")
    parts <- strsplit(u, "/", fixed=T)[[1]]
    out <- data.frame(base=character(), exp=integer())
    for (pi in seq_along(parts)) {
        for (tok in strsplit(trimws(parts[pi]), "[[:space:]*]+")[[1]]) {
            if (tok %in% names(aliases)) tok <- aliases[[tok]]
            m <- regmatches(tok, regexec("^([[:alpha:]]+)\\^?(-?[0-9]+)$", tok))[[1]]
            is_exp <- length(m) == 3 && !(m[2] %in% c("CO", "O", "N", "H", "NO", "PO")) # CO2 is no exponent
            base <- if (is_exp) m[2] else tok
            exp <- if (is_exp) as.integer(m[3]) else 1L
            out[nrow(out) + 1,] <- list(base, if (pi > 1) -exp else exp)
        }
    }
    out
} # unit_tokens

# plotmath string of units
unit_math <- function(u) {
    tok <- unit_tokens(u)
    if (is.null(tok)) return(NULL)
    terms <- mapply(function(b, e) {
        if (grepl("^(CO|O|N|H|NO|PO)[0-9]+$", b)) return(sub("^([[:alpha:]]+)([0-9]+)$", "\\1[\\2]", b))
        b <- if (b == "degC") "\u00b0C" else if (b %in% c("umol", "uatm", "um", "ug")) paste0("\u00b5", substring(b, 2)) else b
        q <- paste0("\"", gsub("\"", "\\\\\"", b), "\"")
        if (e == 1) q else paste0(q, "^{", e, "}")
    }, tok$base, tok$exp, USE.NAMES=F)
    paste(terms, collapse="~")
} # unit_math

# "flux [PgC/yr] (>0: into ocean)" --> expression with sub-/superscripts in the units; as is if not possible
fmt_label <- function(x) {
    if (!is.character(x) || length(x) != 1) return(x)
    m <- regmatches(x, regexec("^(.*)\\[([^]]*)\\](.*)$", x))[[1]]
    if (length(m) != 4) return(x)
    tryCatch({
        q <- function(s) paste0("\"", gsub("\"", "\\\\\"", gsub("\\", "\\\\", s, fixed=T)), "\"")
        um <- unit_math(m[3])
        if (is.null(um)) return(x)
        parse(text=paste0("paste(", q(paste0(m[2], "[")), ", ", um, ", ", q(paste0("]", m[4])), ")"))
    }, error=function(e) x)
} # fmt_label

# same units after normalizing the spelling
same_units <- function(u1, u2) {
    t1 <- unit_tokens(u1); t2 <- unit_tokens(u2)
    if (is.null(t1) || is.null(t2)) return(is.null(t1) && is.null(t2))
    identical(sort(paste(t1$base, t1$exp)), sort(paste(t2$base, t2$exp)))
} # same_units

axis_label <- function(dimname, dimunits) {
    if (dimname %in% known_lat_dimnames) "Latitude [°]"
    else if (dimname %in% known_lon_dimnames) "Longitude [°]"
    else if (dimname %in% known_depth_dimnames) paste0("Depth [", if (nzchar(dimunits)) dimunits else "m", "]")
    else if (nzchar(dimunits)) paste0(dimname, " [", dimunits, "]")
    else dimname
}
data_label <- function(d) {
    units <- sub("^\\[(.*)\\]$", "\\1", d$units) # several FESOM/REcoM vars store units already bracketed, e.g. "[mmol/m3]"
    if (nzchar(units)) paste0(d$label, " [", units, "]") else d$label
}

# a depth/level axis is usually in meters and can span thousands (e.g. 0-6000 m); shown as-is, the tick
# labels get long and crowd into each other in a dense n x m grid -- switch to km whenever many of the
# axis's own values are that large. `values` can be any nesting of numeric vectors (unlist()ed here).
# an absolute count (not a majority fraction): depth axes are typically much denser near the surface
# than at depth (e.g. FESOM's 47 levels: 2.5, 7.5, 15, ..., 6125 m), so only ~track-half the *samples*
# may exceed 1000 m even when the axis clearly spans deep enough to want km -- a fraction threshold
# would systematically miss exactly that common case
want_depth_km <- function(values) {
    v <- abs(unlist(values))
    v <- v[is.finite(v)]
    sum(v > 1000) >= 5
}

# time dim with "<unit> since <origin>" (s/min/h/d), cdo's "day as %Y%m%d" or "month as %Y%m.%f" units
# --> POSIXct; else unchanged
maybe_time_axis <- function(dimname, vals, units) {
    if (is.na(match(dimname, known_time_dimnames)) || !nzchar(units)) return(vals)
    if (grepl("^\\s*day as %Y%m%d", units)) {
        return(as.POSIXct(strptime(sprintf("%08d", as.integer(floor(vals))), "%Y%m%d", tz="UTC")) + (vals %% 1)*86400)
    }
    if (grepl("^\\s*month as %Y%m", units)) { # value = year*100 + month (+ a %f fraction-of-month, ignored)
        yyyymm <- as.integer(floor(vals))
        return(as.POSIXct(strptime(sprintf("%06d01", yyyymm), "%Y%m%d", tz="UTC")))
    }
    m <- regmatches(units, regexec("^\\s*([[:alpha:]]+)\\s+since\\s+(.+?)\\s*$", units))[[1]]
    if (length(m) != 3) return(vals)
    unit <- tolower(m[2])
    mult <- c(second=1, seconds=1, sec=1, secs=1, s=1, minute=60, minutes=60, min=60, mins=60,
              hour=3600, hours=3600, hr=3600, hrs=3600, h=3600, day=86400, days=86400, d=86400)[unit]
    is_month <- unit %in% c("month", "months", "mon", "mons") # not a fixed duration -- handled via POSIXlt below
    if (is.na(mult) && !is_month) return(vals)
    origin_str <- sub("T", " ", trimws(m[3]), fixed=T)
    if (grepl("^[0-9]+$", origin_str)) origin_str <- paste0(origin_str, "-01-01 00:00:00")
    else if (grepl("^[0-9]+-[0-9]{1,2}$", origin_str)) origin_str <- paste0(origin_str, "-01 00:00:00")
    else if (grepl("^[0-9]+-[0-9]{1,2}-[0-9]{1,2}$", origin_str)) origin_str <- paste0(origin_str, " 00:00:00")
    else if (grepl("^[0-9]+-[0-9]{1,2}-[0-9]{1,2} [0-9]{1,2}:[0-9]{1,2}$", origin_str)) origin_str <- paste0(origin_str, ":00")
    origin <- as.POSIXct(strptime(origin_str, format="%Y-%m-%d %H:%M:%OS", tz="UTC"))
    if (is.na(origin)) return(vals)
    if (is_month) {
        lt <- as.POSIXlt(rep(origin, length(vals)), tz="UTC")
        lt$mon <- lt$mon + vals
        return(as.POSIXct(lt))
    }
    origin + vals*mult
} # maybe_time_axis

# `year_from`/`year_to` (may be NULL): data time range, fallback for "<plot_from>"/"<plot_to>"
resolve_fout <- function(job, ploti, year_from=NULL, year_to=NULL) {
    fout <- job_get(job, "fout")
    if (is.null(fout)) stop("plot ", ploti, " has no `fout`")
    if (!is.character(fout) || length(fout) == 0) stop("plot ", ploti, ": `fout` must be a non-empty character vector")
    plot_from <- job_get(job, "plot_from", year_from)
    plot_to <- job_get(job, "plot_to", year_to)
    if (grepl("<plot_from>", fout, fixed=T)) {
        if (is.null(plot_from)) {
            stop("plot ", ploti, ": `fout` contains \"<plot_from>\" but this plot has no `plot_from` set, and its data ",
                 "has no usable time dim to derive one from")
        }
        fout <- gsub("<plot_from>", plot_from, fout, fixed=T)
    }
    if (grepl("<plot_to>", fout, fixed=T)) {
        if (is.null(plot_to)) {
            stop("plot ", ploti, ": `fout` contains \"<plot_to>\" but this plot has no `plot_to` set, and its data ",
                 "has no usable time dim to derive one from")
        }
        fout <- gsub("<plot_to>", plot_to, fout, fixed=T)
    }
    abs <- grepl("^/", fout)
    pathout <- job_get(job, "pathout", dirname(fout))
    ifelse(abs, fout, paste0(pathout, "/", basename(fout)))
} # resolve_fout

# check `fouts` extensions, create dirs, drop existing ones unless `force`
check_fouts <- function(fouts, ploti) {
    exts <- tolower(tools::file_ext(fouts))
    if (!all(exts %in% c("png", "pdf"))) stop("plot ", ploti, ": every `fout` must end in \".png\" or \".pdf\"; got ", paste0("\"", fouts, "\"", collapse=", "))
    for (pathout in unique(dirname(fouts))) {
        if (!dir.exists(pathout)) {
            message("`pathout` = \"", pathout, "\" does not exist --> create")
            if (!dry) if (!dir.create(pathout, recursive=T) && !dir.exists(pathout)) stop("plot ", ploti, ": failed to create `pathout` = \"", pathout, "\"")
        }
    }
    if (!force) {
        exist <- file.exists(fouts)
        if (any(exist)) message("--> already exist and `force` = F --> skip: ", paste0("\"", fouts[exist], "\"", collapse=", "))
        fouts <- fouts[!exist]
    }
    fouts
} # check_fouts

# fall back if `family` is not installed
fc_families <- tryCatch(unique(trimws(unlist(strsplit(system("fc-list : family", intern=T, ignore.stderr=T), ",")))),
                        error=function(e) NULL, warning=function(w) NULL)
if (is.null(fc_families) || family %in% fc_families) {
    family_png <- family_pdf <- family
} else {
    family_png <- "Droid Sans"
    family_pdf <- "sans"
    message("font `family` = \"", family, "\" not installed --> fall back to png \"", family_png, "\", pdf \"", family_pdf, "\"")
}

##################################################################################

if (length(plots) > 0) message("\nmake ", length(plots), " plot", if (length(plots) != 1) "s", " ...") # length(plots)==0: nothing to report -- e.g. a namelist sourcing this file early, just to load its function definitions before `plots` itself is built (see namelist.plot_fesom_recom_eval.r)
for (ploti in seq_along(plots)) {

    job <- plots[[ploti]]
    message("\n************************************************************")
    message("plot ", ploti, "/", length(plots), " ...")

    # grid of line panels (`z` omitted in image.plot.nxm -- e.g. the *fldmean family's reccap2/g19/global
    # area grid, 1 line-plot panel per area instead of 1 shared panel with every area overlaid): `grid_datas`
    # replaces `datas`, 1 entry per panel (itself a list of per-line dataset-spec entries, same shape as an
    # ordinary `datas` entry -- NULL for an empty panel slot), laid out via `n`/`m` same as the map grids'
    # own `n`/`m`. Entirely separate from the rest of this loop (below) -- `next` at the end skips it
    job_grid_datas <- job_get(job, "grid_datas")
    if (!is.null(job_grid_datas)) {
        if (is.null(job_get(job, "fout"))) stop("plot ", ploti, " has no `fout`")
        fouts_all <- resolve_fout(job, ploti)
        message("--> fout = ", paste0("\"", fouts_all, "\"", collapse=", "))
        fouts <- check_fouts(fouts_all, ploti)
        if (length(fouts) == 0) next
        if (dry) {
            message("--> `dry` = T --> skip actually plotting")
            next
        }
        job_plot_from <- job_get(job, "plot_from", plot_from)
        job_plot_to <- job_get(job, "plot_to", plot_to)

        nplots_grid <- length(job_grid_datas)
        x_grid <- vector("list", nplots_grid); y_grid <- vector("list", nplots_grid)
        col_grid <- vector("list", nplots_grid); lty_grid <- vector("list", nplots_grid)
        lwd_grid <- vector("list", nplots_grid); lab_grid <- vector("list", nplots_grid)
        ylab_grid <- NULL; is_depth_grid <- NULL # both set once, from the 1st line actually read (every
            # line in a `grid_datas` job is the same variable/mode, so this is the same for all of them)
        for (pi in seq_len(nplots_grid)) {
            panel_job_datas <- job_grid_datas[[pi]]
            if (is.null(panel_job_datas) || length(panel_job_datas) == 0) next # empty panel slot

            panel_datas <- lapply(seq_along(panel_job_datas),
                                   function(li) read_data(panel_job_datas[[li]], ploti, paste0(pi, ".", li), job_plot_from, job_plot_to))
            xi <- vector("list", length(panel_datas)); yi <- xi
            for (li in seq_along(panel_datas)) {
                dm <- panel_datas[[li]]
                if (length(dm$dims) != 1) {
                    stop("plot ", ploti, " (grid_datas panel ", pi, ", line ", li, "): expected exactly 1 remaining dim, got ",
                         length(dm$dims), " (", paste(dm$dims, collapse=", "), ")")
                }
                # depth profile (e.g. post.r's "timmean_fldmean" on a 3D var): value on x, depth on y;
                # else (e.g. "ymonmean_fldmean"/"yseasmean_fldmean" of a 2D var): dim (month/season) on x,
                # value on y -- detected from the data's own dim name, not a job-level flag, since it's
                # already unambiguous and avoids the caller having to know/declare it per mode_name
                is_depth <- !is.na(match(dm$dims[1], known_depth_dimnames))
                if (is.null(is_depth_grid)) is_depth_grid <- is_depth
                dv <- if (!is.null(dm$dimvals$timep)) dm$dimvals$timep else maybe_time_axis(dm$dims[1], dm$dimvals[[1]], dm$dimunits[1])
                if (is_depth) {
                    xi[[li]] <- as.vector(dm$data); yi[[li]] <- dv
                } else {
                    if (inherits(dv, "POSIXct") && length(dv) %in% c(4, 12)) { # ymon/yseas climatology: sort by
                        # month/season, not absolute year (cdo's ymonmean/yseasmean timestamps can land on
                        # different, non-chronological years per step, and obs/model differ anyway)
                        key <- if (length(dv) == 12) as.POSIXlt(dv, tz="UTC")$mon + 1 else as.POSIXlt(dv, tz="UTC")$mon %/% 3 + 1
                        if (anyDuplicated(key)) stop("plot ", ploti, " (grid_datas panel ", pi, ", line ", li, "): ", length(dv),
                                                      " time steps but not that many different months/seasons: ", paste(key, collapse=", "))
                        ord <- order(key)
                        dv <- sort(key); dm$data <- as.vector(dm$data)[ord]
                    }
                    xi[[li]] <- dv; yi[[li]] <- as.vector(dm$data)
                }
                if (is.null(ylab_grid)) ylab_grid <- fmt_label(job_get(job, "ylab", data_label(dm)))
            } # for li
            x_grid[[pi]] <- xi; y_grid[[pi]] <- yi
            col_grid[[pi]] <- sapply(seq_along(panel_job_datas), function(li) job_get(panel_job_datas[[li]], "col", default_cols[(li - 1) %% length(default_cols) + 1]))
            lty_grid[[pi]] <- sapply(panel_job_datas, function(dj) job_get(dj, "lty", 1))
            lwd_grid[[pi]] <- sapply(panel_job_datas, function(dj) job_get(dj, "lwd", 1))
            lab_grid[[pi]] <- sapply(panel_datas, "[[", "label") # dataset name only, no units (unlike data_label()) -- this legend already repeats per panel 11x, units add clutter without adding information (every line in 1 plot shares the same variable/units anyway)
        } # for pi
        names(x_grid) <- job_get(job, "panel_labels")

        depth_label_grid <- "Depth [m]"
        if (isTRUE(is_depth_grid) && want_depth_km(y_grid)) {
            y_grid <- lapply(y_grid, function(yi) lapply(yi, function(v) v/1000))
            depth_label_grid <- "Depth [km]"
        }

        job_n <- job_get(job, "n"); job_m <- job_get(job, "m")
        job_contour_width <- job_get(job, "width", contour_width); job_contour_height <- job_get(job, "height", contour_height)
        # `ylim` (reversed, shallow at top) for a depth profile -- image.plot.nxm's line mode takes it via
        # its own `...`, same convention as its z-mode's existing `is_depth_y` handling further up this file
        ylim_grid <- if (isTRUE(is_depth_grid)) rev(range(unlist(y_grid), finite=T)) else NULL
        for (fout in fouts) {
            message("--> plot \"", fout, "\" ...")
            # `plot_type`/`plotname` (not "active" + a device plot.r opens itself): image.plot.nxm() now opens
            # its own, correctly n x m-scaled device directly for line_mode too (same single-source-of-truth
            # sizing z-mode's own grid jobs already use just above) -- a fixed-size device opened here,
            # independent of `n`/`m`, is what previously squeezed every panel of a >1-panel grid into a
            # sliver sized for just 1
            ext <- tolower(tools::file_ext(fout))
            args <- list(x=x_grid, y=y_grid, n=job_n, m=job_m,
                         xlab=if (isTRUE(is_depth_grid)) ylab_grid else "year",
                         ylab=if (isTRUE(is_depth_grid)) depth_label_grid else ylab_grid,
                         line_col=col_grid, line_lty=lty_grid, line_lwd=lwd_grid, line_labels=lab_grid,
                         plot_type=ext, plotname=fout, res=res, family=if (ext == "pdf") family_pdf else family_png,
                         contour_width=job_contour_width, contour_height=job_contour_height, mgp=mgp, tcl=tcl)
            if (!is.null(ylim_grid)) args$ylim <- ylim_grid
            do.call(image.plot.nxm, args) # opens *and* closes (incl. crop/embed) its own device itself now -- no separate `my_dev.off()` here
        } # for fout
        next
    } # if grid_datas job

    job_datas <- job_get(job, "datas")
    if (is.null(job_datas) || length(job_datas) == 0) stop("plot ", ploti, " has no `datas`")
    fout_raw <- job_get(job, "fout")
    if (is.null(fout_raw)) stop("plot ", ploti, " has no `fout`")
    # fout with "<plot_from>"/"<plot_to>" and no plot_from/plot_to: resolved after reading the data
    needs_defer <- any(grepl("<plot_from>", fout_raw, fixed=T)) || any(grepl("<plot_to>", fout_raw, fixed=T))

    # an `anomaly`=T job's own "_anom" companion is checked/rendered independently, inside the `for (fout
    # in fouts)` loop below -- if every *main* fout already exists, `fouts` would otherwise come back empty
    # and the whole job (incl. that loop) gets skipped via `next` before ever reaching the anomaly check,
    # permanently blocking a missing/outdated anomaly companion from ever being (re)created under `force` =
    # F. `anom_fout_missing()` says whether that companion still needs (re)rendering for a given `fouts`
    anom_fout_missing <- function(fouts) isTRUE(job_get(job, "anomaly", F)) &&
                                          (force || !all(file.exists(sub("(\\.[^./]+)$", "_anom\\1", fouts))))

    if (!needs_defer) {
        fouts_all <- resolve_fout(job, ploti)
        message("--> fout = ", paste0("\"", fouts_all, "\"", collapse=", "))
        fouts <- check_fouts(fouts_all, ploti)
        if (length(fouts) == 0) {
            if (!anom_fout_missing(fouts_all)) next
            fouts <- fouts_all # every main fout already exists, but still run the loop once so the anomaly companion gets checked/rendered
        }
    }

    job_plot_from <- job_get(job, "plot_from", plot_from)
    job_plot_to <- job_get(job, "plot_to", plot_to)
    datas <- vector("list", length(job_datas))
    for (datai in seq_along(job_datas)) datas[[datai]] <- read_data(job_datas[[datai]], ploti, datai, job_plot_from, job_plot_to)
    ndata <- length(datas)

    if (needs_defer) {
        year_froms <- sapply(datas, "[[", "year_from")
        year_tos <- sapply(datas, "[[", "year_to")
        year_from <- if (all(is.na(year_froms))) NULL else min(year_froms, na.rm=T)
        year_to <- if (all(is.na(year_tos))) NULL else max(year_tos, na.rm=T)
        fouts_all <- resolve_fout(job, ploti, year_from, year_to)
        message("--> fout = ", paste0("\"", fouts_all, "\"", collapse=", "))
        fouts <- check_fouts(fouts_all, ploti)
        if (length(fouts) == 0) {
            if (!anom_fout_missing(fouts_all)) next
            fouts <- fouts_all
        }
    }
    ndims <- sapply(datas, function(x) length(x$dims))
    mode <- job_get(job, "mode", "auto")

    if (mode == "pairwise") {
        if (ndata != 2 || !all(ndims == 1)) {
            stop("plot ", ploti, ": `mode` = \"pairwise\" needs exactly 2 `datas`, each reduced to exactly 1 remaining dim; got ",
                 ndata, " datasets with ", paste(ndims, collapse=", "), " dim(s)")
        }
    } else if (mode == "fldmean") { # a vertical profile, as from post.r's `mode` = "fldmean" -- value on x, depth on inverted y
        if (!all(ndims == 1)) {
            stop("plot ", ploti, ": `mode` = \"fldmean\" needs every `data` reduced to exactly 1 remaining dim; got ",
                 paste(ndims, collapse=", "), " dim(s)")
        }
        if (any(is.na(match(sapply(datas, function(x) x$dims[1]), known_depth_dimnames)))) {
            stop("plot ", ploti, ": `mode` = \"fldmean\" needs every `data`'s remaining dim to be a recognized depth dim (",
                 paste(known_depth_dimnames, collapse=", "), "); got ", paste(sapply(datas, function(x) x$dims[1]), collapse=", "))
        }
    } else if (mode != "auto") {
        stop("plot ", ploti, ": unknown `mode` = \"", mode, "\" (\"auto\", \"pairwise\" or \"fldmean\")")
    }

    if (dry) {
        message("--> `dry` = T --> skip actually plotting")
        next
    }

    for (fout in fouts) {
        message("--> plot \"", fout, "\" ...")

        ext <- tolower(tools::file_ext(fout))
        open_dev <- function(width, height, path=fout) {
            if (ext == "png") {
                grDevices::png(path, width=width, height=height, res=res, family=family_png)
            } else if (ext == "pdf") {
                grDevices::cairo_pdf(path, width=width/res, height=height/res, family=family_pdf)
            }
            par(mgp=mgp, tcl=tcl)
        }
        # axis titles just outside the tick labels
        xtitle <- function(xlab, extra=0) title(xlab=xlab, line=mgp[2] + strheight("0", units="inches")/par("csi") + 0.25 + extra)
        # ticks within the drawn range (also if the data range is 0)
        usr_at <- function(side, n=10, time=F) {
            r <- par("usr")[if (side == 1) 1:2 else 3:4]
            at <- if (time) pretty(as.POSIXct(r, origin="1970-1-1", tz="UTC"), n=n) else pretty(r, n=n)
            at[at >= r[1] & at <= r[2]]
        }
        ylabs_width <- function(at) max(strwidth(format(at, trim=T), units="inches"))/par("csi") # lines
        yaxis <- function(at, ylab) {
            axis(2, at=at, labels=format(at, trim=T), las=2)
            title(ylab=ylab, line=mgp[2] + ylabs_width(at) + 0.5)
        }
        # left margin wide enough for the y tick labels and title; call before plot()
        set_ymar <- function(yr) {
            if (diff(yr) == 0) yr <- if (yr[1] == 0) c(-1, 1) else yr + c(-0.4, 0.4)*abs(yr[1]) # as R does
            r <- yr + c(-0.04, 0.04)*diff(yr) # yaxs="r"
            at <- pretty(r, n=10)
            at <- at[at >= r[1] & at <= r[2]]
            par(mar=c(par("mar")[1], mgp[2] + ylabs_width(at) + 0.5 + 1.3, par("mar")[3:4]))
        }

        if (mode == "pairwise" || mode == "fldmean" || (mode == "auto" && all(ndims == 1))) {

            # lengths may differ, the dim must be the same -- except for `mode` = "fldmean", where the
            # dim-validation above already confirms every dataset's remaining dim is depth-like (via
            # `known_depth_dimnames`); the exact dim *name* legitimately differs across datasets there
            # (e.g. "DEPTH" vs "nz"), that is the entire point of recognizing multiple aliases
            if (mode == "auto" && ndata > 1) {
                shared_dim <- datas[[1]]$dims[1]
                # the same kind of dim may have another name per data source, e.g. lat/latitude, depth/Depth
                same_kind <- function(d1, d2) d1 == d2 || (d1 %in% known_depth_dimnames && d2 %in% known_depth_dimnames) ||
                                              (d1 %in% known_lat_dimnames && d2 %in% known_lat_dimnames)
                for (datai in 2:ndata) {
                    if (!same_kind(datas[[datai]]$dims[1], shared_dim)) {
                        stop("plot ", ploti, ": data 1 and data ", datai, " don't share the same remaining dim (\"",
                             shared_dim, "\" vs \"", datas[[datai]]$dims[1], "\") -- cannot overlay on 1 line plot")
                    }
                }
            }

            message("--> line plot (", if (mode == "pairwise") "pairwise data1 vs data2" else if (mode == "fldmean")
                    paste0(ndata, " profile(s) vs \"", datas[[1]]$dims[1], "\"") else paste0(ndata, " datasets vs \"", datas[[1]]$dims[1], "\""), ") ...")
            open_dev(line_width, line_height)
            if (mode == "pairwise") {
                x <- as.vector(datas[[1]]$data); y <- as.vector(datas[[2]]$data)
                set_ymar(range(y, finite=T))
                graphics::plot(x, y, type="n", xlab="", ylab="", xaxt="n", yaxt="n")
                axis(1, at=usr_at(1))
                xtitle(fmt_label(data_label(datas[[1]])))
                yaxis(usr_at(2), fmt_label(data_label(datas[[2]])))
                abline(h=0, v=0, col="gray", lwd=0.5)
                lines(x, y, col=job_get(job_datas[[1]], "col", default_cols[1]), lwd=job_get(job_datas[[1]], "lwd", 1))
                message("\nrun `my_dev.off(", fout, ") ...")
                my_dev.off(fout)
            } else if (mode == "fldmean") {
                # depth (inverted: shallow at top) on y, value on x -- the conventional oceanographic
                # vertical-profile orientation, unlike the regular dim-on-x line plot
                depth_list <- lapply(datas, function(dm) dm$dimvals[[1]])
                xr <- range(sapply(datas, function(x) range(x$data, finite=T, na.rm=T)))
                depth_range <- range(unlist(depth_list), finite=T)
                set_ymar(depth_range)
                graphics::plot(0, type="n", xlim=xr, ylim=rev(depth_range), xlab="", ylab="", xaxt="n", yaxt="n")
                axis(1, at=usr_at(1)); xtitle(fmt_label(job_get(job, "ylab", data_label(datas[[1]]))), extra=0.5)
                yaxis(pretty(par("usr")[4:3], n=10), fmt_label(axis_label(datas[[1]]$dims[1], datas[[1]]$dimunits[1])))
                abline(v=0, col="gray", lwd=0.5)
                for (datai in seq_len(ndata)) {
                    dj <- job_datas[[datai]]
                    lines(as.vector(datas[[datai]]$data), depth_list[[datai]], col=job_get(dj, "col", default_cols[(datai - 1) %% length(default_cols) + 1]),
                          lty=job_get(dj, "lty", 1), lwd=job_get(dj, "lwd", 1))
                }
                if (ndata > 1) {
                    pos <- job_get(job, "legend_pos", "my_maxempty")
                    if (identical(pos, "my_maxempty")) {
                        pos <- tryCatch(my_maxempty(lapply(datas, function(dm) as.vector(dm$data)), depth_list),
                                        error=function(e) {
                                            message("`my_maxempty()` failed (", conditionMessage(e), ") --> legend at \"bottomright\"")
                                            "bottomright" # profiles are mostly in the upper part
                                        })
                    }
                    if (is.numeric(pos)) pos <- list(x=pos[1], y=pos[2])
                    lg_args <- list(legend=sapply(datas, "[[", "label"),
                             col=sapply(seq_len(ndata), function(i) job_get(job_datas[[i]], "col", default_cols[(i - 1) %% length(default_cols) + 1])),
                             lty=sapply(job_datas, function(dj) job_get(dj, "lty", 1)), lwd=sapply(job_datas, function(dj) job_get(dj, "lwd", 1)), bty="n")
                    if (is.list(pos)) { # keep the whole legend inside the plot -- `my_maxempty()` can return
                                        # a position whose legend box extends past the axes (e.g. clipped off
                                        # the saved png entirely) if the "emptiest" point found is too close
                                        # to an edge
                        usr <- par("usr")
                        r <- do.call(legend, c(list(x=pos$x, y=pos$y, plot=F), lg_args))$rect
                        pos$x <- max(usr[1], min(pos$x, usr[2] - r$w))
                        pos$y <- min(usr[4], max(pos$y, usr[3] + r$h))
                    }
                    do.call(legend, c(list(x=pos), lg_args))
                }
                message("\nrun `my_dev.off(", fout, ") ...")
                my_dev.off(fout)
            } else {
                is_month_x <- F
                xvals_list <- vector("list", ndata)
                for (datai in seq_len(ndata)) {
                    dm <- datas[[datai]]
                    xv <- maybe_time_axis(dm$dims[1], dm$dimvals[[1]], dm$dimunits[1])
                    # a 12-step POSIXct axis is a monthly climatology (e.g. post.r's "_ymon" modes, incl.
                    # fldmean_ymon's 1D case here): its dates have nothing to do with the plotted years --
                    # cdo's `ymonmean` assigns each month's own mean timestamp, which can land in different,
                    # non-chronological years per month, and obs/model are in different years anyway --> 1,
                    # ..., 12, sorted, for every dataset, same fix as the 2D (zonmean_ymon-style) path above
                    if (inherits(xv, "POSIXct") && length(xv) == 12) {
                        mons <- as.POSIXlt(xv, tz="UTC")$mon + 1
                        if (anyDuplicated(mons)) stop("plot ", ploti, ", data ", datai, ": 12 time steps but not 12 different months: ", paste(mons, collapse=", "))
                        ord <- order(mons)
                        dm$data <- as.vector(dm$data)[ord]
                        datas[[datai]] <- dm
                        xv <- sort(mons)
                        is_month_x <- T
                    }
                    xvals_list[[datai]] <- xv
                }
                is_time <- inherits(xvals_list[[1]], "POSIXct")

                # draw 1 version of the plot (raw or running mean)
                draw_ts <- function(datas_draw) {
                    yr <- range(sapply(datas_draw, function(x) range(x$data, finite=T, na.rm=T)))
                    xr <- range(if (is_time) do.call(c, xvals_list) else unlist(xvals_list), finite=T)
                    set_ymar(yr)
                    graphics::plot(0, type="n", xlim=xr, ylim=yr,
                         xlab="", ylab="", xaxt="n", yaxt="n")
                    if (is_time) {
                        axis.POSIXct(1, at=usr_at(1, time=T), format="%Y")
                        xtitle("year")
                    } else if (is_month_x) {
                        axis(1, at=1:12, labels=month.abb)
                        xtitle("Month")
                    } else {
                        axis(1, at=usr_at(1))
                        xtitle(fmt_label(axis_label(datas_draw[[1]]$dims[1], datas_draw[[1]]$dimunits[1])))
                    }
                    yaxis(usr_at(2), fmt_label(job_get(job, "ylab", data_label(datas_draw[[1]]))))
                    abline(h=0, col="gray", lwd=0.5)
                    for (datai in seq_len(ndata)) {
                        dj <- job_datas[[datai]]
                        col <- job_get(dj, "col", default_cols[(datai - 1) %% length(default_cols) + 1])
                        lty <- job_get(dj, "lty", 1)
                        lwd <- job_get(dj, "lwd", 1)
                        lines(xvals_list[[datai]], as.vector(datas_draw[[datai]]$data), col=col, lty=lty, lwd=lwd)
                    }
                    if (ndata > 1) {
                        pos <- job_get(job, "legend_pos", "my_maxempty")
                        if (identical(pos, "my_maxempty")) {
                            pos <- tryCatch(my_maxempty(lapply(xvals_list, as.numeric), lapply(datas_draw, function(dm) as.vector(dm$data))),
                                            error=function(e) {
                                                message("`my_maxempty()` failed (", conditionMessage(e), ") --> legend at \"topleft\"")
                                                "topleft"
                                            })
                        }
                        if (is.numeric(pos)) pos <- list(x=pos[1], y=pos[2])
                        lg_args <- list(legend=sapply(datas_draw, "[[", "label"),
                                        col=sapply(seq_len(ndata), function(i) job_get(job_datas[[i]], "col", default_cols[(i - 1) %% length(default_cols) + 1])),
                                        lty=sapply(job_datas, function(dj) job_get(dj, "lty", 1)),
                                        lwd=sapply(job_datas, function(dj) job_get(dj, "lwd", 1)), bty="n",
                                        ncol=job_get(job, "legend_ncol", if (ndata > 5) 2 else 1),
                                        cex=job_get(job, "legend_cex", if (ndata > 5) 0.8 else 1),
                                        x.intersp=job_get(job, "legend_x_intersp", 0.5))
                        if (is.list(pos)) { # keep the whole legend inside the plot
                            usr <- par("usr")
                            r <- do.call(legend, c(list(x=pos$x, y=pos$y, plot=F), lg_args))$rect
                            pos$x <- max(usr[1], min(pos$x, usr[2] - r$w))
                            pos$y <- min(usr[4], max(pos$y, usr[3] + r$h))
                        }
                        do.call(legend, c(list(x=pos), lg_args))
                    }
                } # draw_ts

                draw_ts(datas)
                message("\nrun `my_dev.off(", fout, ") ...")
                my_dev.off(fout)

                # `plot_ma`: running-mean version; only for a time axis
                job_plot_ma <- job_get(job, "plot_ma", plot_ma)
                if (job_plot_ma && is_time) {
                    job_ma_opts <- job_get(job, "ma_opts", list()) # plot-level default, cascades to any dataset without its own `ma`
                    job_ma_nyrs <- job_get(job_ma_opts, "nyrs", ma_nyrs) # window in `fout_ma`'s name
                    fout_ma <- sub("(\\.[^./]+)$", paste0("_ma", job_ma_nyrs, "\\1"), fout)
                    if (fout_ma == fout) stop("plot ", ploti, ": could not derive a \"_ma\" `fout` from \"", fout, "\"")
                    if (file.exists(fout_ma) && !force) {
                        message("--> `plot_ma` = T but \"", fout_ma, "\" already exists and `force` = F --> skip")
                    } else {
                        message("--> `plot_ma` = T: also plot a running-mean version --> \"", fout_ma, "\" ...")
                        datas_ma <- lapply(seq_len(ndata), function(datai) {
                            dm <- datas[[datai]]
                            ma_cfg <- job_get(job_datas[[datai]], "ma", list())
                            ma_opts <- list(nyrs=job_get(ma_cfg, "nyrs", job_ma_nyrs),
                                       method="data.table::frollmean", # handles NA
                                       align=job_get(ma_cfg, "align", job_get(job_ma_opts, "align", "center")))
                            yvals <- as.vector(dm$data)
                            dt_secs <- stats::median(diff(as.numeric(xvals_list[[datai]])))
                            n <- if (is.na(dt_secs) || dt_secs <= 0) NA_integer_ else as.integer(max(1, round(ma_opts$nyrs*365.2425*86400/dt_secs)))
                            if (is.na(n) || n < 2) {
                                message("--> data ", datai, ": could not derive a running-mean window (dt = ", dt_secs, " s) --> leave unsmoothed")
                            } else if (ma_opts$align == "right") {
                                # expanding window at the start
                                dm$data <- data.table::frollmean(yvals, n=pmin(seq_along(yvals), n), align="right", na.rm=T, adaptive=T)
                            } else {
                                dm$data <- data.table::frollmean(yvals, n=n, align=ma_opts$align, na.rm=T)
                            }
                            dm
                        })
                        open_dev(line_width, line_height, path=fout_ma)
                        draw_ts(datas_ma)
                        message("\nrun `my_dev.off(", fout_ma, ") ...")
                        my_dev.off(fout_ma)
                        if (!file.exists(fout_ma)) stop("plot ", ploti, ": `fout_ma` = \"", fout_ma, "\" was not created")
                        message("--> done: \"", fout_ma, "\"")
                    }
                }
            }

        } else if (all(ndims == 2)) {

            # time (if any), else depth, on the x axis -- wait, on the y axis: depth is more naturally the
            # y axis (inverted: shallow at top), as for a zonal-mean section (lat on x, depth on y)
            x <- vector("list", ndata); y <- vector("list", ndata); z <- vector("list", ndata)
            dims_ordered <- vector("list", ndata)
            is_depth_y <- is_month_x <- is_month_y <- is_season_x <- F
            for (datai in seq_len(ndata)) {
                dm <- datas[[datai]]
                time_ind <- which(!is.na(match(dm$dims, known_time_dimnames)))
                depth_ind <- which(!is.na(match(dm$dims, known_depth_dimnames)))
                ord <- if (length(time_ind) == 1) c(time_ind, setdiff(1:2, time_ind))
                       else if (length(depth_ind) == 1) c(setdiff(1:2, depth_ind), depth_ind)
                       else 1:2
                if (length(depth_ind) == 1 && ord[2] == depth_ind) is_depth_y <- T # depth ended up on y (e.g.
                    # fldmean_ymon's time-on-x, depth-on-y -- not just the no-time-dim case below)
                # convert a recognized time dim to POSIXct (image.plot.nxm formats it as calendar dates/
                # years via `axis.POSIXct` automatically); raw "<n> seconds/days since ..." values
                # otherwise, as for the 1-dim line-plot path above
                x[[datai]] <- maybe_time_axis(dm$dims[ord[1]], dm$dimvals[[ord[1]]], dm$dimunits[ord[1]])
                y[[datai]] <- maybe_time_axis(dm$dims[ord[2]], dm$dimvals[[ord[2]]], dm$dimunits[ord[2]])
                z[[datai]] <- if (ord[1] == 1) dm$data else t(dm$data)
                # a 12-step POSIXct axis is a monthly climatology (e.g. post.r's "..._ymon" modes): its dates have nothing
                # to do with the plotted years. cdo's `ymonmean` assigns each month's *own* mean timestamp, which can be in
                # different and non-chronological years per month, and obs and model are in different years, so that a common
                # time axis squeezes each panel into a sliver --> 1, ..., 12, sorted, for all panels
                if (inherits(x[[datai]], "POSIXct") && length(x[[datai]]) == 12) {
                    mons <- as.POSIXlt(x[[datai]], tz="UTC")$mon + 1
                    if (anyDuplicated(mons)) stop("plot ", ploti, ", data ", datai, ": 12 time steps but not 12 different months: ", paste(mons, collapse=", "))
                    z[[datai]] <- z[[datai]][order(mons), , drop=F]
                    x[[datai]] <- sort(mons)
                    is_month_x <- T
                # same idea, for a 4-step seasonal climatology (e.g. post.r's "..._yseas" modes, cdo's own
                # JFM/AMJ/JAS/OND convention): obs and model seasonal means can land on completely different
                # absolute years (e.g. woa's fixed reference year vs. the model's actual simulation year), so
                # a shared POSIXct axis finds no overlap at all --> 1, 2, 3, 4, sorted, for all panels
                } else if (inherits(x[[datai]], "POSIXct") && length(x[[datai]]) == 4) {
                    seas <- as.POSIXlt(x[[datai]], tz="UTC")$mon %/% 3 + 1
                    if (anyDuplicated(seas)) stop("plot ", ploti, ", data ", datai, ": 4 time steps but not 4 different seasons: ", paste(seas, collapse=", "))
                    z[[datai]] <- z[[datai]][order(seas), , drop=F]
                    x[[datai]] <- sort(seas)
                    is_season_x <- T
                }
                dims_ordered[[datai]] <- list(names=dm$dims[ord], units=dm$dimunits[ord])
            }
            if (is_depth_y && want_depth_km(y)) {
                y <- lapply(y, function(v) v/1000)
                for (datai in seq_along(dims_ordered)) dims_ordered[[datai]]$units[2] <- "km"
            }
            znames <- sapply(datas, "[[", "label")

            if (job_get(job, "anom", F)) {
                if (ndata < 2) stop("plot ", ploti, ": `anom`=T needs >= 2 datasets, got ", ndata)
                combi <- combn(ndata, 2)
                anom_x <- vector("list", ncol(combi)); anom_y <- anom_x; anom_z <- anom_x
                anom_names <- character(ncol(combi)); anom_dims_ordered <- vector("list", ncol(combi))
                for (pi in seq_len(ncol(combi))) {
                    i <- combi[1, pi]; j <- combi[2, pi] # i: reference grid; j: interpolated onto i
                    anom_x[[pi]] <- x[[i]]; anom_y[[pi]] <- y[[i]]
                    anom_z[[pi]] <- interp_grid(x[[j]], y[[j]], z[[j]], x[[i]], y[[i]]) - z[[i]]
                    anom_names[pi] <- paste0(znames[j], " - ", znames[i])
                    anom_dims_ordered[[pi]] <- dims_ordered[[i]]
                }
                x <- anom_x; y <- anom_y; z <- anom_z; znames <- anom_names; dims_ordered <- anom_dims_ordered
                ndata <- length(x)
                message("--> `anom`=T --> ", ndata, " pairwise difference(s): ", paste(znames, collapse=", "))
            }
            # default: 10th/90th percentile, not the full min/max -- a handful of near-zero outliers
            # (e.g. obs/model noise at depth) can otherwise stretch `zlim` just enough to cross 0 and
            # spuriously trigger image.plot.pre()'s auto diverging ("anomaly") colorbar for an otherwise
            # all-positive field, and in general compresses the color scale's useful contrast; `anom`=T
            # plots are the difference itself, so keep their full range -- clipping it would hide exactly
            # the (potentially large) bias regions an anomaly plot exists to show
            # `zlim_quantiles` also needs the full range: its min and max are the ends of the colorbar
            zlevels_job <- job_get(job, "zlevels") # explicit break points take precedence over `zlim_quantiles` below
            zlim <- job_get(job, "zlim", if (!is.null(zlevels_job) || job_get(job, "anom", F) || !is.null(job_get(job, "zlim_quantiles"))) range(z, finite=T, na.rm=T)
                                          else quantile(unlist(z), probs=c(0.1, 0.9), na.rm=T))
            nlevels <- job_get(job, "nlevels", 11)
            # default to the *last* dataset's label (by convention the model, e.g. "salt", vs. the 1st/obs
            # dataset's dataset-prefixed label, e.g. "woa salt") -- a comparison plot's colorbar should read
            # as the physical variable being compared, not one side's own dataset name
            zlab <- fmt_label(job_get(job, "zlab", data_label(datas[[length(datas)]])))

            message("--> contour plot (", ndata, " panel(s), zlim = [", round(zlim[1], 3), ", ", round(zlim[2], 3), "]) ...")
            ip_args <- list(zlim=zlim, nlevels=nlevels)
            if (!is.null(zlevels_job)) {
                # `image.plot.pre()` uses user-given `zlevels` exactly as given (no padding, unlike its own
                # `pretty()`-computed levels, which it stretches to `zlim` at both ends -- see its lines ~104-112)
                # -- pad here the same way, so data outside the fixed breaks still gets a catch-all bin instead
                # of being clipped off the colorbar entirely
                zlevels_eff <- zlevels_job
                if (zlevels_eff[1] > zlim[1]) zlevels_eff <- c(zlim[1], zlevels_eff)
                if (zlevels_eff[length(zlevels_eff)] < zlim[2]) zlevels_eff <- c(zlevels_eff, zlim[2])
                message("--> `zlevels` given: use ", length(zlevels_eff), " level(s) [", paste(range(zlevels_eff), collapse=", "), "]",
                        if (length(zlevels_eff) != length(zlevels_job)) " (padded with the data's own zlim to cover outliers)")
                ip_args <- c(ip_args, list(zlevels=zlevels_eff))
            } else {
                zq <- job_get(job, "zlim_quantiles")
                if (!is.null(zq)) {
                    zlevels <- as.numeric(stats::quantile(unlist(z), zq, na.rm=T))
                    if (zlevels[1] < zlevels[2]) {
                        message("--> `zlim_quantiles` = ", paste(zq, collapse=", "), ": zoom colorbar to [", signif(zlevels[1], 3), ", ", signif(zlevels[2], 3), "]")
                        ip_args <- c(ip_args, list(zlevels=zlevels, axis.zoom=T))
                    }
                }
            }
            # generic passthrough: any other image.plot.pre() formal arg the job sets directly (e.g. via a
            # namelist's own `ip_opts`, see namelist.plot_fesom_recom_eval.r's `modifyList(main_job,
            # ip_opts_timmean)`) that isn't already computed above (zlim/nlevels/zlevels/axis.zoom) -- lets a
            # namelist override anom_colorbar/center_around/cols/palname/method/... by simply setting that
            # job field, with no corresponding forwarding line needed here per argument
            for (nm in setdiff(names(formals(image.plot.pre)), c(names(ip_args), "verbose"))) {
                val <- job_get(job, nm)
                if (!is.null(val)) ip_args[[nm]] <- val
            }
            ip <- do.call(image.plot.pre, ip_args)
            axlab <- function(i) if (is_month_x && i == 1) "Month"
                                  else if (is_season_x && i == 1) "Season"
                                  else if (inherits(x[[1]], "POSIXct") && i == 1 || inherits(y[[1]], "POSIXct") && i == 2) "time"
                                  else fmt_label(axis_label(dims_ordered[[1]]$names[i], dims_ordered[[1]]$units[i]))
            # `plot_type`/`plotname` (not "active" + plot.r's own `open_dev()`): image.plot.nxm() now opens
            # its own, correctly n x m-scaled device directly (resolving `n`/`m` itself via its internal
            # n2mfrow() whenever the job doesn't set them, same as `dry`=T already did) -- single source of
            # truth for that sizing, instead of a 2nd copy of it here just to pre-size a device to hand over
            ext <- tolower(tools::file_ext(fout))
            args <- list(x=x, y=y, z=z, ip=ip, xlab=axlab(1), ylab=axlab(2),
                         zlab=zlab, znames_labels=znames, plot_type=ext, plotname=fout,
                         res=res, family=if (ext == "pdf") family_pdf else family_png,
                         contour_width=contour_width, contour_height=contour_height, mgp=mgp, tcl=tcl,
                         n=job_get(job, "n"), m=job_get(job, "m"))
            if (is_depth_y) args$ylim <- job_get(job, "ylim", rev(range(unlist(y), finite=T)))
            if (is_month_x) { args$x_at <- 1:12; args$x_labels <- month.abb }
            if (is_season_x) { args$x_at <- 1:4; args$x_labels <- c("JFM", "AMJ", "JAS", "OND") }
            # image.plot.nxm's default raster needs regular axes: it interpolates irregular ones to the same number of equidistant
            # values, which e.g. squeezes all upper levels of a depth axis into 1 band and extends the NA --> polygons at the real values
            is_irregular <- function(v) {
                d <- as.vector(diff(as.numeric(v)))
                length(d) > 1 && !isTRUE(all.equal(d, rep(d[1], length(d))))
            }
            if (any(sapply(c(x, y), is_irregular))) args$useRaster <- F
            job_add_contour <- job_get(job, "add_contour"); if (!is.null(job_add_contour)) args$add_contour <- job_add_contour
            message("\nrun image.plot.nxm with args:")
            cat(capture.output(str(args, vec.len=100)), sep="\n")
            do.call(image.plot.nxm, args) # `plot_type`="png"/"pdf": opens *and* closes (incl. crop/embed) its own device itself now -- no separate `my_dev.off()` here

            # the last dataset minus each other one, each on *that* other dataset's own axes, combined into 1
            # (ndata - 1)-panel plot sharing 1 colorbar (ndata > 2, e.g. "model minus woa" + "model minus phc"
            # in 1 figure instead of 2 separate ones). The *last* dataset is always the common reference (e.g.
            # the model, see callers' own `main_datas` ordering -- same convention as this job's own main-plot
            # `zlab` default a bit above, `data_label(datas[[length(datas)]])`); a data i entry's own
            # `anom_reverse`=T flips just that pair to "data i minus the reference" instead
            if (isTRUE(job_get(job, "anomaly", F))) {
                fout_anom <- sub("(\\.[^./]+)$", "_anom\\1", fout)
                ref_i <- ndata # the reference (e.g. the model) is always the *last* entry
                if (ndata < 2) {
                    message("--> `anomaly` = T needs >= 2 datasets, not ", ndata, " --> skip")
                } else if (file.exists(fout_anom) && !force) {
                    message("--> \"", fout_anom, "\" already exists and `force` = F --> skip")
                } else if (ndata == 2) {
                    oi <- 1 # the only non-reference entry when ndata == 2
                    if (!isTRUE(job_get(job, "same_units", F)) && !same_units(datas[[ref_i]]$units, datas[[oi]]$units)) {
                        message("--> `anomaly` = T but units differ (\"", datas[[ref_i]]$units, "\" vs \"", datas[[oi]]$units,
                                "\"): set `fac` and `same_units` = T --> skip \"", fout_anom, "\"")
                    } else {
                        srt <- function(v) order(as.numeric(v))
                        oxr <- srt(x[[ref_i]]); oyr <- srt(y[[ref_i]]); oxi <- srt(x[[oi]]); oyi <- srt(y[[oi]])
                        xa <- as.numeric(x[[ref_i]])[oxr]; ya <- as.numeric(y[[ref_i]])[oyr]
                        xi <- as.numeric(x[[oi]])[oxi]; yi <- as.numeric(y[[oi]])[oyi]; zi <- z[[oi]][oxi, oyi, drop=F]
                        # identical axes: no interpolation, since fields gives NA also for an NA neighbor with weight 0, which would grow the mask
                        if (!isTRUE(all.equal(xi, xa)) || !isTRUE(all.equal(yi, ya))) zi <- fields::interp.surface.grid(list(x=xi, y=yi, z=zi), list(x=xa, y=ya))$z
                        revi <- isTRUE(datas[[oi]]$anom_reverse)
                        zrs <- z[[ref_i]][oxr, oyr, drop=F]
                        anom <- if (revi) zi - zrs else zrs - zi
                        if (!any(is.finite(anom))) {
                            message("--> no overlap of data ", ref_i, " and data ", oi, " --> skip \"", fout_anom, "\"")
                        } else {
                            zm <- as.numeric(stats::quantile(abs(anom), 0.99, na.rm=T))
                            if (zm == 0) zm <- max(abs(anom), na.rm=T)
                            if (zm == 0) zm <- 1
                            zlim_a <- job_get(job, "anomaly_zlim", c(-zm, zm))
                            anom[is.finite(anom)] <- pmax(pmin(anom[is.finite(anom)], zlim_a[2]), zlim_a[1]) # colors of the ends for outliers
                            # time axis as given by the reference dataset
                            xa_plot <- if (inherits(x[[ref_i]], "POSIXct")) x[[ref_i]][oxr] else xa
                            ya_plot <- if (inherits(y[[ref_i]], "POSIXct")) y[[ref_i]][oyr] else ya
                            args_a <- args
                            args_a$x <- list(xa_plot); args_a$y <- list(ya_plot); args_a$z <- list(anom)
                            args_a$ip <- image.plot.pre(zlim=zlim_a, nlevels=nlevels, anom_colorbar=T)
                            args_a$zlab <- fmt_label(job_get(job, "anomaly_zlab", if (nzchar(datas[[ref_i]]$units)) paste0("anomaly [", datas[[ref_i]]$units, "]") else "anomaly"))
                            args_a$znames_labels <- if (revi) paste0(datas[[oi]]$label, " minus ", datas[[ref_i]]$label) else paste0(datas[[ref_i]]$label, " minus ", datas[[oi]]$label)
                            if (is_depth_y) args_a$ylim <- rev(range(ya, finite=T))
                            args_a$n <- NULL; args_a$m <- NULL # 1 panel -- always image.plot.nxm's own default, never inherited from the main plot's own n/m
                            args_a$plotname <- fout_anom # not the main plot's own `fout` (`args_a` started as a copy of `args`)
                            message("--> anomaly plot \"", fout_anom, "\", zlim = [", signif(zlim_a[1], 3), ", ", signif(zlim_a[2], 3), "] ...")
                            do.call(image.plot.nxm, args_a) # opens/closes its own device itself (see the main plot's own call above)
                            if (!file.exists(fout_anom)) stop("plot ", ploti, ": `fout_anom` = \"", fout_anom, "\" was not created")
                        }
                    }
                } else { # ndata > 2: the reference (e.g. the model, always the *last* entry) is interpolated
                         # onto each of the other (1..ndata-1) entries' own axes in turn -- 1 panel per other
                         # entry, each on *that* dataset's own native resolution (not 1 shared grid)
                    other_idxs <- seq_len(ndata - 1)
                    anoms <- vector("list", length(other_idxs)); xs <- vector("list", length(other_idxs)); ys <- vector("list", length(other_idxs))
                    znames_a <- character(length(other_idxs)); ok <- logical(length(other_idxs))
                    for (oi in other_idxs) {
                        if (!isTRUE(job_get(job, "same_units", F)) && !same_units(datas[[ref_i]]$units, datas[[oi]]$units)) {
                            message("--> `anomaly` = T but units differ for data ", ref_i, " vs data ", oi, " (\"", datas[[ref_i]]$units, "\" vs \"",
                                    datas[[oi]]$units, "\"): set `fac` and `same_units` = T --> skip panel ", oi)
                            next
                        }
                        srt <- function(v) order(as.numeric(v))
                        oxr <- srt(x[[ref_i]]); oyr <- srt(y[[ref_i]]); oxi <- srt(x[[oi]]); oyi <- srt(y[[oi]])
                        xr <- as.numeric(x[[ref_i]])[oxr]; yr <- as.numeric(y[[ref_i]])[oyr]
                        xi <- as.numeric(x[[oi]])[oxi]; yi <- as.numeric(y[[oi]])[oyi]; zi <- z[[oi]][oxi, oyi, drop=F]
                        zr <- z[[ref_i]][oxr, oyr, drop=F]
                        zr_on_i <- if (isTRUE(all.equal(xr, xi)) && isTRUE(all.equal(yr, yi))) zr
                                   else fields::interp.surface.grid(list(x=xr, y=yr, z=zr), list(x=xi, y=yi))$z
                        revi <- isTRUE(datas[[oi]]$anom_reverse)
                        anom <- if (revi) zi - zr_on_i else zr_on_i - zi
                        if (!any(is.finite(anom))) {
                            message("--> no overlap of data ", ref_i, " and data ", oi, " --> skip panel ", oi)
                            next
                        }
                        anoms[[oi]] <- anom
                        xs[[oi]] <- if (inherits(x[[oi]], "POSIXct")) x[[oi]][oxi] else xi
                        ys[[oi]] <- if (inherits(y[[oi]], "POSIXct")) y[[oi]][oyi] else yi
                        znames_a[oi] <- if (revi) paste0(datas[[oi]]$label, " minus ", datas[[ref_i]]$label) else paste0(datas[[ref_i]]$label, " minus ", datas[[oi]]$label)
                        ok[oi] <- T
                    } # for oi
                    if (!any(ok)) {
                        message("--> no anomaly panel succeeded --> skip \"", fout_anom, "\"")
                    } else {
                        anoms <- anoms[ok]; xs <- xs[ok]; ys <- ys[ok]; znames_a <- znames_a[ok]
                        allvals <- unlist(lapply(anoms, function(a) abs(a[is.finite(a)])))
                        zm <- as.numeric(stats::quantile(allvals, 0.99, na.rm=T))
                        if (is.na(zm) || zm == 0) zm <- suppressWarnings(max(allvals, na.rm=T))
                        if (is.na(zm) || !is.finite(zm) || zm == 0) zm <- 1
                        zlim_a <- job_get(job, "anomaly_zlim", c(-zm, zm))
                        anoms <- lapply(anoms, function(a) { a[is.finite(a)] <- pmax(pmin(a[is.finite(a)], zlim_a[2]), zlim_a[1]); a })
                        args_a <- args
                        args_a$x <- xs; args_a$y <- ys; args_a$z <- anoms
                        args_a$ip <- image.plot.pre(zlim=zlim_a, nlevels=nlevels, anom_colorbar=T)
                        args_a$zlab <- fmt_label(job_get(job, "anomaly_zlab", if (nzchar(datas[[ref_i]]$units)) paste0("anomaly [", datas[[ref_i]]$units, "]") else "anomaly"))
                        args_a$znames_labels <- znames_a
                        if (is_depth_y) args_a$ylim <- rev(range(unlist(ys), finite=T))
                        # exactly 2 panels: stacked vertically (n x 1), as explicitly asked for; more: image.plot.nxm's
                        # own default n2mfrow()-based arrangement (and, now, its own matching device size) -- see
                        # plot.r's own history for why a fixed, 1-panel-sized device here, however many panels
                        # its n2mfrow() then crammed into it, made e.g. DFe's 21-panel anomaly plot's font/colorbar look wrong
                        if (length(anoms) == 2) { args_a$n <- 2; args_a$m <- 1 } else { args_a$n <- NULL; args_a$m <- NULL }
                        args_a$plotname <- fout_anom # not the main plot's own `fout` (`args_a` started as a copy of `args`)
                        message("--> anomaly plot \"", fout_anom, "\" (", length(anoms), " panel(s)), zlim = [", signif(zlim_a[1], 3), ", ", signif(zlim_a[2], 3), "] ...")
                        do.call(image.plot.nxm, args_a) # opens/closes its own device itself (see the main plot's own call above)
                        if (!file.exists(fout_anom)) stop("plot ", ploti, ": `fout_anom` = \"", fout_anom, "\" was not created")
                    }
                }
            }

        } else {
            stop("plot ", ploti, ": unsupported/mismatched data shape(s) for `mode` = \"", mode, "\" -- ", ndata, " datasets with ",
                 paste(ndims, collapse=", "), " remaining dim(s) each (", paste(sapply(datas, function(x) paste(x$dims, collapse="+")), collapse=" | "), ")")
        }

        if (!file.exists(fout)) stop("plot ", ploti, ": `fout` = \"", fout, "\" was not created")
        message("--> done: \"", fout, "\"")

    } # for fout

} # for ploti

message("\n****************** plot.r finish ******************")
