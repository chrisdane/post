# r

# generic post-processing of model output with cdo: select a variable (mode = "select") or apply a cdo
# statistic (mode = "fldmean", "fldint", "zonmean", "yearmean", ...)
# usage: set `jobs` (and optional config) in a namelist.post.r, then source this file
#
# job fields ([o]: optional):
#   pathin     input dir, searched recursively; brace alternatives allowed, e.g. ".../outdata/{echam,jsbach}"
#   fpattern   input file pattern with "<year>", "<year>"+"<mon>", "<year>"+"<doy>" (day-of-year, e.g.
#              "<year><doy>" = "2003001"), "<from>"+"<to>", or
#              "<year_from>"+"<mon_from>"+"<day_from>"+"<year_to>"+"<mon_to>"+"<day_to>" (a chunk file's 2
#              full dates, by calendar day) or "<year_from>"+"<doy_from>"+"<year_to>"+"<doy_to>" (same, by
#              day-of-year) -- the "_from"/"_to" tags may be given in any order in the actual file name
#              (even with no separator between them, e.g. "<year_from><doy_from><year_to><doy_to>"), or
#              none of these (a fixed file or glob with no year matching at all -- then `fout` must be
#              given explicitly, since there is no `from`-`to` to auto-name it with); "*" allowed;
#              may include trailing dir levels, e.g. "<year>0101-<year>1231/cLand_yearly.nc"
#   from, to   [o] year range; default: range of the found files; not applicable (and not allowed) for a
#              year-less `fpattern`
#   varnamein  [o] default: 1st variable of the 1st input file
#   varnameout [o] default: varnamein
#   mode       "select" or a cdo statistic, e.g. "fldmean"
#   mode_name  [o] name of `mode` in fout/pathout, e.g. "fldmean" for mode = "fldsum" with weights; default: mode
#   area       [o] area the data are restricted to (e.g. by `cdo_pre` = "-sellonlatbox,-180,180,0,90"), e.g. "NH";
#              in fout only, after the optional depth: <mode_name>[_<level_fout>]_<area>; pathout stays <mode_name>/;
#              default: none (global)
#   mode_args  [o] e.g. mode = "zonmean", mode_args = "zonal_1" --> "-zonmean,zonal_1"
#   dtin       [o] <dtin> in fout; default: inferred from the input; set if cdo_pre changes the frequency
#   level      [o] level(s) to select, by VALUE, e.g. "0,10,50" -- give this or `levidx`, not both
#   levidx     [o] level(s) to select, by INDEX (1-based), e.g. "1,3,5" -- give this or `level`, not both
#   level_fout [o] a free-text depth tag for fout (e.g. "100m") that does NOT also add a cdo `-select,
#              level=` clause -- for a job whose depth selection already happens via `cdo_pre` (e.g.
#              "-intlevel,100", a vertical interpolation, not an exact-level `select`), where `level`/
#              `levidx` would wrongly add a 2nd, redundant (and likely non-matching) selection on top of
#              that. Mutually exclusive with `level`/`levidx` (give only 1 of the 3)
#   code       [o] cdo code table (`cdo -t`), or a pattern like fpattern
#   cdo_pre    [o] cdo operators before `mode`, e.g. "-remapycon,r180x90 -setgrid,mesh.nc"
#   cdo_post   [o] cdo operators after `mode`, e.g. "-setunit,ppm -mulc,2"; run per chunk if the files are split
#   env        [o] named list of env var(s) to set for this job's own cdo calls only, e.g. list(REMAP_AREA_MIN="0.5")
#              -- scoped to this job's own forked worker (or, with `mc_cores` = 1, restored via `on.exit()`
#              right after this job finishes either way) so it never leaks into any other job
#   setup      model setup, e.g. "AWI-ESM-1-REcoM"
#   model      [o] model component, e.g. "recom"
#   experiment [o] e.g. "esm-ssp585"
#   variant    [o] default: "r1i1p1f1"
#   grid       [o] default: "gn"
#   pathout    [o] default: pathin; "/<setup>/<mode_name>/<varnameout>" is appended (without <area>)
#   fout       [o] default: <varnameout>_<dtin>_<mode_name>[_<level_fout>][_<area>]_<setup>[_<model>]_<experiment>_<variant>_<grid>_<from>-<to>.nc
#   do         [o] F: skip the job; default: T
# if `save_fout_an`, the annual mean of a sub-annual time series fout is also saved (<dtin> = "year")
# `mc_cores` > 1 runs the jobs in parallel (parallel::mclapply); each job's console output (incl. every
# `message()` before a system() call, e.g. run_cmd()'s "run `<cmd>` ...") is captured and printed, in job
# order, only after that job finishes -- avoids interleaved/garbled output across concurrent workers, the
# unavoidable tradeoff of true parallelism; with `mc_cores` = 1 there is no such concurrency, so every
# `message()` instead prints live, as it happens

message("\n****************** post.r start ******************")

# ---- config (override in the namelist) ----
# search only globalenv: `force` is also a base function
user_set <- function(varname) exists(varname, where=globalenv(), inherits=F)

# no partial matching of list names (e.g. pathin/pathout); NULL = not given
job_get <- function(job, field, default=NULL) if (field %in% names(job) && !is.null(job[[field]])) job[[field]] else default
if (!user_set("dry")) dry <- F # if T: only print what would be run
if (!user_set("force")) force <- F # if T: redo even if fout already exists
if (!user_set("clean")) clean <- T # if T: remove temporary chunk/select files
if (!user_set("save_fout_an")) save_fout_an <- T # if T: also save the annual mean (`fout_an`) of a sub-annual time series `fout`
if (!user_set("mc_cores")) mc_cores <- 1 # if >1: run jobs in parallel via parallel::mclapply() (jobs are independent of each other); Linux only (fork-based)
if (!user_set("cdo")) {
    message("run `which cdo` ...")
    cdo <- suppressWarnings(system("which cdo", intern=T, ignore.stderr=T))
    if (length(cdo) != 1 || !nzchar(cdo)) stop("could not find `cdo` on PATH; set `cdo <- \"/path/to/cdo\"` in the namelist")
}
if (!user_set("cdo_nthreads")) {
    message("run `nproc` ...")
    cdo_nthreads <- max(1, trunc(0.75*as.integer(system("nproc", intern=T))))
}
if (!user_set("jobs")) stop("must provide a `jobs` list before sourcing post.r; see namelist.post_fesom_recom.r for an example")

# every job a named list of known fields
known_fields <- c("pathin", "fpattern", "from", "to", "varnamein", "varnameout",
                  "mode", "mode_name", "mode_args", "area", "level_fout", "dtin", "level", "levidx", "code", "cdo_pre", "cdo_post", "env",
                  "setup", "model", "experiment", "variant", "grid", "pathout", "fout", "do")
if (!is.list(jobs) || length(jobs) == 0) stop("`jobs` must be a non-empty list of jobs")
for (jobi in seq_along(jobs)) {
    if (!is.list(jobs[[jobi]]) || is.null(names(jobs[[jobi]])) || any(!nzchar(names(jobs[[jobi]])))) {
        stop("job ", jobi, " is not a named list of fields (got ", class(jobs[[jobi]])[1], "); ",
             "append jobs as `jobs <- c(jobs, list(list(...)))` or `jobs[[length(jobs)+1]] <- list(...)`")
    }
    unknown <- setdiff(names(jobs[[jobi]]), known_fields)
    if (length(unknown) > 0) stop("job ", jobi, " has unknown field(s): ", paste(unknown, collapse=", "),
                                  "; known: ", paste(known_fields, collapse=", "))
    do <- job_get(jobs[[jobi]], "do", T)
    if (!is.logical(do) || length(do) != 1 || is.na(do)) stop("job ", jobi, "'s `do` must be T or F")
}

# ---- cdo version (need to know if selection+statistic can be chained: cdo >= 1.9.4) ----
message("run `", cdo, " --version` ...")
cdo_version_str <- system(paste0(cdo, " --version"), intern=T, ignore.stderr=T)[1] # e.g. "Climate Data Operators version 2.6.0 (...)"
cdo_version <- regmatches(cdo_version_str, regexpr("[0-9]+\\.[0-9]+\\.[0-9]+", cdo_version_str))
if (length(cdo_version) != 1) stop("could not parse a version number (X.Y.Z) from `cdo --version` output: \"", cdo_version_str, "\"")
cdo_version <- base::numeric_version(cdo_version)
cdo_can_chain <- cdo_version >= base::numeric_version("1.9.4")
message("cdo = ", cdo, " (version ", cdo_version, ", ", if (!cdo_can_chain) "cannot" else "can", " chain selection+statistic)")

# max command length: system() runs `sh -c "<cmd>"`, 1 argument limited to MAX_ARG_STRLEN = 131072
message("run `getconf ARG_MAX` ...")
cdo_nchar_max_arglist <- trunc(0.9*min(as.integer(system("getconf ARG_MAX", intern=T)), 131072)) # 10% safety margin

# cdo (at least up to 2.6.6) corrupts a size_t and aborts with a bogus "Error (resizeBuf):
# Allocation of 184467440737095... bytes failed" (a negative byte count cast to unsigned)
# once enough data is concatenated through 1 call -- reproduced with a plain `cdo copy` across
# >190 of one setup's monthly 19-level/76800-point files, with no selection/statistic operators
# involved at all. Independent of `cdo_nchar_max_arglist`, caps the number of files per chunk.
if (!user_set("cdo_nfiles_max_per_chunk")) cdo_nfiles_max_per_chunk <- 100

##################################################################################

# run 1 cdo command, respecting `dry`; stop on nonzero exit
# `files`: input files in `cmd`, printed as only the first and last 2
run_cmd <- function(cmd, files=NULL) {
    msg <- cmd
    if (length(files) > 4) {
        short <- paste(c(files[1:2], paste0("... (", length(files) - 4, " more files) ..."), utils::tail(files, 2)), collapse=" ")
        msg <- sub(paste(files, collapse=" "), short, msg, fixed=T)
    }
    message("run `", msg, "` ...")
    if (!dry) {
        # plain `system(cmd)` lets the child process (cdo) write its own stdout/stderr straight to the
        # inherited terminal fd -- that bypasses message()/sink() entirely, so cdo's own progress lines
        # (e.g. "cdo(1) fldmean: Process started") show up unbuffered and out of order with the "run `...`"
        # message above (in parallel mode especially: that message sits in its job's sink buffer until the
        # whole job finishes, while cdo's own output appears immediately). Capture it (stderr merged in,
        # since that's where cdo's progress output goes) and re-emit via message() so it goes through the
        # same sink and stays in order with the command that produced it, in both live and buffered modes.
        out <- suppressWarnings(system(paste0(cmd, " 2>&1"), intern=T))
        status <- attr(out, "status"); if (is.null(status)) status <- 0L
        if (length(out) > 0) message(paste(out, collapse="\n"))
        # include a tail of `out` here too, not just via the `message()` above -- that text stays in the
        # log at the point the command ran, but this `stop()`'s own message is what ends up as `res$error`
        # and ultimately the final top-level `stop()`, so without it the fatal line says only "exit status
        # 1" with no clue what actually failed
        if (status != 0) stop("command failed with exit status ", status,
                               if (length(out) > 0) paste0(": ", paste(utils::tail(out, 5), collapse=" | ")))
    }
}

# cdo statistic operator, e.g. "-zonmean,zonal_1"; "" for "select"
mode_to_calc <- function(mode, mode_args) {
    if (mode == "select") "" else paste0("-", mode, if (nzchar(mode_args)) paste0(",", mode_args) else "")
}
# `level`, e.g. "0,50,100,200,500,1000" or (some datasets' own non-standard z-axis) "45.0052109,...", as a
# short `fout` filename token -- rounded to the nearest whole depth (cosmetic only: the exact `level`
# string above is what's actually passed to cdo's `-select,...,level=`, unaffected by this)
level_fout_tag <- function(level) paste(round(as.numeric(strsplit(level, ",", fixed=T)[[1]])), collapse="-")
# year filter only for "<from>"/"<to>" chunk files; with "<year>" files it can crash cdo when chunked
sel_op <- function(varnamein, level, levidx, from, to, needs_year_filter) {
    if (nzchar(level) && nzchar(levidx)) stop("`level` and `levidx` are both set -- give one or the other, not both")
    paste0("-select,name=", varnamein,
           if (nzchar(level)) paste0(",level=", level) else if (nzchar(levidx)) paste0(",levidx=", levidx) else "",
           if (needs_year_filter) paste0(",year=", from, "/", to) else "")
}

# temporal frequency of the input: median time step of the 1st file, else ntime*nfiles/nyears
get_dt_from_file <- function(files, from, to, jobi=NULL) {
    # a single time step overall (e.g. glodap, de_boyer_montegut_etal_2023: 1 file, broken/absent time
    # axis, no `from`/`to` given) has no interval to measure a frequency from at all -- checked first and
    # unconditionally (not gated behind `from`/`to` like tier 2 below, which also reuses this same `ntime1`)
    # so this doesn't fall through to the less informative "unknown"; fallback label is "<ntime>nt"
    cmd <- paste0(cdo, " --pedantic -s ntime ", files[1])
    message("run `", cmd, "` ...")
    ntime1 <- suppressWarnings(as.integer(system(cmd, intern=T)))
    ntime_total <- if (length(ntime1) == 1 && !is.na(ntime1)) ntime1*length(files) else NA_integer_
    if (!is.na(ntime_total) && ntime_total <= 1) return(paste0(ntime_total, "nt"))

    steps_per_year <- NA_real_

    cmd <- paste0(cdo, " --pedantic -s showtimestamp ", files[1])
    message("run `", cmd, "` ...")
    ts <- suppressWarnings(system(cmd, intern=T))
    ts <- trimws(strsplit(paste(ts, collapse=" "), "[[:space:]]+")[[1]])
    ts <- ts[nzchar(ts)]
    ts <- tryCatch(as.POSIXct(ts, tz="UTC"), error=function(e) NULL)
    if (!is.null(ts) && length(ts) >= 2 && !anyNA(ts)) {
        step_days <- stats::median(diff(as.numeric(ts)))/86400
        if (step_days > 0) steps_per_year <- 365.25/step_days
    }

    if (is.na(steps_per_year) && !is.null(from) && !is.null(to) && !is.na(ntime_total)) { # tier 2: ntime*nfiles, over the requested years (needs a year range)
        n_years <- to - from + 1
        if (n_years > 0) steps_per_year <- ntime_total/n_years
    }
    if (is.na(steps_per_year) || steps_per_year <= 0) return("unknown")

    known <- c(year=1, mon=12, week=365.25/7, "8day"=365.25/8, day=365.25, "6hr"=4*365.25, "3hr"=8*365.25, hr=24*365.25)
    ratios <- abs(log(steps_per_year/known))
    besti <- which.min(ratios)
    if (ratios[besti] <= log(1.15)) {
        names(known)[besti]
    } else {
        label <- paste0(round(steps_per_year), "nt_yr-1")
        warning(if (!is.null(jobi)) paste0("job ", jobi, ": ") else "", "`dt` unknown/not implemented: ", round(steps_per_year, 2),
                " steps/year did not match any of known = ", paste(names(known), collapse=","), " within tolerance -- ",
                "using fallback label \"", label, "\"; add it to `known` in get_dt_from_file() if this is a real recurring frequency",
                call.=F, immediate.=T)
        label
    }
} # get_dt_from_file

# TRUE if `f` is a time series (1 grid point for every variable, at 1 or more levels -- e.g. a
# fldmean depth profile) with more time steps than years, i.e. finer than annual
is_subannual_timeseries <- function(f) {
    cdo_int <- function(op) {
        cmd <- paste0(cdo, " --pedantic -s ", op, " ", f)
        message("run `", cmd, "` ...")
        res <- suppressWarnings(as.integer(system(cmd, intern=T)))
        message("--> ", op, " = ", paste(res, collapse=" "))
        res
    }
    not_subannual <- function() { message("--> not a sub-annual time series"); FALSE }
    # cheapest/most discriminating check first, each short-circuiting the rest: most fout's aren't even
    # a time series at all (ntime <= 1), and most that are aren't even a single point (ngridpoints != 1)
    # -- only a genuine time series candidate (1 gridpoint, any number of levels, e.g. ngridpoints=1 &
    # ndepths=1 for a scalar fldint/fldmean, or ngridpoints=1 & ndepths>1 for a fldmean depth profile)
    # needs the full showyear comparison
    ntime <- cdo_int("ntime")
    if (length(ntime) != 1 || is.na(ntime) || ntime <= 1) return(not_subannual())
    ngp <- cdo_int("ngridpoints")
    if (length(ngp) == 0 || anyNA(ngp) || any(ngp != 1)) return(not_subannual())
    nlev <- cdo_int("nlevel")
    if (length(nlev) == 0 || anyNA(nlev)) return(not_subannual())
    cmd <- paste0(cdo, " --pedantic -s showyear ", f)
    message("run `", cmd, "` ...")
    years <- suppressWarnings(system(cmd, intern=T))
    years <- unique(strsplit(trimws(paste(years, collapse=" ")), "[[:space:]]+")[[1]])
    years_head <- utils::head(years, 5)
    message("--> showyear = ", paste(years_head, collapse=" "), if (length(years) > length(years_head)) paste0(" ... (", length(years), " total)"))
    res <- ntime > length(years)
    message("--> ", if (res) "sub-annual" else "not a sub-annual", " time series")
    res
} # is_subannual_timeseries

# escape regex metacharacters
regex_escape <- function(x) {
    for (s in c("\\", ".", "^", "$", "|", "(", ")", "[", "]", "{", "}", "*", "+", "?")) x <- gsub(s, paste0("\\", s), x, fixed=T)
    x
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

# ".../outdata/{echam,jsbach}" --> ".../outdata"
pathin_base <- function(pathin) sub("/*$", "", sub("\\{.*$", "", pathin))

# `code` file or pattern --> the code table closest in name to the 1st input
# file (no stat/read of all matches: slow on cold lustre)
codes_resolve <- function(codes, files, jobi) {
    if (file.exists(codes) && !dir.exists(codes)) return(codes)
    dir <- if (grepl("/", codes, fixed=T)) dirname(codes) else dirname(files[1])
    re <- paste0("^", regex_escape(basename(codes)), "$")
    re <- gsub("<mon>", "[0-9]{2}", re, fixed=T)
    re <- gsub("<[^<>]*>", "[0-9]+", re) # <year>, <from>, <to> (and any other tag)
    re <- gsub("\\*", ".*", re, fixed=T)
    message("--> run base::list.files(\"", dir, "\", full.names=T, pattern=\"", re, "\") ...")
    cands <- base::list.files(dir, full.names=T, pattern=re)
    if (length(cands) == 0) stop("job ", jobi, "'s `code` = \"", codes, "\" is not an existing file, and as a pattern (regex \"", re,
                                 "\") it matches no file in \"", dir, "\"")
    target <- basename(files[1])
    common_prefix <- sapply(basename(cands), function(x) {
        n <- min(nchar(x), nchar(target)); i <- 0
        while (i < n && substr(x, i + 1, i + 1) == substr(target, i + 1, i + 1)) i <- i + 1
        i
    })
    chosen <- cands[which.max(common_prefix)]
    message("--> `code` = \"", codes, "\" --> ", length(cands), " matching code table(s) in \"", dir, "\" --> use \"", chosen, "\"")
    chosen
} # codes_resolve

# print the first/last `n` file names
print_head_tail <- function(files, n=13) {
    nf <- length(files)
    if (nf <= 2*n) {
        message(paste(files, collapse="\n"))
    } else {
        message(paste(utils::head(files, n), collapse="\n"))
        message("... (", nf - 2*n, " more) ...")
        message(paste(utils::tail(files, n), collapse="\n"))
    }
} # print_head_tail

# input files of 1 job; error if ambiguous or incomplete
find_input_files <- function(pathin, fpattern, from, to, jobi) {
    # with "/" in `fpattern`, match it against the last `nparts` path components
    nparts <- length(strsplit(fpattern, "/", fixed=T)[[1]])
    path_tail <- function(f) vapply(strsplit(f, "/", fixed=T), function(p) paste(utils::tail(p, nparts), collapse="/"), character(1))
    has_tag <- function(tag) grepl(tag, fpattern, fixed=T)
    # "<year_from>"/"<year_to>" etc. (not a repeated "<year>") -- the 2 dates of a chunk file are
    # independent values (can genuinely differ, e.g. a file straddling a year boundary), so naming them
    # distinctly avoids relying on (and obscuring) their left-to-right order in `fpattern`
    is_daterange <- has_tag("<year_from>") && has_tag("<mon_from>") && has_tag("<day_from>") &&
                     has_tag("<year_to>") && has_tag("<mon_to>") && has_tag("<day_to>") # e.g. "<year_from><mon_from><day_from>-<year_to><mon_to><day_to>"
    is_doyrange <- has_tag("<year_from>") && has_tag("<doy_from>") && has_tag("<year_to>") && has_tag("<doy_to>") &&
                   !has_tag("<mon_from>") && !has_tag("<day_from>") # e.g. "<year_from><doy_from><year_to><doy_to>"
    is_rangepair <- is_daterange || is_doyrange
    rangepair_tags <- c("<year_from>", "<mon_from>", "<day_from>", "<doy_from>", "<year_to>", "<mon_to>", "<day_to>", "<doy_to>")
    if (!is_rangepair && any(vapply(rangepair_tags, has_tag, logical(1)))) {
        stop("job ", jobi, "'s `fpattern` = \"", fpattern, "\" uses some but not all of \"<year_from>\"/\"<mon_from>\"/\"<day_from>\"/",
             "\"<year_to>\"/\"<mon_to>\"/\"<day_to>\" (a calendar-day range) or \"<year_from>\"/\"<doy_from>\"/\"<year_to>\"/\"<doy_to>\" ",
             "(a day-of-year range) -- give the complete set for whichever of the 2 forms is meant")
    }
    is_year <- !is_rangepair && has_tag("<year>")
    has_mon <- !is_rangepair && has_tag("<mon>")
    has_doy <- !is_rangepair && has_tag("<doy>")
    is_range <- !is_rangepair && has_tag("<from>") && has_tag("<to>")
    is_static <- !is_rangepair && !is_year && !is_range # no "<year>"/"<from>"/"<to>" at all -- a fixed file or glob, no year matching
    if (has_mon && !is_year) {
        stop("job ", jobi, "'s `fpattern` = \"", fpattern, "\" has a \"<mon>\" placeholder without a \"<year>\" placeholder; ",
             "\"<mon>\" is only supported combined with \"<year>\"")
    }
    if (has_doy && !is_year) {
        stop("job ", jobi, "'s `fpattern` = \"", fpattern, "\" has a \"<doy>\" placeholder without a \"<year>\" placeholder; ",
             "\"<doy>\" is only supported combined with \"<year>\"")
    }
    if (has_mon && has_doy) {
        stop("job ", jobi, "'s `fpattern` = \"", fpattern, "\" has both \"<mon>\" and \"<doy>\" placeholders -- give one or the other, not both")
    }
    if (is_static && is.null(from) != is.null(to)) { # one given without the other: nothing to derive the missing one from here
        stop("job ", jobi, "'s `fpattern` = \"", fpattern, "\" has no \"<year>\"/\"<from>\"/\"<to>\" placeholder, so `from`/`to` ",
             "can't be derived -- give both or neither")
    }

    # regex from fpattern: <year>, <from>, <to> --> [0-9]+; <mon>/<day>/<doy> fixed-width so back-to-back
    # digit-only placeholders (e.g. "<year_from><doy_from><year_to><doy_to>", no separator) stay unambiguous.
    # Capture group order follows wherever each tag actually sits in `fpattern` (not a fixed order), found
    # by their position in the raw string before substitution.
    if (is_rangepair) {
        tags <- if (is_daterange) c("<year_from>", "<mon_from>", "<day_from>", "<year_to>", "<mon_to>", "<day_to>") else
            c("<year_from>", "<doy_from>", "<year_to>", "<doy_to>")
        tags <- tags[order(vapply(tags, function(t) regexpr(t, fpattern, fixed=T), integer(1)))] # left-to-right occurrence = capture group order
        group <- function(tag) match(tag, tags) + 1L # +1: regexec/regmatches group 1 is the whole match
        re <- regex_escape(fpattern)
        for (tag in tags) re <- sub(tag, if (grepl("day|mon", tag)) "([0-9]{2})" else if (grepl("doy", tag)) "([0-9]{3})" else "([0-9]{4})", re, fixed=T)
        re <- paste0("^", re, "$")
    } else if (is_year && has_mon) {
        # capture group order of year and month
        year_before_mon <- regexpr("<year>", fpattern, fixed=T) < regexpr("<mon>", fpattern, fixed=T)
        year_group <- if (year_before_mon) 2 else 3
        mon_group <- if (year_before_mon) 3 else 2
        re <- paste0("^", regex_escape(fpattern), "$")
        re <- sub("<year>", "([0-9]+)", re, fixed=T)
        re <- sub("<mon>", "([0-9]{2})", re, fixed=T)
    } else if (is_year && has_doy) {
        # capture group order of year and day-of-year; <doy>'s fixed "{3}" width (as in the rangepair case
        # above) keeps this unambiguous even with no separator between "<year>" and "<doy>"
        year_before_doy <- regexpr("<year>", fpattern, fixed=T) < regexpr("<doy>", fpattern, fixed=T)
        year_group <- if (year_before_doy) 2 else 3
        doy_group <- if (year_before_doy) 3 else 2
        re <- paste0("^", regex_escape(fpattern), "$")
        re <- sub("<year>", "([0-9]+)", re, fixed=T)
        re <- sub("<doy>", "([0-9]{3})", re, fixed=T)
    } else if (is_year) {
        re <- paste0("^", sub("<year>", "([0-9]+)", regex_escape(fpattern), fixed=T), "$")
    } else if (is_range) {
        re <- paste0("^", regex_escape(fpattern), "$")
        re <- sub("<from>", "([0-9]+)", re, fixed=T)
        re <- sub("<to>", "([0-9]+)", re, fixed=T)
    } else { # is_static
        re <- paste0("^", regex_escape(fpattern), "$")
    }
    # other <...> tags: wildcard
    re <- gsub("<[^<>]*>", ".*", re)

    # "*" before a placeholder must not end in a digit; non-capturing, so perl=T below
    re <- gsub("\\\\\\*(?=\\(\\[0-9\\])", "(?:.*[^0-9])?", re, perl=T)
    re <- gsub("\\*", ".*", re, fixed=T)

    # list.files() only takes extended (TRE) regexes, which lack "(?:": list
    # with a capturing copy (same matches), then keep the exact perl matches
    re_tre <- gsub("(?:", "(", re, fixed=T)
    if (nparts > 1) re_tre <- paste0("^", sub(".*/", "", re_tre)) # list.files() matches the basename only
    # normalizePath() here, not just path.expand(): dir.exists() below expands "~" internally and resolves
    # symlinks for its own check, but the `find` call further down (via shQuote()) does neither -- in
    # particular, `find <dir>` does not descend into `<dir>` at all when `<dir>` itself (its final path
    # component) is a symlink, unlike one in the middle of the path, which is transparently followed; several
    # datasets' `pathin` here are exactly that (e.g. a leaf "data" symlink into /albedo/work/.../data/<setup>)
    pathins <- normalizePath(brace_expand(pathin), mustWork=F)
    missing_dirs <- pathins[!dir.exists(pathins)]
    if (length(missing_dirs) > 0) message("--> `pathin` director", if (length(missing_dirs) == 1) "y" else "ies",
                                          " not found --> skip:\n", paste(missing_dirs, collapse="\n"))
    pathins <- pathins[dir.exists(pathins)]
# `find` instead of list.files(recursive=T), which is very slow on lustre
    message("--> run `find pathins -mindepth 1 ! -type d` and keep basenames matching \"", re_tre, "\" in `pathin` director",
            if (length(pathins) == 1) "y" else "ies", " (specify a clearer `pathin` if this takes too long). pathins:\n",
            paste(pathins, collapse="\n"))
    all_files <- if (length(pathins) > 0) {
        system2("find", c(shQuote(pathins), "-mindepth", "1", "!", "-type", "d"), stdout=T)
    } else {
        character(0)
    }
    all_files <- sort(all_files[grepl(re_tre, basename(all_files))])
    all_files <- all_files[grepl(re, path_tail(all_files), perl=T)]
    if (length(all_files) == 0) { # NULL --> caller skips this job
        warning("job ", jobi, ": no files matching \"", re, "\" under \"", pathin, "\" --> skip job", call.=F, immediate.=T)
        return(NULL)
    }
    dups <- unique(path_tail(all_files)[duplicated(path_tail(all_files))])
    if (length(dups) > 0) {
        stop("job ", jobi, ": ", length(dups), " file name(s) found more than once under `pathin` = \"", pathin, "\", e.g.:\n",
             paste(all_files[path_tail(all_files) == dups[1]], collapse="\n"))
    }
    message("--> found ", length(all_files), " file(s)")
    print_head_tail(all_files)
    all_basenames <- path_tail(all_files) # = basename(all_files) without "/" in `fpattern`

    from_given <- !is.null(from)
    to_given <- !is.null(to)

    if (is_rangepair) {
        tag_desc <- if (is_daterange) "\"<year_from><mon_from><day_from>\"/\"<year_to><mon_to><day_to>\"" else "\"<year_from><doy_from>\"/\"<year_to><doy_to>\""
        mm <- regmatches(all_basenames, regexec(re, all_basenames, perl=T))
        val <- function(tag) vapply(mm, `[`, character(1), group(tag))
        if (is_daterange) {
            file_from <- as.Date(paste(val("<year_from>"), val("<mon_from>"), val("<day_from>"), sep="-"))
            file_to <- as.Date(paste(val("<year_to>"), val("<mon_to>"), val("<day_to>"), sep="-"))
        } else { # is_doyrange
            file_from <- as.Date(paste0(val("<year_from>"), "-01-01")) + (as.integer(val("<doy_from>")) - 1L)
            file_to <- as.Date(paste0(val("<year_to>"), "-01-01")) + (as.integer(val("<doy_to>")) - 1L)
        }

        # same date range twice: ambiguous
        key <- paste(file_from, file_to)
        dup <- key %in% key[duplicated(key)]
        if (any(dup)) {
            stop("job ", jobi, ": ambiguous -- more than 1 file found recursively under \"", pathin, "\" for the same date range, e.g.:\n",
                 paste(all_files[dup], collapse="\n"))
        }

        if (!from_given || !to_given) {
            # derive missing bound(s) (as years) from the found chunks' calendar dates
            if (!from_given) from <- as.integer(format(min(file_from), "%Y"))
            if (!to_given) to <- as.integer(format(max(file_to), "%Y"))
            message("--> `from`/`to` not (both) given --> derived from found ", tag_desc, " date range files: ", from, "-", to)
        }
        from_date <- as.Date(paste0(from, "-01-01")); to_date <- as.Date(paste0(to, "-12-31"))
        keep <- file_to >= from_date & file_from <= to_date # overlaps the (given or derived) requested range
        if (!any(keep)) {
            stop("job ", jobi, ": found ", length(all_files), " file(s) via ", tag_desc, " date ranges, but none overlap the requested range ",
                 from, "-", to, "; found range(s): ", paste(paste0(file_from, " to ", file_to), collapse=", "))
        }
        ord <- order(file_from[keep])
        files <- all_files[keep][ord]
        file_from <- file_from[keep][ord]
        file_to <- file_to[keep][ord]

        # a derived (not explicitly given) bound only has to be gapless over the data's own span -- a product
        # starting/ending mid-year (e.g. ongoing satellite data) has a genuinely partial 1st/last calendar
        # year, which isn't a gap; an explicitly given `from`/`to` year is still checked for full coverage
        check_from <- if (from_given) from_date else max(from_date, min(file_from))
        check_to <- if (to_given) to_date else min(to_date, max(file_to))
        covered <- unique(unlist(Map(function(a, b) seq(a, b, by="day"), file_from, file_to)))
        missing_days <- setdiff(seq(check_from, check_to, by="day"), covered)
        if (length(missing_days) > 0) {
            warning("job ", jobi, ": file(s) found via ", tag_desc, " date ranges do not fully cover ",
                    if (from_given && to_given) "the requested range " else "their own span ", format(check_from), " to ", format(check_to),
                    "; missing day(s) ", format(min(missing_days)), " to ", format(max(missing_days)),
                    " (found date range(s): ", paste(paste0(file_from, " to ", file_to), collapse=", "), ") -- continuing with the gap(s)",
                    call.=F, immediate.=T)
        }

        message("--> found ", length(files), " file(s) via ", tag_desc, " date ranges covering ", from, "-", to,
                " (date range(s): ", paste(paste0(file_from, " to ", file_to), collapse=", "), ")")
        print_head_tail(files)
        return(list(files=files, from=from, to=to, needs_year_filter=T)) # a chunk file may cover *more* days than requested
    }

    if (is_year && has_mon) {
        if (!from_given || !to_given) {
            # derive from/to from the found files; same year+month twice: ambiguous
            mm <- regmatches(all_basenames, regexec(re, all_basenames, perl=T))
            file_years <- as.integer(vapply(mm, `[`, character(1), year_group))
            file_mons <- as.integer(vapply(mm, `[`, character(1), mon_group))
            key <- paste(file_years, file_mons)
            dup <- key %in% key[duplicated(key)]
            if (any(dup)) {
                stop("job ", jobi, ": ambiguous -- more than 1 file found recursively under \"", pathin, "\" for the same year+month, e.g.:\n",
                     paste(all_files[dup], collapse="\n"))
            }
            if (!from_given) from <- min(file_years)
            if (!to_given) to <- max(file_years)
            message("--> `from`/`to` not (both) given --> derived from found \"<year>\"+\"<mon>\" files: ", from, "-", to)
        }

        years <- from:to
        combos <- expand.grid(mon=1:12, year=years)
        files <- rep(NA_character_, nrow(combos))
        missing <- character(0)
        # match by the year/month parsed from the names
        mm <- regmatches(all_basenames, regexec(re, all_basenames, perl=T))
        all_years <- as.integer(vapply(mm, `[`, character(1), year_group))
        all_mons <- as.integer(vapply(mm, `[`, character(1), mon_group))
        for (i in seq_len(nrow(combos))) {
            target <- gsub("<year>", combos$year[i], fpattern, fixed=T)
            target <- gsub("<mon>", sprintf("%02d", combos$mon[i]), target, fixed=T)
            hits <- all_files[all_years == combos$year[i] & all_mons == combos$mon[i]]
            if (length(hits) == 0) {
                missing <- c(missing, paste0(combos$year[i], "-", sprintf("%02d", combos$mon[i])))
            } else if (length(hits) > 1) {
                stop("job ", jobi, ": ambiguous -- ", length(hits), " files matching \"", target, "\" found recursively under \"", pathin,
                     "\":\n", paste(hits, collapse="\n"))
            } else {
                files[i] <- hits
            }
        } # for i combos
        if (length(missing) > 0) {
            stop("job ", jobi, ": ", length(missing), "/", nrow(combos), " expected input file(s) not found (searched recursively under \"",
                 pathin, "\"), e.g. missing year-month(s): ", paste(head(missing, 5), collapse=", "))
        }
        ord <- order(combos$year, combos$mon)
        files <- files[ord]
        message("--> found all ", length(files), " expected input file(s) via \"<year>\"+\"<mon>\" (", years[1], "-01 to ", years[length(years)], "-12)")
        print_head_tail(files)
        return(list(files=files, from=from, to=to, needs_year_filter=F)) # each file already exactly matches its own year+month
    }

    if (is_year && has_doy) {
        # unlike "<year>"+"<mon>" above, day-of-year values aren't a fixed, enumerable 1:12 set (e.g.
        # monthly files keyed by their 1st day's doy, which shifts by 1 in leap years) -- so this just takes
        # whatever's found within `from`-`to`, sorted chronologically, with no "expected complete grid" check
        mm <- regmatches(all_basenames, regexec(re, all_basenames, perl=T))
        file_years <- as.integer(vapply(mm, `[`, character(1), year_group))
        file_doys <- as.integer(vapply(mm, `[`, character(1), doy_group))
        key <- paste(file_years, file_doys)
        dup <- key %in% key[duplicated(key)]
        if (any(dup)) {
            stop("job ", jobi, ": ambiguous -- more than 1 file found recursively under \"", pathin, "\" for the same year+day-of-year, e.g.:\n",
                 paste(all_files[dup], collapse="\n"))
        }
        if (!from_given) from <- min(file_years)
        if (!to_given) to <- max(file_years)
        if (!from_given || !to_given) message("--> `from`/`to` not (both) given --> derived from found \"<year>\"+\"<doy>\" files: ", from, "-", to)

        keep <- file_years >= from & file_years <= to
        if (!any(keep)) {
            stop("job ", jobi, ": found ", length(all_files), " file(s) via \"<year>\"+\"<doy>\", but none within the requested range ",
                 from, "-", to, "; found year(s): ", paste(range(file_years), collapse="-"))
        }
        file_dates <- as.Date(paste0(file_years[keep], "-01-01")) + (file_doys[keep] - 1L)
        ord <- order(file_dates)
        files <- all_files[keep][ord]
        message("--> found ", length(files), " file(s) via \"<year>\"+\"<doy>\" (", from, " to ", to, ")")
        print_head_tail(files)
        return(list(files=files, from=from, to=to, needs_year_filter=F)) # each file already exactly matches its own year+day-of-year
    }

    if (is_year) {
        if (!from_given || !to_given) {
            # derive from/to from the found files
            file_years <- as.integer(vapply(regmatches(all_basenames, regexec(re, all_basenames, perl=T)), `[`, character(1), 2))
            dup <- file_years %in% file_years[duplicated(file_years)]
            if (any(dup)) {
                stop("job ", jobi, ": ambiguous -- more than 1 file found recursively under \"", pathin, "\" for the same year, e.g.:\n",
                     paste(all_files[dup], collapse="\n"))
            }
            if (!from_given) from <- min(file_years)
            if (!to_given) to <- max(file_years)
            message("--> `from`/`to` not (both) given --> derived from found \"<year>\" files: ", from, "-", to)
        }

        years <- from:to
        files <- rep(NA_character_, length(years))
        missing_years <- integer(0)
        # match by the year read from each name (see the "<mon>" case above)
        all_years <- as.integer(vapply(regmatches(all_basenames, regexec(re, all_basenames, perl=T)), `[`, character(1), 2))
        for (i in seq_along(years)) {
            target <- gsub("<year>", years[i], fpattern, fixed=T)
            hits <- all_files[all_years == years[i]]
            if (length(hits) == 0) {
                missing_years <- c(missing_years, years[i])
            } else if (length(hits) > 1) {
                stop("job ", jobi, ": ambiguous -- ", length(hits), " files matching \"", target, "\" found recursively under \"", pathin,
                     "\":\n", paste(hits, collapse="\n"))
            } else {
                files[i] <- hits
            }
        } # for i years
        if (length(missing_years) > 0) {
            stop("job ", jobi, ": ", length(missing_years), "/", length(years), " expected input file(s) not found (searched recursively under \"",
                 pathin, "\"), e.g. missing year(s): ", paste(head(missing_years, 5), collapse=", "))
        }
        message("--> found all ", length(files), " expected input file(s) via \"<year>\" (", years[1], " to ", years[length(years)], ")")
        print_head_tail(files)
        return(list(files=files, from=from, to=to, needs_year_filter=F)) # each file already exactly matches its own year
    }

    if (is_range) {
        m <- regmatches(all_basenames, regexec(re, all_basenames, perl=T))
        file_from <- as.integer(vapply(m, `[`, character(1), 2))
        file_to <- as.integer(vapply(m, `[`, character(1), 3))

        # same chunk twice: ambiguous
        key <- paste(file_from, file_to)
        dup <- key %in% key[duplicated(key)]
        if (any(dup)) {
            stop("job ", jobi, ": ambiguous -- more than 1 file found recursively under \"", pathin, "\" for the same year range, e.g.:\n",
                 paste(all_files[dup], collapse="\n"))
        }

        if (!from_given || !to_given) {
            # derive missing bound(s) from the found chunks
            if (!from_given) from <- min(file_from)
            if (!to_given) to <- max(file_to)
            message("--> `from`/`to` not (both) given --> derived from found \"<from>\"/\"<to>\" files: ", from, "-", to)
        }
        keep <- file_to >= from & file_from <= to # overlaps the (given or derived) requested range
        if (!any(keep)) {
            stop("job ", jobi, ": found ", length(all_files), " file(s) via \"<from>\"/\"<to>\", but none overlap the requested range ",
                 from, "-", to, "; found range(s): ", paste(paste0(file_from, "-", file_to), collapse=", "))
        }
        ord <- order(file_from[keep])
        files <- all_files[keep][ord]
        file_from <- file_from[keep][ord]
        file_to <- file_to[keep][ord]

        covered <- unique(unlist(Map(":", file_from, file_to)))
        missing_years <- setdiff(from:to, covered)
        if (length(missing_years) > 0) {
            stop("job ", jobi, ": file(s) found via \"<from>\"/\"<to>\" do not fully cover the ", if (from_given && to_given) "requested" else "derived",
                 " range ", from, "-", to, "; missing year(s) ", min(missing_years), "-", max(missing_years),
                 " (found file range(s): ", paste(paste0(file_from, "-", file_to), collapse=", "), ")")
        }

        message("--> found ", length(files), " file(s) via \"<from>\"/\"<to>\" covering ", from, "-", to,
                " (file range(s): ", paste(paste0(file_from, "-", file_to), collapse=", "), ")")
        print_head_tail(files)
        return(list(files=files, from=from, to=to, needs_year_filter=T)) # a chunk file may cover *more* years than requested
    }

    if (is_static) { # no year matching/derivation/completeness check across files -- just whatever matched,
        # sorted. If `from`/`to` are given anyway (validated above to be both-or-neither), there's no
        # per-file boundary to check them against, but they're still passed through as a `-select,...,
        # year=from/to` filter (via `needs_year_filter`, same mechanism as the other branches) -- trusting
        # the file's own internal time axis rather than file-level matching
        message("--> found ", length(all_files), " file(s) via a static (year-less) `fpattern`",
                if (!is.null(from)) paste0("; filtering to `from`/`to` = ", from, "-", to, " (no per-file check possible)"))
        return(list(files=all_files, from=from, to=to, needs_year_filter=!is.null(from)))
    }
} # find_input_files

# global options; `-t` must precede the operators, `-f nc` to write code-table input as netcdf
cdo_prefix <- function(codes) {
    paste0(cdo, " --pedantic -P ", cdo_nthreads, if (nzchar(codes)) paste0(" -t ", codes, " -f nc") else "")
}

# 1 cdo call: select, cdo_pre, mode, cdo_post, setname; 2 calls for cdo < 1.9.4
cdo_select_calc_1cmd <- function(files, varnamein, varnameout, mode, mode_args, level, levidx, from, to, needs_year_filter, codes, cdo_pre, cdo_post, fout_i) {
    calc <- mode_to_calc(mode, mode_args)
    sel <- sel_op(varnamein, level, levidx, from, to, needs_year_filter)
    filestr <- paste(files, collapse=" ")

    if (cdo_can_chain) {
        cmd <- paste0(cdo_prefix(codes), " ", cdo_post, " -setname,", varnameout, " ", calc, " ", cdo_pre, " ", sel, " ", filestr, " ", fout_i)
        cmd <- gsub("[[:space:]]+", " ", cmd) # tidy up in case any piece was ""
        run_cmd(cmd, files)
    } else if (mode == "select" && !nzchar(cdo_post)) {
        # 1 call suffices
        run_cmd(gsub("[[:space:]]+", " ", paste0(cdo_prefix(codes), " -setname,", varnameout, " ", cdo_pre, " ", sel, " ", filestr, " ", fout_i)), files)
    } else {
        tmpfile <- paste0(tools::file_path_sans_ext(fout_i), "_tmp_select_", Sys.getpid(), ".nc")
        run_cmd(gsub("[[:space:]]+", " ", paste0(cdo_prefix(codes), " ", cdo_pre, " ", sel, " ", filestr, " ", tmpfile)), files)
        run_cmd(gsub("[[:space:]]+", " ", paste0(cdo, " --pedantic -P ", cdo_nthreads, " ", cdo_post, " -setname,", varnameout, " ", calc, " ", tmpfile, " ", fout_i)))
        if (clean) run_cmd(paste0("rm ", tmpfile))
    }
} # cdo_select_calc_1cmd

# as cdo_select_calc_1cmd(), split into chunks if the command is too long, then `cdo cat`
cdo_select_calc <- function(files, varnamein, varnameout, mode, mode_args, level, levidx, from, to, needs_year_filter, codes, cdo_pre, cdo_post, fout) {
    nchar_fixed <- nchar(paste0(cdo_prefix(codes), " ", cdo_post, " -setname,", varnameout, " ", mode_to_calc(mode, mode_args), " ", cdo_pre,
                                " ", sel_op(varnamein, level, levidx, from, to, needs_year_filter), " ", fout))
    nchar_per_file <- nchar(files) + 1L # +1 for the separating space
    nchar_total <- nchar_fixed + sum(nchar_per_file)

    if (nchar_total <= cdo_nchar_max_arglist && length(files) <= cdo_nfiles_max_per_chunk) { # fits in 1 command -- the common case
        cdo_select_calc_1cmd(files, varnamein, varnameout, mode, mode_args, level, levidx, from, to, needs_year_filter, codes, cdo_pre, cdo_post, fout)
        return(invisible())
    }

    nfiles_per_chunk_chars <- max(1, floor((cdo_nchar_max_arglist - nchar_fixed) / max(nchar_per_file)))
    nfiles_per_chunk <- min(nfiles_per_chunk_chars, cdo_nfiles_max_per_chunk)
    chunk_starts <- seq(1, length(files), by=nfiles_per_chunk)
    nchunks <- length(chunk_starts)
    message("\ninput file list is ", nchar_total, " characters (limit ", cdo_nchar_max_arglist, ") across ", length(files),
            " files (limit ", cdo_nfiles_max_per_chunk, " per chunk) --> split into ", nchunks, " chunks of up to ", nfiles_per_chunk, " files each")

    fout_chunks <- paste0(tools::file_path_sans_ext(fout), "_chunk_", seq_len(nchunks), "_of_", nchunks, ".nc")
    for (chunki in seq_len(nchunks)) {
        message("\nchunk ", chunki, "/", nchunks, " ...")
        i_from <- chunk_starts[chunki]
        i_to <- min(i_from + nfiles_per_chunk - 1, length(files))
        cdo_select_calc_1cmd(files[i_from:i_to], varnamein, varnameout, mode, mode_args, level, levidx, from, to, needs_year_filter, codes, cdo_pre, cdo_post, fout_chunks[chunki])
    }

    message("\ncat ", nchunks, " chunks together ...")
    run_cmd(paste0(cdo, " --pedantic cat ", paste(fout_chunks, collapse=" "), " ", fout), fout_chunks)
    if (clean) run_cmd(paste0("rm ", paste(fout_chunks, collapse=" ")))

} # cdo_select_calc

##################################################################################

message("\nrun ", length(jobs), " job", if (length(jobs) != 1) "s", if (mc_cores > 1) paste0(" (", mc_cores, " in parallel)") else "", " ...")

run_job <- function(jobi) {

    job <- jobs[[jobi]]
    message("\n************************************************************")
    message("job ", jobi, "/", length(jobs), ": ", if (is.null(job_get(job, "varnamein"))) "<varnamein not given>" else job_get(job, "varnamein"),
            " (setup = \"", job_get(job, "setup"), "\", mode = \"", job_get(job, "mode"), "\") from \"", job_get(job, "pathin"), "\" ...")
    if (!job_get(job, "do", T)) {
        message("--> `do` = F --> skip")
        return(list(jobi=jobi, status="not_done"))
    }

    # `env`: set only for this job's own cdo calls (restored right after, even on error) -- with `mc_cores`
    # > 1 this job already runs in its own forked child (see `run_job_captured()`/`mcparallel()` below), so
    # restoring is only strictly needed for `mc_cores` = 1 (no fork boundary between jobs), but doing it
    # unconditionally is simpler and correct either way
    env <- job_get(job, "env")
    if (!is.null(env)) {
        old_env <- Sys.getenv(names(env), unset=NA, names=T)
        on.exit({
            for (n in names(env)) if (is.na(old_env[n])) Sys.unsetenv(n) else do.call(Sys.setenv, as.list(old_env[n]))
        }, add=T)
        do.call(Sys.setenv, env)
        message("--> `env`: ", paste(paste0(names(env), "=", unlist(env)), collapse=", "))
    }

    # required fields
    required <- c("pathin", "fpattern", "mode", "setup")
    missing <- required[!sapply(required, function(f) !is.null(job_get(job, f)))]
    if (length(missing) > 0) stop("job ", jobi, " is missing required field(s): ", paste(missing, collapse=", "))

    mode <- job_get(job, "mode")
    mode_args <- job_get(job, "mode_args", "")
    mode_name <- job_get(job, "mode_name", mode)
    area <- job_get(job, "area", "global") # default "global": every fout always carries an explicit area tag now, never an implicit/ambiguous omission
    if (!is.character(area) || length(area) != 1 || !nzchar(area) || grepl("[/_[:space:]]", area)) stop("job ", jobi, ": `area` must be one non-empty string without \"/\", \"_\" or spaces, e.g. \"NH\" or \"global\"")
    # area: not in pathout, i.e. area files go into the same <mode_name>/ dir as global ones; in fout after the depth:
    # <mode_name>[_<level_fout>]_<area>, so that e.g. depth "30" of area "NH" cannot be confused with an (old) area "NH_30"
    level <- job_get(job, "level", "")
    levidx <- job_get(job, "levidx", "")
    # `level_fout` [o]: a free-text depth tag for `fout` (e.g. "100m") that does *not* also add a cdo
    # `-select,...,level=` clause -- for a job whose depth selection already happens via `cdo_pre` (e.g.
    # `-intlevel,100`, a vertical interpolation, not an exact-level `select`), where `level`/`levidx` would
    # wrongly add a 2nd, redundant (and likely non-matching, since the interpolated depth need not be an
    # exact input level) selection on top of that. Mutually exclusive with `level`/`levidx`, which already
    # have their own, cdo-select-driven way of setting this same `fout` tag (`level_fout_tag()`/`idx...`
    # below) -- giving more than one of the 3 would be ambiguous about which wins
    level_fout <- job_get(job, "level_fout", "")
    if (!is.character(level_fout) || length(level_fout) != 1 || grepl("[/_[:space:]]", level_fout)) stop("job ", jobi, ": `level_fout` must be one string without \"/\", \"_\" or spaces, e.g. \"100m\"")
    if (nzchar(level_fout) && (nzchar(level) || nzchar(levidx))) stop("job ", jobi, ": `level_fout` and `level`/`levidx` are both set -- give only one (they'd otherwise set the same `fout` tag 2 different ways)")
    codes <- job_get(job, "code", "") # resolved below
    cdo_pre <- job_get(job, "cdo_pre", "")
    cdo_post <- job_get(job, "cdo_post", "")
    variant <- job_get(job, "variant", "r1i1p1f1")
    grid <- job_get(job, "grid", "gn")

    # input files, rediscovered for every job
    message("run `find_input_files()` ...")
    found <- find_input_files(job_get(job, "pathin"), job_get(job, "fpattern"), job_get(job, "from"), job_get(job, "to"), jobi)
    if (is.null(found)) { # no input files
        return(list(jobi=jobi, status="skipped"))
    }
    files <- found$files
    from <- found$from
    to <- found$to
    needs_year_filter <- found$needs_year_filter
    if (nzchar(codes)) codes <- codes_resolve(codes, files, jobi)

    varnamein <- job_get(job, "varnamein")
    if (is.null(varnamein)) {
        cmd <- paste0(cdo, " --pedantic -s ", if (nzchar(codes)) paste0("-t ", codes, " -f nc ") else "", "showname ", files[1])
        message("run `", cmd, "` ...")
        varnamein <- trimws(system(cmd, intern=T))
        varnamein <- strsplit(varnamein, "[[:space:]]+")[[1]][1] # take the 1st in case several
        if (is.na(varnamein) || !nzchar(varnamein)) stop("job ", jobi, ": could not determine `varnamein` via `", cmd, "`; set it explicitly")
        message("--> `varnamein` not given --> `", cmd, "` --> \"", varnamein, "\"")
    }
    varnameout <- job_get(job, "varnameout", varnamein)

    # append "/<setup>/<mode_name>/<varnameout>" unless already there
    pathout <- job_get(job, "pathout", pathin_base(job_get(job, "pathin")))
    pathout_parts <- strsplit(sub("/+$", "", pathout), "/")[[1]]
    required_tail <- c(job_get(job, "setup"), mode_name, varnameout)
    if (!identical(utils::tail(pathout_parts, 3), required_tail)) {
        pathout <- paste0(sub("/+$", "", pathout), "/", paste(required_tail, collapse="/"))
    }
    if (!dir.exists(pathout)) {
        message("`pathout` = \"", pathout, "\" does not exist --> create")
        # dir.create() only warns on failure
        if (!dry && !dir.create(pathout, recursive=T) && !dir.exists(pathout)) {
            stop("job ", jobi, ": failed to create `pathout` = \"", pathout, "\" (see the warning above for the reason, ",
                 "e.g. a permission problem on one of its parent directories)")
        }
    }

    fout_given <- job_get(job, "fout")
    if (is.null(fout_given)) {
        dtin <- job_get(job, "dtin", get_dt_from_file(files, from, to, jobi))
        depth <- if (nzchar(level_fout)) level_fout else if (nzchar(level)) level_fout_tag(level) else if (nzchar(levidx)) paste0("idx", gsub(",", "-", levidx, fixed=T)) else ""
        segs <- c(varnameout, dtin, mode_name, depth, area, job_get(job, "setup"), job_get(job, "model", ""), job_get(job, "experiment", ""), variant, grid)
        # `from`/`to` are NULL for a year-less `fpattern` (no "<year>"/"<from>"/"<to>" placeholder) -- just
        # omit the "_<from>-<to>" segment then, rather than requiring `fout` to be set explicitly
        fout <- paste0(pathout, "/", paste(segs[nzchar(segs)], collapse="_"), if (!is.null(from) && !is.null(to)) paste0("_", from, "-", to), ".nc")
    } else {
        fout <- paste0(pathout, "/", fout_given)
    }
    message("--> fout = \"", fout, "\"")

    if (file.exists(fout) && !force) {
        message("--> already exists and `force` = F --> skip")
    } else {
        # write to a temp name and rename on success only -- a killed/interrupted job must never leave a
        # file at `fout` that a rerun's `file.exists()` would mistake for a complete, valid result
        fout_tmp <- if (dry) fout else paste0(fout, ".tmp_", Sys.getpid())
        cdo_select_calc(files, varnamein, varnameout, mode, mode_args, level, levidx, from, to, needs_year_filter, codes, cdo_pre, cdo_post, fout_tmp)
        if (!dry) {
            if (!file.exists(fout_tmp)) stop("job ", jobi, ": `fout` = \"", fout, "\" was not created")
            file.rename(fout_tmp, fout)
        }
        message("--> done: \"", fout, "\"")
    }

    # annual mean of a sub-annual time series: same name with <dtin> = "year"
    # (or "_an" appended to a given `fout`)
    if (save_fout_an) {
        message("--> `save_fout_an` = T: check if data is 1) time series and 2) sub-annual ...")
        fout_an <- if (is.null(fout_given)) {
            segs[2] <- "year" # <dtin>
            paste0(pathout, "/", paste(segs[nzchar(segs)], collapse="_"), if (!is.null(from) && !is.null(to)) paste0("_", from, "-", to), ".nc")
        } else {
            sub("(\\.nc)?$", "_an.nc", fout)
        }
        if (dry) {
            message("--> `dry` = T: `fout` not created, so not checked for `fout_an` = \"", fout_an, "\"")
        } else if (fout_an != fout && is_subannual_timeseries(fout) && !grepl("ymonmean|yseasmean", mode_name)) {
            # a "ymonmean"/"yseasmean" `mode_name` (e.g. "ymonmean_fldmean") is already a monthly/seasonal
            # *climatology*, not a real evolving time series -- `is_subannual_timeseries()` still sees its
            # 12/4 roughly-evenly-spaced steps as "sub-annual" and would otherwise save a further annual
            # mean of that climatology right next to it (same `dtin` = "year" naming as a genuine annual
            # mean, e.g. of a "timmean_fldmean" job, but collapsing exactly the within-year cycle the
            # ymonmean/yseasmean job exists to show)
            if (file.exists(fout_an) && !force) {
                message("--> `fout_an` = \"", fout_an, "\" already exists and `force` = F --> skip")
            } else {
                # monthly: weight each month by its number of days; else all steps equally
                op_an <- if (get_dt_from_file(fout, from, to, jobi) == "mon") "yearmonmean" else "yearmean"
                message("--> annual mean with `cdo ", op_an, "`")
                fout_an_tmp <- paste0(fout_an, ".tmp_", Sys.getpid())
                run_cmd(paste0(cdo_prefix(""), " ", op_an, " ", fout, " ", fout_an_tmp))
                if (!file.exists(fout_an_tmp)) stop("job ", jobi, ": `fout_an` = \"", fout_an, "\" was not created")
                file.rename(fout_an_tmp, fout_an)
                message("--> done: \"", fout_an, "\"")
            }
        }
    }

    list(jobi=jobi, status="done")
} # run_job

run_job_captured <- function(jobi) {
    mclapply_buf <- character() # avoids textConnection()'s "appending to a non-existent char vector" warning
    con <- textConnection("mclapply_buf", open="wr", local=TRUE)
    sink(con, type="message")
    res <- tryCatch(run_job(jobi),
                     error=function(e) list(jobi=jobi, status="error", error=conditionMessage(e)),
                     finally={ sink(type="message"); close(con) })
    res$out <- mclapply_buf
    res
}
# no capture at all: with 1 worker there is no concurrent writer to interleave with, so every `message()`
# (e.g. `run_cmd()`'s "run `<system cmd>` ..." before each system()) prints live, as it happens
run_job_live <- function(jobi) {
    res <- tryCatch(run_job(jobi), error=function(e) list(jobi=jobi, status="error", error=conditionMessage(e)))
    res$out <- character(0) # already printed live -- nothing left to print after the fact
    res
}

# bounded worker pool via mcparallel()/mccollect() instead of a single blocking mclapply() call: the
# latter only returns (and only then lets the `cat()` below print anything) once *every* job has finished,
# so with long/uneven job durations the log stays silent for the whole run instead of tracing progress.
# This starts <= mc_cores children at a time (dynamic assignment as slots free up, i.e. the same
# "jobs vary a lot in duration" reasoning as the old mc.preschedule=F) and prints/replaces each job's
# captured output as soon as that job finishes, not after the whole batch.
run_parallel_streaming <- function() {
    queue <- seq_along(jobs)
    children <- list(); child_jobi <- integer() # both keyed by pid (chr)
    results <- vector("list", length(jobs))
    start_next <- function() {
        if (length(queue) == 0) return(invisible())
        jobi <- queue[1]; queue <<- queue[-1]
        job <- jobs[[jobi]]
        # printed directly (not captured/buffered like the rest of the job's output), so it shows up the
        # moment the worker is forked, not only once that worker's output is collected on completion
        cat(">>> starting job ", jobi, "/", length(jobs), ": ", if (is.null(job_get(job, "varnamein"))) "<varnamein not given>" else job_get(job, "varnamein"),
            " (setup = \"", job_get(job, "setup"), "\"", if (!is.null(job_get(job, "model"))) paste0(", model = \"", job_get(job, "model"), "\""),
            ", mode = \"", job_get(job, "mode"), "\") from \"", job_get(job, "pathin"), "\" ...\n", sep="")
        child <- parallel::mcparallel(run_job_captured(jobi))
        pid <- as.character(child$pid)
        children[[pid]] <<- child
        child_jobi[pid] <<- jobi
    }
    for (i in seq_len(min(mc_cores, length(queue)))) start_next()
    while (length(children) > 0) {
        done <- parallel::mccollect(children, wait=F, timeout=1)
        for (pid in names(done)) {
            if (is.null(done[[pid]])) next # not finished yet
            res <- done[[pid]]
            cat(paste(res$out, collapse="\n"), "\n", sep="")
            res$out <- character(0) # printed already -- avoid a 2nd print from the final `cat()` loop below
            results[[child_jobi[[pid]]]] <- res
            children[[pid]] <- NULL
            child_jobi <- child_jobi[names(child_jobi) != pid]
            start_next()
        }
    }
    results
}

results <- if (mc_cores > 1) {
    run_parallel_streaming()
} else {
    lapply(seq_along(jobs), run_job_live) # `res$out` is already empty here -- printed live as it happened
}
for (res in results) if (length(res$out) > 0) cat(paste(res$out, collapse="\n"), "\n", sep="") # no-op for
                      # mc_cores > 1 (already streamed above, `res$out` cleared after); for mc_cores = 1 it
                      # was already empty too -- the `length()` guard avoids `cat()` still emitting a blank
                      # line for an empty `res$out` (`paste(character(0), collapse="\n")` is "", not absent)
errored <- Filter(function(r) identical(r$status, "error"), results)
if (length(errored) > 0) stop("job ", errored[[1]]$jobi, " failed: ", errored[[1]]$error)
not_done <- sapply(Filter(function(r) identical(r$status, "not_done"), results), "[[", "jobi")
skipped <- sapply(Filter(function(r) identical(r$status, "skipped"), results), "[[", "jobi")

if (length(not_done) > 0) {
    message("\n", length(not_done), "/", length(jobs), " job(s) skipped because of `do` = F: ", paste(not_done, collapse=", "))
}
if (length(skipped) > 0) {
    warning(length(skipped), "/", length(jobs), " job(s) skipped because no input files were found: ",
            paste(skipped, collapse=", "), call.=F, immediate.=T)
}

message("\n****************** post.r finish ******************")
