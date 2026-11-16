# r

# read post-processed model data of ~/scripts/r/post/post.r into `model` (+ `model_centered`, `model_cs`, `model_ma`)
# sourced by other scripts, e.g. ~/proj/carbon/paper_awi-esm/plot_awiesm.r, after its project data
# (e.g. ~/proj/carbon/scripts/read_data.r: `co2_cmip6` for co2_emis_compatible)
#
# needs: read_again, experiments, vars, modes, areas, tshift, cat, anom, ma_nyrs
#   vars: variable names; optionally with <model> as `<var>="<model>"`, e.g. c(temp2="echam6", "co2_flx_ocean"):
#         unnamed (or "") --> any <model> or none
# config:
#   post_paths   `pathout` of post.r, e.g. "/work/ab1095/a270073/post"; several allowed
#   post_setup   <setup>, e.g. "AWI-ESM-1-REcoM"
#   post_grid    [o] <grid>; several allowed, e.g. c("gn", "gr1") (e.g. raw on gn and cmorized on gr1); default: "gn"
# provides: labs, model, model_centered, model_cs, model_ma
# reads <post_paths>/<setup>/<mode>/<var>/<var>_year_<mode>[_<depth>][_<area>]_<setup>[_<model>]_<experiment>_<variant>_<grid>_<from>-<to>.nc
#   (post.r convention since 2026-11; old <mode>_<area>/ dirs are not read)
# todo: only annual data

message("\n*************** read_post.r: start ***************\n")

for (x in c("post_paths", "post_setup")) {
    if (!exists(x)) stop("set `", x, "` before sourcing read_post.r (see header)")
}
if (!exists("post_grid")) post_grid <- "gn"

# labs
labs <- list("abs"=list(temp2=eval(substitute(expression(paste("T"["2m"], " [°C]")))),
                        # sea ice area: siarean (select) and sic (fldint NH, i.e. sic*area)
                        siarean=eval(substitute(expression(paste("SIA"["NH"], " [10"^6, " km"^2, "]")))),
                        sic=eval(substitute(expression(paste("SIA"["NH"], " [10"^6, " km"^2, "]")))),
                        apr_tot=eval(substitute(expression(paste("P [mm day"^paste(-1), "]")))),
                        co2atm_ppm=eval(substitute(expression(paste("CO"["2,atm"], " [ppm]")))),
                        dco2atm_ppm=eval(substitute(expression(paste(partialdiff, ""[t], "CO"["2,atm"], " [ppm]")))),
                        pCO2s=eval(substitute(expression(paste(italic(p), "CO"["2,oce"], " [µatm]")))),
                        #dpCO2s=eval(substitute(expression(paste(Delta["o-a"], "pCO"["2"], " [µatm]")))), # recom2 default
                        dpCO2s=eval(substitute(expression(paste(Delta["oce-atm"], "pCO"["2"], " [µatm]")))), # recom2 default
                        #dpCO2s=eval(substitute(expression(paste(Delta["a-o"], "pCO"["2"], " [µatm]")))),
                        cflux=eval(substitute(expression(paste("F [PgC yr"^paste(-1), "]")))),
                        dcflux=eval(substitute(expression(paste(partialdiff, ""[t], "F [PgC yr"^paste(-1), "yr"^paste(-1), "]")))),
                        aCO2=eval(substitute(expression(paste("CO"["2,atm"], " [µatm]")))),
                        daCO2=eval(substitute(expression(paste(partialdiff, ""[t], "CO"["2,atm"], " [µatm yr"^paste(-1), "]")))),
                        co2_burden=eval(substitute(expression(paste("CO"["2,atm"], " [PgC]")))),
                        dco2_burden=eval(substitute(expression(paste(partialdiff, ""[t], "CO"["2,atm"], " [PgC yr"^paste(-1), "]")))),
                        co2_burden_ppm=eval(substitute(expression(paste("CO"["2,atm"], " [ppm]")))),
                        co2_flx_ocean=eval(substitute(expression(paste("F"[O], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                        co2_flx_land=eval(substitute(expression(paste("F"["L,nat"], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                        nbp=eval(substitute(expression(paste("F"[L], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                        co2_flx_land_ant=eval(substitute(expression(paste("F"["L,ant"], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                        co2_flx_nat=eval(substitute(expression(paste("F"["O+L,nat"], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                        co2_flx_anthro=eval(substitute(expression(paste("F"["L,ant+FF"], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                        co2_flux_corr=eval(substitute(expression(paste("F"[paste("CO"[2],",corr")], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                        co2_flx_emis=eval(substitute(expression(paste("F"[FF], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                        co2_flx_total1=eval(substitute(expression(paste("F"["total"], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                        pft="PFT cover of global land [%]",
                        bgc02=eval(substitute(expression(paste("DIC [mmolC m"^paste(-3), "]"))))),
             "abs_minus_pi"=list(temp2=eval(substitute(expression(paste(Delta, ""[PI], " T"["2m"], " [°C]")))),
                                 # sea ice area: siarean (select) and sic (fldint NH, i.e. sic*area)
                                 siarean=eval(substitute(expression(paste(Delta, ""[PI], " ", "SIA"["NH"], " [10"^6, " km"^2, "]")))),
                                 sic=eval(substitute(expression(paste(Delta, ""[PI], " ", "SIA"["NH"], " [10"^6, " km"^2, "]")))),
                                 co2atm_ppm=eval(substitute(expression(paste(Delta, ""[PI], " CO"["2,atm"], " [ppm]")))),
                                 pCO2s=eval(substitute(expression(paste(Delta, ""[PI], italic(p), "CO"["2,oce"], " [µatm]")))),
                                 dpCO2s=eval(substitute(expression(paste(Delta, ""[PI], Delta["oce-atm"], "pCO"["2"], " [µatm]")))),
                                 cflux=eval(substitute(expression(paste(Delta, ""[PI], " F [PgC yr"^paste(-1), "]")))),
                                 aCO2=eval(substitute(expression(paste(Delta, ""[PI], " CO"["2,atm"], " [µatm]")))),
                                 co2_burden=eval(substitute(expression(paste(Delta, ""[PI], " CO"["2,atm"], " [PgC]")))),
                                 co2_burden_ppm=eval(substitute(expression(paste(Delta, ""[PI], " CO"["2,atm"], " [ppm]")))),
                                 co2_flx_ocean=eval(substitute(expression(paste(Delta, ""[PI], " F"[O], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                 co2_flx_land=eval(substitute(expression(paste(Delta, ""[PI], " F"["L,nat"], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                 nbp=eval(substitute(expression(paste(Delta, ""[PI], " F"[L], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                 co2_flx_land_ant=eval(substitute(expression(paste(Delta, ""[PI], " F"["L,nat"], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                 co2_flx_nat=eval(substitute(expression(paste(Delta, ""[PI], " F"["O+L,nat"], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                 co2_flx_anthro=eval(substitute(expression(paste(Delta, ""[PI], " F"["L,ant+FF"], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                 co2_flux_corr=eval(substitute(expression(paste(Delta, ""[PI], " F"[paste("CO"[2],",corr")], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                 co2_flx_emis=eval(substitute(expression(paste(Delta, ""[PI], " E"[FF], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                 co2_flx_total1=eval(substitute(expression(paste(Delta, ""[PI], " F"["total"], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                 bgc02=eval(substitute(expression(paste(Delta, ""[PI], " DIC [mmolC m"^paste(-3), "]"))))),
             "abs_minus_ctrl"=list(co2atm_ppm=eval(substitute(expression(paste(Delta, ""[CTRL], " CO"["2,atm"], " [ppm]")))),
                                   # sea ice area: siarean (select) and sic (fldint NH, i.e. sic*area)
                                   siarean=eval(substitute(expression(paste(Delta, ""[CTRL], " ", "SIA"["NH"], " [10"^6, " km"^2, "]")))),
                                   sic=eval(substitute(expression(paste(Delta, ""[CTRL], " ", "SIA"["NH"], " [10"^6, " km"^2, "]")))),
                                   cflux=eval(substitute(expression(paste(Delta, ""[CTRL], " F [PgC yr"^paste(-1), "]")))),
                                   aCO2=eval(substitute(expression(paste(Delta, ""[CTRL], " CO"["2,atm"], " [µatm]")))),
                                   co2_burden=eval(substitute(expression(paste(Delta, ""[CTRL], " CO"["2,atm"], " [PgC]")))),
                                   co2_burden_ppm=eval(substitute(expression(paste(Delta, ""[CTRL], " CO"["2,atm"], " [ppm]")))),
                                   co2_flx_ocean=eval(substitute(expression(paste(Delta, ""[CTRL], " F"[O], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                   co2_flx_land=eval(substitute(expression(paste(Delta, ""[CTRL], " F"["L,nat"], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                   nbp=eval(substitute(expression(paste(Delta, ""[CTRL], " F"[L], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                   co2_flx_land_ant=eval(substitute(expression(paste(Delta, ""[CTRL], " F"["L,ant"], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                   co2_flx_nat=eval(substitute(expression(paste(Delta, ""[CTRL], " F"["O+L,nat"], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                   co2_flx_anthro=eval(substitute(expression(paste(Delta, ""[CTRL], " F"["L,ant+FF"], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                   co2_flux_corr=eval(substitute(expression(paste(Delta, ""[CTRL], " F"[paste("CO"[2],",corr")], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                   co2_flx_emis=eval(substitute(expression(paste(Delta, ""[CTRL], " E"[FF], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                   co2_flx_total1=eval(substitute(expression(paste(Delta, ""[CTRL], " F"["total"], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                   bgc02=eval(substitute(expression(paste(Delta, ""[CTRL], " DIC [mmolC m"^paste(-3), "]"))))),
             "abs_minus_y1"=list(temp2=eval(substitute(expression(paste(Delta, ""[y1], " T"["2m"], " [°C]")))),
                                 # sea ice area: siarean (select) and sic (fldint NH, i.e. sic*area)
                                 siarean=eval(substitute(expression(paste(Delta, ""[y1], " ", "SIA"["NH"], " [10"^6, " km"^2, "]")))),
                                 sic=eval(substitute(expression(paste(Delta, ""[y1], " ", "SIA"["NH"], " [10"^6, " km"^2, "]")))),
                                 co2atm_ppm=eval(substitute(expression(paste(Delta, ""[y1], " CO"["2,atm"], " [ppm]")))),
                                 pCO2s=eval(substitute(expression(paste(Delta, ""[y1], italic(p), "CO"["2,oce"], " [µatm]")))),
                                 dpCO2s=eval(substitute(expression(paste(Delta, ""[y1], Delta["oce-atm"], "pCO"["2"], " [µatm]")))),
                                 cflux=eval(substitute(expression(paste(Delta, ""[y1], " F [PgC yr"^paste(-1), "]")))),
                                 aCO2=eval(substitute(expression(paste(Delta, ""[y1], " CO"["2,atm"], " [µatm]")))),
                                 co2_burden=eval(substitute(expression(paste(Delta, ""[y1], " CO"["2,atm"], " [PgC]")))),
                                 co2_burden_ppm=eval(substitute(expression(paste(Delta, ""[y1], " CO"["2,atm"], " [ppm]")))),
                                 co2_flx_ocean=eval(substitute(expression(paste(Delta, ""[y1], " F"[O], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                 co2_flx_land=eval(substitute(expression(paste(Delta, ""[y1], " F"["L,nat"], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                 nbp=eval(substitute(expression(paste(Delta, ""[y1], " F"[L], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                 co2_flx_land_ant=eval(substitute(expression(paste(Delta, ""[y1], " F"["L,nat"], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                 co2_flx_nat=eval(substitute(expression(paste(Delta, ""[y1], " F"["O+L,nat"], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                 co2_flx_anthro=eval(substitute(expression(paste(Delta, ""[y1], " F"["L,ant+FF"], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                 co2_flux_corr=eval(substitute(expression(paste(Delta, ""[y1], " F"[paste("CO"[2],",corr")], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                 co2_flx_emis=eval(substitute(expression(paste(Delta, ""[y1], " E"[FF], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                 co2_flx_total1=eval(substitute(expression(paste(Delta, ""[y1], " F"["total"], " [PgC yr"^paste(-1), "] (>0 into atm)")))),
                                 bgc02=eval(substitute(expression(paste(Delta, ""[y1], " DIC [mmolC m"^paste(-3), "]"))))),
             "abs_minus_gcb"=list(cflux=eval(substitute(expression(paste(Delta, ""[GCB], " F [PgC yr"^paste(-1), "]"))))),
             "ma"=list(temp2=eval(substitute(expression(paste(bar("T"["2m"])^paste(ma, "a"), " [°C]")), list(ma=ma_nyrs))),
                       # sea ice area: siarean (select) and sic (fldint NH, i.e. sic*area)
                       siarean=eval(substitute(expression(paste(bar("SIA"["NH"])^paste(ma, "a"), " [10"^6, " km"^2, "]")), list(ma=ma_nyrs))),
                       sic=eval(substitute(expression(paste(bar("SIA"["NH"])^paste(ma, "a"), " [10"^6, " km"^2, "]")), list(ma=ma_nyrs))),
                       apr_tot=eval(substitute(expression(paste(bar("P")^paste(ma, "a"), " [mm day"^paste(-1), "]")), list(ma=ma_nyrs))),
                       co2atm_ppm=eval(substitute(expression(paste(bar("CO"["2,atm"])^paste(ma, "a"), " [ppm]")), list(ma=ma_nyrs))),
                       dco2atm_ppm=eval(substitute(expression(paste(bar(paste(partialdiff, ""[t], "CO"["2,atm"]))^paste(ma, "a"), " [ppm]")), list(ma=ma_nyrs))),
                       pCO2s=eval(substitute(expression(paste(bar(paste(italic(p), "CO"["2,oce"]))^paste(ma, "a"), " [µatm]")), list(ma=ma_nyrs))),
                       dpCO2s=eval(substitute(expression(paste(bar(paste(Delta["oce-atm"], "pCO"["2"]))^paste(ma, "a"), " [µatm]")), list(ma=ma_nyrs))),
                       cflux=eval(substitute(expression(paste(bar("F")^paste(ma, "a"), " [PgC yr"^paste(-1), "]")), list(ma=ma_nyrs))),
                       aCO2=eval(substitute(expression(paste(bar("CO"["2,atm"])^paste(ma, "a"), " [µatm]")), list(ma=ma_nyrs))),
                       daCO2=eval(substitute(expression(paste(bar(paste(partialdiff, ""[t], "CO"["2,atm"]))^paste(ma, "a"), " [µatm yr"^paste(-1), "]")), list(ma=ma_nyrs))),
                       co2_burden=eval(substitute(expression(paste(bar("CO"["2,atm"])^paste(ma, "a"), " [PgC]")), list(ma=ma_nyrs))),
                       dco2_burden=eval(substitute(expression(paste(bar(paste(partialdiff, ""[t], "CO"["2,atm"]))^paste(ma, "a"), " [PgC yr"^paste(-1), "]")), list(ma=ma_nyrs))),
                       co2_burden_ppm=eval(substitute(expression(paste(bar("CO"["2,atm"])^paste(ma, "a"), " [ppm]")), list(ma=ma_nyrs))),
                       co2_flx_ocean=eval(substitute(expression(paste(bar("F"[O])^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                       co2_flx_land=eval(substitute(expression(paste(bar("F"["L,nat"])^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                       nbp=eval(substitute(expression(paste(bar("F"[L])^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                       co2_flx_land_ant=eval(substitute(expression(paste(bar("F"["L,ant"])^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                       co2_flx_nat=eval(substitute(expression(paste(bar("F"["O+L,nat"])^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                       co2_flx_anthro=eval(substitute(expression(paste(bar("F"["L,ant+FF"])^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                       co2_flux_corr=eval(substitute(expression(paste(bar("F"[paste("CO"[2],",corr")])^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                       co2_flx_emis=eval(substitute(expression(paste(bar("F"[FF])^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                       co2_flx_total1=eval(substitute(expression(paste(bar("F"["total"])^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                       pft=eval(substitute(expression(paste(bar("PFT")^paste(ma, "a"), " cover of global land [%]")), list(ma=ma_nyrs))),
                       bgc02=eval(substitute(expression(paste(bar("DIC")^paste(ma, "a"), " [mmolC m"^paste(-3), "]")), list(ma=ma_nyrs)))),
             "ma_minus_pi"=list(temp2=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], " T"["2m"]))^paste(ma, "a"), " [°C]")), list(ma=ma_nyrs))),
                                # sea ice area: siarean (select) and sic (fldint NH, i.e. sic*area)
                                siarean=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], " ", "SIA"["NH"]))^paste(ma, "a"), " [10"^6, " km"^2, "]")), list(ma=ma_nyrs))),
                                sic=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], " ", "SIA"["NH"]))^paste(ma, "a"), " [10"^6, " km"^2, "]")), list(ma=ma_nyrs))),
                                apr_tot=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], " P"))^paste(ma, "a"), " [mm day"^paste(-1), "]")), list(ma=ma_nyrs))),
                                co2atm_ppm=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], " CO"["2,atm"]))^paste(ma, "a"), " [ppm]")), list(ma=ma_nyrs))),
                                dco2atm_ppm=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], " ", partialdiff, ""[t], "CO"["2,atm"]))^paste(ma, "a"), " [ppm]")), list(ma=ma_nyrs))),
                                pCO2s=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], italic(p), "CO"["2,oce"]))^paste(ma, "a"), " [µatm]")), list(ma=ma_nyrs))),
                                dpCO2s=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], Delta["oce-atm"], "pCO"["2"]))^paste(ma, "a"), " [µatm]")), list(ma=ma_nyrs))),
                                cflux=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], " F"))^paste(ma, "a"), " [PgC yr"^paste(-1), "]")), list(ma=ma_nyrs))),
                                aCO2=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], " CO"["2,atm"]))^paste(ma, "a"), " [µatm]")), list(ma=ma_nyrs))),
                                daCO2=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], " ", partialdiff, ""[t], "CO"["2,atm"]))^paste(ma, "a"), " [µatm yr"^paste(-1), "]")), list(ma=ma_nyrs))),
                                co2_burden=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], " CO"["2,atm"]))^paste(ma, "a"), " [PgC]")), list(ma=ma_nyrs))),
                                dco2_burden=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], " ", partialdiff, ""[t], "CO"["2,atm"]))^paste(ma, "a"), " [PgC yr"^paste(-1), "]")), list(ma=ma_nyrs))),
                                co2_burden_ppm=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], " CO"["2,atm"]))^paste(ma, "a"), " [ppm]")), list(ma=ma_nyrs))),
                                co2_flx_ocean=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], " F"[O]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                co2_flx_land=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], " F"["L,nat"]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                nbp=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], " F"[L]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                co2_flx_land_ant=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], " F"["L,ant"]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                co2_flx_nat=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], " F"["O+L,nat"]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                co2_flx_anthro=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], " F"["L,ant+FF"]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                co2_flux_corr=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], " F"[paste("CO"[2],",corr")]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                co2_flx_emis=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], " F"[FF]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                co2_flx_total1=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], " F"["total"]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                pft=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], " PFT"))^paste(ma, "a"), " cover of global land [%]")), list(ma=ma_nyrs))),
                                bgc02=eval(substitute(expression(paste(bar(paste(Delta, ""[PI], " DIC"))^paste(ma, "a"), " [mmolC m"^paste(-3), "]")), list(ma=ma_nyrs)))),
             "ma_minus_ctrl"=list(temp2=eval(substitute(expression(paste(bar(paste(Delta, ""[CTRL], " T"["2m"]))^paste(ma, "a"), " [°C]")), list(ma=ma_nyrs))),
                                  # sea ice area: siarean (select) and sic (fldint NH, i.e. sic*area)
                                  siarean=eval(substitute(expression(paste(bar(paste(Delta, ""[CTRL], " ", "SIA"["NH"]))^paste(ma, "a"), " [10"^6, " km"^2, "]")), list(ma=ma_nyrs))),
                                  sic=eval(substitute(expression(paste(bar(paste(Delta, ""[CTRL], " ", "SIA"["NH"]))^paste(ma, "a"), " [10"^6, " km"^2, "]")), list(ma=ma_nyrs))),
                                  apr_tot=eval(substitute(expression(paste(bar(paste(Delta, ""[CTRL], " P"))^paste(ma, "a"), " [mm day"^paste(-1), "]")), list(ma=ma_nyrs))),
                                  co2atm_ppm=eval(substitute(expression(paste(bar(paste(Delta, ""[CTRL], " CO"["2,atm"]))^paste(ma, "a"), " [ppm]")), list(ma=ma_nyrs))),
                                  dco2atm_ppm=eval(substitute(expression(paste(bar(paste(Delta, ""[CTRL], " ", partialdiff, ""[t], "CO"["2,atm"]))^paste(ma, "a"), " [ppm]")), list(ma=ma_nyrs))),
                                  cflux=eval(substitute(expression(paste(bar(paste(Delta, ""[CTRL], " F"))^paste(ma, "a"), " [PgC yr"^paste(-1), "]")), list(ma=ma_nyrs))),
                                  aCO2=eval(substitute(expression(paste(bar(paste(Delta, ""[CTRL], " CO"["2,atm"]))^paste(ma, "a"), " [µatm]")), list(ma=ma_nyrs))),
                                  daCO2=eval(substitute(expression(paste(bar(paste(Delta, ""[CTRL], " ", partialdiff, ""[t], "CO"["2,atm"]))^paste(ma, "a"), " [µatm yr"^paste(-1), "]")), list(ma=ma_nyrs))),
                                  co2_burden=eval(substitute(expression(paste(bar(paste(Delta, ""[CTRL], " CO"["2,atm"]))^paste(ma, "a"), " [PgC]")), list(ma=ma_nyrs))),
                                  dco2_burden=eval(substitute(expression(paste(bar(paste(Delta, ""[CTRL], " ", partialdiff, ""[t], "CO"["2,atm"]))^paste(ma, "a"), " [PgC yr"^paste(-1), "]")), list(ma=ma_nyrs))),
                                  co2_burden_ppm=eval(substitute(expression(paste(bar(paste(Delta, ""[CTRL], " CO"["2,atm"]))^paste(ma, "a"), " [ppm]")), list(ma=ma_nyrs))),
                                  co2_flx_ocean=eval(substitute(expression(paste(bar(paste(Delta, ""[CTRL], " F"[O]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                  co2_flx_land=eval(substitute(expression(paste(bar(paste(Delta, ""[CTRL], " F"["L,nat"]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                  nbp=eval(substitute(expression(paste(bar(paste(Delta, ""[CTRL], " F"[L]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                  co2_flx_land_ant=eval(substitute(expression(paste(bar(paste(Delta, ""[CTRL], " F"["L,ant"]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                  co2_flx_nat=eval(substitute(expression(paste(bar(paste(Delta, ""[CTRL], " F"["O+L,nat"]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                  co2_flx_anthro=eval(substitute(expression(paste(bar(paste(Delta, ""[CTRL], " F"["L,ant+FF"]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                  co2_flux_corr=eval(substitute(expression(paste(bar(paste(Delta, ""[CTRL], " F"[paste("CO"[2],",corr")]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                  co2_flx_emis=eval(substitute(expression(paste(bar(paste(Delta, ""[CTRL], " F"[FF]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                  co2_flx_total1=eval(substitute(expression(paste(bar(paste(Delta, ""[CTRL], " F"["total"]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                  pft=eval(substitute(expression(paste(bar(paste(Delta, ""[CTRL], " PFT"))^paste(ma, "a"), " cover of global land [%]")), list(ma=ma_nyrs))),
                                  bgc02=eval(substitute(expression(paste(bar(paste(Delta, ""[CTRL], " DIC"))^paste(ma, "a"), " [mmolC m"^paste(-3), "]")), list(ma=ma_nyrs)))),
             "ma_minus_y1"=list(temp2=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], " T"["2m"]))^paste(ma, "a"), " [°C]")), list(ma=ma_nyrs))),
                                # sea ice area: siarean (select) and sic (fldint NH, i.e. sic*area)
                                siarean=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], " ", "SIA"["NH"]))^paste(ma, "a"), " [10"^6, " km"^2, "]")), list(ma=ma_nyrs))),
                                sic=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], " ", "SIA"["NH"]))^paste(ma, "a"), " [10"^6, " km"^2, "]")), list(ma=ma_nyrs))),
                                apr_tot=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], " P"))^paste(ma, "a"), " [mm day"^paste(-1), "]")), list(ma=ma_nyrs))),
                                co2atm_ppm=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], " CO"["2,atm"]))^paste(ma, "a"), " [ppm]")), list(ma=ma_nyrs))),
                                dco2atm_ppm=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], " ", partialdiff, ""[t], "CO"["2,atm"]))^paste(ma, "a"), " [ppm]")), list(ma=ma_nyrs))),
                                pCO2s=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], italic(p), "CO"["2,oce"]))^paste(ma, "a"), " [µatm]")), list(ma=ma_nyrs))),
                                dpCO2s=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], Delta["oce-atm"], "pCO"["2"]))^paste(ma, "a"), " [µatm]")), list(ma=ma_nyrs))), # o-a
                                cflux=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], " F"))^paste(ma, "a"), " [PgC yr"^paste(-1), "]")), list(ma=ma_nyrs))),
                                aCO2=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], " CO"["2,atm"]))^paste(ma, "a"), " [µatm]")), list(ma=ma_nyrs))),
                                daCO2=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], " ", partialdiff, ""[t], "CO"["2,atm"]))^paste(ma, "a"), " [µatm yr"^paste(-1), "]")), list(ma=ma_nyrs))),
                                co2_burden=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], " CO"["2,atm"]))^paste(ma, "a"), " [PgC]")), list(ma=ma_nyrs))),
                                dco2_burden=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], " ", partialdiff, ""[t], "CO"["2,atm"]))^paste(ma, "a"), " [PgC yr"^paste(-1), "]")), list(ma=ma_nyrs))),
                                co2_burden_ppm=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], " CO"["2,atm"]))^paste(ma, "a"), " [ppm]")), list(ma=ma_nyrs))),
                                co2_flx_ocean=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], " F"[O]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                co2_flx_land=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], " F"["L,nat"]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                nbp=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], " F"[L]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                co2_flx_land_ant=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], " F"["L,ant"]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                co2_flx_nat=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], " F"["O+L,nat"]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                co2_flx_anthro=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], " F"["L,ant+FF"]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                co2_flux_corr=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], " F"[paste("CO"[2],",corr")]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                co2_flx_emis=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], " F"[FF]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                co2_flx_total1=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], " F"["total"]))^paste(ma, "a"), " [PgC yr"^paste(-1), "] (>0 into atm)")), list(ma=ma_nyrs))),
                                pft=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], " PFT"))^paste(ma, "a"), " cover of global land [%]")), list(ma=ma_nyrs))),
                                bgc02=eval(substitute(expression(paste(bar(paste(Delta, ""[y1], " DIC"))^paste(ma, "a"), " [mmolC m"^paste(-3), "]")), list(ma=ma_nyrs)))),
             "cs"=list(co2atm_ppm=eval(substitute(expression(paste(Sigma, ""[t], " CO"["2,atm"], " [ppm]")))),
                       cflux=eval(substitute(expression(paste(Sigma, ""[t], " F [PgC]")))),
                       aCO2=eval(substitute(expression(paste(Sigma, ""[t], " CO"["2,atm"], " [µatm]")))),
                       co2_burden=eval(substitute(expression(paste(Sigma, ""[t], " CO"["2,atm"], " [PgC]")))),
                       co2_burden_ppm=eval(substitute(expression(paste(Sigma, ""[t], " CO"["2,atm"], " [ppm]")))),
                       co2_flx_ocean=eval(substitute(expression(paste(Sigma, ""[t], " F"[O], " [PgC] (>0 into atm)")))),
                       co2_flx_land=eval(substitute(expression(paste(Sigma, ""[t], " F"["L,nat"], " [PgC] (>0 into atm)")))),
                       nbp=eval(substitute(expression(paste(Sigma, ""[t], " F"[L], " [PgC] (>0 into atm)")))),
                       co2_flx_land_ant=eval(substitute(expression(paste(Sigma, ""[t], " F"["L,ant"], " [PgC] (>0 into atm)")))),
                       co2_flx_nat=eval(substitute(expression(paste(Sigma, ""[t], " F"["O+L,nat"], " [PgC] (>0 into atm)")))),
                       co2_flx_anthro=eval(substitute(expression(paste(Sigma, ""[t], " F"["L,ant+FF"], " [PgC] (>0 into atm)")))),
                       co2_flux_corr=eval(substitute(expression(paste(Sigma, ""[t], " F"[paste("CO"[2],",corr")], " [PgC] (>0 into atm)")))),
                       co2_flx_emis=eval(substitute(expression(paste(Sigma, ""[t], " E"[FF], " [PgC] (>0 into atm)")))),
                       co2_flx_total1=eval(substitute(expression(paste(Sigma, ""[t], " F"["total"], " [PgC] (>0 into atm)")))),
                       bgc02=eval(substitute(expression(paste(Sigma, ""[t], " DIC [mmolC m"^paste(-3), "]"))))),
             "cs_minus_pi"=list(co2atm_ppm=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[PI], " CO"["2,atm"], " [ppm]")))),
                                cflux=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[PI], " F [PgC]")))),
                                aCO2=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[PI], " CO"["2,atm"], " [µatm]")))),
                                co2_burden=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[PI], " CO"["2,atm"], " [PgC]")))),
                                co2_burden_ppm=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[PI], " CO"["2,atm"], " [ppm]")))),
                                co2_flx_ocean=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[PI], " F"[O], " [PgC] (>0 into atm)")))),
                                co2_flx_land=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[PI], " F"["L,nat"], " [PgC] (>0 into atm)")))),
                                nbp=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[PI], " F"[L], " [PgC] (>0 into atm)")))),
                                co2_flx_land_ant=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[PI], " F"["L,ant"], " [PgC] (>0 into atm)")))),
                                co2_flx_nat=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[PI], " F"["O+L,nat"], " [PgC] (>0 into atm)")))),
                                co2_flx_anthro=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[PI], " F"["L,ant+FF"], " [PgC] (>0 into atm)")))),
                                co2_flux_corr=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[PI], " F"[paste("CO"[2],",corr")], " [PgC] (>0 into atm)")))),
                                co2_flx_emis=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[PI], " E"[FF], " [PgC] (>0 into atm)")))),
                                co2_flx_total1=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[PI], " F"["total"], " [PgC] (>0 into atm)")))),
                                bgc02=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[PI], " DIC [mmolC m"^paste(-3), "]"))))),
             "cs_minus_ctrl"=list(co2atm_ppm=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[CTRL], " CO"["2,atm"], " [ppm]")))),
                                  cflux=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[CTRL], " F [PgC]")))),
                                  aCO2=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[CTRL], " CO"["2,atm"], " [µatm]")))),
                                  co2_burden=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[CTRL], " CO"["2,atm"], " [PgC]")))),
                                  co2_burden_ppm=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[CTRL], " CO"["2,atm"], " [ppm]")))),
                                  co2_flx_ocean=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[CTRL], " F"[O], " [PgC] (>0 into atm)")))),
                                  co2_flx_land=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[CTRL], " F"["L,nat"], " [PgC] (>0 into atm)")))),
                                  nbp=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[CTRL], " F"[L], " [PgC] (>0 into atm)")))),
                                  co2_flx_land_ant=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[CTRL], " F"["L,ant"], " [PgC] (>0 into atm)")))),
                                  co2_flx_nat=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[CTRL], " F"["O+L,nat"], " [PgC] (>0 into atm)")))),
                                  co2_flx_anthro=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[CTRL], " F"["L,ant+FF"], " [PgC] (>0 into atm)")))),
                                  co2_flux_corr=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[CTRL], " F"[paste("CO"[2],",corr")], " [PgC] (>0 into atm)")))),
                                  co2_flx_emis=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[CTRL], " E"[FF], " [PgC] (>0 into atm)")))),
                                  co2_flx_total1=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[CTRL], " F"["total"], " [PgC] (>0 into atm)")))),
                                  bgc02=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[CTRL], " DIC [mmolC m"^paste(-3), "]"))))),
             "cs_minus_gcb"=list(cflux=eval(substitute(expression(paste(Sigma, ""[t], " ", Delta, ""[GCB], " F [PgC]")))))
             )

if (read_again) { # read again

    # load model
    # `vars`: names = variables and values = <model>; unnamed: value = variable and any <model>
    varnames <- unname(vars)
    varmodels <- rep("", length(vars))
    if (!is.null(names(vars))) {
        inds <- which(nzchar(names(vars)))
        varnames[inds] <- names(vars)[inds]
        varmodels[inds] <- unname(vars)[inds]
    }
    message("\nread model ...")
    model <- vector("list", length=length(experiments))
    names(model) <- experiments
    li_experiment <- list()
    for (expi in seq_along(model)) {
        li_varname <- vector("list", length=length(varnames))
        names(li_varname) <- varnames
        for (vari in seq_along(varnames)) {

            li_mode <- vector("list", length=length(modes))
            names(li_mode) <- modes
            for (modei in seq_along(modes)) {

                # do not load potentially large select data
                if (modes[modei] == "select" && !any(varnames[vari] == c("aCO2", "siarean"))) { # add small (e.g. already area-integrated) select vars here
                    next # modei
                }

                li_area <- vector("list", length=length(areas))
                names(li_area) <- areas
                for (areai in seq_along(areas)) {

                    # ~/scripts/r/post/post.r fout convention:
                    # <pathout>/<setup>/<mode>/<varnameout>/<varnameout>_<dtin>_<mode>[_<depth>][_<area>]_<setup>[_<model>]_<experiment>_<variant>_<grid>_<from>-<to>.nc
                    # here: <dtin> = "year" (post.r `save_fout_an`); <area> only for an area other than "global"
                    area_tag <- if (areas[areai] != "global") paste0("_", areas[areai]) else ""
                    model_name <- if (nzchar(varmodels[vari])) varmodels[vari] else "[^_]+" # any model or none
                    experiment <- experiments[expi]
                    variant <- "r1i1p1f1"
                    if (grepl("_i[0-9]+$", experiment)) { # member
                        variant <- paste0("r1i", sub(".*_i([0-9]+)$", "\\1", experiment), "p1f1")
                        experiment <- sub("_i[0-9]+$", "", experiment)
                    }
                    paths <- paste0(post_paths, "/", post_setup, "/", modes[modei], "/", varnames[vari])
                    grid_pattern <- paste0("(", paste(post_grid, collapse="|"), ")") # one or several grids
                    pattern_tail <- paste0("_", post_setup, "(_", model_name, ")?_", experiment, "_", variant, "_", grid_pattern, "_[0-9]+-[0-9]+\\.nc$")
                    # depth: post.r: <level> with "," --> "-" or "idx"<levidx>; old: e.g. "0m", "int0-100m"
                    depth_pattern <- "(_(int|idx)?[0-9.]+(-[0-9.]+)*m?)?"
                    pattern <- paste0("^", varnames[vari], "_year_", modes[modei], depth_pattern, area_tag, pattern_tail)
                    fsin <- list.files(paths, pattern=pattern, full.names=T)
                    if (length(fsin) == 0) {
                        if (F) message("found zero files with pattern \"", pattern, "\" ...")
                    } else {
                        if (length(fsin) > 1) { # select post file with longest time period
                            tmp <- strsplit(fsin, "_")
                            tmp <- sapply(tmp, tail, 1) # "2686-2936.nc" "1950-3000.nc" "1850.nc"
                            tmp <- tools::file_path_sans_ext(tmp)
                            tmp <- strsplit(tmp, "-")
                            tmp <- lapply(tmp, as.numeric)
                            for (fi in seq_along(tmp)) {
                                if (length(tmp[[fi]]) == 1) { # i.e. one year only, e.g. 1850
                                    tmp[[fi]][2] <- tmp[[fi]][1]
                                }
                            }
                            # try 1/2: exact years
                            #inds <- which(sapply(tmp, "[", 1) == from & sapply(tmp, "[", 2) == to)
                            #if (length(inds) > 1) {
                            #    message("there are ", length(inds), " identical files:\n",
                            #            paste(paste0("   ", fsin[inds]), collapse="\n"), "\n",
                            #            "--> continue with 1st one ...")
                            #    inds <- inds[1]
                            #} else if (length(inds) == 0) {
                                # try 2/2: cover maximum range
                                message("found files cover different ranges:\n",
                                        paste(paste0("   ", fsin), collapse="\n"))
                                inds <- list(which(sapply(tmp, "[[", 1) == min(sapply(tmp, "[[", 1))), # not `which.min/max` since those
                                             which(sapply(tmp, "[[", 2) == max(sapply(tmp, "[[", 2)))) # only return the 1st true val
                                inds_unique <- unique(unlist(inds))
                                for (fi in inds_unique) {
                                    if (!is.na(match(inds_unique[fi], inds[[1]])) &&
                                        !is.na(match(inds_unique[fi], inds[[2]]))) {
                                        inds <- inds_unique[fi]
                                        message("--> continue with longest range file ", fi, ":\n   ", fsin[inds], " ...")
                                        break
                                    }
                                }
                                if (length(inds) != 1) { # one file starts earlier but another extents further
                                    message("one file starts earlier but another extents further. sort manually")
                                    stop("update")
                                    if (grepl("piControl", experiments[expi])) {
                                        inds <- c(which(sapply(tmp, "[", 1) == 2686), which(sapply(tmp, "[", 2) == 2936))
                                        if (length(inds) != 2) {
                                            inds <- c(which(sapply(tmp, "[", 1) == 2686), which(sapply(tmp, "[", 2) == 2850))
                                            if (length(inds) != 2) {
                                                stop("asd")
                                            }
                                        }
                                    }
                                }
                            #}
                            if (length(inds) != 1) stop("this should not happen")
                            fsin <- fsin[inds]
                        } # if more than 1 post file
                        for (fi in seq_along(fsin)) {
                            message("expi ", expi, ": ", experiments[expi], ": load ", fsin[fi], " ...")
                            nc <- nc_open(fsin[fi])
                            ncatts <- suppressWarnings(ncdf4::ncatt_get(nc, varnames[vari])) # suppress warnings due to ncdf4 partial matching issue
                            units <- ncatts$units
                            if (is.null(units)) units <- NA
                            tmp <- list(file=fsin[fi],
                                        varname=varnames[vari],
                                        experiment=unname(experiments[expi]),
                                        experiment_label=names(experiments)[expi],
                                        area=areas[areai],
                                        time=cdo_showtimestamp(nc$filename),
                                        data=ncvar_get(nc, varnames[vari]),
                                        units=units)

                            # variable specific
                            if (length(dim(tmp$data)) == 2) {
                                message("transpose ", varnames[vari])
                                # (depth,time) --> (time,depth)
                                # (lat,time) --> (time,lat)
                                tmp$data <- base::t(tmp$data)
                            }
                            if (length(dim(tmp$data)) >= 3) {
                                stop("implement")
                            }

                            if (any(names(nc$dim) == "lon")) {
                                tmp$lon <- as.vector(nc$dim$lon$vals)
                            }
                            if (any(names(nc$dim) == "lat")) {
                                tmp$lat <- as.vector(nc$dim$lat$vals)
                            }
                            if (any(names(nc$dim) == "depth")) {
                                tmp$depth <- abs(as.vector(nc$dim$depth$vals))/1e3 # negative --> positive depth; m --> km
                            }

                            if (varnames[vari] == "pft_area_box") {
                                inds <- which(substr(names(ncatts), 1, 3) == "pft")
                                if (length(inds) == 0) stop("there should be `pft*` attribute names of variable ", varnames[vari])
                                pfts <- unlist(ncatts[inds])
                                pfts <- strsplit(pfts, ";")
                                pfts <- sapply(pfts, "[", 1)
                                pfts <- strsplit(pfts, "name=")
                                pfts <- sapply(pfts, "[", 2)
                                pftind <- which(dim(tmp$data) == length(pfts))
                                if (length(pftind) != 1) stop("this should only happen if the time dim is of same length as n pfts")
                                dimnames(tmp$data)[[pftind]] <- pfts
                                tmp$pftind <- pftind
                                tmp$pft <- pfts
                                tmp$nland <- ncatts$slm_nland
                                tmp$arealand <- ncatts$slm_arealand
                                tmp$cols <- c("tropical broadleaf evergreen"="#173c00",
                                              "tropical broadleaf deciduous"="#10a350",
                                              "extra-tropical evergreen"="#173c00",
                                              "extra-tropical deciduous"="#10a350",
                                              "raingreen shrubs"="#0f8387",
                                              "deciduous shrubs"="#27c6b2",
                                              "C3 grass"="#44ef47",
                                              "C4 grass"="#66bb6a",
                                              "C3 pasture"="#b5b91b",
                                              "C4 pasture"="#faf368",
                                              "C3 crops"="#ffb660",
                                              "C4 crops"="#ed6130",
                                              "glacier"="#90a4ae",
                                              "bare land (=1-veg_ratio_max)"="#6d4c41")
                                tmp$ltys <- rep(1, times=length(pfts))
                            } # variable specific

                            li_area[[areai]] <- tmp
                        }
                    }
                } # for areai
                inds <- which(sapply(li_area, is.null))
                if (length(inds) > 0) li_area <- li_area[-inds]
                if (length(li_area) > 0) li_mode[[modei]] <- li_area
            } # for modei
            inds <- which(sapply(li_mode, is.null))
            if (length(inds) > 0) li_mode <- li_mode[-inds]
            if (length(li_mode) > 0) li_varname[[vari]] <- li_mode
        } # for vari
        inds <- which(sapply(li_varname, is.null))
        if (length(inds) > 0) li_varname <- li_varname[-inds]
        if (length(li_varname) > 0) model[[expi]] <- li_varname
    } # for expi

    # apply tshift
    if (!is.null(tshift)) {
        message("\ntshift ...")
        for (tshifti in seq_along(tshift)) {
            ind <- which(names(model) == names(tshift)[tshifti])
            if (length(ind) > 0) {
                if (length(ind) > 1) stop("same experiment was loaded more than once. this should not happen")
                echo <- T
                for (vari in seq_along(model[[ind]])) {
                    for (modei in seq_along(model[[ind]][[vari]])) {
                        for (areai in seq_along(model[[ind]][[vari]][[modei]])) {
                            tmp <- model[[ind]][[vari]][[modei]][[areai]][["time"]]
                            if (!is.null(tmp)) {
                                if (echo) {
                                    message("shift ", names(tshift)[tshifti], " time ", tmp[1], " to ", tmp[length(tmp)], " by ", tshift[tshifti], " years ...")
                                }
                                tmp <- as.POSIXlt(tmp)
                                tmp$year <- tmp$year + tshift[tshifti]
                                tmp <- as.POSIXct(tmp)
                                if (echo) {
                                    message("--> ", tmp[1], " to ", tmp[length(tmp)])
                                    echo <- F # only print once
                                }
                                model[[ind]][[vari]][[modei]][[areai]][["time_shifted"]] <- tmp
                                #print(str(model[[ind]][[vari]][[modei]][[areai]],1))
                            }
                        }
                    }
                }
            }
        }
    } # if(!is.null(tshift)

    # add further variables
    message("\nadd further variables")
    for (expi in seq_along(model)) {

        # co2_burden in ppm
        if (!any(is.na(match(c("co2_burden"), names(model[[expi]]))))) {
            li_mode <- vector("list", length=length(modes))
            names(li_mode) <- modes
            for (modei in seq_along(modes)) {
                li_area <- vector("list", length=length(areas))
                names(li_area) <- areas
                for (areai in seq_along(areas)) {
                    if (!is.null(model[[expi]]$co2_burden[[modes[modei]]][[areas[areai]]])) {
                        tmp <- model[[expi]]$co2_burden[[modes[modei]]][[areas[areai]]]$data
                        if (names(model[[expi]]$co2_burden[modes[modei]]) == "fldint") {
                            if (model[[expi]]$co2_burden[[modes[modei]]][[areas[areai]]]$units == "ppm") {
                                # nothing to do
                            } else if (model[[expi]]$co2_burden[[modes[modei]]][[areas[areai]]]$units == "kg m-2") { # (actually kgCO2) --> convert to ppm
                                tmp <- tmp * 0.272912 / 1e12 / 2.124 # CO2 -> C; kg -> Pg; PgC -> ppm; 2.124: Tab. 1 Friedlingstein et al. 2025
                            } else {
                                stop("implement unit")
                            }
                        } else {
                            stop("implement mode")
                        }
                        li_area[[areai]] <- list(file=NA, experiment=names(model)[expi], varname="co2_burden_ppm", area=names(li_area)[areai],
                                                 time=model[[expi]]$co2_burden[[modes[modei]]][[areas[areai]]]$time,
                                                 data=tmp,
                                                 units="ppm")
                    }
                } # for areai
                inds <- which(sapply(li_area, is.null))
                if (length(inds) > 0) li_area <- li_area[-inds]
                if (length(li_area) > 0) li_mode[[modei]] <- li_area
            } # for modei
            inds <- which(sapply(li_mode, is.null))
            if (length(inds) > 0) li_mode <- li_mode[-inds]
            if (length(li_mode) > 0) {
                model[[expi]][[length(model[[expi]])+1]] <- li_mode
                names(model[[expi]])[length(model[[expi]])] <- "co2_burden_ppm"
            }
        }

        # add co2_flx_land_ant
        if (!any(is.na(match(c("co2_flx_lcc", "co2_flx_harvest"), names(model[[expi]]))))) {
            li_mode <- vector("list", length=length(modes))
            names(li_mode) <- modes
            for (modei in seq_along(modes)) {
                li_area <- vector("list", length=length(areas))
                names(li_area) <- areas
                for (areai in seq_along(areas)) {
                    if (!is.null(model[[expi]]$co2_flx_lcc[[modes[modei]]][[areas[areai]]]) && !is.null(model[[expi]]$co2_flx_harvest[[modes[modei]]][[areas[areai]]])) {
                        time <- base::Reduce(intersect, list(model[[expi]]$co2_flx_lcc[[modes[modei]]][[areas[areai]]]$time, model[[expi]]$co2_flx_harvest[[modes[modei]]][[areas[areai]]]$time))
                        if (length(time) > 0) {
                            inds1 <- which(model[[expi]]$co2_flx_lcc[[modes[modei]]][[areas[areai]]]$time >= min(time, na.rm=T) | is.na(model[[expi]]$co2_flx_lcc[[modes[modei]]][[areas[areai]]]$time) &
                                           model[[expi]]$co2_flx_lcc[[modes[modei]]][[areas[areai]]]$time <= max(time, na.rm=T) | is.na(model[[expi]]$co2_flx_lcc[[modes[modei]]][[areas[areai]]]$time))
                            if (length(inds1) == 0) stop("this should not happen")
                            inds2 <- which(model[[expi]]$co2_flx_harvest[[modes[modei]]][[areas[areai]]]$time >= min(time, na.rm=T) | is.na(model[[expi]]$co2_flx_harvest[[modes[modei]]][[areas[areai]]]$time) &
                                           model[[expi]]$co2_flx_harvest[[modes[modei]]][[areas[areai]]]$time <= max(time, na.rm=T) | is.na(model[[expi]]$co2_flx_harvest[[modes[modei]]][[areas[areai]]]$time))
                            if (length(inds2) == 0) stop("this should not happen")
                            li_area[[areai]] <- list(file=NA, experiment=names(model)[expi], varname="co2_flx_land_ant", area=names(li_area)[areai],
                                                     time=model[[expi]]$co2_flx_lcc[[modes[modei]]][[areas[areai]]]$time[inds1],
                                                     data=as.array(model[[expi]]$co2_flx_lcc[[modes[modei]]][[areas[areai]]]$data[inds1] +
                                                                   model[[expi]]$co2_flx_harvest[[modes[modei]]][[areas[areai]]]$data[inds2]),
                                                     units=model[[expi]]$co2_flx_lcc[[modes[modei]]][[areas[areai]]]$units)
                        }
                    }
                } # for areai
                inds <- which(sapply(li_area, is.null))
                if (length(inds) > 0) li_area <- li_area[-inds]
                if (length(li_area) > 0) li_mode[[modei]] <- li_area
            } # for modei
            inds <- which(sapply(li_mode, is.null))
            if (length(inds) > 0) li_mode <- li_mode[-inds]
            if (length(li_mode) > 0) {
                model[[expi]][[length(model[[expi]])+1]] <- li_mode
                names(model[[expi]])[length(model[[expi]])] <- "co2_flx_land_ant"
            }
        }

        # add nbp = netAtmosLandCO2Flux
        if (!any(is.na(match(c("co2_flx_land", "co2_flx_land_ant"), names(model[[expi]]))))) {
            li_mode <- vector("list", length=length(modes))
            names(li_mode) <- modes
            for (modei in seq_along(modes)) {
                li_area <- vector("list", length=length(areas))
                names(li_area) <- areas
                for (areai in seq_along(areas)) {
                    if (!is.null(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]) && !is.null(model[[expi]]$co2_flx_land_ant[[modes[modei]]][[areas[areai]]])) {
                        time <- base::Reduce(intersect, list(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time, model[[expi]]$co2_flx_land_ant[[modes[modei]]][[areas[areai]]]$time))
                        if (length(time) > 0) {
                            inds1 <- which(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time >= min(time, na.rm=T) | is.na(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time) &
                                           model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time <= max(time, na.rm=T) | is.na(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time))
                            if (length(inds1) == 0) stop("this should not happen")
                            inds2 <- which(model[[expi]]$co2_flx_land_ant[[modes[modei]]][[areas[areai]]]$time >= min(time, na.rm=T) | is.na(model[[expi]]$co2_flx_land_ant[[modes[modei]]][[areas[areai]]]$time) &
                                           model[[expi]]$co2_flx_land_ant[[modes[modei]]][[areas[areai]]]$time <= max(time, na.rm=T) | is.na(model[[expi]]$co2_flx_land_ant[[modes[modei]]][[areas[areai]]]$time))
                            if (length(inds2) == 0) stop("this should not happen")
                            li_area[[areai]] <- list(file=NA, experiment=names(model)[expi], varname="nbp", area=names(li_area)[areai],
                                                     time=model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time[inds1],
                                                     data=as.array(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$data[inds1] +
                                                                   model[[expi]]$co2_flx_land_ant[[modes[modei]]][[areas[areai]]]$data[inds2]),
                                                     units=model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$units)
                        }
                    }
                } # for areai
                inds <- which(sapply(li_area, is.null))
                if (length(inds) > 0) li_area <- li_area[-inds]
                if (length(li_area) > 0) li_mode[[modei]] <- li_area
            } # for modei
            inds <- which(sapply(li_mode, is.null))
            if (length(inds) > 0) li_mode <- li_mode[-inds]
            if (length(li_mode) > 0) {
                model[[expi]][[length(model[[expi]])+1]] <- li_mode
                names(model[[expi]])[length(model[[expi]])] <- "nbp"
            }
        }

        # add F_land_ocean
        if (!any(is.na(match(c("co2_flx_land", "co2_flx_ocean"), names(model[[expi]]))))) {
            li_mode <- vector("list", length=length(modes))
            names(li_mode) <- modes
            for (modei in seq_along(modes)) {
                li_area <- vector("list", length=length(areas))
                names(li_area) <- areas
                for (areai in seq_along(areas)) {
                    if (!is.null(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]) && !is.null(model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]])) {
                        time <- base::Reduce(intersect, list(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time, model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$time))
                        if (length(time) > 0) {
                            inds1 <- which(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time >= min(time, na.rm=T) | is.na(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time) &
                                           model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time <= max(time, na.rm=T) | is.na(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time))
                            if (length(inds1) == 0) stop("this should not happen")
                            inds2 <- which(model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$time >= min(time, na.rm=T) | is.na(model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$time) &
                                           model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$time <= max(time, na.rm=T) | is.na(model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$time))
                            if (length(inds2) == 0) stop("this should not happen")
                            li_area[[areai]] <- list(file=NA, experiment=names(model)[expi], varname="F_land_ocean", area=names(li_area)[areai],
                                                     time=model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time[inds1],
                                                     data=as.array(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$data[inds1] +
                                                                   model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$data[inds2]),
                                                     units=model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$units)
                        }
                    }
                } # for areai
                inds <- which(sapply(li_area, is.null))
                if (length(inds) > 0) li_area <- li_area[-inds]
                if (length(li_area) > 0) li_mode[[modei]] <- li_area
            } # for modei
            inds <- which(sapply(li_mode, is.null))
            if (length(inds) > 0) li_mode <- li_mode[-inds]
            if (length(li_mode) > 0) {
                model[[expi]][[length(model[[expi]])+1]] <- li_mode
                names(model[[expi]])[length(model[[expi]])] <- "F_land_ocean"
            }
        }

        # add co2_flx_total
        if (!any(is.na(match(c("co2_flx_land", "co2_flx_ocean", "co2_flx_anthro"), names(model[[expi]]))))) {
            li_mode <- vector("list", length=length(modes))
            names(li_mode) <- modes
            for (modei in seq_along(modes)) {
                li_area <- vector("list", length=length(areas))
                names(li_area) <- areas
                for (areai in seq_along(areas)) {
                    if (!is.null(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]) && !is.null(model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]) &&
                        !is.null(model[[expi]]$co2_flx_anthro[[modes[modei]]][[areas[areai]]])) {
                        time <- base::Reduce(intersect, list(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time,
                                                             model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$time,
                                                             model[[expi]]$co2_flx_anthro[[modes[modei]]][[areas[areai]]]$time))
                        if (length(time) > 0) {
                            inds1 <- which(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time >= min(time, na.rm=T) | is.na(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time) &
                                           model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time <= max(time, na.rm=T) | is.na(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time))
                            if (length(inds1) == 0) stop("this should not happen")
                            inds2 <- which(model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$time >= min(time, na.rm=T) | is.na(model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$time) &
                                           model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$time <= max(time, na.rm=T) | is.na(model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$time))
                            if (length(inds2) == 0) stop("this should not happen")
                            inds3 <- which(model[[expi]]$co2_flx_anthro[[modes[modei]]][[areas[areai]]]$time >= min(time, na.rm=T) | is.na(model[[expi]]$co2_flx_anthro[[modes[modei]]][[areas[areai]]]$time) &
                                           model[[expi]]$co2_flx_anthro[[modes[modei]]][[areas[areai]]]$time <= max(time, na.rm=T) | is.na(model[[expi]]$co2_flx_anthro[[modes[modei]]][[areas[areai]]]$time))
                            if (length(inds3) == 0) stop("this should not happen")
                            li_area[[areai]] <- list(file=NA, experiment=names(model)[expi], varname="co2_flx_total", area=names(li_area)[areai],
                                                     time=model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time[inds1],
                                                     data=as.array(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$data[inds1] +
                                                                   model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$data[inds2] +
                                                                   model[[expi]]$co2_flx_anthro[[modes[modei]]][[areas[areai]]]$data[inds3]),
                                                     units=model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$units)
                        }
                    }
                } # for areai
                inds <- which(sapply(li_area, is.null))
                if (length(inds) > 0) li_area <- li_area[-inds]
                if (length(li_area) > 0) li_mode[[modei]] <- li_area
            } # for modei
            inds <- which(sapply(li_mode, is.null))
            if (length(inds) > 0) li_mode <- li_mode[-inds]
            if (length(li_mode) > 0) {
                model[[expi]][[length(model[[expi]])+1]] <- li_mode
                names(model[[expi]])[length(model[[expi]])] <- "co2_flx_total"
            }
        } # co2_flx_total

        # add co2_flx_total1
        if (!any(is.na(match(c("co2_flx_land", "co2_flx_ocean", "co2_flx_anthro", "co2_flux_corr"), names(model[[expi]]))))) {
            li_mode <- vector("list", length=length(modes))
            names(li_mode) <- modes
            for (modei in seq_along(modes)) {
                li_area <- vector("list", length=length(areas))
                names(li_area) <- areas
                for (areai in seq_along(areas)) {
                    if (!is.null(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]) && !is.null(model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]) &&
                        !is.null(model[[expi]]$co2_flx_anthro[[modes[modei]]][[areas[areai]]]) && !is.null(model[[expi]]$co2_flux_corr[[modes[modei]]][[areas[areai]]])) {
                        time <- base::Reduce(intersect, list(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time, model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$time,
                                                             model[[expi]]$co2_flx_anthro[[modes[modei]]][[areas[areai]]]$time, model[[expi]]$co2_flux_corr[[modes[modei]]][[areas[areai]]]$time))
                        if (length(time) > 0) {
                            inds1 <- which(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time >= min(time, na.rm=T) | is.na(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time) &
                                           model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time <= max(time, na.rm=T) | is.na(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time))
                            if (length(inds1) == 0) stop("this should not happen")
                            inds2 <- which(model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$time >= min(time, na.rm=T) | is.na(model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$time) &
                                           model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$time <= max(time, na.rm=T) | is.na(model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$time))
                            if (length(inds2) == 0) stop("this should not happen")
                            inds3 <- which(model[[expi]]$co2_flx_anthro[[modes[modei]]][[areas[areai]]]$time >= min(time, na.rm=T) | is.na(model[[expi]]$co2_flx_anthro[[modes[modei]]][[areas[areai]]]$time) &
                                           model[[expi]]$co2_flx_anthro[[modes[modei]]][[areas[areai]]]$time <= max(time, na.rm=T) | is.na(model[[expi]]$co2_flx_anthro[[modes[modei]]][[areas[areai]]]$time))
                            if (length(inds3) == 0) stop("this should not happen")
                            inds4 <- which(model[[expi]]$co2_flux_corr[[modes[modei]]][[areas[areai]]]$time >= min(time, na.rm=T) | is.na(model[[expi]]$co2_flux_corr[[modes[modei]]][[areas[areai]]]$time) &
                                           model[[expi]]$co2_flux_corr[[modes[modei]]][[areas[areai]]]$time <= max(time, na.rm=T) | is.na(model[[expi]]$co2_flux_corr[[modes[modei]]][[areas[areai]]]$time))
                            if (length(inds4) == 0) stop("this should not happen")
                            li_area[[areai]] <- list(file=NA, experiment=names(model)[expi], varname="co2_flx_total1", area=names(li_area)[areai],
                                                     time=model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$time[inds1],
                                                     data=as.array(model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$data[inds1] +
                                                                   model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$data[inds2] +
                                                                   model[[expi]]$co2_flx_anthro[[modes[modei]]][[areas[areai]]]$data[inds3] +
                                                                   model[[expi]]$co2_flux_corr[[modes[modei]]][[areas[areai]]]$data[inds4]),
                                                     units=model[[expi]]$co2_flx_land[[modes[modei]]][[areas[areai]]]$units)
                        }
                    }
                } # for areai
                inds <- which(sapply(li_area, is.null))
                if (length(inds) > 0) li_area <- li_area[-inds]
                if (length(li_area) > 0) li_mode[[modei]] <- li_area
            } # for modei
            inds <- which(sapply(li_mode, is.null))
            if (length(inds) > 0) li_mode <- li_mode[-inds]
            if (length(li_mode) > 0) {
                model[[expi]][[length(model[[expi]])+1]] <- li_mode
                names(model[[expi]])[length(model[[expi]])] <- "co2_flx_total1"
            }
        } # co2_flx_total1

        # add co2_emis_compatible
        if (exists("co2_cmip6") && # from read_data.r
            !any(is.na(match(c("nbp", "co2_flx_ocean"), names(model[[expi]]))))) {

            # find corresponding cmip6 forcing
            co2_cmip6_ind <- NULL
            #message("experiment = ", names(model)[expi])
            sspcharind <- gregexpr("ssp", names(model)[expi])[[1]]
            if (any(sspcharind != -1)) { # e.g. "esm-hist_and_esm-ssp585_and_esm-ssp534os2"
                sspcharind <- sspcharind[length(sspcharind)] # take last
                sspxyz <- substr(names(model)[expi], sspcharind, sspcharind+5) # e.g. "ssp534"
                co2_cmip6_ind <- grep(sspxyz, names(co2_cmip6))
                if (length(co2_cmip6_ind) != 1) stop("this should not happen")

            } else { # no ssp in experiment name
                histcharind <- gregexpr("hist", names(model)[expi])[[1]]
                if (any(histcharind != -1)) { # e.g. "esm-hist"
                    co2_cmip6_ind <- grep("hist", names(co2_cmip6))
                    if (length(co2_cmip6_ind) != 1) stop("this should not happen")
                }
            }

            if (is.null(co2_cmip6_ind)) {
                #message("--> co2_cmip6_ind = NULL")
            } else if (!is.null(co2_cmip6_ind)) {
                message("--> expi ", expi, " ", names(model)[expi],": calc co2_emis_compatible from cmip6 forcing ", names(co2_cmip6)[co2_cmip6_ind], " ...")
                li_mode <- vector("list", length=length(modes))
                names(li_mode) <- modes
                for (modei in seq_along(modes)) {
                    li_area <- vector("list", length=length(areas))
                    names(li_area) <- areas
                    for (areai in seq_along(areas)) {
                        if (!is.null(model[[expi]]$nbp[[modes[modei]]][[areas[areai]]]) &&
                            !is.null(model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]])) {
                            years <- as.integer(base::Reduce(intersect,
                                                             lapply(list(co2_cmip6[[co2_cmip6_ind]]$time,
                                                                         model[[expi]]$nbp[[modes[modei]]][[areas[areai]]]$time,
                                                                         model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$time),
                                                                    format, "%Y")))
                            if (length(years) > 0) {
                                inds1 <- which(as.integer(format(co2_cmip6[[co2_cmip6_ind]]$time, "%Y")) >= min(years, na.rm=T) &
                                               as.integer(format(co2_cmip6[[co2_cmip6_ind]]$time, "%Y")) <= max(years, na.rm=T))
                                if (length(inds1) == 0) stop("this should not happen")
                                message("co2_cmip6 ", names(co2_cmip6)[co2_cmip6_ind], " from ", paste(format(range(co2_cmip6[[co2_cmip6_ind]]$time[inds1]), "%Y-%m-%d"), collapse=" to "))
                                inds2 <- which(as.integer(format(model[[expi]]$nbp[[modes[modei]]][[areas[areai]]]$time, "%Y")) >= min(years, na.rm=T) | is.na(model[[expi]]$nbp[[modes[modei]]][[areas[areai]]]$time) &
                                               as.integer(format(model[[expi]]$nbp[[modes[modei]]][[areas[areai]]]$time, "%Y")) <= max(years, na.rm=T) | is.na(model[[expi]]$nbp[[modes[modei]]][[areas[areai]]]$time))
                                if (length(inds2) == 0) stop("this should not happen")
                                message("model ", names(model)[expi], " nbp from ", paste(format(range(model[[expi]]$nbp[[modes[modei]]][[areas[areai]]]$time[inds2]), "%Y-%m-%d"), collapse=" to "))
                                inds3 <- which(as.integer(format(model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$time, "%Y")) >= min(years, na.rm=T) | is.na(model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$time) &
                                               as.integer(format(model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$time, "%Y")) <= max(years, na.rm=T) | is.na(model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$time))
                                if (length(inds3) == 0) stop("this should not happen")
                                message("model ", names(model)[expi], " co2_flx_ocean from ", paste(format(range(model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$time[inds3]), "%Y-%m-%d"), collapse=" to "))
                                li_area[[areai]] <- list(file=NA, experiment=names(model)[expi], varname="co2_emis_compatible", area=names(li_area)[areai],
                                                         time=model[[expi]]$nbp[[modes[modei]]][[areas[areai]]]$time[inds2],
                                                         data=as.array(co2_cmip6[[co2_cmip6_ind]]$dco2_kgCO2_per_s[inds1] +        # kgCO2 s-1
                                                                       model[[expi]]$nbp[[modes[modei]]][[areas[areai]]]$data[inds2]*-1 + # kgCO2 s-1
                                                                       model[[expi]]$co2_flx_ocean[[modes[modei]]][[areas[areai]]]$data[inds3]*-1),       # kgCO2 s-1
                                                         units=model[[expi]]$nbp[[modes[modei]]][[areas[areai]]]$units)
                            }
                        }
                    } # for areai
                    inds <- which(sapply(li_area, is.null))
                    if (length(inds) > 0) li_area <- li_area[-inds]
                    if (length(li_area) > 0) li_mode[[modei]] <- li_area
                } # for modei
                inds <- which(sapply(li_mode, is.null))
                if (length(inds) > 0) li_mode <- li_mode[-inds]
                if (length(li_mode) > 0) {
                    model[[expi]][[length(model[[expi]])+1]] <- li_mode
                    names(model[[expi]])[length(model[[expi]])] <- "co2_emis_compatible"
                }
            } # if !is.null(co2_cmip6_ind)

        } # co2_emis_compatible

        # last!!!
        # calc diff = \partial_t = d<variable>
        for (vari in seq_along(model[[expi]])) {
            li_mode <- vector("list", length=length(modes))
            names(li_mode) <- modes
            for (modei in seq_along(modes)) {
                li_area <- vector("list", length=length(areas))
                names(li_area) <- areas
                for (areai in seq_along(areas)) {
                    if (!is.null(model[[expi]][[vari]][[modes[modei]]][[areas[areai]]])) {
                        if (length(dim(model[[expi]][[vari]][[modes[modei]]][[areas[areai]]]$data)) == 1) {
                            tmp <- as.array(c(NA, base::diff(model[[expi]][[vari]][[modes[modei]]][[areas[areai]]]$data)))
                        } else if (length(dim(model[[expi]][[vari]][[modes[modei]]][[areas[areai]]]$data)) == 2) {
                            if (!any(search() == "package:abind")) library(abind)
                            tmp <- t(abind::abind(rep(NA, times=dim(model[[expi]][[vari]][[modes[modei]]][[areas[areai]]]$data)[2]),
                                                  t(apply(model[[expi]][[vari]][[modes[modei]]][[areas[areai]]]$data, 2, base::diff))))
                        } else {
                            stop("implement")
                        }
                        varname <- paste0("d", names(model[[expi]])[vari])
                        tmp2 <- model[[expi]][[vari]][[modes[modei]]][[areas[areai]]] # placeholder
                        tmp2$file <- NA
                        tmp2$varname <- varname
                        tmp2$data <- tmp
                        li_area[[areai]] <- tmp2
                    }
                } # for areai
                inds <- which(sapply(li_area, is.null))
                if (length(inds) > 0) li_area <- li_area[-inds]
                if (length(li_area) > 0) li_mode[[modei]] <- li_area
            } # for modei
            inds <- which(sapply(li_mode, is.null))
            if (length(inds) > 0) li_mode <- li_mode[-inds]
            if (length(li_mode) > 0) {
                model[[expi]][[length(model[[expi]])+1]] <- li_mode
                names(model[[expi]])[length(model[[expi]])] <- varname
            }
        } # for vari

    } # for expi
    # finished add further variables


    # unit conversion
    message("\nconvert units")
    for (expi in seq_along(model)) {
        for (vari in seq_along(model[[expi]])) {
            for (modei in seq_along(model[[expi]][[vari]])) {
                for (areai in seq_along(model[[expi]][[vari]][[modei]])) {
                    if (!is.null(model[[expi]][[vari]][[modei]][[areai]])) {
                        units <- model[[expi]][[vari]][[modei]][[areai]]$units
                        if (units == "kg m-2") { # kgCO2
                            if (any(names(model[[expi]])[vari] == c("co2_burden", "dco2_burden")) && names(model[[expi]][[vari]])[modei] == "fldint") { # kgCO2
                                model[[expi]][[vari]][[modei]][[areai]]$data <- model[[expi]][[vari]][[modei]][[areai]]$data * 0.272912 / 1e12 # CO2 -> C; kg -> Pg
                                model[[expi]][[vari]][[modei]][[areai]]$units_old <- model[[expi]][[vari]][[modei]][[areai]]$units
                                model[[expi]][[vari]][[modei]][[areai]]$units <- "PgC"
                            } else {
                                stop("implement")
                            }
                        } else if (units == "kg m-2 s-1") { # kgCO2 s-1
                            # echam default: >0: into atm
                            if (grepl("(co2_fl|co2_emis|F_|nbp)", names(model[[expi]])[vari]) && names(model[[expi]][[vari]])[modei] == "fldint") {
                                if (F) message("convert ", names(model[[expi]])[vari], " units ", units, " by * 365.25 * 86400 * 0.272912 / 1e12")
                                model[[expi]][[vari]][[modei]][[areai]]$data <- model[[expi]][[vari]][[modei]][[areai]]$data * 365.25 * 86400 * 0.272912 / 1e12 # s-1 -> yr-1; CO2 -> C; kg -> Pg
                                model[[expi]][[vari]][[modei]][[areai]]$units_old <- model[[expi]][[vari]][[modei]][[areai]]$units
                                model[[expi]][[vari]][[modei]][[areai]]$units <- "PgC yr-1"
                            } else {
                                stop("implement")
                            }
                        } else if (units == "K") {
                            if (names(model[[expi]][[vari]])[modei] == "fldmean") {
                                model[[expi]][[vari]][[modei]][[areai]]$data <- model[[expi]][[vari]][[modei]][[areai]]$data - 273.15 # K -> °C
                                model[[expi]][[vari]][[modei]][[areai]]$units_old <- model[[expi]][[vari]][[modei]][[areai]]$units
                                model[[expi]][[vari]][[modei]][[areai]]$units <- "°C"
                            } else {
                                stop("implemente")
                            }
                        } else if (units == "m2") {
                            if (grepl("pft_area_box", names(model[[expi]])[vari]) && names(model[[expi]][[vari]])[modei] == "fldsum") {
                                #if (names(model[[expi]])[vari] == "dpft_area_box") stop("asd")
                                model[[expi]][[vari]][[modei]][[areai]]$data <- model[[expi]][[vari]][[modei]][[areai]]$data / model[[expi]][[vari]][[modei]][[areai]]$arealand * 100 # percent of global land area
                                model[[expi]][[vari]][[modei]][[areai]]$units_old <- model[[expi]][[vari]][[modei]][[areai]]$units
                                model[[expi]][[vari]][[modei]][[areai]]$units <- "% of land area"
                            } else {
                                stop("implement")
                            }
                        } else if (units == "mmolC") {
                            if (grepl("bgc02", names(model[[expi]])[vari]) && names(model[[expi]][[vari]])[modei] == "fldint") { # depthint and fldint bgc02
                                model[[expi]][[vari]][[modei]][[areai]]$data <- model[[expi]][[vari]][[modei]][[areai]]$data / 1000 * 12.0107 / 1e15 # mmol -> mol; molC -> gC; g -> Pg
                                model[[expi]][[vari]][[modei]][[areai]]$units_old <- model[[expi]][[vari]][[modei]][[areai]]$units
                                model[[expi]][[vari]][[modei]][[areai]]$units <- "PgC"
                            } else {
                                stop("implement")
                            }
                        } else if (units == "mmolC/d") {
                            if (grepl("CO2f", names(model[[expi]])[vari]) && names(model[[expi]][[vari]])[modei] == "fldint") {
                                model[[expi]][[vari]][[modei]][[areai]]$data <- model[[expi]][[vari]][[modei]][[areai]]$data / 1000 * 12.0107 / 1e15 *365.25 * -1 # mmol -> mol; molC -> gC; g -> Pg; d-1 -> yr-1; >0: uptake -> <0: uptake
                                model[[expi]][[vari]][[modei]][[areai]]$units_old <- model[[expi]][[vari]][[modei]][[areai]]$units
                                model[[expi]][[vari]][[modei]][[areai]]$units <- "PgC"
                            } else {
                                stop("implement")
                            }
                        } else if (units == "ppm" && any(names(model[[expi]])[vari] == c("co2_burden", "dco2_burden")) &&
                                   names(model[[expi]][[vari]])[modei] == "fldint") { # post.r co2_burden files: ppm
                            model[[expi]][[vari]][[modei]][[areai]]$data <- model[[expi]][[vari]][[modei]][[areai]]$data * 2.124 # ppm -> PgC
                            model[[expi]][[vari]][[modei]][[areai]]$units_old <- model[[expi]][[vari]][[modei]][[areai]]$units
                            model[[expi]][[vari]][[modei]][[areai]]$units <- "PgC"
                        } else if (any(units == c("uatm", "µatm"))) {
                            if (F && grepl("dpCO2s", names(model[[expi]])[vari]) && names(model[[expi]][[vari]])[modei] == "fldmean") { # dpCO2
                                # convert recoms oce - atm (<0: uptake) --> atm - oce (>0: uptake)
                                model[[expi]][[vari]][[modei]][[areai]]$data <- model[[expi]][[vari]][[modei]][[areai]]$data *-1
                            }
                        } else if (units == "1") { # empty units string from old recom output, e.g. bgc02: ""
                            if (names(model[[expi]][[vari]])[modei] == "fldmean") {
                                if (any(names(model[[expi]])[vari] == c("bgc02", "dbgc02"))) {
                                    model[[expi]][[vari]][[modei]][[areai]]$units <- "mmol m-3"
                                } else {
                                    stop("asd")
                                }
                            } else if (names(model[[expi]][[vari]])[modei] == "fldint") {
                                if (any(names(model[[expi]])[vari] == c("bgc02", "dbgc02"))) {
                                    model[[expi]][[vari]][[modei]][[areai]]$units <- "mmol m-1"
                                } else {
                                    stop("asd")
                                }
                            } else {
                                stop("implement mode")
                            }
                        } else if (any(units == c("degC", "mm day-1", "mmolC m-3", "ppm", "1e6 km2"))) { # rest: nothing to do yet
                            if (T) message("do not convert ", names(model[[expi]])[vari], " ", names(model[[expi]][[vari]])[modei], " units ", units)
                        } else {
                            stop("implement units ", units)
                        }
                    }
                }
            }
        }
    }
    # finished convert units


    # concatenate
    if (!is.null(cat)) {
        message("\ncat ...")
        for (cati in seq_along(cat)) {
            setup1ind <- which(names(model) == cat[[cati]][[1]][1])
            if (length(setup1ind) != 1) stop("found cat cati ", cati, " setup 1 = ", cat[[cati]][[1]][1], " ", length(setup1ind), " times. must be 1")
            if (is.null(model[[setup1ind]])) stop("cat cati ", cati, " setup 1 = ", cat[[cati]][[1]][1], " has no data loaded. ignore and continue ...")
            #next # cati
            setup2ind <- which(names(model) == cat[[cati]][[2]][1])
            if (length(setup2ind) != 1) stop("found cat cati ", cati, " setup 2 = ", cat[[cati]][[2]][1], " ", length(setup2ind), " times. must be 1")
            if (is.null(model[[setup2ind]])) stop("cat cati ", cati, " setup 2 = ", cat[[cati]][[2]][1], " has no data loaded. ignore and continue ...")
            #next # cati

            li_varname <- vector("list", length=length(model[[setup1ind]]))
            names(li_varname) <- names(model[[setup1ind]])
            experiment <- paste0(names(model)[setup1ind], "_and_", names(model)[setup2ind])
            for (vari in seq_along(li_varname)) {
                varname <- names(li_varname)[vari]
                li_mode <- vector("list", length=length(model[[setup1ind]][[vari]]))
                names(li_mode) <- names(model[[setup1ind]][[vari]])
                for (modei in seq_along(li_mode)) {
                    mode <- names(li_mode)[modei]
                    li_area <- vector("list", length=length(model[[setup1ind]][[vari]][[modei]]))
                    names(li_area) <- names(model[[setup1ind]][[vari]][[modei]])
                    for (areai in seq_along(li_area)) {
                        area <- names(li_area)[areai]
                        setup1 <- model[[setup1ind]][[varname]][[mode]][[area]]
                        setup2 <- model[[setup2ind]][[varname]][[mode]][[area]]
                        if (!is.null(setup1) && !is.null(setup2)) {
                            if (anyNA(setup1$time)) stop("not implemented")
                            if (anyNA(setup2$time)) stop("not implemented")
                            inds1 <- which(format(setup1$time, "%Y") >= cat[[cati]][[1]][2] & format(setup1$time, "%Y") <= cat[[cati]][[1]][3])
                            inds2 <- which(format(setup2$time, "%Y") >= cat[[cati]][[2]][2] & format(setup2$time, "%Y") <= cat[[cati]][[2]][3])
                            message("cat cati:", cati, " ",
                                    cat[[cati]][[1]][1], "(n=", length(inds1), " from ", format(min(setup1$time[inds1]), "%Y-%m-%d"), " to ", format(max(setup1$time[inds1]), "%Y-%m-%d"), ") and ",
                                    cat[[cati]][[2]][1], "(n=", length(inds2), " from ", format(min(setup2$time[inds2]), "%Y-%m-%d"), " to ", format(max(setup2$time[inds2]), "%Y-%m-%d"), ") n=",
                                    length(inds1) + length(inds2), " vari:",
                                    vari, " ", varname, " modei:", modei, " ", mode, " areai:", areai, " ", area)
                            if (length(inds1) == 0) stop("found zero inds for setup 1")
                            if (length(inds2) == 0) stop("found zero inds for setup 2")

                            #if (vari == 4 && cat[[cati]][[2]][1] == "esm-ssp585_and_esm-ssp534os2") stop("asd")

                            cat2 <- setup1 # just placeholder
                            cat2$file <- NA
                            cat2$experiment <- experiment

                            # check for gap in years to cat
                            #gap_days <- as.difftime(min(setup2$time[inds2]) - max(setup1$time[inds1]), units="day") # e.g. 2014-01-31 to 2015-07-16 = 530.5 days
                            gap_years <- as.integer(format(min(setup2$time[inds2]), "%Y")) - as.integer(format(max(setup1$time[inds1]), "%Y"))
                            if (gap_years == 1) { # default
                                cat2$time <- c(setup1$time[inds1], setup2$time[inds2])
                                if (length(dim(setup1$data)) == 1) { # vector
                                    cat2$data <- as.array(c(setup1$data[inds1], setup2$data[inds2]))
                                } else if (length(dim(setup1$data)) == 2) { # 2d-array
                                    if (!any(search() == "package:abind")) library(abind)
                                    cat2$data <- abind::abind(setup1$data[inds1,], setup2$data[inds2,], along=1)
                                } else {
                                    stop("implement")
                                }
                            } else { # if gap_years != 1
                                message("gap_years = ", gap_years, " --> longer than one year")
                                if (gap_years == 2) {
                                    if (cat[[cati]][[2]][1] == "esm-ssp534os2" && grepl("^(co2_|dco2_|nbp|dnbp|F_land_ocean|dF_land_ocean)", varname)) { # special: broken 2040 _co2 stream data esm-ssp534os2 and derived vars
                                        message("special: broken 2040 _co2 stream data esm-ssp534os2")
                                        year2040 <- as.POSIXlt(setup2$time[inds2[1]])
                                        year2040$year <- 2040L - 1900L
                                        year2040 <- as.POSIXct(year2040)
                                        cat2$time <- c(setup1$time[inds1], year2040, setup2$time[inds2])
                                        if (length(dim(setup1$data)) == 1) {
                                            cat2$data <- as.array(c(setup1$data[inds1], NA, setup2$data[inds2]))
                                        } else if (length(dim(setup1$data)) == 2) {
                                            if (!any(search() == "package:abind")) library(abind)
                                            cat2$data <- abind::abind(setup1$data[inds1,], rep(NA, times=dim(setup1$data)[1]), setup2$data[inds2,], along=1)
                                        } else {
                                            stop("implement")
                                        }
                                    } else {
                                        stop("implement special case")
                                    }
                                } else {
                                    stop("this gap_years is not implemented yet")
                                }
                            } # if gap_years == 1 or not
                            li_area[[areai]] <- cat2

                        } # if both hist and ssp have data
                    } # for areai
                    inds <- which(sapply(li_area, is.null))
                    if (length(inds) > 0) li_area <- li_area[-inds]
                    if (length(li_area) > 0) li_mode[[modei]] <- li_area
                } # for modei
                inds <- which(sapply(li_mode, is.null))
                if (length(inds) > 0) li_mode <- li_mode[-inds]
                if (length(li_mode) > 0) li_varname[[vari]] <- li_mode
            } # for vari
            inds <- which(sapply(li_varname, is.null))
            if (length(inds) > 0) li_varname <- li_varname[-inds]
            if (length(li_varname) > 0) {
                model[[length(model)+1]] <- li_varname
                names(model)[length(model)] <- experiment
            }
        } # for cati
    } # !is.null(cat)


    # calc drift = range of diff of linear temporal trend
    message("\ncalc drift")
    for (expi in seq_along(model)) {
        for (vari in seq_along(model[[expi]])) {
            for (modei in seq_along(model[[expi]][[vari]])) {
                for (areai in seq_along(model[[expi]][[vari]][[modei]])) {
                    if (!is.null(model[[expi]][[vari]][[modei]][[areai]])) {
                        y <- model[[expi]][[vari]][[modei]][[areai]]$data
                        if (length(dim(y)) != 1) { # not vector
                            if (F) message("not implemented")
                        } else {
                            inds <- which(!is.na(y))
                            if (length(inds) <= 3) {
                                message("too short")
                            } else {
                                x <- model[[expi]][[vari]][[modei]][[areai]]$time
                                xx <- as.numeric(x)
                                lm <- stats::lm(y[inds] ~ xx[inds])
                                slope <- unname(lm$coefficients[2])
                                dt_day <- as.numeric(base::difftime(x[max(inds)], x[min(inds)], units="days")) # e.g. 59900 days from 1850-07-16 to 2014-07-16
                                drift <- slope*dt_day*86400 # = lm$fitted.values[length(inds)] - lm$fitted.values[1]
                                nyears <- diff(as.POSIXlt(x[c(min(inds), max(inds))])$year) + 1
                                drift_per_year <- drift/nyears
                                drift_per_decade <- drift_per_year*10
                                drift_per_century <- drift_per_decade*10
                                drift <- list(from=x[min(inds)], to=x[max(inds)],
                                              slope_per_second=slope, dt_day=dt_day, nyears=nyears,
                                              drift=drift, drift_per_year=drift_per_year,
                                              drift_per_decade=drift_per_decade, drift_per_century=drift_per_century)
                                model[[expi]][[vari]][[modei]][[areai]]$drift <- drift
                            } # if ts is long enough to compute linear temporal trend
                        } # if 1D or not
                    }
                }
            }
        }
    }
    # finished calc drift


    # anom
    if (!is.null(anom)) {
        message("\nanom ...")
        for (anomi in seq_along(anom)) {

            setup1ind <- which(names(model) == anom[[anomi]][[1]][1])
            if (length(setup1ind) != 1) stop("found anom anomi ", anomi, " setup 1 = ", anom[[anomi]][[1]][1], " ", length(setup1ind), " times. must be 1")
            setup2ind <- which(names(model) == anom[[anomi]][[2]][1])
            if (length(setup2ind) != 1) stop("found anom anomi ", anomi, " setup 2 = ", anom[[anomi]][[2]][1], " ", length(setup2ind), " times. must be 1")

            li_varname <- vector("list", length=length(model[[setup1ind]]))
            names(li_varname) <- names(model[[setup1ind]])
            echo <- T
            for (vari in seq_along(li_varname)) {
                varname <- names(li_varname)[vari]
                li_mode <- vector("list", length=length(model[[setup1ind]][[vari]]))
                names(li_mode) <- names(model[[setup1ind]][[vari]])
                for (modei in seq_along(li_mode)) {
                    mode <- names(li_mode)[modei]
                    li_area <- vector("list", length=length(model[[setup1ind]][[vari]][[modei]]))
                    names(li_area) <- names(model[[setup1ind]][[vari]][[modei]])
                    for (areai in seq_along(li_area)) {
                        area <- names(li_area)[areai]
                        setup1 <- model[[setup1ind]][[varname]][[mode]][[area]]
                        setup2 <- model[[setup2ind]][[varname]][[mode]][[area]]
                        if (!is.null(setup1) && !is.null(setup2)) {
                            if (anyNA(setup1$time)) stop("not implemented")
                            if (anyNA(setup2$time)) stop("not implemented")
                            inds1 <- which(format(setup1$time, "%Y") >= anom[[anomi]][[1]][2] & format(setup1$time, "%Y") <= anom[[anomi]][[1]][3])
                            inds2 <- which(format(setup2$time, "%Y") >= anom[[anomi]][[2]][2] & format(setup2$time, "%Y") <= anom[[anomi]][[2]][3])
                            experiment <- paste0(names(model)[setup1ind], "_minus_", names(model)[setup2ind])
                            if (echo) {
                                message("anom anomi:", anomi, " ",
                                        anom[[anomi]][[1]][1], "(n=", length(inds1), " from ", format(min(setup1$time[inds1]), "%Y-%m-%d"), " to ", format(max(setup1$time[inds1]), "%Y-%m-%d"), ") minus ",
                                        anom[[anomi]][[2]][1], "(n=", length(inds2), " from ", format(min(setup2$time[inds2]), "%Y-%m-%d"), " to ", format(max(setup2$time[inds2]), "%Y-%m-%d"), ") vari:",
                                        vari, " ", varname, " modei:", modei, " ", mode, " areai:", areai, " ", area)
                                echo <- F
                            }
                            if (length(inds1) == 0) stop("found zero inds for setup 1")
                            if (length(inds2) == 0) stop("found zero inds for setup 2")
                            if (length(inds1) != length(inds2)) {
                                if (length(inds2) == 1) { # setup1(all years) minus setup2(one particular year)
                                    inds2 <- rep(inds2, times=length(inds1)) # repeat same year
                                    experiment <- paste0(experiment, "_", anom[[anomi]][[2]][2]) # "setup1_minus_setup2_YYYY"
                                } else {
                                    stop("implement")
                                }
                            }

                            #if (vari == 4 && anom[[anomi]][[2]][1] == "esm-ssp585_and_esm-ssp534os2") stop("asd")

                            anom2 <- setup1 # just placeholder
                            anom2$file <- NA
                            anom2$experiment <- experiment

                            anom2$time <- setup1$time[inds1]
                            if (length(dim(setup1$data)) == 1) { # vector
                                anom2$data <- as.array(setup1$data[inds1] - setup2$data[inds2])
                            } else if (length(dim(setup1$data)) == 2) { # 2d-array
                                anom2$data <- setup1$data[inds1,] - setup2$data[inds2,]
                            } else {
                                stop("implement")
                            }

                            li_area[[areai]] <- anom2

                        } # if both hist and ssp have data
                    } # for areai
                    inds <- which(sapply(li_area, is.null))
                    if (length(inds) > 0) li_area <- li_area[-inds]
                    if (length(li_area) > 0) li_mode[[modei]] <- li_area
                } # for modei
                inds <- which(sapply(li_mode, is.null))
                if (length(inds) > 0) li_mode <- li_mode[-inds]
                if (length(li_mode) > 0) li_varname[[vari]] <- li_mode
            } # for vari
            inds <- which(sapply(li_varname, is.null))
            if (length(inds) > 0) li_varname <- li_varname[-inds]
            if (length(li_varname) > 0) {
                model[[length(model)+1]] <- li_varname
                names(model)[length(model)] <- experiment
            }
        } # for anomi
    } # !is.null(anom)


    message("\ncalc sd")
    for (expi in seq_along(model)) {
        for (vari in seq_along(model[[expi]])) {
            for (modei in seq_along(model[[expi]][[vari]])) {
                for (areai in seq_along(model[[expi]][[vari]][[modei]])) {
                    if (!is.null(model[[expi]][[vari]][[modei]][[areai]])) {
                        if (length(dim(model[[expi]][[vari]][[modei]][[areai]]$data)) == 1) {
                            sd <- stats::sd(model[[expi]][[vari]][[modei]][[areai]]$data, na.rm=T) # scalar
                        } else if (length(dim(model[[expi]][[vari]][[modei]][[areai]]$data)) == 2) {
                            if (dim(model[[expi]][[vari]][[modei]][[areai]]$data)[1] != length(model[[expi]][[vari]][[modei]][[areai]]$time)) stop("asd")
                            sd <- apply(model[[expi]][[vari]][[modei]][[areai]]$data, 2, stats::sd, na.rm=T) # length of dim 2
                            sd <- t(replicate(sd, n=dim(model[[expi]][[vari]][[modei]][[areai]]$data)[1])) # (ntime,ndim2)
                        } else {
                            stop("implement")
                        }
                        model[[expi]][[vari]][[modei]][[areai]]$data_msd <- model[[expi]][[vari]][[modei]][[areai]]$data - sd
                        model[[expi]][[vari]][[modei]][[areai]]$data_psd <- model[[expi]][[vari]][[modei]][[areai]]$data + sd
                    }
                }
            }
        }
    }


    message("\ncalc centered")
    model_centered <- model
    for (expi in seq_along(model)) {
        for (vari in seq_along(model[[expi]])) {
            for (modei in seq_along(model[[expi]][[vari]])) {
                for (areai in seq_along(model[[expi]][[vari]][[modei]])) {
                    if (!is.null(model[[expi]][[vari]][[modei]][[areai]])) {
                        if (T) {
                            if (length(dim(model[[expi]][[vari]][[modei]][[areai]]$data)) == 1) {
                                centered <- base::scale(model[[expi]][[vari]][[modei]][[areai]]$data, center=T, scale=F)[,1]
                            } else if (length(dim(model[[expi]][[vari]][[modei]][[areai]]$data)) == 2) {
                                if (dim(model[[expi]][[vari]][[modei]][[areai]]$data)[1] != length(model[[expi]][[vari]][[modei]][[areai]]$time)) stop("asd")
                                centered <- apply(model[[expi]][[vari]][[modei]][[areai]]$data, 2, base::scale, center=T, scale=F)
                            } else {
                                stop("implement")
                            }
                            model_centered[[expi]][[vari]][[modei]][[areai]]$data <- centered
                        } else if (F) { # observed nino period
                            inds <- which(model[[expi]][[vari]][[modei]][[areai]]$time >= as.POSIXct("1981-1-1", tz="UTC") &
                                          model[[expi]][[vari]][[modei]][[areai]]$time <= as.POSIXct("2010-12-31 23:59:59", tz="UTC"))
                            if (length(inds) == 0) stop("this should not happen")
                            model_centered[[expi]][[vari]][[modei]][[areai]]$data <- model[[expi]][[vari]][[modei]][[areai]]$data - base::mean(model[[expi]][[vari]][[modei]][[areai]]$data[inds], na.rm=T)
                        }
                    }
                }
            }
        }
    }


    message("\ncalc cumsum")
    model_cs <- model
    for (expi in seq_along(model)) {
        for (vari in seq_along(model[[expi]])) {
            for (modei in seq_along(model[[expi]][[vari]])) {
                for (areai in seq_along(model[[expi]][[vari]][[modei]])) {
                    if (!is.null(model[[expi]][[vari]][[modei]][[areai]])) {
                        if (length(dim(model_cs[[expi]][[vari]][[modei]][[areai]]$data)) == 1) {
                            model_cs[[expi]][[vari]][[modei]][[areai]]$data <- mycumsum(model[[expi]][[vari]][[modei]][[areai]]$data)
                            model_cs[[expi]][[vari]][[modei]][[areai]]$data_msd <- mycumsum(model[[expi]][[vari]][[modei]][[areai]]$data_msd)
                            model_cs[[expi]][[vari]][[modei]][[areai]]$data_psd <- mycumsum(model[[expi]][[vari]][[modei]][[areai]]$data_psd)
                        } else if (length(dim(model_cs[[expi]][[vari]][[modei]][[areai]]$data)) == 2) {
                            if (dim(model[[expi]][[vari]][[modei]][[areai]]$data)[1] != length(model[[expi]][[vari]][[modei]][[areai]]$time)) stop("asd")
                            model_cs[[expi]][[vari]][[modei]][[areai]]$data <- apply(model[[expi]][[vari]][[modei]][[areai]]$data, 2, mycumsum)
                            model_cs[[expi]][[vari]][[modei]][[areai]]$data_msd <- apply(model[[expi]][[vari]][[modei]][[areai]]$data_msd, 2, mycumsum)
                            model_cs[[expi]][[vari]][[modei]][[areai]]$data_psd <- apply(model[[expi]][[vari]][[modei]][[areai]]$data_psd, 2, mycumsum)
                        } else {
                            stop("implement")
                        }
                    }
                }
            }
        }
    }


    if (ma_nyrs != 0) {
        ma_opts <- list(nyrs=ma_nyrs,
                        #method="stats::filter",
                        #method="zoo::rollapply",
                        #method="data.table::frollmean",
                        #method="froll_center_partial", # myfunctions.r; = zoo::rollapply(align="center", partial=T) with frollmean; needs odd ma_nyrs
                        method="froll_center_partial_linear", # myfunctions.r; centered local linear fit with truncated window at start/end; = froll_center_partial in the interior; needs odd ma_nyrs
                        align="center"
                        #align="right"
                        )
        if (ma_opts$method == "stats::filter") {
            # - centered: side=2; right: side=1
            # - cannot handle NA, cannot fill start/end
            ma_opts$filter <- rep(1/ma_nyrs, times=ma_nyrs)
            if (ma_opts$align == "center") ma_opts$sides <- 2
            if (ma_opts$align == "right") ma_opts$sides <- 1
        } else if (ma_opts$method == "zoo::rollapply") {
            # - centered: align="center", right: align="right"
            # - can handle NA
            # - can fill start/end: `partial`=T (default:F)
            # - applied column-wise if matrix: `by.column=T` (default:T)
            # - slow
            library(zoo)
            ma_opts$width <- ma_nyrs
            ma_opts$align <- ma_opts$align
            ma_opts$fun <- "mean"
            ma_opts$narm <- T
            ma_opts$fill <- NA
            ma_opts$partial <- T
        } else if (ma_opts$method == "data.table::frollmean") {
            # - centered: align="center", right: align="right"
            # - can handle NA
            # - can fill start/end but only for align="right", then: data.table::frollmean(align="right", n=pmin(seq_along(x), n), adaptive=T) = zoo::rollapply(align="right", partial=T)
            # - much faster than zoo::rollapply
            library(data.table)
            ma_opts$n <- ma_nyrs
            ma_opts$align <- ma_opts$align
            ma_opts$narm <- T
            ma_opts$adaptive <- T # only works for align=right
            if (ma_opts$align != "right") ma_opts$adaptive <- F
        } else if (any(ma_opts$method == c("froll_center_partial", "froll_center_partial_linear"))) {
            # - centered with truncated windows at start/end (no NA, end of time series preserved)
            # - can handle NA; matrix: column-wise
            # - needs odd window
            # - froll_center_partial_linear: in addition, a linear fit corrects the trend bias of the one-sided windows at start/end
            if (!exists(ma_opts$method)) stop("function ", ma_opts$method, "() from myfunctions.r not loaded")
            if (ma_nyrs %% 2 != 1) stop("ma_nyrs = ", ma_nyrs, " must be odd for ma_opts$method = \"", ma_opts$method, "\"")
            library(data.table)
            ma_opts$n <- ma_nyrs
            ma_opts$align <- "center"
            ma_opts$narm <- T
        }
        model_ma <- model
        message("\ncalc ", ma_opts$nyrs, " years running mean run mean moving average with method ", ma_opts$method, " ...")
        for (expi in seq_along(model)) {
            message("expi ", expi, "/", length(model))
            for (vari in seq_along(model[[expi]])) {
                for (modei in seq_along(model[[expi]][[vari]])) {
                    for (areai in seq_along(model[[expi]][[vari]][[modei]])) {
                        if (!is.null(model[[expi]][[vari]][[modei]][[areai]])) {
                            if (ma_opts$method == "stats::filter") {
                                if (length(dim(model_ma[[expi]][[vari]][[modei]][[areai]]$data)) == 1) {
                                    # as.vector() to result to make it directly plot-able (`ts` object is not)
                                    model_ma[[expi]][[vari]][[modei]][[areai]]$data <- as.vector(stats::filter(model[[expi]][[vari]][[modei]][[areai]]$data, filter=ma_opts$filter, sides=ma_opts$sides))
                                    model_ma[[expi]][[vari]][[modei]][[areai]]$data_msd <- as.vector(stats::filter(model[[expi]][[vari]][[modei]][[areai]]$data_msd, filter=ma_opts$filter, sides=ma_opts$sides))
                                    model_ma[[expi]][[vari]][[modei]][[areai]]$data_psd <- as.vector(stats::filter(model[[expi]][[vari]][[modei]][[areai]]$data_psd, filter=ma_opts$filter, sides=ma_opts$sides))
                                } else if (length(dim(model_ma[[expi]][[vari]][[modei]][[areai]]$data)) == 2) {
                                    if (dim(model[[expi]][[vari]][[modei]][[areai]]$data)[1] != length(model[[expi]][[vari]][[modei]][[areai]]$time)) stop("asd")
                                    model_ma[[expi]][[vari]][[modei]][[areai]]$data <- apply(model[[expi]][[vari]][[modei]][[areai]]$data, 2, eval(str2lang(ma_opts$method)), filter=ma_opts$filter, sides=ma_opts$sides)
                                    model_ma[[expi]][[vari]][[modei]][[areai]]$data_msd <- apply(model[[expi]][[vari]][[modei]][[areai]]$data_msd, 2, eval(str2lang(ma_opts$method)), filter=ma_opts$filter, sides=ma_opts$sides)
                                    model_ma[[expi]][[vari]][[modei]][[areai]]$data_psd <- apply(model[[expi]][[vari]][[modei]][[areai]]$data_psd, 2, eval(str2lang(ma_opts$method)), filter=ma_opts$filter, sides=ma_opts$sides)
                                } else {
                                    stop("implement")
                                }
                            } else if (ma_opts$method == "zoo::rollapply") {
                                if (length(dim(model_ma[[expi]][[vari]][[modei]][[areai]]$data)) > 2) {
                                    stop("implement")
                                } else {
                                    if (length(dim(model_ma[[expi]][[vari]][[modei]][[areai]]$data)) == 2) {
                                        if (dim(model[[expi]][[vari]][[modei]][[areai]]$data)[1] != length(model[[expi]][[vari]][[modei]][[areai]]$time)) stop("asd")
                                    }
                                    model_ma[[expi]][[vari]][[modei]][[areai]]$data <- zoo::rollapply(model[[expi]][[vari]][[modei]][[areai]]$data, width=ma_opts$width, ma_opts$fun, na.rm=ma_opts$narm, fill=ma_opts$fill, align=ma_opts$align, partial=ma_opts$partial)
                                    model_ma[[expi]][[vari]][[modei]][[areai]]$data_msd <- zoo::rollapply(model[[expi]][[vari]][[modei]][[areai]]$data_msd, width=ma_opts$width, ma_opts$fun, na.rm=ma_opts$narm, fill=ma_opts$fill, align=ma_opts$align, partial=ma_opts$partial)
                                    model_ma[[expi]][[vari]][[modei]][[areai]]$data_psd <- zoo::rollapply(model[[expi]][[vari]][[modei]][[areai]]$data_psd, width=ma_opts$width, ma_opts$fun, na.rm=ma_opts$narm, fill=ma_opts$fill, align=ma_opts$align, partial=ma_opts$partial)
                                }
                            } else if (ma_opts$method == "data.table::frollmean") {
                                ntmp <- ma_opts$n
                                if (length(dim(model_ma[[expi]][[vari]][[modei]][[areai]]$data)) == 1) {
                                    if (ma_opts$adaptive) {
                                        ntmp <- pmin(seq_along(model[[expi]][[vari]][[modei]][[areai]]$data), ma_opts$n) # 1, 2, ..., n, n, ...
                                    }
                                    model_ma[[expi]][[vari]][[modei]][[areai]]$data <- data.table::frollmean(model[[expi]][[vari]][[modei]][[areai]]$data, n=ntmp, na.rm=ma_opts$narm, align=ma_opts$align, adaptive=ma_opts$adaptive)
                                    model_ma[[expi]][[vari]][[modei]][[areai]]$data_msd <- data.table::frollmean(model[[expi]][[vari]][[modei]][[areai]]$data_msd, n=ntmp, na.rm=ma_opts$narm, align=ma_opts$align, adaptive=ma_opts$adaptive)
                                    model_ma[[expi]][[vari]][[modei]][[areai]]$data_psd <- data.table::frollmean(model[[expi]][[vari]][[modei]][[areai]]$data_psd, n=ntmp, na.rm=ma_opts$narm, align=ma_opts$align, adaptive=ma_opts$adaptive)
                                } else if (length(dim(model_ma[[expi]][[vari]][[modei]][[areai]]$data)) == 2) {
                                    if (dim(model[[expi]][[vari]][[modei]][[areai]]$data)[1] != length(model[[expi]][[vari]][[modei]][[areai]]$time)) stop("asd")
                                    if (ma_opts$adaptive) {
                                        ntmp <- pmin(seq_len(nrow(model[[expi]][[vari]][[modei]][[areai]]$data)), ma_opts$n) # 1, 2, ..., n, n, ...
                                    }
                                    model_ma[[expi]][[vari]][[modei]][[areai]]$data <- apply(model[[expi]][[vari]][[modei]][[areai]]$data, 2, eval(str2lang(ma_opts$method)), n=ntmp, na.rm=ma_opts$narm, align=ma_opts$align, adaptive=ma_opts$adaptive)
                                    model_ma[[expi]][[vari]][[modei]][[areai]]$data_msd <- apply(model[[expi]][[vari]][[modei]][[areai]]$data_msd, 2, eval(str2lang(ma_opts$method)), n=ntmp, na.rm=ma_opts$narm, align=ma_opts$align, adaptive=ma_opts$adaptive)
                                    model_ma[[expi]][[vari]][[modei]][[areai]]$data_psd <- apply(model[[expi]][[vari]][[modei]][[areai]]$data_psd, 2, eval(str2lang(ma_opts$method)), n=ntmp, na.rm=ma_opts$narm, align=ma_opts$align, adaptive=ma_opts$adaptive)
                                } else {
                                    stop("implement")
                                }
                            } else if (any(ma_opts$method == c("froll_center_partial", "froll_center_partial_linear"))) {
                                mafun <- get(ma_opts$method)
                                ntmp <- ma_opts$n
                                if (length(dim(model[[expi]][[vari]][[modei]][[areai]]$data)) == 2 &&
                                    dim(model[[expi]][[vari]][[modei]][[areai]]$data)[1] != length(model[[expi]][[vari]][[modei]][[areai]]$time)) stop("asd")
                                model_ma[[expi]][[vari]][[modei]][[areai]]$data <- mafun(model[[expi]][[vari]][[modei]][[areai]]$data, n=ma_opts$n, na.rm=ma_opts$narm)
                                model_ma[[expi]][[vari]][[modei]][[areai]]$data_msd <- mafun(model[[expi]][[vari]][[modei]][[areai]]$data_msd, n=ma_opts$n, na.rm=ma_opts$narm)
                                model_ma[[expi]][[vari]][[modei]][[areai]]$data_psd <- mafun(model[[expi]][[vari]][[modei]][[areai]]$data_psd, n=ma_opts$n, na.rm=ma_opts$narm)
                            } else {
                                stop("ma_method ", ma_opts$method, " not implemented")
                            } # which ma_method
                            model_ma[[expi]][[vari]][[modei]][[areai]]$ma_opts <- ma_opts
                            if (!identical(ma_opts$n, ntmp)) model_ma[[expi]][[vari]][[modei]][[areai]]$ma_opts$n <- ntmp # update in case of data.table::frollmean(adaptive=T)
                        }
                    }
                }
            }
        }
    }

} # read_again

message("\n*************** read_post.r: finished ***************\n")
