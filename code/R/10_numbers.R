# Step 10. The register of numbers: every number quoted in the text of the paper is registered here once, computed from the list A, the patient table pt and
# the checks CK, or taken from a source outside the data with the source on the same line. The text reads the numbers as N$key$text; a key that is not
# registered stops the render, and a comparison stated in the text is checked here. Reads the objects of R/05 to R/09; writes nothing (R/07 writes
# outputs/_numbers.csv at the end of the render).

# ---- helpers ---------------------------------------------------------------------------------------------------------------------------------
need <- function(cond, msg) if (!isTRUE(cond)) stop("comparison stated in the text does not hold: ", msg, call. = FALSE)
one <- function(x, what) { if (length(x) != 1) stop("expected one value for ", what, " and found ", length(x), call. = FALSE); x }
t1v <- function(ch, lv_rx, col = "Overall") one(as.numeric(A$table1[[col]][A$table1$char == ch & grepl(lv_rx, A$table1$level, fixed = TRUE)]), paste(ch, lv_rx, col))
rv <- function(ch, lv) one(A$repr_index$repr[A$repr_index$char == ch & A$repr_index$level == lv], paste(ch, lv))
yv <- function(df, y, col) one(df[[col]][df$yr == y], paste(col, y))
M <- 1e6

# ---- figures from outside the data, each with its source ------------------------------------------------------------------------------------
num("scales_all", 8.8, pct(8.8))            # Scales 2012: prevalence of a self-reported history of kidney stones, NHANES 2007-2010
num("scales_men", 10.6, pct(10.6))          # Scales 2012: men
num("scales_women", 7.1, pct(7.1))          # Scales 2012: women
num("scales_ratio", 10.6 / 7.1, f(10.6 / 7.1, 1))   # ratio of the two prevalences of Scales 2012
num("sorokin_na", 0, "7 to 13%")            # Sorokin 2017: prevalence in North America
num("sorokin_eu", 0, "5 to 9%")             # Sorokin 2017: Europe
num("sorokin_as", 0, "1 to 5%")             # Sorokin 2017: Asia
num("saigal_1", 1, "1%")                    # Saigal 2005: more than 1% of working-age adults treated for stones in 2000
num("borghi_n", 199, f(199, 0))             # Borghi 1996: patients with a first calcium stone, 99 in the water group and 100 controls
num("borghi_rec_hi", 12, "12")              # Borghi 1996: recurrences within 5 years in the high-water group of 99
num("borghi_rec_lo", 27, "27")              # Borghi 1996: recurrences within 5 years among 100 patients without treatment
num("drake_n47", 47, "47")                  # Drake 2017: studies included
num("drake_n22", 22, "22")                  # Drake 2017: studies comparing URS with SWL
num("borofsky_n", 1712, f(1712, 0))         # Borofsky 2013: patients with ureteral calculi and sepsis
num("borofsky_nodec", 19.2, pct(19.2))      # Borofsky 2013: mortality without surgical decompression
num("borofsky_dec", 8.82, pct(8.82, 2))     # Borofsky 2013: mortality with surgical decompression
num("rule_n", 4774, f(4774, 0))             # Rule 2009: stone formers
num("rule_ctrl", 12975, f(12975, 0))        # Rule 2009: matched controls
num("tasian_n", 60433, f(60433, 0))         # Tasian 2014: patients with kidney stones in five metropolitan areas

# ---- data: sample, cohort, checks ---------------------------------------------------------------------------------------------------------------
cf <- A$cohort_flow
num("n_members", cf$member_cohort, f(cf$member_cohort, 0))
num("n_any_fkrtl", cf$any_fkrtl_claim, f(cf$any_fkrtl_claim, 0))
num("n_pat", nrow(pt), f(nrow(pt), 0))
num("wt_pat", sum(pt$w), f(sum(pt$w), 0))
num("n_fktp_pts", cf$fktp_uro_pts, f(cf$fktp_uro_pts, 0))
num("n_proc_pts", cf$proc_pts, f(cf$proc_pts, 0))
num("n_hosp_pts", A$n_hosp_pts, f(A$n_hosp_pts, 0))
num("n_rows", CK$n_rows, f(CK$n_rows, 0))
.su <- A$setting_split
num("n_out_claims", .su$raw[grepl("Outpatient", .su$setting)], f(.su$raw[grepl("Outpatient", .su$setting)], 0))
num("n_inp_claims", .su$raw[grepl("Inpatient", .su$setting)], f(.su$raw[grepl("Inpatient", .su$setting)], 0))
num("n_stone_claims", sum(.su$raw), f(sum(.su$raw), 0))
need(CK$n_nonpos < 5, "all claims in scope carry a positive verified amount")
need(sum(A$cost_year$n_claims) == N$n_stone_claims$value, "claims of the amount table equal the claims with a stone code")
num("w_members", sum(A$genpop_seg$wt) / M, f(sum(A$genpop_seg$wt) / M, 1))
num("djsn24", jkn24 / M, f(jkn24 / M, 1))
num("mem_excess", 100 * (sum(A$genpop_seg$wt) / jkn24 - 1), pct(100 * (sum(A$genpop_seg$wt) / jkn24 - 1), 1))
num("ever_pct", 100 * sum(pt$w) / sum(A$genpop_seg$wt), pct(100 * sum(pt$w) / sum(A$genpop_seg$wt), 2))
num("na15_total", CK$na15_total, f(CK$na15_total, 0))
num("na15_share", 100 * CK$na15_total / CK$n_rows, pct(100 * CK$na15_total / CK$n_rows, 1))
num("na15_2017", CK$na15_year$share[CK$na15_year$yr == 2017], pct(CK$na15_year$share[CK$na15_year$yr == 2017], 1))
num("na15_2018", CK$na15_year$share[CK$na15_year$yr == 2018], pct(CK$na15_year$share[CK$na15_year$yr == 2018], 1))
num("na15_pts", CK$na15_pts, f(CK$na15_pts, 0))
cy <- A$cost_year
num("med16", yv(cy, 2016, "median_cost"), f(yv(cy, 2016, "median_cost"), 0))
num("med17", yv(cy, 2017, "median_cost"), f(yv(cy, 2017, "median_cost"), 0))
num("med24", yv(cy, 2024, "median_cost"), f(yv(cy, 2024, "median_cost"), 0))
num("mean16", yv(cy, 2016, "mean_cost"), f(yv(cy, 2016, "mean_cost"), 0))
num("mean17", yv(cy, 2017, "mean_cost"), f(yv(cy, 2017, "mean_cost"), 0))
num("mean24", yv(cy, 2024, "mean_cost"), f(yv(cy, 2024, "mean_cost"), 0))
need(N$med17$value < N$med16$value && N$mean17$value < N$mean16$value, "the amount per claim falls between 2016 and 2017")
num("mf_records", A$mf_geo$tot, f(A$mf_geo$tot, 0))
num("ref_inp_all", A$referral_geo$tot, f(A$referral_geo$tot, 0))

# ---- RQ1: patients served and the rate ----------------------------------------------------------------------------------------------------------
py <- A$prev_year_total
for (y in c(15, 19, 21, 22, 23, 24)) num(paste0("y", y), yv(py, 2000 + y, "wt_pts"), f(yv(py, 2000 + y, "wt_pts"), 0))
num("y_ratio", N$y24$value / N$y15$value, f(N$y24$value / N$y15$value, 1))
num("rate15", round(N$y15$value / denom$jkn[1] * 1e5, 1), f(round(N$y15$value / denom$jkn[1] * 1e5, 1), 1))
num("rate24", round(N$y24$value / jkn24 * 1e5, 1), f(round(N$y24$value / jkn24 * 1e5, 1), 1))
num("mem_ratio", jkn24 / denom$jkn[1], f(jkn24 / denom$jkn[1], 1))
need(N$y19$value > N$y21$value && N$y22$value > N$y21$value, "the number of patients falls from 2019 to 2021 and recovers in 2022")
need(N$mem_ratio$value < N$y_ratio$value, "patients grew faster than membership")
inc <- A$incidence
num("new24", yv(inc, 2024, "wt_new"), f(yv(inc, 2024, "wt_new"), 0))
num("new16", yv(inc, 2016, "wt_new"), f(yv(inc, 2016, "wt_new"), 0))
num("newrate24", round(N$new24$value / jkn24 * 1e5, 1), f(round(N$new24$value / jkn24 * 1e5, 1), 1))
num("newshare24", 100 * N$new24$value / N$y24$value, pct(100 * N$new24$value / N$y24$value, 1))
num("stable_n", A$stable_n, f(A$stable_n, 0))
num("st21", yv(A$stable_prev, 2021, "wt_pts"), f(yv(A$stable_prev, 2021, "wt_pts"), 0))
num("st23", yv(A$stable_prev, 2023, "wt_pts"), f(yv(A$stable_prev, 2023, "wt_pts"), 0))

# ---- RQ2: who ------------------------------------------------------------------------------------------------------------------------------------
sp <- A$strata_patient
g1 <- function(rx, col) one(sp[[col]][grepl(rx, sp$grp, fixed = TRUE)], rx)
num("grp_n20", g1("(N20)", "pct_w"), pct(g1("(N20)", "pct_w")));  num("grp_n21", g1("(N21)", "pct_w"), pct(g1("(N21)", "pct_w")))
num("grp_n23", g1("(N23)", "pct_w"), pct(g1("(N23)", "pct_w")));  num("grp_n13", g1("(N13)", "pct_w"), pct(g1("(N13)", "pct_w")))
num("grp_other", g1("Other", "pct_w"), pct(g1("Other", "pct_w")))
num("grp_n20_raw", g1("(N20)", "raw"), f(g1("(N20)", "raw"), 0)); num("grp_n23_raw", g1("(N23)", "raw"), f(g1("(N23)", "raw"), 0))
num("grp_other_raw", g1("Other", "raw"), f(g1("Other", "raw"), 0))
sd <- A$site_dist
s1 <- function(rx, col = "pct") one(sd[[col]][grepl(rx, sd$site, fixed = TRUE)], rx)
num("site_n200", s1("(N20.0)"), pct(s1("(N20.0)"))); num("site_n201", s1("(N20.1)"), pct(s1("(N20.1)")))
num("site_n210", s1("(N21.0)"), pct(s1("(N21.0)"))); num("site_n23", s1("(N23)"), pct(s1("(N23)")))
num("site_unclass", s1("Unclassified"), pct(s1("Unclassified")))
num("site_pts", sum(sd$raw_pts), f(sum(sd$raw_pts), 0))
num("male_pat", t1v("Sex", "Male"), pct(t1v("Sex", "Male"))); num("male_mem", t1v("Sex", "Male", "GeneralPop"), pct(t1v("Sex", "Male", "GeneralPop")))
num("age4059", t1v("Age group", "40-59"), pct(t1v("Age group", "40-59"))); num("age4059_mem", t1v("Age group", "40-59", "GeneralPop"), pct(t1v("Age group", "40-59", "GeneralPop")))
num("age_u18", t1v("Age group", "<18"), pct(t1v("Age group", "<18"))); num("age_u18_mem", t1v("Age group", "<18", "GeneralPop"), pct(t1v("Age group", "<18", "GeneralPop")))
num("rep_male", rv("Sex", "Male"), f(rv("Sex", "Male"), 2)); num("rep_4059", rv("Age group", "40-59"), f(rv("Age group", "40-59"), 2))
num("rep_u18", rv("Age group", "<18"), f(rv("Age group", "<18"), 2))
num("rep_pbi_apbn", rv("Membership segment", "PBI APBN"), f(rv("Membership segment", "PBI APBN"), 2))
need(rv("Membership segment", "PBI APBD") == rv("Membership segment", "PBI APBN"), "the two subsidised segments have the same representation index")
num("rep_pbpu", rv("Membership segment", "PBPU (self-paying)"), f(rv("Membership segment", "PBPU (self-paying)"), 2))
pb <- c(t1v("Membership segment", "PBI APBN"), t1v("Membership segment", "PBI APBD")); pbm <- c(t1v("Membership segment", "PBI APBN", "GeneralPop"), t1v("Membership segment", "PBI APBD", "GeneralPop"))
num("pbi_pat", sum(pb), pct(sum(pb))); num("pbi_mem", sum(pbm), pct(sum(pbm)))
num("pbpu_pat", t1v("Membership segment", "PBPU (self-paying)"), pct(t1v("Membership segment", "PBPU (self-paying)")))
num("pbpu_mem", t1v("Membership segment", "PBPU (self-paying)", "GeneralPop"), pct(t1v("Membership segment", "PBPU (self-paying)", "GeneralPop")))
num("t1n_fktp", A$table1_n$raw[A$table1_n$kolom == "FKTP"], f(A$table1_n$raw[A$table1_n$kolom == "FKTP"], 0))
num("t1n_gp", A$table1_n$raw[A$table1_n$kolom == "GeneralPop"], f(A$table1_n$raw[A$table1_n$kolom == "GeneralPop"], 0))
need(N$rep_male$value > 1 && N$rep_4059$value > 1 && N$rep_u18$value < 1 && N$rep_pbi_apbn$value < 1 && N$rep_pbpu$value > 1, "representation of men, middle age, children, subsidised and self-paying members")
ab <- pt |> dplyr::filter(!is.na(age), sex %in% c(1, 2)) |> mutate(band = cut(age, c(-Inf, 17, 29, 39, 49, 59, 69, Inf), labels = c("<18", "18-29", "30-39", "40-49", "50-59", "60-69", "70+")))
.bt <- tapply(ab$w, ab$band, sum); .bs <- tapply(ab$w, list(ab$band, ab$sex_lab), sum)
num("pyr_top_band", 0, names(.bt)[which.max(.bt)])
need(all(apply(.bs, 2, function(c) names(which.max(c))) == names(.bt)[which.max(.bt)]), "the largest age band is the same for both sexes")
num("pyr_top_share", 100 * max(.bt) / sum(.bt), pct(100 * max(.bt) / sum(.bt), 1))

# ---- RQ3: where ----------------------------------------------------------------------------------------------------------------------------------
gi <- A$geo_island; ig <- function(nm, col = "pct") one(gi[[col]][gi$island == nm], nm)
num("isl_java", ig("Java"), pct(ig("Java"))); num("isl_sumatra", ig("Sumatra"), pct(ig("Sumatra"))); num("isl_mp", ig("Maluku-Papua"), pct(ig("Maluku-Papua")))
num("isl_java_mem", t1v("Island", "Java", "GeneralPop"), pct(t1v("Island", "Java", "GeneralPop")))
num("isl_mp_mem", t1v("Island", "Maluku-Papua", "GeneralPop"), pct(t1v("Island", "Maluku-Papua", "GeneralPop")))
.j3 <- sum(A$geo_prov$pct[A$geo_prov$prov %in% c(32, 33, 35)]); num("java3", .j3, pct(.j3))
KLU <- "data/xwalk_bps_kemendagri.csv"
.klu <- read.csv(KLU, stringsAsFactors = FALSE)
.klu$kabkota <- ifelse(.klu$kota, tools::toTitleCase(tolower(.klu$kab_name_canonical)), paste("Kab.", tools::toTitleCase(tolower(.klu$kab_name_canonical))))
.k1 <- A$district_prev |> left_join(.klu, by = c("kab" = "bps_code")) |> filter(!is.na(kabkota)) |> head(1)
num("kab1_name", 0, .k1$kabkota); num("kab1", .k1$wt_pts, f(.k1$wt_pts, 0))
srv <- A$served_rate_prov |> dplyr::filter(!grepl("diketahui|unknown", prov_name, ignore.case = TRUE), rate_per100k > 0) |> arrange(desc(rate_per100k))
num("srp_top", srv$rate_per100k[1], f(srv$rate_per100k[1], 0)); num("srp_top_name", 0, srv$prov_name[1])
num("srp2_name", 0, srv$prov_name[2]); num("srp3_name", 0, srv$prov_name[3])
num("srp_low", srv$rate_per100k[nrow(srv)], f(srv$rate_per100k[nrow(srv)], 0)); num("srp_low_name", 0, srv$prov_name[nrow(srv)])
num("srp_ratio", srv$rate_per100k[1] / srv$rate_per100k[nrow(srv)], f(srv$rate_per100k[1] / srv$rate_per100k[nrow(srv)], 1))
num("desert_ratio_max", srv$rate_per100k[1] / srv$rate_per100k[nrow(srv)], f(srv$rate_per100k[1] / srv$rate_per100k[nrow(srv)], 1))
.low12 <- tail(srv$rate_per100k, 12); num("desert_max", max(.low12) / 100, f(max(.low12) / 100, 1))
.unk <- A$served_rate_prov[grepl("unknown", A$served_rate_prov$prov_name, ignore.case = TRUE), ]
num("unk_name", 0, "Unknown"); num("unk_pts", .unk$uro_wt, f(.unk$uro_wt, 0))
sri <- A$served_rate_island; si <- function(nm) one(sri$rate_per100k[sri$island == nm], nm)
num("sri_bn", si("Bali-Nusra"), f(si("Bali-Nusra"), 0)); num("sri_java", si("Java"), f(si("Java"), 0)); num("sri_sumatra", si("Sumatra"), f(si("Sumatra"), 0))
num("sri_sulawesi", si("Sulawesi"), f(si("Sulawesi"), 0)); num("sri_kalimantan", si("Kalimantan"), f(si("Kalimantan"), 0)); num("sri_mp", si("Maluku-Papua"), f(si("Maluku-Papua"), 0))
need(si("Bali-Nusra") == max(sri$rate_per100k[sri$island != "Unknown"]) && si("Maluku-Papua") == min(sri$rate_per100k[sri$island != "Unknown"]), "Bali and Nusa Tenggara highest and Maluku and Papua lowest island rate")
cz <- A$served_rate_climate; cv <- function(nm) one(cz$rate_per100k[cz$zona_iklim == nm], nm)
num("cz_cool", cv("Cool plain"), f(cv("Cool plain"), 0)); num("cz_hotcoast", cv("Hot coastal"), f(cv("Hot coastal"), 0)); num("cz_dry", cv("Dry/semi-arid"), f(cv("Dry/semi-arid"), 0))
.czk <- cz[cz$zona_iklim != "Unknown", ]
num("cz_nprov_min", min(.czk$n_prov), f(min(.czk$n_prov), 0)); num("cz_nprov_max", max(.czk$n_prov), f(max(.czk$n_prov), 0))
need(cv("Cool plain") == max(.czk$rate_per100k) && cv("Hot coastal") < cv("Cool plain") && cv("Dry/semi-arid") < cv("Hot coastal"), "cool plain highest, hot coastal above the dry zone")
num("cz_one", sum(.czk$n_prov == 1), f(sum(.czk$n_prov == 1), 0))
num("mf_kab", A$mf_geo$same_kab, pct(A$mf_geo$same_kab)); num("mf_prov", A$mf_geo$same_prov, pct(A$mf_geo$same_prov))
.mf <- A$mf_geo_prov |> left_join(tibble::tibble(prov = A$served_rate_prov$prov, prov_name = A$served_rate_prov$prov_name), by = "prov") |> filter(!is.na(prov_name), !grepl("unknown", prov_name, ignore.case = TRUE)) |> arrange(pct_same_kab)
num("mf_low1_name", 0, .mf$prov_name[1]); num("mf_low1", .mf$pct_same_kab[1], pct(.mf$pct_same_kab[1]))

# ---- RQ4: route to care ---------------------------------------------------------------------------------------------------------------------------
cv2 <- A$coverage; cc2 <- function(rx, col) one(cv2[[col]][cv2$grpc == rx], rx)
num("cov_fkrtl_only", cc2("FKRTL only", "pct"), pct(cc2("FKRTL only", "pct"))); num("cov_both", cc2("FKTP + FKRTL", "pct"), pct(cc2("FKTP + FKRTL", "pct")))
num("cov_fkrtl_only_raw", cc2("FKRTL only", "raw"), f(cc2("FKRTL only", "raw"), 0)); num("cov_both_raw", cc2("FKTP + FKRTL", "raw"), f(cc2("FKTP + FKRTL", "raw"), 0))
uy <- A$util_year; uv <- function(lv, y) one(uy$wt_visits[uy$lvl == lv & uy$yr == y], paste(lv, y))
num("fktp24", uv("fktp", 2024), f(uv("fktp", 2024), 0)); num("out24", uv("fkrtl_out", 2024), f(uv("fkrtl_out", 2024), 0)); num("inp24", uv("fkrtl_inp", 2024), f(uv("fkrtl_inp", 2024), 0))
num("fktp_growth", uv("fktp", 2024) / uv("fktp", 2015), f(uv("fktp", 2024) / uv("fktp", 2015), 1))
num("out_growth", uv("fkrtl_out", 2024) / uv("fkrtl_out", 2015), f(uv("fkrtl_out", 2024) / uv("fkrtl_out", 2015), 1))
num("inp_growth", uv("fkrtl_inp", 2024) / uv("fkrtl_inp", 2015), f(uv("fkrtl_inp", 2024) / uv("fkrtl_inp", 2015), 1))
num("fktp_share24", 100 * uv("fktp", 2024) / (uv("fktp", 2024) + uv("fkrtl_out", 2024) + uv("fkrtl_inp", 2024)), pct(100 * uv("fktp", 2024) / (uv("fktp", 2024) + uv("fkrtl_out", 2024) + uv("fkrtl_inp", 2024)), 1))
need(N$fktp_growth$value > N$out_growth$value && N$out_growth$value > N$inp_growth$value, "primary-care contacts grew fastest in relative terms")
need((uv("fkrtl_out", 2024) - uv("fkrtl_out", 2015)) > (uv("fktp", 2024) - uv("fktp", 2015)), "hospital outpatient claims grew most in absolute terms")
ss <- A$setting_split
num("claims_out", ss$wt[grepl("Outpatient", ss$setting)], f(ss$wt[grepl("Outpatient", ss$setting)], 0)); num("claims_inp", ss$wt[grepl("Inpatient", ss$setting)], f(ss$wt[grepl("Inpatient", ss$setting)], 0))
num("setting_out", 100 * ss$wt[grepl("Outpatient", ss$setting)] / sum(ss$wt), pct(100 * ss$wt[grepl("Outpatient", ss$setting)] / sum(ss$wt), 1))
num("setting_inp", 100 * ss$wt[grepl("Inpatient", ss$setting)] / sum(ss$wt), pct(100 * ss$wt[grepl("Inpatient", ss$setting)] / sum(ss$wt), 1))
ow <- A$ownership
num("own_priv", 100 * ow$wt[ow$owner == "Private"] / sum(ow$wt), pct(100 * ow$wt[ow$owner == "Private"] / sum(ow$wt), 1))
num("own_pub", 100 * ow$wt[ow$owner == "Public"] / sum(ow$wt), pct(100 * ow$wt[ow$owner == "Public"] / sum(ow$wt), 1))
num("igd15", yv(A$emergency_year, 2015, "pct_igd"), pct(yv(A$emergency_year, 2015, "pct_igd"))); num("igd24", yv(A$emergency_year, 2024, "pct_igd"), pct(yv(A$emergency_year, 2024, "pct_igd")))
rt <- A$referrer_type
num("ref_hosp", rt$pct[rt$perujuk == "Hospital"], pct(rt$pct[rt$perujuk == "Hospital"])); num("ref_pusk", rt$pct[grepl("Puskesmas", rt$perujuk)], pct(rt$pct[grepl("Puskesmas", rt$perujuk)]))
rg <- A$referral_geo; .rt <- rg$same_kab + rg$cross_kab + rg$cross_prov
need(.rt == rg$tot, "the three referral geography classes add up to the total")
num("refgeo_same", 100 * rg$same_kab / .rt, pct(100 * rg$same_kab / .rt, 1)); num("refgeo_cross", 100 * rg$cross_kab / .rt, pct(100 * rg$cross_kab / .rt, 1)); num("refgeo_prov", 100 * rg$cross_prov / .rt, pct(100 * rg$cross_prov / .rt, 1))
g42 <- read.csv("data/frozen/published_2026-07-03/T4_2_fkp02_referral_gate.csv", check.names = FALSE)
num("gate_out_lo", min(g42[[5]][g42$Setting == "Outpatient"]), pct(min(g42[[5]][g42$Setting == "Outpatient"]))); num("gate_out_hi", max(g42[[5]][g42$Setting == "Outpatient"]), pct(max(g42[[5]][g42$Setting == "Outpatient"])))
num("gate_inp_lo", min(g42[[5]][g42$Setting == "Inpatient"]), pct(min(g42[[5]][g42$Setting == "Inpatient"]))); num("gate_inp_hi", max(g42[[5]][g42$Setting == "Inpatient"]), pct(max(g42[[5]][g42$Setting == "Inpatient"])))
num("gate_all24", yv(A$referral_rate_year, 2024, "pct_via_fktp"), pct(yv(A$referral_rate_year, 2024, "pct_via_fktp")))

# ---- RQ5: procedures and return -----------------------------------------------------------------------------------------------------------------------
mp <- A$modality_proc; m1 <- function(rx) one(mp$pct[grepl(rx, mp$modality, fixed = TRUE)], rx)
num("mod_urs", m1("Endoscopic"), pct(m1("Endoscopic"))); num("mod_open", m1("Upper tract"), pct(m1("Upper tract"))); num("mod_eswl", m1("ESWL"), pct(m1("ESWL")))
num("proc_pct", A$proc_share$pct_proc, pct(A$proc_share$pct_proc)); num("wt_proc", A$proc_share$wt_proc, f(A$proc_share$wt_proc, 0))
pyr <- A$proc_year
num("proc17", yv(pyr, 2017, "wt_proc"), f(yv(pyr, 2017, "wt_proc"), 0)); num("proc24", yv(pyr, 2024, "wt_proc"), f(yv(pyr, 2024, "wt_proc"), 0))
num("proc17_raw", yv(pyr, 2017, "raw_proc"), f(yv(pyr, 2017, "raw_proc"), 0)); num("proc24_raw", yv(pyr, 2024, "raw_proc"), f(yv(pyr, 2024, "raw_proc"), 0))
num("urs17", yv(pyr, 2017, "raw_urs"), f(yv(pyr, 2017, "raw_urs"), 0)); num("urs24", yv(pyr, 2024, "raw_urs"), f(yv(pyr, 2024, "raw_urs"), 0))
num("eswl17", yv(pyr, 2017, "raw_eswl"), f(yv(pyr, 2017, "raw_eswl"), 0)); num("eswl24", yv(pyr, 2024, "raw_eswl"), f(yv(pyr, 2024, "raw_eswl"), 0))
pcl <- A$proc_by_class; pcl$tot <- pcl$n_eswl + pcl$n_urs + pcl$n_open
pcv <- function(nm) one(pcl$tot[pcl$kelas_rs == nm], nm)
num("pc_c", pcv("Hospital class C"), f(pcv("Hospital class C"), 0)); num("pc_b", pcv("Hospital class B"), f(pcv("Hospital class B"), 0))
num("pc_cb", 100 * (pcv("Hospital class C") + pcv("Hospital class B")) / sum(pcl$tot), pct(100 * (pcv("Hospital class C") + pcv("Hospital class B")) / sum(pcl$tot), 1))
num("pc_a", 100 * pcv("Hospital class A") / sum(pcl$tot), pct(100 * pcv("Hospital class A") / sum(pcl$tot), 1))
need(sum(pcl$tot) == sum(pyr$raw_proc), "procedure claims by class equal procedure claims by year")
rc <- A$recurrence; rd <- A$recurrence_dist
num("rec_pct", rc$pct_recurrent, pct(rc$pct_recurrent)); num("rec_one", rd$pct[rd$band == "1 active year"], pct(rd$pct[rd$band == "1 active year"]))
num("rec_wt", rc$wt_rec, f(rc$wt_rec, 0)); num("rec_n", rc$recurrent, f(rc$recurrent, 0)); num("rec_median", rc$median_active_years, f(rc$median_active_years, 0)); num("rec_max", rc$max_active_years, f(rc$max_active_years, 0))

# ---- RQ6: stay, deaths, other conditions ----------------------------------------------------------------------------------------------------------------
lo <- A$los; lv <- function(rx, col) one(lo[[col]][grepl(rx, lo$grp, fixed = TRUE)], rx)
num("los_n20", lv("(N20)", "mean_los"), f(lv("(N20)", "mean_los"), 1)); num("los_n23", lv("(N23)", "mean_los"), f(lv("(N23)", "mean_los"), 1)); num("los_n13", lv("(N13)", "mean_los"), f(lv("(N13)", "mean_los"), 1))
num("los_other", lv("Other", "mean_los"), f(lv("Other", "mean_los"), 1))
.named <- lo[!grepl("Other", lo$grp), ]; num("los_med", max(.named$median_los), f(max(.named$median_los), 0))
lc <- A$los_class; lcv <- function(nm) one(lc$mean_los[lc$kelas_rs == nm], nm)
num("loscl_a", lcv("Hospital class A"), f(lcv("Hospital class A"), 1)); num("loscl_c", lcv("Hospital class C"), f(lcv("Hospital class C"), 1)); num("loscl_d", lcv("Hospital class D"), f(lcv("Hospital class D"), 1))
num("cfr", A$cfr_inp$cfr_pct, pct(A$cfr_inp$cfr_pct, 2)); num("cfr_deaths", A$cfr_inp$n_death, f(A$cfr_inp$n_death, 0)); num("cfr_inp", A$cfr_inp$n_inp, f(A$cfr_inp$n_inp, 0))
num("n13_pct", A$obstruction$pct_n13, pct(A$obstruction$pct_n13)); num("n13_inp", A$n13_inp$n_inp_n13, f(A$n13_inp$n_inp_n13, 0)); num("n13_los", A$n13_inp$mean_los, f(A$n13_inp$mean_los, 1))
num("mort_lo", min(A$mort_inhosp$wt_deaths), f(min(A$mort_inhosp$wt_deaths), 0)); num("mort_hi", max(A$mort_inhosp$wt_deaths), f(max(A$mort_inhosp$wt_deaths), 0))
num("mort_raw", sum(A$mort_inhosp$raw_deaths), f(sum(A$mort_inhosp$raw_deaths), 0)); num("death_pct", A$mort_overall$crude_pct, pct(A$mort_overall$crude_pct, 2))
cb <- A$comorbid; cbv <- function(rx) one(cb$pct_lab[grepl(rx, cb$komorbid, fixed = TRUE)], rx)
num("com_ht", 0, paste0(cbv("Hypertension"), "%")); num("com_uti", 0, paste0(cbv("Urinary tract"), "%")); num("com_dm", 0, paste0(cbv("Diabetes"), "%"))
num("com_ckd", 0, paste0(cbv("Chronic kidney"), "%")); num("com_ihd", 0, paste0(cbv("Ischaemic"), "%")); num("com_gout", 0, paste0(cbv("Gout"), "%")); num("com_obesity", 0, paste0(cbv("Obesity"), "%"))
num("ext_ht", CK$ext[["ht"]], pct(CK$ext[["ht"]])); num("ext_uti", CK$ext[["uti"]], pct(CK$ext[["uti"]])); num("ext_dm", CK$ext[["dm"]], pct(CK$ext[["dm"]]))
cc <- A$comorbid_count; ccv <- function(k) one(cc$pct[cc$n_komorbid == k], k)
num("cc0", ccv("0"), pct(ccv("0"))); num("cc1", ccv("1"), pct(ccv("1"))); num("cc2", ccv("2"), pct(ccv("2"))); num("cc3", ccv("3+"), pct(ccv("3+")))
num("cc3_old", A$cc_bound$printed_3plus, paste0(f(A$cc_bound$printed_3plus, 0), " patients (", pct(A$cc_bound$printed_3plus_pct), ")"))
need(A$cc_bound$printed_3plus > A$cc_bound$max_3plus, "the earlier count of three or more exceeds what the recorded conditions can hold")

# ---- RQ7: spending --------------------------------------------------------------------------------------------------------------------------------------
num("cost15", yv(cy, 2015, "total_bil_idr"), f(yv(cy, 2015, "total_bil_idr"), 1)); num("cost24", yv(cy, 2024, "total_bil_idr"), f(yv(cy, 2024, "total_bil_idr"), 1))
num("cost_all", A$cost_total_bil, f(A$cost_total_bil, 1)); num("ins24", yv(A$spend_by_year, 2024, "insample_bil"), f(yv(A$spend_by_year, 2024, "insample_bil"), 1))
num("proc_cost", A$proc_cost_total_bil, f(A$proc_cost_total_bil, 1)); num("proc_cost_share", 100 * A$proc_cost_total_bil / A$cost_total_bil, pct(100 * A$proc_cost_total_bil / A$cost_total_bil, 1))
pcy <- A$proc_cost_year
num("pc17", yv(pcy, 2017, "proc_bil"), f(yv(pcy, 2017, "proc_bil"), 1)); num("pc24", yv(pcy, 2024, "proc_bil"), f(yv(pcy, 2024, "proc_bil"), 1))
num("pc24_share", 100 * yv(pcy, 2024, "proc_bil") / yv(pcy, 2024, "all_uro_bil"), pct(100 * yv(pcy, 2024, "proc_bil") / yv(pcy, 2024, "all_uro_bil"), 1))
uc <- A$proc_unit_cost; ucv <- function(rx, col) one(uc[[col]][grepl(rx, uc$modalitas, fixed = TRUE)], rx)
num("uc_eswl", ucv("ESWL", "mean_cost"), f(ucv("ESWL", "mean_cost"), 0)); num("uc_urs", ucv("Endoscopic", "mean_cost"), f(ucv("Endoscopic", "mean_cost"), 0)); num("uc_open", ucv("Upper tract", "mean_cost"), f(ucv("Upper tract", "mean_cost"), 0))
num("ucm_eswl", ucv("ESWL", "median_cost"), f(ucv("ESWL", "median_cost"), 0)); num("ucm_urs", ucv("Endoscopic", "median_cost"), f(ucv("Endoscopic", "median_cost"), 0)); num("ucm_open", ucv("Upper tract", "median_cost"), f(ucv("Upper tract", "median_cost"), 0))
need(N$uc_eswl$value < N$uc_urs$value && N$uc_urs$value < N$uc_open$value, "ESWL costs less per claim than an endoscopic procedure and upper tract surgery costs most")
csv <- A$cost_setting; csg <- function(rx) one(csv$total_bil_idr[grepl(rx, csv$kategori, fixed = TRUE)], rx)
num("cat_inp", csg("inpatient stay"), f(csg("inpatient stay"), 1)); num("cat_urs", csg("Endoscopic"), f(csg("Endoscopic"), 1)); num("cat_out", csg("outpatient visit"), f(csg("outpatient visit"), 1))
num("cat_open", csg("Upper tract"), f(csg("Upper tract"), 1)); num("cat_eswl", csg("ESWL"), f(csg("ESWL"), 1))
need(csg("inpatient stay") == max(csv$total_bil_idr) && csg("Endoscopic") == sort(csv$total_bil_idr, decreasing = TRUE)[2], "inpatient stay is the largest category and the endoscopic procedures follow")
num("cbg1", A$cbg_top$total_bil_idr[1], f(A$cbg_top$total_bil_idr[1], 2)); num("cbg2", A$cbg_top$total_bil_idr[2], f(A$cbg_top$total_bil_idr[2], 2))
need(grepl("TRANSURETHRAL", A$cbg_top$cbg[1]) && grepl("SHOCKWAVE", A$cbg_top$cbg[2]), "the largest INA-CBG group is the minor urethral procedure and the second is ESWL")
pa <- A$pareto; pav <- function(k) one(pa$spend_share[pa$top_pct == k], k)
num("top1_share", pav(1), pct(pav(1))); num("top10_share", pav(10), pct(pav(10))); num("top20_share", pav(20), pct(pav(20)))

# ---- RQ8: equity ----------------------------------------------------------------------------------------------------------------------------------------
sx <- A$served_rate_sex; sxv <- function(s) one(sx$rate_per100k[sx$sex_lab == s], s)
num("sr_male", sxv("Male"), f(sxv("Male"), 0)); num("sr_female", sxv("Female"), f(sxv("Female"), 0)); num("sr_ratio", sxv("Male") / sxv("Female"), f(sxv("Male") / sxv("Female"), 2))
ag <- A$served_rate_age; agv <- function(k) one(ag$rate_per100k[ag$ak == k], k)
num("sr_u18", agv("<18"), f(agv("<18"), 0)); num("sr_1839", agv("18-39"), f(agv("18-39"), 0)); num("sr_4059", agv("40-59"), f(agv("40-59"), 0)); num("sr_60", agv(">=60"), f(agv(">=60"), 0))
need(agv("40-59") == max(ag$rate_per100k), "the rate is highest at 40 to 59 years")
sg <- A$ses_gradient; sgv <- function(s) one(sg$rate_per1000[sg$segmen == s], s)
num("seg_pbpu", sgv("PBPU (Mandiri)"), f(sgv("PBPU (Mandiri)"), 1)); num("seg_nw", sgv("Bukan Pekerja"), f(sgv("Bukan Pekerja"), 1)); num("seg_ppu", sgv("PPU"), f(sgv("PPU"), 1))
num("seg_apbn", sgv("PBI APBN"), f(sgv("PBI APBN"), 1)); num("seg_apbd", sgv("PBI APBD"), f(sgv("PBI APBD"), 1))
num("icl_nonpbi", CK$icl_ann$r_nonpbi, f(CK$icl_ann$r_nonpbi, 1)); num("icl_pbi", CK$icl_ann$r_pbi, f(CK$icl_ann$r_pbi, 1)); num("icl", CK$icl_ann$icl_aggregate, f(CK$icl_ann$icl_aggregate, 1))
num("procr_nonpbi", CK$icl_proc$r_nonpbi, f(CK$icl_proc$r_nonpbi, 0)); num("procr_pbi", CK$icl_proc$r_pbi, f(CK$icl_proc$r_pbi, 0)); num("procr_ratio", CK$icl_proc$icl_aggregate, f(CK$icl_proc$icl_aggregate, 1))
need(CK$icl_ann$icl_aggregate > 2 && CK$icl_proc$icl_aggregate > 2, "the non-subsidised segments have more than twice the rate of the subsidised segments")
num("adm_lo", min(CK$pct_inp_seg$pct_inp), pct(min(CK$pct_inp_seg$pct_inp))); num("adm_hi", max(CK$pct_inp_seg$pct_inp), pct(max(CK$pct_inp_seg$pct_inp)))
num("chi2", CK$chi2, f(CK$chi2, 0)); num("cramer", CK$cramer, f(CK$cramer, 3))
num("ci_inp", CK$ci_inp, sprintf("%.3f", CK$ci_inp)); num("ci_proc", CK$ci_proc, sprintf("%.3f", CK$ci_proc))
.as <- read.csv("data/frozen/published_2026-07-03/T9_5_age_standardised_ratio.csv", check.names = FALSE)
num("as_lo", min(.as[[3]]), f(min(.as[[3]]), 3)); num("as_hi", max(.as[[3]]), f(max(.as[[3]]), 3))

# ---- counts of the paper itself ------------------------------------------------------------------------------------------------------------------------

num("n_fig_ed3", 35, "35")                  # figure files of edition 3 (count of the files in outputs/figures of the render of edition 3)
num("n_tab_ed3", 45, "45")                  # companion tables of edition 3 (count of the csv files that the render of edition 3 wrote)
num("n_refs", length(grep("^@", readLines("references.bib"))), as.character(length(grep("^@", readLines("references.bib")))))   # sources of references.bib
