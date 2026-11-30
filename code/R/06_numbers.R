# Step 6. The number register: every number quoted in the text of the paper is computed here once and read in the text as N$key$text. The numbers
# come from the aggregate tables of list A (R/01_bundle.R, R/02_corrections.R), from the patient table A$pt, or, for numbers of the literature, from
# the source named in the comment of the line. Also holds the calculations that the exhibits of Section 3 and 5.8 read (the validator and the
# inequality measures). Reads list A and the helpers of R/05_text_helpers.R; writes nothing (outputs/_numbers.csv is written at the end of the render).

fm  <- function(x, d = 0) f(x, d)                          # a count or a number with d decimals
pp  <- function(x, d = 1) pct(x, d)                        # x already in per cent
mil <- function(x, d = 2) paste(f(x / 1e6, d), "million")  # a count in millions
rg  <- function(key, value, text) invisible(num(key, value, text))
get1 <- function(df, col, ...) { w <- Reduce(`&`, list(...), TRUE); w[is.na(w)] <- FALSE; v <- df[[col]][w]; stopifnot(length(v) == 1); v }
at  <- function(df, yr, col) get1(df, col, df$yr == yr)
starts <- function(x, p) startsWith(as.character(x), p)

## ---- calculations read by the exhibits ---------------------------------------------------------------------------------------
# validator of the aggregate tables (Table Q2 of edition 3), reads A$age_dist, A$table1_n, A$table1, A$pt, A$pareto, A$cfr_by_age, A$ses_gradient
validator_table <- function() {
  mkrow <- function(name, obs, exp, pass, tol = "") tibble(Check = name, Observed = obs, Expected = exp, Status = ifelse(pass, "OK", "FLAG"), Tolerance = tol)
  adraw <- as.numeric(A$age_dist$raw_pts); adwt <- as.numeric(A$age_dist$wt_pts)
  cohortN <- as.numeric(A$table1_n$raw[A$table1_n$kolom == "Overall"])
  c3 <- A$table1 |> group_by(char) |> summarise(s = sum(Overall, na.rm = TRUE), .groups = "drop")
  c3w <- c3$s[which.max(abs(c3$s - 100))]
  served_pts <- nrow(A$pt); inp_pts <- sum(A$pt$any_inp)
  pp_ <- A$pareto; ca <- A$cfr_by_age; sgv <- A$ses_gradient
  b2 <- all(adwt >= adraw)
  b5 <- all(pp_$spend_share >= 0 & pp_$spend_share <= 100) & !is.unsorted(pp_$spend_share)
  b6 <- all(ca$cfr_pct >= 0 & ca$cfr_pct <= 100)
  b7 <- all(is.finite(sgv$rate_per1000) & sgv$rate_per1000 > 0)
  bind_rows(
    mkrow("Children in the age groups add up to no more than the cohort", sprintf("%.0f", sum(adraw)), sprintf("%.0f", cohortN), sum(adraw) <= cohortN),
    mkrow("Weighted counts are at least the sample counts", as.character(as.integer(b2)), "1", b2),
    mkrow("Percentages of each characteristic in the table of characteristics of children add up to about 100", sprintf("%.1f", c3w), "100", abs(c3w - 100) <= 1.5, "plus or minus 1.5"),
    mkrow("Children served are at least the children with an admission", sprintf("%.0f", served_pts), sprintf("%.0f", inp_pts), served_pts >= inp_pts),
    mkrow("Shares of spending lie between 0 and 100 and do not fall", as.character(as.integer(b5)), "1", b5),
    mkrow("Case fatality by age lies between 0 and 100", as.character(as.integer(b6)), "1", b6),
    mkrow("Served rate in every segment is a positive number", as.character(as.integer(b7)), "1", b7))
}
VAL <- validator_table()

# inequality measures of Table I6 and Table I7 of edition 3 (the code of edition 3, moved here so that the text can quote the results)
SEG_EN <- c("Bukan Pekerja" = "Non-worker", "PBI APBD" = "PBI APBD (local-subsidised)", "PBI APBN" = "PBI APBN (central-subsidised)",
            "PBPU (Mandiri)" = "PBPU (self-paying)", "PPU" = "PPU")
seg_lev <- names(SEG_EN)
ptx <- A$pt |> filter(seg_lab %in% seg_lev)
SESG <- ptx |> group_by(seg_lab) |> summarise(n = n(), pct_pos = round(100 * sum(w * any_inp) / sum(w), 1), .groups = "drop") |> arrange(seg_lab)
tab_inp <- table(ptx$seg_lab, ptx$any_inp)
CTEST <- suppressWarnings(chisq.test(tab_inp, correct = FALSE))
CRAMV <- sqrt(as.numeric(CTEST$statistic) / (sum(tab_inp) * (min(dim(tab_inp)) - 1)))
source("R/arc_equity.R")
sg_ <- A$ses_gradient; sgi_ <- A$ses_gradient_inp
r_all <- sg_$u5_wt / sg_$genpop_wt                       # rates from the raw numerator and denominator, not the rounded column
r_inp <- sgi_$inp_wt / sgi_$genpop_wt
CI_ALL  <- arc_ci(sg_$segmen,  sg_$genpop_wt,  r_all, index = "kakwani")
CI_INP  <- arc_ci(sgi_$segmen, sgi_$genpop_wt, r_inp, index = "kakwani")
ICL_ALL <- arc_icl(sg_$segmen,  sg_$genpop_wt,  r_all * 1000)
ICL_INP <- arc_icl(sgi_$segmen, sgi_$genpop_wt, r_inp * 1000)

## ---- literature (each figure is the figure of the source named; each abstract was read) ------------------------------------------
rg("perin_deaths", 5.30, "5.30"); rg("perin_preterm", 17.7, "17.7%"); rg("perin_lri", 13.9, "13.9%"); rg("perin_intra", 11.6, "11.6%"); rg("perin_diar", 9.1, "9.1%")   # Perin 2022, abstract (2019)
rg("who_pd_share", 23, "23%"); rg("who_pd_deaths", 1.17, "1.17")                                                  # WHO 2024 guideline, overview (2021; deaths in millions)
rg("gbd_lri_deaths", 652572, "652,572"); rg("gbd_diar_deaths", 446000, "446,000")                                  # GBD 2016 collaborators 2018, abstracts (deaths under five in 2016)
rg("lawn_neo", 2.9, "2.9"); rg("lawn_small", 80, "80%")                                                           # Lawn 2014, abstract
rg("khasanah_ari0", 64.01, "64.01%"); rg("khasanah_ari1", 76.75, "76.75%")                                        # Khasanah 2023, abstract (acute respiratory infection, 2002 and 2017)
rg("titaley_nocare", 25, "25%"); rg("titaley_n", 1408, "1,408")                                                   # Titaley 2020, abstract
rg("erlangga_inp_c", 8.2, "8.2%"); rg("erlangga_inp_s", 1.8, "1.8%"); rg("erlangga_out_c", 7.9, "7.9%")           # Erlangga 2019, abstract
rg("solikha_irr_acute", 5.46, "5.46")                                                                             # Solikha 2026, abstract (0 to 14 years against 25 to 34 years, adjusted)
rg("cheng_n", 31864, "31,864")                                                                                    # Cheng 2025, abstract
rg("moy_all", 37, "37%"); rg("moy_visits", 42, "42%"); rg("moy_adm", 28, "28%"); rg("moy_countries", 20, "20")    # Moynihan 2021, abstract
rg("nurina_pre", 83.2, "83.2%"); rg("nurina_y1", 75.0, "75.0%")                                                   # Nurina 2026, abstract
rg("indra_healthy", 41.69, "41.69%")                                                                              # Indra 2026, abstract (healthy visits at Puskesmas, 2023 sample)

## ---- cohort, weights and checks -----------------------------------------------------------------------------------------------
cf <- A$cohort_flow
rg("n_cohort", cf$analytic_cohort, fm(cf$analytic_cohort)); rg("n_fkrtl_pts", cf$fkrtl_pts, fm(cf$fkrtl_pts))
rg("w_cohort", A$table1_n$wt[A$table1_n$kolom == "Overall"], fm(A$table1_n$wt[A$table1_n$kolom == "Overall"]))
rg("claims_hosp", A$meta$u5_fkrtl_claims, fm(A$meta$u5_fkrtl_claims)); rg("claim_rows", A$meta$mh_rows, fm(A$meta$mh_rows))
rg("w_min", min(A$pt$w), fm(min(A$pt$w), 1)); rg("w_max", max(A$pt$w), fm(max(A$pt$w), 0)); rg("w_med", median(A$pt$w), fm(median(A$pt$w), 1))
rg("denom_raw", A$u5_denom$raw, fm(A$u5_denom$raw))
rg("val_ok", sum(VAL$Status == "OK"), fm(sum(VAL$Status == "OK"))); rg("val_n", nrow(VAL), fm(nrow(VAL)))

## ---- RQ1: children served per year --------------------------------------------------------------------------------------------
sy <- A$served_year
for (y in c(15, 17, 19, 21, 22, 23, 24)) rg(paste0("w", y), at(sy, 2000 + y, "wt_pts"), fm(at(sy, 2000 + y, "wt_pts")))
for (y in c(15, 22, 24)) rg(paste0("raw", y), at(sy, 2000 + y, "raw_pts"), fm(at(sy, 2000 + y, "raw_pts")))
rg("pand_drop", 100 * (1 - N$w21$value / N$w19$value), pp(100 * (1 - N$w21$value / N$w19$value)))
rg("ratio24_19", 100 * N$w24$value / N$w19$value, pp(100 * N$w24$value / N$w19$value))
fy <- A$fktp_year
for (y in c(19, 21, 24)) rg(paste0("fktp", y), at(fy, 2000 + y, "wt"), mil(at(fy, 2000 + y, "wt"), 1))
rg("fktp_drop", 100 * (1 - at(fy, 2021, "wt") / at(fy, 2019, "wt")), pp(100 * (1 - at(fy, 2021, "wt") / at(fy, 2019, "wt"))))
rg("fktp22", at(fy, 2022, "raw"), fm(at(fy, 2022, "raw")))
rg("fktp_lo", min(fy$raw[fy$yr != 2022]), fm(min(fy$raw[fy$yr != 2022]))); rg("fktp_hi", max(fy$raw[fy$yr != 2022]), fm(max(fy$raw[fy$yr != 2022])))
inc <- A$incidence
for (y in c(16, 22, 23, 24)) rg(paste0("new", y), at(inc, 2000 + y, "wt_new"), fm(at(inc, 2000 + y, "wt_new")))
ay <- A$acsc_year
rg("inp21", at(ay, 2021, "raw_all_adm"), fm(at(ay, 2021, "raw_all_adm"))); rg("inp22", at(ay, 2022, "raw_all_adm"), fm(at(ay, 2022, "raw_all_adm")))
xc <- read.csv("data/crosscheck_ages0to4_child_run.csv")      # engine run of 8 November 2026 for children 0 to 17: infants plus ages 1 to 4, same age rule
rg("e01_22", xc$children_sample[xc$yr == 2022], fm(xc$children_sample[xc$yr == 2022]))
m_ <- merge(xc, sy, by = "yr"); m_ <- m_[m_$yr != 2022, ]
rg("e01_agree", max(abs(m_$wt_pts / m_$children_weighted - 1)) * 100, pp(max(abs(m_$wt_pts / m_$children_weighted - 1)) * 100))

## ---- RQ2: profile and geography ------------------------------------------------------------------------------------------------
ad <- A$age_dist
rg("age_3_4", ad$pct[starts(ad$age_kat, "3-4")], pp(ad$pct[starts(ad$age_kat, "3-4")])); rg("age_inf", ad$pct[starts(ad$age_kat, "<1")], pp(ad$pct[starts(ad$age_kat, "<1")]))
rg("age_1", ad$pct[ad$age_kat == "1 year"], pp(ad$pct[ad$age_kat == "1 year"])); rg("age_2", ad$pct[ad$age_kat == "2 years"], pp(ad$pct[ad$age_kat == "2 years"]))
t1 <- A$table1
t1v <- function(char, level, col) get1(t1, col, t1$char == char, t1$level == level)
rg("male_overall", t1v("Sex", "Male", "Overall"), pp(t1v("Sex", "Male", "Overall"))); rg("male_pop", t1v("Sex", "Male", "GeneralPop"), pp(t1v("Sex", "Male", "GeneralPop")))
asx <- A$age_sex
rg("male_inf", get1(asx, "pct", starts(asx$age_kat, "<1"), asx$sex_lab == "Male"), pp(get1(asx, "pct", starts(asx$age_kat, "<1"), asx$sex_lab == "Male")))
rg("male_34", get1(asx, "pct", starts(asx$age_kat, "3-4"), asx$sex_lab == "Male"), pp(get1(asx, "pct", starts(asx$age_kat, "3-4"), asx$sex_lab == "Male")))
rg("inf_fkrtl", t1v("Age group", "<1 year (infant)", "FKRTL"), pp(t1v("Age group", "<1 year (infant)", "FKRTL"))); rg("inf_fktp", t1v("Age group", "<1 year (infant)", "FKTP"), pp(t1v("Age group", "<1 year (infant)", "FKTP")))
rg("ppu_served", t1v("Membership segment", "PPU", "Overall"), pp(t1v("Membership segment", "PPU", "Overall"))); rg("ppu_pop", t1v("Membership segment", "PPU", "GeneralPop"), pp(t1v("Membership segment", "PPU", "GeneralPop")))
ap <- "PBI APBN (central-subsidised)"
rg("apbn_served", t1v("Membership segment", ap, "Overall"), pp(t1v("Membership segment", ap, "Overall"))); rg("apbn_pop", t1v("Membership segment", ap, "GeneralPop"), pp(t1v("Membership segment", ap, "GeneralPop")))
rg("cl3_served", t1v("Care class", "Class III", "Overall"), pp(t1v("Care class", "Class III", "Overall"))); rg("cl3_pop", t1v("Care class", "Class III", "GeneralPop"), pp(t1v("Care class", "Class III", "GeneralPop")))
gi <- A$geo_island
rg("java_share", gi$pct[gi$island == "Java"], pp(gi$pct[gi$island == "Java"])); rg("java_pop", t1v("Island", "Java", "GeneralPop"), pp(t1v("Island", "Java", "GeneralPop")))
rg("mp_served", gi$pct[gi$island == "Maluku-Papua"], pp(gi$pct[gi$island == "Maluku-Papua"])); rg("mp_pop", t1v("Island", "Maluku-Papua", "GeneralPop"), pp(t1v("Island", "Maluku-Papua", "GeneralPop")))
gp <- A$geo_prov
rg("top5_share", sum(gp$pct[1:5]), pp(sum(gp$pct[1:5]))); rg("wj_share", gp$pct[gp$prov_name == "Jawa Barat"], pp(gp$pct[gp$prov_name == "Jawa Barat"]))

## ---- RQ3: pathway --------------------------------------------------------------------------------------------------------------
cv <- A$coverage
rg("cov_fktp", cv$pct[cv$grpc == "FKTP only"], pp(cv$pct[cv$grpc == "FKTP only"])); rg("cov_both", cv$pct[cv$grpc == "FKTP + FKRTL"], pp(cv$pct[cv$grpc == "FKTP + FKRTL"]))
rg("cov_fkrtl", cv$pct[cv$grpc == "FKRTL only"], pp(cv$pct[cv$grpc == "FKRTL only"]))
uy <- A$util_year
u24 <- function(l) uy$wt_visits[uy$yr == 2024 & uy$lvl == l]
rg("util24_fktp", u24("fktp"), mil(u24("fktp"))); rg("util24_out", u24("fkrtl_out"), mil(u24("fkrtl_out"))); rg("util24_inp", u24("fkrtl_inp"), mil(u24("fkrtl_inp")))
rr <- A$referral_rate_year
for (y in c(17, 18, 19, 24)) rg(paste0("ref", y), at(rr, 2000 + y, "pct_via_fktp"), pp(at(rr, 2000 + y, "pct_via_fktp")))
rg("ref_lo", min(rr$pct_via_fktp[rr$yr >= 2019]), pp(min(rr$pct_via_fktp[rr$yr >= 2019])))
rt <- A$referrer_type
rg("ref_hosp", rt$pct[rt$perujuk == "Hospital"], pp(rt$pct[rt$perujuk == "Hospital"])); rg("ref_pkm", rt$pct[rt$perujuk == "Puskesmas"], pp(rt$pct[rt$perujuk == "Puskesmas"]))
rg("ref_clinic", rt$pct[rt$perujuk == "Primary clinic"], pp(rt$pct[rt$perujuk == "Primary clinic"])); rg("ref_gp", rt$pct[rt$perujuk == "General practitioner"], pp(rt$pct[rt$perujuk == "General practitioner"]))
rg("ref_tot", sum(rt$raw), fm(sum(rt$raw)))
rgo <- A$referral_geo; tot_ <- as.numeric(rgo$tot)
rg("refgeo_same", 100 * rgo$same_kab / tot_, pp(100 * rgo$same_kab / tot_)); rg("refgeo_cross_kab", 100 * rgo$cross_kab / tot_, pp(100 * rgo$cross_kab / tot_))
rg("refgeo_cross_prov", 100 * rgo$cross_prov / tot_, pp(100 * rgo$cross_prov / tot_))
mf <- A$mf_geo
rg("mf_prov", mf$same_prov, pp(mf$same_prov)); rg("mf_kab", mf$same_kab, pp(mf$same_kab)); rg("mf_tot", as.numeric(mf$tot), fm(as.numeric(mf$tot)))

## ---- RQ4: reasons for care ------------------------------------------------------------------------------------------------------
tg <- A$top_groups; tf <- A$top_groups_fktp; tr_ <- A$top_groups_fkrtl
pc_ <- function(d, p) d$pct_claims[starts(d$grp, p)][1]
rg("cl_urti", pc_(tg, "Acute upper"), pp(pc_(tg, "Acute upper"))); rg("cl_symp", pc_(tg, "General symptoms"), pp(pc_(tg, "General symptoms")))
rg("cl_z", pc_(tg, "Examination"), pp(pc_(tg, "Examination"))); rg("cl_diar", pc_(tg, "Diarrhoea"), pp(pc_(tg, "Diarrhoea")))
rg("cl_peri", pc_(tg, "Perinatal"), pp(pc_(tg, "Perinatal"))); rg("cl_pneu", pc_(tg, "Pneumonia"), pp(pc_(tg, "Pneumonia")))
rg("other_share", pc_(tg, "Other"), pp(pc_(tg, "Other")))
rg("cl_fktp_urti", pc_(tf, "Acute upper"), pp(pc_(tf, "Acute upper"))); rg("cl_fkrtl_urti", pc_(tr_, "Acute upper"), pp(pc_(tr_, "Acute upper")))
rg("cl_fktp_peri", pc_(tf, "Perinatal"), pp(pc_(tf, "Perinatal"))); rg("cl_fkrtl_peri", pc_(tr_, "Perinatal"), pp(pc_(tr_, "Perinatal")))
rg("cl_fktp_pneu", pc_(tf, "Pneumonia"), pp(pc_(tf, "Pneumonia"))); rg("cl_fkrtl_pneu", pc_(tr_, "Pneumonia"), pp(pc_(tr_, "Pneumonia")))
cb <- A$cluster_burden
cbv <- function(p, col) cb[[col]][starts(cb$cluster, p)][1]
rg("cb_inp_peri", cbv("Perinatal", "inp_pts"), fm(cbv("Perinatal", "inp_pts"))); rg("cb_inp_diar", cbv("Diarrhoea", "inp_pts"), fm(cbv("Diarrhoea", "inp_pts")))
rg("cb_inp_pneu", cbv("Pneumonia", "inp_pts"), fm(cbv("Pneumonia", "inp_pts"))); rg("cb_inp_seiz", cbv("Seizure", "inp_pts"), fm(cbv("Seizure", "inp_pts")))
rg("cb_pts_peri", cbv("Perinatal", "raw_pts"), fm(cbv("Perinatal", "raw_pts")))
rg("cb_inp_share", 100 * cbv("Perinatal", "inp_pts") / cbv("Perinatal", "raw_pts"), pp(100 * cbv("Perinatal", "inp_pts") / cbv("Perinatal", "raw_pts")))
ct <- A$cluster_trend
ctv <- function(p, y, col) get1(ct, col, starts(ct$cluster, p), ct$yr == y)
rg("tr24_urti", ctv("Acute upper", 2024, "wt_pts"), fm(ctv("Acute upper", 2024, "wt_pts"))); rg("tr24_diar", ctv("Diarrhoea", 2024, "wt_pts"), fm(ctv("Diarrhoea", 2024, "wt_pts")))
rg("tr24_peri", ctv("Perinatal", 2024, "wt_pts"), fm(ctv("Perinatal", 2024, "wt_pts"))); rg("tr24_pneu", ctv("Pneumonia", 2024, "wt_pts"), fm(ctv("Pneumonia", 2024, "wt_pts")))
rg("tr24_dengue", ctv("Dengue", 2024, "wt_pts"), fm(ctv("Dengue", 2024, "wt_pts")))
rg("mal15", ctv("Malnutrition", 2015, "raw_pts"), fm(ctv("Malnutrition", 2015, "raw_pts"))); rg("mal24", ctv("Malnutrition", 2024, "raw_pts"), fm(ctv("Malnutrition", 2024, "raw_pts")))
ss <- A$setting_split
rg("set_out", ss$raw[starts(ss$setting, "Outpatient")], fm(ss$raw[starts(ss$setting, "Outpatient")])); rg("set_inp", ss$raw[starts(ss$setting, "Inpatient")], fm(ss$raw[starts(ss$setting, "Inpatient")]))
rg("setw_out", ss$wt[starts(ss$setting, "Outpatient")], mil(ss$wt[starts(ss$setting, "Outpatient")], 1)); rg("setw_inp", ss$wt[starts(ss$setting, "Inpatient")], mil(ss$wt[starts(ss$setting, "Inpatient")], 1))
rg("set_inp_share", 100 * ss$wt[starts(ss$setting, "Inpatient")] / sum(ss$wt), pp(100 * ss$wt[starts(ss$setting, "Inpatient")] / sum(ss$wt)))
rg("set_out_share", 100 * ss$wt[starts(ss$setting, "Outpatient")] / sum(ss$wt), pp(100 * ss$wt[starts(ss$setting, "Outpatient")] / sum(ss$wt)))
rg("los_mean", A$los$mean_los, fm(A$los$mean_los, 1)); rg("los_med", A$los$median_los, fm(A$los$median_los, 0))
lc <- A$los_cluster
for (k in c("pneu", "peri", "dengue", "diar")) {
  p <- c(pneu = "Pneumonia", peri = "Perinatal", dengue = "Dengue", diar = "Diarrhoea")[[k]]
  rg(paste0("los_", k), lc$mean_los[starts(lc$cluster, p)], fm(lc$mean_los[starts(lc$cluster, p)], 1))
}
lcl <- A$los_class
rg("los_a", lcl$mean_los[lcl$kelas_rs == "Class A hospital"], fm(lcl$mean_los[lcl$kelas_rs == "Class A hospital"], 1))
rg("los_c", lcl$mean_los[lcl$kelas_rs == "Class C hospital"], fm(lcl$mean_los[lcl$kelas_rs == "Class C hospital"], 1)); rg("los_c_n", lcl$n_inp[lcl$kelas_rs == "Class C hospital"], fm(lcl$n_inp[lcl$kelas_rs == "Class C hospital"]))
sv <- A$severity_dist
rg("sev_mild", sv$raw[sv$sev == "2. Mild"], fm(sv$raw[sv$sev == "2. Mild"])); rg("sev_mod", sv$raw[sv$sev == "3. Moderate"], fm(sv$raw[sv$sev == "3. Moderate"]))
rg("sev_sev", sv$raw[sv$sev == "4. Severe"], fm(sv$raw[sv$sev == "4. Severe"])); rg("sev_tot", sum(sv$raw), fm(sum(sv$raw)))
rg("icu_pct", A$icu_proxy$pct_icu, pp(A$icu_proxy$pct_icu, 2))
ey <- A$emergency_year
rg("igd_lo", min(ey$pct_igd), pp(min(ey$pct_igd))); rg("igd_hi", max(ey$pct_igd), pp(max(ey$pct_igd))); rg("igd24", at(ey, 2024, "pct_igd"), pp(at(ey, 2024, "pct_igd")))
ow <- A$ownership
rg("own_priv", ow$raw[ow$owner == "Private"], fm(ow$raw[ow$owner == "Private"])); rg("own_pub", ow$raw[ow$owner == "Public"], fm(ow$raw[ow$owner == "Public"]))

## ---- RQ5: preventable care and deaths -------------------------------------------------------------------------------------------
ci <- A$cfr_inp
rg("deaths_tot", ci$n_death, fm(ci$n_death)); rg("adm_tot", ci$n_inp, fm(ci$n_inp)); rg("cfr", ci$cfr_pct, pp(ci$cfr_pct, 2))
ca <- A$cfr_by_age
for (k in c("inf", "1", "2", "34")) {
  p <- c(inf = "<1", `1` = "1 year", `2` = "2 years", `34` = "3-4")[[k]]
  rg(paste0("cfr_", k), ca$cfr_pct[starts(ca$age_kat, p)], pp(ca$cfr_pct[starts(ca$age_kat, p)], 2))
}
cc <- A$cfr_by_cluster
for (k in c("mal", "pneu", "peri", "dengue", "diar")) {
  p <- c(mal = "Malnutrition", pneu = "Pneumonia", peri = "Perinatal", dengue = "Dengue", diar = "Diarrhoea")[[k]]
  rg(paste0("cfr_", k), cc$cfr_pct[starts(cc$cluster, p)], pp(cc$cfr_pct[starts(cc$cluster, p)], 2))
}
rg("cfr_mal_d", cc$n_death[starts(cc$cluster, "Malnutrition")], fm(cc$n_death[starts(cc$cluster, "Malnutrition")])); rg("cfr_mal_n", cc$n_inp[starts(cc$cluster, "Malnutrition")], fm(cc$n_inp[starts(cc$cluster, "Malnutrition")]))
md <- A$mort_inhosp
for (y in c(15, 16, 17, 18, 24)) rg(paste0("deaths", y), at(md, 2000 + y, "raw_deaths"), fm(at(md, 2000 + y, "raw_deaths")))
rg("deaths16w", at(md, 2016, "wt_deaths"), fm(at(md, 2016, "wt_deaths"))); rg("deaths17w", at(md, 2017, "wt_deaths"), fm(at(md, 2017, "wt_deaths")))
rg("adm18", at(ay, 2018, "raw_all_adm"), fm(at(ay, 2018, "raw_all_adm"))); rg("adm24", at(ay, 2024, "raw_all_adm"), fm(at(ay, 2024, "raw_all_adm")))
rg("adm_drop1617", 100 * (1 - at(ay, 2017, "raw_all_adm") / at(ay, 2016, "raw_all_adm")), pp(100 * (1 - at(ay, 2017, "raw_all_adm") / at(ay, 2016, "raw_all_adm"))))
for (y in c(15, 16, 17, 20, 22, 23, 24)) rg(paste0("acsc", y), at(ay, 2000 + y, "pct_acsc"), pp(at(ay, 2000 + y, "pct_acsc")))
rg("acsc24n", at(ay, 2024, "raw_acsc_adm"), fm(at(ay, 2024, "raw_acsc_adm"))); rg("acsc24d", at(ay, 2024, "raw_all_adm"), fm(at(ay, 2024, "raw_all_adm")))
rd <- A$readmission
rg("readm_n", rd$n_adm_seq, fm(rd$n_adm_seq)); rg("readm_30", rd$n_readmit30, fm(rd$n_readmit30)); rg("readm_pct", rd$pct_readmit30, pp(rd$pct_readmit30))

## ---- RQ6: co-conditions ---------------------------------------------------------------------------------------------------------
co <- A$comorbid
cop <- function(p, col = "pct") co[[col]][starts(co$kondisi, p)][1]
rg("co_peri", cop("Neonatal"), pp(cop("Neonatal"))); rg("co_peri_n", cop("Neonatal", "n_pts"), fm(cop("Neonatal", "n_pts")))
rg("co_diar", cop("Diarrhoea"), pp(cop("Diarrhoea"))); rg("co_pneu", cop("Pneumonia"), pp(cop("Pneumonia"))); rg("co_seiz", cop("Seizure"), pp(cop("Seizure")))
rg("co_cong", cop("Congenital"), pp(cop("Congenital"))); rg("co_tb", cop("Tuberculosis"), pp(cop("Tuberculosis"))); rg("co_dengue", cop("Dengue"), pp(cop("Dengue")))
rg("co_anaemia", cop("Anaemia"), pp(cop("Anaemia"))); rg("co_mal", cop("Malnutrition"), pp(cop("Malnutrition"))); rg("co_asthma", cop("Asthma"), pp(cop("Asthma")))

## ---- RQ7: spending ----------------------------------------------------------------------------------------------------------------
cy <- A$cost_year
for (y in c(15, 16, 20, 23, 24)) rg(paste0("cost", y), at(cy, 2000 + y, "total_bil_idr"), fm(at(cy, 2000 + y, "total_bil_idr"), 1))
rg("costmean24", at(cy, 2024, "mean_cost"), fm(at(cy, 2024, "mean_cost"))); rg("costmed24", at(cy, 2024, "median_cost"), fm(at(cy, 2024, "median_cost")))
rg("costsamp24", at(cy, 2024, "insample_bil_idr"), fm(at(cy, 2024, "insample_bil_idr"), 1))
cs <- A$cost_setting
rg("cost_total", sum(cs$total_bil_idr), fm(sum(cs$total_bil_idr), 1))
rg("cost_inp", cs$total_bil_idr[starts(cs$setting, "Inpatient")], fm(cs$total_bil_idr[starts(cs$setting, "Inpatient")], 1)); rg("cost_out", cs$total_bil_idr[starts(cs$setting, "Outpatient")], fm(cs$total_bil_idr[starts(cs$setting, "Outpatient")], 1))
rg("inp_share_decade", 100 * N$cost_inp$value / N$cost_total$value, pp(100 * N$cost_inp$value / N$cost_total$value))
rg("inp_share24", 100 * A$inp_cost_latest_bil_proj / at(cy, 2024, "total_bil_idr"), pp(100 * A$inp_cost_latest_bil_proj / at(cy, 2024, "total_bil_idr")))
rg("mean_inp", cs$mean_cost[starts(cs$setting, "Inpatient")], fm(cs$mean_cost[starts(cs$setting, "Inpatient")])); rg("mean_out", cs$mean_cost[starts(cs$setting, "Outpatient")], fm(cs$mean_cost[starts(cs$setting, "Outpatient")]))
cc2 <- A$cost_cluster
ccv <- function(p, col) cc2[[col]][starts(cc2$cluster, p)][1]
for (k in c("peri", "pneu", "diar")) {
  p <- c(peri = "Perinatal", pneu = "Pneumonia", diar = "Diarrhoea")[[k]]
  rg(paste0("cost_", k), ccv(p, "total_bil_idr"), fm(ccv(p, "total_bil_idr"), 1))
  rg(paste0("cost_", k, "_share"), 100 * ccv(p, "total_bil_idr") / N$cost_total$value, pp(100 * ccv(p, "total_bil_idr") / N$cost_total$value))
}
for (k in c("peri", "pneu", "anaemia")) {
  p <- c(peri = "Perinatal", pneu = "Pneumonia", anaemia = "Nutritional anaemia")[[k]]
  rg(paste0("costc_", k), ccv(p, "mean_cost"), fm(ccv(p, "mean_cost")))
}
cba <- A$cost_by_age
cbav <- function(p, col) cba[[col]][starts(cba$age_kat, p)][1]
rg("cost_inf", cbav("<1", "total_bil_idr"), fm(cbav("<1", "total_bil_idr"), 1)); rg("cost_1", cbav("1 year", "total_bil_idr"), fm(cbav("1 year", "total_bil_idr"), 1))
rg("cost_2", cbav("2 years", "total_bil_idr"), fm(cbav("2 years", "total_bil_idr"), 1)); rg("cost_34", cbav("3-4", "total_bil_idr"), fm(cbav("3-4", "total_bil_idr"), 1))
rg("cost_inf_share", 100 * cbav("<1", "total_bil_idr") / sum(cba$total_bil_idr), pp(100 * cbav("<1", "total_bil_idr") / sum(cba$total_bil_idr)))
rg("costa_inf", cbav("<1", "mean_cost"), fm(cbav("<1", "mean_cost"))); rg("costa_34", cbav("3-4", "mean_cost"), fm(cbav("3-4", "mean_cost")))
cbg <- A$cbg_top
rg("cbg1", cbg$total_bil_idr[1], fm(cbg$total_bil_idr[1], 1)); rg("cbg2", cbg$total_bil_idr[2], fm(cbg$total_bil_idr[2], 1))
vi <- grep("VENTILAS", cbg$cbg)
rg("cbg_vent_n", cbg$n_claims[vi], fm(cbg$n_claims[vi])); rg("cbg_vent_mean", cbg$mean_cost[vi], fm(cbg$mean_cost[vi]))
par_ <- A$pareto
for (p in c(1, 5, 10, 20)) rg(paste0("par", p), par_$spend_share[par_$top_pct == p], pp(par_$spend_share[par_$top_pct == p]))

## ---- RQ8: inequality --------------------------------------------------------------------------------------------------------------
sri <- A$served_rate_island
for (k in c("java", "sulawesi", "sumatra", "kalimantan", "bali", "mp")) {
  p <- c(java = "Java", sulawesi = "Sulawesi", sumatra = "Sumatra", kalimantan = "Kalimantan", bali = "Bali-Nusra", mp = "Maluku-Papua")[[k]]
  rg(paste0("rate_", k), sri$rate_per1000[sri$island == p], fm(sri$rate_per1000[sri$island == p]))
}
rg("ratio_java_mp", N$rate_java$value / N$rate_mp$value, fm(N$rate_java$value / N$rate_mp$value, 1))
spv <- A$served_rate_prov
for (k in c("dki", "aceh", "riau", "diy", "papua", "maluku", "wpapua", "ntt")) {
  p <- c(dki = "DKI Jakarta", aceh = "Aceh", riau = "Riau Islands", diy = "DI Yogyakarta", papua = "Papua", maluku = "Maluku", wpapua = "Papua Barat", ntt = "Nusa Tenggara Timur")[[k]]
  rg(paste0("rate_", k), spv$rate_per1000[spv$prov_name == p], fm(spv$rate_per1000[spv$prov_name == p]))
}
sgg <- A$ses_gradient; sgi <- A$ses_gradient_inp
segv <- function(d, p) d$rate_per1000[starts(d$segmen, p)][1]
for (k in c("ppu", "pbpu", "nw", "apbd", "apbn")) {
  p <- c(ppu = "PPU", pbpu = "PBPU", nw = "Non-worker", apbd = "PBI APBD", apbn = "PBI APBN")[[k]]
  rg(paste0("seg_", k), segv(sgg, p), fm(segv(sgg, p), 1)); rg(paste0("inp_", k), segv(sgi, p), fm(segv(sgi, p), 1))
}
rg("seg_ratio", N$seg_ppu$value / N$seg_apbn$value, fm(N$seg_ppu$value / N$seg_apbn$value, 1))
rp_ <- A$repr_index
rpv <- function(l) rp_$repr[rp_$level == l]
rg("ri_ppu", rpv("PPU"), fm(rpv("PPU"), 2)); rg("ri_pbpu", rpv("PBPU (self-paying)"), fm(rpv("PBPU (self-paying)"), 2)); rg("ri_apbd", rpv("PBI APBD (local-subsidised)"), fm(rpv("PBI APBD (local-subsidised)"), 2))
rg("ri_apbn", rpv("PBI APBN (central-subsidised)"), fm(rpv("PBI APBN (central-subsidised)"), 2)); rg("ri_java", rpv("Java"), fm(rpv("Java"), 2)); rg("ri_mp", rpv("Maluku-Papua"), fm(rpv("Maluku-Papua"), 2))
sgp <- function(l) SESG$pct_pos[SESG$seg_lab == l]
rg("sg_pbpu", sgp("PBPU (Mandiri)"), pp(sgp("PBPU (Mandiri)"))); rg("sg_ppu", sgp("PPU"), pp(sgp("PPU"))); rg("sg_apbd", sgp("PBI APBD"), pp(sgp("PBI APBD")))
rg("sg_nw", sgp("Bukan Pekerja"), pp(sgp("Bukan Pekerja"))); rg("sg_apbn", sgp("PBI APBN"), pp(sgp("PBI APBN")))
rg("chi", as.numeric(CTEST$statistic), fm(as.numeric(CTEST$statistic), 1)); rg("chi_df", as.integer(CTEST$parameter), fm(as.integer(CTEST$parameter)))
rg("cramer", CRAMV, fm(CRAMV, 3))
rg("ci_inp", CI_INP$CI, fm(CI_INP$CI, 3)); rg("icl_inp", ICL_INP$icl_aggregate, fm(ICL_INP$icl_aggregate, 2)); rg("icl_all", ICL_ALL$icl_aggregate, fm(ICL_ALL$icl_aggregate, 2))
N_OBJ <- length(A)                                         # objects of the engine bundle
