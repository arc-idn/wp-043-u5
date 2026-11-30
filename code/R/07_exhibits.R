# Step 7. The exhibits of the paper: one function per figure (ex_<id>) with the table that accompanies it, and one per table that stands alone (tb_<id>).
# A figure function draws the chart and stores its companion table in the list TBLS (printed in Appendix A.1); a table function returns its table.
# The code of every exhibit is the code of edition 3; only the title, the subtitle and the source line of a chart moved from inside the chart into its
# caption in the text, and a few labels were put into English. Every table is also written to outputs/tables/ by ctab() under the name of edition 3.
# Reads the objects of R/01_bundle.R and R/02_corrections.R and the helpers of R/04_house.R; writes outputs/tables/*.csv.

# Figure, Age distribution of U5 children served by JKN; reads A$age_dist of the frozen bundle. Companion table(s) kept in TBLS.
ex_a_age <- function() {
  ad <- A$age_dist
  p <- ggplot(ad, aes(reorder(age_kat, -wt_pts), wt_pts, fill=age_kat)) +
    geom_col(width=.7) + geom_text(aes(label=paste0(pct,"%")), vjust=-.4, size=3.6, family="Arial") +
    scale_fill_manual(values=pal9) + scale_y_continuous(labels=label_number(scale=1e-6, suffix=" m")) +
    labs(title="Age distribution of U5 children served by JKN", subtitle="Weighted unique patients, 2015-2024",
         x=NULL, y="Children (million, weighted)", caption="Source: regular BPJS claims. Infants <1 yr and 3-4 yrs are the two largest contributors.") +
    theme_arc() + y0() + theme(legend.position="none")
  ## companion table (Table A1. Age distribution of U5 children served)
  ctab(ad |> transmute(`Age group`=age_kat, `Weighted`=fmt(wt_pts), `Raw`=fmt(raw_pts), `%`=pct),
    title="Table A1. Age distribution of U5 children served")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, Sex composition by age group; reads A$age_sex of the frozen bundle. Companion table(s) kept in TBLS.
ex_a_agesex <- function() {
  p <- ggplot(A$age_sex, aes(age_kat, pct, fill=sex_lab)) +
    geom_col(position="dodge", width=.7) +
    scale_fill_manual(values=c(`Male`=ARC[["NAVY"]], `Female`=ARC[["AMBER"]])) +
    labs(title="Sex composition by age group", x=NULL, y="% within age group",
         caption="Source: regular BPJS claims.") + theme_arc() + y0()
  ## companion table (Table A2. Age x sex)
  ctab(A$age_sex |> transmute(`Age group`=age_kat, `Sex`=sex_lab, `Weighted`=fmt(wt_pts), `%`=pct),
    title="Table A2. Age x sex")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, U5 children served by JKN per year; reads A$served_year of the frozen bundle. Companion table(s) kept in TBLS.
ex_a_trend <- function() {
  sy <- A$served_year
  p <- ggplot(sy, aes(yr, wt_pts)) +
    geom_line(color=ARC[["NAVY"]], linewidth=1.1) + geom_point(color=ARC[["NAVY"]], size=2) +
    geom_area(fill=ARC[["BLUE"]], alpha=.12) +
    scale_x_continuous(breaks=sy$yr, labels=yr2(sy$yr)) +
    scale_y_continuous(labels=label_number(scale=1e-6, suffix=" m")) +
    labs(title="U5 children served by JKN per year", subtitle="Weighted unique patients; the 2020-2021 dip = pandemic impact",
         x="Year", y="Children (million)", caption="Source: regular BPJS claims.") + theme_arc() + y0()
  ## companion table (Table A3. U5 children served per year)
  ctab(sy |> transmute(Year=yr, `Weighted`=fmt(wt_pts), `Raw`=fmt(raw_pts)),
    title="Table A3. U5 children served per year")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, U5 children served by island; reads A$geo_island of the frozen bundle. Companion table(s) kept in TBLS.
ex_a_island <- function() {
  gi <- A$geo_island
  p <- ggplot(gi, aes(reorder(island, wt_pts), wt_pts, fill=island)) +
    geom_col(width=.7) + coord_flip() + scale_fill_manual(values=pal9) +
    geom_text(aes(label=paste0(pct,"%")), hjust=-.1, size=3.4, family="Arial") +
    scale_y_continuous(labels=label_number(scale=1e-6, suffix=" m"), expand=expansion(mult=c(0,.15))) +
    labs(title="U5 children served by island", x=NULL, y="Children (million, weighted)",
         caption="Source: regular BPJS claims.") + theme_arc() + theme(legend.position="none")
  ## companion table (Table A4. U5 children served by island)
  ctab(gi |> transmute(Island=island, `Weighted`=fmt(wt_pts), `Raw`=fmt(raw_pts), `%`=pct),
    title="Table A4. U5 children served by island")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, 12 provinces with the most U5 children served; reads A$geo_prov of the frozen bundle. Companion table(s) kept in TBLS.
ex_a_prov <- function() {
  gp <- head(A$geo_prov,12)
  p <- ggplot(gp, aes(reorder(prov_name, wt_pts), wt_pts, fill=island)) +
    geom_col(width=.7) + coord_flip() + scale_fill_manual(values=pal9) +
    scale_y_continuous(labels=label_number(scale=1e-6, suffix=" m")) +
    labs(title="12 provinces with the most U5 children served", x=NULL, y="Children (million)",
         caption="Source: regular BPJS claims.") + theme_arc()
  ## companion table (Table A5. Top 12 provinces)
  ctab(gp |> transmute(Province=prov_name, Island=island, `Weighted`=fmt(wt_pts), `%`=pct),
    title="Table A5. Top 12 provinces")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, U5 claims by condition group (all services); reads A$top_groups of the frozen bundle. Companion table(s) kept in TBLS.
ex_cl_all <- function() {
  tg <- A$top_groups |> filter(grp!="Other") |> head(11)
  p <- ggplot(tg, aes(reorder(grp, wt_claims), wt_claims, fill=grp)) +
    geom_col(width=.72) + coord_flip() + scale_fill_manual(values=rep(pal9,2)) +
    scale_y_continuous(labels=label_number(scale=1e-6, suffix=" m")) +
    labs(title="U5 claims by condition group (all services)", x=NULL,
         y="Claims (million, weighted)", caption="Source: regular BPJS claims. 'Other' is hidden.") +
    theme_arc() + theme(legend.position="none")
  ## companion table (Table CL1. U5 claims by condition group (all services))
  ctab(A$top_groups |> transmute(`Condition group`=grp, `Weighted claims`=fmt(wt_claims),
       `Raw claims`=fmt(raw_claims), `% of claims`=pct_claims, `Children (sample)`=fmt(raw_pts)),
    title="Table CL1. U5 claims by condition group (all services)")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, Condition mix: primary care vs hospital; reads A$top_groups_fktp, A$top_groups_fkrtl of the frozen bundle. Companion table(s) kept in TBLS.
ex_cl_split <- function() {
  fk <- A$top_groups_fktp |> filter(grp!="Other") |> head(7) |> mutate(src="FKTP")
  fr <- A$top_groups_fkrtl |> filter(grp!="Other") |> head(7) |> mutate(src="FKRTL")
  sp <- bind_rows(fk, fr)
  p <- ggplot(sp, aes(reorder(grp, pct_claims), pct_claims, fill=src)) +
    geom_col(position="dodge", width=.7) + coord_flip() +
    scale_fill_manual(values=c(FKTP=ARC[["BLUE"]], FKRTL=ARC[["NAVY"]])) +
    labs(title="Condition mix: primary care vs hospital", x=NULL, y="% of claims within level",
         caption="Source: regular BPJS claims.") + theme_arc()
  ## companion table (Table CL2. Condition groups in FKRTL)
  ctab(A$top_groups_fkrtl |> transmute(`Condition group`=grp, `% FKRTL claims`=pct_claims,
       `FKRTL claims (weighted)`=fmt(wt_claims)),
    title="Table CL2. Condition groups in FKRTL")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, U5 patients by disease group (raw); reads A$cluster_burden of the frozen bundle. Companion table(s) kept in TBLS.
ex_cl_burden <- function() {
  cb <- A$cluster_burden
  p <- ggplot(cb, aes(reorder(cluster, raw_pts), raw_pts, fill=cluster)) +
    geom_col(width=.72) + coord_flip() + scale_fill_manual(values=rep(pal9,2)) +
    scale_y_continuous(labels=label_comma()) +
    labs(title="U5 patients by disease group (raw)", x=NULL, y="Children (sample)",
         caption="Source: regular BPJS claims. One patient can fall into multiple groups.") +
    theme_arc() + theme(legend.position="none")
  ## companion table (Table CL3. Burden by U5 disease group)
  ctab(cb |> transmute(`Disease group`=cluster, `Children (sample)`=fmt(raw_pts),
       `Weighted claims`=fmt(wt_claims), `Children with an admission`=fmt(inp_pts)),
    title="Table CL3. Burden by U5 disease group",
    note="Children with an admission = children with at least one inpatient admission coded to the group.")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, Trend of patients served by disease group; reads A$cluster_trend of the frozen bundle. Companion table(s) kept in TBLS.
ex_cl_trend <- function() {
  ct <- A$cluster_trend
  p <- ggplot(ct, aes(yr, wt_pts, color=cluster)) +
    geom_line(linewidth=1) + geom_point(size=1.6) +
    scale_color_manual(values=pal9) +
    scale_x_continuous(breaks=unique(ct$yr), labels=yr2(unique(ct$yr))) +
    scale_y_continuous(labels=label_number(scale=1e-3, suffix=" k")) +
    labs(title="Trend of patients served by disease group", subtitle="Weighted patients per year",
         x="Year", y="Children (thousand, weighted)", caption="Source: regular BPJS claims.") +
    theme_arc() + y0() + theme(legend.position="bottom") + guides(color=guide_legend(ncol=1, title=NULL))
  ## companion table (Table CL4. Patients by group: 2019 vs 2024)
  ctab(ct |> filter(yr %in% c(2019,2024)) |> select(cluster,yr,wt_pts) |>
       pivot_wider(names_from=yr, values_from=wt_pts) |>
       transmute(`Disease group`=cluster, `2019 (weighted)`=fmt(`2019`), `2024 (weighted)`=fmt(`2024`)),
    title="Table CL4. Patients by group: 2019 vs 2024")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, U5 FKTP visits per year; reads A$fktp_year of the frozen bundle. Companion table(s) kept in TBLS.
ex_b_year <- function() {
  fy <- A$fktp_year
  p <- ggplot(fy, aes(yr, wt)) + geom_col(fill=ARC[["NAVY"]], width=.7) +
    scale_x_continuous(breaks=fy$yr, labels=yr2(fy$yr)) +
    scale_y_continuous(labels=label_number(scale=1e-6, suffix=" m")) +
    labs(title="U5 FKTP visits per year", x="Year", y="Visits (million, weighted)",
         caption="Source: regular BPJS claims (FKTP).") + theme_arc() + y0()
  ## companion table (Table B1. U5 FKTP visits per year)
  ctab(fy |> transmute(Year=yr, `Weighted visits`=fmt(wt), `Raw`=fmt(raw), `Children (sample)`=fmt(pts)),
    title="Table B1. U5 FKTP visits per year")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, U5 utilisation pattern by level; reads A$coverage of the frozen bundle. Companion table(s) kept in TBLS.
ex_b_cov <- function() {
  cov <- A$coverage |> filter(grpc!="Other")
  p <- ggplot(cov, aes(reorder(grpc, wt), wt, fill=grpc)) +
    geom_col(width=.65) + coord_flip() + scale_fill_manual(values=pal9) +
    geom_text(aes(label=paste0(pct,"%")), hjust=-.1, size=3.5, family="Arial") +
    scale_y_continuous(labels=label_number(scale=1e-6, suffix=" m"), expand=expansion(mult=c(0,.15))) +
    labs(title="U5 utilisation pattern by level", x=NULL, y="Children (million)",
         caption="Source: regular BPJS claims.") + theme_arc() + theme(legend.position="none")
  ## companion table (Table B2. Utilisation pattern by level)
  ctab(A$coverage |> transmute(`Level pattern`=grpc, `Weighted`=fmt(wt), `%`=pct),
    title="Table B2. Utilisation pattern by level")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, U5 service utilisation by level; reads A$util_year of the frozen bundle. Companion table(s) kept in TBLS.
ex_c_util <- function() {
  uy <- A$util_year
  p <- ggplot(uy, aes(yr, wt_visits, color=level)) + geom_line(linewidth=1) + geom_point(size=1.6) +
    scale_color_manual(values=c(`FKTP (Primary)`=ARC[["TEAL"]], `FKRTL Outpatient`=ARC[["BLUE"]], `FKRTL Inpatient`=ARC[["NAVY"]])) +
    scale_x_continuous(breaks=unique(uy$yr), labels=yr2(unique(uy$yr))) +
    scale_y_continuous(labels=label_number(scale=1e-6, suffix=" m")) +
    labs(title="U5 service utilisation by level", x="Year", y="Visits (million)",
         caption="Source: regular BPJS claims.") + theme_arc() + y0()
  ## companion table (Table C1. Utilisation by level (2019 & 2024))
  ctab(uy |> filter(yr %in% c(2019,2024)) |> transmute(Year=yr, Level=level, `Weighted`=fmt(wt_visits)),
    title="Table C1. Utilisation by level (2019 & 2024)")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, U5 FKRTL: outpatient vs inpatient; reads A$setting_split of the frozen bundle. Companion table(s) kept in TBLS.
ex_c_setting <- function() {
  ss <- A$setting_split
  p <- ggplot(ss, aes(reorder(setting, wt), wt, fill=setting)) + geom_col(width=.6) + coord_flip() +
    scale_fill_manual(values=c(`Inpatient (RITL)`=ARC[["NAVY"]], `Outpatient (RJTL)`=ARC[["BLUE"]])) +
    scale_y_continuous(labels=label_number(scale=1e-6, suffix=" m")) +
    labs(title="U5 FKRTL: outpatient vs inpatient", x=NULL, y="Claims (million, weighted)",
         caption="Source: regular BPJS claims.") + theme_arc() + theme(legend.position="none")
  ## companion table (Table C2. FKRTL setting)
  ctab(ss |> transmute(Setting=setting, `Weighted`=fmt(wt), `Raw`=fmt(raw)),
    title="Table C2. FKRTL setting")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, Mean length of stay by disease group; reads A$los_cluster of the frozen bundle. Companion table(s) kept in TBLS.
ex_c_los <- function() {
  lc <- A$los_cluster
  p <- ggplot(lc, aes(reorder(cluster, mean_los), mean_los, fill=cluster)) +
    geom_col(width=.65) + coord_flip() + scale_fill_manual(values=pal9) +
    geom_text(aes(label=rib(mean_los)), hjust=-.15, size=3.4, family="Arial") +
    scale_y_continuous(expand=expansion(mult=c(0,.15))) +
    labs(title="Mean length of stay by disease group", x=NULL, y="Days (mean)",
         caption="Source: regular BPJS claims (LOS = discharge date - admission date, 0-365 days).") +
    theme_arc() + theme(legend.position="none")
  ## companion table (Table C3. Length of stay (overall + by group))
  ctab(bind_rows(
     A$los |> transmute(Category="All U5 children", `n inpatient`=fmt(n_inp), `Mean LOS`=rib(mean_los),
       `Median`=round(median_los)),
     lc |> transmute(Category=cluster, `n inpatient`=fmt(n_inp), `Mean LOS`=rib(mean_los),
       `Median`=round(median_los))),
    title="Table C3. Length of stay (overall + by group)")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, Distribution of U5 inpatient severity (FKL23 level 2 = mild, 3 = moderate, 4 = severe); reads A$severity_dist (R/02_corrections.R). Companion table(s) kept in TBLS.
ex_c_sev <- function() {
  sv <- A$severity_dist |> filter(!sev %in% c("Not recorded", "Severe or not recorded"))
  sev_cap <- paste0("Source: regular BPJS claims (INA-CBG/FKL23 severity level: 2 = mild, 3 = moderate, 4 = severe).",
    if (!("4. Severe" %in% A$severity_dist$sev)) " The severe level (code 4) is counted with claims without a severity code, so it is not drawn here." else "")
  p <- ggplot(sv, aes(sev, wt, fill=sev)) + geom_col(width=.6) +
    scale_fill_manual(values=c(`2. Mild`=SEVCOL[1], `3. Moderate`=SEVCOL[2], `4. Severe`=SEVCOL[3])) +
    scale_y_continuous(labels=label_number(scale=1e-6, suffix=" m")) +
    labs(title="Distribution of U5 inpatient severity", x=NULL, y="Claims (million, weighted)",
         caption=sev_cap) + theme_arc() + y0() + theme(legend.position="none")
  ## companion table (Table C5: inpatient severity by FKL23 level)
  ctab(A$severity_dist |> transmute(Severity=sev, `Weighted`=fmt(wt), `Raw`=fmt(raw)),
    title="Table C5. Inpatient severity",
    note=paste0("FKL23 severity level of the U5 inpatient claims: 2 = mild, 3 = moderate, 4 = severe (1 is an outpatient label). The levels are counted by the FKL23 code of each claim."))
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, Proportion of FKRTL visits via ED; reads A$emergency_year of the frozen bundle. Companion table(s) kept in TBLS.
ex_c_igd <- function() {
  ey <- A$emergency_year
  p <- ggplot(ey, aes(yr, pct_igd)) + geom_line(color=ARC[["NAVY"]], linewidth=1.1) +
    geom_point(color=ARC[["NAVY"]], size=2) +
    scale_x_continuous(breaks=ey$yr, labels=yr2(ey$yr)) +
    labs(title="Proportion of FKRTL visits via ED", x="Year", y="% of FKRTL visits",
         caption="Source: regular BPJS claims (ED/emergency poly).") + theme_arc() + y0()
  ## companion table (Table C6. ED visits per year)
  ctab(ey |> transmute(Year=yr, `Weighted ED`=fmt(wt_igd), `% via ED`=pct_igd),
    title="Table C6. ED visits per year")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, U5 FKRTL claims by hospital ownership; reads A$ownership of the frozen bundle. Companion table(s) kept in TBLS.
ex_c_own <- function() {
  ow <- A$ownership |> filter(owner!="Other")
  p <- ggplot(ow, aes(reorder(owner, wt), wt, fill=owner)) + geom_col(width=.6) + coord_flip() +
    scale_fill_manual(values=c(Public=ARC[["NAVY"]], Private=ARC[["AMBER"]])) +
    scale_y_continuous(labels=label_number(scale=1e-6, suffix=" m")) +
    labs(title="U5 FKRTL claims by hospital ownership", x=NULL, y="Claims (million)",
         caption="Source: regular BPJS claims.") + theme_arc() + theme(legend.position="none")
  ## companion table (Table C7. Hospital ownership)
  ctab(A$ownership |> transmute(Ownership=owner, `Weighted`=fmt(wt), `Raw`=fmt(raw)),
    title="Table C7. Hospital ownership")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, Proportion of FKRTL inpatient care via FKTP referral; reads A$referral_rate_year of the frozen bundle. Companion table(s) kept in TBLS.
ex_d_ref <- function() {
  rr <- A$referral_rate_year
  p <- ggplot(rr, aes(yr, pct_via_fktp)) + geom_line(color=ARC[["NAVY"]], linewidth=1.1) +
    geom_point(color=ARC[["NAVY"]], size=2) +
    scale_x_continuous(breaks=rr$yr, labels=yr2(rr$yr)) +
    labs(title="Proportion of FKRTL inpatient care via FKTP referral", x="Year", y="% of hospital claims with a filled referral field",
         caption="Source: regular BPJS claims. FKP02 populated ~2018-2023.") + theme_arc() + y0()
  ## companion table (Table D1. Referral via FKTP per year)
  ctab(rr |> transmute(Year=yr, `% with a recorded referral`=pct_via_fktp), title="Table D1. Referral via FKTP per year")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, Referring facility type (U5 inpatient care); reads A$referrer_type of the frozen bundle. Companion table(s) kept in TBLS.
ex_d_type <- function() {
  rt <- A$referrer_type |> head(6)
  p <- ggplot(rt, aes(reorder(perujuk, raw), raw, fill=perujuk)) + geom_col(width=.65) + coord_flip() +
    scale_fill_manual(values=pal9) +
    geom_text(aes(label=paste0(pct,"%")), hjust=-.1, size=3.4, family="Arial") +
    scale_y_continuous(labels=label_comma(), expand=expansion(mult=c(0,.15))) +
    labs(title="Referring facility type (U5 inpatient care)", x=NULL, y="Claims (raw)",
         caption="Source: regular BPJS claims (FKL28).") + theme_arc() + theme(legend.position="none")
  ## companion table (Table D2. Referrer type)
  ctab(A$referrer_type |> transmute(Referrer=perujuk, `Claims`=fmt(raw), `%`=pct),
    title="Table D2. Referrer type")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, U5 inpatient CFR by age (U5MR proxy); reads A$cfr_by_age of the frozen bundle. Companion table(s) kept in TBLS.
ex_f_cfrage <- function() {
  ca <- A$cfr_by_age
  p <- ggplot(ca, aes(reorder(age_kat, ord), cfr_pct, fill=age_kat)) +
    geom_col(width=.65) + geom_text(aes(label=paste0(rib(cfr_pct),"%")), vjust=-.4, size=3.5, family="Arial") +
    scale_fill_manual(values=pal9) +
    labs(title="U5 inpatient CFR by age (U5MR proxy)", subtitle="The neonatal-infant gradient is the most vulnerable",
         x=NULL, y="CFR (%)", caption="Source: regular BPJS claims (FKL14=3 / inpatient).") +
    theme_arc() + y0() + theme(legend.position="none")
  ## companion table (Table F1. Inpatient CFR by age)
  ctab(ca |> transmute(`Age group`=age_kat, `n inpatient`=fmt(n_inp), `Deaths`=fmt(n_death), `CFR (%)`=cfr_pct),
    title="Table F1. Inpatient CFR by age")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, Inpatient CFR by disease group; reads A$cfr_by_cluster of the frozen bundle. Companion table(s) kept in TBLS.
ex_f_cfrcl <- function() {
  cc <- A$cfr_by_cluster
  # rule of 10: a group with fewer than 10 deaths shows no bar and its case fatality as n<10
  cf <- cc |> mutate(small = n_death > 0 & n_death < 10, lab = ifelse(small, "n<10", paste0(rib(cfr_pct), "%")), y = ifelse(small, 0, cfr_pct))
  p <- ggplot(cf, aes(reorder(cluster, cfr_pct), y, fill=cluster)) +
    geom_col(width=.65) + coord_flip() + scale_fill_manual(values=pal9) +
    geom_text(aes(label=lab), hjust=-.1, size=3.3, family="Arial") +
    scale_y_continuous(expand=expansion(mult=c(0,.18))) +
    labs(title="Inpatient CFR by disease group", x=NULL, y="CFR (%)",
         caption="Source: regular BPJS claims.") + theme_arc() + theme(legend.position="none")
  ## companion table (Table F2. CFR by disease group (where U5 children died))
  ctab(cc |> transmute(`Disease group`=cluster, `n inpatient`=fmt(n_inp), `Deaths`=fmt(n_death), `CFR (%)`=cfr_pct),
    title="Table F2. CFR by disease group (where U5 children died)")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, U5 in-hospital deaths per year (raw); reads A$mort_inhosp of the frozen bundle. Companion table(s) kept in TBLS.
ex_f_mort <- function() {
  mi <- A$mort_inhosp
  p <- ggplot(mi, aes(yr, raw_deaths)) + geom_col(fill=ARC[["NAVY"]], width=.7) +
    scale_x_continuous(breaks=mi$yr, labels=yr2(mi$yr)) +
    labs(title="U5 in-hospital deaths per year (raw)", x="Year", y="Deaths (raw)",
         caption="Source: regular BPJS claims (FKL14=3).") + theme_arc() + y0()
  ## companion table (Table F3. In-hospital deaths per year)
  ctab(mi |> transmute(Year=yr, `Deaths (raw)`=fmt(raw_deaths), `Weighted`=fmt(wt_deaths)),
    title="Table F3. In-hospital deaths per year")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, Proportion of U5 inpatient care for ACSC conditions; reads A$acsc_year of the frozen bundle. Companion table(s) kept in TBLS.
ex_f_acsc <- function() {
  ay <- A$acsc_year
  p <- ggplot(ay, aes(yr, pct_acsc)) + geom_col(fill=ARC[["NAVY"]], width=.7) +
    geom_text(aes(label=paste0(rib(pct_acsc),"%")), vjust=-.4, size=3, family="Arial") +
    scale_x_continuous(breaks=ay$yr, labels=yr2(ay$yr)) +
    labs(title="Proportion of U5 inpatient care for ACSC conditions", subtitle="High ACSC = a signal of weak primary/preventive care",
         x="Year", y="% inpatient = ACSC", caption="Source: regular BPJS claims. Paediatric ACSC (diarrhoea, pneumonia, asthma, ARI, VPD, seizures, nutrition).") +
    theme_arc() + y0()
  ## companion table (Table F4. Paediatric ACSC inpatient admissions per year)
  ctab(ay |> transmute(Year=yr, `ACSC inpatient admissions`=fmt(raw_acsc_adm), `Total inpatient admissions`=fmt(raw_all_adm), `% ACSC`=pct_acsc),
    title="Table F4. Paediatric ACSC inpatient admissions per year")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, Co-conditions in U5 children with hospital claims; reads A$comorbid (shares over the patients with hospital claims, R/02_corrections.R). Companion table(s) kept in TBLS.
ex_g <- function() {
  co <- A$comorbid
  p <- ggplot(co, aes(reorder(kondisi, n_pts), n_pts, fill=kondisi)) +
    geom_col(width=.7) + coord_flip() + scale_fill_manual(values=rep(pal9,2)) +
    geom_text(aes(label=paste0(rib(pct),"%")), hjust=-.1, size=3.3, family="Arial") +
    scale_y_continuous(labels=label_comma(), expand=expansion(mult=c(0,.15))) +
    labs(title="Co-conditions in U5 children with hospital claims", subtitle="Scan of the hospital diagnosis fields FKL15A + SDX (any claim); share of patients with hospital claims",
         x=NULL, y="Children (sample)", caption="Source: regular BPJS claims.") +
    theme_arc() + theme(legend.position="none")
  ## companion table (Table G1: co-conditions with the patient count and the share of patients with hospital claims)
  ctab(co |> transmute(`Co-condition`=kondisi, `Children (sample)`=fmt(n_pts), `% of children with hospital claims`=pct),
    title="Table G1. U5 co-conditions",
    note=sprintf("Denominator = %s children with hospital (FKRTL) claims, whose diagnosis fields were scanned (of %s children served). Scope = any claim (FKL15A + SDX).", fmt(N_FKRTL_PTS), fmt(N_SERVED_PTS)))
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, U5 FKRTL cost per year; reads A$cost_year of the frozen bundle. Companion table(s) kept in TBLS.
ex_h_year <- function() {
  cy <- A$cost_year
  p <- ggplot(cy, aes(yr, total_bil_idr)) + geom_col(fill=ARC[["NAVY"]], width=.7) +
    scale_x_continuous(breaks=cy$yr, labels=yr2(cy$yr)) +
    labs(title="U5 FKRTL cost per year", subtitle="IDR billion (FKL48 verified-paid, national projection)",
         x="Year", y="IDR billion", caption="Source: regular BPJS claims.") + theme_arc() + y0()
  ## companion table (Table H1. FKRTL cost per year)
  ctab(cy |> transmute(Year=yr, `Total (IDR billion)`=rib(total_bil_idr), `Mean cost`=fmt(mean_cost),
       `Median`=fmt(median_cost)), title="Table H1. FKRTL cost per year")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, U5 FKRTL cost by setting; reads A$cost_setting of the frozen bundle. Companion table(s) kept in TBLS.
ex_h_setting <- function() {
  cs <- A$cost_setting
  p <- ggplot(cs, aes(reorder(setting, total_bil_idr), total_bil_idr, fill=setting)) +
    geom_col(width=.6) + coord_flip() +
    scale_fill_manual(values=c(`Inpatient (RITL)`=ARC[["NAVY"]], `Outpatient (RJTL)`=ARC[["BLUE"]])) +
    labs(title="U5 FKRTL cost by setting", x=NULL, y="IDR billion",
         caption="Source: regular BPJS claims.") + theme_arc() + theme(legend.position="none")
  ## companion table (Table H2. Cost by setting)
  ctab(cs |> transmute(Setting=setting, `Total (IDR billion)`=rib(total_bil_idr), `Mean cost`=fmt(mean_cost)),
    title="Table H2. Cost by setting")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, U5 FKRTL cost by disease group (coded scope); reads A$cost_cluster of the frozen bundle. Companion table(s) kept in TBLS.
ex_h_cluster <- function() {
  cc2 <- A$cost_cluster
  p <- ggplot(cc2, aes(reorder(cluster, total_bil_idr), total_bil_idr, fill=cluster)) +
    geom_col(width=.72) + coord_flip() + scale_fill_manual(values=rep(pal9,2)) +
    labs(title="U5 FKRTL cost by disease group (coded scope)", x=NULL, y="IDR billion",
         caption="Source: regular BPJS claims. Scope = FKRTL claims coded to a disease group.") +
    theme_arc() + theme(legend.position="none")
  ## companion table (Table H3. Cost by disease group)
  ctab(cc2 |> transmute(`Disease group`=cluster, `Total (IDR billion)`=rib(total_bil_idr),
       `Claims`=fmt(n_claims), `Mean cost`=fmt(mean_cost)),
    title="Table H3. Cost by disease group")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, U5 FKRTL cost by age group; reads A$cost_by_age of the frozen bundle. Companion table(s) kept in TBLS.
ex_h_age <- function() {
  cba <- A$cost_by_age
  p <- ggplot(cba, aes(reorder(age_kat, ord), total_bil_idr, fill=age_kat)) +
    geom_col(width=.65) + scale_fill_manual(values=pal9) +
    labs(title="U5 FKRTL cost by age group", x=NULL, y="IDR billion",
         caption="Source: regular BPJS claims.") + theme_arc() + y0() + theme(legend.position="none")
  ## companion table (Table H4. Cost by age)
  ctab(cba |> transmute(`Age group`=age_kat, `Total (IDR billion)`=rib(total_bil_idr),
       `Claims`=fmt(n_claims), `Mean cost`=fmt(mean_cost)),
    title="Table H4. Cost by age")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, Cost concentration (Pareto); reads A$pareto of the frozen bundle. Companion table(s) kept in TBLS.
ex_h_pareto <- function() {
  pp <- A$pareto
  p <- ggplot(pp, aes(factor(top_pct), spend_share)) +
    geom_col(fill=ARC[["NAVY"]], width=.6) +
    geom_text(aes(label=paste0(rib(spend_share),"%")), vjust=-.4, size=3.6, family="Arial") +
    labs(title="Cost concentration (Pareto)", subtitle="Share of cost from the top N% most costly patients",
         x="Costliest share of children (% by spending)", y="% of total cost", caption="Source: regular BPJS claims.") +
    theme_arc() + y0()
  ## companion table (Table H6. Pareto cost concentration in U5 children)
  ctab(pp |> transmute(`Costliest % of children`=paste0(top_pct,"%"), `Share of cost (%)`=spend_share),
    title="Table H6. Pareto cost concentration in U5 children")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, U5 served-rate per 1,000 (by island); reads A$served_rate_island of the frozen bundle. Companion table(s) kept in TBLS.
ex_i_island <- function() {
  sri <- A$served_rate_island
  p <- ggplot(sri, aes(reorder(island, rate_per1000), rate_per1000, fill=island)) +
    geom_col(width=.65) + coord_flip() + scale_fill_manual(values=pal9) +
    geom_text(aes(label=fmt(rate_per1000)), hjust=-.1, size=3.4, family="Arial") +
    scale_y_continuous(expand=expansion(mult=c(0,.15))) +
    labs(title="U5 served-rate per 1,000 (by island)", x=NULL, y="Children served per 1,000 members",
         caption="Source: regular BPJS claims / regular U5 denominator.") +
    theme_arc() + theme(legend.position="none")
  ## companion table (Table I1. Served-rate by island)
  ctab(sri |> transmute(Island=island, `Served rate per 1,000`=fmt(rate_per1000)),
    title="Table I1. Served-rate by island")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, U5 served-rate per 1,000 by segment; reads A$ses_gradient of the frozen bundle. Companion table(s) kept in TBLS.
ex_i_seg <- function() {
  sg <- A$ses_gradient
  p <- ggplot(sg, aes(reorder(segmen, rate_per1000), rate_per1000, fill=pbi)) +
    geom_col(width=.65) + coord_flip() +
    scale_fill_manual(values=c(`PBI (subsidised)`=ARC[["AMBER"]], `Non-PBI`=ARC[["NAVY"]])) +
    geom_text(aes(label=rib(rate_per1000)), hjust=-.1, size=3.4, family="Arial") +
    scale_y_continuous(expand=expansion(mult=c(0,.15))) +
    labs(title="U5 served-rate per 1,000 by segment", subtitle="PBI (subsidised) vs Non-PBI gradient",
         x=NULL, y="Children served per 1,000 members", caption="Source: regular BPJS claims.") + theme_arc()
  ## companion table (Table I3. Served-rate by membership segment)
  ctab(sg |> transmute(Segment=segmen, Group=pbi, `Served rate per 1,000`=rib(rate_per1000)),
    title="Table I3. Served-rate by membership segment")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, Representation index of U5 children served vs U5 population; reads A$repr_index of the frozen bundle. Companion table(s) kept in TBLS.
ex_i_repr <- function() {
  ri <- A$repr_index |> filter(char %in% c("Membership segment","Island")) |> arrange(repr)
  p <- ggplot(ri, aes(reorder(paste0(level), repr), repr, fill=repr>1)) +
    geom_col(width=.7) + coord_flip() + geom_hline(yintercept=1, linetype="dashed", color=ARC[["GREY"]]) +
    scale_fill_manual(values=c(`TRUE`=ARC[["NAVY"]], `FALSE`=ARC[["RED"]]), guide="none") +
    labs(title="Representation index of U5 children served vs U5 population", subtitle="1,0 = proporsional; <1 under-represented",
         x=NULL, y="Representation index", caption="Source: regular BPJS claims vs U5 population.") + theme_arc()
  ## companion table (Table I5. Representation index (all characteristics))
  ctab(A$repr_index |> transmute(Characteristic=char, Level=level, `% served`=Overall,
       `% of members aged 0-9 years`=GeneralPop, `Index`=repr),
    title="Table I5. Representation index (all characteristics)")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Figure, U5 served-rate per 1,000, by province; reads A$served_rate_prov of the frozen bundle. Companion table(s) kept in TBLS.
ex_i_map <- function() {
  source("R/arc_map.R")
  srm <- A$served_rate_prov |> dplyr::filter(!prov_name == "Unknown")
  .m <- arc_map(srm, region="prov_name", value="rate_per1000", level="province", legend="per 1.000",
                palette="burden", collapse_papua=TRUE, write=FALSE)
  p <- .m$plot + scale_fill_gradientn(colours=arc_palette(CODE, "seq"), name="per 1,000", na.value="grey85") + labs(title="U5 served-rate per 1,000, by province",
                 subtitle="Source: regular BPJS claims / regular U5 denominator (PSTV15-weighted)",
                 caption="Source: regular BPJS claims / regular U5 denominator.")
  p + labs(title = NULL, subtitle = NULL, caption = NULL, colour = NULL, fill = NULL)
}

# Table CL5. Top 20 3-character diagnoses in U5 children; reads A$top_icd of the frozen bundle; the displayed table is also written to outputs/tables/.
tb_cl_icd <- function() {
  ctab(head(A$top_icd,20) |> transmute(`ICD-10 code`=c3, `Weighted claims`=fmt(wt),
       `Raw claims`=fmt(raw), `Children (sample)`=fmt(pts)),
    title="Table CL5. Top 20 3-character diagnoses in U5 children")
}

# Table B3. Top 15 FKTP diagnoses in U5 children; reads A$fktp_top of the frozen bundle; the displayed table is also written to outputs/tables/.
tb_b_dx <- function() {
  ctab(head(A$fktp_top,15) |> transmute(`ICD-10 code`=c3, `Weighted`=fmt(wt), `Raw`=fmt(raw)),
    title="Table B3. Top 15 FKTP diagnoses in U5 children")
}

# Table C4. Length of stay by hospital class; reads A$los_class of the frozen bundle; the displayed table is also written to outputs/tables/.
tb_c_losclass <- function() {
  ctab(A$los_class |> transmute(`Hospital class`=kelas_rs, `n inpatient`=fmt(n_inp),
       `Mean LOS`=rib(mean_los), `Median`=round(median_los)),
    title="Table C4. Length of stay by hospital class")
}

# Table D3. Referral geography of U5 inpatient care; reads A$referral_geo of the frozen bundle; the displayed table is also written to outputs/tables/.
tb_d_geo <- function() {
  rg <- A$referral_geo
  ctab(tibble(`Referral pattern`=c("Within same district/city","Across districts/cities","Across provinces"),
              `Claims`=fmt(c(as.numeric(rg$same_kab),as.numeric(rg$cross_kab),as.numeric(rg$cross_prov))),
              `%`=round(100*c(as.numeric(rg$same_kab),as.numeric(rg$cross_kab),as.numeric(rg$cross_prov))/as.numeric(rg$tot),1)),
    title="Table D3. Referral geography of U5 inpatient care")
}

# Table E1. Match between U5 residence and registered facility; reads A$mf_geo of the frozen bundle; the displayed table is also written to outputs/tables/.
tb_e <- function() {
  mf <- A$mf_geo
  ctab(tibble(Indicator=c("Registered facility within same province","Registered facility within same district/city"),
              `%`=c(mf$same_prov, mf$same_kab)),
    title="Table E1. Match between U5 residence and registered facility",
    note=sprintf("Count of member records with complete geographic data: %s. The count is larger than the cohort because a child can appear in several years.", fmt(as.numeric(mf$tot))))
}

# Table F5. Top ACSC diagnoses (U5 inpatient care); reads A$acsc_top of the frozen bundle; the displayed table is also written to outputs/tables/.
tb_f_acsctop <- function() {
  ctab(head(A$acsc_top,12) |> transmute(`ICD-10 code`=c3, `Weighted claims`=fmt(wt), `Raw`=fmt(raw)),
    title="Table F5. Top ACSC diagnoses (U5 inpatient care)")
}

# Table F6. 30-day inpatient readmission; reads A$readmission of the frozen bundle; the displayed table is also written to outputs/tables/.
tb_f_readmit <- function() {
  rd <- A$readmission
  ctab(tibble(Indicator=c("Inpatient sequence (with gap)","Readmission within 30 days","30-day readmission proportion (%)"),
              Value=c(fmt(as.numeric(rd$n_adm_seq)), fmt(as.numeric(rd$n_readmit30)), rd$pct_readmit30)),
    title="Table F6. 30-day inpatient readmission")
}

# Table H5. Top 15 INA-CBG groups by cost (U5 children); reads A$cbg_top of the frozen bundle; the displayed table is also written to outputs/tables/.
tb_h_cbg <- function() {
  ctab(A$cbg_top |> transmute(`INA-CBG`=unname(ifelse(str_to_title(cbg) %in% names(CBG_EN), CBG_EN[str_to_title(cbg)], str_to_title(cbg))), `Total (IDR billion)`=rib(total_bil_idr),
       `Claims`=fmt(n_claims), `Mean cost`=fmt(mean_cost)),
    title="Table H5. Top 15 INA-CBG groups by cost (U5 children)")
}

# Table I2. Served-rate by province (top 8 + bottom 8); reads A$served_rate_prov of the frozen bundle; the displayed table is also written to outputs/tables/.
tb_i_prov <- function() {
  sp2 <- A$served_rate_prov
  ctab(bind_rows(head(sp2,8), tail(sp2,8)) |>
       transmute(Province=prov_name, Island=island, `Served rate per 1,000`=fmt(rate_per1000)),
    title="Table I2. Served-rate by province (top 8 + bottom 8)")
}

# Table I4. Inpatient served-rate by segment; reads A$ses_gradient_inp of the frozen bundle; the displayed table is also written to outputs/tables/.
tb_i_seginp <- function() {
  ctab(A$ses_gradient_inp |> transmute(Segment=segmen, Group=pbi, `Inpatient /1,000`=rib(rate_per1000)),
    title="Table I4. Inpatient served-rate by segment")
}

# Table I6. Share of children with an admission by membership segment, with the chi-square test; reads SESG, CTEST and CRAMV (R/06_numbers.R, made from A$pt); writes outputs/tables/Table_I6.csv.
tb_i_sesgrad <- function() {
  ctab(SESG |> transmute(Segment=unname(SEG_EN[seg_lab]), `n (raw)`=fmt(n), `% inpatient (weighted)`=pct_pos),
    title="Table I6. Inpatient SES gradient by membership segment",
    note=sprintf("Chi-square = %.1f (df = %d), p %s, Cramer V = %.3f. A small Cramer V means a weak gradient; the JKN segment is an administrative proxy of socioeconomic position, not wealth.",
      as.numeric(CTEST$statistic), as.integer(CTEST$parameter), ifelse(CTEST$p.value < 0.001, "< 0.001", paste("=", format(CTEST$p.value, digits = 3))), CRAMV))
}

# Table I7. Concentration index and inverse care ratios by membership segment; reads CI_ALL, CI_INP, ICL_ALL and ICL_INP (R/06_numbers.R, locked method of R/arc_equity.R); writes outputs/tables/Table_I7.csv.
tb_i_ci <- function() {
  cif  <- function(x) formatC(x, format="f", digits=3)
  iclf <- function(x) formatC(x, format="f", digits=2)
  ## If the denominators are inconsistent (served proportion above 1), arc_ci() deliberately returns no estimate; the table says so.
  cifm <- function(ci) if (is.na(ci$CI)) "not computed (see note)" else cif(ci$CI)
  ci_flagnote <- paste(c(
    if (!is.na(CI_ALL$flag)) sprintf("For the all-services served rate, the concentration index was not computed, because the served count exceeds its own denominator in at least one segment (the largest ratio of served to members is %s). The problem lies in the match between numerator and denominator and not in the index itself.", formatC(max(r_all), format="f", digits=3)),
    if (!is.na(CI_INP$flag)) sprintf("For the inpatient served rate, the concentration index was not computed (%s).", CI_INP$flag)),
    collapse=" ")
  ctab(tibble(
      Measure=c("Served rate (all services)","Inpatient served rate"),
      `Concentration Index (Kakwani)`=c(cifm(CI_ALL), cifm(CI_INP)),
      `Aggregate inverse-care-law ratio (all non-PBI / all PBI)`=c(iclf(ICL_ALL$icl_aggregate), iclf(ICL_INP$icl_aggregate)),
      `Inverse-care-law ratio of PBPU (self-paying / mean of PBI)`=c(iclf(ICL_ALL$icl_pbpu), iclf(ICL_INP$icl_pbpu))),
    title="Table I7. Health Concentration Index (locked method; SES rank proxy = JKN segment)",
    note=paste(
      "The concentration index uses the Kakwani method (raw concentration index), which is scale-invariant and stable whether the outcome is rare or common, so the value is comparable across JKN reports.",
      "The JKN membership segment is an ordinal rank proxy of socioeconomic position (claims do not carry household wealth), ranked PBI APBN, PBI APBD, PBPU, PPU, non-worker; this is a segment rank and not a wealth-based index. A wealth-based concentration index needs household data (Susenas).",
      "The inverse-care-law ratio of PBI against non-PBI is the most robust equity signal (above 1 means the better-off group is served more). The aggregate ratio compares all non-PBI members with all PBI members, and the PBPU ratio compares self-paying independent members with the PBI average.",
      ci_flagnote,
      "Rates are computed from the raw numerator and denominator and not from the rounded rate column."))
}

# Table Q2. Automated numeric consistency validator; reads VAL (validator_table() in R/06_numbers.R, made from A$age_dist, A$table1_n, A$table1, A$pt); writes outputs/tables/Table_Q2.csv.
tb_q_validator <- function() {
  ctab(VAL, title="Table Q2. Automated numeric consistency validator",
    note="All checks run on the final summary tables; FLAG marks a mismatch that needs review.")
}

# Table FL1. Flow from the member file to the cohort (STROBE); reads A$cohort_flow and A$meta; writes outputs/tables/Table_FL1.csv.
tb_f_cohortflow <- function() {
  cf <- A$cohort_flow
  flow <- tibble(
    Stage=c("Members of the regular sample file","Children served (age 0-4 years, at least one claim)",
            "Children with primary-care (FKTP) claims","Children with hospital (FKRTL) claims","Children with inpatient care"),
    `Count (raw)`=c(as.numeric(cf$member_cohort),as.numeric(cf$u5_served),
            as.numeric(cf$fktp_pts),as.numeric(cf$fkrtl_pts),as.numeric(cf$inpatient_pts)))
  ctab(flow |> mutate(`Count (raw)`=fmt(`Count (raw)`)),
    title="Table FL1. Flow from the member file to the cohort",
    note="Source: BPJS Kesehatan Sample Data, regular scheme. A child is a member with a service at age 0-4 years (age from PSTV03).")
}

# Table FL2. Members aged 0 to 9 years in 2024, the denominator of the served rates; reads A$u5_denom; writes outputs/tables/Table_FL2.csv.
tb_f_denom <- function() {
  ctab(tibble(Indicator=c("Members aged 0-9 years in 2024 (weighted)","Members aged 0-9 years in 2024 (sample)"),
              Value=c(fmt(as.numeric(A$u5_denom$wt)), fmt(as.numeric(A$u5_denom$raw)))),
    title="Table FL2. Denominator of the served rates",
    note="Members of the latest snapshot of the member file with a year of birth from 2015 to 2024, used as the served-rate denominator.")
}

# Table 1. Characteristics of the children served (primary care, hospital, overall) and of the members aged 0 to 9 years; reads A$table1; writes outputs/tables/Table_1.csv.
tb_t1 <- function() {
  t1 <- A$table1 |> mutate(across(c(FKTP,FKRTL,Overall,GeneralPop), ~ifelse(is.na(.x),"-",as.character(.x))))
  ctab(t1 |> rename(Characteristic=char, Level=level, `Members aged 0-9 years`=GeneralPop),
    title="Table 1. Characteristics of children served (FKTP / FKRTL / Overall / members aged 0-9 years)",
    note="Weighted percentages. The last column holds all regular members aged 0-9 years in 2024 (the denominator of the served rates).")
}

# Table 1b. Denominator of each column of Table 1; reads A$table1_n; writes outputs/tables/Table_1b.csv.
tb_t1n <- function() {
  ctab(A$table1_n |> transmute(Column=kolom, `Weighted`=fmt(wt), `Raw`=fmt(raw)),
    title="Table 1b. Denominator for each column")
}


# ---- exhibits that are new in edition 4 (the three integrated views of edition 3 were hand-made pictures; the figures are redrawn from the tables) -----

# The pathway of a child in JKN and what claims record at each step (conceptual framework); reads nothing; writes outputs/tables/framework_fig1.csv.
f_framework <- function() {
  wrap <- function(x, w = 17) vapply(x, function(s) paste(strwrap(s, w), collapse = "\n"), "")
  step <- c("Illness or need in the community", "Contact with primary care (FKTP)", "Referral to a hospital (FKRTL)", "Hospital care and the case-based package", "Outcome and payment")
  seen <- c("Not recorded: only the child who reaches a covered service appears", "Diagnosis and visit at primary care; capitation, so no fee per visit",
            "Referral marker, type of the referring facility and district of referral", "Diagnoses, level of care, stay, severity and INA-CBG package", "Length of stay, discharge status and verified amount")
  hyp  <- c("H1", "H2, H3", "H3", "H4, H5", "H6, H7")
  xmin <- 1 + (0:4) * 19.8; w <- 17.8
  top  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 46, y1 = 66, lab = wrap(step), tag = hyp)
  mid  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 18, y1 = 38, lab = wrap(seen))
  out  <- data.frame(x0 = 1, x1 = 99, y0 = 3, y1 = 12,
    lab = "Outside claims: children who do not seek care, immunisation delivered by programmes and integrated health posts, anthropometry, birth weight, deaths outside hospital, household wealth, care paid out of pocket")
  d <- rbind(data.frame(row = "pathway", label = step), data.frame(row = "recorded in claims", label = seen), data.frame(row = "outside claims", label = out$lab))
  utils::write.csv(d, file.path(file.path(OUT_DIR, "tables"), "framework_fig1.csv"), row.names = FALSE); XL[["framework_fig1"]] <<- d
  sz <- 3.5
  ggplot2::ggplot() +
    ggplot2::geom_rect(data = top, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = 69.5, label = tag), size = sz, fontface = "bold", colour = ARC_INK) +
    ggplot2::geom_segment(data = top[-5, ], ggplot2::aes(x = x1, xend = x1 + 2, y = 56, yend = 56), colour = "black", linewidth = 0.5,
                          arrow = grid::arrow(length = grid::unit(2.2, "mm"), type = "closed")) +
    ggplot2::geom_segment(data = top, ggplot2::aes(x = (x0 + x1) / 2, xend = (x0 + x1) / 2, y = y0, yend = 38), colour = "black", linewidth = 0.4, linetype = "22") +
    ggplot2::geom_rect(data = mid, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = mid, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_rect(data = out, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5, linetype = "22") +
    ggplot2::geom_text(data = out, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = vapply(lab, function(s) paste(strwrap(s, 80), collapse = "\n"), "")),
                       size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::scale_x_continuous(limits = c(0, 100), expand = c(0, 0)) + ggplot2::scale_y_continuous(limits = c(0, 72), expand = c(0, 0)) +
    ggplot2::theme_void() + ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA), plot.margin = ggplot2::margin(4, 4, 4, 4))
}

# Figure S1, condition volume, inpatient intensity and hospital payment; reads A$cluster_burden, A$cost_cluster, A$cfr_by_cluster; writes outputs/tables/Table_S1.csv.
ex_s1_intensity <- function() {
  d <- A$cluster_burden |> select(cluster, raw_pts, inp_pts) |>
    left_join(A$cost_cluster |> select(cluster, total_bil_idr), by = "cluster") |>
    left_join(A$cfr_by_cluster |> select(cluster, cfr_pct), by = "cluster") |>
    mutate(share_inp = round(100 * inp_pts / raw_pts, 1), short = sub(" \\(.*$", "", cluster),
           short = dplyr::recode(short, "Acute upper respiratory infection" = "Upper respiratory infection", "Diarrhoea and gastroenteritis" = "Diarrhoea",
             "Perinatal and neonatal conditions" = "Perinatal and neonatal", "Dengue and dengue haemorrhagic fever" = "Dengue", "Other lower respiratory infection" = "Other lower respiratory",
             "Vaccine-preventable diseases" = "Vaccine-preventable", "Dental caries and oral disease" = "Dental", "Urinary tract infection" = "Urinary tract"),
           hj = ifelse(short %in% c("Perinatal and neonatal", "Dengue", "Diarrhoea", "Upper respiratory infection", "Otitis media"), 1.2, -0.2))
  ctab(d |> transmute(`Condition group`=cluster, `Children (sample)`=fmt(raw_pts), `Children with an admission`=fmt(inp_pts), `% with an admission`=share_inp,
                      `Spending (IDR billion)`=rib(total_bil_idr), `Deaths per 100 admissions`=ifelse(is.na(cfr_pct), "-", as.character(cfr_pct))),
       title = "Table S1. Condition groups by children, share with an admission, spending and case fatality")
  ggplot(d, aes(raw_pts, share_inp, size = total_bil_idr, colour = cfr_pct)) +
    geom_point(alpha = .85) +
    geom_text(aes(label = short, hjust = hj), size = 3.2, colour = "black", family = "Arial", show.legend = FALSE) +
    scale_x_log10(labels = scales::label_comma()) + scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(.06, .08))) +
    scale_size_area(max_size = 16, name = "Spending\n(IDR billion)", labels = scales::label_comma()) +
    scale_colour_gradientn(colours = arc_palette(CODE, "seq"), na.value = "grey70", name = "Deaths per\n100 admissions") +
    labs(x = "Children with a claim in the group (sample, logarithmic scale)", y = "% of these children with an admission") +
    theme_arc() + theme(legend.position = "bottom", legend.box = "horizontal")
}

# Figure S2, the three routes through care (pattern of levels used, referral recorded in 2024, referring facility); reads A$coverage, A$referral_rate_year, A$referrer_type; writes outputs/tables/Table_S2.csv.
ex_s2_routes <- function() {
  a <- A$coverage |> transmute(Panel = "Pattern of levels used", Category = grpc, Share = pct)
  r24 <- A$referral_rate_year$pct_via_fktp[A$referral_rate_year$yr == 2024]
  b <- tibble(Panel = "Recorded referral, 2024", Category = c("Recorded referral", "No recorded referral"), Share = c(r24, round(100 - r24, 1)))
  c_ <- A$referrer_type |> filter(perujuk != "Other" & !perujuk %in% c("Pemerintah", "Laboratorium")) |> head(5) |> transmute(Panel = "Referring facility", Category = perujuk, Share = pct)
  ctab(bind_rows(a, b, c_) |> rename(`Share (%)` = Share), title = "Table S2. Pattern of levels used, recorded referral in 2024 and referring facility")
  one <- function(dd, ttl, col) ggplot(dd, aes(Share, reorder(Category, Share))) + geom_col(fill = col, width = .65) +
    geom_text(aes(label = paste0(rib(Share), "%")), hjust = -.1, size = 3.3, family = "Arial") +
    scale_x_continuous(expand = expansion(mult = c(0, .35))) + labs(x = ttl, y = NULL) + theme_arc()
  (patchwork::free(one(a, "% of children served", ARC[["NAVY"]])) | patchwork::free(one(b, "% of claims, 2024", ARC[["BLUE"]])) |
     patchwork::free(one(c_, "% of referrals", ARC[["TEAL"]]))) + patchwork::plot_annotation(tag_levels = "A")
}

# Figure S3, served rate of every province grouped by island; reads A$served_rate_prov; writes outputs/tables/Table_S3.csv.
ex_s3_provinces <- function() {
  d <- A$served_rate_prov |> filter(prov_name != "Unknown")
  med <- median(d$rate_per1000)
  ctab(d |> transmute(Province = prov_name, Island = island, `Served rate per 1,000` = fmt(rate_per1000)), title = "Table S3. Served rate by province")
  d <- d |> mutate(island = factor(island, levels = c("Java", "Sumatra", "Sulawesi", "Kalimantan", "Bali-Nusra", "Maluku-Papua")))
  ggplot(d, aes(rate_per1000, reorder(prov_name, rate_per1000))) +
    geom_vline(xintercept = med, linetype = "dashed", colour = ARC[["GREY"]]) +
    geom_point(aes(colour = island), size = 2.6) + scale_colour_manual(values = pal9, name = NULL) +
    scale_x_continuous(labels = scales::label_comma(), limits = c(0, NA)) +
    facet_grid(island ~ ., scales = "free_y", space = "free_y") +
    labs(x = "Children served per 1,000 members", y = NULL) + theme_arc() + theme(legend.position = "none", strip.text.y = element_text(angle = 0, hjust = 0))
}
