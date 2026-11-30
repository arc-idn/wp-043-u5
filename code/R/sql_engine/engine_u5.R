## ==========================================================================
## EDITION 3 (8 Nov 2026): two corrections to the engine of 29 Aug 2026, marked "EDITION 3" below.
##   (1) FKL23 severity: codes 2/3/4 = mild/moderate/severe (the engine had mapped 1/2/3; code 4 fell into "Tidak tercatat").
##   (2) Co-condition shares: over the patients with hospital (FKRTL) claims, whose diagnosis fields are scanned (not over all U5 patients).
##   Paths are relative to the analysis/ folder; the helper is the project copy R/arc_engine_helpers.R; the password is read by libpq
##   (PGPASSWORD or ~/.pgpass). Not run by the report: it needs the database. Its output replaces data/frozen/u5_jkn_aggregates.rds.
## ==========================================================================
## ==========================================================================
## MNC-E-04 - Kesehatan Anak Balita (Under-5) dalam JKN Indonesia
## ENGINE on schema `reguler` (true 1% household sample -> unbiased trends +
## population rates). COHORT = members AGE<5 AT TIME OF CLAIM (demographic cut,
## age derived from PSTV03; NOT an ICD). ALL diagnoses. Disease-specific
## subgroups: ISPA, pneumonia, diarrhoea, neonatal, dengue, VPD, paediatric
## ACSC, nutrition, anaemia. Weighted by PSTV15. COST = FKL48 (verified-paid).
## Read references/bpjs_codebook.md for field gotchas.
## ==========================================================================
suppressPackageStartupMessages({
  library(DBI); library(RPostgres); library(bit64); library(dplyr); library(tidyr); library(lubridate)
})
## shared ARC engine contract (cost-latest-year, addXL, themecase helpers)
source(file.path("R", "arc_engine_helpers.R"))
OUT <- getwd()    # run from the analysis/ folder; the bundle is written to data/frozen/ and the workbook and log to outputs/
dir.create(file.path(OUT, "data", "frozen"), recursive = TRUE, showWarnings = FALSE)
XLSX <- file.path(OUT, "outputs", "u5_jkn_tables.xlsx")
if (file.exists(XLSX)) file.remove(XLSX)
LOG <- file.path(OUT,"outputs","engine.log")
lg <- function(...) cat(sprintf("[%s] ", format(Sys.time(),"%H:%M:%S")), ..., "\n", file=LOG, append=TRUE)
cat("", file=LOG)
con <- dbConnect(RPostgres::Postgres(),
  dbname=Sys.getenv("BPJS_DB_NAME"), host=Sys.getenv("BPJS_DB_HOST"),
  port=as.integer(Sys.getenv("BPJS_DB_PORT")), user=Sys.getenv("BPJS_DB_USER"))   # password: libpq reads PGPASSWORD or ~/.pgpass
q  <- function(sql) dbGetQuery(con, sql); ex <- function(sql) dbExecute(con, sql)
lg("connected")

## ---- U5 definition (the demographic swap point) ----------------------------
## A claim is "U5" if age-at-event (year of service - year of birth) is 0-4 and
## birth-year is plausible (>=2010 since study window 2015-24; <=service year).
## We require a non-null, plausible PSTV03.
U5_FKRTL <- "(\"PSTV03\" IS NOT NULL AND EXTRACT(YEAR FROM \"PSTV03\") BETWEEN 2009 AND 2024
   AND (EXTRACT(YEAR FROM \"FKL03\")::int - EXTRACT(YEAR FROM \"PSTV03\")::int) BETWEEN 0 AND 4)"
U5_FKTP  <- "(\"PSTV03\" IS NOT NULL AND EXTRACT(YEAR FROM \"PSTV03\") BETWEEN 2009 AND 2024
   AND (EXTRACT(YEAR FROM date_kap)::int - EXTRACT(YEAR FROM \"PSTV03\")::int) BETWEEN 0 AND 4)"

## ---- disease subgroup tagger (3-char primary dx) ---------------------------
## Applied to the U5 claim's resolved 3-char code. Top U5 condition clusters.
DXGRP <- "CASE
   WHEN c3 IN ('J00','J01','J02','J03','J04','J05','J06') THEN 'ISPA atas akut (J00-J06)'
   WHEN c3 IN ('J12','J13','J14','J15','J16','J17','J18') THEN 'Pneumonia (J12-J18)'
   WHEN c3 IN ('J20','J21','J22') THEN 'ISPA bawah lain (J20-J22)'
   WHEN c3 = 'A09' OR c3='A08' OR c3 IN ('K52') THEN 'Diare & gastroenteritis (A08-A09, K52)'
   WHEN left(c3,1)='P' THEN 'Kondisi perinatal/neonatal (P00-P96)'
   WHEN c3 IN ('A90','A91') THEN 'Dengue/DBD (A90-A91)'
   WHEN c3 IN ('E40','E41','E42','E43','E44','E45','E46') THEN 'Malnutrisi (E40-E46)'
   WHEN c3 IN ('D50','D64') THEN 'Anemia (D50, D64)'
   WHEN c3 IN ('A33','A34','A35','A36','A37','B05','B06','B26','A80','B01','B16','B18') THEN 'PD3I/vaccine-preventable'
   WHEN c3 IN ('R50','R56','R62','R11','R10') THEN 'Gejala/tanda umum (R-codes)'
   WHEN c3 IN ('Z00','Z03','Z09','Z23','Z26','Z27','Z38') THEN 'Pemeriksaan/observasi/imunisasi (Z)'
   ELSE 'Lainnya' END"

## paediatric ACSC (ambulatory care-sensitive conditions, OECD/AHRQ paediatric set):
## gastroenteritis/dehydration, pneumonia/LRTI, asthma, ENT (URTI/otitis), UTI,
## vaccine-preventable, anaemia, convulsion/epilepsy, dental, gizi/failure-to-thrive.
ACSC_RX <- "^(A09|A08|J1[2-8]|J2[0-2]|J4[5-6]|J0[0-6]|H6[5-7]|N39|N10|A3[3-7]|B0[1-6]|B16|B18|B26|D50|R56|G40|E4[0-6]|K0[0-5]|R62)"

## reguler.fkrtl primary dx resolver (clinical dx in FKL15A; fall back 16/17A/18)
C3 <- "upper(left(trim(COALESCE(NULLIF(\"FKL15A\",''), \"FKL16\", NULLIF(\"FKL17A\",''), \"FKL18\")),3))"

prov_lu <- tibble::tribble(~prov,~prov_name,~island,
 11,"Aceh","Sumatera",12,"Sumatera Utara","Sumatera",13,"Sumatera Barat","Sumatera",14,"Riau","Sumatera",
 15,"Jambi","Sumatera",16,"Sumatera Selatan","Sumatera",17,"Bengkulu","Sumatera",18,"Lampung","Sumatera",
 19,"Kep. Bangka Belitung","Sumatera",21,"Kepulauan Riau","Sumatera",31,"DKI Jakarta","Jawa",
 32,"Jawa Barat","Jawa",33,"Jawa Tengah","Jawa",34,"DI Yogyakarta","Jawa",35,"Jawa Timur","Jawa",36,"Banten","Jawa",
 51,"Bali","Bali-Nusra",52,"Nusa Tenggara Barat","Bali-Nusra",53,"Nusa Tenggara Timur","Bali-Nusra",
 61,"Kalimantan Barat","Kalimantan",62,"Kalimantan Tengah","Kalimantan",63,"Kalimantan Selatan","Kalimantan",
 64,"Kalimantan Timur","Kalimantan",65,"Kalimantan Utara","Kalimantan",71,"Sulawesi Utara","Sulawesi",
 72,"Sulawesi Tengah","Sulawesi",73,"Sulawesi Selatan","Sulawesi",74,"Sulawesi Tenggara","Sulawesi",
 75,"Gorontalo","Sulawesi",76,"Sulawesi Barat","Sulawesi",81,"Maluku","Maluku-Papua",82,"Maluku Utara","Maluku-Papua",
 91,"Papua Barat","Maluku-Papua",94,"Papua","Maluku-Papua",95,"Papua Barat Daya","Maluku-Papua",
 96,"Papua Selatan","Maluku-Papua",97,"Papua Tengah","Maluku-Papua",98,"Papua Pegunungan","Maluku-Papua")

## ===========================================================================
## Materialize the U5 claim universe (all claims of children served while <5)
## ===========================================================================
lg("materialize u5rtl (all U5-age FKRTL claims)")
ex("DROP TABLE IF EXISTS u5rtl")
ex(sprintf("CREATE TEMP TABLE u5rtl AS SELECT * FROM reguler.fkrtl
    WHERE year BETWEEN 2015 AND 2024 AND %s", U5_FKRTL))
ex("CREATE INDEX ON u5rtl((\"PSTV01\"::bigint))"); ex("ANALYZE u5rtl")
nrtl <- as.numeric(q("SELECT count(*) n FROM u5rtl")$n); lg("u5 fkrtl claims:", nrtl)

## FKTP partitions for reguler (discover, don't hardcode)
fktp_tabs <- q("SELECT table_name FROM information_schema.tables
  WHERE table_schema='reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name
lg("fktp tables:", paste(fktp_tabs, collapse=","))
fktp_union <- paste(sprintf(
 "SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
    \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab, NULL::int dyear,
    EXTRACT(YEAR FROM date_kap)::int yr,
    (EXTRACT(YEAR FROM date_kap)::int - EXTRACT(YEAR FROM \"PSTV03\")::int) age_evt,
    'FKTP' src, 'fktp' lvl, date_kap::date d, date_kap::date dis,
    NULL::numeric cost, NULL::int fkl14, NULL::int own, NULL::int htype, NULL::int poli, NULL::text cbg,
    upper(left(trim(\"FKP15\"),3)) c3, NULL::text sdx
  FROM reguler.%s WHERE EXTRACT(YEAR FROM date_kap) BETWEEN 2015 AND 2024 AND %s", fktp_tabs, U5_FKTP),
  collapse="\n  UNION ALL\n  ")

lg("build temp mh (FKRTL + FKTP, U5 only)")
ex("DROP TABLE IF EXISTS mh")
ex(sprintf("CREATE TEMP TABLE mh AS
WITH u AS (
  SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
    \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab, \"PSTV18\"::int dyear,
    year::int yr,
    (EXTRACT(YEAR FROM \"FKL03\")::int - EXTRACT(YEAR FROM \"PSTV03\")::int) age_evt,
    'FKRTL' src,
    CASE WHEN \"FKL10\"=2 THEN 'fkrtl_inp' ELSE 'fkrtl_out' END lvl,
    \"FKL03\"::date d, \"FKL04\"::date dis,
    CASE WHEN \"FKL48\">0 THEN \"FKL48\"::numeric END cost, \"FKL14\"::int fkl14,
    \"FKL07\"::int own, \"FKL09\"::int htype, \"FKL11\"::int poli, upper(trim(\"FKL19A\")) cbg,
    %s c3, upper(\"SDX\") sdx
  FROM u5rtl
  UNION ALL
  %s
)
SELECT u.*,
  %s grp_raw,
  (COALESCE(c3,'') ~ '%s') acsc,
  (CASE WHEN c3 ~ '%s' THEN c3 END) acsc_code
FROM u", C3, fktp_union, DXGRP, ACSC_RX, ACSC_RX))
ex("CREATE INDEX ON mh(pid)"); ex("CREATE INDEX ON mh(pid,d)"); ex("ANALYZE mh")
nmh <- q("SELECT count(*) n, count(DISTINCT pid) p FROM mh")
lg("mh rows:", nmh$n, " distinct pid:", nmh$p)
ex("DROP TABLE IF EXISTS mhpid"); ex("CREATE TEMP TABLE mhpid AS SELECT DISTINCT pid FROM mh")
ex("CREATE INDEX ON mhpid(pid)"); ex("ANALYZE mhpid")

A <- list()
A$meta <- list(built=as.character(Sys.time()),
  source="the BPJS Kesehatan sample database (BPJS_DB_NAME) schema reguler (sampel rumah tangga 1% - frame tak bias untuk tren & rate populasi)",
  case_def="Anak balita (U5) = anggota dengan klaim pada usia 0-4 tahun saat layanan (usia dihitung dari PSTV03; potongan demografis, BUKAN diagnosis). SEMUA diagnosis dicakup.",
  cost_def="Biaya = FKL48 (biaya verifikasi / verified-paid). Total disetahunkan dengan bobot PSTV15. /1e9 = miliar.",
  scope_def="Populasi terlayani (served), bukan prevalensi sejati. Mortalitas in-hospital = proxy U5MR yang JUJUR (hanya kematian terkode FKL14=3 di RS, undercaptured).",
  years="2015-2024", weight="PSTV15 (proyeksi nasional)",
  mh_rows=as.numeric(nmh$n), mh_pids=as.numeric(nmh$p), u5_fkrtl_claims=nrtl, fktp_tabs=fktp_tabs)

## ---- LAYER 0 cohort flow (STROBE) ------------------------------------------
lg("L0 cohort flow")
A$cohort_flow <- q("SELECT
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member) member_cohort,
  (SELECT count(DISTINCT pid) FROM mh) u5_served,
  (SELECT count(DISTINCT pid) FROM mh WHERE src='FKTP') fktp_pts,
  (SELECT count(DISTINCT pid) FROM mh WHERE src='FKRTL') fkrtl_pts,
  (SELECT count(DISTINCT pid) FROM mh WHERE lvl='fkrtl_inp') inpatient_pts,
  (SELECT count(*) FROM mhpid) analytic_cohort")

## U5 general-population denominator: members ever observed at age <5 in window
lg("U5 denominator (member-derived)")
ex("DROP TABLE IF EXISTS u5mem")
ex("CREATE TEMP TABLE u5mem AS
  SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid,
    \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV08\"::int seg, \"PSTV07\"::int kelas,
    \"PSTV09\"::int prov, \"PSTV10\"::int kab, \"PSTV03\"::date birth
  FROM reguler.member
  WHERE \"PSTV03\" IS NOT NULL
    AND EXTRACT(YEAR FROM \"PSTV03\") BETWEEN 2009 AND 2024
    AND (2024 - EXTRACT(YEAR FROM \"PSTV03\")::int) BETWEEN 0 AND 9
  ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST")
ex("ANALYZE u5mem")
A$u5_denom <- q("SELECT count(*) raw, round(sum(w)) wt FROM u5mem")

## ---- PATIENT-LEVEL backbone ------------------------------------------------
lg("patient backbone")
pt <- q("SELECT pid, max(w) w, max(sex) sex, min(birth) birth, max(seg) seg, max(kelas) kelas,
  max(prov) prov, max(kab) kab, max(dyear) dyear, min(yr) first_yr, max(yr) last_yr,
  min(age_evt) min_age, max(age_evt) max_age,
  count(*) FILTER (WHERE lvl='fktp') n_fktp,
  count(*) FILTER (WHERE lvl='fkrtl_out') n_rjtl,
  count(*) FILTER (WHERE lvl='fkrtl_inp') n_ritl,
  bool_or(poli IN (7,14)) any_igd,
  bool_or(fkl14=3) any_death_claim,
  bool_or(acsc) any_acsc,
  sum(cost) total_cost, sum(cost) FILTER (WHERE lvl='fkrtl_inp') inp_cost
  FROM mh GROUP BY pid")
lg("patients:", nrow(pt))
pt <- pt |> mutate(across(c(any_igd,any_death_claim,any_acsc), ~coalesce(.x, FALSE)))
pt <- pt |> mutate(
  age0=pmin(min_age, max_age),
  age_kat=cut(pmin(min_age,max_age), c(-Inf,0,0.5,1,2,4), right=TRUE,
              labels=c("<1 (bayi)","<1 (bayi)","1 tahun","2 tahun","3-4 tahun")),
  age_kat=factor(case_when(min_age<1 ~ "<1 (bayi)", min_age==1 ~ "1 tahun",
                           min_age==2 ~ "2 tahun", min_age %in% c(3,4) ~ "3-4 tahun",
                           TRUE ~ NA_character_),
                 levels=c("<1 (bayi)","1 tahun","2 tahun","3-4 tahun")),
  sex_lab=recode(sex,`1`="Laki-laki",`2`="Perempuan",.default="Tidak diketahui"),
  seg_lab=recode(seg,`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU",.default="Missing"),
  pbi=case_when(seg %in% c(2,3)~"PBI (Disubsidi)", seg %in% c(1,4,5)~"Non-PBI", TRUE~"Missing"),
  kelas_lab=recode(kelas,`1`="Kelas I",`2`="Kelas II",`3`="Kelas III",.default="Missing"),
  visits_total=coalesce(n_fktp,0L)+coalesce(n_rjtl,0L)+coalesce(n_ritl,0L),
  any_inp=n_ritl>0, any_fktp=n_fktp>0, any_fkrtl=(n_rjtl+n_ritl)>0)

## ---- PILLAR A: burden / demography / geography -----------------------------
lg("A burden/demography/geo")
A$served_year <- q("WITH vr AS (SELECT pid, max(w) w, yr FROM mh GROUP BY pid, yr)
  SELECT yr, count(*) raw_pts, round(sum(w)) wt_pts FROM vr GROUP BY yr ORDER BY yr")
A$incidence <- pt |> filter(first_yr>=2016) |> count(first_yr,wt=w,name="wt_new") |>
  left_join(count(filter(pt,first_yr>=2016),first_yr,name="raw_new"),by="first_yr") |> rename(yr=first_yr)
A$age_dist <- pt |> filter(!is.na(age_kat)) |> count(age_kat, wt=w, name="wt_pts") |>
  left_join(count(filter(pt,!is.na(age_kat)),age_kat,name="raw_pts"),by="age_kat") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1))
A$age_sex <- pt |> filter(!is.na(age_kat), sex %in% c(1,2)) |>
  count(age_kat, sex_lab, wt=w, name="wt_pts") |>
  group_by(age_kat) |> mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> ungroup()
A$geo_prov <- pt |> count(prov,wt=w,name="wt_pts") |> left_join(count(pt,prov,name="raw_pts"),by="prov") |>
  left_join(prov_lu,by="prov") |> mutate(prov_name=coalesce(prov_name,"Tidak diketahui"),
  island=coalesce(island,"Tidak diketahui"), pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$geo_island <- A$geo_prov |> filter(island!="Tidak diketahui") |> group_by(island) |>
  summarise(wt_pts=sum(wt_pts),raw_pts=sum(raw_pts),.groups="drop") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$district_prev <- pt |> filter(!is.na(kab)) |> count(kab, wt=w, name="wt_pts") |>
  left_join(count(filter(pt,!is.na(kab)),kab,name="raw_pts"),by="kab") |> arrange(desc(wt_pts))

## ---- top U5 condition clusters (the core disease-specific layer) -----------
lg("U5 condition clusters")
A$top_groups <- q("SELECT grp_raw grp, count(*) raw_claims, round(sum(w)) wt_claims,
   count(DISTINCT pid) raw_pts FROM mh GROUP BY grp_raw ORDER BY wt_claims DESC") |>
   mutate(pct_claims=round(100*raw_claims/sum(raw_claims),1))
A$top_groups_fkrtl <- q("SELECT grp_raw grp, count(*) raw_claims, round(sum(w)) wt_claims,
   count(DISTINCT pid) raw_pts FROM mh WHERE src='FKRTL' GROUP BY grp_raw ORDER BY wt_claims DESC") |>
   mutate(pct_claims=round(100*raw_claims/sum(raw_claims),1))
A$top_groups_fktp <- q("SELECT grp_raw grp, count(*) raw_claims, round(sum(w)) wt_claims,
   count(DISTINCT pid) raw_pts FROM mh WHERE src='FKTP' GROUP BY grp_raw ORDER BY wt_claims DESC") |>
   mutate(pct_claims=round(100*raw_claims/sum(raw_claims),1))
## top specific 3-char ICD with names
A$top_icd <- q("SELECT c3, count(*) raw, round(sum(w)) wt, count(DISTINCT pid) pts
   FROM mh WHERE c3 IS NOT NULL AND c3<>'' GROUP BY c3 ORDER BY wt DESC LIMIT 30")
## disease-cluster patient counts (any claim of that cluster) for the cluster-burden table
clusters <- list(
  ispa_atas="^J0[0-6]", pneumonia="^J1[2-8]", ispb_lain="^J2[0-2]",
  diare="^A09|^A08|^K52", neonatal="^P", dengue="^A9[01]",
  malnut="^E4[0-6]", anemia="^D50|^D64", vpd="^A3[3-7]|^B0[1-6]|^B16|^B18|^B26|^A80",
  otitis="^H6[5-7]", uti="^N10|^N39", convuls="^R56|^G40", dental="^K0[0-5]")
clcap <- c(ispa_atas="ISPA atas akut (J00-J06)", pneumonia="Pneumonia (J12-J18)",
  ispb_lain="ISPA bawah lain (J20-J22)", diare="Diare & gastroenteritis (A08-A09, K52)",
  neonatal="Kondisi perinatal/neonatal (P00-P96)", dengue="Dengue/DBD (A90-A91)",
  malnut="Malnutrisi (E40-E46)", anemia="Anemia gizi (D50, D64)",
  vpd="PD3I/vaccine-preventable (campak, difteri, dll)", otitis="Otitis media (H65-H67)",
  uti="Infeksi saluran kemih (N10, N39)", convuls="Kejang/epilepsi (R56, G40)",
  dental="Karies/penyakit gigi (K00-K05)")
cl_rows <- lapply(names(clusters), function(k){
  rx <- clusters[[k]]
  r <- q(sprintf("SELECT count(DISTINCT pid) raw_pts, round(sum(w)) wt_claims, count(*) raw_claims,
    count(DISTINCT pid) FILTER (WHERE lvl='fkrtl_inp') inp_pts
    FROM mh WHERE c3 ~ '%s'", rx))
  data.frame(cluster=clcap[[k]], raw_pts=as.numeric(r$raw_pts), wt_claims=as.numeric(r$wt_claims),
             raw_claims=as.numeric(r$raw_claims), inp_pts=as.numeric(r$inp_pts))
})
A$cluster_burden <- bind_rows(cl_rows) |> arrange(desc(wt_claims))
## cluster trend over years (served patients per cluster per year, top clusters)
cl_trend <- lapply(c("ispa_atas","pneumonia","diare","neonatal","dengue","malnut"), function(k){
  rx <- clusters[[k]]
  d <- q(sprintf("WITH vr AS (SELECT pid, max(w) w, yr FROM mh WHERE c3 ~ '%s' GROUP BY pid, yr)
    SELECT yr, count(*) raw_pts, round(sum(w)) wt_pts FROM vr GROUP BY yr ORDER BY yr", rx))
  d$cluster <- clcap[[k]]; d
})
A$cluster_trend <- bind_rows(cl_trend)

## ---- PILLAR B: FKTP (primary care) -----------------------------------------
lg("B FKTP")
A$fktp_year <- q("SELECT yr, count(*) raw, round(sum(w)) wt, count(DISTINCT pid) pts
   FROM mh WHERE src='FKTP' GROUP BY yr ORDER BY yr")
A$fktp_top <- q("SELECT c3, count(*) raw, round(sum(w)) wt FROM mh
   WHERE src='FKTP' AND c3 IS NOT NULL AND c3<>'' GROUP BY c3 ORDER BY wt DESC LIMIT 20")
ptc <- pt |> mutate(grpc=case_when(any_fktp & any_fkrtl~"FKTP + FKRTL", any_fktp & !any_fkrtl~"FKTP saja",
                                   !any_fktp & any_fkrtl~"FKRTL saja", TRUE~"Lainnya"))
A$coverage <- ptc |> count(grpc, wt=w, name="wt") |> left_join(count(ptc, grpc, name="raw"), by="grpc") |>
  mutate(pct=round(100*wt/sum(wt),1)) |> arrange(desc(wt))

## ---- PILLAR C: FKRTL setting / severity / LOS / ICU ------------------------
lg("C FKRTL")
A$util_year <- q("SELECT yr, lvl, count(*) raw_visits, round(sum(w)) wt_visits FROM mh GROUP BY yr,lvl ORDER BY yr,lvl") |>
  mutate(level=recode(lvl, fktp="FKTP (Primer)", fkrtl_out="FKRTL Rawat Jalan", fkrtl_inp="FKRTL Rawat Inap"))
A$setting_split <- q("SELECT CASE WHEN lvl='fkrtl_inp' THEN 'Rawat Inap (RITL)' ELSE 'Rawat Jalan (RJTL)' END setting,
  count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' GROUP BY 1 ORDER BY wt DESC")
A$los <- q("SELECT count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los,
  percentile_cont(0.25) WITHIN GROUP (ORDER BY los) q1, percentile_cont(0.75) WITHIN GROUP (ORDER BY los) q3
  FROM (SELECT (dis-d) los FROM mh WHERE lvl='fkrtl_inp' AND dis IS NOT NULL AND d IS NOT NULL
        AND (dis-d) BETWEEN 0 AND 365) z")
A$los_cluster <- bind_rows(lapply(c("pneumonia","diare","neonatal","dengue"), function(k){
  rx <- clusters[[k]]
  r <- q(sprintf("SELECT count(*) n_inp, round(avg(los)::numeric,1) mean_los,
    percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los
    FROM (SELECT (dis-d) los FROM mh WHERE lvl='fkrtl_inp' AND c3 ~ '%s'
      AND dis IS NOT NULL AND d IS NOT NULL AND (dis-d) BETWEEN 0 AND 365) z", rx))
  data.frame(cluster=clcap[[k]], n_inp=as.numeric(r$n_inp), mean_los=as.numeric(r$mean_los),
             median_los=as.numeric(r$median_los))
}))
A$los_class <- q("SELECT kelas_rs, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los
  FROM (SELECT CASE WHEN htype IN (1,5,9) THEN 'RS Kelas A' WHEN htype IN (2,6,10) THEN 'RS Kelas B'
      WHEN htype IN (3,7,11) THEN 'RS Kelas C' WHEN htype IN (4,8,12) THEN 'RS Kelas D'
      WHEN htype=25 THEN 'Klinik' ELSE 'RS Khusus/Lain' END kelas_rs,
      (dis-d) los FROM mh WHERE lvl='fkrtl_inp' AND dis IS NOT NULL AND d IS NOT NULL AND (dis-d) BETWEEN 0 AND 365) z
  GROUP BY kelas_rs ORDER BY n_inp DESC")
A$ownership <- q("SELECT CASE WHEN own=9 THEN 'Swasta' WHEN own BETWEEN 1 AND 8 THEN 'Publik' ELSE 'Lainnya' END owner,
  count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' GROUP BY 1 ORDER BY wt DESC")
A$emergency_year <- q("SELECT yr, count(*) FILTER(WHERE poli IN (7,14)) raw_igd, count(*) tot_fkrtl,
   round(sum(w) FILTER(WHERE poli IN (7,14))) wt_igd FROM mh WHERE src='FKRTL' GROUP BY yr ORDER BY yr") |>
  mutate(pct_igd=round(100*raw_igd/tot_fkrtl,1))
A$icu_proxy <- q("SELECT
   count(*) FILTER (WHERE cbg ~ 'INTENSIF|ICU|ICCU|HCU|NICU|PICU|VENTILAT') raw_icu,
   count(*) FILTER (WHERE lvl='fkrtl_inp') raw_inp,
   round(100.0*count(*) FILTER (WHERE cbg ~ 'INTENSIF|ICU|ICCU|HCU|NICU|PICU|VENTILAT') /
     NULLIF(count(*) FILTER (WHERE lvl='fkrtl_inp'),0),2) pct_icu
   FROM mh WHERE src='FKRTL' AND cbg IS NOT NULL")
A$severity_dist <- q("SELECT sev, count(*) raw, round(sum(w)) wt FROM (
   SELECT (\"PSTV15\")::numeric w,
     CASE \"FKL23\"::int WHEN 2 THEN '2. Ringan' WHEN 3 THEN '3. Sedang' WHEN 4 THEN '4. Berat' ELSE 'Tidak tercatat' END sev   -- EDITION 3: FKL23 2/3/4 = mild/moderate/severe
   FROM u5rtl WHERE \"FKL10\"=2) z GROUP BY sev ORDER BY sev")

## ---- PILLAR D: referral & connectivity -------------------------------------
lg("D referral")
A$referral_rate_year <- q("SELECT year::int yr,
   round(100.0*count(*) FILTER(WHERE \"FKP02\" IS NOT NULL AND trim(\"FKP02\")<>'')/count(*),1) pct_via_fktp
   FROM u5rtl GROUP BY yr ORDER BY yr")
A$referrer_type <- q("SELECT \"FKL28\"::int code, count(*) raw FROM u5rtl
   WHERE \"FKL10\"=2 AND \"FKL28\" IS NOT NULL AND \"FKL28\"<>98 GROUP BY 1 ORDER BY raw DESC") |>
  mutate(perujuk=recode(code,`1`="Puskesmas",`2`="Rumah Sakit",`3`="Klinik Pratama",`4`="Dokter Umum",
    `5`="Klinik Utama",`6`="Apotik",`7`="Dokter Gigi",`8`="Laboratorium",`9`="Pemerintah", .default="Lainnya"),
    pct=round(100*raw/sum(raw),1))
A$referral_geo <- q("SELECT
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"=\"FKL26\") same_kab,
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"<>\"FKL26\") cross_kab,
   count(*) FILTER(WHERE \"FKL05\"<>\"FKL25\") cross_prov, count(*) tot
   FROM u5rtl WHERE \"FKL10\"=2 AND \"FKL25\" IS NOT NULL AND \"FKL25\"<>98")

## ---- PILLAR E: member <-> facility geography -------------------------------
lg("E member-faskes geo")
A$mf_geo <- q("SELECT count(*) tot,
   round(100.0*count(*) FILTER(WHERE \"PSTV09\"=\"PSTV13\")/count(*),1) same_prov,
   round(100.0*count(*) FILTER(WHERE \"PSTV10\"=\"PSTV14\")/count(*),1) same_kab
   FROM reguler.member m JOIN mhpid p ON (m.\"PSTV01\"::bigint)::text=p.pid
   WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL")

## ---- PILLAR F: outcome / mortality (U5MR proxy) / ACSC / readmission -------
lg("F outcome/mortality/ACSC")
A$mort_inhosp <- q("SELECT yr, count(*) raw_deaths, round(sum(w)) wt_deaths FROM mh
  WHERE src='FKRTL' AND fkl14=3 GROUP BY yr ORDER BY yr")
A$cfr_inp <- q("SELECT count(*) n_inp, count(*) FILTER(WHERE fkl14=3) n_death,
  round(100.0*count(*) FILTER(WHERE fkl14=3)/count(*),2) cfr_pct FROM mh WHERE lvl='fkrtl_inp'")
## in-hospital death by age band (neonate vs older infant vs 1-4) - U5MR proxy shape
A$cfr_by_age <- q("SELECT age_kat, ord, count(*) n_inp, count(*) FILTER(WHERE fkl14=3) n_death,
   round(100.0*count(*) FILTER(WHERE fkl14=3)/count(*),2) cfr_pct FROM (
     SELECT fkl14,
       CASE WHEN age_evt<1 THEN '<1 (bayi)' WHEN age_evt=1 THEN '1 tahun'
            WHEN age_evt=2 THEN '2 tahun' ELSE '3-4 tahun' END age_kat,
       CASE WHEN age_evt<1 THEN 1 WHEN age_evt=1 THEN 2 WHEN age_evt=2 THEN 3 ELSE 4 END ord
     FROM mh WHERE lvl='fkrtl_inp') z
   GROUP BY age_kat, ord ORDER BY ord")
## in-hospital death by major cluster (where do U5 die in hospital)
A$cfr_by_cluster <- bind_rows(lapply(c("neonatal","pneumonia","diare","dengue","malnut","ispa_atas"), function(k){
  rx <- clusters[[k]]
  r <- q(sprintf("SELECT count(*) n_inp, count(*) FILTER(WHERE fkl14=3) n_death,
    round(100.0*count(*) FILTER(WHERE fkl14=3)/NULLIF(count(*),0),2) cfr_pct
    FROM mh WHERE lvl='fkrtl_inp' AND c3 ~ '%s'", rx))
  data.frame(cluster=clcap[[k]], n_inp=as.numeric(r$n_inp), n_death=as.numeric(r$n_death),
             cfr_pct=as.numeric(r$cfr_pct))
})) |> arrange(desc(n_death))
## ACSC (paediatric ambulatory-care-sensitive) admissions = avoidable hospitalisation signal
A$acsc_year <- q(sprintf("SELECT yr,
   count(*) FILTER(WHERE lvl='fkrtl_inp' AND c3 ~ '%s') raw_acsc_adm,
   count(*) FILTER(WHERE lvl='fkrtl_inp') raw_all_adm,
   round(100.0*count(*) FILTER(WHERE lvl='fkrtl_inp' AND c3 ~ '%s')/
     NULLIF(count(*) FILTER(WHERE lvl='fkrtl_inp'),0),1) pct_acsc
   FROM mh GROUP BY yr ORDER BY yr", ACSC_RX, ACSC_RX))
A$acsc_top <- q(sprintf("SELECT c3, count(*) raw, round(sum(w)) wt FROM mh
   WHERE lvl='fkrtl_inp' AND c3 ~ '%s' GROUP BY c3 ORDER BY wt DESC LIMIT 15", ACSC_RX))
## readmission within 30 days (any U5 admission)
A$readmission <- q("WITH adm AS (
   SELECT pid, d, dis, d - lag(dis) OVER (PARTITION BY pid ORDER BY d) gap
   FROM mh WHERE lvl='fkrtl_inp' AND d IS NOT NULL)
   SELECT count(*) n_adm_seq, count(*) FILTER(WHERE gap BETWEEN 0 AND 30) n_readmit30,
     round(100.0*count(*) FILTER(WHERE gap BETWEEN 0 AND 30)/NULLIF(count(*) FILTER(WHERE gap IS NOT NULL),0),1) pct_readmit30
   FROM adm WHERE gap IS NOT NULL")

## ---- PILLAR G: comorbidity / co-conditions (FKL15A + SDX) ------------------
lg("G comorbidity")
N_U5 <- nrow(pt); A$n_u5_pts <- N_U5
## EDITION 3: the diagnosis fields are scanned in hospital (FKRTL) claims, so the shares are over the patients with such claims
N_FKRTL <- as.numeric(A$cohort_flow$fkrtl_pts); A$n_fkrtl_pts <- N_FKRTL
cmd <- function(rx) sprintf("count(DISTINCT CASE WHEN dx ~ '^%1$s' OR sdx ~ '(^|[^A-Z])%1$s' THEN pid END)", rx)
A$comorbid <- q(sprintf("SELECT %s pneu, %s diare, %s malnut, %s anemia, %s neonatal, %s dengue,
   %s congenital, %s asthma, %s convuls, %s tb
  FROM (SELECT (f.\"PSTV01\"::bigint)::text pid, upper(f.\"FKL15A\") dx, upper(f.\"SDX\") sdx FROM u5rtl f) f
  JOIN mhpid p USING (pid)",
   cmd('J1[2-8]'),cmd('A0[89]'),cmd('E4[0-6]'),cmd('D50|D64'),cmd('P'),cmd('A9[01]'),
   cmd('Q'),cmd('J4[5-6]'),cmd('R56|G40'),cmd('A1[5-9]'))) |>
  tidyr::pivot_longer(everything(), names_to="key", values_to="n_pts") |>
  mutate(kondisi=recode(key, pneu="Pneumonia (J12-18)", diare="Diare (A08-09)",
    malnut="Malnutrisi (E40-46)", anemia="Anemia (D50/D64)", neonatal="Kondisi neonatal (P)",
    dengue="Dengue (A90-91)", congenital="Kelainan kongenital (Q)", asthma="Asma (J45-46)",
    convuls="Kejang/epilepsi (R56/G40)", tb="Tuberkulosis (A15-19)"),
    n_pts=as.numeric(n_pts), pct=round(100*n_pts/N_FKRTL,1)) |> arrange(desc(n_pts)) |> select(kondisi,n_pts,pct)

## ---- PILLAR H: economics (FKL48) -------------------------------------------
lg("H economics (FKL48)")
## Per-year FKRTL spend on reguler.* basis: BOTH raw in-sample AND weighted
## projection (NO cross-year cumulative). cost = FKL48 (>0); w = PSTV15.
A$cost_year <- q("SELECT yr, count(*) n_claims,
  round(sum(cost)/1e9,1) insample_bil_idr,
  round(sum(cost*w)/1e9,1) total_bil_idr,
  round(avg(cost)) mean_cost, percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost
  FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY yr ORDER BY yr")
A$cost_setting <- q("SELECT CASE WHEN lvl='fkrtl_inp' THEN 'Rawat Inap (RITL)' ELSE 'Rawat Jalan (RJTL)' END setting,
   count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
   FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY 1 ORDER BY total_bil_idr DESC")
A$cost_cluster <- bind_rows(lapply(names(clusters), function(k){
  rx <- clusters[[k]]
  r <- q(sprintf("SELECT count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
    FROM mh WHERE src='FKRTL' AND cost IS NOT NULL AND c3 ~ '%s'", rx))
  data.frame(cluster=clcap[[k]], n_claims=as.numeric(r$n_claims),
             total_bil_idr=as.numeric(r$total_bil_idr), mean_cost=as.numeric(r$mean_cost))
})) |> arrange(desc(total_bil_idr))
A$cbg_top <- q("SELECT cbg, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
  FROM mh WHERE src='FKRTL' AND cbg IS NOT NULL AND cbg<>'' GROUP BY cbg ORDER BY total_bil_idr DESC LIMIT 15")
A$cost_by_age <- q("SELECT age_kat, ord, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr,
   round(avg(cost)) mean_cost FROM (
     SELECT cost, w,
       CASE WHEN age_evt<1 THEN '<1 (bayi)' WHEN age_evt=1 THEN '1 tahun'
            WHEN age_evt=2 THEN '2 tahun' ELSE '3-4 tahun' END age_kat,
       CASE WHEN age_evt<1 THEN 1 WHEN age_evt=1 THEN 2 WHEN age_evt=2 THEN 3 ELSE 4 END ord
     FROM mh WHERE src='FKRTL' AND cost IS NOT NULL) z
   GROUP BY age_kat, ord ORDER BY ord")
pc <- pt |> filter(!is.na(total_cost) & total_cost>0) |> arrange(desc(total_cost)) |>
  mutate(wc=total_cost*w, cum=cumsum(wc)/sum(wc), cump=cumsum(w)/sum(w))
A$pareto <- data.frame(top_pct=c(1,5,10,20),
  spend_share=sapply(c(.01,.05,.10,.20), function(p) round(100*pc$cum[which(pc$cump>=p)[1]],1)))
## ---- LATEST-YEAR cost headline (NO cumulative cross-year total) -------------
## Headline = most recent complete year only, weighted projection + raw in-sample.
.ly <- max(A$cost_year$yr, na.rm=TRUE)
.lyrow <- A$cost_year[A$cost_year$yr==.ly, , drop=FALSE]
A$cost_latest_year       <- as.numeric(.ly)
A$cost_latest_bil_proj   <- as.numeric(.lyrow$total_bil_idr[1])     # miliar, national projection
A$cost_latest_bil_insamp <- as.numeric(.lyrow$insample_bil_idr[1])  # miliar, raw in-sample
A$cost_latest_mean       <- as.numeric(.lyrow$mean_cost[1])
## inpatient share of the LATEST year (not cumulative)
.inp_ly <- q(sprintf("SELECT round(sum(cost*w)/1e9,1) proj, round(sum(cost)/1e9,1) insamp
  FROM mh WHERE src='FKRTL' AND cost IS NOT NULL AND lvl='fkrtl_inp' AND yr=%d", .ly))
A$inp_cost_latest_bil_proj   <- as.numeric(.inp_ly$proj[1])
A$inp_cost_latest_bil_insamp <- as.numeric(.inp_ly$insamp[1])
## labelled headline string (single latest year; raw in-sample disclosed)
A$cost_headline <- sprintf(
  "Belanja FKRTL %d ~ Rp%s Miliar (proyeksi nasional, sampel ~1%% PSTV15; raw in-sample Rp%s Miliar)",
  A$cost_latest_year,
  formatC(A$cost_latest_bil_proj, format="f", digits=1, big.mark="."),
  formatC(A$cost_latest_bil_insamp, format="f", digits=1, big.mark="."))

## ===========================================================================
## Table 1 - characteristics (FKTP / FKRTL / Overall / U5 General Pop) ========
## ===========================================================================
lg("Table 1 + U5 General Pop")
gen <- q("SELECT chr, level, round(100.0*sum(w)/sum(sum(w)) OVER (PARTITION BY chr),1) pct, count(*) n FROM (
    SELECT w,'Jenis Kelamin' chr, CASE sex WHEN 1 THEN 'Laki-laki' WHEN 2 THEN 'Perempuan' END level FROM u5mem WHERE sex IN (1,2)
    UNION ALL SELECT w,'Segmentasi (Membership)', CASE seg WHEN 1 THEN 'Bukan Pekerja' WHEN 2 THEN 'PBI APBN' WHEN 3 THEN 'PBI APBD' WHEN 4 THEN 'PBPU (Mandiri)' WHEN 5 THEN 'PPU' END FROM u5mem WHERE seg IN (1,2,3,4,5)
    UNION ALL SELECT w,'Kelas Rawat', CASE kelas WHEN 1 THEN 'Kelas I' WHEN 2 THEN 'Kelas II' WHEN 3 THEN 'Kelas III' END FROM u5mem WHERE kelas IN (1,2,3)
    UNION ALL SELECT w,'Pulau', CASE WHEN prov BETWEEN 11 AND 21 THEN 'Sumatera' WHEN prov BETWEEN 31 AND 36 THEN 'Jawa'
       WHEN prov BETWEEN 51 AND 53 THEN 'Bali-Nusra' WHEN prov BETWEEN 61 AND 65 THEN 'Kalimantan'
       WHEN prov BETWEEN 71 AND 76 THEN 'Sulawesi' WHEN prov>=81 THEN 'Maluku-Papua' END FROM u5mem WHERE prov IS NOT NULL
  ) z WHERE level IS NOT NULL GROUP BY chr, level")
A$genpop_dist <- gen |> rename(char=chr)
gp_n <- q("SELECT count(*) raw, round(sum(w)) wt FROM u5mem")
pt$island <- coalesce(prov_lu$island[match(pt$prov,prov_lu$prov)],"Tidak diketahui")
wdist <- function(df,var,lab){
  df |> filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing","Tidak diketahui")) |>
    count(level=as.character(.data[[var]]), wt=w, name="n") |>
    mutate(pct=round(100*n/sum(n),1), char=lab) |> select(char,level,pct) }
col_long <- function(df){
  bind_rows(wdist(df,"sex_lab","Jenis Kelamin"), wdist(df,"age_kat","Kelompok Usia"),
    wdist(df,"seg_lab","Segmentasi (Membership)"), wdist(df,"kelas_lab","Kelas Rawat"),
    wdist(df,"island","Pulau")) }
char_order <- c("Jenis Kelamin","Kelompok Usia","Segmentasi (Membership)","Kelas Rawat","Pulau")
o  <- col_long(pt)    |> rename(Overall=pct)
ff <- col_long(filter(pt,any_fktp))  |> rename(FKTP=pct)
fr <- col_long(filter(pt,any_fkrtl)) |> rename(FKRTL=pct)
gp <- gen |> transmute(char=chr, level, GeneralPop=pct)
A$table1 <- ff |> full_join(fr,by=c("char","level")) |> full_join(o,by=c("char","level")) |>
  full_join(gp,by=c("char","level")) |>
  mutate(char=factor(char,levels=char_order)) |> arrange(char, desc(Overall)) |>
  select(char,level,FKTP,FKRTL,Overall,GeneralPop)
A$table1_n <- data.frame(kolom=c("FKTP","FKRTL","Overall","GeneralPop (U5)"),
  wt=c(round(sum(pt$w[pt$any_fktp])), round(sum(pt$w[pt$any_fkrtl])), round(sum(pt$w)), as.numeric(gp_n$wt)),
  raw=c(sum(pt$any_fktp), sum(pt$any_fkrtl), nrow(pt), as.numeric(gp_n$raw)))

## ===========================================================================
## Pillar I - equity & representation vs U5 general pop =======================
## ===========================================================================
lg("I equity")
A$genpop_prov <- q("SELECT prov, count(*) raw, round(sum(w)) wt FROM u5mem WHERE prov IS NOT NULL GROUP BY prov")
A$genpop_seg  <- q("SELECT seg, count(*) raw, round(sum(w)) wt FROM u5mem WHERE seg IN (1,2,3,4,5) GROUP BY seg")
A$served_rate_prov <- A$geo_prov |> select(prov, prov_name, island, u5_wt=wt_pts) |>
  left_join(A$genpop_prov |> select(prov, genpop_wt=wt), by="prov") |>
  filter(!is.na(genpop_wt) & genpop_wt>0 & !is.na(prov_name)) |>
  mutate(rate_per1000=round(u5_wt/genpop_wt*1000,0)) |> arrange(desc(rate_per1000))
seg_lab_map <- c(`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU")
u5_seg <- pt |> filter(seg %in% 1:5) |> count(seg, wt=w, name="u5_wt")
A$ses_gradient <- u5_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt=wt), by="seg") |>
  mutate(segmen=seg_lab_map[as.character(seg)],
         pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"),
         rate_per1000=round(u5_wt/genpop_wt*1000,1)) |> arrange(desc(rate_per1000))
u5_inp_seg <- pt |> filter(seg %in% 1:5, any_inp) |> count(seg, wt=w, name="inp_wt")
A$ses_gradient_inp <- u5_inp_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt=wt), by="seg") |>
  mutate(segmen=seg_lab_map[as.character(seg)],
         pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"),
         rate_per1000=round(inp_wt/genpop_wt*1000,1)) |> arrange(desc(rate_per1000))
A$repr_index <- A$table1 |> filter(!is.na(GeneralPop) & GeneralPop>0) |>
  mutate(repr=round(Overall/GeneralPop,2)) |> select(char,level,Overall,GeneralPop,repr)
A$served_rate_island <- A$served_rate_prov |> group_by(island) |>
  summarise(u5_wt=sum(u5_wt), genpop_wt=sum(genpop_wt), .groups="drop") |>
  mutate(rate_per1000=round(u5_wt/genpop_wt*1000,0)) |> arrange(desc(rate_per1000))

## ===========================================================================
## LATEST-YEAR (2024) snapshot ===============================================
## ===========================================================================
lg("2024 snapshot")
A$y2024 <- list(
  served_pts = A$served_year |> filter(yr==2024),
  inc = A$incidence |> filter(yr==2024),
  cost_bil = A$cost_year |> filter(yr==2024),
  igd = A$emergency_year |> filter(yr==2024),
  deaths = A$mort_inhosp |> filter(yr==2024),
  acsc = A$acsc_year |> filter(yr==2024),
  util = A$util_year |> filter(yr==2024),
  clusters = A$cluster_trend |> filter(yr==2024))

## ---- xlsx companion: one sheet per figure-backing table (addXL) ------------
## addXL returns invisible(df); each figure in the report has a companion table.
lg("write xlsx companions")
invisible(addXL(A$age_dist,          "A1_age_dist",      XLSX))
invisible(addXL(A$age_sex,           "A2_age_sex",       XLSX))
invisible(addXL(A$served_year,       "A3_served_year",   XLSX))
invisible(addXL(A$geo_island,        "A4_geo_island",    XLSX))
invisible(addXL(A$geo_prov,          "A5_geo_prov",      XLSX))
invisible(addXL(A$top_groups,        "CL1_top_groups",   XLSX))
invisible(addXL(A$top_groups_fkrtl,  "CL2_groups_fkrtl", XLSX))
invisible(addXL(A$cluster_burden,    "CL3_burden",       XLSX))
invisible(addXL(A$cluster_trend,     "CL4_trend",        XLSX))
invisible(addXL(A$top_icd,           "CL5_top_icd",      XLSX))
invisible(addXL(A$fktp_year,         "B1_fktp_year",     XLSX))
invisible(addXL(A$coverage,          "B2_coverage",      XLSX))
invisible(addXL(A$fktp_top,          "B3_fktp_top",      XLSX))
invisible(addXL(A$util_year,         "C1_util_year",     XLSX))
invisible(addXL(A$setting_split,     "C2_setting",       XLSX))
invisible(addXL(A$los_cluster,       "C3_los_cluster",   XLSX))
invisible(addXL(A$los_class,         "C4_los_class",     XLSX))
invisible(addXL(A$severity_dist,     "C5_severity",      XLSX))
invisible(addXL(A$emergency_year,    "C6_emergency",     XLSX))
invisible(addXL(A$ownership,         "C7_ownership",     XLSX))
invisible(addXL(A$referral_rate_year,"D1_referral_year", XLSX))
invisible(addXL(A$referrer_type,     "D2_referrer_type", XLSX))
invisible(addXL(A$mf_geo,            "E1_member_faskes", XLSX))
invisible(addXL(A$cfr_by_age,        "F1_cfr_age",       XLSX))
invisible(addXL(A$cfr_by_cluster,    "F2_cfr_cluster",   XLSX))
invisible(addXL(A$mort_inhosp,       "F3_mort_year",     XLSX))
invisible(addXL(A$acsc_year,         "F4_acsc_year",     XLSX))
invisible(addXL(A$acsc_top,          "F5_acsc_top",      XLSX))
invisible(addXL(A$comorbid,          "G1_comorbid",      XLSX))
invisible(addXL(A$cost_year,         "H1_cost_year",     XLSX))
invisible(addXL(A$cost_setting,      "H2_cost_setting",  XLSX))
invisible(addXL(A$cost_cluster,      "H3_cost_cluster",  XLSX))
invisible(addXL(A$cost_by_age,       "H4_cost_age",      XLSX))
invisible(addXL(A$cbg_top,           "H5_cbg_top",       XLSX))
invisible(addXL(A$pareto,            "H6_pareto",        XLSX))
invisible(addXL(A$served_rate_island,"I1_rate_island",   XLSX))
invisible(addXL(A$served_rate_prov,  "I2_rate_prov",     XLSX))
invisible(addXL(A$ses_gradient,      "I3_ses_gradient",  XLSX))
invisible(addXL(A$repr_index,        "I5_repr_index",    XLSX))
invisible(addXL(A$table1,            "T1_characteristics",XLSX))

## ---- save A$pt LAST --------------------------------------------------------
A$pt <- pt
saveRDS(A, file.path(OUT,"data","frozen","u5_jkn_aggregates.rds"))
lg("SAVED bundle. DONE.")
dbDisconnect(con)
cat("\n== HEADLINES ==\n")
print(A$cohort_flow); print(A$u5_denom)
cat("age dist:\n"); print(A$age_dist)
cat("top groups:\n"); print(A$top_groups)
cat("cluster burden:\n"); print(A$cluster_burden)
cat("CFR inpatient:\n"); print(A$cfr_inp); print(A$cfr_by_age)
cat("CFR by cluster:\n"); print(A$cfr_by_cluster)
cat("ACSC year:\n"); print(A$acsc_year)
cat("COST HEADLINE:", A$cost_headline, "\n")
cat("latest-year inpatient (miliar, proj):", A$inp_cost_latest_bil_proj, "\n")
print(A$cost_year)
print(A$cost_cluster)
cat("2024 served pts:\n"); print(A$y2024$served_pts)
cat("DONE\n")
