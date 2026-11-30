## ==========================================================================
## MNC-E-04  Under-five children in JKN claims: read the frozen aggregate bundle and prepare it for the report.
##
## Reads : data/frozen/u5_jkn_aggregates.rds   the 66-object bundle written by the SQL engine of 29 August 2026
##                                             (R/sql_engine/engine_u5.R; sha256 in data/frozen/BUNDLE_SHA256.txt)
## Makes : A      the bundle as a list of data frames, with
##                  * every integer64 column (PostgreSQL bigint) turned into an ordinary number, so that a count
##                    prints as the count and not as 0 (edition 3 correction, "Raw" columns of 17 tables);
##                  * the Indonesian category labels of the engine shown in English (EN_LAB);
##         SEV_FROZEN  the severity table exactly as the engine counted it, with its original Indonesian labels
##                     (read by R/02_corrections.R, which relabels it).
## No analytic decision is taken here: the numbers are the engine's.
## ==========================================================================
suppressPackageStartupMessages(library(bit64))   # needed so that as.numeric() reads integer64 as a count

BUNDLE <- file.path("data", "frozen", "u5_jkn_aggregates.rds")
if (!file.exists(BUNDLE)) stop("Missing ", BUNDLE, ": the frozen aggregate bundle of the engine (see README.md).")
A <- readRDS(BUNDLE)

## ---- integer64 -> numeric (recursive, so lists of data frames such as y2024 are covered) ----------------
.i64 <- function(x) {
  if (inherits(x, "integer64")) return(as.numeric(x))
  if (is.data.frame(x)) { for (n in names(x)) x[[n]] <- .i64(x[[n]]); return(x) }
  if (is.list(x)) return(lapply(x, .i64))
  x
}
A <- .i64(A)

## ---- the severity table as the engine counted it (labels still Indonesian), kept for R/02_corrections.R ------
SEV_FROZEN <- as.data.frame(A$severity_dist)

## ---- English display labels -----------------------------------------------------------------------------
## The bundle carries Indonesian category labels in several columns. The same strings are keys of the colour
## dictionaries below, so the mapping is one-to-one (no two labels collapse) and only the label columns are touched:
## counts, weights and rates do not change. The severity labels are not mapped here (see R/02_corrections.R).
EN_LAB <- c(
  "Laki-laki" = "Male", "Perempuan" = "Female",
  "Swasta" = "Private", "Publik" = "Public", "Lainnya" = "Other",
  "PBI (disubsidi)" = "PBI (subsidised)", "Non-PBI" = "Non-PBI",
  "Tidak tercatat" = "Not recorded", "FKTP saja" = "FKTP only", "FKRTL saja" = "FKRTL only",   # edition 4: two labels of the pattern of levels
  "FKTP (Primer)" = "FKTP (Primary)", "FKRTL Rawat Jalan" = "FKRTL Outpatient",
  "FKRTL Rawat Inap" = "FKRTL Inpatient",
  "Rawat Jalan (RJTL)" = "Outpatient (RJTL)", "Rawat Inap (RITL)" = "Inpatient (RITL)",
  "<1 (bayi)" = "<1 year (infant)", "1 tahun" = "1 year", "2 tahun" = "2 years", "3-4 tahun" = "3-4 years",
  "ISPA atas akut (J00-J06)" = "Acute upper respiratory infection (J00-J06)",
  "Gejala/tanda umum (R-codes)" = "General symptoms and signs (R-codes)",
  "Pemeriksaan/observasi/imunisasi (Z)" = "Examination, observation, and immunisation (Z-codes)",
  "Diare & gastroenteritis (A08-A09, K52)" = "Diarrhoea and gastroenteritis (A08-A09, K52)",
  "Kondisi perinatal/neonatal (P00-P96)" = "Perinatal and neonatal conditions (P00-P96)",
  "ISPA bawah lain (J20-J22)" = "Other lower respiratory infection (J20-J22)",
  "Dengue/DBD (A90-A91)" = "Dengue and dengue haemorrhagic fever (A90-A91)",
  "Malnutrisi (E40-E46)" = "Malnutrition (E40-E46)",
  "Kejang/epilepsi (R56, G40)" = "Seizure and epilepsy (R56, G40)",
  "Karies/penyakit gigi (K00-K05)" = "Dental caries and oral disease (K00-K05)",
  "PD3I/vaccine-preventable (campak, difteri, dll)" = "Vaccine-preventable diseases",
  "Otitis media (H65-H67)" = "Otitis media (H65-H67)",
  "Anemia gizi (D50, D64)" = "Nutritional anaemia (D50, D64)",
  "Infeksi saluran kemih (N10, N39)" = "Urinary tract infection (N10, N39)",
  "Rumah Sakit" = "Hospital", "Klinik Pratama" = "Primary clinic", "Dokter Umum" = "General practitioner",
  "Klinik Utama" = "Main clinic", "Apotik" = "Pharmacy", "Dokter Gigi" = "Dentist",
  "Jawa" = "Java", "Sumatera" = "Sumatra", "Bukan Pekerja" = "Non-worker",
  "PBPU (Mandiri)" = "PBPU (self-paying)", "PBI APBD" = "PBI APBD (local-subsidised)",
  "PBI APBN" = "PBI APBN (central-subsidised)", "Kelas I" = "Class I", "Kelas II" = "Class II",
  "Kelas III" = "Class III", "Jenis Kelamin" = "Sex", "Kelompok Usia" = "Age group",
  "Segmentasi (Membership)" = "Membership segment", "Kelas Rawat" = "Care class", "Pulau" = "Island",
  "Tidak diketahui" = "Unknown", "Kepulauan Riau" = "Riau Islands",
  "RS Kelas A" = "Class A hospital", "RS Kelas B" = "Class B hospital",
  "RS Kelas C" = "Class C hospital", "RS Kelas D" = "Class D hospital",
  ## co-condition labels of Table G1 (edition 3: the table is rebuilt, so its labels are written in English too)
  "Kondisi neonatal (P)" = "Neonatal conditions (P)", "Diare (A08-09)" = "Diarrhoea (A08-09)",
  "Kejang/epilepsi (R56/G40)" = "Seizure and epilepsy (R56/G40)", "Kelainan kongenital (Q)" = "Congenital anomalies (Q)",
  "Tuberkulosis (A15-19)" = "Tuberculosis (A15-19)", "Anemia (D50/D64)" = "Anaemia (D50/D64)",
  "Malnutrisi (E40-46)" = "Malnutrition (E40-46)", "Asma (J45-46)" = "Asthma (J45-46)"
)
## the label columns of the bundle that carry such categories
EN_LAB_COLS <- c("sex_lab", "owner", "pbi", "level", "setting", "age_kat", "grp", "grpc", "cluster", "perujuk",
                 "island", "kondisi", "char", "segmen", "kelas_rs", "prov_name")
.relab <- function(x) {
  if (is.factor(x)) {
    lv <- levels(x); hit <- lv %in% names(EN_LAB)
    if (any(hit)) { lv[hit] <- unname(EN_LAB[lv[hit]]); levels(x) <- lv }
    x
  } else if (is.character(x)) {
    hit <- !is.na(x) & x %in% names(EN_LAB)
    if (any(hit)) x[hit] <- unname(EN_LAB[x[hit]])
    x
  } else x
}
.relab_df <- function(d) {
  if (is.data.frame(d)) for (cn in intersect(names(d), EN_LAB_COLS)) d[[cn]] <- .relab(d[[cn]])
  d
}
A <- lapply(A, .relab_df)

## INA-CBG group names of Table H5 are Indonesian strings in the bundle; their English display names (one to one).
CBG_EN <- c(
  "Infeksi Non Bakteri Ringan" = "Mild non-bacterial infection",
  "Neonatal, Bbl Group-4 Tanpa Prosedur Mayor Ringan" = "Mild neonatal birth-weight group 4 without a major procedure",
  "Neonatal, Bbl Group-5 Tanpa Prosedur Mayor Ringan" = "Mild neonatal birth-weight group 5 without a major procedure",
  "Neonatal, Berat Badan Lahir Group-5 Dengan Sindroma Distres Pernafasan Ringan" =
    "Mild neonatal birth-weight group 5 with respiratory distress syndrome",
  "Nyeri Abdomen & Gastroenteritis Lain-Lain (Ringan)" = "Other abdominal pain and gastroenteritis (mild)",
  "Penyakit Infeksi Bakteri Dan Parasit Lain-Lain Ringan" = "Other mild bacterial and parasitic infectious diseases",
  "Penyakit Infeksi Bakteri Dan  Parasit Lain-Lain Ringan" = "Other mild bacterial and parasitic infectious diseases",
  "Penyakit Kronis Kecil Lain-Lain" = "Other minor chronic disease",
  "Peradangan Epiglotis, Telinga Tengah, Ispa Dan Laringotrakeitis Ringan" =
    "Mild epiglottitis, otitis media, acute respiratory infection, and laryngotracheitis",
  "Prosedur Rehabilitasi" = "Rehabilitation procedure",
  "Serangan Kejang Ringan" = "Mild seizure episode",
  "Simple Pneumonia & Whooping Cough Ringan" = "Mild simple pneumonia and whooping cough",
  "Ventilasi Mekanikal Long Term Tanpa Trakeostomi Berat" = "Severe long-term mechanical ventilation without tracheostomy"
)
