## ==========================================================================
## MNC-E-04  Edition 3 corrections: inpatient severity (Table C5) and the co-condition shares (Table G1).
##
## 1. Severity. FKL23 is the INA-CBG severity level, coded 2 = mild (I), 3 = moderate (II), 4 = severe (III); 1 is an
##    outpatient label. The SQL engine of 29 August 2026 mapped 1/2/3 to Ringan/Sedang/Berat, so code 2 was printed as
##    "moderate", code 3 as "severe", and code 4, the real severe level, fell into "Tidak tercatat" (not recorded).
##    * With data/extract/severity_fkl23.csv (written by R/00_extract.R, one SELECT, grouped counts) the table is counted by
##      code: mild, moderate, severe, not recorded.
##    * Without it, the frozen bundle still allows the two levels it counted to be named correctly (its "2. Sedang" row is
##      code 2 = mild, its "3. Berat" row is code 3 = moderate); code 4 cannot be separated from the claims without a
##      severity code, so that row is labelled "Severe or not recorded".
## 2. Co-conditions. The engine scanned the hospital diagnosis fields (FKL15A and SDX) of the FKRTL claims, which exist only for
##    the patients with a hospital claim, but divided the patient counts by all 175,419 served under-five patients (who include
##    children seen only in primary care). The share is now over the patients whose hospital claims were scanned
##    (A$cohort_flow$fkrtl_pts = 106,569). No patient count changes.
## Reads : A and SEV_FROZEN (R/01_bundle.R), data/extract/severity_fkl23.csv when present.
## Writes: outputs/comorbid.csv (same name, columns and Indonesian labels as the engine wrote it, with the corrected shares; the deck
##         builder reads it). outputs/severity_dist.csv, which the deck builder also reads by its old labels, is left as the engine
##         wrote it; the corrected severity table is outputs/tables/Table_C5.csv.
## ==========================================================================

## ---- 1. severity ---------------------------------------------------------------------------------------------------
SEV_LEVELS <- c(`2` = "2. Mild", `3` = "3. Moderate", `4` = "4. Severe")
SEV_EXTRACT <- file.path("data", "extract", "severity_fkl23.csv")
## the bundle of edition 3 (made by the corrected engine) already counts FKL23 by code, with the labels 2. Ringan, 3. Sedang, 4. Berat
SEV_ENGINE3 <- "4. Berat" %in% SEV_FROZEN$sev
SEV_MODE <- if (file.exists(SEV_EXTRACT)) "counted by FKL23 code (data/extract/severity_fkl23.csv)" else
            if (SEV_ENGINE3) "counted by FKL23 code (corrected engine)" else "relabelled from the frozen bundle of 29 August 2026"
## names of the engine labels: the engine of 29 Aug 2026 called code 2 "2. Sedang" and code 3 "3. Berat"; the corrected one "2. Ringan", "3. Sedang"
fz_mild <- if (SEV_ENGINE3) "2. Ringan" else "2. Sedang"
fz_mod  <- if (SEV_ENGINE3) "3. Sedang" else "3. Berat"

if (file.exists(SEV_EXTRACT)) {
  ex <- read.csv(SEV_EXTRACT, stringsAsFactors = FALSE)                         # columns: code, raw, wt (one row per FKL23 value)
  code <- suppressWarnings(as.integer(ex$code))
  lab <- ifelse(code %in% c(2L, 3L, 4L), SEV_LEVELS[as.character(code)], "Not recorded")
  sev <- aggregate(cbind(raw, wt) ~ sev, data = data.frame(sev = lab, raw = ex$raw, wt = ex$wt), FUN = sum)
  sev <- sev[match(c(unname(SEV_LEVELS), "Not recorded"), sev$sev), ]
  sev <- sev[!is.na(sev$sev), ]
  ## the extract must reproduce what the engine counted for the two levels it did count, and the claim total
  fz <- setNames(SEV_FROZEN$raw, SEV_FROZEN$sev)
  chk <- c(mild = sev$raw[sev$sev == "2. Mild"] == fz[[fz_mild]],
           moderate = sev$raw[sev$sev == "3. Moderate"] == fz[[fz_mod]],
           total = sum(sev$raw) == sum(SEV_FROZEN$raw))
  if (!all(chk) && Sys.getenv("ARC_ALLOW_DRIFT") != "1")
    stop("data/extract/severity_fkl23.csv does not reproduce the engine counts (", paste(names(chk)[!chk], collapse = ", "),
         "). Report this to the PI; set ARC_ALLOW_DRIFT=1 only after a data refresh has been confirmed.")
} else if (SEV_ENGINE3) {
  s0 <- SEV_FROZEN[match(c("2. Ringan", "3. Sedang", "4. Berat", "Tidak tercatat"), SEV_FROZEN$sev), ]
  sev <- data.frame(sev = c(unname(SEV_LEVELS), "Not recorded"), raw = s0$raw, wt = s0$wt)
} else {
  s0 <- SEV_FROZEN[match(c("2. Sedang", "3. Berat", "Tidak tercatat"), SEV_FROZEN$sev), ]
  sev <- data.frame(sev = c("2. Mild", "3. Moderate", "Severe or not recorded"), raw = s0$raw, wt = s0$wt)
}
rownames(sev) <- NULL
A$severity_dist <- sev

## the severity sentence of Pillar C, written from the table (it used to be fixed text that read the labels wrongly)
.n <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
sev_sentence <- function(s = A$severity_dist) {
  r <- setNames(s$raw, s$sev); tot <- sum(s$raw)
  if ("4. Severe" %in% s$sev) {
    sprintf(paste0("The severity level (FKL23) of the %s inpatient claims shows that most cases were classified as mild (%s claims), ",
                   "%s as moderate and %s as severe; %s."),
            .n(tot), .n(r[["2. Mild"]]), .n(r[["3. Moderate"]]), .n(r[["4. Severe"]]),
            if (r[["Not recorded"]] == 1) "1 claim carries no usable severity code" else paste(.n(r[["Not recorded"]]), "claims carry no usable severity code"))
  } else {
    sprintf(paste0("The severity level (FKL23) of the %s inpatient claims shows that most cases were classified as mild (%s claims) ",
                   "and %s as moderate; the remaining %s claims are severe (code 4) or carry no severity code, and the frozen ",
                   "aggregate bundle does not separate the two."),
            .n(tot), .n(r[["2. Mild"]]), .n(r[["3. Moderate"]]), .n(r[["Severe or not recorded"]]))
  }
}

## ---- 2. co-condition shares ------------------------------------------------------------------------------------------
N_FKRTL_PTS <- as.numeric(A$cohort_flow$fkrtl_pts)             # patients with at least one hospital (FKRTL) claim
N_SERVED_PTS <- as.numeric(A$n_u5_pts)                          # all served under-five patients (the old denominator)
co <- A$comorbid
co$pct_old <- co$pct                                            # the published share, kept for the revision table
co$pct <- round(100 * co$n_pts / N_FKRTL_PTS, 1)
A$comorbid <- co
inv <- setNames(names(EN_LAB), unname(EN_LAB))                                 # back to the engine's own labels for the file other scripts read
co_out <- data.frame(kondisi = ifelse(co$kondisi %in% names(inv), inv[co$kondisi], co$kondisi), n_pts = co$n_pts, pct = co$pct)
write.csv(co_out, file.path("outputs", "comorbid.csv"), row.names = FALSE)

## the two numeric paragraphs of Pillar G, written from the table (the third paragraph has no numbers and stays in the prose file)
cpct <- function(lab) sprintf("%.1f", co$pct[match(lab, co$kondisi)])
g_para1 <- sprintf(paste0("Analysis of co-conditions among under-fives with hospital (FKRTL) claims shows that neonatal conditions (P-codes) ",
  "are the most frequently appearing co-condition, found in %s percent of the %s patients whose hospital diagnosis fields were scanned. ",
  "Diarrhoea (%s percent), pneumonia (%s percent), and seizure/epilepsy (%s percent) also frequently appear as accompanying conditions. ",
  "Congenital anomalies (Q-codes) were found in %s percent of patients, tuberculosis in %s percent, and dengue in %s percent."),
  cpct("Neonatal conditions (P)"), .n(N_FKRTL_PTS), cpct("Diarrhoea (A08-09)"), cpct("Pneumonia (J12-18)"),
  cpct("Seizure and epilepsy (R56/G40)"), cpct("Congenital anomalies (Q)"), cpct("Tuberculosis (A15-19)"), cpct("Dengue (A90-91)"))
g_para2 <- sprintf(paste0("The nutrition-infection synergy mechanism is visible from the share of malnutrition (%s percent) and anaemia ",
  "(%s percent) appearing as co-conditions. Under-fives with malnutrition have a higher risk of severe infections such as pneumonia and ",
  "diarrhoea, and conversely recurrent infection can worsen nutritional status. This creates a mutually reinforcing cycle that raises ",
  "the risk of death, as reflected in the high malnutrition CFR (%s percent) despite the small number of cases."),
  cpct("Malnutrition (E40-46)"), cpct("Anaemia (D50/D64)"), sprintf("%.2f", A$cfr_by_cluster$cfr_pct[grepl("Malnutrition", A$cfr_by_cluster$cluster)][1]))
