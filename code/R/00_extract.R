## ==========================================================================
## MNC-E-04  Under-five children in JKN claims: DATABASE STEP (one SELECT, grouped counts, no analytic decisions)
##
## Who runs it: an authorised person, once, with read access to the BPJS Kesehatan sample database (BPJS_DB_NAME). The report does NOT need it:
## it renders from data/frozen/. What this step adds is the count of the U5 inpatient claims BY FKL23 CODE (severity level), which
## the frozen bundle lacks (the engine of 29 August 2026 collapsed code 4, the real severe level, into "not recorded").
## As soon as data/extract/severity_fkl23.csv exists the report recomputes Table C5 and the severity sentence from it.
##
## Run from the analysis/ folder (or from RStudio with the project open):
##     Sys.setenv(PGPASSWORD = "<ask the data steward>")    # in the console only; never in a file
##     source("R/00_extract.R")
## Connection: the BPJS Kesehatan sample database (BPJS_DB_NAME), host/port/user from BPJS_DB_HOST / BPJS_DB_PORT / BPJS_DB_USER (defaults the database host, $BPJS_DB_PORT,
## $BPJS_DB_USER). The password is read by the PostgreSQL client library from PGPASSWORD or ~/.pgpass; this script never reads, prints
## or stores it. The only statement is a SELECT: nothing is written to the database.
##
## Which claims: schema reguler, table fkrtl, years 2015-2024, inpatient (FKL10 = 2), member aged 0-4 at the service date
## (age = year of FKL03 minus year of PSTV03, birth year 2009-2024): the engine's own definition of the U5 claims universe.
##
## Writes data/extract/severity_fkl23.csv with columns code (FKL23, empty when missing), raw (claims), wt (sum of PSTV15, rounded).
## Expected from the engine run of 29 August 2026: 130,340 claims in total, of which 109,825 with code 2 and 14,275 with code 3
## (the two levels the engine counted); weighted 5,354,511 and 746,869. The step stops if they differ (set ARC_ALLOW_DRIFT=1 to
## continue after a data refresh and report the new counts to the PI).
## ==========================================================================
suppressPackageStartupMessages({ library(DBI); library(RPostgres) })

## ---- work from analysis/ whatever the working directory is ---------------------------------------------------------
ROOT <- local({
  d <- normalizePath(getwd())
  while (!(dir.exists(file.path(d, "data", "frozen")) && dir.exists(file.path(d, "R")))) {
    p <- dirname(d)
    if (p == d) stop("Run this from inside the analysis folder of MNC-E-04 (it holds data/ and R/).")
    d <- p
  }
  d
})
setwd(ROOT)
dir.create(file.path("data", "extract"), recursive = TRUE, showWarnings = FALSE)

## ---- connection: no password in the call; libpq takes PGPASSWORD or ~/.pgpass ------------------------------------------
con <- dbConnect(RPostgres::Postgres(),
  dbname = Sys.getenv("BPJS_DB_NAME"), host = Sys.getenv("BPJS_DB_HOST"),
  port = as.integer(Sys.getenv("BPJS_DB_PORT")), user = Sys.getenv("BPJS_DB_USER"))

## U5 definition, copied from R/sql_engine/engine_u5.R (U5_FKRTL)
U5_FKRTL <- "(\"PSTV03\" IS NOT NULL AND EXTRACT(YEAR FROM \"PSTV03\") BETWEEN 2009 AND 2024
   AND (EXTRACT(YEAR FROM \"FKL03\")::int - EXTRACT(YEAR FROM \"PSTV03\")::int) BETWEEN 0 AND 4)"

sev <- dbGetQuery(con, sprintf("SELECT \"FKL23\"::int AS code, count(*)::int AS raw, round(sum(\"PSTV15\"::numeric))::float8 AS wt
  FROM reguler.fkrtl
  WHERE year BETWEEN 2015 AND 2024 AND \"FKL10\" = 2 AND %s
  GROUP BY 1 ORDER BY 1 NULLS LAST", U5_FKRTL))
dbDisconnect(con)

message(sprintf("U5 inpatient claims: %s in total; code 2 = %s, code 3 = %s, code 4 = %s (engine run of 29 Aug 2026: 130,340; 109,825; 14,275)",
                format(sum(sev$raw), big.mark = ","), format(sum(sev$raw[sev$code %in% 2]), big.mark = ","),
                format(sum(sev$raw[sev$code %in% 3]), big.mark = ","), format(sum(sev$raw[sev$code %in% 4]), big.mark = ",")))
if ((sum(sev$raw) != 130340 || sum(sev$raw[sev$code %in% 2]) != 109825 || sum(sev$raw[sev$code %in% 3]) != 14275) &&
    Sys.getenv("ARC_ALLOW_DRIFT") != "1")
  stop("Counts differ from the engine run of 29 Aug 2026. Report this to the PI; set ARC_ALLOW_DRIFT=1 only after a data refresh has been confirmed.")

write.csv(sev, file.path("data", "extract", "severity_fkl23.csv"), row.names = FALSE, na = "")
message("Done. Re-render analysis/report_u5_jkn_EN.qmd: Table C5 and the Pillar C severity sentence are now counted by FKL23 code.")
