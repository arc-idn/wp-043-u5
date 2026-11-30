# Step 8. Tables of the paper that are not companions of a figure: the headline table, the literature, the hypotheses and their reading, the reading
# guide, the named gaps, the implications, the map of the exhibits of edition 3 and the code map. Each returns a pipe table that its chunk in the text
# prints. Reads the number register of R/06_numbers.R and data/exhibit_map.csv; writes nothing.

# the eight findings that carry the paper; reads the register N
t_headline <- function() {
  d <- data.frame(
    Finding = c("Weighted children younger than five years served in 2024", "Weighted children who used primary care only, 2015 to 2024", "Share of hospital claims with a recorded primary-care referral, 2024",
                "Hospital admissions for ambulatory care sensitive conditions, 2024", "Case fatality of admissions (infants)", "Hospital spending in 2024, IDR billion (verified amount)",
                "Share of spending absorbed by the costliest 10% of the children with spending", "Served rate of the wage-earner segment against the segment subsidised by the national budget"),
    Value = c(N$w24$text, N$cov_fktp$text, N$ref24$text, N$acsc24$text, paste0(N$cfr$text, " (", N$cfr_inf$text, ")"), N$cost24$text, N$par10$text, paste0(N$seg_ratio$text, "-fold")),
    Section = c("@sec-rq1-trend", "@sec-rq3-levels", "@sec-rq3-referral", "@sec-rq5-acsc", "@sec-rq5-deaths", "@sec-rq7-year", "@sec-rq7-group", "@sec-rq8-segments"),
    check.names = FALSE)
  d <- d |> dplyr::mutate(Value = nodash(Value))
  XL[["T00_headline"]] <<- d[, 1:2]; utils::write.csv(d[, 1:2], file.path(OUT_DIR, "tables", "T00_headline.csv"), row.names = FALSE)
  tab(d, align = c("l", "r", "l"))
}

# the evidence of the literature, by layer; no data
t_literature <- function() tab(data.frame(
  `Evidence layer` = c("Need and vulnerability", "Care seeking and access", "Financing and inequality", "Primary care and referral"),
  `What the evidence establishes` = c(
    "Pneumonia and diarrhoea account for about a quarter of deaths of children younger than five years worldwide, with the highest risk early in life [@who2024]. Complications of preterm birth, lower respiratory infections, intrapartum events and diarrhoea are the leading causes [@perin2022].",
    "Care seeking for children with fever, diarrhoea or respiratory infection rose between 2002 and 2017 and is associated with the ability to meet expenses, distance, wealth and region [@khasanah2023]. About one in four children with respiratory symptoms received no medical care [@titaley2020].",
    "A panel evaluation found larger gains in use of care for contributory than for subsidised members [@erlangga2019]. A claims study found that subsidised members used primary care more and reached secondary or tertiary care less often, and with more severe illness when they did [@nugroho2023].",
    "A study of children at primary care found that Puskesmas give healthy-child visits and private clinics give mainly curative care, and that referrals go to ear, nose and throat and skin clinics after paediatrics [@indra2026]. Pneumonia, gastroenteritis and asthma are the leading admissions treatable in ambulatory care among Brazilian children younger than five years [@pedraza2017]."),
  `How it informs the analysis` = c(
    "Newborn conditions, pneumonia and diarrhoea are the priority groups for burden, severity and cost.",
    "A low recorded rate can mean that illness was not recognised, that care was not sought, or that care was not reached, so the insured denominator stays visible.",
    "Membership can raise the average use while leaving a gradient in the intensity and timing of care, so segment, referral and hospital outcomes are read together.",
    "The origin of a referral and the share of admissions with a recorded primary-care step are findings about the health system and not only administrative details."),
  `Boundary of the reading` = c(
    "Global mortality is not an Indonesian incidence denominator and does not identify which child reached JKN.",
    "Survey symptoms are not claims and do not show which insured child later entered hospital.",
    "The studies do not estimate clinical appropriateness or preventable savings for children younger than five years.",
    "A missing referral field can reflect recording or the structure of the episode, and does not prove a bypass or poor care."),
  check.names = FALSE), align = rep("l", 4))

# hypotheses and the evidence missing from claims; no data
t_hypotheses <- function() tab(data.frame(
  Hypothesis = c("H1 Served population", "H2 Pathway", "H3 Referral", "H4 Reasons for care", "H5 Outcomes and preventable care", "H6 Spending", "H7 Inequality"),
  Expectation = c(
    "The number of children served rises over the decade, and the pandemic lowers use in 2020 and 2021.",
    "Most children use primary care, infants reach hospital because of the care of the newborn, and a group of children is recorded in hospital only.",
    "The recorded referral rises as recording improves, and most referrals come from hospitals and stay inside the district.",
    "Infections dominate primary care, and conditions of the newborn and pneumonia dominate admissions, severity and stay.",
    "A substantial share of admissions is for conditions that primary care and immunisation can prevent, and the case fatality is highest in the youngest children.",
    "Admissions take most of the spending, and spending concentrates in newborn conditions, in infants and in a small share of children.",
    "Served rates are lower in the subsidised segments and in the provinces of the east."),
  `Evidence missing from claims` = c(
    "The child membership of each year, children who never seek care and children outside the scheme.",
    "The reason for the first admission, births in hospitals that do not claim, and a primary-care contact that left no claim.",
    "Referrals that the field does not record, and the supply of hospitals by district.",
    "Anthropometry, birth weight and the conditions treated outside the scheme.",
    "Whether the child had sought care earlier, vaccination status, and deaths outside hospital.",
    "Costs paid by families, indirect costs and the cost of medicines in primary care.",
    "Household wealth and need: the membership segment is the only proxy, and need cannot be separated from access."),
  check.names = FALSE), align = rep("l", 3))

# what each class of number can bear; no data
t_reading <- function() tab(data.frame(
  `Class of number` = c("Weighted counts and rupiah totals", "Served rates per 1,000 members", "Counts of 2022 that include primary care", "Shares of sampled children or claims", "Cells with fewer than about thirty sampled children", "Series of 2015 and 2016 for deaths, referral and ACSC admissions", "Comparisons between segments"),
  `What the number can bear` = c("An order of magnitude on the scale of the sample, and the ordering of groups.", "The ordering of provinces and segments and the size of a gap.", "A lower bound.", "A comparison within the sample, with the sampled count beside the number.",
                                  "A magnitude and an ordering.", "Reading from 2017 onward.", "The size of a difference between recorded groups."),
  `What the number cannot bear` = c("A statement of the national level.", "A share of children served, an annual rate or a prevalence.", "A trough or a trend through 2022.", "A national share, because the sample draws some strata at a higher rate.",
                                    "A rate, a trend or an equity claim.", "A trend across 2016 and 2017.", "A statement of cause, or of access separated from need."),
  check.names = FALSE), align = rep("l", 3))

# the seven hypotheses read against the evidence; reads the register N
t_hyp_reading <- function() tab(data.frame(
  Hypothesis = c("H1 Served population", "H2 Pathway", "H3 Referral", "H4 Reasons for care", "H5 Outcomes and preventable care", "H6 Spending", "H7 Inequality"),
  Evidence = c(
    paste0("The weighted children served fell by ", N$pand_drop$text, " from 2019 to 2021 and reached ", N$w24$text, " in 2024, ", N$ratio24_19$text, " of the level of 2019; the count of 2022 is a lower bound."),
    paste0("Of the weighted children served, ", N$cov_fktp$text, " used primary care only, ", N$cov_both$text, " both levels and ", N$cov_fkrtl$text, " a hospital only; infants are ", N$inf_fkrtl$text, " of the children with a hospital claim."),
    paste0("The recorded referral rose from almost none to ", N$ref24$text, " of the hospital claims; hospitals are the referrer of ", N$ref_hosp$text, " of the referred admissions, and ", N$refgeo_same$text, " of the referrals stay in the district."),
    paste0("Acute upper respiratory infection is ", N$cl_fktp_urti$text, " of primary-care claims; perinatal and neonatal conditions are ", N$cl_fkrtl_peri$text, " of hospital claims and pneumonia has the longest mean stay (", N$los_pneu$text, " days)."),
    paste0("Of the admissions of 2024, ", N$acsc24$text, " were for ACSC, and the case fatality of admissions is ", N$cfr_inf$text, " for infants and ", N$cfr_1$text, " at age 1 against ", N$cfr_34$text, " at ages 3 to 4."),
    paste0("Inpatient claims take ", N$inp_share_decade$text, " of the spending, perinatal and neonatal conditions ", N$cost_peri_share$text, ", infants ", N$cost_inf_share$text, ", and the costliest 10% of the children with spending absorb ", N$par10$text, "."),
    paste0("The served rate runs from ", N$seg_apbn$text, " per 1,000 in PBI APBN to ", N$seg_ppu$text, " in PPU, and from ", N$rate_papua$text, " in Papua to ", N$rate_dki$text, " in DKI Jakarta.")),
  Reading = c("Agrees; the share of children who use care and the growth of membership are not separated.", "Agrees; a hospital-only record can have several origins.", "Agrees; the recorded referral before 2018 is a lower bound.",
              "Agrees for the conditions; severity and stay are reported by level and by condition group and not by age.", "Agrees; an ACSC admission is a signal and not a proof of a missed contact.",
              "Agrees; spending is projected from the sample.", "Agrees; the segment is a proxy of position, the rates are cumulative, and need is not separated from access."),
  check.names = FALSE), align = rep("l", 3))

# the eight named gaps; no data
t_gaps <- function() tab(data.frame(
  Gap = c("Child membership of each year", "Complete primary-care file of 2022", "Community prevalence from the household surveys", "Anthropometry and birth weight", "Vaccination status", "Deaths outside hospital", "Household wealth", "Supply by district"),
  `What is missing` = c("Child members by province, segment and age for each year, with a verified source for 2020 to 2024.", "The primary-care visits of 2022, which the data hold almost empty.",
                        "Riskesdas 2018 and SKI 2023 prevalence of respiratory infection, diarrhoea and immunisation coverage.",
                        "Weight and height of the child and weight at birth.", "A link between the claims and the immunisation record of the child.",
                        "Community and neonatal deaths, needed for infant and under-five mortality.", "Household wealth, to replace the membership segment as the proxy of position.",
                        "Paediatric specialists, neonatal and paediatric intensive care beds and facilities that follow the Integrated Management of Childhood Illness strategy."),
  `What it would allow` = c("Annual served rates and a comparison with the membership.", "A series through 2022 without a gap.", "A reading of the served children against the children who need care.", "Stunting, wasting and low birthweight.",
                            "A vaccination status in place of the proxy of codes.", "Infant and under-five mortality rates.", "Equity measures that do not rest on a segment.", "A reading of the served rate against supply."),
  check.names = FALSE), align = rep("l", 3))

# from the observed pattern to the reading that the data support; no data
t_implications <- function() tab(data.frame(
  `Observed pattern` = c("Large gradients of the served rate by membership segment and by province", "Primary care only, hospital only and referral pathways exist side by side", "Admissions for ACSC and inpatient spending are concentrated",
                         "Newborn and infant outcomes are more severe", "The recorded referral fills from 2018 and hospitals are the main referrer"),
  `Reading that the data support` = c("Membership and place are strongly associated with recorded use among insured children.", "JKN contact is not one linear journey, and direct entry and incomplete recording of referral are common.",
                                      "Hospital care carries the largest financial burden and an actionable signal for prevention.", "The first years of life remain a priority for early recognition, referral and hospital quality.", "The referral field describes the system better each year and cannot yet describe the gatekeeping of admissions."),
  `Measurement needed before a mechanism or an effect is assigned` = c("Enrolment, travel time, facility supply and community need, linked to the claims, to separate unmet need from care seeking and service availability.",
                                      "Episode-linked records and clinical review to tell an appropriate direct admission from a missed or unrecorded first contact.",
                                      "Case-mix review, coding audit and a counterfactual evaluation before preventability or savings are attached.",
                                      "Age-specific clinical pathways and linked mortality data to tell biological risk from delayed or selective recording.",
                                      "A referral recorded for every admission and a series without the gap of 2015 and 2016."),
  check.names = FALSE), align = rep("l", 3))

# the map of the exhibits of edition 3; reads data/exhibit_map.csv
t_exhibit_map <- function() tab(read.csv("data/exhibit_map.csv", check.names = FALSE, stringsAsFactors = FALSE))

# the code map of the analysis folder; no data
t_code_map <- function() tab(data.frame(
  File = c("report_u5_jkn_EN.qmd, sections/p01 to p11", "R/03_setup.R", "R/00_extract.R", "R/01_bundle.R", "R/02_corrections.R", "R/arc_equity.R, R/arc_map.R, R/arc_engine_helpers.R", "R/04_house.R", "R/05_text_helpers.R, R/06_numbers.R", "R/07_exhibits.R", "R/08_tables.R",
           "R/09_workbook.R, R/10_revisions.R", "R/sql_engine/engine_u5.R", "R/arc_style.R, R/arc_report_quarto.css, R/_arc/arc-report.scss, R/mobile_toc.html, R/apa.csl", "_quarto.yml, R/inline_css.R", "references.bib",
           "data/frozen/u5_jkn_aggregates.rds, data/extract/severity_fkl23.csv, data/crosscheck_ages0to4_child_run.csv, data/exhibit_map.csv", "geo/"),
  `What it does` = c("The paper: runs the steps below in order, draws its exhibits and writes its text", "Checks the packages, sets the options and the ARC style",
    "Database step, run once by an authorised person: counts the inpatient claims by severity code (one SELECT, no decisions)",
    "Reads the frozen aggregate bundle, turns bigint counts into numbers and the engine labels into English; no analytical decision",
    "The two corrections of edition 3: inpatient severity by code and the denominator of the co-condition shares",
    "The locked concentration-index method, the choropleth helper and the helpers of the engine", "Chart colours (MNC maroon), chart theme, number formats and the helper that writes the numbers behind every table to outputs/tables/",
    "Number register of the text, with the figures of the literature and their sources; the validator and the inequality measures", "Every figure of the paper and the companion table kept with it, and the tables that stand alone", "The tables that are not companions of a figure",
    "Companion workbook of every table; the rows of the revision history", "Database engine that wrote the aggregate bundle on 29 August 2026 (kept for the record; not run by the paper; cleaning and aggregation happen inside the database)",
    "Page style, contents panel, phone layout and reference style", "Quarto project: options of the page, and the step that inlines the theme stylesheets after rendering", "The sources cited in the text",
    "The frozen bundle of 66 aggregate objects, the severity counts, the yearly counts of children aged 0 to 4 years from a later run for children aged 0 to 17 years, and the map of the exhibits", "Provincial boundaries of the map"),
  Reads = c("The files below", "Nothing", "The database (read only; password from the environment)", "data/frozen/", "List A, data/extract/", "List A", "R/arc_style.R, list A", "List A, the number register", "List A, the number register",
            "The number register, data/exhibit_map.csv", "The record of tables, list A", "The database (read only)", "Nothing", "Nothing", "Nothing", "Nothing", "Nothing"),
  Writes = c("report_u5_jkn_EN.html", "outputs/ (empty folders)", "data/extract/severity\\_fkl23.csv", "Nothing", "outputs/comorbid.csv", "Nothing", "outputs/tables/\\*.csv (through the helper)", "outputs/\\_numbers.csv (at the end of the render)", "outputs/tables/\\*.csv",
             "outputs/tables/T00\\_headline.csv", "outputs/u5\\_jkn\\_report\\_tables.xlsx", "data/frozen/u5\\_jkn\\_aggregates.rds", "Nothing", "The inlined html", "Nothing", "Nothing", "Nothing"),
  check.names = FALSE), align = rep("l", 4))

# the reproduction path from the database to the paper; reads list A
t_repro <- function() tab(data.frame(
  Component = c("Engine", "Aggregate bundle", "Severity counts", "Printed values of the earlier edition", "This paper"),
  Location = c("R/sql_engine/engine_u5.R", "data/frozen/u5_jkn_aggregates.rds", "data/extract/severity_fkl23.csv (written by R/00_extract.R)", "outputs/ of edition 3 (archived)", "report_u5_jkn_EN.qmd"),
  Status = c("Run on 29 August 2026; the engine reads the database and cleans and aggregates inside the database",
             sprintf("%d objects, %s sampled children; the bundle is the frozen output of the engine", N_OBJ, fmt(nrow(A$pt))),
             "Counted by the severity code from the claims; the counts of the two named levels equal the engine counts",
             "Companion tables of the paper are equal to those of edition 3 (labels in English)",
             "Single source; every number in the text is computed from the bundle through the number register"),
  check.names = FALSE), align = rep("l", 3))
