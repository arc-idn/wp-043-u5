# Under-Five Child Health under JKN, Indonesia, 2015-2024

ARC Working Paper No. 43, version 1 (29 November 2026). ARC Research Center, Maternal Neonatal and Child Health. ARC Working Papers, Volume 1, Issue 3 (Mothers, children and older people).

- Paper page: https://arcinstitute.or.id/working-papers/43/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-043-u5/releases/tag/v1) (ARC-WP-043-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Lower respiratory infections, diarrhoea and complications of birth are leading causes of death among children younger than five years worldwide (Perin et al., 2022). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), covers most Indonesian children. Little is known from JKN claims about how many children younger than five years the scheme serves over time, how children reach care, what conditions, deaths and costs the claims record, and whether care is equal between regions and membership segments. The analysis used JKN claims from 2015 to 2024 to describe care for children aged 0 to 4 years. Eight questions covered the number of children served over time, the children’s profile and geography, the care pathway, reasons for care, preventable care and deaths, other hospital conditions, spending and inequality.

<details><summary>Abstract</summary>

Background. Lower respiratory infections, diarrhoea and complications of birth are leading causes of death among children younger than five years worldwide (Perin et al., 2022). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), covers most Indonesian children. Little is known from JKN claims about how many children younger than five years the scheme serves over time, how children reach care, what conditions, deaths and costs the claims record, and whether care is equal between regions and membership segments. The analysis used JKN claims from 2015 to 2024 to describe care for children aged 0 to 4 years. Eight questions covered the number of children served over time, the children’s profile and geography, the care pathway, reasons for care, preventable care and deaths, other hospital conditions, spending and inequality.

Methods. The analysis used the regular sample of the BPJS Kesehatan Sample Data (about one per cent of members), weighted to national projections. A child was a member aged 0 to 4 years in the year of service with at least one primary-care or hospital claim. The cohort included 175,419 children. The analysis described annual weighted counts of children served, levels of care, referrals, recorded conditions, length of stay and admission severity. Measures also included deaths recorded in hospital, admissions for ambulatory care sensitive conditions (ACSC), hospital spending based on the verified amount, and served rates by membership segment, province and island. The descriptive analysis examined the exhibits against the framework’s seven hypotheses.

Findings. The weighted number of children served was 1,848,498 in 2015, rose to 2,614,871 in 2017, fell to 1,055,036 in 2021 and reached 2,066,343 in 2024. The count for 2022 is a lower bound because the primary-care file for the year is almost empty. Of the weighted children served, 46.1% used primary care only, 32.9% used both levels and 21.0% used a hospital only. Perinatal and neonatal conditions were coded for the most children with an admission (37,827 sampled children), and ambulatory care sensitive conditions accounted for 29.2% of 2024 admissions. The case fatality of admissions was 0.97%, compared with 1.17% for infants. Hospital spending was IDR 3,698.6 billion in 2024. Inpatient claims accounted for 87.1% of spending over the ten years, infants for 38.6%, and the costliest 10% of children with spending for 45.3%. The served rate per 1,000 members was 1,023.2 in the wage-earner segment and 170.7 in the segment subsidised by the national budget (ratio 6.0); Java’s rate was 2.4 times the rate in Maluku and Papua.

Interpretation. JKN pays for a large and recovering volume of care for children younger than five years. Infants carry the heaviest hospital burden, and children in the subsidised segments and in the east are recorded least. Served rates are cumulative and describe recorded contact. The claims cannot separate need from access. The claims contain no anthropometry or deaths outside hospital. The count for 2022 and the series for 2015 and 2016 require careful interpretation. The share of children who use primary care, the share of hospital claims with a recorded referral, the share of admissions for ambulatory care sensitive conditions and the served rate by province and segment would show whether care for children improves.

Keywords: child health; under-five children; national health insurance; claims data; hospital care; preventable hospitalisation; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_u5_jkn_EN.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (17 scripts in R, with the style files of the render; 21 files in all). |
| `outputs/` | 3 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 111 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `bit64`, `dplyr`, `ggplot2`, `gt`, `jsonlite`, `knitr`, `lubridate`, `openxlsx`, `patchwork`, `ragg`, `rmapshaper`, `scales`, `sf`, `svglite`, `tibble`, `tidyr`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`, `code/R/sql_engine/engine_u5.R`.
5. Render the paper from the `paper/` folder: `cd paper && quarto render report_u5_jkn_EN.qmd`. The header comment of `report_u5_jkn_EN.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
6. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/43/ and update the suppression first.

## Disclosure control in the code

No count of people, claims, episodes or deaths under 10 may reach the paper, and the code enforces the rule each time
the paper is rendered, not only in this version:

- `code/R/sdc.R` is sourced by the number register: a registered count of 1 to 9 prints as "fewer than 10" in the text
  (numbers that are not counts of people, such as medians of days or numbers of checks, are listed in `SDC_KEEP`), and
  `sdc_fold()` folds the categories of a bar chart that hold fewer than 10 into a larger category;
- `paper/disclosure/gate.py` runs after every render (post-render step in `paper/_quarto.yml`). In every table it
  writes a count under 10 as `<10`, a value computed from it as `n<10`, and a further cell as `withheld` where a total
  or another printed number would reveal the hidden count by subtraction; it then stops the render with an error when a
  count under 10 is still written in the text or in a figure label. The phrases it accepts (proportions, category labels,
  definitions) are listed in `paper/disclosure/allow.json`;
- `.github/workflows/disclosure.yml` runs the same gate on every push and pull request (`gate.py --tree .`).

The gate needs Python 3 with `beautifulsoup4` (`pip install -r paper/disclosure/requirements.txt`).

## Disclosure check of the tables

Every table of the analysis was checked before it entered `outputs/`, and anything the check could not verify was left out. A table is kept only when it holds aggregates, with no row-level or person-level column; when every row that carries a number also carries the raw number of people it describes and that number is 10 or more; when every count cell is 10 or more; when no share implies a group of fewer than 10 people; and when no cell can be recovered by subtracting it from a total or from another published number of the paper or of another table.

<details><summary>Tables in outputs/ (3)</summary>

- `outputs/age_dist.csv`
- `outputs/geo_island.csv`
- `outputs/tables/framework_fig1.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (111)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `acsc_top.csv`
- `acsc_year.csv`
- `age_sex.csv`
- `cbg_top.csv`
- `cfr_by_age.csv`
- `cfr_by_cluster.csv`
- `cfr_inp.csv`
- `cluster_burden.csv`
- `cluster_trend.csv`
- `cohort_flow.csv`
- `comorbid.csv`
- `condition_integrated.csv`
- `cost_by_age.csv`
- `cost_cluster.csv`
- `cost_setting.csv`
- `cost_year.csv`
- `coverage.csv`
- `district_prev.csv`
- `emergency_year.csv`
- `fktp_top.csv`
- `fktp_year.csv`
- `genpop_dist.csv`
- `genpop_prov.csv`
- `genpop_seg.csv`
- `geo_prov.csv`
- `icu_proxy.csv`
- `incidence.csv`
- `los.csv`
- `los_class.csv`
- `los_cluster.csv`
- `mf_geo.csv`
- `mort_inhosp.csv`
- `ownership.csv`
- `pareto.csv`
- `pathway_summary.csv`
- `province_distribution.csv`
- `readmission.csv`
- `referral_geo.csv`
- `referral_rate_year.csv`
- `referrer_type.csv`
- `repr_index.csv`
- `served_rate_island.csv`
- `served_rate_prov.csv`
- `served_year.csv`
- `ses_gradient.csv`
- `ses_gradient_inp.csv`
- `setting_split.csv`
- `severity_dist.csv`
- `table1.csv`
- `table1_n.csv`
- `tables/T00_headline.csv`
- `tables/Table_1.csv`
- `tables/Table_1b.csv`
- `tables/Table_A1.csv`
- `tables/Table_A2.csv`
- `tables/Table_A3.csv`
- `tables/Table_A4.csv`
- `tables/Table_A5.csv`
- `tables/Table_B1.csv`
- `tables/Table_B2.csv`
- `tables/Table_B3.csv`
- `tables/Table_C1.csv`
- `tables/Table_C2.csv`
- `tables/Table_C3.csv`
- `tables/Table_C4.csv`
- `tables/Table_C5.csv`
- `tables/Table_C6.csv`
- `tables/Table_C7.csv`
- `tables/Table_CL1.csv`
- `tables/Table_CL2.csv`
- `tables/Table_CL3.csv`
- `tables/Table_CL4.csv`
- `tables/Table_CL5.csv`
- `tables/Table_D1.csv`
- `tables/Table_D2.csv`
- `tables/Table_D3.csv`
- `tables/Table_E1.csv`
- `tables/Table_F1.csv`
- `tables/Table_F2.csv`
- `tables/Table_F3.csv`
- `tables/Table_F4.csv`
- `tables/Table_F5.csv`
- `tables/Table_F6.csv`
- `tables/Table_FL1.csv`
- `tables/Table_FL2.csv`
- `tables/Table_G1.csv`
- `tables/Table_H1.csv`
- `tables/Table_H2.csv`
- `tables/Table_H3.csv`
- `tables/Table_H4.csv`
- `tables/Table_H5.csv`
- `tables/Table_H6.csv`
- `tables/Table_I1.csv`
- `tables/Table_I2.csv`
- `tables/Table_I3.csv`
- `tables/Table_I4.csv`
- `tables/Table_I5.csv`
- `tables/Table_I6.csv`
- `tables/Table_I7.csv`
- `tables/Table_Q2.csv`
- `tables/Table_R1.csv`
- `tables/Table_S1.csv`
- `tables/Table_S2.csv`
- `tables/Table_S3.csv`
- `top_groups.csv`
- `top_groups_fkrtl.csv`
- `top_groups_fktp.csv`
- `top_icd.csv`
- `u5_denom.csv`
- `util_year.csv`

</details>

## How to cite

ARC Research Center, Maternal Neonatal and Child Health (2026). *Under-Five Child Health under JKN, Indonesia, 2015-2024* (ARC Working Paper No. 43, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/43/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
