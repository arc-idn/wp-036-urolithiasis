# Urinary Stones in Health Insurance Claims, 2015-2024

ARC Working Paper No. 36, version 1 (29 November 2026). ARC Research Center, Non-Communicable Diseases. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/36/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-036-urolithiasis/releases/tag/v1) (ARC-WP-036-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Urinary stones are common and often recur, and treatment depends on procedures available only in hospitals (Raheem et al., 2017; Sorokin et al., 2017). Little is known from JKN claims about how many patients with urinary stones the national health insurance scheme serves, who the patients are, where the patients live, which procedures the patients receive, what the care costs and whether service is spread equally across membership segments and provinces.

<details><summary>Abstract</summary>

Background. Urinary stones are common and often recur, and treatment depends on procedures available only in hospitals (Raheem et al., 2017; Sorokin et al., 2017). Little is known from JKN claims about how many patients with urinary stones the national health insurance scheme serves, who the patients are, where the patients live, which procedures the patients receive, what the care costs and whether service is spread equally across membership segments and provinces.

Methods. The analysis used the regular sample of the BPJS Kesehatan Sample Data, a one per cent sample of JKN households weighted to national projections, from 2015 to 2024. The cohort contains 39,610 patients with a code N20, N21, N23 or N13 in a hospital claim, representing 3,300,378 weighted patients. The paper describes how many patients JKN served, patient profiles and geography, routes to care, procedures and patient returns, hospital stays, deaths and other conditions, and the amount verified by BPJS Kesehatan. The paper describes equity across sex, age, membership segments and provinces and reports weighted estimates without confidence intervals.

Findings. JKN served 804,173 weighted patients in 2024 against 196,747 in 2015, a rate of 289.4 per 100,000 members against 125.5, because the number of patients grew faster than membership. Among the patients, 59.7% were men and 46.1% were aged 40 to 59 years compared with 27.7% of the members, and 60.9% were seen only in hospital. Of the patients, 19.8% ever received a procedure, and endoscopic procedures were 55.6% of the patients with a procedure against 17.4% for ESWL. The rate of patients served over ten years differed 7.4-fold between provinces with a known code and was 2.9 times as high in the non-subsidised segments as in the subsidised segments. The verified amount of the hospital claims was IDR 19,963.3 billion over the ten years, and procedures accounted for 47.5% of the amount.

Interpretation. The claims record patients who reach a hospital, so the patient count is a lower bound on the number of people with a urinary stone. The gap between the subsidised and other segments is the largest difference in the claims, and the claims cannot show whether the gap means fewer stones or less access to hospitals. The claims identify the procedures JKN paid for but do not show hospital capacity or procedure results. The paper therefore does not support a conclusion on choosing between lithotripsy and endoscopic procedures.

Keywords: urolithiasis; kidney stones; national health insurance; claims data; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_urolithiasis_EN.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (17 scripts in R, with the style files of the render; 21 files in all). |
| `outputs/` | 1 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 45 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `bit64`, `dplyr`, `ggplot2`, `gt`, `jsonlite`, `knitr`, `lubridate`, `ragg`, `rmapshaper`, `scales`, `sf`, `svglite`, `tibble`, `tidyr`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`, `code/R/engine_urolithiasis.R`.
5. The render reads intermediate files written by the analysis steps (`hospital_claims.rds`, `uro_jkn_aggregates.rds`); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render report_urolithiasis_EN.qmd`. The header comment of `report_urolithiasis_EN.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/36/ and update the suppression first.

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

<details><summary>Tables in outputs/ (1)</summary>

- `outputs/tables/A3_geo_pulau.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (45)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `tables/A1_epidemiologi.csv`
- `tables/A2_piramida_usia_sex.csv`
- `tables/A3_geo_provinsi_top12.csv`
- `tables/A3_kabupaten_top20.csv`
- `tables/A3b_served_rate_iklim.csv`
- `tables/A4_lokasi_batu.csv`
- `tables/A5_modalitas_intervensi.csv`
- `tables/A6_volume_prosedur_tahun.csv`
- `tables/A7_rekurensi_distribusi.csv`
- `tables/A7_rekurensi_ringkasan.csv`
- `tables/B_cakupan_level.csv`
- `tables/B_utilisasi_level_tahun.csv`
- `tables/C1_los_kelasRS.csv`
- `tables/C1_los_kelompok.csv`
- `tables/C1_setting_split.csv`
- `tables/C2_igd_tahun.csv`
- `tables/C2_kepemilikan.csv`
- `tables/C2_prosedur_per_kelasRS.csv`
- `tables/D1_geografi_rujukan.csv`
- `tables/D1_tipe_perujuk.csv`
- `tables/E2_service_desert.csv`
- `tables/E_member_faskes_geo.csv`
- `tables/F1_mortalitas_tahun.csv`
- `tables/G1_jumlah_komorbiditas.csv`
- `tables/G1_komorbiditas.csv`
- `tables/H1_biaya_per_modalitas.csv`
- `tables/H1_biaya_prosedur_vs_total.csv`
- `tables/H2_biaya_kategori.csv`
- `tables/H2_cbg_top12.csv`
- `tables/H2_pareto.csv`
- `tables/I1_tabel1_n.csv`
- `tables/I1_tabel1_vs_genpop.csv`
- `tables/I2_served_rate_provinsi.csv`
- `tables/I2_served_rate_sex.csv`
- `tables/I2_served_rate_usia.csv`
- `tables/I2_ses_gradient.csv`
- `tables/I2_ses_gradient_prosedur.csv`
- `tables/I3_conc_index.csv`
- `tables/I3_ses_gradient.csv`
- `tables/L0_cohort_flow.csv`
- `tables/L0_strata_diagnostik.csv`
- `tables/T4_2_fkp02_referral_gate.csv`
- `tables/T8_0a_annual_spending.csv`
- `tables/T9_5_age_standardised_ratio.csv`

</details>

## How to cite

ARC Research Center, Non-Communicable Diseases (2026). *Urinary Stones in Health Insurance Claims, 2015-2024* (ARC Working Paper No. 36, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/36/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
