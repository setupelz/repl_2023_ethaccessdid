# Short-run effects of grid electricity access on rural non-farm entrepreneurship and employment in Ethiopia and Nigeria

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25126848.svg)](https://doi.org/10.5281/zenodo.25126848)

Archived on Zenodo: https://doi.org/10.5281/zenodo.25126848 (all versions).

Replication archive for Pelz, S., Pachauri, S. and Falchetta, G. (2023). Short-run effects of grid electricity access on rural non-farm entrepreneurship and employment in Ethiopia and Nigeria. *World Development Perspectives* 29, 100473. https://doi.org/10.1016/j.wdp.2022.100473

Replication deposit: Harvard Dataverse, https://doi.org/10.7910/DVN/9ZLPFR (CC0 1.0). The article used version 2.0; version 4.0 holds its panels, de-identified, in folder `article_2022`, and the earlier versions were withdrawn in December 2026. How to cite: `CITATION.cff`. Replication notes: `REPLICATION.md`.

## What this archive regenerates

The code in `Code/` is the code of version 2.0 of the Harvard Dataverse deposit (25 Nov 2022),
which made the published article. `run_all.R` runs it on the de-identified article panels, and a
second time with a corrected Ethiopia panel (household employment counts; `REPLICATION.md`,
item 1). Every output in `Manuscript/` is named after the article's table or figure. Where the
correction changes an output, both versions are kept, as `<name>_as_published` and
`<name>_updated`: Table 4(c), Fig. 3 and SI Fig. A7, and the Ethiopia ATT estimates behind Fig. 3.

Dataverse version 3.0 (Oct 2023) held the 2023 update of the analysis
(https://doi.org/10.17605/OSF.IO/TMHGK), a re-specified analysis that is not the article. It is
not part of this archive.

## Data access

- **Ships, panels:** the de-identified household panels of the article in `Data/raw/panels/`, and the corrected Ethiopia panel in `Data/processed/panels_updated/`. Compared with the Dataverse panels they lack the LSMS enumeration-area coordinates and the admin codes (`admin1` to `admin3`), and their household and enumeration-area ids are recoded keeping sort order. No script reads the removed columns, and every result is unchanged (`REPLICATION.md`). The panels are data derived from the World Bank LSMS-ISA surveys; cite the surveys as in Inputs.
- **Downloaded, Fig. 1 input:** 13 csvs exported from the Global Data Lab Area Database (version 4.0) on 19 April 2022: Ethiopia and Nigeria, national and urban/rural, 2006 to 2015. The Global Data Lab terms of use do not allow passing the data on, so they do not ship; `Data/raw/gdl_manifest.csv` lists their names, sizes and md5s. The per-indicator export used in 2022 is no longer offered. Version 4.0 is available only as the whole database, from https://globaldatalab.org/areadata/archive/ after a free Global Data Lab registration and login, with no scripted download. The header of `Code/00_check_gdl_downloads.R` gives the indicators, the layout and the file names to save into `Data/raw/gdl/`; whether files cut from the whole database match the 2022 export byte for byte has not been checked. `Rscript Code/00_check_gdl_downloads.R` checks the files against the manifest.
- **Downloaded, raw survey files:** the World Bank LSMS-ISA files, which may not be redistributed. They are needed for the Section 3.1 counts of rural households surveyed and to rebuild the panels. Download them with your own Microdata Library login (free registration; each study asks you to accept its public-use terms) from the six studies in the Inputs table, into `Data/raw/lsms/`. `Data/raw/lsms_manifest.csv` lists the 48 `.dta` files, the folder each goes in, the study it comes from, and the size and md5 of the copies used in 2022 and, for Ethiopia, of the current release. The current Ethiopia files are byte-identical to the 2022 copies for 2011-12 and 2013-14; the 2015-16 files differ only in one free-text column that no script reads. The Nigeria releases predate 2022. `Rscript Code/00_check_lsms_downloads.R` checks all 48 files; `Rscript Code/00_check_lsms_downloads.R counts` checks only the two files the counts need. The panel rebuild chain is in that script's header; it has not been run.
- **On request:** nothing.
- **Not shipped:** the QGIS project behind SI Fig. A1, which holds enumeration-area locations.

## Requirements

- R 4.2 (tested with R 4.2.3 on macOS, aarch64).
- Packages pinned in `renv.lock` (renv 1.0.7) to November 2022: did 2.1.2, DRDID 1.0.4, BMisc 1.4.5, modelsummary 1.1.0 (modelsummary 2.x breaks the table code). `Rscript -e 'renv::restore()'`; the archive pins build from source and need a compiler. A restore into an empty project library (renv cache off, system library hidden) installs every locked package except the recommended packages R itself ships (MASS, Matrix, boot, lattice, mgcv, nlme, nnet, survival), which were present at the locked versions; `run_all.R` then regenerates every output byte for byte (R 4.2.3, macOS aarch64). `Code/panel_build/01_prepare_ethiopia_panel.R` and `02_prepare_nigeria_panel.R` also need pacman, srvyr and WDI, which are not in `renv.lock`.

## Run

```
Rscript run_all.R
```

From the archive root; about 1.5 minutes. It runs each script in its own R process after `set.seed(20221125)` (the scripts set no seed for the did bootstrap): the Section 3.1 counts if the two downloaded LSMS cover files are in place, Fig. 1 if the downloaded Global Data Lab files are in place (otherwise it says which check to run and keeps the shipped output), the published run of steps 3 to 5, and the corrected run of steps 4 and 5. The scripts write their own file names to `Data/processed/run_published/` and `run_updated/`; `run_all.R` then copies each output to `Manuscript/` under the article's numbering (the table at its end maps one to the other). Logs go to `logs/`.

## Script to output

| Script | Output (under `Manuscript/`) | Article |
| --- | --- | --- |
| `Code/00_check_lsms_downloads.R` | none (checks the downloaded LSMS files) | download step |
| `Code/00_check_gdl_downloads.R` | none (checks the downloaded Global Data Lab files) | download step |
| `Code/01_count_surveyed_households.R` | `Tables/text_section31_surveyed_households.csv` | Section 3.1: 3,466 (Ethiopia 2011) and 3,356 (Nigeria 2010) rural households surveyed (needs two downloaded LSMS cover files) |
| `Code/02_draw_fig1_background.R` | `Figures/fig1_background_indicators.png` | Fig. 1 (needs the 13 downloaded Global Data Lab files) |
| `Code/03_estimate_nigeria.R`, `Code/04_estimate_ethiopia.R` | `Tables/table1_nigeria_summary_stats.tex`, `table1_ethiopia_summary_stats.tex` | Table 1 |
| same | `Tables/table2a_nigeria_household_treatment_covariates.tex`, `table2b_nigeria_community_treatment_covariates.tex`, `table2c_ethiopia_household_treatment_covariates.tex` | Table 2 (a) to (c) |
| none | | Table 3 (outcome overview; not code-generated) |
| same | `Tables/table4a_nigeria_household_treatment_baseline_outcomes.tex`, `table4b_...`, `table4c_ethiopia_household_treatment_baseline_outcomes_{as_published,updated}.tex` | Table 4 (a) to (c) |
| same | `Figures/fig2_att_{nigeria,ethiopia}.csv`, `fig3_att_nigeria.csv`, `fig3_att_ethiopia_{as_published,updated}.csv` | ATT estimates behind Figs. 2, 3 and A2 to A7 |
| `Code/05_plot_fig2_fig3.R` | `Figures/fig2_enterprise_effects.png` | Fig. 2 |
| same | `Figures/fig3_employment_effects_{as_published,updated}.png` | Fig. 3 |
| none | | SI Fig. A1 (community treatment map; no code) |
| `Code/03_estimate_nigeria.R` | `Figures/figA2_nigeria_enterprise_effects_household_treatment.png`, `figA3_nigeria_enterprise_effects_community_treatment.png` | SI Figs. A2, A3 |
| `Code/04_estimate_ethiopia.R` | `Figures/figA4_ethiopia_enterprise_effects_household_treatment.png` | SI Fig. A4 |
| `Code/03_estimate_nigeria.R` | `Figures/figA5_nigeria_employment_effects_household_treatment.png`, `figA6_nigeria_employment_effects_community_treatment.png` | SI Figs. A5, A6 |
| `Code/04_estimate_ethiopia.R` | `Figures/figA7_ethiopia_employment_effects_household_treatment_{as_published,updated}.png` | SI Fig. A7 |

Not run by `run_all.R`:

| Script | What it does |
| --- | --- |
| `Code/panel_build/01_prepare_ethiopia_panel.R`, `02_prepare_nigeria_panel.R` | build the article panels from the raw LSMS files (not run in this archive) |
| `Code/panel_build/03_correct_ethiopia_employment.R` | builds the corrected Ethiopia panel from the article panel and the Dataverse 3.0 individual panel (needs the Dataverse panels, not shipped) |
| `Code/panel_build/04_deidentify_panels.R` | writes the de-identified panels in `Data/raw/panels/` and `Data/processed/panels_updated/` from the Dataverse panels |
| `Code/checks/check_ethiopia_employment_join.R` | tests the structure of the Ethiopia employment-count error (`REPLICATION.md`, item 1) |
| `Code/checks/check_employment_vs_household_size.R` | how often employment counts exceed the number of adults (item 1) |
| `Code/checks/check_text_counts.R` | in-text counts and the footnote on households without adult men or women (item 6) |
| `Code/checks/check_bootstrap_seeds.R` | reruns steps 3 and 4 under 11 bootstrap seeds into `Data/processed/checks/seeds/` and compares them with the deposited ATT files in `Data/raw/published/att_deposited/` (items 2, 7 and 11; about 15 minutes) |
| `Code/checks/check_cluster_by_ea.R` | reruns step 3 with standard errors clustered by baseline enumeration area, under four seeds, into `Data/processed/checks/cluster_ea/`, and counts treated enumeration areas (item 8) |

## Layout

| Path | Contents |
| --- | --- |
| `run_all.R` | Entry point |
| `Code/00_...` to `05_...` | Download checks, Section 3.1 counts, Fig. 1, the two country analyses, Figs. 2 and 3: the deposited scripts with the edits listed in `REPLICATION.md` |
| `Code/panel_build/` | Builds the panels from the raw LSMS files, the corrected Ethiopia panel, and the de-identified copies |
| `Code/checks/` | Checks behind `REPLICATION.md` items 1, 2, 6, 7, 8 and 11 |
| `Data/raw/panels/` | De-identified article panels read by the analysis |
| `Data/raw/gdl_manifest.csv` | Global Data Lab files to download into `Data/raw/gdl/` for Fig. 1, and their sizes and md5s |
| `Data/raw/lsms_manifest.csv` | LSMS files to download into `Data/raw/lsms/`, and their sizes and md5s |
| `Data/processed/panels_updated/` | De-identified corrected Ethiopia panel |
| `Data/raw/published/att_deposited/` | ATT files of the article as deposited on Dataverse 2.0, compared by `Code/checks/check_bootstrap_seeds.R` |
| `Manuscript/Figures/`, `Manuscript/Tables/` | Outputs, named by the article's numbering |
| `renv.lock`, `renv/`, `.Rprofile` | Pinned R environment |

## Inputs

| File | Source | Version or DOI | Licence | Ships |
| --- | --- | --- | --- | --- |
| `Data/raw/panels/{ethiopia,nigeria}_hhpanel.rds` | De-identified from the Dataverse version 2.0 panels (`Code/panel_build/04_deidentify_panels.R`) | doi:10.7910/DVN/9ZLPFR v2.0 | CC0 1.0 deposit, derived from World Bank LSMS-ISA | yes |
| `Data/raw/published/att_deposited/{nig,eth}_{nfe,emp}outcomes.csv` | ATT estimates as deposited (the annex tables written by the deposited scripts) | doi:10.7910/DVN/9ZLPFR v2.0 | CC0 1.0 deposit | yes |
| `Data/processed/panels_updated/ethiopia_hhpanel.rds` | Version 2.0 Ethiopia panel with corrected employment counts (`Code/panel_build/03_correct_ethiopia_employment.R`), de-identified | this archive | as above | yes |
| Raw survey files, 48 `.dta` (`Data/raw/lsms_manifest.csv`), into `Data/raw/lsms/`: Ethiopia Rural Socioeconomic Survey 2011-12, Socioeconomic Survey 2013-14 and 2015-16; Nigeria General Household Survey-Panel 2010-11, 2012-13, 2015-16 | World Bank Microdata Library (LSMS-ISA), catalog 2053, 2247, 2783, 1002, 1952, 2734 | ETH_2011_ERSS_v03_M, ETH_2013_ESS_v04_M, ETH_2015_ESS_v03_M, NGA_2010_GHSP-W1_v03_M, NGA_2012_GHSP-W2_v02_M, NGA_2015_GHSP-W3_v02_M (see Data access) | World Bank Microdata Library terms of use: no redistribution; citation as below | no (download) |
| `Data/raw/gdl/*.csv` (13 indicators, `Data/raw/gdl_manifest.csv`), into `Data/raw/gdl/` | Global Data Lab, Area Database, version 4.0, https://globaldatalab.org/areadata/archive/, retrieved 19 April 2022 | version 4.0 (15 Feb 2021); md5s in `Data/raw/gdl_manifest.csv` | Global Data Lab terms of use (https://globaldatalab.org): non-commercial use, no passing on to other parties, cite Global Data Lab with the data version | no (download) |
| Panels as deposited (with coordinates), versions 2.0 and 3.0 | Harvard Dataverse | doi:10.7910/DVN/9ZLPFR | CC0 1.0 | no (needed only by `Code/panel_build/`; withdrawn from Dataverse in December 2026) |

The panels are derived from the six LSMS-ISA surveys below. The World Bank Microdata Library asks users to cite each survey by its primary investigator, title, reference number, source and date of download; the Central Statistical Agency of Ethiopia's data user agreement also asks that copies of papers using the Ethiopia data go to the CSA and the World Bank LSMS team.

- Central Statistical Agency of Ethiopia and World Bank LSMS Team. Ethiopia Rural Socioeconomic Survey (ERSS) 2011-2012, Ref. ETH_2011_ERSS_v03_M. World Bank Microdata Library, https://microdata.worldbank.org/index.php/catalog/2053.
- Central Statistical Agency of Ethiopia and World Bank LSMS-ISA. Ethiopia Socioeconomic Survey (ESS) 2013-2014, Ref. ETH_2013_ESS_v04_M. World Bank Microdata Library, https://microdata.worldbank.org/index.php/catalog/2247.
- Central Statistical Agency of Ethiopia. Ethiopia Socioeconomic Survey (ESS) 2015-2016, Ref. ETH_2015_ESS_v03_M. World Bank Microdata Library, https://microdata.worldbank.org/index.php/catalog/2783.
- National Bureau of Statistics, Nigeria. Nigeria General Household Survey, Panel (GHS-Panel) 2010-2011, Wave 1, Ref. NGA_2010_GHSP-W1_v03_M. World Bank Microdata Library, https://microdata.worldbank.org/index.php/catalog/1002.
- National Bureau of Statistics, Nigeria. Nigeria General Household Survey, Panel (GHS-Panel) 2012-2013, Wave 2, Ref. NGA_2012_GHSP-W2_v02_M. World Bank Microdata Library, https://microdata.worldbank.org/index.php/catalog/1952.
- National Bureau of Statistics, Nigeria. Nigeria General Household Survey, Panel (GHS-Panel) 2015-2016, Wave 3, Ref. NGA_2015_GHSP-W3_v02_M. World Bank Microdata Library, https://microdata.worldbank.org/index.php/catalog/2734.

## Licence

Code: MIT (`LICENSE`). Data: the deposit's CC0 1.0 dedication; the panels are derived from World Bank LSMS-ISA surveys (cite them as in Inputs). The Global Data Lab files do not ship; they are under the Global Data Lab terms of use.
