# Entry point. Regenerates every code-based table and figure of the article, and the outputs
# that the Ethiopia employment correction changes (REPLICATION.md, item 1), from the
# de-identified panels in Data/raw/panels/ and Data/processed/panels_updated/.
# Usage, from the archive root: Rscript run_all.R   (about 1.5 minutes)
#
#   Step 1  Code/01_count_surveyed_households.R   Section 3.1 counts (only when the two downloaded
#                                                 LSMS cover files are in Data/raw/lsms/)
#   Step 2  Code/02_draw_fig1_background.R        Fig. 1 (only when the downloaded Global Data
#                                                 Lab files are in Data/raw/gdl/)
#   Step 3  Code/03_estimate_nigeria.R            Tables 1, 2(a, b), 4(a, b); SI Figs. A2, A3, A5, A6
#   Step 4  Code/04_estimate_ethiopia.R           Tables 1, 2(c), 4(c); SI Figs. A4, A7
#   Step 5  Code/05_plot_fig2_fig3.R              Figs. 2 and 3
#
# Steps 3 to 5 run twice: on the article panels (the published run) and with the corrected
# Ethiopia panel (the updated run; Nigeria is unchanged, so its step-3 output is reused).
# Each run writes the scripts' own file names to Data/processed/run_published/ or
# run_updated/; the copy step at the end puts them in Manuscript/ under the article's numbering.
# Where the correction changes an output, both versions are kept, as <name>_as_published and
# <name>_updated.
#
# Each script runs in its own R process after set.seed(20221125): the scripts set no seed for
# the did bootstrap, so this makes the confidence intervals reproducible.
seed <- 20221125L
rscript <- file.path(R.home("bin"), "Rscript")
root <- normalizePath(".")
pub <- file.path(root, "Data", "processed", "run_published")
cor <- file.path(root, "Data", "processed", "run_updated")
panels <- file.path(root, "Data", "raw", "panels")
panels_cor <- file.path(root, "Data", "processed", "panels_updated")

need <- c(file.path(panels, c("ethiopia_hhpanel.rds", "nigeria_hhpanel.rds")),
          file.path(panels_cor, "ethiopia_hhpanel.rds"))
if (!all(file.exists(need))) stop("Missing panel(s): ", paste(need[!file.exists(need)], collapse = ", "))
for (d in c("logs", "Manuscript/Figures", "Manuscript/Tables"))
  dir.create(d, recursive = TRUE, showWarnings = FALSE)

run_script <- function(script, panel_dir = panels, out_dir = pub, log_tag = "") {
  log <- file.path("logs", paste0(sub("[.]R$", "", basename(script)), log_tag, ".log"))
  cat("Running", script, if (nzchar(log_tag)) "(updated run)", "\n")
  code <- sprintf("set.seed(%d); source(%s, echo = FALSE)", seed, deparse(script))
  Sys.setenv(PANEL_DIR = panel_dir, OUT_DIR = out_dir)
  status <- system2(rscript, c("-e", shQuote(code)), stdout = log, stderr = log)
  if (status != 0) stop(script, " failed; see ", log)
}

# Step 1: Section 3.1 counts, from two downloaded LSMS cover files.
counts_ok <- system2(rscript, c("Code/00_check_lsms_downloads.R", "counts"),
                     stdout = FALSE, stderr = FALSE) == 0
if (counts_ok) {
  run_script("Code/01_count_surveyed_households.R")
} else {
  cat("Skipped the Section 3.1 household counts: raw LSMS cover files missing;",
      "run Rscript Code/00_check_lsms_downloads.R counts.\n")
}

# Step 2: Fig. 1, from the downloaded Global Data Lab files.
fig1_ok <- system2(rscript, "Code/00_check_gdl_downloads.R", stdout = FALSE, stderr = FALSE) == 0
if (fig1_ok) {
  gdl <- read.csv(file.path("Data", "raw", "gdl_manifest.csv"), colClasses = "character")
  if (any(unname(tools::md5sum(file.path("Data", "raw", "gdl", gdl$file))) != gdl$md5))
    warning("Data/raw/gdl/ differs from the 19 April 2022 export (Data/raw/gdl_manifest.csv).")
  run_script("Code/02_draw_fig1_background.R")
} else {
  cat("Skipped Fig. 1: Global Data Lab files in Data/raw/gdl/ missing or misnamed;",
      "run Rscript Code/00_check_gdl_downloads.R.\n")
}

# Steps 3 to 5, published run.
for (s in c("Code/03_estimate_nigeria.R", "Code/04_estimate_ethiopia.R", "Code/05_plot_fig2_fig3.R"))
  run_script(s)

# Steps 4 and 5, updated run (Nigeria ATT files copied from the published run).
dir.create(file.path(cor, "Tables", "Annex"), recursive = TRUE, showWarnings = FALSE)
invisible(file.copy(file.path(pub, "Tables", "Annex", c("nig_nfeoutcomes.csv", "nig_empoutcomes.csv")),
          file.path(cor, "Tables", "Annex"), overwrite = TRUE))
for (s in c("Code/04_estimate_ethiopia.R", "Code/05_plot_fig2_fig3.R"))
  run_script(s, panel_dir = panels_cor, out_dir = cor, log_tag = "_updated")

# Copy to Manuscript/ under the article's numbering. updated = TRUE: the correction changes
# this output, so the published-run file is kept as _as_published and the updated-run file as
# _updated.
outputs <- read.csv(text = "
from,to,updated
Figures/background.png,Figures/fig1_background_indicators.png,FALSE
Figures/nfedid.png,Figures/fig2_enterprise_effects.png,FALSE
Tables/Annex/nig_nfeoutcomes.csv,Figures/fig2_att_nigeria.csv,FALSE
Tables/Annex/eth_nfeoutcomes.csv,Figures/fig2_att_ethiopia.csv,FALSE
Figures/empdid.png,Figures/fig3_employment_effects.png,TRUE
Tables/Annex/nig_empoutcomes.csv,Figures/fig3_att_nigeria.csv,FALSE
Tables/Annex/eth_empoutcomes.csv,Figures/fig3_att_ethiopia.csv,TRUE
Figures/Annex/nig_nfedid_hh_detail.png,Figures/figA2_nigeria_enterprise_effects_household_treatment.png,FALSE
Figures/Annex/nig_nfedid_comm_detail.png,Figures/figA3_nigeria_enterprise_effects_community_treatment.png,FALSE
Figures/Annex/eth_nfedid_hh_detail.png,Figures/figA4_ethiopia_enterprise_effects_household_treatment.png,FALSE
Figures/Annex/nig_empdid_hh_detail.png,Figures/figA5_nigeria_employment_effects_household_treatment.png,FALSE
Figures/Annex/nig_empdid_comm_detail.png,Figures/figA6_nigeria_employment_effects_community_treatment.png,FALSE
Figures/Annex/eth_empdid_hh_detail.png,Figures/figA7_ethiopia_employment_effects_household_treatment.png,TRUE
Tables/nig_summarystats.tex,Tables/table1_nigeria_summary_stats.tex,FALSE
Tables/eth_summarystats.tex,Tables/table1_ethiopia_summary_stats.tex,FALSE
Tables/nig_hh_covbal.tex,Tables/table2a_nigeria_household_treatment_covariates.tex,FALSE
Tables/nig_comm_covbal.tex,Tables/table2b_nigeria_community_treatment_covariates.tex,FALSE
Tables/eth_hh_covbal.tex,Tables/table2c_ethiopia_household_treatment_covariates.tex,FALSE
Tables/nig_hh_outbase.tex,Tables/table4a_nigeria_household_treatment_baseline_outcomes.tex,FALSE
Tables/nig_comm_outbase.tex,Tables/table4b_nigeria_community_treatment_baseline_outcomes.tex,FALSE
Tables/eth_hh_outbase.tex,Tables/table4c_ethiopia_household_treatment_baseline_outcomes.tex,TRUE
")
if (!fig1_ok) outputs <- outputs[outputs$from != "Figures/background.png", ]
for (i in seq_len(nrow(outputs))) {
  o <- outputs[i, ]
  if (o$updated) {
    stem <- tools::file_path_sans_ext(o$to); ext <- tools::file_ext(o$to)
    ok <- file.copy(file.path(pub, o$from), file.path("Manuscript", sprintf("%s_as_published.%s", stem, ext)), overwrite = TRUE) &&
          file.copy(file.path(cor, o$from), file.path("Manuscript", sprintf("%s_updated.%s", stem, ext)), overwrite = TRUE)
  } else {
    ok <- file.copy(file.path(pub, o$from), file.path("Manuscript", o$to), overwrite = TRUE)
  }
  if (!ok) stop("Could not copy ", o$from)
}
cat("Done.\n")
