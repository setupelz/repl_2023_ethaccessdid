# Step 1 of run_all.R (only when the two downloaded LSMS cover files are present): counts the
# rural households surveyed in the first wave of each panel, quoted in Section 3.1 ("of the
# original 3,466 rural households surveyed in 2011" in Ethiopia, "of the original 3,356 rural
# households surveyed in 2010" in Nigeria), with the same rural coding as
# Code/panel_build/01_prepare_ethiopia_panel.R (lines 24-38) and 02_prepare_nigeria_panel.R (lines 24-35).
# Reads:  Data/raw/lsms/ (two wave-1 cover files; download step, Code/00_check_lsms_downloads.R).
# Writes: Manuscript/Tables/text_section31_surveyed_households.csv.

library(dplyr); library(here)

eth <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Ethiopia", "eth2011", "sect_cover_hh_w1.dta"),
  generate.factors = F, convert.factors = F)
nga <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2010", "Post harvest Wave 1", "Household",
             "secta_harvestw1.dta"), generate.factors = F, convert.factors = F)

counts <- tibble(
  country = c("Ethiopia", "Nigeria"),
  wave = c("ERSS 2011-2012 (wave 1)", "GHS-Panel 2010-2011 (wave 1)"),
  households_surveyed = c(n_distinct(eth$household_id), n_distinct(nga$hhid)),
  rural_households_surveyed = c(n_distinct(eth$household_id[eth$rural == 1]),
                                n_distinct(nga$hhid[nga$sector == 2])),
  published = c(3466L, 3356L))

print(counts)
dir.create(here::here("Manuscript", "Tables"), recursive = TRUE, showWarnings = FALSE)
write.csv(counts, here::here("Manuscript", "Tables", "text_section31_surveyed_households.csv"), row.names = FALSE)
stopifnot(counts$rural_households_surveyed == counts$published)
