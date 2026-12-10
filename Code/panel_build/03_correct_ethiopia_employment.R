# Panel build step 3: the corrected Ethiopia household panel (REPLICATION.md, item 1).
# Builds the corrected Ethiopia household panel for the published (v2) specification.
#
# Error: in the deposited v2 eth_prepare.R (lines 368-505), each wave's section 4
# (employment) roster is joined to the individual roster with left_join(indiv_YYYY)
# and no `by`. The only shared column is hhid, so every employment record is
# duplicated once per household member. Household employment counts (hh_emp*) are
# inflated: in the v2 panel they exceed the household's number of adults in 39%
# (2011), 31% (2013) and 29% (2015) of households.
#
# Correction: replace the nine hh_emp* outcomes with counts of employed adults (age
# over 15) per household and wave from the v3 individual panel
# (Dataverse 3.0, _local/panels_identified/update/ethiopia_indivpanel.rds), which keys the join on the individual.
# Everything else in the v2 panel is left as deposited. The v3 individual coding also
# differs from v2 in two small ways (ties in hours go to farm; a missing employment
# answer is coded 0), so the corrected counts follow the 2023 coding.
# Households with no record in the v3 individual panel get NA employment outcomes.
#
# Reads:  _local/panels_identified/article/ethiopia_hhpanel.rds (Dataverse 2.0) and
#         _local/panels_identified/update/ethiopia_{hh,indiv}panel.rds (Dataverse 3.0); none is shipped.
# Output: _local/panels_identified/article_updated/ethiopia_hhpanel.rds, de-identified by
#         Code/panel_build/04_deidentify_panels.R into Data/processed/panels_updated/ (shipped).
# Run from the archive root: Rscript Code/panel_build/03_correct_ethiopia_employment.R
# (project library: renv, activated by .Rprofile)
suppressMessages({library(dplyr)})

v2 <- readRDS("_local/panels_identified/article/ethiopia_hhpanel.rds")
key <- readRDS("_local/panels_identified/update/ethiopia_hhpanel.rds") %>% distinct(hhid, admin1, admin2, admin3)
ind <- readRDS("_local/panels_identified/update/ethiopia_indivpanel.rds") %>%
  filter(age > 15) %>% select(-admin1, -admin2, -admin3) %>%
  left_join(key, by = "hhid") %>%
  mutate(hhid = paste0(admin1, admin2, admin3, hhid))

hh <- ind %>%
  mutate(f = sexfem == 1, m = sexfem == 0) %>%
  group_by(hhid, year) %>%
  summarise(
    hh_emp = sum(emp, na.rm = TRUE),
    hh_emp_men = sum(emp * m, na.rm = TRUE),
    hh_emp_wmn = sum(emp * f, na.rm = TRUE),
    hh_emp_nonfarm = sum(emp_nonfarm, na.rm = TRUE),
    hh_emp_nonfarm_men = sum(emp_nonfarm * m, na.rm = TRUE),
    hh_emp_nonfarm_wmn = sum(emp_nonfarm * f, na.rm = TRUE),
    hh_emp_farm = sum(emp_farm, na.rm = TRUE),
    hh_emp_farm_men = sum(emp_farm * m, na.rm = TRUE),
    hh_emp_farm_wmn = sum(emp_farm * f, na.rm = TRUE),
    .groups = "drop")

empvars <- setdiff(names(hh), c("hhid", "year"))
corr <- v2 %>% select(-all_of(empvars)) %>% left_join(hh, by = c("hhid", "year")) %>%
  select(all_of(names(v2)))
stopifnot(nrow(corr) == nrow(v2), identical(corr$hhid, v2$hhid))
cat("rows with corrected employment:", sum(!is.na(corr$hh_emp)), "of", nrow(corr), "\n")
cat("share hh_emp > hh_size, as published:", round(mean(v2$hh_emp > v2$hh_size, na.rm = TRUE), 3),
    " corrected:", round(mean(corr$hh_emp > corr$hh_size, na.rm = TRUE), 3), "\n")

dir.create("_local/panels_identified/article_updated/", recursive = TRUE, showWarnings = FALSE)
saveRDS(corr, "_local/panels_identified/article_updated/ethiopia_hhpanel.rds")
