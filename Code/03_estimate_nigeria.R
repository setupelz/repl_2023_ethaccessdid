# Step 3 of run_all.R: Nigeria difference-in-differences, household and community treatment.
# Reads:  <PANEL_DIR>/nigeria_hhpanel.rds (de-identified Dataverse 2.0 panel, Data/raw/panels/).
# Writes: <OUT_DIR>/Tables/nig_summarystats.tex, nig_{hh,comm}_covbal.tex, nig_{hh,comm}_outbase.tex,
#         Tables/Annex/nig_{nfe,emp}outcomes.csv, Figures/Annex/nig_{nfe,emp}did_{hh,comm}_detail.png.
# Article: Table 1, Table 2(a, b), Table 4(a, b), Figs. 2 and 3 (Nigeria rows), SI Figs. A2, A3, A5, A6.
#
# LOAD NECESSARY PACKAGES ------------------------------------------------------

# pacman::p_load replaced by library(), so that a missing package
# stops the run instead of installing the latest CRAN version mid-run. Versions
# are pinned in renv.lock.

# tidyverse
library(dplyr); library(tidyr); library(stringr); library(forcats); library(purrr)
library(ggplot2); library(patchwork); library(broom); library(readr); library(tidylog)

# analysis
library(naniar); library(did); library(modelsummary); library(estimatr)

# misc
library(here); library(kableExtra)

# Archive edit: input and output folders. run_all.R sets PANEL_DIR and OUT_DIR for each run;
# the defaults are the published run. Outputs keep their deposited names here and run_all.R
# copies them to Manuscript/ under the article's numbering.
panel_dir <- Sys.getenv("PANEL_DIR", here::here("Data", "raw", "panels"))
out_dir <- Sys.getenv("OUT_DIR", here::here("Data", "processed", "run_published"))
for (d in file.path(out_dir, c("Tables/Annex", "Figures/Annex"))) dir.create(d, recursive = TRUE, showWarnings = FALSE)

# NIGERIA - HOUSEHOLD TREATMENT ------------------------------------------------

# Load data
nig_hh_panel <- readRDS(file.path(panel_dir, "nigeria_hhpanel.rds"))

# Define consistent outcomes variables and labels

hh_nfeoutcomes <- c("nfe_tot", "nfe_retail", "nfe_manuf",
                    "nfe_wmntot", "nfe_wmnretail", "nfe_wmnmanuf")

hh_nfeoutcomes_labels <- c("NFE All", "NFE Retail", "NFE Manuf.",
                           "NFE All (Wmn)", "NFE Retail (Wmn)", "NFE Manuf. (Wmn)")

hh_empoutcomes <- c("hh_emp", "hh_emp_men", "hh_emp_wmn", 
                    "hh_emp_nonfarm", "hh_emp_nonfarm_men", "hh_emp_nonfarm_wmn",
                    "hh_emp_farm", "hh_emp_farm_men", "hh_emp_farm_wmn")

hh_empoutcomes_labels <- c("Emp. All", "Emp. All (Men)", "Emp. All (Wmn)", 
                    "Emp. Non-farm", "Emp. Non-farm (Men)", "Emp. Non-farm (Wmn)",
                    "Emp. Farm", "Emp. Farm (Men)", "Emp. Farm (Wmn)")

# Define balancing covariates and labels

vill_covar <- c("dist_road", "dist_mkt", "dist_admctr", "pct_agr")

vill_covar_labels <- c("Distance to road", "Distance to market", 
                       "Distance to admin. centre", "Percent agricultural")

hh_covar <- c("hh_size", "hh_avgage", "hh_avgmale", "hh_headmarr", "hh_educ", 
              "hh_assetindex")

hh_covar_labels <- c("Household size", "Adult age", "Adult males", "Head married", 
                     "Education years", "Asset index")

# Prepare analysis dataset -----------------------------------------------------

# Create wealth index based on asset ownership in base year
wealthvars <- nig_hh_panel %>% 
  filter(year == 2010) %>% 
  group_by(hhid) %>% 
  transmute(across(c("asset_Sofa", "asset_Chairs", "asset_Tables", "asset_Mattress", 
                     "asset_Bed", "asset_Mat", "asset_Car", "asset_Motorbike", "asset_Bicycle"), ~ ifelse(. > 0,1,0)))

wealthpca <- psych::principal(wealthvars[2:10], 
                              rotate="varimax", 
                              nfactors=1, covar=T, 
                              scores=TRUE)

index = wealthpca$scores[,1]

wealthvars$hh_assetindex <- as.numeric(cut(index, breaks=5, labels = c(1:5), 
                                           include.lowest = T))

nig_hh_panel <- left_join(nig_hh_panel, wealthvars %>% select(hhid, hh_assetindex))

rm(wealthvars, wealthpca, index)

# Define treatment as those without grid in wave 1 but grid in waves 2 and 3

a <- nig_hh_panel %>% 
  filter(year == 2010, el_grid == 0) %>% 
  pull(hhid)

b <- nig_hh_panel %>% 
  filter(year == 2012, el_grid == 1) %>% 
  pull(hhid)

c <- nig_hh_panel %>% 
  filter(year == 2015, el_grid == 1) %>% 
  pull(hhid)

treated2012 <- intersect(intersect(a,b),c)
treated2015 <- setdiff(intersect(a,c),intersect(a,b))
rm(a,b,c)

a <- nig_hh_panel %>% 
  filter(year == 2010, el_grid == 0) %>% 
  pull(hhid)

b <- nig_hh_panel %>% 
  filter(year == 2012, el_grid == 0) %>% 
  pull(hhid)

c <- nig_hh_panel %>% 
  filter(year == 2015, el_grid == 0) %>% 
  pull(hhid)

nontreated <- intersect(intersect(a,b),c)
rm(a,b,c)

a <- nig_hh_panel %>% 
  filter(year == 2010, el_grid == 1) %>% 
  pull(hhid)

b <- nig_hh_panel %>% 
  filter(year == 2012, el_grid == 1) %>% 
  pull(hhid)

c <- nig_hh_panel %>% 
  filter(year == 2015, el_grid == 1) %>% 
  pull(hhid)

alwaystreated <- intersect(intersect(a,b),c)
rm(a,b,c)

nig_hh_panel <- nig_hh_panel %>% 
  mutate(treatmentgroup = case_when(
    hhid %in% nontreated ~ 0,
    hhid %in% alwaystreated ~ 2010,
    hhid %in% treated2012 ~ 2012,
    hhid %in% treated2015 ~ 2015
  ))

rm(treated2012, treated2015, nontreated, alwaystreated)

# Create analysis dataset ------------------------------------------------------

nig_hh_did_df <- nig_hh_panel %>% 
  # Remove mixed treatment households, removes 2,798 rows (21%)
  filter(!is.na(treatmentgroup)) %>% 
  # Select rural panel subset, removes 2,814 rows (27%)
  group_by(hhid) %>% 
  filter(rural == 1, n() == 3) %>% 
  ungroup() %>% 
  # Convert long hhid and eaid character strings to unique integer
  mutate(hhid = as.numeric(as.factor(hhid)),
         eaid = as.numeric(as.factor(ea))) %>% 
  select(year, eaid, hhid, treatmentgroup, el_grid,
         all_of(c(hh_nfeoutcomes, hh_empoutcomes, vill_covar, hh_covar)))

# Summary table of covariates in baseline year ---------------------------------

nig_hh_did_df %>% 
  filter(year == min(year)) %>% 
  select(treatmentgroup, vill_covar, hh_covar) %>% 
  rename_at(vars(vill_covar), ~vill_covar_labels) %>% 
  rename_at(vars(hh_covar), ~hh_covar_labels) %>% 
  filter(!treatmentgroup %in% c(2010,99)) %>% 
  mutate(treatmentgroup = factor(treatmentgroup, 
                                 levels = c(0, 2015, 2012),
                                 labels = c("Never Treated", 
                                            "Treated by 2015", "Treated by 2012"))
  ) %>%
  as.data.frame() %>% 
  modelsummary::datasummary(All(.) ~ treatmentgroup * (Mean + SD), data = .,
                                    output = "latex") %>% 
  write(., file.path(out_dir, "Tables", "nig_hh_covbal.tex"))

# Summary table of outcome variables simple trends -----------------------------

nig_hh_did_df %>% 
  select(year, treatmentgroup, hh_nfeoutcomes, hh_empoutcomes) %>% 
  filter(!treatmentgroup %in% c(2010,99)) %>% 
  mutate(treatmentgroup = factor(treatmentgroup, 
                                 levels = c(0, 2015, 2012),
                                 labels = c("Never Treated", 
                                            "Treated by 2015", "Treated by 2012")),
         year = factor(year)
  ) %>%
  filter(!is.na(treatmentgroup)) %>% 
  rename_at(vars(hh_nfeoutcomes), ~hh_nfeoutcomes_labels) %>% 
  rename_at(vars(hh_empoutcomes), ~hh_empoutcomes_labels) %>% 
  select(`NFE All`, `NFE Retail`, `NFE Manuf.`, 
         `Emp. All`, `Emp. Non-farm`, `Emp. Farm`,
         Year = year, Group = treatmentgroup) %>% 
  as.data.frame() %>% 
  modelsummary::datasummary(All(.) ~  Group * Mean * Year, data = .,
                            output = "latex") %>% 
  write(., file.path(out_dir, "Tables", "nig_hh_outbase.tex"))

# Propensity weighted staggered DiD regression analysis ------------------------

# Function for staggered DiD, aggregated to group-level

staggdid_hh_group <- function(varvec) {
  
  resultstbl_group <- tibble(type = NA_character_,
                       term   = NA_character_,
                       group  = NA_character_,
                       estimate  = NA_real_,
                       std.error  = NA_real_,
                       conf.low  = NA_real_,
                       conf.high  = NA_real_,
                       point.conf.low  = NA_real_,
                       point.conf.high  = NA_real_,
                       covs = NA_character_, 
                       model = NA_character_, 
                       .rows = 0
  )
  
  for (i in varvec) {
    
    print(paste0("Running model: ", {{i}}, " with no covariates"))

    model1 <- att_gt(yname =  {{i}},
                     tname = "year",
                     idname = "hhid",
                     gname = "treatmentgroup",
                     data = nig_hh_did_df,
                     bstrap = TRUE, cband = TRUE)

    print(paste0("Running model: ", {{i}}, " with village covariates"))
    
    model2 <- att_gt(yname = {{i}},
                     tname = "year",
                     idname = "hhid",
                     gname = "treatmentgroup",
                     xformla = as.formula(paste0("~",paste(vill_covar, collapse = " + "))),
                     data = nig_hh_did_df,
                     bstrap = TRUE, cband = TRUE)

    print(paste0("Running model: ", {{i}}, " with village and household covariates"))

    model3 <- att_gt(yname = {{i}},
                     tname = "year",
                     idname = "hhid",
                     gname = "treatmentgroup",
                     xformla = as.formula(paste0("~",paste(c(vill_covar, hh_covar), collapse = " + "))),
                     data = nig_hh_did_df,
                     bstrap = TRUE, cband = TRUE)
    
    print(paste0("Estimating aggregated results for model: ", {{i}}))
  
    resultstbl_group <-
      list(resultstbl_group,
           aggte(model1, type = "group") %>% did::tidy() %>% mutate(covs = "Stagg.DiD - no covs.", model = {{i}}),
           aggte(model2, type = "group") %>% did::tidy() %>% mutate(covs = "DRDiD - vill covs.", model = {{i}}),
           aggte(model3, type = "group") %>% did::tidy() %>% mutate(covs = "DRDiD - vill & hh covs.", model = {{i}})) %>% 
      dplyr::bind_rows()
    
    print(paste0("Done with model: ", {{i}}))

  }
  
  return(resultstbl_group)
  
}

# Run model for nfe outcomes

hh_nfeoutcomes_group_tbl <- staggdid_hh_group(all_of(hh_nfeoutcomes))

# Run model for employment outcomes

hh_empoutcomes_group_tbl <- staggdid_hh_group(all_of(hh_empoutcomes))

# Prepare appendix estimation plots --------------------------------------------

# Plot results for nfe outcomes
hh_nfeoutcomesgroup_plot <- hh_nfeoutcomes_group_tbl %>%
  select(model, group, estimate, conf.low, conf.high, covs) %>% 
  mutate(model = factor(model, levels = hh_nfeoutcomes, labels = hh_nfeoutcomes_labels)) %>%
  ggplot(aes(x = group, y = estimate, ymin = conf.low, ymax = conf.high, colour = covs, shape = covs)) +
  geom_point(position = position_dodge(width = 0.2)) +
  geom_errorbar(position = position_dodge(width = 0.2), width = 0.2) +
  geom_hline(yintercept = 0, linetype = 2, alpha = 0.5) +
  coord_cartesian(ylim = c(-0.4,0.4)) +
  theme_bw() +
  facet_wrap(~model, ncol = 3) +
  labs(x = "Treatment Group",
       y = "ATT (number of NFEs)",
       colour = "Specification",
       shape = "Specification")

wrap_plots(hh_nfeoutcomesgroup_plot) + 
  plot_layout(guides = "collect") +
  plot_annotation(subtitle = "Estimated change in number of NFEs per household, by treatment cohort & averaged.") & 
  theme(legend.position = "bottom")

ggsave(file.path(out_dir, "Figures", "Annex", "nig_nfedid_hh_detail.png"),
       width = 10, height = 6)

# Plot results for employment outcomes
hh_empoutcomesgroup_plot <- hh_empoutcomes_group_tbl %>% 
  select(model, group, estimate, conf.low, conf.high, covs) %>% 

  mutate(model = factor(model, levels = hh_empoutcomes, labels = hh_empoutcomes_labels)) %>%
  ggplot(aes(x = group, y = estimate, ymin = conf.low, ymax = conf.high, colour = covs, shape = covs)) +
  geom_point(position = position_dodge(width = 0.2)) +
  geom_errorbar(position = position_dodge(width = 0.2), width = 0.2) +
  geom_hline(yintercept = 0, linetype = 2, alpha = 0.5) +
  coord_cartesian(ylim = c(-0.4,0.4))+
  theme_bw() +
  facet_wrap(~model, ncol = 3) +
  labs(x = "Treatment Group",
       y = "ATT (change in number employed in household)",
       colour = "Specification",
       shape = "Specification")

wrap_plots(hh_empoutcomesgroup_plot) + 
  plot_layout(guides = "collect") +
  plot_annotation(subtitle = "Estimated change in number of household adults employed, by treatment cohort and averaged.") & 
  theme(legend.position = "bottom")

ggsave(file.path(out_dir, "Figures", "Annex", "nig_empdid_hh_detail.png"),
       width = 10, height = 6)

# NIGERIA - COMMUNITY TREATMENT (SURVEY) ---------------------------------------

# LOAD DATA (the de-identified panel in PANEL_DIR) 
nig_comm_panel <- readRDS(file.path(panel_dir, "nigeria_hhpanel.rds"))

# Define outcomes variables

hh_nfeoutcomes <- c("nfe_tot", "nfe_retail", "nfe_manuf",
                    "nfe_wmntot", "nfe_wmnretail", "nfe_wmnmanuf")

hh_nfeoutcomes_labels <- c("NFE All", "NFE Retail", "NFE Manuf.",
                           "NFE All (Wmn)", "NFE Retail (Wmn)", "NFE Manuf. (Wmn)")

hh_empoutcomes <- c("hh_emp", "hh_emp_men", "hh_emp_wmn", 
                    "hh_emp_nonfarm", "hh_emp_nonfarm_men", "hh_emp_nonfarm_wmn",
                    "hh_emp_farm", "hh_emp_farm_men", "hh_emp_farm_wmn")

hh_empoutcomes_labels <- c("Emp. All", "Emp. All (Men)", "Emp. All (Wmn)", 
                           "Emp. Non-farm", "Emp. Non-farm (Men)", "Emp. Non-farm (Wmn)",
                           "Emp. Farm", "Emp. Farm (Men)", "Emp. Farm (Wmn)")

# Define balancing covariates

vill_covar <- c("dist_road", "dist_mkt", "dist_admctr", "pct_agr")

vill_covar_labels <- c("Distance to road", "Distance to market", 
                       "Distance to admin. centre", "Percent agricultural")

hh_covar <- c("hh_size", "hh_avgage", "hh_avgmale", "hh_headmarr", "hh_educ", 
              "hh_assetindex")

hh_covar_labels <- c("Household size", "Adult age", "Adult males", "Head married", 
                     "Education years", "Asset index")

# Prepare analysis dataset -----------------------------------------------------

# Create wealth index based on asset ownership in base year

# Create wealth index based on asset ownership in base year
wealthvars <- nig_comm_panel %>% 
  filter(year == 2010) %>% 
  group_by(hhid) %>% 
  transmute(across(c("asset_Sofa", "asset_Chairs", "asset_Tables", "asset_Mattress", 
                     "asset_Bed", "asset_Mat", "asset_Car", "asset_Motorbike", "asset_Bicycle"), ~ ifelse(. > 0,1,0)))

wealthpca <- psych::principal(wealthvars[2:10], 
                              rotate="varimax", 
                              nfactors=1, covar=T, 
                              scores=TRUE)

index = wealthpca$scores[,1]

wealthvars$hh_assetindex <- as.numeric(cut(index,breaks=5, labels = c(1:5)))

nig_comm_panel <- left_join(nig_comm_panel, wealthvars %>% select(hhid, hh_assetindex))

rm(wealthvars, wealthpca, index)

# Define treatment as those without grid in wave 1, and grid in waves 2 and 3

a <- nig_comm_panel %>% 
  filter(year == 2010, com_grid == 0) %>% 
  pull(hhid)

b <- nig_comm_panel %>% 
  filter(year == 2012, com_grid == 1) %>% 
  pull(hhid)

c <- nig_comm_panel %>% 
  filter(year == 2015, com_grid == 1) %>% 
  pull(hhid)

treated2012 <- intersect(intersect(a,b),c)
treated2015 <- setdiff(intersect(a,c),intersect(a,b))
rm(a,b,c)

a <- nig_comm_panel %>% 
  filter(year == 2010, com_grid == 0) %>% 
  pull(hhid)

b <- nig_comm_panel %>% 
  filter(year == 2012, com_grid == 0) %>% 
  pull(hhid)

c <- nig_comm_panel %>% 
  filter(year == 2015, com_grid == 0) %>% 
  pull(hhid)

nontreated <- intersect(intersect(a,b),c)
rm(a,b,c)

a <- nig_comm_panel %>% 
  filter(year == 2010, com_grid == 1) %>% 
  pull(hhid)

b <- nig_comm_panel %>% 
  filter(year == 2012, com_grid == 1) %>% 
  pull(hhid)

c <- nig_comm_panel %>% 
  filter(year == 2015, com_grid == 1) %>% 
  pull(hhid)

alwaystreated <- intersect(intersect(a,b),c)
rm(a,b,c)

nig_comm_panel <- nig_comm_panel %>% 
  mutate(treatmentgroup = case_when(
    hhid %in% nontreated ~ 0,
    hhid %in% alwaystreated ~ 2010,
    hhid %in% treated2012 ~ 2012,
    hhid %in% treated2015 ~ 2015
  ))

rm(treated2012, treated2015, nontreated, alwaystreated)

# Create analysis dataset ------------------------------------------------------

nig_comm_did_df <- nig_comm_panel %>% 
  # Remove mixed treatment households, removes 2,057 rows (16%)
  filter(!is.na(treatmentgroup)) %>% 
  # Select rural panel subset, removes 3,102 rows (28%)
  group_by(hhid) %>% 
  filter(rural == 1, n() == 3) %>%
  ungroup() %>% 
  # Convert long hhid and eaid character strings to unique integer
  mutate(hhid = as.numeric(as.factor(hhid)),
         eaid = as.numeric(as.factor(ea))) %>% 
  select(year, eaid, hhid, treatmentgroup, com_grid,
         all_of(c(hh_nfeoutcomes, hh_empoutcomes, vill_covar, hh_covar)))

# Summary table of covariates in baseline year ---------------------------------

nig_comm_did_df %>% 
  filter(year == min(year)) %>% 
  select(treatmentgroup, vill_covar, hh_covar) %>% 
  rename_at(vars(vill_covar), ~vill_covar_labels) %>% 
  rename_at(vars(hh_covar), ~hh_covar_labels) %>% 
  filter(!treatmentgroup %in% c(2010,99)) %>% 
  mutate(treatmentgroup = factor(treatmentgroup, 
                                 levels = c(0, 2015, 2012),
                                 labels = c("Never Treated", 
                                            "Treated by 2015", "Treated by 2012"))
  ) %>%
  as.data.frame() %>% 
  modelsummary::datasummary(All(.) ~ treatmentgroup * (Mean + SD), data = ., 
                            output = "latex") %>% 
  write(., file.path(out_dir, "Tables", "nig_comm_covbal.tex"))

# Summary table of outcome variables simple trends -----------------------------

nig_comm_did_df %>% 
  select(year, treatmentgroup, hh_nfeoutcomes, hh_empoutcomes) %>% 
  filter(!treatmentgroup %in% c(2010,99)) %>% 
  mutate(treatmentgroup = factor(treatmentgroup, 
                                 levels = c(0, 2015, 2012),
                                 labels = c("Never Treated", 
                                            "Treated by 2015", "Treated by 2012")),
         year = factor(year)
  ) %>%
  filter(!is.na(treatmentgroup)) %>% 
  rename_at(vars(hh_nfeoutcomes), ~hh_nfeoutcomes_labels) %>% 
  rename_at(vars(hh_empoutcomes), ~hh_empoutcomes_labels) %>% 
  select(`NFE All`, `NFE Retail`, `NFE Manuf.`, 
         `Emp. All`, `Emp. Non-farm`, `Emp. Farm`,
         Year = year, Group = treatmentgroup) %>% 
  as.data.frame() %>% 
  modelsummary::datasummary(All(.) ~  Group * Mean * Year, data = .,
                            output = "latex") %>% 
  write(., file.path(out_dir, "Tables", "nig_comm_outbase.tex"))

# Propensity weighted staggered DiD regression analysis ------------------------

# Function for staggered DiD, aggregated to group level

staggdid_comm_group <- function(varvec) {
  
  resultstbl_group <- tibble(type = NA_character_,
                             term   = NA_character_,
                             group  = NA_character_,
                             estimate  = NA_real_,
                             std.error  = NA_real_,
                             conf.low  = NA_real_,
                             conf.high  = NA_real_,
                             point.conf.low  = NA_real_,
                             point.conf.high  = NA_real_,
                             covs = NA_character_, 
                             model = NA_character_, 
                             .rows = 0
  )
  
  for (i in varvec) {
    
    print(paste0("Running model: ", {{i}}, " with no covariates"))
    
    model1 <- att_gt(yname =  {{i}},
                     tname = "year",
                     idname = "hhid",
                     gname = "treatmentgroup",
                     data = nig_comm_did_df,
                     bstrap = TRUE, cband = TRUE)
    
    print(paste0("Running model: ", {{i}}, " with village covariates"))
    
    model2 <- att_gt(yname = {{i}},
                     tname = "year",
                     idname = "hhid",
                     gname = "treatmentgroup",
                     xformla = as.formula(paste0("~",paste(vill_covar, collapse = " + "))),
                     data = nig_comm_did_df,
                     bstrap = TRUE, cband = TRUE)
    
    print(paste0("Running model: ", {{i}}, " with village and household covariates"))
    
    model3 <- att_gt(yname = {{i}},
                     tname = "year",
                     idname = "hhid",
                     gname = "treatmentgroup",
                     xformla = as.formula(paste0("~",paste(c(vill_covar, hh_covar), collapse = " + "))),
                     data = nig_comm_did_df,
                     bstrap = TRUE, cband = TRUE)
    
    print(paste0("Estimating aggregated results for model: ", {{i}}))
    
    resultstbl_group <-
      list(resultstbl_group,
           aggte(model1, type = "group") %>% did::tidy() %>% mutate(covs = "Stagg.DiD - no covs.", model = {{i}}),
           aggte(model2, type = "group") %>% did::tidy() %>% mutate(covs = "DRDiD - vill covs.", model = {{i}}),
           aggte(model3, type = "group") %>% did::tidy() %>% mutate(covs = "DRDiD - vill & hh covs.", model = {{i}})) %>% 
      dplyr::bind_rows()
    
    print(paste0("Done with model: ", {{i}}))
    
  }
  
  return(resultstbl_group)
  
}

# Run model for nfe outcomes

comm_nfeoutcomes_group_tbl <- staggdid_comm_group(all_of(hh_nfeoutcomes))

# Run model for employment outcomes

comm_empoutcomes_group_tbl <- staggdid_comm_group(all_of(hh_empoutcomes))

# Prepare appendix estimation plots --------------------------------------------

# Plot results for nfe outcomes
comm_nfeoutcomesgroup_plot <- comm_nfeoutcomes_group_tbl %>%
  select(model, group, estimate, conf.low, conf.high, covs) %>% 
  mutate(model = factor(model, levels = hh_nfeoutcomes, labels = hh_nfeoutcomes_labels)) %>%
  ggplot(aes(x = group, y = estimate, ymin = conf.low, ymax = conf.high, colour = covs, shape = covs)) +
  geom_point(position = position_dodge(width = 0.2)) +
  geom_errorbar(position = position_dodge(width = 0.2), width = 0.2) +
  geom_hline(yintercept = 0, linetype = 2, alpha = 0.5) +
  coord_cartesian(ylim = c(-0.4,0.4)) +
  theme_bw() +
  facet_wrap(~model, ncol = 3) +
  labs(x = "Treatment Group",
       y = "ATT (number of NFEs)",
       colour = "Specification",
       shape = "Specification")

wrap_plots(comm_nfeoutcomesgroup_plot) + 
  plot_layout(guides = "collect") +
  plot_annotation(subtitle = "Estimated change in number of NFEs per household") & 
  theme(legend.position = "bottom")

ggsave(file.path(out_dir, "Figures", "Annex", "nig_nfedid_comm_detail.png"),
       width = 10, height = 6)

# Plot results for employment outcomes
comm_empoutcomesgroup_plot <- comm_empoutcomes_group_tbl %>% 
  select(model, group, estimate, conf.low, conf.high, covs) %>% 
  
  mutate(model = factor(model, levels = hh_empoutcomes, labels = hh_empoutcomes_labels)) %>%
  ggplot(aes(x = group, y = estimate, ymin = conf.low, ymax = conf.high, colour = covs, shape = covs)) +
  geom_point(position = position_dodge(width = 0.2)) +
  geom_errorbar(position = position_dodge(width = 0.2), width = 0.2) +
  geom_hline(yintercept = 0, linetype = 2, alpha = 0.5) +
  coord_cartesian(ylim = c(-0.4,0.4))+
  theme_bw() +
  facet_wrap(~model, ncol = 3) +
  labs(x = "Treatment Group",
       y = "ATT (% employed in household)",
       colour = "Specification",
       shape = "Specification")

wrap_plots(comm_empoutcomesgroup_plot) + 
  plot_layout(guides = "collect") +
  plot_annotation(subtitle = "Estimated change in number of household adults employed") & 
  theme(legend.position = "bottom")

ggsave(file.path(out_dir, "Figures", "Annex", "nig_empdid_comm_detail.png"),
       width = 10, height = 6)

# Create treatment group summary table -----------------------------------------

nig_hh_did_df_summary <- nig_hh_did_df %>% 
  filter(year == "2015") %>% 
  dplyr::count(treatmentgroup, name = "nobs_hh") 

nig_comm_did_df_summary <- nig_comm_did_df %>% 
  filter(year == "2015") %>% 
  dplyr::count(treatmentgroup, name = "nobs_comm")  

nig_did_df_summary <- left_join(nig_hh_did_df_summary, nig_comm_did_df_summary) %>% 
  mutate(treatmentgroup = case_when(treatmentgroup == 0 ~ "Never Treated (Control)",
                                    treatmentgroup == 2012 ~ "Treated by 2012",
                                    treatmentgroup == 2015 ~ "Treated by 2015")
  ) %>% 
  pivot_longer(-c(treatmentgroup)) %>% 
  pivot_wider(names_from = treatmentgroup, values_from = value) %>% 
  rename(Treatment = name) %>% 
  mutate(Treatment = ifelse(Treatment == "nobs_hh", "Household", "Community")) %>% 
  select(Treatment, "Never Treated (Control)", "Treated by 2012", 
         "Treated by 2015") %>% 
  arrange(desc(Treatment))

nig_did_df_summary %>% 
  kbl(., booktabs = T, align = c("l", "l", rep("r",5)), format = "latex", 
      linesep = c("","","\\addlinespace")) %>% 
  save_kable(file = file.path(out_dir, "Tables", "nig_summarystats.tex"), latex_header_includes = F)

# Export results for visualisation ---------------------------------------------

rbind(hh_nfeoutcomes_group_tbl %>% mutate(treatment = "Household"), 
      comm_nfeoutcomes_group_tbl %>% mutate(treatment = "Community")) %>% 
  write_csv(file.path(out_dir, "Tables", "Annex", "nig_nfeoutcomes.csv"))

rbind(hh_empoutcomes_group_tbl %>% mutate(treatment = "Household"), 
      comm_empoutcomes_group_tbl %>% mutate(treatment = "Community"))  %>% 
  write_csv(file.path(out_dir, "Tables", "Annex", "nig_empoutcomes.csv"))

