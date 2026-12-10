# Step 4 of run_all.R: Ethiopia difference-in-differences, household treatment.
# Reads:  <PANEL_DIR>/ethiopia_hhpanel.rds (published run: Data/raw/panels/; corrected run:
#         Data/processed/panels_updated/).
# Writes: <OUT_DIR>/Tables/eth_summarystats.tex, eth_hh_covbal.tex, eth_hh_outbase.tex,
#         Tables/Annex/eth_{nfe,emp}outcomes.csv, Figures/Annex/eth_{nfe,emp}did_hh_detail.png.
# Article: Table 1, Table 2(c), Table 4(c), Figs. 2 and 3 (Ethiopia rows), SI Figs. A4, A7.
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

# ETHIOPIA - HOUSEHOLD TREATMENT ------------------------------------------------

# Load data

eth_hh_panel <- readRDS(file.path(panel_dir, "ethiopia_hhpanel.rds"))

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

wealthvars <- eth_hh_panel %>% 
  filter(year == 2011) %>% 
  group_by(hhid) %>% 
  transmute(across(c("asset_Mattress", "asset_Sofa", "asset_Bicycle",
                     "asset_Motorbike", "asset_Car"), ~ ifelse(. > 0,1,0)))

wealthpca <- psych::principal(wealthvars[2:6], 
                              rotate="varimax", 
                              nfactors=1, covar=T, 
                              scores=TRUE)

index = wealthpca$scores[,1]

wealthvars$hh_assetindex <- as.numeric(cut(index,breaks=5, labels = c(1:5)))

eth_hh_panel <- left_join(eth_hh_panel, wealthvars %>% select(hhid, hh_assetindex))

rm(wealthvars, wealthpca, index)

# Define treatment as those without grid in wave 1, and grid in waves 2 and 3

a <- eth_hh_panel %>% 
  filter(year == 2011, el_grid == 0) %>% 
  pull(hhid)

b <- eth_hh_panel %>% 
  filter(year == 2013, el_grid == 1) %>% 
  pull(hhid)

c <- eth_hh_panel %>% 
  filter(year == 2015, el_grid == 1) %>% 
  pull(hhid)

treated2013 <- intersect(intersect(a,b),c)
treated2015 <- setdiff(intersect(a,c),intersect(a,b))
rm(a,b,c)

a <- eth_hh_panel %>% 
  filter(year == 2011, el_grid == 0) %>% 
  pull(hhid)

b <- eth_hh_panel %>% 
  filter(year == 2013, el_grid == 0) %>% 
  pull(hhid)

c <- eth_hh_panel %>% 
  filter(year == 2015, el_grid == 0) %>% 
  pull(hhid)

nontreated <- intersect(intersect(a,b),c)
rm(a,b,c)

a <- eth_hh_panel %>% 
  filter(year == 2011, el_grid == 1) %>% 
  pull(hhid)

b <- eth_hh_panel %>% 
  filter(year == 2013, el_grid == 1) %>% 
  pull(hhid)

c <- eth_hh_panel %>% 
  filter(year == 2015, el_grid == 1) %>% 
  pull(hhid)

alwaystreated <- intersect(intersect(a,b),c)
rm(a,b,c)

eth_hh_panel <- eth_hh_panel %>% 
  mutate(treatmentgroup = case_when(
    hhid %in% nontreated ~ 0,
    hhid %in% alwaystreated ~ 2011,
    hhid %in% treated2013 ~ 2013,
    hhid %in% treated2015 ~ 2015
  ))

rm(treated2013, treated2015, nontreated, alwaystreated)

# Create analysis dataset ------------------------------------------------------

eth_hh_did_df <- eth_hh_panel %>% 
  # Remove mixed treatment households, removes 3,591 rows (28%)
  filter(!is.na(treatmentgroup)) %>% 
  # Select rural panel subset, removes 881 rows (10%)
  group_by(hhid) %>% 
  filter(rural == 1, n() == 3) %>% 
  ungroup() %>% 
  # Convert long hhid and eaid character strings to unique integer
  mutate(hhid = as.numeric(as.factor(hhid)),
         eaid = as.numeric(as.factor(ea))) %>% 
  select(year, eaid, hhid, treatmentgroup, el_grid,
         all_of(c(hh_nfeoutcomes, hh_empoutcomes, vill_covar, hh_covar)))

# Summary table of covariates in baseline year ---------------------------------

eth_hh_did_df %>% 
  filter(year == min(year)) %>% 
  select(treatmentgroup, vill_covar, hh_covar) %>% 
  rename_at(vars(vill_covar), ~vill_covar_labels) %>% 
  rename_at(vars(hh_covar), ~hh_covar_labels) %>% 
  filter(!treatmentgroup %in% c(2011,99)) %>% 
  mutate(treatmentgroup = factor(treatmentgroup, 
                                 levels = c(0, 2015, 2013),
                                 labels = c("Never Treated", 
                                            "Treated by 2015", "Treated by 2013"))
  ) %>%
  as.data.frame() %>% 
  modelsummary::datasummary(All(.) ~ treatmentgroup * (Mean + SD), data = ., 
                            output = "latex") %>% 
  write(., file.path(out_dir, "Tables", "eth_hh_covbal.tex"))

# Summary table of outcome variables simple trends -----------------------------

eth_hh_did_df %>% 
  select(year, treatmentgroup, hh_nfeoutcomes, hh_empoutcomes) %>% 
  filter(!treatmentgroup %in% c(2011,99)) %>% 
  mutate(treatmentgroup = factor(treatmentgroup, 
                                 levels = c(0, 2015, 2013),
                                 labels = c("Never Treated", 
                                            "Treated by 2015", "Treated by 2013")),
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
  write(., file.path(out_dir, "Tables", "eth_hh_outbase.tex"))

# Propensity weighted staggered DiD regression analysis ------------------------

# Function for staggered DiD, aggregated to group level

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
                     data = eth_hh_did_df,
                     bstrap = TRUE, cband = TRUE)
    
    print(paste0("Running model: ", {{i}}, " with village covariates"))
    
    model2 <- att_gt(yname = {{i}},
                     tname = "year",
                     idname = "hhid",
                     gname = "treatmentgroup",
                     xformla = as.formula(paste0("~",paste(vill_covar, collapse = " + "))),
                     data = eth_hh_did_df,
                     bstrap = TRUE, cband = TRUE)
    
    print(paste0("Running model: ", {{i}}, " with village and household covariates"))
    
    model3 <- att_gt(yname = {{i}},
                     tname = "year",
                     idname = "hhid",
                     gname = "treatmentgroup",
                     xformla = as.formula(paste0("~",paste(c(vill_covar, hh_covar), collapse = " + "))),
                     data = eth_hh_did_df,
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
  plot_annotation(subtitle = "Estimated change in number of NFEs per household") & 
  theme(legend.position = "bottom")

ggsave(file.path(out_dir, "Figures", "Annex", "eth_nfedid_hh_detail.png"),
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
       y = "ATT (chnage in number employed in household)",
       colour = "Specification",
       shape = "Specification")

wrap_plots(hh_empoutcomesgroup_plot) + 
  plot_layout(guides = "collect") +
  plot_annotation(subtitle = "Estimated change in number of household adults employed") & 
  theme(legend.position = "bottom")

ggsave(file.path(out_dir, "Figures", "Annex", "eth_empdid_hh_detail.png"),
       width = 10, height = 6)

# Create treatment group summary table -----------------------------------------

eth_hh_did_df_summary <- eth_hh_did_df %>% 
  filter(year == 2015) %>% 
  dplyr::count(treatmentgroup, name = "nobs_hh")

eth_did_df_summary <- eth_hh_did_df_summary %>% 
  mutate(treatmentgroup = case_when(treatmentgroup == 0 ~ "Never Treated (Control)",
                                    treatmentgroup == 2013 ~ "Treated by 2013",
                                    treatmentgroup == 2015 ~ "Treated by 2015")
  ) %>% 
  pivot_longer(-c(treatmentgroup)) %>% 
  pivot_wider(names_from = treatmentgroup, values_from = value) %>% 
  rename(Treatment = name) %>% 
  mutate(Treatment = ifelse(Treatment == "nobs_hh", "Household", "Community")) %>% 
  select(Treatment, "Never Treated (Control)", "Treated by 2013", 
         "Treated by 2015") %>% 
  arrange(desc(Treatment))

eth_did_df_summary %>% 
  kbl(., booktabs = T, align = c("l", "l", rep("r",5)), format = "latex", 
      linesep = c("","","\\addlinespace")) %>% 
  save_kable(file = file.path(out_dir, "Tables", "eth_summarystats.tex"), self_contained = F, latex_header_includes = F)

# Export results for visualisation ---------------------------------------------

hh_nfeoutcomes_group_tbl %>% mutate(treatment = "Household") %>% 
  write_csv(file.path(out_dir, "Tables", "Annex", "eth_nfeoutcomes.csv"))

hh_empoutcomes_group_tbl %>% mutate(treatment = "Household")  %>% 
  write_csv(file.path(out_dir, "Tables", "Annex", "eth_empoutcomes.csv"))
