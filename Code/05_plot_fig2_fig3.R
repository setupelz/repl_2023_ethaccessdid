# Step 5 of run_all.R: plots the main ATT estimates of both countries.
# Reads:  <OUT_DIR>/Tables/Annex/{nig,eth}_{nfe,emp}outcomes.csv (steps 3 and 4).
# Writes: <OUT_DIR>/Figures/nfedid.png (Fig. 2) and empdid.png (Fig. 3).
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


# LOAD DATA --------------------------------------------------------------------

nig_nfeoutcomes <- read_csv(
  file.path(out_dir, "Tables", "Annex", "nig_nfeoutcomes.csv"))

nig_empoutcomes <- read_csv(
  file.path(out_dir, "Tables", "Annex", "nig_empoutcomes.csv"))

eth_nfeoutcomes <- read_csv(
  file.path(out_dir, "Tables", "Annex", "eth_nfeoutcomes.csv"))

eth_empoutcomes <- read_csv(
  file.path(out_dir, "Tables", "Annex", "eth_empoutcomes.csv"))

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

# VISUALISATION ----------------------------------------------------------------

a <- nig_nfeoutcomes %>% 
  select(treatment, model, group, estimate, conf.low, conf.high, covs) %>% 
  filter(covs %in% c("DRDiD - vill & hh covs.")) %>% 
  filter(group == "Average") %>% 
  mutate(model = factor(model, levels = hh_nfeoutcomes, labels = hh_nfeoutcomes_labels),
         treatment = factor(treatment, levels = c("Community", "Household"))) %>%
  ggplot(aes(x = model, y = estimate, ymin = conf.low, ymax = conf.high, colour = treatment)) +
  geom_point(position = position_dodge(width = 0.4), size = 2) +
  geom_errorbar(position = position_dodge(width = 0.4), width = 0.2) +
  geom_hline(yintercept = 0, linetype = 2, alpha = 0.5) +
  scale_color_discrete(direction = -1) +
  coord_cartesian(ylim = c(-0.4,0.4)) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1)) +
  labs(x = NULL,
       y = "ATT (number of NFEs)",
       shape = "Level of treatment",
       colour = "Level of treatment",
       subtitle = "Nigeria (2010-2015)")

b <- eth_nfeoutcomes %>% 
  select(treatment, model, group, estimate, conf.low, conf.high, covs) %>% 
  filter(covs %in% c("DRDiD - vill & hh covs.")) %>% 
  filter(group == "Average") %>% 
  mutate(model = factor(model, levels = hh_nfeoutcomes, labels = hh_nfeoutcomes_labels),
         treatment = factor(treatment, levels = c("Community", "Household"))) %>%
  ggplot(aes(x = model, y = estimate, ymin = conf.low, ymax = conf.high, colour = treatment)) +
  geom_point(position = position_dodge(width = 0.4), size = 2) +
  geom_errorbar(position = position_dodge(width = 0.4), width = 0.2) +
  geom_hline(yintercept = 0, linetype = 2, alpha = 0.5) +
  scale_color_discrete(direction = -1) +
  coord_cartesian(ylim = c(-0.4,0.4)) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1)) +
  guides(colour = "none") +
  labs(x = NULL,
       y = "ATT (number of NFEs)",
       shape = "Level of treatment",
       colour = "Level of treatment",
       subtitle = "Ethiopia (2011-2015)")

wrap_plots(a,b, ncol = 2) + 
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

ggsave(file.path(out_dir, "Figures", "nfedid.png"), width = 8, height = 4)

a <- nig_empoutcomes %>% 
  select(treatment, model, group, estimate, conf.low, conf.high, covs) %>%  
  filter(covs %in% c("DRDiD - vill & hh covs.")) %>% 
  filter(group == "Average") %>% 
  mutate(model = factor(model, levels = hh_empoutcomes, labels = hh_empoutcomes_labels),
         treatment = factor(treatment, levels = c("Community", "Household"))) %>%
  ggplot(aes(x = model, y = estimate, ymin = conf.low, ymax = conf.high, colour = treatment)) +
  geom_point(position = position_dodge(width = 0.4), size = 2) +
  geom_errorbar(position = position_dodge(width = 0.4), width = 0.2) +
  geom_hline(yintercept = 0, linetype = 2, alpha = 0.5) +
  scale_color_discrete(direction = -1) +
  coord_cartesian(ylim = c(-0.4,0.4)) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1)) +
  labs(x = NULL,
       y = "ATT (number employed)",
       shape = "Level of treatment",
       colour = "Level of treatment",
       subtitle = "Nigeria (2010-2015)")

b <- eth_empoutcomes %>% 
  select(treatment, model, group, estimate, conf.low, conf.high, covs) %>%  
  filter(covs %in% c("DRDiD - vill & hh covs.")) %>% 
  filter(group == "Average") %>% 
  mutate(model = factor(model, levels = hh_empoutcomes, labels = hh_empoutcomes_labels),
         treatment = factor(treatment, levels = c("Community", "Household"))) %>%
  ggplot(aes(x = model, y = estimate, ymin = conf.low, ymax = conf.high, colour = treatment)) +
  geom_point(position = position_dodge(width = 0.4), size = 2) +
  geom_errorbar(position = position_dodge(width = 0.4), width = 0.2) +
  geom_hline(yintercept = 0, linetype = 2, alpha = 0.5) +
  scale_color_discrete(direction = -1) +
  coord_cartesian(ylim = c(-0.4,0.4)) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1)) +
  guides(colour = "none") +
  labs(x = NULL,
       y = "ATT (number employed)",
       shape = "Level of treatment",
       colour = "Level of treatment",
       subtitle = "Ethiopia (2011-2015)")

wrap_plots(a,b, ncol = 2) + 
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

ggsave(file.path(out_dir, "Figures", "empdid.png"), width = 8, height = 4)

