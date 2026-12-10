# Step 2 of run_all.R: Fig. 1, rural and urban development indicators in Ethiopia and Nigeria.
# Reads:  Data/raw/gdl/*.csv (Global Data Lab Area Database 4.0 extract, 19 April 2022).
# Writes: <OUT_DIR>/Figures/background.png (Fig. 1).
#
# LOAD NECESSARY PACKAGES ------------------------------------------------------

# pacman::p_load replaced by library(), so that a missing package
# stops the run instead of installing the latest CRAN version mid-run. Versions
# are pinned in renv.lock (geomtextpath 0.1.0, the CRAN release current when the
# figure was made in April 2022). fixest is dropped: nothing here uses it.
# Data/raw/gdl/ holds the 19 April 2022 Global Data Lab export (Area Database v4.0;
# README, Inputs; md5s in Data/raw/gdl_manifest.csv).

# tidyverse
library(dplyr); library(tidyr); library(stringr); library(forcats); library(purrr)
library(ggplot2); library(geomtextpath)

# analysis
library(naniar); library(did); library(modelsummary); library(broom)

# misc
library(here)

# Archive edit: input and output folders. run_all.R sets PANEL_DIR and OUT_DIR for each run;
# the defaults are the published run. Outputs keep their deposited names here and run_all.R
# copies them to Manuscript/ under the article's numbering.
panel_dir <- Sys.getenv("PANEL_DIR", here::here("Data", "raw", "panels"))
out_dir <- Sys.getenv("OUT_DIR", here::here("Data", "processed", "run_published"))
for (d in file.path(out_dir, c("Tables/Annex", "Figures/Annex"))) dir.create(d, recursive = TRUE, showWarnings = FALSE)

#sem
std <- function(x) sd(x, na.rm = T)/sqrt(length(x))

# LOAD DATA --------------------------------------------------------------------

gdldata <- tibble()

for (i in list.files(here("Data", "raw", "gdl"))) {
  
data <- tibble(read.csv(here("Data", "raw", "gdl", i))) %>% 
  mutate(variable = str_extract(i, pattern = ".+?(?=.csv)"))

gdldata <- rbind(gdldata, data)
  
}

# VISUALISE DATA ---------------------------------------------------------------

gdldata %>% 
  select(-c(ISO_Code, GDLCODE, Level)) %>% 
  pivot_longer(-c(Country, Region, variable)) %>% 
  filter(Region %in% c("Total", "Rural")) %>% 
  mutate(Region = factor(Region, levels = c("Total", "Rural", "Urban")),
         Year = factor(as.numeric(str_remove(name, "X"))),
         variable = case_when(
           variable == "elec" ~ "Electrification rate (%)",
           variable == "iwi" ~ "International wealth index",
           variable == "educ" ~ "Avg. years of educ. (adults)",
           variable == "fert" ~ "Total fertility rate",
           variable == "urb" ~ "Urban population share (%)",
           variable == "emp_agg_men" ~ "Share men farm employed (%)",
           variable == "emp_lownf_men" ~ "Share men non-farm employed (%)",
           variable == "emp_uppnf_men" ~ "Share men non-farm employed (%)",
           variable == "emp_agg_wmn" ~ "Share women farm employed (%)",
           variable == "emp_lownf_wmn" ~ "Share women non-farm employed (%)",
           variable == "emp_uppnf_wmn" ~ "Share women non-farm employed (%)",
           variable == "patr" ~ "Patrilocality index",
           variable == "pop" ~ "Total population (Millions)"
         )) %>% 
  group_by(Year, Region, Country, variable) %>% 
  summarise(value = sum(value)) %>% 
  ggplot(aes(Year, value, linetype = Region, colour = Country, 
             group = interaction(Country, Region, variable), 
             label = paste(Country, Region))) +
  geom_textline(show.legend = F, size = 3) +
  scale_x_discrete(breaks = seq(2006,2015, by = 3)) +
  facet_wrap(~variable, scales = "free", strip.position = "left") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1)) +
  labs(x = NULL, y = NULL)

ggsave(filename = file.path(out_dir, "Figures", "background.png"), 
       width = 10, height = 8)
