# Panel build step 2: builds the Nigeria household panel of the article (Dataverse 2.0) from the raw
# LSMS-ISA files. Not run by run_all.R or in this archive; the analysis reads the de-identified
# panels in Data/raw/panels/ (Code/panel_build/04_deidentify_panels.R).
# Reads:  Data/raw/lsms/Nigeria/ (download step, Code/00_check_lsms_downloads.R).
# Writes: _local/panels_identified/article/nigeria_hhpanel.rds (holds EA coordinates and admin codes; not shipped).
# The authors' deposited script, with only its file paths changed to this layout.
#
# LOAD NECESSARY PACKAGES ------------------------------------------------------

library(pacman)

# tidyverse
p_load(dplyr, tidyr, stringr, ggplot2, forcats, srvyr, purrr, tidylog)

# misc
p_load(here, patchwork, readstata13, naniar)

# custom 
# sum with na.rm = T unless ALL NA
suma = function(x) if (all(is.na(x))) x[NA_integer_] else sum(x, na.rm = TRUE)

# Household tracking -----------------------------------------------------------

nig_track_2010  <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2010", "Post harvest Wave 1", "Household", 
             "secta_harvestw1.dta"),generate.factors = F, convert.factors = F
  ) %>% 
  transmute(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid) %>% 
  mutate(year = 2010,
         rural = as.numeric(rural == 2))

nig_track_2012  <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2012", "Post harvest Wave 2", "Household", 
             "secta_harvestw2.dta"), generate.factors = F, convert.factors = F
  ) %>% 
  transmute(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid) %>% 
  mutate(year = 2012,
         rural = as.numeric(rural == 2))

nig_track_2015  <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2015", "sectaa_harvestw3.dta"),
  generate.factors = F, convert.factors = F
  ) %>% 
  transmute(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid) %>% 
  mutate(year = 2015,
         rural = as.numeric(rural == 2))

# Pooled
nig_pool_1admin <- do.call("rbind", list(nig_track_2010, nig_track_2012, nig_track_2015))
rm(nig_track_2010, nig_track_2012, nig_track_2015)

# Household and individual demographics ----------------------------------------
nig_2010_sec1 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2010", "Post Harvest Wave 1", "Household", 
             "sect1_harvestw1.dta"), generate.factors = F, convert.factors = F
  ) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
         ) %>% 
  mutate(
    s1q4 = ifelse(s1q4 == 999, NA, s1q4),
    year = 2010,
    hh_role = s1q3,
    above15 = as.numeric(s1q4 > 15),
    adultage = ifelse(above15 == 1, s1q4, NA),
    adultgender = ifelse(above15 == 1, s1q2, NA)
  ) %>% 
  group_by(hhid, year) %>% 
  summarise(
    hh_size = sum(above15 == 1, na.rm = T),
    hh_avgage = mean(adultage, na.rm = T),
    hh_avgmale = mean(adultgender == "1", na.rm = T),
    hh_headmarr = sum(hh_role == 1 & s1q7 %in% c(1,2))
  ) %>% 
  ungroup() %>% 
  select(year, hhid, hh_size, hh_avgage, hh_avgmale, hh_headmarr)

indiv_2010 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2010", "Post Harvest Wave 1", "Household", 
             "sect1_harvestw1.dta"), generate.factors = F, convert.factors = F
  ) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  mutate(
    s1q4 = ifelse(s1q4 == 999, NA, s1q4)) %>% 
  transmute(
    hhid = hhid,
    indiv = paste0(hhid,indiv),
    above15 = as.numeric(s1q4 > 15),
    above15 = ifelse(is.na(above15), 0, above15),
    female = case_when(
      s1q2 == 2 ~ 1,
      s1q2 == 1 ~ 0,
      TRUE ~ NA_real_)
  )

nig_2012_sec1 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2012", "Post Harvest Wave 2", "Household", 
             "sect1_harvestw2.dta"), generate.factors = F, convert.factors = F,
  ) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  transmute(
    hhid = hhid,
    s1q4 = ifelse(s1q4 == 999, NA, s1q4),
    s1q7 = s1q7,
    s1q28 = s1q28,
    year = 2012,
    hh_role = s1q3,
    above15 = as.numeric(s1q4 > 15),
    # still a member of the household OR a new household member (NA)
    stillmember = as.numeric(s1q14 == 1 | is.na(s1q14)),
    adultage = ifelse(above15 == 1 & stillmember == 1, s1q4, NA),
    adultgender = ifelse(above15 == 1 & stillmember == 1, s1q2, NA)
  ) %>% 
  group_by(hhid, year) %>% 
  summarise(
    hh_size = sum(above15 == 1 & stillmember == 1, na.rm = T),
    hh_avgage = mean(adultage, na.rm = T),
    hh_avgmale = mean(adultgender == "1" & stillmember == 1, na.rm = T),
    hh_headmarr = sum(hh_role == 1 & s1q7 %in% c(1,2))
  ) %>% 
  ungroup() %>% 
  select(year, hhid, hh_size, hh_avgage, hh_avgmale, hh_headmarr)

indiv_2012 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2012", "Post Harvest Wave 2", "Household", "sect1_harvestw2.dta"), 
  generate.factors = F, convert.factors = F
  ) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  mutate(s1q4 = ifelse(s1q4 > 200, NA, s1q4)) %>% 
  transmute(
    hhid = hhid,
    indiv = paste0(hhid,indiv),
    above15 = as.numeric(s1q4 > 15),
    above15 = ifelse(is.na(above15), 0, above15),
    female = case_when(
      s1q2 == 2 ~ 1,
      s1q2 == 1 ~ 0,
      TRUE ~ NA_real_),
    # still a member of the household OR a new household member (NA)
    stillmember = as.numeric(s1q14 == 1 | is.na(s1q14)),
  )

nig_2015_sec1 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2015", "sect1_harvestw3.dta"), 
  generate.factors = F, convert.factors = F
  ) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  transmute(
    hhid = hhid,
    s1q4 = ifelse(s1q4 == 999, NA, s1q4),
    s1q7 = s1q7,
    s1q28 = s1q28,
    year = 2015,
    hh_role = s1q3,
    above15 = as.numeric(s1q4 > 15),
    # still a member of the household OR a new household member
    stillmember = as.numeric(s1q4a == 1),
    adultage = ifelse(above15 == 1 & stillmember == 1, s1q4, NA),
    adultgender = ifelse(above15 == 1 & stillmember == 1, s1q2, NA)
  ) %>% 
  group_by(hhid, year) %>% 
  summarise(
    hh_size = sum(above15 == 1 & stillmember == 1, na.rm = T),
    hh_avgage = mean(adultage, na.rm = T),
    hh_avgmale = mean(adultgender == "1" & stillmember == 1, na.rm = T),
    hh_headmarr = sum(hh_role == 1 & s1q7 %in% c(1,2))
  ) %>% 
  ungroup() %>% 
  select(year, hhid, hh_size, hh_avgage, hh_avgmale, hh_headmarr)

indiv_2015 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2015", "sect1_harvestw3.dta"), 
  generate.factors = F, convert.factors = F) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  mutate(s1q4 = ifelse(s1q4 > 200, NA, s1q4)) %>% 
  transmute(
    hhid = hhid,
    indiv = paste0(hhid,indiv),
    above15 = as.numeric(s1q4 > 15),
    above15 = ifelse(is.na(above15), 0, above15),
    female = case_when(
      s1q2 == 2 ~ 1,
      s1q2 == 1 ~ 0,
      TRUE ~ NA_real_),
    # still a member of the household OR a new household member
    stillmember = as.numeric(s1q4a == 1)
  )

# Pooled
nig_pool_2dem <- do.call("rbind", list(nig_2010_sec1, nig_2012_sec1, nig_2015_sec1))
rm(nig_2010_sec1, nig_2012_sec1, nig_2015_sec1)

# Household highest years of education -----------------------------------------
nig_2010_sec2 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2010", "Post Planting Wave 1", "Household", 
             "sect2_plantingw1.dta"), generate.factors = F, convert.factors = F
  ) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  mutate(indiv = paste0(hhid, indiv)) %>% 
  left_join(indiv_2010) %>% 
  filter(above15 == 1) %>% 
  transmute(
    hhid,
    hh_educ = case_when(
      s2q8 %in% c(1) ~ 0,
      s2q8 %in% c(2, 3, 4, 13) ~ 6,
      s2q8 %in% c(5) ~ 9,
      s2q8 %in% c(6, 7, 8) ~ 12,
      s2q8 %in% c(9, 10) ~ 15,
      s2q8 %in% c(11) ~ 17,
      s2q8 %in% c(12) ~ 20,
      TRUE ~ 0)
  ) %>% 
  group_by(hhid) %>% 
  summarise(hh_educ = max(hh_educ, na.rm = T)) %>% 
  mutate(year = 2010,
         hh_educ = ifelse(is.infinite(hh_educ), NA, hh_educ)
         ) %>% 
  ungroup()

nig_2012_sec2 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2012", "Post Planting Wave 2", "Household", 
             "sect2_plantingw2.dta"), generate.factors = F, convert.factors = F
  ) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  mutate(indiv = paste0(hhid, indiv)) %>% 
  left_join(indiv_2012) %>% 
  filter(above15 == 1, stillmember == 1) %>% 
  mutate(
    hh_educ = case_when(
      s2q9 %in% c(1) ~ 0,
      s2q9 %in% c(2, 3, 4, 13) ~ 6,
      s2q9 %in% c(5) ~ 9,
      s2q9 %in% c(6, 7, 8) ~ 12,
      s2q9 %in% c(9, 10) ~ 15,
      s2q9 %in% c(11) ~ 17,
      s2q9 %in% c(12) ~ 20,
      TRUE ~ 0)
  ) %>% 
  group_by(hhid) %>% 
  summarise(hh_educ = max(hh_educ, na.rm = T)) %>% 
  mutate(year = 2012,
         hh_educ = ifelse(is.infinite(hh_educ), NA, hh_educ)
  ) %>% 
  ungroup()

nig_2015_sec2 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2015", "sect2_harvestw3.dta"), 
  generate.factors = F, convert.factors = F
  ) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  mutate(indiv = paste0(hhid, indiv)) %>% 
  left_join(indiv_2015) %>% 
  filter(above15 == 1, stillmember == 1) %>% 
  mutate(
    hh_educ = case_when(
      s2aq10 %in% c(1) ~ 0,
      s2aq10 %in% c(2, 3, 4, 13) ~ 6,
      s2aq10 %in% c(5) ~ 9,
      s2aq10 %in% c(6, 7, 8) ~ 12,
      s2aq10 %in% c(9, 10) ~ 15,
      s2aq10 %in% c(11) ~ 17,
      s2aq10 %in% c(12) ~ 20,
      TRUE ~ 0)
  ) %>% 
  group_by(hhid) %>% 
  summarise(hh_educ = max(hh_educ, na.rm = T)) %>% 
  mutate(year = 2015,
         hh_educ = ifelse(is.infinite(hh_educ), NA, hh_educ)
  ) %>% 
  ungroup()

# Pooled
nig_pool_3educ <- do.call("rbind", list(nig_2010_sec2, nig_2012_sec2, nig_2015_sec2))
rm(nig_2010_sec2, nig_2012_sec2, nig_2015_sec2)

# Household employment outcomes ------------------------------------------------

nig_2010_sec3 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2010", "Post Harvest Wave 1", 
             "Household", "sect3a_harvestw1.dta"), generate.factors = F, 
  convert.factors = F 
  ) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  mutate(indiv = paste0(hhid, indiv)) %>% 
  left_join(indiv_2010) %>% 
  filter(above15 == 1) %>% 
  rowwise() %>% 
  transmute(
    hhid = hhid,
    year = 2010,
    emp = s3aq4,
    sect = s3aq11,
    months = s3aq13,
    hh_wmn = female,
    hh_men = 1 - female,
    hh_emp = ifelse(emp == 1, 1, 0),
    hh_emp_farm = ifelse(emp == 1 & sect == 1, 1, 0),
    hh_emp_nonfarm = ifelse(emp == 1 & sect != 1, 1, 0),
    hh_emp_wmn = ifelse(female == 1 & emp == 1, 1, 0),
    hh_emp_farm_wmn = ifelse(female == 1 & emp == 1 & sect == 1, 1, 0),
    hh_emp_nonfarm_wmn = ifelse(female == 1 & emp == 1 & sect != 1, 1, 0),
    hh_emp_men = ifelse(female == 0 & emp == 1, 1, 0),
    hh_emp_farm_men = ifelse(female == 0 & emp == 1 & sect == 1, 1, 0),
    hh_emp_nonfarm_men = ifelse(female == 0 & emp == 1 & sect != 1, 1, 0)
  ) %>% 
  group_by(year, hhid) %>% 
  summarise(across(c(hh_wmn:hh_emp_nonfarm_men), ~suma(.))) %>% 
  ungroup() 

nig_2012_sec3 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2012", "Post Harvest Wave 2", "Household", 
             "sect3a_harvestw2.dta"), generate.factors = F, convert.factors = F
  ) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  mutate(indiv = paste0(hhid, indiv)) %>% 
  left_join(indiv_2012, by = c("hhid", "indiv")) %>% 
  filter(above15 == 1, stillmember == 1) %>% 
  rowwise() %>% 
  transmute(
    hhid = hhid,
    year = 2012,
    emp = s3aq4,
    sect = s3aq11,
    months = s3aq13,
    hh_wmn = female,
    hh_men = 1 - female,
    hh_emp = ifelse(emp == 1, 1, 0),
    hh_emp_farm = ifelse(emp == 1 & sect == 1, 1, 0),
    hh_emp_nonfarm = ifelse(emp == 1 & sect != 1, 1, 0),
    hh_emp_wmn = ifelse(female == 1 & emp == 1, 1, 0),
    hh_emp_farm_wmn = ifelse(female == 1 & emp == 1 & sect == 1, 1, 0),
    hh_emp_nonfarm_wmn = ifelse(female == 1 & emp == 1 & sect != 1, 1, 0),
    hh_emp_men = ifelse(female == 0 & emp == 1, 1, 0),
    hh_emp_farm_men = ifelse(female == 0 & emp == 1 & sect == 1, 1, 0),
    hh_emp_nonfarm_men = ifelse(female == 0 & emp == 1 & sect != 1, 1, 0)
  ) %>% 
  group_by(year, hhid) %>% 
  summarise(across(c(hh_wmn:hh_emp_nonfarm_men), ~suma(.))) %>% 
  ungroup() 

nig_2015_sec3 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2015", "sect3_harvestw3.dta"), 
  generate.factors = F, convert.factors = F
  ) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  mutate(indiv = paste0(hhid, indiv)) %>% 
  left_join(indiv_2015, by = c("hhid", "indiv")) %>% 
  filter(above15 == 1, stillmember == 1) %>% 
  rowwise() %>% 
  transmute(
    hhid = hhid,
    year = 2015,
    emp = s3q7,
    # in 2015, household members employed in a household enterprise or on a household
    # farm were NOT asked which sector they work in. This corrects for that.
    sect = case_when(
      is.na(s3q14) & s3q5 == 1 ~ 1, 
      is.na(s3q14) & s3q6 == 1 ~ 0,
      TRUE ~ as.numeric(as.character(s3q14))),
    months = s3q16,
    hh_wmn = female,
    hh_men = 1 - female,
    hh_emp = ifelse(emp == 1, 1, 0),
    hh_emp_farm = ifelse(emp == 1 & sect == 1, 1, 0),
    hh_emp_nonfarm = ifelse(emp == 1 & sect != 1, 1, 0),
    hh_emp_wmn = ifelse(female == 1 & emp == 1, 1, 0),
    hh_emp_farm_wmn = ifelse(female == 1 & emp == 1 & sect == 1, 1, 0),
    hh_emp_nonfarm_wmn = ifelse(female == 1 & emp == 1 & sect != 1, 1, 0),
    hh_emp_men = ifelse(female == 0 & emp == 1, 1, 0),
    hh_emp_farm_men = ifelse(female == 0 & emp == 1 & sect == 1, 1, 0),
    hh_emp_nonfarm_men = ifelse(female == 0 & emp == 1 & sect != 1, 1, 0)
  ) %>% 
  group_by(year, hhid) %>% 
  summarise(across(c(hh_wmn:hh_emp_nonfarm_men), ~suma(.))) %>% 
  ungroup() 

# Cross-section
nig_pool_4emp <- do.call("rbind", list(nig_2010_sec3, nig_2012_sec3, nig_2015_sec3))
rm(nig_2010_sec3, nig_2012_sec3, nig_2015_sec3, indiv_2010, indiv_2012,
   indiv_2015)

# Household assets -------------------------------------------------------------

assets <- tibble::tribble(
            ~item_cd,       ~asset,
                301L,       "asset_Sofa",
                302L,     "asset_Chairs",
                303L,     "asset_Tables",
                304L,   "asset_Mattress",
                305L,        "asset_Bed",
                306L,        "asset_Mat",
                317L,    "asset_Bicycle",
                318L,  "asset_Motorbike",
                319L,        "asset_Car"
            )

nig_2010_sec7 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2010", "Post Harvest Wave 1", "Household", 
             "sect7_harvestw1.dta"), generate.factors = F, convert.factors = F
  ) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  filter(item_cd %in% c(301, 302, 303, 304, 305, 306, 317, 318, 319)) %>%  
  left_join(assets) %>% 
  transmute(hhid = hhid, asset = asset, own = as.numeric(s7x == "X" | s7q5 == 1)
  ) %>% 
  pivot_wider(names_from = asset, values_from = own) %>% 
  mutate_all(~ifelse(is.na(.), 0, .)) %>% 
  mutate(year = 2010)

nig_2012_sec7 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2012", "Post Harvest Wave 2", "Household", 
             "sect7_harvestw2.dta"), generate.factors = F, convert.factors = F
  ) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  filter(item_cd %in% c(301, 302, 303, 304, 305, 306, 317, 318, 319)) %>%  
  left_join(assets) %>% 
  transmute(hhid = hhid, asset = asset, own = as.numeric(s7 > 0 | s7q5 == 1)
  ) %>% 
  pivot_wider(names_from = asset, values_from = own) %>% 
  mutate_all(~ifelse(is.na(.), 0, .)) %>% 
  mutate(year = 2012)

nig_2015_sec7 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2015", "sect5_plantingw3.dta"), 
  generate.factors = F, convert.factors = F
  ) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  filter(item_cd %in% c(301, 302, 303, 304, 305, 306, 317, 318, 319)) %>%  
  left_join(assets) %>% 
  transmute(hhid = hhid, asset = asset, own = as.numeric(s5q1 > 0)
  ) %>% 
  pivot_wider(names_from = asset, values_from = own) %>% 
  mutate_all(~ifelse(is.na(.), 0, .)) %>% 
  mutate(year = 2015)

# Panel
nig_pool_5asset <- do.call("rbind", list(nig_2010_sec7, nig_2012_sec7, nig_2015_sec7))
rm(nig_2010_sec7, nig_2012_sec7, nig_2015_sec7)

# Household electricity source -------------------------------------------------
nig_2010_sec8 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2010", "Post Harvest Wave 1", "Household", 
             "sect8_harvestw1.dta"), generate.factors = F, convert.factors = F
  ) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  transmute(
    hhid = hhid,
    year = 2010,
    el_grid = as.numeric(s8q19 %in% c(1,2,4,5)),
    el_dgen = as.numeric(s8q19 %in% c(3,4,5)),
    el_solr = as.numeric(s8q19 %in% c(6)),
    com_grid = ifelse(s8q26 == 1 | el_grid == 1, 1,0),
    hh_rooms = s8q9) %>% 
  ungroup()

nig_2012_sec8 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2012", "Post Harvest Wave 2", "Household", 
             "sect8_harvestw2.dta"), generate.factors = F, convert.factors = F
  ) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  transmute(
    hhid = hhid,
    year = 2012,
    el_grid = as.numeric(s8q19 %in% c(1,2,4,5)),
    el_dgen = as.numeric(s8q19 %in% c(3,4,5)),
    el_solr = as.numeric(s8q19 %in% c(6)),
    com_grid = ifelse(s8q26 == 1 | el_grid == 1, 1,0),
    hh_rooms = s8q9) %>% 
  ungroup()

nig_2015_sec8 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2015", "sect11_plantingw3.dta"), 
  generate.factors = F, convert.factors = F
  ) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  transmute(
    hhid = hhid,
    year = 2015,
    el_grid = as.numeric(s11q19b %in% c(1,2)),
    el_dgen = as.numeric(s11q28b == 1),
    el_solr = as.numeric(s11q28f == 1),
    com_grid = ifelse(s11q26 == 1 | el_grid == 1, 1,0),
    hh_rooms = s11q9) %>% 
  ungroup()

# Panel
nig_pool_6elec <- do.call("rbind", list(nig_2010_sec8, nig_2012_sec8, nig_2015_sec8))
rm(nig_2010_sec8, nig_2012_sec8, nig_2015_sec8)

# Household non-farm entrepreneurship ------------------------------------------

gender_2010 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2010", "Post Harvest Wave 1", "Household", 
             "sect1_harvestw1.dta"), generate.factors = F, convert.factors = F
  ) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  transmute(
    hhid = hhid,
    female = as.numeric(s1q2 == 2),
    female = ifelse(is.na(female), 0, female)
  ) %>% 
  group_by(hhid) %>% 
  summarise(female_vec = paste(female, collapse = '')
  )

nig_2010_sec9 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2010", "Post Harvest Wave 1", "Household", 
             "sect9_harvestw1.dta"), generate.factors = F, convert.factors = F,
  ) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  left_join(gender_2010) %>% 
  group_by(hhid) %>% 
  transmute(
    retail = as.numeric(s9q1a %in% 45:47),
    manuf = as.numeric(s9q1a %in% 11:33),
    firstowner = s9q5a,
    secondowner = s9q5b,
    nfe_revenue = s9q27,
    nfe_emp = ifelse(!is.na(s9q14a),s9q14a,0) + ifelse(!is.na(s9q14b),s9q14b,0),
    nfe_wmn = case_when(
      substr(female_vec,firstowner,firstowner) == 1 |
        substr(female_vec,secondowner,secondowner) == 1 ~ 1,
      TRUE ~ 0),
    nfe_wmnrev = nfe_wmn * nfe_revenue,
    nfe_wmnemp = nfe_wmn * nfe_emp,
  ) %>% 
  group_by(hhid) %>% 
  summarise(nfe_tot = ifelse(is.na(sum(nfe_revenue > 0, na.rm = T)),0,sum(nfe_revenue > 0, na.rm = T)),
            nfe_rev = sum(nfe_revenue, na.rm = T),
            nfe_emp = sum(nfe_emp, na.rm = T),
            nfe_retail = as.numeric(sum(retail > 0, na.rm = T) > 0),
            nfe_manuf = as.numeric(sum(manuf > 0, na.rm = T) > 0),
            nfe_wmntot = ifelse(is.na(sum(nfe_revenue > 0 & nfe_wmn == 1, na.rm = T)),0,sum(nfe_revenue > 0 & nfe_wmn == 1, na.rm = T)),
            nfe_wmnrev = sum(nfe_wmnrev, na.rm = T),
            nfe_wmnemp = sum(nfe_wmnemp, na.rm = T),
            nfe_wmnretail = as.numeric(sum(retail > 0 & nfe_wmn == 1, na.rm = T) > 0),
            nfe_wmnmanuf = as.numeric(sum(manuf > 0 & nfe_wmn == 1, na.rm = T) > 0)
            ) %>% 
  mutate(year = 2010) %>% 
  ungroup()

gender_2012 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2012", "Post Harvest Wave 2", "Household", 
             "sect1_harvestw2.dta"), generate.factors = F, convert.factors = F
  ) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  transmute(
    hhid = hhid,
    female = as.numeric(s1q2 == 2),
    female = ifelse(is.na(female), 0, female)
  ) %>% 
  group_by(hhid) %>% 
  summarise(female_vec = paste(female, collapse = '')
  )

nig_2012_sec9 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2012", "Post Harvest Wave 2", "Household", 
             "sect9_harvestw2.dta"), generate.factors = F, convert.factors = F
  ) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  left_join(gender_2012) %>% 
  group_by(hhid) %>% 
  transmute(
    retail = as.numeric(s9q1b %in% 45:47),
    manuf = as.numeric(s9q1b %in% 11:33),
    firstowner = s9q5a1,
    secondowner = s9q5a2,
    nfe_revenue = s9q27,
    nfe_emp = ifelse(!is.na(s9q14a),s9q14a,0) + ifelse(!is.na(s9q14b),s9q14b,0),
    nfe_wmn = case_when(
      substr(female_vec,firstowner,firstowner) == 1 |
        substr(female_vec,secondowner,secondowner) == 1 ~ 1,
      TRUE ~ 0),
    nfe_wmnrev = nfe_wmn * nfe_revenue,
    nfe_wmnemp = nfe_wmn * nfe_emp,
  ) %>% 
  group_by(hhid) %>% 
  summarise(nfe_tot = ifelse(is.na(sum(nfe_revenue > 0, na.rm = T)),0,sum(nfe_revenue > 0, na.rm = T)),
            nfe_rev = sum(nfe_revenue, na.rm = T),
            nfe_emp = sum(nfe_emp, na.rm = T),
            nfe_retail = as.numeric(sum(retail > 0, na.rm = T) > 0),
            nfe_manuf = as.numeric(sum(manuf > 0, na.rm = T) > 0),
            nfe_wmntot = ifelse(is.na(sum(nfe_revenue > 0 & nfe_wmn == 1, na.rm = T)),0,sum(nfe_revenue > 0 & nfe_wmn == 1, na.rm = T)),
            nfe_wmnrev = sum(nfe_wmnrev, na.rm = T),
            nfe_wmnemp = sum(nfe_wmnemp, na.rm = T),
            nfe_wmnretail = as.numeric(sum(retail > 0 & nfe_wmn == 1, na.rm = T) > 0),
            nfe_wmnmanuf = as.numeric(sum(manuf > 0 & nfe_wmn == 1, na.rm = T) > 0)
            ) %>% 
  mutate(year = 2012) %>% 
  ungroup()

gender_2015 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2015", "sect1_harvestw3.dta"), 
  generate.factors = F, convert.factors = F
  ) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  transmute(
    hhid = hhid,
    female = as.numeric(s1q2 == 2),
    female = ifelse(is.na(female), 0, female)
  ) %>% 
  group_by(hhid) %>% 
  summarise(female_vec = paste(female, collapse = '')
  )

nig_2015_sec9 <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2015", "sect9_harvestw3.dta"), 
  generate.factors = F, convert.factors = F
  ) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  left_join(gender_2015) %>% 
  group_by(hhid) %>% 
  transmute(
    retail = as.numeric(s9q1b %in% 45:47),
    manuf = as.numeric(s9q1b %in% 11:33),
    firstowner = s9q5a1,
    secondowner = s9q5a2,
    nfe_revenue = s9q27,
    nfe_emp = ifelse(!is.na(s9q14a),s9q14a,0) + ifelse(!is.na(s9q14b),s9q14b,0),
    nfe_wmn = case_when(
      substr(female_vec,firstowner,firstowner) == 1 |
        substr(female_vec,secondowner,secondowner) == 1 ~ 1,
      TRUE ~ 0),
    nfe_wmnrev = nfe_wmn * nfe_revenue,
    nfe_wmnemp = nfe_wmn * nfe_emp,
  ) %>% 
  group_by(hhid) %>% 
  summarise(nfe_tot = ifelse(is.na(sum(nfe_revenue > 0, na.rm = T)),0,sum(nfe_revenue > 0, na.rm = T)),
            nfe_rev = sum(nfe_revenue, na.rm = T),
            nfe_emp = sum(nfe_emp, na.rm = T),
            nfe_retail = as.numeric(sum(retail > 0, na.rm = T) > 0),
            nfe_manuf = as.numeric(sum(manuf > 0, na.rm = T) > 0),
            nfe_wmntot = ifelse(is.na(sum(nfe_revenue > 0 & nfe_wmn == 1, na.rm = T)),0,sum(nfe_revenue > 0 & nfe_wmn == 1, na.rm = T)),
            nfe_wmnrev = sum(nfe_wmnrev, na.rm = T),
            nfe_wmnemp = sum(nfe_wmnemp, na.rm = T),
            nfe_wmnretail = as.numeric(sum(retail > 0 & nfe_wmn == 1, na.rm = T) > 0),
            nfe_wmnmanuf = as.numeric(sum(manuf > 0 & nfe_wmn == 1, na.rm = T) > 0)
            ) %>% 
  mutate(year = 2015) %>% 
  ungroup()

# Panel
nig_pool_7nfe <- do.call("rbind", list(nig_2010_sec9, nig_2012_sec9, nig_2015_sec9))
rm(nig_2010_sec9, nig_2012_sec9, nig_2015_sec9, assets, gender_2010, 
   gender_2012, gender_2015)

# Household geovariables -------------------------------------------------------

nig_2010_hh_geo <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2010", "Geodata", "NGA_HouseholdGeovariables_Y1.dta"), 
  generate.factors = F, convert.factors = F) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  transmute(
    hhid = hhid,
    year = 2010,
    dist_road = dist_road,
    dist_mkt = dist_market,
    dist_popcenter = dist_popcenter,
    dist_admctr = dist_admctr,
    pct_agr = fsrad3_agpct,
    latitude = lat_dd_mod,
    longitude = lon_dd_mod)


nig_2012_hh_geo <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2012", "Geodata Wave 2", "NGA_HouseholdGeovars_Y2.dta"), 
  generate.factors = F, convert.factors = F) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  transmute(
    hhid = hhid,
    year = 2012,
    dist_road = dist_road2,
    dist_mkt = dist_market,
    dist_popcenter = dist_popcenter2,
    dist_admctr = dist_admctr,
    pct_agr = fsrad3_agpct,
    latitude = LAT_DD_MOD,
    longitude = LON_DD_MOD)


nig_2015_hh_geo <- readstata13::read.dta13(
  here::here("Data", "raw", "lsms", "Nigeria", "2015", "NGA_HouseholdGeovars_Y3.dta"), 
  generate.factors = F, convert.factors = F) %>% 
  mutate(admin1 = zone, 
         admin2 = state, 
         admin3 = lga, 
         rural = sector, 
         ea = paste0(admin1, admin2, admin3, ea), 
         hhid = hhid
  ) %>% 
  transmute(
    hhid = hhid,
    year = 2015,
    dist_road = dist_road2,
    dist_mkt = dist_market,
    dist_popcenter = dist_popcenter2,
    dist_admctr = dist_admctr,
    pct_agr = fsrad3_agpct,
    latitude = LAT_DD_MOD,
    longitude = LON_DD_MOD)

# Cross-section
nig_pool_8geo <- do.call("rbind", list(nig_2010_hh_geo, nig_2012_hh_geo,
                                 nig_2015_hh_geo))
rm(nig_2010_hh_geo, nig_2012_hh_geo,nig_2015_hh_geo)

# HOUSEHOLD LONGITUDINAL DATASET -----------------------------------------------

nig_hh_panel <- list(nig_pool_2dem, nig_pool_1admin, nig_pool_3educ,
                     nig_pool_4emp, nig_pool_5asset, nig_pool_6elec,
                     nig_pool_7nfe, nig_pool_8geo) %>% 
  reduce(left_join) %>% 
  ungroup() %>% 
  # Remove households were lon-lat or rurality changes between first and last wave
  group_by(ea) %>% 
  filter(longitude == median(longitude) & latitude == median(latitude),
         rural == median(rural))

# Calculate final variables and summarise
nig_hh_panel <- nig_hh_panel %>% 
  # NFE NA values simply artefact of joining (see nfe tibble rows)
  mutate(across(matches("nfe"), ~ifelse(is.na(.),0,.))) %>% 
  # Set number of wmn variables to NA if all men (removing incorrect 0s
  mutate(across(matches("wmn"), ~ifelse(hh_avgmale == 1,NA,.))) %>% 
  group_by(year, ea) %>%
  # if at least 50% of households state that they or the community has grid, we assume the community has grid
  mutate(com_grid = ifelse(mean(com_grid == 1 | el_grid == 1, na.rm = T) >= 0.5, 1, 0)) %>% 
  ungroup() %>% 
  select(year, rural, admin1, admin2, admin3, ea, hhid, com_grid, matches("el"),  matches("hh_emp"), 
         matches("nfe"), everything()) %>% 
  ungroup()

saveRDS(nig_hh_panel, here::here("_local", "panels_identified", "article", "nigeria_hhpanel.rds"))
