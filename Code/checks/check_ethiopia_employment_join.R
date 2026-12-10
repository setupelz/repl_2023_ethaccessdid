# Check, not in run_all.R: tests the structure of the Ethiopia employment-count error in the
# article panel (REPLICATION.md, item 1). If employment rows were joined to every household member
# on hhid and filtered on the member's age, then hh_emp = (employed people) x (adult members), and
# the sex split takes the member's sex, not the worker's. Prints to the console.
# Reads:  Data/raw/panels/ethiopia_hhpanel.rds; the comparison with the Dataverse 3.0 individual
#         panel also needs _local/panels_identified/update/ (not shipped; it links ids by admin codes).
# Run from the archive root: Rscript Code/checks/check_ethiopia_employment_join.R
# (project library: renv, activated by .Rprofile)
suppressMessages(library(dplyr))
e <- readRDS("Data/raw/panels/ethiopia_hhpanel.rds") %>% filter(!is.na(hh_emp), hh_size > 0)
cat("household-waves:", nrow(e), "\n")
cat("share hh_emp divisible by hh_size:", round(mean(e$hh_emp %% e$hh_size == 0), 3), "\n")
cat("share hh_emp_men + hh_emp_wmn == hh_emp:", round(mean(e$hh_emp_men + e$hh_emp_wmn == e$hh_emp, na.rm = TRUE), 3), "\n")
# implied employed persons k = hh_emp / hh_size; then hh_emp_wmn should be k x adult women
e <- e %>% mutate(k = hh_emp / hh_size, adult_wmn = round(hh_size * (1 - hh_avgmale)))
cat("share hh_emp_wmn == k x adult women:", round(mean(abs(e$hh_emp_wmn - e$k * e$adult_wmn) < 1e-6, na.rm = TRUE), 3), "\n")
if (!dir.exists("_local/panels_identified/update")) quit(save = "no")
e <- readRDS("_local/panels_identified/article/ethiopia_hhpanel.rds") %>% filter(!is.na(hh_emp), hh_size > 0) %>%
  mutate(k = hh_emp / hh_size)
key <- readRDS("_local/panels_identified/update/ethiopia_hhpanel.rds") %>% distinct(hhid, admin1, admin2, admin3)
ind <- readRDS("_local/panels_identified/update/ethiopia_indivpanel.rds") %>% select(-admin1, -admin2, -admin3) %>% left_join(key, by = "hhid") %>%
  mutate(hhid = paste0(admin1, admin2, admin3, hhid)) %>% group_by(hhid, year) %>%
  summarise(emp3 = sum(emp, na.rm = TRUE), .groups = "drop")
j <- inner_join(e, ind, by = c("hhid", "year"))
cat("matched:", nrow(j), " share k == v3 employed adults:", round(mean(abs(j$k - j$emp3) < 1e-6), 3),
    " share k >= v3:", round(mean(j$k >= j$emp3 - 1e-6), 3), " mean k:", round(mean(j$k), 3), " mean v3:", round(mean(j$emp3), 3), "\n")
