# Check, not in run_all.R: how often household employment counts exceed the household adult
# count in the article panels (REPLICATION.md, item 1). Prints to the console.
# Reads:  Data/raw/panels/{ethiopia,nigeria}_hhpanel.rds (or PANEL_DIR).
# Run from the archive root: Rscript Code/checks/check_employment_vs_household_size.R
# (project library: renv, activated by .Rprofile)
suppressMessages(library(dplyr))
for (cty in c("ethiopia", "nigeria")) {
  p <- readRDS(file.path(Sys.getenv("PANEL_DIR", "Data/raw/panels"), paste0(cty, "_hhpanel.rds")))
  cat("\n==", cty, nrow(p), "rows\n")
  print(names(p))
  s <- p %>% mutate(adults = hh_men + hh_wmn) %>%
    group_by(year) %>%
    summarise(n = n(), mean_size = mean(hh_size, na.rm = TRUE), mean_adults_sec4 = mean(adults, na.rm = TRUE),
              mean_emp = mean(hh_emp, na.rm = TRUE),
              share_emp_gt_size = mean(hh_emp > hh_size, na.rm = TRUE),
              share_adults_gt_size = mean(adults > hh_size, na.rm = TRUE),
              max_ratio = max(hh_emp / pmax(hh_size, 1), na.rm = TRUE))
  print(as.data.frame(s))
}
