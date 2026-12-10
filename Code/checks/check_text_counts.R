# Check, not in run_all.R: in-text counts and the footnote on households without male or
# female adults (REPLICATION.md, item 6). Prints to the console.
# Reads:  Data/raw/panels/{ethiopia,nigeria}_hhpanel.rds.
# Run from the archive root: Rscript Code/checks/check_text_counts.R
# (project library: renv, activated by .Rprofile)
suppressMessages(library(dplyr))
e <- readRDS("Data/raw/panels/ethiopia_hhpanel.rds"); n <- readRDS("Data/raw/panels/nigeria_hhpanel.rds")
cat("Ethiopia rural households 2011 in panel file:", sum(e$year == 2011 & e$rural == 1), "\n")
cat("Nigeria rural households 2010 in panel file:", sum(n$year == 2010 & n$rural == 1), "\n")
for (d in list(e, n)) {
  cat("hh_wmn==0 rows:", sum(d$hh_wmn == 0, na.rm = TRUE), " of which hh_emp_wmn NA:", sum(d$hh_wmn == 0 & is.na(d$hh_emp_wmn), na.rm = TRUE),
      "| hh_men==0 rows:", sum(d$hh_men == 0, na.rm = TRUE), " of which hh_emp_men NA:", sum(d$hh_men == 0 & is.na(d$hh_emp_men), na.rm = TRUE), "\n")
  cat("max nfe_tot:", max(d$nfe_tot, na.rm = TRUE), " share nfe_tot>1:", round(mean(d$nfe_tot > 1, na.rm = TRUE), 3), "\n")
}
