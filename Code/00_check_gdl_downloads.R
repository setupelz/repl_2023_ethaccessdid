# Step 0: download check for the Global Data Lab files that Fig. 1 is drawn from
# (Code/02_draw_fig1_background.R). The Global Data Lab terms of use do not allow passing its
# data on to other parties, so the archive does not ship them.
# Reads:  Data/raw/gdl_manifest.csv and the downloaded files in Data/raw/gdl/. Writes nothing.
#
# The 13 files are the Global Data Lab Area Database version 4.0 (15 February 2021) as
# exported on 19 April 2022, one csv per indicator, for Ethiopia and Nigeria, 2006 to 2015.
# Each has the header
#   Country,ISO_Code,Level,GDLCODE,Region,"2006","2007",...,"2015"
# and six rows: Ethiopia and Nigeria, each at the National level (Region "Total") and the
# Urb/rur level (Region "Urban" and "Rural"). urb.csv has only the two National rows.
# Fig. 1 takes the variable from the file name, so the files must be named as below (labels as
# in Fig. 1; the two non-farm files per sex are summed there):
#   educ.csv            average years of education (adults)
#   elec.csv            electrification rate (%)
#   emp_agg_men.csv     share of men farm employed (%)
#   emp_agg_wmn.csv     share of women farm employed (%)
#   emp_lownf_men.csv   share of men non-farm employed (%), first part
#   emp_uppnf_men.csv   share of men non-farm employed (%), second part
#   emp_lownf_wmn.csv   share of women non-farm employed (%), first part
#   emp_uppnf_wmn.csv   share of women non-farm employed (%), second part
#   fert.csv            total fertility rate
#   iwi.csv             International Wealth Index
#   patr.csv            patrilocality index
#   pop.csv             total population (millions)
#   urb.csv             urban population share (%)
#
# How to obtain them (checked December 2026):
# 1. The per-indicator table export used in 2022 is no longer offered: since March 2025 the
#    Area Database has been replaced on the website by themed datasets, which are later
#    versions. Version 4.0 is offered only as the whole database, from
#    https://globaldatalab.org/areadata/archive/ ("Version 4.0, 15 February 2021", data file
#    GDL-AreaData400.csv), after a free registration and login at https://globaldatalab.org.
#    No scripted download is available.
# 2. From that file, keep Ethiopia and Nigeria, the national and urban/rural rows and the years
#    2006 to 2015 of the 13 indicators above, and save one csv per indicator in the layout
#    above into Data/raw/gdl/. Nobody has checked that this reproduces the 2022 export byte
#    for byte; the check below says whether it does. Alternatively, ask Global Data Lab
#    (https://globaldatalab.org/contact/) for the April 2022 export of version 4.0.
# 3. Run this check: Rscript Code/00_check_gdl_downloads.R
#    It reports each file as found (same size and md5 as the 2022 export in
#    Data/raw/gdl_manifest.csv), DIFFERS or MISSING. It stops if any file is missing or if
#    Data/raw/gdl/ holds other files (Fig. 1 reads every file there). A file that differs is a
#    warning: Fig. 1 is then drawn from other numbers than the published figure.
man <- read.csv(file.path("Data", "raw", "gdl_manifest.csv"), colClasses = "character")
dir <- file.path("Data", "raw", "gdl")
f <- file.path(dir, man$file)
present <- file.exists(f)
sz <- ifelse(present, file.size(f), NA)
h <- ifelse(present, unname(tools::md5sum(f)), "")
status <- ifelse(!present, "MISSING",
          ifelse(sz == as.numeric(man$bytes) & h == man$md5, "found", "DIFFERS"))
cat(sprintf("%-8s %s\n", status, f), sep = "")
extra <- setdiff(list.files(dir), man$file)
if (length(extra))
  stop("Data/raw/gdl/ holds files not in Data/raw/gdl_manifest.csv, which Fig. 1 would read: ",
       paste(extra, collapse = ", "), ". Remove or rename them.")
if (!all(present))
  stop(sum(!present), " of ", nrow(man), " Global Data Lab files are missing from Data/raw/gdl/. ",
       "Download them as described in the header of Code/00_check_gdl_downloads.R ",
       "(Area Database version 4.0, https://globaldatalab.org/areadata/archive/, free login).")
if (any(status == "DIFFERS"))
  warning(sum(status == "DIFFERS"), " file(s) differ from the 19 April 2022 export (Data/raw/gdl_manifest.csv).")
cat("All", nrow(man), "Global Data Lab files found.\n")
