# Step 0: download check for the raw World Bank LSMS-ISA files, which may not be redistributed.
# They are needed to count the households surveyed (Code/01_count_surveyed_households.R, the
# 3,466 and 3,356 of Section 3.1) and to rebuild the panels (Code/panel_build/).
# Reads:  Data/raw/lsms_manifest.csv and the downloaded files in Data/raw/lsms/. Writes nothing.
#
# 1. Register (free) and log in at https://microdata.worldbank.org. Each study asks you
#    to accept its public-use terms before the first download.
# 2. For each study below, open its "Get Microdata" page and download the Stata files:
#      catalog 2053  ETH_2011_ERSS_v03_M     Ethiopia Rural Socioeconomic Survey 2011-2012
#      catalog 2247  ETH_2013_ESS_v04_M      Ethiopia Socioeconomic Survey 2013-2014
#      catalog 2783  ETH_2015_ESS_v03_M      Ethiopia Socioeconomic Survey 2015-2016
#      catalog 1002  NGA_2010_GHSP-W1_v03_M  Nigeria General Household Survey-Panel 2010-2011
#      catalog 1952  NGA_2012_GHSP-W2_v02_M  Nigeria General Household Survey-Panel 2012-2013
#      catalog 2734  NGA_2015_GHSP-W3_v02_M  Nigeria General Household Survey-Panel 2015-2016
#    (https://microdata.worldbank.org/index.php/catalog/<id>/get-microdata).
#    Ethiopia: the 16 files of waves 1 and 2 are byte-identical to the 2022 copies. In
#    wave 3 (re-released as ETH_2015_ESS_v03_M) the 8 files have the same cases, variables
#    and values, except the free-text column s2q11_others of sect2_hh_w3.dta (11
#    households), which no script reads. So the current Ethiopia
#    release gives the panels the same inputs as the 2022 copies.
#    Nigeria: the releases (wave 1 version 02, November 2013; waves 2 and 3 version 02,
#    January 2019) predate the 2022 work; their three cover files match the 2022 copies in
#    cases and variables (the other Nigeria files were not compared). Older releases are
#    not offered for download.
# 3. Unpack the .dta files named in Data/raw/lsms_manifest.csv (column path) into Data/raw/lsms/.
# 4. Run this check. It reports each file as found or MISSING and compares its size and
#    md5, where recorded, with the copy used in 2022 (bytes_2022, md5_2022) and with the
#    current release checked above (bytes_current, md5_current). It stops if any file is
#    missing. A file that matches neither is a warning: the World Bank may have changed
#    the release again.
#
# Usage, from the archive root:
#   Rscript Code/00_check_lsms_downloads.R          all 48 files (needed to rebuild the panels)
#   Rscript Code/00_check_lsms_downloads.R counts   only the two wave-1 cover files the counts need
#
# Rebuild chain for the panels (not run from raw files in this archive; only the two counts were):
#   1. this check;
#   2. Code/panel_build/01_prepare_ethiopia_panel.R and 02_prepare_nigeria_panel.R, which write
#      the panels with the LSMS EA coordinates and admin codes to _local/panels_identified/article/.
#      They load packages with pacman::p_load; srvyr and WDI are not in renv.lock, so p_load
#      installs current versions;
#   3. Code/panel_build/03_correct_ethiopia_employment.R (also needs the Dataverse 3.0 Ethiopia
#      panels in _local/panels_identified/update/; writes _local/panels_identified/article_updated/);
#   4. Code/panel_build/04_deidentify_panels.R, which writes Data/raw/panels/ and
#      Data/processed/panels_updated/;
#   5. Rscript run_all.R.
args <- commandArgs(trailingOnly = TRUE)
only_counts <- length(args) && args[1] == "counts"
man <- read.csv(file.path("Data", "raw", "lsms_manifest.csv"), colClasses = "character")
if (only_counts) man <- man[basename(man$path) %in% c("sect_cover_hh_w1.dta", "secta_harvestw1.dta"), ]
f <- file.path("Data", "raw", "lsms", man$path)
present <- file.exists(f)
sz <- ifelse(present, file.size(f), NA)
h <- ifelse(present, unname(tools::md5sum(f)), "")
same <- function(bytes, md5)
  nzchar(bytes) & sz == suppressWarnings(as.numeric(bytes)) & (!nzchar(md5) | h == md5)
status <- ifelse(!present, "MISSING",
          ifelse(same(man$bytes_2022, man$md5_2022), "found",
          ifelse(same(man$bytes_current, man$md5_current), "current", "DIFFERS")))
cat(sprintf("%-8s %-24s %s\n", status, man$reference_id, f), sep = "")
# "found": the 2022 copy; "current": the checked current release (header, step 2).
if (any(status == "DIFFERS"))
  warning(sum(status == "DIFFERS"), " file(s) match neither the 2022 copies nor the checked current release.")
if (!all(present)) {
  miss <- unique(man[!present, c("reference_id", "get_microdata_url")])
  stop(sum(!present), " of ", nrow(man), " raw LSMS files are missing. Download from:\n",
       paste(" ", miss$reference_id, miss$get_microdata_url, collapse = "\n"),
       "\n(see the header of this script).")
}
cat("All", nrow(man), "raw files found.\n")
