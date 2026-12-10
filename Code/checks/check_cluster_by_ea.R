# Check, not in run_all.R: Nigeria standard errors clustered by baseline enumeration area (REPLICATION.md, item 8).
# Runs a copy of Code/03_estimate_nigeria.R, patched in memory, under seeds 20221125, 1, 2 and 3. The patch fixes each
# household's eaid to its baseline (2010) enumeration area and passes clustervars = "eaid" to every att_gt() call.
# Reads:  Data/raw/panels/nigeria_hhpanel.rds, Data/processed/checks/seeds/20221125/ (if present; else runs it unclustered).
# Writes: Data/processed/checks/cluster_ea/<seed>/. Run from the archive root: Rscript Code/checks/check_cluster_by_ea.R
# Prints treated enumeration areas per cohort, and the main Nigeria employment rows with and without EA clustering.
seeds <- c(20221125L, 1L, 2L, 3L)
rscript <- file.path(R.home("bin"), "Rscript")
root <- normalizePath(".")
base <- file.path(root, "Data", "processed", "checks", "cluster_ea")
dir.create(base, recursive = TRUE, showWarnings = FALSE)

src <- readLines("Code/03_estimate_nigeria.R")
patch <- function(pattern, replacement, n) {
  hit <- grep(pattern, src, fixed = TRUE)
  if (length(hit) != n) stop("expected ", n, " lines matching: ", pattern)
  src[hit] <<- sub(pattern, replacement, src[hit], fixed = TRUE)
}
patch("eaid = as.numeric(as.factor(ea))) %>% ",
      "eaid = as.numeric(as.factor(ea))) %>% group_by(hhid) %>% mutate(eaid = eaid[which.min(year)]) %>% ungroup() %>% ", 2)
patch("data = nig_hh_did_df,", "data = nig_hh_did_df, clustervars = \"eaid\",", 3)
patch("data = nig_comm_did_df,", "data = nig_comm_did_df, clustervars = \"eaid\",", 3)
counts <- c(
  "for (nm in c('nig_hh_did_df', 'nig_comm_did_df')) {",
  "  d <- get(nm) %>% filter(year == 2010)",
  "  cat('EA_COUNTS', nm, '\\n'); print(d %>% group_by(treatmentgroup) %>% summarise(households = n(), EAs = n_distinct(eaid)) %>% as.data.frame())",
  "}")
script <- file.path(base, "nig_cluster_ea.R")
writeLines(c(src, counts), script)

for (s in seeds) {
  out <- file.path(base, s)
  log <- file.path(base, paste0("seed_", s, ".log"))
  if (file.exists(file.path(out, "Tables", "Annex", "nig_empoutcomes.csv")) && file.exists(log)) next
  cat("seed", s, "\n")
  Sys.setenv(PANEL_DIR = file.path(root, "Data", "raw", "panels"), OUT_DIR = out)
  code <- sprintf("set.seed(%d); source(%s, echo = FALSE)", s, deparse(script))
  if (system2(rscript, c("-e", shQuote(code)), stdout = log, stderr = log) != 0) stop("seed ", s, " failed; see ", log)
}

lg <- readLines(file.path(base, paste0("seed_", seeds[1], ".log")))
i <- grep("treatmentgroup households EAs", lg, fixed = TRUE)
cat("Baseline households and enumeration areas by treatment cohort (0 = never treated):\n")
for (k in seq_along(i)) cat(c("household treatment", "community treatment")[k], lg[i[k]:(i[k] + 4)], sep = "\n")

rows <- function(f, run, all = FALSE) {
  d <- read.csv(f, fileEncoding = "UTF-8-BOM")
  d <- d[d$group == "Average" & d$covs == "DRDiD - vill & hh covs." & (all | d$model %in% c("hh_emp", "hh_emp_farm")), ]
  data.frame(run = run, treatment = d$treatment, outcome = d$model, estimate = round(d$estimate, 3),
             se = d$std.error, ci = sprintf("[%.3f, %.3f]", d$conf.low, d$conf.high),
             sig = d$conf.low > 0 | d$conf.high < 0)
}
pub_file <- file.path(root, "Data", "processed", "checks", "seeds", "20221125", "Tables", "Annex", "nig_empoutcomes.csv")
if (!file.exists(pub_file)) pub_file <- file.path(root, "Data", "processed", "run_published", "Tables", "Annex", "nig_empoutcomes.csv")
pub <- rows(pub_file, "household clustering, seed 20221125")
cl <- do.call(rbind, lapply(seeds, function(s) rows(file.path(base, s, "Tables", "Annex", "nig_empoutcomes.csv"), s)))
cat("\nPublished clustering (household):\n"); print(pub[, -1], row.names = FALSE)
cat("\nClustered by baseline enumeration area, per seed:\n"); print(cl[, c("run", "treatment", "outcome", "estimate", "ci", "sig")], row.names = FALSE)
cl_all <- do.call(rbind, lapply(seeds, function(s) rows(file.path(base, s, "Tables", "Annex", "nig_empoutcomes.csv"), s, all = TRUE)))
m <- merge(aggregate(se ~ treatment + outcome, cl_all, mean), rows(pub_file, "pub", all = TRUE)[, c("treatment", "outcome", "se")],
           by = c("treatment", "outcome"), suffixes = c("_ea", "_hh"))
cat("\nMean EA-clustered SE / household-clustered SE, all nine employment outcomes:\n")
print(transform(m, ratio = round(se_ea / se_hh, 2))[, c("treatment", "outcome", "ratio")], row.names = FALSE)
