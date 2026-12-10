# Check, not in run_all.R: how the bootstrap intervals move with the seed (REPLICATION.md, items 2, 7 and 11).
# Runs Code/03_estimate_nigeria.R and Code/04_estimate_ethiopia.R on the article panels under seeds 1 to 10
# and 20221125 (the run_all.R seed), and compares them with the ATT files deposited on Dataverse 2.0.
# Reads:  Data/raw/panels/, Data/raw/published/att_deposited/*.csv. Writes: Data/processed/checks/seeds/<seed>/.
# Run from the archive root: Rscript Code/checks/check_bootstrap_seeds.R   (about 15 minutes; existing runs are reused)
# Prints, per main-figure row, the standard-error range and the number of runs in which the 95% interval excludes zero.
seeds <- c(1:10, 20221125L)
rscript <- file.path(R.home("bin"), "Rscript")
root <- normalizePath(".")
files <- c("nig_nfeoutcomes.csv", "nig_empoutcomes.csv", "eth_nfeoutcomes.csv", "eth_empoutcomes.csv")

for (s in seeds) {
  out <- file.path(root, "Data", "processed", "checks", "seeds", s)
  if (all(file.exists(file.path(out, "Tables", "Annex", files)))) next
  for (script in c("Code/03_estimate_nigeria.R", "Code/04_estimate_ethiopia.R")) {
    cat("seed", s, script, "\n")
    Sys.setenv(PANEL_DIR = file.path(root, "Data", "raw", "panels"), OUT_DIR = out)
    code <- sprintf("set.seed(%d); source(%s, echo = FALSE)", s, deparse(script))
    log <- file.path(out, paste0(sub("[.]R$", "", basename(script)), ".log"))
    dir.create(out, recursive = TRUE, showWarnings = FALSE)
    if (system2(rscript, c("-e", shQuote(code)), stdout = log, stderr = log) != 0) stop(script, " failed; see ", log)
  }
}

read_run <- function(dir, run) {
  do.call(rbind, lapply(files, function(f) {
    d <- read.csv(file.path(dir, f), fileEncoding = "UTF-8-BOM")
    data.frame(country = substr(f, 1, 3), treatment = d$treatment, outcome = d$model, covs = d$covs,
               group = d$group, estimate = d$estimate, se = d$std.error,
               sig = d$conf.low > 0 | d$conf.high < 0, run = run)
  }))
}
runs <- c(lapply(seeds, function(s) read_run(file.path("Data", "processed", "checks", "seeds", s, "Tables", "Annex"), s)),
          list(read_run(file.path("Data", "raw", "published", "att_deposited"), "deposit")))
all <- do.call(rbind, runs)
key <- with(all, paste(country, treatment, outcome, covs, group, sep = " | "))
cat("runs:", length(runs), "(", length(seeds), "seeds + deposit )\n\n")

s <- do.call(rbind, lapply(split(all, key), function(d)
  data.frame(country = d$country[1], treatment = d$treatment[1], outcome = d$outcome[1], covs = d$covs[1],
             group = d$group[1], estimate = d$estimate[d$run == 20221125], se_min = min(d$se), se_max = max(d$se),
             n_sig = sum(d$sig), n = nrow(d))))
main <- subset(s, group == "Average" & covs == "DRDiD - vill & hh covs.")
cat("Main-figure rows (Average, village and household covariates):\n")
print(transform(main[, c("country", "treatment", "outcome", "estimate", "se_min", "se_max", "n_sig", "n")],
                estimate = round(estimate, 3), se_min = round(se_min, 3), se_max = round(se_max, 3)), row.names = FALSE)
cat("\nAll rows:", nrow(s), "; rows whose 95% significance depends on the seed:", sum(s$n_sig > 0 & s$n_sig < s$n), "\n")
cat("Largest standard-error spread across runs (max / min - 1): all rows", sprintf("%.0f%%,", 100 * max(s$se_max / s$se_min - 1)),
    "main-figure rows", sprintf("%.0f%%", 100 * max(main$se_max / main$se_min - 1)), "\n")
