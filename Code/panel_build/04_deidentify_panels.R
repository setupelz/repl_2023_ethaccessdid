# Panel build step 4: de-identified copies of the article panels and the corrected Ethiopia panel.
#
# Removed: latitude, longitude (LSMS public "modified" EA coordinates) and admin1,
# admin2, admin3 (region, zone/state, woreda/LGA codes). No analysis script reads them.
# Recoded: hhid, ea and indiv are replaced by integer codes that keep the sort order
# of the original values, so as.factor() orderings, did's unit ordering and therefore
# the bootstrap draws are unchanged. In the 2023 Nigeria files `ea` is itself a
# coordinate string ("lat_lon"); it is replaced the same way. Codes are assigned over
# the union of the household and individual files of a country, so the files still join.
# Character ids become zero-padded strings (same lexical order); numeric ids become integers.
#
# Outputs:
#   Data/raw/panels/                  de-identified panels behind the published paper (shipped)
#   Data/processed/panels_updated/  de-identified corrected Ethiopia panel (shipped)
# Run from the working-copy root: Rscript Code/panel_build/04_deidentify_panels.R
# (project library: renv, activated by .Rprofile)
suppressMessages(library(dplyr))

drop_cols <- c("latitude", "longitude", "admin1", "admin2", "admin3")

recode_map <- function(values) {
  u <- sort(unique(values))            # same order as levels(as.factor(values))
  stopifnot(identical(u, levels(as.factor(values))) || is.numeric(values))
  if (is.numeric(values)) setNames(seq_along(u), as.character(u))
  else setNames(sprintf(paste0("%0", nchar(length(u)), "d"), seq_along(u)), u)
}

deid_set <- function(in_files, out_dir) {
  dfs <- lapply(in_files, readRDS)
  maps <- list()
  for (v in c("hhid", "ea", "indiv")) {
    vals <- unlist(lapply(dfs, function(d) if (v %in% names(d)) d[[v]]))
    if (length(vals)) maps[[v]] <- recode_map(if (is.numeric(vals)) vals else as.character(vals))
  }
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  for (i in seq_along(dfs)) {
    d <- dfs[[i]]
    for (v in names(maps)) if (v %in% names(d)) {
      new <- unname(maps[[v]][as.character(d[[v]])])
      stopifnot(!anyNA(new[!is.na(d[[v]])]))
      d[[v]] <- if (is.numeric(d[[v]])) as.numeric(new) else new
    }
    d <- d[, setdiff(names(d), drop_cols)]
    out <- file.path(out_dir, basename(in_files[i]))
    saveRDS(d, out)
    cat(sprintf("%-45s -> %s  (%d rows; dropped: %s)\n", in_files[i], out, nrow(d),
                paste(intersect(drop_cols, names(dfs[[i]])), collapse = ", ")))
  }
}

deid_set("_local/panels_identified/article/ethiopia_hhpanel.rds", "Data/raw/panels")
deid_set("_local/panels_identified/article/nigeria_hhpanel.rds", "Data/raw/panels")
deid_set("_local/panels_identified/article_updated/ethiopia_hhpanel.rds", "Data/processed/panels_updated")
