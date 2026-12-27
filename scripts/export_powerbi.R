# Power BI exports. Run from the repo root: Rscript scripts/export_powerbi.R
suppressPackageStartupMessages({ library(sf); library(dplyr); library(readr); library(rmapshaper) })
stopifnot(dir.exists("data/processed"))

out_dir <- "data/processed/powerbi"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

export_boundaries <- function(name) {
  x <- st_read(sprintf("data/processed/asal_%s.gpkg", name), quiet = TRUE) %>%
    st_transform(4326) %>%
    ms_simplify(keep = 0.2, keep_shapes = TRUE) %>%  # topology-aware: neighbours keep shared borders
    st_make_valid()
  stopifnot(all(st_is_valid(x)), !any(st_is_empty(x)))
  file <- file.path(out_dir, sprintf("asal_%s_4326.geojson", name))
  st_write(x, file, delete_dsn = TRUE, quiet = TRUE,
           layer_options = c("RFC7946=YES", "COORDINATE_PRECISION=5"))  # ~1 m precision
  cat(sprintf("%s: %d features, %.0f KB\n", file, nrow(x), file.size(file) / 1024))
}
invisible(lapply(c("subcounties", "counties"), export_boundaries))

# Priority sites as a flat table for a Power BI map visual
sites <- st_read("data/processed/asal_priority_sites.gpkg", quiet = TRUE) %>% st_transform(4326) %>% arrange(rank)
xy <- st_coordinates(sites)
sites %>%
  st_drop_geometry() %>%
  transmute(rank, site = paste("Post", rank), county, subcounty,
            lat = round(xy[, "Y"], 6), lon = round(xy[, "X"], 6),
            nearest_hq, km_to_nearest_hq,
            lu_newly_covered = round(lu_new), people_newly_covered = round(people_new),
            cum_pct_lu_within_15km = round(cum_pct_lu, 1), cum_pct_pop_within_15km = round(cum_pct_pop, 1)) %>%
  write_csv("outputs/tables/04_priority_sites_pbi.csv")
cat("outputs/tables/04_priority_sites_pbi.csv:", nrow(sites), "rows\n")
