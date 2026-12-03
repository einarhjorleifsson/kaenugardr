# release/sites.R — the released table: the sites of the north-east Atlantic and the Mediterranean.
#
# Input:  built/sites.parquet (build/landing_site.R, numbered by the ledger)
#         raw/fao/FAO_AREAS_NOCOASTLINE.geojson (FAO's statistical areas, not cut at the coast)
# Output: release/sites.parquet, the one table a release carries
#         built/check/release_cut.csv, every site of the build counted in or out, by sea and reason
#
# The region: FAO major areas 27 (north-east Atlantic, with the Baltic and the Azores) and 37 (Mediterranean and
# Black Sea) whole, and division 34.1.2 (Madeira and the Canaries). A site is in by the sea it lies on: the area it
# lies in, or the nearest one (an inland site). The Caspian is no FAO area, so it stands beside them as a sea of its
# own, out of the region (the maintainer, 2026-12-03): a site nearer to it than to any FAO area is left out. Nothing
# else is cut: every basis, inland sites too.

suppressPackageStartupMessages({library(sf); library(dplyr)})
source("R/paths.R"); source("R/write.R")
sf_use_s2(TRUE)

IN_MAJOR <- c("27", "37")
IN_DIVISION <- "34.1.2"

# The sites and the areas -------------------------------------------------------
f_sites <- file.path(kg_built(), "sites.parquet")
f_fao   <- file.path(kg_raw(), "fao", "FAO_AREAS_NOCOASTLINE.geojson")
sites <- kg_read_sf(f_sites)
stopifnot(!anyNA(sites$pid), !anyDuplicated(sites$pid))
fao <- st_make_valid(st_read(f_fao, quiet = TRUE))
major <- fao[fao$F_LEVEL == "MAJOR", c("F_CODE")]
isl   <- fao[fao$F_CODE == IN_DIVISION, c("F_CODE")]
stopifnot(nrow(major) == 19, nrow(isl) == 1)

# The Caspian: what Natural Earth's land leaves open inside a box around it. The box holds no other sea.
land <- rnaturalearth::ne_countries(scale = 10, returnclass = "sf")
box  <- st_as_sfc(st_bbox(c(xmin = 46, ymin = 36, xmax = 55, ymax = 48), crs = 4326))
sf_use_s2(FALSE)
caspian <- suppressWarnings(suppressMessages(st_difference(box, st_union(st_make_valid(st_crop(st_geometry(land), box))))))
sf_use_s2(TRUE)
major <- rbind(major, st_sf(F_CODE = "Caspian", geometry = st_make_valid(caspian)))

# The sea each site lies on -----------------------------------------------------
pt <- suppressWarnings(st_centroid(st_geometry(sites)))
i  <- st_nearest_feature(pt, major)
sites$fao_area <- major$F_CODE[i]
sites$d_fao_km <- round(as.numeric(st_distance(pt, major[i, ], by_element = TRUE)) / 1000, 1)
in_isl <- lengths(st_intersects(pt, isl)) > 0
sites$fao_area[in_isl] <- IN_DIVISION

sites$released <- sites$fao_area %in% c(IN_MAJOR, IN_DIVISION)

# The cut as an account ---------------------------------------------------------
acc <- st_drop_geometry(sites) |>
  count(released, fao_area, basis, inland = d_fao_km > 0, name = "sites") |>
  arrange(desc(released), fao_area, basis)
stopifnot(sum(acc$sites) == nrow(sites))
write.csv(acc, file.path(kg_built(), "check", "release_cut.csv"), row.names = FALSE)

# The table ---------------------------------------------------------------------
out <- sites[sites$released, setdiff(names(sites), "released")]
out <- out[order(out$pid), ]
dir.create(file.path(kg_root(), "release"), showWarnings = FALSE)
kg_write(out, file.path(kg_root(), "release", "sites.parquet"), inputs = c(f_sites, f_fao), script = "release/sites.R")

message("release/sites.R: ", nrow(out), " of ", nrow(sites), " sites released")
print(as.data.frame(st_drop_geometry(sites) |> count(released, fao_area, name = "sites")))
print(as.data.frame(st_drop_geometry(out) |> count(basis, name = "sites")))
print(quantile(out$d_fao_km[out$d_fao_km > 0], c(.5, .9, .99, 1)))
