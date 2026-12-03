# landing_site_feature.R — every feature of every list, one row each, in one standard table.
#
# Input:  raw/iceland/ports_iceland_faroe.gpkg    iceland: the harbours of Iceland and the Faroes, reviewed
#         raw/havnepolygoner3.gpkg              denmark: DTU Aqua's harbour polygons (supplied)
#         raw/latvia/harbours.shp              latvia: circles with a size class and a UN/LOCODE (supplied)
#         raw/ports_emodnet.gpkg                EMODnet's port locations (fetch/emodnet.R)
#         raw/ports_osm.gpkg                    OSM's harbour=* features, worldwide (an earlier fetch, kept as it is)
#         raw/ports_osm_20261114.gpkg           OSM's five port tags, Greenland to the Mediterranean (fetch/osm.R)
#         raw/landings_osm_20261114.gpkg        OSM's small landings (fetch/osm_landing.R)
#         raw/ports_vmstools.gpkg               vmstools 0.77's harbours (fetch/vmstools.R)
#         raw/ports_giscoR.gpkg                 GISCO's ports (fetch/gisco.R)
#         raw/portugal/landings_portos.xlsx  portugal: Portuguese landing sites (supplied)
#         raw/unlocode.parquet                  UN/LOCODE's port-function locations (fetch/unlocode.R)
# Output: staging/landing_site_feature.gpkg     one row per raw feature
# Run from the repository's root: Rscript build/landing_site_feature.R
#
# Nothing is dropped: an unnamed OSM feature, a UN/LOCODE row or a portugal row with no position each keep a row, and
# build/landing_site.R places every row in one outcome. A geometry is kept as drawn; one that GEOS finds invalid is
# repaired with st_make_valid() and flagged `repaired`, and one beyond the globe's range is kept as given with
# `has_pos` FALSE and `pos_out_of_range` TRUE.
#
# The countries and the coast are Natural Earth's 10 m (rnaturalearthhires): `iso_geo` is the country a feature lies
# in, else the nearest, `on_land` and `d_coast_km` describe a feature and judge nothing (islands are missing at 10 m,
# and river and lake ports lie far inland).
#
# OSM's small landings are a list of their own, `osm_landing`, keyed as OSM's port tags are (the geometry type and the
# OSM id): slipways, piers, quays, seamark small-craft facilities and moorings, and breakwaters and groynes as context.
# `kind` holds their tags. An object that also carries a port tag is in both lists, under the same key.
#
# Global Fishing Watch's named anchorages are not read: their terms (non-commercial) do not fit a table passed on with
# OpenStreetMap's (lists/terms.yml).

source("R/paths.R")
library(sf)
library(dplyr)
library(stringr)
library(stringi)

sf_use_s2(FALSE)

norm <- function(x) str_remove_all(str_to_upper(stri_trans_general(x, "Latin-ASCII")), "[^A-Z0-9]")

std <- function(x, source, feature_key, name, iso_src = NA_character_, locode = NA_character_, kind = NA_character_) {
  x <- st_zm(x)
  tibble(source = source, feature_key = as.character(feature_key), name = as.character(name), iso_src = as.character(iso_src),
         locode = as.character(locode), kind = as.character(kind), geom = st_geometry(st_transform(x, 4326))) |>
    st_as_sf()
}
# a 1-based number within a key, so a list that repeats a key still gives each row its own
dedup <- function(k) ifelse(duplicated(k) | duplicated(k, fromLast = TRUE), paste0(k, "_", ave(seq_along(k), k, FUN = seq_along)), k)

unlocode <- nanoparquet::read_parquet(kg_raw("unlocode.parquet"))

# Each list as it is ------------------------------------------------------------------------------------------------
L <- list()

e <- read_sf(kg_raw("iceland", "ports_iceland_faroe.gpkg"))
L$iceland <- std(e, "iceland", e$pid_bootstrap, e$port, substr(e$pid_bootstrap, 1, 2), kind = "reviewed")
L$iceland$hid <- as.integer(e$hid)

j <- read_sf(kg_raw("havnepolygoner3.gpkg"))
L$denmark <- std(j, "denmark", dedup(as.character(j$Kode)), j$Landingsplads, kind = paste0("landing place ", j$Kode))

m <- read_sf(kg_raw("latvia", "harbours.shp"))
L$latvia <- std(m, "latvia", m$locode, m$harbour, substr(m$locode, 1, 2), substr(m$locode, 3, 5),
                 kind = paste0("circle of ", m$radius, " m, ", m$size))

em <- read_sf(kg_raw("ports_emodnet.gpkg"))
L$emodnet <- std(em, "emodnet", em$gml_id, coalesce(em$portname, em$port), em$country,
                 ifelse(grepl("^[A-Z]{2}[A-Z0-9]{3}$", em$port_id), substr(em$port_id, 3, 5), NA),
                 kind = paste0("from ", em$source))

# OSM in two fetches (fetch/osm.R): harbour=* worldwide (2026-09), and five tags over Greenland, Iceland, the Faroes,
# Europe and the Mediterranean and Black Seas (2026-11-14). One row per OSM object, keyed as before by geometry type and
# id: the newer fetch's where both hold it, else the older's, labelled so.
osm_key <- function(o) paste0(as.character(st_geometry_type(o)), "/", o$osm_id)
osm_tags <- function(o) {
  v <- function(k) if (k %in% names(o)) as.character(o[[k]]) else rep(NA_character_, nrow(o))
  tg <- cbind(ifelse(is.na(v("harbour")), NA, paste0("harbour=", v("harbour"))),
              ifelse(v("landuse") %in% "harbour", "landuse=harbour", NA), ifelse(v("leisure") %in% "marina", "leisure=marina", NA),
              ifelse(v("industrial") %in% "port", "industrial=port", NA),
              ifelse(v("seamark_type") %in% "harbour", "seamark:type=harbour", NA))
  apply(tg, 1, \(r) paste(r[!is.na(r)], collapse = "; "))
}
o_old <- read_sf(kg_raw("ports_osm.gpkg"))
o_new <- read_sf(kg_raw("ports_osm_20261114.gpkg"))
o_old <- o_old[!osm_key(o_old) %in% osm_key(o_new), ]
L$osm <- rbind(std(o_new, "osm", osm_key(o_new), o_new$name, kind = paste0(osm_tags(o_new), "; fetched 2026-11-14")),
               std(o_old, "osm", osm_key(o_old), o_old$name, kind = paste0(osm_tags(o_old), "; fetched 2026-09 only")))

v <- read_sf(kg_raw("ports_vmstools.gpkg"))
L$vmstools <- std(v, "vmstools", seq_len(nrow(v)), v$harbour, kind = "point")

gi <- read_sf(kg_raw("ports_giscoR.gpkg"))
ok <- grepl("^[A-Z]{2}[A-Z0-9]{3}$", gi$PORT_ID)
# PORT_ID is a UN/LOCODE and the file carries no name: the name is UN/LOCODE's for the code
L$gisco <- std(gi, "gisco", gi$PORT_ID, unlocode$name[match(gi$PORT_ID, paste0(unlocode$country, unlocode$location))],
               ifelse(ok, substr(gi$PORT_ID, 1, 2), gi$CNTR_ISO2), ifelse(ok, substr(gi$PORT_ID, 3, 5), NA), kind = "point")

mt <- readxl::read_excel(kg_raw("portugal", "landings_portos.xlsx"))
mt_geom <- st_sfc(lapply(seq_len(nrow(mt)), \(i) if (is.na(mt$longdec[i]) || is.na(mt$latdec[i])) st_point() else
  st_point(c(mt$longdec[i], mt$latdec[i]))), crs = 4326)
L$portugal <- std(st_sf(geom = mt_geom), "portugal", seq_len(nrow(mt)), mt$nome.pt, "PT", kind = paste0("landing site, ", mt$zona))

u_geom <- st_sfc(lapply(seq_len(nrow(unlocode)), \(i) if (is.na(unlocode$lon[i])) st_point() else
  st_point(c(unlocode$lon[i], unlocode$lat[i]))), crs = 4326)
L$unlocode <- std(st_sf(geom = u_geom), "unlocode", dedup(paste0(unlocode$country, unlocode$location)), unlocode$name,
                  unlocode$country, unlocode$location, kind = paste0("status ", unlocode$status, "; ", unlocode$function_desc))
# OSM's small landings: every tag the fetch asked for, and the pier type, the facility's category and the access
lt <- read_sf(kg_raw("landings_osm_20261114.gpkg"))
tag <- function(k, label = k) { v <- if (k %in% names(lt)) as.character(lt[[k]]) else rep(NA_character_, nrow(lt)); ifelse(is.na(v), NA, paste0(label, "=", v)) }
lk <- cbind(tag("leisure"), tag("man_made"), tag("pier"), tag("seamark:type"),
            tag("seamark:small_craft_facility:category", "category"), tag("access"))
L$osm_landing <- std(lt, "osm_landing", osm_key(lt), lt$name,
                     kind = apply(lk, 1, \(r) paste(r[!is.na(r)], collapse = "; ")))
# The EU's location list (DG MARE's MDR, fetch/mdr_location.R) is not read here: held out on 2026-11-14, after its test
# as a witness, until its copies and the name rule are reviewed.

n_raw <- vapply(L, nrow, 1L)
feat <- bind_rows(lapply(L, \(x) { if (!"hid" %in% names(x)) x$hid <- NA_integer_; x }))
feat$derived <- FALSE
feat$part_of <- NA_character_

# Standard columns ----------------------------------------------------------------------------------------------------
feat$name <- str_squish(feat$name)
feat$name_key <- norm(feat$name)
feat$has_pos <- !st_is_empty(feat)
feat$gtype <- ifelse(!feat$has_pos, NA, c("point", "line", "area")[st_dimension(feat) + 1])
bad <- which(feat$has_pos & !st_is_valid(feat))
feat$repaired <- FALSE
feat$repaired[bad] <- TRUE
st_geometry(feat)[bad] <- st_make_valid(st_geometry(feat)[bad])
stopifnot(all(st_is_valid(feat[feat$has_pos, ])))
pt <- matrix(NA_real_, nrow(feat), 2)
pt[feat$has_pos, ] <- suppressWarnings(st_coordinates(st_point_on_surface(st_geometry(feat)[feat$has_pos])))[, 1:2]
feat$lon <- pt[, 1]
feat$lat <- pt[, 2]
# a position beyond the globe's range is no place: kept as given, judged as none
feat$pos_out_of_range <- feat$has_pos & (abs(feat$lon) > 180 | abs(feat$lat) > 90)
feat$has_pos[feat$pos_out_of_range] <- FALSE
feat$area_m2 <- NA_real_
ar <- which(feat$gtype %in% "area")
feat$area_m2[ar] <- as.numeric(st_area(st_transform(st_geometry(feat)[ar], "+proj=cea")))

# Country and coast: Natural Earth 10 m; UN/LOCODE (and the MDR, in a test) keeps its own country only
countries <- rnaturalearth::ne_countries(scale = "large", returnclass = "sf") |> select(iso_a2, name) |> st_make_valid()
countries$iso_a2[countries$name == "Norway"] <- "NO"
countries$iso_a2[countries$name == "France"] <- "FR"
need <- which(feat$has_pos & !feat$source %in% c("unlocode", "mdr"))
rp <- st_as_sf(st_drop_geometry(feat)[need, c("lon", "lat")], coords = c("lon", "lat"), crs = 4326)
feat$iso_geo <- feat$iso_src
# the country a point lies in, else the nearest (the nearest alone took long for the small landings' 390,576 points)
inside <- st_intersects(rp, countries)
feat$on_land <- NA
feat$on_land[need] <- lengths(inside) > 0
iso <- countries$iso_a2[vapply(inside, \(i) if (length(i)) i[1] else NA_integer_, 1L)]
off <- which(is.na(iso))
iso[off] <- countries$iso_a2[st_nearest_feature(rp[off, ], countries)]
feat$iso_geo[need] <- iso
coast <- st_transform(rnaturalearthhires::coastline10, "+proj=eqearth")
rp3 <- st_transform(rp, "+proj=eqearth")
feat$d_coast_km <- NA_real_
# by coastline line, not by point: coast[nearest, ] copies a long line once per point (24 GB for the small landings)
near_c <- st_nearest_feature(rp3, coast)
dc <- numeric(length(near_c))
for (k in unique(near_c)) { w <- which(near_c == k); dc[w] <- as.numeric(st_distance(rp3[w, ], coast[k, ])) }
feat$d_coast_km[need] <- round(dc / 1000, 2)

feat <- feat |>
  select(source, feature_key, derived, part_of, name, name_key, iso_src, iso_geo, locode, kind, hid, has_pos, pos_out_of_range, gtype, repaired,
         lon, lat, area_m2, on_land, d_coast_km, geom) |>
  arrange(source, feature_key)

# Every raw row, and no key twice -------------------------------------------------------------------------------------
n_out <- table(feat$source[!feat$derived])
stopifnot("every raw row has a feature" = all(n_out[names(n_raw)] == n_raw),
          "one row per list and key" = !anyDuplicated(paste(feat$source, feat$feature_key)))
cat("features\n"); print(table(feat$source, feat$gtype, useNA = "ifany"))
cat("repaired", length(bad), "\n")

# staging is not stamped; the stamped table is build/landing_site.R's features.parquet
write_sf(feat, kg_staging("landing_site_feature.gpkg"), delete_dsn = TRUE)
