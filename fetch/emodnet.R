# EMODnet human-activities port locations (WFS).
# Output: raw/ports_emodnet.gpkg
source("R/paths.R")   # run from the repository's root
library(emodnet.wfs)
library(sf)
library(dplyr)
wfs_ha <- emodnet_init_wfs_client(service = "human_activities")
emodnet_get_layers(wfs = wfs_ha, layers = "portlocations", simplify = TRUE) |>
  write_sf(kg_raw("ports_emodnet.gpkg"), delete_dsn = TRUE)
