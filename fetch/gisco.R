# GISCO ports. PORT_ID is a UN/LOCODE, not a name — see reference/ports/ports_all.R.
# Output: raw/ports_giscoR.gpkg
source("R/paths.R")   # run from the repository's root
library(tidyverse)
library(giscoR)
library(sf)
gisco_get_ports() |> write_sf(kg_raw("ports_giscoR.gpkg"), delete_dsn = TRUE)
