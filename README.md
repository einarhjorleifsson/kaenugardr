# kaenugardr

Potential landing sites of the north-east Atlantic (with its European
islands), the Baltic, the Mediterranean and the Black Sea: harbours,
marinas and the small places a boat may land, in one table, each with
the evidence behind it and a number that does not move.

The data are one file, `sites.parquet`, an asset of this repository's
releases. Nothing needs to be installed or cloned to use it.

## Get the data

The newest release is always at

```
https://github.com/einarhjorleifsson/kaenugardr/releases/latest/download/sites.parquet
```

A result that must be repeatable reads a tagged release, which never
changes: put `releases/download/<tag>/` in place of
`releases/latest/download/`.

The file is GeoParquet (about 17 MB, 184,000 sites, shapes in
longitude and latitude, WGS 84). It opens in R, Python, DuckDB and
QGIS.

### R

Read it where it lies, and fetch only the rows asked for:

```r
library(duckdbfs)
library(dplyr)

url <- "https://github.com/einarhjorleifsson/kaenugardr/releases/latest/download/sites.parquet"
sites <- open_dataset(url)

sites |> count(basis)

# the ports of one country, as an sf table
ports <- sites |>
  filter(iso == "PT", basis %in% c("reviewed", "witnessed", "tagged")) |>
  to_sf(crs = 4326)
```

### A map

```r
library(mapview)
mapview(ports, zcol = "basis", map.types = "OpenStreetMap")
```

A site is a point, a line or an area, as its list drew it. For one
point each:

```r
library(sf)
library(leaflet)

leaflet(st_centroid(ports)) |>
  addTiles() |>
  addCircleMarkers(radius = 4, stroke = FALSE, fillOpacity = 0.8,
                   popup = ~paste0(name, " (", basis, ")"))
```

### Python

```python
import geopandas as gpd

url = "https://github.com/einarhjorleifsson/kaenugardr/releases/latest/download/sites.parquet"
sites = gpd.read_parquet(url)
ports = sites[(sites.iso == "PT") & sites.basis.isin(["reviewed", "witnessed", "tagged"])]
ports.explore(column="basis")   # a map, on OpenStreetMap
```

### The columns

- `pid`: the site's number, given once and never reused; `pid_acronym`
  where a reviewed list has one
- `name`, `iso`: its name and country, and `name_from`, the list the
  name came from
- `basis`: what stands behind the site (below)
- `lists`, `n_lists`: the lists that saw it
- `geom_type`, `area_m2`, `geom`: its shape
- `on_land`, `d_coast_km`: where it lies by the coast
- `fao_area`, `d_fao_km`: the sea it lies on, and how far inland
- `site_key`, `anchor_source`, `anchor_key`, `anchor_kind`: the feature
  the site is anchored on
- `n_features`, `n_joined`: the features behind it, and the small
  landings joined to it
- `hid`: Iceland's landing code, for its harbours

Use and credit: see `LICENSE.md`. The table is under the ODbL 1.0.

## What it is

Several lists of ports exist, each made for its own purpose, and they
disagree. kaenugardr reads every list as it is, weighs each feature as
evidence, and places every feature in one outcome. Nothing is dropped.

A row is a site. Its `basis` says what stands behind it:

- `reviewed`: a harbour of a list reviewed by hand (Iceland and the
  Faroes);
- `witnessed`: two independent lists agree on the place;
- `tagged`: an OpenStreetMap feature with a port tag (a harbour, a
  marina, a port area), and no second list;
- `one list`: a single other list names it;
- `structure`: a slipway, pier, quay, small-craft facility or mooring
  from OpenStreetMap, with no port list near it;
- `context`: a breakwater or groyne alone, which may be coast
  protection rather than a landing.

A port is a site that is reviewed, witnessed or tagged. A reader takes
the tier wanted by a filter on `basis`. Inland sites are kept;
`on_land` and `d_coast_km` say where a site lies.

A site's shape is what its list drew: a point, a pier's line, a marina
or a terminal. It is seldom the harbour's basin. For port calls from
vessel tracks, widen the ports by a distance fitted to the coast, or
draw harbour polygons at the sites the table names; the table gives no
radius.

A site is a facility as its list names it, not a whole harbour: a town
with a commercial port and two marinas can be three sites. About three
ports in ten have another port within 1 km.

The released table is one file, `sites.parquet`. Its `lists` column
names the lists that saw each site. The region is by the sea a site
lies on, in `fao_area`: FAO area 27 (with the Baltic and the Azores),
area 37 (the Mediterranean and the Black Sea) and division 34.1.2
(Madeira and the Canaries). A site outside every area, on a river or a
lake, has the nearest area and its distance, `d_fao_km`. The Caspian
is outside the region.

Every site has an integer `pid`, given once in a ledger and never
reused. A number that retires keeps its row.

## The lists

In `lists/terms.yml`, one entry each: what it is, the terms it came on,
the attribution it asks for, and what is not yet established. Global
Fishing Watch's anchorages are left out for their terms.

## How it is built

Run from the repository's root, with `KAENUGARDR_DATA` naming a data
folder (see `.Renviron.example`). No data are kept in git.

- `fetch/`: one script per fetched list, into `raw/`
- `build/landing_site_feature.R`: every list in one shape
- `build/landing_site.R`: the sites and each feature's outcome
- `check/landing_site_accounting.R`: every feature counted, in one
  outcome
- `release/sites.R`: the region's cut and the released table
- `release/map.R`: a web page of the released table, to look at it
- `R/`: paths, the stamped parquet writer, the ledger

## Not yet

- the small landings outside the countries fetched so far
