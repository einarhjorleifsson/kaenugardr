# release/map.R — a map of the released table, to look at it: every site as a point, coloured by basis.
#
# Input:  release/sites.parquet (release/sites.R)
# Output: release/map/index.html, sites.geojson (each site's centre) and shapes.geojson (the areas and lines as they
#         are), under $KAENUGARDR_DATA. Not part of a release.
#
# The page draws with MapLibre GL JS on OpenFreeMap's "positron" style (OpenStreetMap data, no key). A site is drawn
# at its shape's centre when zoomed out; from zoom 10 an area or a line is drawn as its shape. Serve the folder (python3 -m http.server --directory <folder>):
# a browser does not read the data from a file.
# Run from the repository's root: Rscript release/map.R

suppressPackageStartupMessages({library(sf); library(dplyr)})
source("R/paths.R"); source("R/write.R")

sites <- kg_read_sf(file.path(kg_root(), "release", "sites.parquet"))
xy <- st_coordinates(suppressWarnings(st_centroid(st_geometry(sites))))
d <- st_drop_geometry(sites) |>
  transmute(pid, name, iso, basis, lists, shape = geom_type, fao_area, d_fao_km, lon = round(xy[, 1], 5), lat = round(xy[, 2], 5))
BASIS <- c("reviewed", "witnessed", "tagged", "one list", "structure", "context")
stopifnot(all(d$basis %in% BASIS))
out <- file.path(kg_root(), "release", "map")
dir.create(out, showWarnings = FALSE)

# The points, the strongest basis drawn last (on top) --------------------------------------------------------------------
d <- d[order(-match(d$basis, BASIS)), ]
f <- file.path(out, "sites.geojson")
unlink(f)
st_write(st_as_sf(d, coords = c("lon", "lat"), crs = 4326), f, quiet = TRUE, layer_options = "COORDINATE_PRECISION=5")
n <- table(factor(d$basis, BASIS))

# The shapes: every site that is an area or a line, as it is ------------------------------------------------------------
sh <- sites[sites$geom_type != "point", ]
sh <- st_sf(st_drop_geometry(sh) |> transmute(pid, name, iso, basis, lists, shape = geom_type, fao_area, d_fao_km), geometry = st_geometry(sh))
f2 <- file.path(out, "shapes.geojson")
unlink(f2)
st_write(sh, f2, quiet = TRUE, layer_options = "COORDINATE_PRECISION=6")

# The page ---------------------------------------------------------------------------------------------------------------
COL <- c(reviewed = "#7b3294", witnessed = "#d7301f", tagged = "#f28e2b", "one list" = "#1f78b4", structure = "#5aae61", context = "#9e9e9e")
rows <- paste(sprintf('<label><input type="checkbox" data-basis="%s"%s><span class="dot" style="background:%s"></span>%s <span class="n">%s</span></label>',
                      BASIS, ifelse(BASIS %in% c("structure", "context"), "", " checked"), COL[BASIS], BASIS, format(as.integer(n), big.mark = ",")), collapse = "\n")
html <- sprintf('<!doctype html>
<html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1">
<title>kaenugardr: landing sites</title>
<link rel="stylesheet" href="https://unpkg.com/maplibre-gl@4.7.1/dist/maplibre-gl.css">
<script src="https://unpkg.com/maplibre-gl@4.7.1/dist/maplibre-gl.js"></script>
<style>
html, body, #map { height: 100%%; margin: 0; font: 15px/1.4 system-ui, sans-serif; }
#panel { position: absolute; top: 10px; left: 10px; background: #fff; padding: 10px 14px; border-radius: 6px; box-shadow: 0 1px 4px #0005; max-width: 260px; }
#panel h1 { font-size: 16px; margin: 0 0 6px; }
#panel label { display: block; cursor: pointer; }
#panel .dot { display: inline-block; width: 11px; height: 11px; border-radius: 50%%; margin: 0 6px 0 4px; }
#panel .n { color: #666; float: right; margin-left: 12px; }
#panel p { margin: 8px 0 0; color: #555; font-size: 13px; }
.maplibregl-popup-content { font: 14px/1.4 system-ui, sans-serif; }
.maplibregl-popup-content b { font-size: 15px; }
</style></head><body>
<div id="map"></div>
<div id="panel"><h1>Landing sites, %s</h1>
%s
<p>Zoomed out, a site is a point at the centre of its shape. From zoom 10 an area or a line is drawn as it is. Click one for its row. Release candidate of %s, not released.</p></div>
<script>
const COL = %s;
const map = new maplibregl.Map({container: "map", style: "https://tiles.openfreemap.org/styles/positron", center: [10, 52], zoom: 3.4, hash: true});
map.addControl(new maplibregl.NavigationControl(), "top-right");
map.addControl(new maplibregl.ScaleControl());
const shown = () => [...document.querySelectorAll("#panel input:checked")].map(e => e.dataset.basis);
map.on("load", () => {
  const Z = 10, col = ["match", ["get", "basis"], ...Object.entries(COL).flat(), "#000"];
  const flt = extra => ["all", ["in", ["get", "basis"], ["literal", shown()]], ...extra];
  const EXTRA = {"sites": [], "sites-point": [["==", ["get", "shape"], "point"]], "shape-fill": [["==", ["get", "shape"], "area"]], "shape-line": []};
  map.addSource("sites", {type: "geojson", data: "sites.geojson"});
  map.addSource("shapes", {type: "geojson", data: "shapes.geojson", tolerance: 0.2});
  map.addLayer({id: "shape-fill", type: "fill", source: "shapes", minzoom: Z, filter: flt(EXTRA["shape-fill"]),
    paint: {"fill-color": col, "fill-opacity": 0.35}});
  map.addLayer({id: "shape-line", type: "line", source: "shapes", minzoom: Z, filter: flt(EXTRA["shape-line"]),
    paint: {"line-color": col, "line-width": ["interpolate", ["linear"], ["zoom"], 10, 1.5, 15, 3]}});
  const circle = {"circle-color": col,
            "circle-radius": ["interpolate", ["linear"], ["zoom"], 3, 1.6, 8, 3.5, 13, 6],
            "circle-stroke-color": "#fff", "circle-stroke-width": ["interpolate", ["linear"], ["zoom"], 6, 0, 10, 1],
            "circle-opacity": 0.85};
  map.addLayer({id: "sites-point", type: "circle", source: "sites", minzoom: Z, filter: flt(EXTRA["sites-point"]), paint: circle});
  map.addLayer({id: "sites", type: "circle", source: "sites", maxzoom: Z,
    filter: flt([]),
    paint: {"circle-color": ["match", ["get", "basis"], ...Object.entries(COL).flat(), "#000"],
            "circle-radius": ["interpolate", ["linear"], ["zoom"], 3, 1.6, 8, 3.5, 13, 6],
            "circle-stroke-color": "#fff", "circle-stroke-width": ["interpolate", ["linear"], ["zoom"], 6, 0, 10, 1],
            "circle-opacity": 0.85}});
  const LAYERS = Object.keys(EXTRA);
  document.querySelectorAll("#panel input").forEach(e => e.addEventListener("change", () =>
    LAYERS.forEach(l => map.setFilter(l, flt(EXTRA[l])))));
  map.on("click", e => {
    const hit = map.queryRenderedFeatures([[e.point.x - 4, e.point.y - 4], [e.point.x + 4, e.point.y + 4]], {layers: LAYERS});
    if (!hit.length) return;
    const p = hit[0].properties, esc = s => String(s).replace(/[&<>]/g, c => ({"&": "&amp;", "<": "&lt;", ">": "&gt;"}[c]));
    new maplibregl.Popup().setLngLat(e.lngLat).setHTML(
      `<b>${p.name ? esc(p.name) : "(no name)"}</b><br>pid ${p.pid} &middot; ${esc(p.iso ?? "")}<br>basis: ${esc(p.basis)}<br>lists: ${esc(p.lists)}<br>shape: ${esc(p.shape)}<br>sea: FAO ${esc(p.fao_area)}${p.d_fao_km > 0 ? ", " + p.d_fao_km + " km inland" : ""}`).addTo(map);
  });
  LAYERS.forEach(l => { map.on("mouseenter", l, () => map.getCanvas().style.cursor = "pointer");
                        map.on("mouseleave", l, () => map.getCanvas().style.cursor = ""); });
});
</script></body></html>', format(nrow(d), big.mark = ","), rows, format(Sys.Date()), jsonlite::toJSON(as.list(COL), auto_unbox = TRUE))
writeLines(html, file.path(out, "index.html"))
message("release/map.R: ", nrow(d), " sites (", round(file.size(f) / 1e6, 1), " MB), ", nrow(sh), " shapes (", round(file.size(f2) / 1e6, 1), " MB), in ", out)
