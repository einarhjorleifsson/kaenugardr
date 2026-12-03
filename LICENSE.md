# Licence and credits

The two licences were chosen by the maintainer on 2026-12-03. The text
states what the lists' own pages say (`lists/terms.yml`) and is not
legal advice.

## The data

The released table, `sites.parquet`, is made available under the Open
Database License 1.0 (ODbL):
<https://opendatacommons.org/licenses/odbl/1-0/>.

In short: you may copy, share and adapt it, also commercially, if you

- credit kaenugardr and the sources below,
- keep a database you make from it and use publicly under the ODbL, and
- keep it open: no technical restriction without an open copy beside it.

Why the ODbL: most sites come from OpenStreetMap, whose licence it is,
and the table merges OpenStreetMap's features with the other lists and
removes the duplicates. By the OpenStreetMap Foundation's guidelines, as
read here, such a table is a database derived from OpenStreetMap, and
carries its licence whole.

Suggested credit:

> kaenugardr, release `<tag>`. Contains information from OpenStreetMap,
> © OpenStreetMap contributors, under the ODbL, and from EMODnet,
> Eurostat GISCO, UN/LOCODE and the lists named in kaenugardr's
> licence file.

## The sources

Each site's `lists` column names the lists that saw it. The counts are
sites of the release of 2026-12-03 that a list saw.

| List | Source | Terms | Sites |
|---|---|---|---|
| `osm`, `osm_landing` | © OpenStreetMap contributors, <https://www.openstreetmap.org/copyright> | ODbL 1.0 | 16,019 and 165,615 |
| `unlocode` | UN/LOCODE, release 2025-1, UNECE | taken as open, CC BY 4.0 (the site's footer) | 3,264 |
| `vmstools` | the `harbours` dataset of the R package vmstools 0.77 | the package's, GPL (>= 2) | 2,762 |
| `gisco` | © European Union, Eurostat GISCO, ports | CC BY 4.0 | 2,176 |
| `emodnet` | downloaded from the EMODnet Human Activities portal; originators Eurofish and Cogea | CC BY 4.0 | 76 |
| `denmark` | harbour polygons of north-west Europe, DTU Aqua | ODbL 1.0, as decided here | 901 |
| `iceland` | the harbours of Iceland and the Faroes, drawn and reviewed at MFRI | ODbL 1.0 | 157 |
| `portugal` | Portuguese landing sites | ODbL 1.0, as decided here | 114 |
| `latvia` | port circles with a size class | ODbL 1.0, as decided here | 59 |

Changes were made to every list: its features are grouped into sites,
named, numbered, and labelled by country, coast and sea.

Not from a list, and used only to label or to cut: Natural Earth's
countries and coastline (public domain) behind `iso`, `on_land` and
`d_coast_km`, and FAO's statistical areas behind `fao_area` and
`d_fao_km`, whose shapes are not in the table.

Global Fishing Watch's anchorages are not in the table, for their
non-commercial terms.

### What is not established

- `denmark`, `portugal` and `latvia` were supplied by colleagues with
  no written terms. They go out under the ODbL by the maintainer's
  decision of 2026-12-03. A maker who sees it otherwise is asked to
  open an issue; the list is then taken out of the next release.
- vmstools carries the GPL as a package. Whether its authors mean it to
  bind a list of positions is not established.
- UN/LOCODE's own pages disagree (`lists/terms.yml`). It is included as
  open United Nations data, credited.

## The code

The scripts in this repository are under the GNU General Public License,
version 3 or later; its text is in `COPYING`.
