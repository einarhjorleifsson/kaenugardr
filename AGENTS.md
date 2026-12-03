# kaenugardr — what is true now

Read this first. It says what exists and what is decided; the code says
how.

## What this is

One table of potential landing sites from several port lists, built by
a cascade that anchors each site once and records every feature's
outcome. Split from fishycode on 2026-12-03 (it had been absorbed there
on 2026-09-21). The old repository, with the first kaenugardr's history
and data in LFS, is kept apart and is not this one's history.

## Rules

- **No data in git.** Everything is under `$KAENUGARDR_DATA`; a release
  is parquet files as assets of a GitHub release.
- **Nothing is dropped.** Every feature of every list ends in one
  outcome, and the check counts them from the raw files again.
- **The batch after GFW's removal is written** (2026-12-03,
  `batch_20261203T143453`): 32,510 sites numbered, 2,281 by
  inheritance (a number is inherited only when one old site became one
  new site; anything else retires it with where it went). All 186,523
  sites carry a number.
- **The lists go by country, not by a person's name** (the
  maintainer, 2026-12-03): `iceland`, `denmark`, `portugal`, `latvia`.
  The ledger's keys were rewritten once for it, on 2026-12-03 and
  before any release, at the maintainer's word: only the list's name in
  front of each key changed, every number kept. The ledger as it was is
  `ledger_before_rename_20261203/` in the data folder. `latvia` is
  named for where most of its ports lie; its maker is not on record.
- **Released: `v2026.12.03`**, the first, on 2026-12-03 at the
  maintainer's word: `sites.parquet`, 184,358 sites, built at commit
  b4e4c7d. The file at the public address was downloaded and is the
  local one byte for byte, and the README's R examples ran against it;
  the Python example is not run. A release is made with R's stored
  GitHub credential: create it (`piggyback::pb_release_create()`), then
  attach the file. piggyback's own upload did not see the new release;
  the file went through GitHub's upload address for the release's id.
  A released file is never replaced: a change is a new tag.
- **A number never moves.** `pid` comes from the ledger
  (`$KAENUGARDR_DATA/ledger/`), append-only, extended by hand with
  `allocate_ports()`. Never rewrite a ledger file. Writing a batch
  cannot be undone: ask first.
- **A list's terms are recorded before it is read**
  (`lists/terms.yml`). A list whose terms do not allow passing on is
  not in a release.
- **A list may be absent.** The build must run without any one list.
- **Reviewed lists rule their own coast.** In Iceland and the Faroes
  only `iceland` anchors a site.
- **No fixed value without its measurement.** The three distances in
  `build/landing_site.R` were measured against the reviewed polygons.
- Markdown is wrapped at 80 characters.

## Decided (2026-12-03, the maintainer)

- Global Fishing Watch's anchorages are out (non-commercial terms).
- UN/LOCODE is in, taken as open; its pages' three statements are kept
  in `lists/terms.yml`.
- An OpenStreetMap port tag alone makes a port, all five tags, a
  marina's among them (`basis` `tagged`; the name is Claude's, not yet
  confirmed).
- All tiers go out; inland sites kept and labelled.
- The region: the north-east Atlantic with its European islands, the
  Baltic, the Mediterranean and the Black Sea.
- The release: parquet files on GitHub releases, read where they lie.
- `pid` is the integer key; `pid_acronym` a label beside it.
- The Icelandic and Faroese list lives here, with its landing codes and
  departure radius. The scripts that made it read data that stays at
  MFRI, and remain in fishycode.

## Open

- `iceland`, `denmark`, `portugal` and `latvia` go out under the ODbL
  (the maintainer, 2026-12-03: "confirm them - all four go out under
  the ODbL"). The three supplied lists have no written terms from
  their makers on record. vmstools' GPL as a list of positions is not
  established.
- `retired_20261203T143453.parquet` was replaced once, on the day it
  was written and before any release, at the maintainer's word: 193 of
  its keys were not retired (their number had been passed on, or a site
  carries it under its first key). It holds 12,180 keys. From a release
  on, a ledger file is not replaced.
- A retired key of GFW's (`gfw_dock:<S2 cell>`) is a position from
  GFW's data: withheld in a released ledger.
- **A harbour can be several sites.** The build joins a feature to a
  site within 1 km only where the names do not disagree, and a feature
  of the site's own list only by the same name or by touching. So a
  port point named for the town and a terminal or marina named for
  itself stay apart, and so does a marina's node beside a harbour's
  area. Counted on the release candidate of 2026-12-03: of 17,355 ports
  (reviewed, witnessed, tagged), 5,289 have another port within 1 km
  and 2,633 within 250 m; 5,683 pairs, 4,919 of them both
  OpenStreetMap's. Many are separate marinas in one town, which is
  right for a list of facilities and wrong for a list of harbours. The
  pairs are in `built/check/port_pairs_within_1km_20261203.rds`.
  The maintainer, 2026-12-03: left as a list of facilities for the
  first release ("Yes, leave it"). Nothing is changed.
- `LICENSE.md`: the table under the ODbL, the code under the GPL
  (>= 3), both confirmed by the maintainer on 2026-12-03 ("Yes, both").
  The GPL's text is `COPYING`. Its counts by list are of the
  release table of that day: redo them at a release.
- The Caspian is out of the region (the maintainer, 2026-12-03). It is
  no FAO area, so `release/sites.R` sets it beside them as a sea of its
  own: a site nearer to it than to any FAO area is left out.
- The review map (in fishycode, `products/port_map/`) is not moved.
- The fetch scripts were moved and not run here.

## Where it came from

The design and its measurements are in fishycode's record
(github.com/einarhjorleifsson/fishycode): `curate/plans/075` and `087`,
decisions 320-322. A "plan" or "decision" number in a comment here
points there.
