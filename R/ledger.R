# ledger.R — the ledger: which number (pid) each landing site has, given once and never moved.
#
# Input:  ledger/ (one stamped parquet per allocation), built/sites.parquet and built/features.parquet
# Output: read_port_ledger() the ledger as one table; port_ledger_files() its files; allocate_ports() a new batch file
#
# A site is known to the ledger by its anchor's key, `<list>:<feature key>` (iceland:IS-REY, gisco:NLRTM,
# osm_landing:POINT/123), in the column `port_key` (the tables' `site_key`). Every site has a number, a port or not.
# The build reads the ledger as an input: which feature anchors a site follows from the lists and is rebuilt with them,
# but which number a site has depends on earlier builds. So the numbering lives outside the build, and
# allocate_ports(), run by hand, extends it. Until then a new site's pid is NA, and nothing stops.
#
# The numbers: an Icelandic harbour's pid is its landing code as given (`hid`, the Directorate of Fisheries' code),
# basis `given`; 1-999 is kept for those codes. Every other site is numbered from 1000 up, basis `new`. A number
# carries no meaning beyond that.
#
# Evidence changes, and a site's anchor with it: a list is refreshed, added or dropped. A new key whose site holds,
# among its members' keys, exactly one key that has a number no current site holds takes that number, basis
# `inherited`, with the old key in `from_key`. A number whose site is gone is retired, never reused.
#
# The first three batches were allocated in fishycode (2026-11-14 and -15), when the table was built there with Global
# Fishing Watch's anchorages; their keys of `gfw_dock:` name sites that no longer exist.
#
# Append-only, at the file level: each allocation writes a new file and no file is ever rewritten.

port_ledger_dir <- function() kg_ledger_dir()

port_ledger_files <- function(dir = port_ledger_dir())
  sort(list.files(dir, "^batch_.*[.]parquet$", full.names = TRUE), method = "radix")

# The ledger as one table. Stops if the files contradict each other: a key on two numbers, or a number given twice.
read_port_ledger <- function(dir = port_ledger_dir()) {
  files <- port_ledger_files(dir)
  empty <- data.frame(pid = integer(), port_key = character(), pid_acronym = character(), basis = character(),
                      from_key = character(), name = character(), iso = character(), allocated = as.Date(character()),
                      batch = character())
  if (!length(files)) return(empty)
  led <- do.call(rbind, lapply(files, function(f) {
    d <- as.data.frame(nanoparquet::read_parquet(f))[names(empty)]
    d$allocated <- as.Date(d$allocated)
    d
  }))
  if (anyDuplicated(led$port_key)) stop("port ledger: a key on two rows: ", paste(head(led$port_key[duplicated(led$port_key)]), collapse = ", "))
  first <- led[led$basis != "inherited", ]
  if (anyDuplicated(first$pid)) stop("port ledger: a number allocated twice: ", paste(head(first$pid[duplicated(first$pid)]), collapse = ", "))
  led
}

# The members of each site at the last allocation: `key` (<list>:<feature key>) and `site_key`, one file per
# allocation beside its batch (members_<stamp>.parquet). A joined small landing is not a member. The file of
# 2026-11-15 was written from fishycode's last build, without Global Fishing Watch's features.
MEMBER <- c("chosen", "witness", "duplicate")
port_members_files <- function(dir = port_ledger_dir()) sort(list.files(dir, "^members_.*[.]parquet$", full.names = TRUE), method = "radix")
read_port_members <- function(dir = port_ledger_dir()) {
  f <- port_members_files(dir)
  if (!length(f)) return(data.frame(key = character(), site_key = character()))
  kg_read(f[length(f)])[, c("key", "site_key")]
}
# The numbers retired: one row per retired key and successor (`to_key`, NA where the site is gone), with its `fate`
port_retired_files <- function(dir = port_ledger_dir()) sort(list.files(dir, "^retired_.*[.]parquet$", full.names = TRUE), method = "radix")
read_port_retired <- function(dir = port_ledger_dir()) {
  f <- port_retired_files(dir)
  if (!length(f)) return(data.frame(pid = integer(), port_key = character(), fate = character(), to_key = character(),
                                    retired = as.Date(character()), batch = character()))
  do.call(rbind, lapply(f, kg_read))
}

# allocate_ports() — a number for every site that has none, and a fate for every number whose site is gone.
#
# A number follows a place. A new site takes an old site's number only when the one became the other: the old site's
# members (as the last allocation recorded them) lie in this new site alone, and this new site holds members of no
# other old site. Any other change gives new numbers, and the old number is retired with where it went:
#   inherited  one old site, one new: the number moves to the new key (`from_key` in the batch)
#   replaced   the old site's members lie in one site that also holds another old site's, or has a number already
#   split      the old site's members lie in several sites
#   gone       no member of the old site is a member of any site now
# So a number never comes to mean another place, and a retired one says where its place went.
allocate_ports <- function(layer = kg_built("sites.parquet"), features = kg_built("features.parquet"),
                           dir = port_ledger_dir(), first = 1000L, dry_run = TRUE) {
  led <- read_port_ledger(dir)
  ly <- kg_read(layer)
  if (!all(c("site_key", "anchor_source", "hid", "iso", "name") %in% names(ly))) stop("not a landing site table: ", layer)
  todo <- ly[!ly$site_key %in% led$port_key, ]
  fe <- kg_read(features)
  fe <- fe[!is.na(fe$site_key) & fe$outcome %in% MEMBER, ]
  now <- data.frame(key = paste0(fe$source, ":", fe$feature_key), new_site = fe$site_key)

  # The old sites whose key holds a number and is no site now, and where their members lie
  prev <- read_port_members(dir)
  names(prev)[names(prev) == "site_key"] <- "old_site"
  gone_before <- read_port_retired(dir)$port_key
  # a key that passed its number on in an earlier batch (a `from_key`) is not retired: its number lives under the new key
  # nor is a key whose number a site carries today under another key (a site that took its first key back)
  live <- led$port_key[led$pid %in% led$pid[led$port_key %in% ly$site_key]]
  old <- setdiff(led$port_key, c(ly$site_key, gone_before, led$from_key, live))   # one with no member on record is gone
  if (!nrow(todo) && !length(old)) { message("allocate_ports: nothing to number, nothing to retire"); return(invisible(NULL)) }
  link <- unique(merge(prev[prev$old_site %in% old, ], now, by = "key")[, c("old_site", "new_site")])
  n_new <- table(link$old_site); n_old <- table(link$new_site)
  link$one <- as.integer(n_new[link$old_site]) == 1L & as.integer(n_old[link$new_site]) == 1L & link$new_site %in% todo$site_key
  inh <- link[link$one, ]
  inh_key <- inh$old_site[match(todo$site_key, inh$new_site)]
  inh_pid <- led$pid[match(inh_key, led$port_key)]
  fate <- ifelse(old %in% inh$old_site, "inherited",
          ifelse(!old %in% link$old_site, "gone", ifelse(as.integer(n_new[old]) > 1L, "split", "replaced")))
  fate[is.na(fate)] <- "gone"

  # Iceland's codes as given: an iceland harbour with a landing code
  given <- todo$anchor_source == "iceland" & !is.na(todo$hid)
  if (any(todo$hid[given] >= first)) stop("allocate_ports: a landing code reaches ", first)
  used <- c(led$pid, todo$hid[given])
  if (anyDuplicated(todo$hid[given]) || any(todo$hid[given] %in% led$pid)) stop("allocate_ports: a landing code taken twice")

  # The rest from `first` up: iceland's uncoded harbours first (Iceland, then the Faroes, by name), then by country and name
  rest <- which(!given & is.na(inh_pid))
  o <- order(todo$anchor_source[rest] != "iceland", todo$iso[rest] != "IS", todo$iso[rest], todo$name[rest],
             todo$site_key[rest], method = "radix")
  nxt <- max(c(first - 1L, led$pid[led$pid >= first]))
  pid <- rep(NA_integer_, nrow(todo))
  pid[given] <- as.integer(todo$hid[given])
  pid[!is.na(inh_pid)] <- inh_pid[!is.na(inh_pid)]
  pid[rest[o]] <- nxt + seq_along(rest)
  basis <- ifelse(given, "given", ifelse(!is.na(inh_pid), "inherited", "new"))

  # An acronym is a reviewed list's own (the build reads iceland's pinned ones); a new number carries none
  acr <- rep(NA_character_, nrow(todo))

  stamp <- format(Sys.time(), "%Y%m%dT%H%M%S", tz = "UTC")
  add <- data.frame(pid = as.integer(pid), port_key = todo$site_key, pid_acronym = acr, basis = basis,
                    from_key = inh_key, name = todo$name, iso = todo$iso, allocated = rep(Sys.Date(), nrow(todo)),
                    batch = rep(stamp, nrow(todo)))
  nv <- add$pid[add$basis == "new"]
  ret <- merge(data.frame(port_key = old, fate = fate)[fate != "inherited", ], link[, c("old_site", "new_site")],
               by.x = "port_key", by.y = "old_site", all.x = TRUE)
  ret <- data.frame(pid = led$pid[match(ret$port_key, led$port_key)], port_key = ret$port_key, fate = ret$fate,
                    to_key = ret$new_site, retired = rep(Sys.Date(), nrow(ret)), batch = rep(stamp, nrow(ret)))
  message(sprintf("allocate_ports: old numbers with no site now: %s", paste(names(table(fate)), table(fate), collapse = ", ")))
  message(sprintf("allocate_ports: %s sites: %s given (Iceland's codes), %s new (%s), %s inherited%s",
                  format(nrow(add), big.mark = ","), sum(add$basis == "given"), format(length(nv), big.mark = ","),
                  if (length(nv)) paste(range(nv), collapse = "-") else "none", sum(add$basis == "inherited"),
                  if (dry_run) " - dry run, nothing written" else ""))
  if (dry_run) return(invisible(list(batch = add, retired = ret, link = link)))

  f <- file.path(dir, paste0("batch_", stamp, ".parquet"))
  if (file.exists(f)) stop("ledger batch exists already: ", f)
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  kg_write(add, f, inputs = c(layer, features), script = "R/ledger.R")
  if (nrow(ret)) kg_write(ret, file.path(dir, paste0("retired_", stamp, ".parquet")), inputs = c(layer, features), script = "R/ledger.R")
  kg_write(unique(data.frame(key = now$key, site_key = now$new_site)), file.path(dir, paste0("members_", stamp, ".parquet")),
           inputs = features, script = "R/ledger.R")
  read_port_ledger(dir)   # read back as one ledger, which checks the new file against the old ones
  invisible(add)
}
