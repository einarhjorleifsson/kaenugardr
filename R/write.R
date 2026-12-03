# write.R — a table written as parquet with what made it, and read back.
#
# Input:  a data frame or an sf table (longitude and latitude, EPSG:4326)
# Output: kg_write() a parquet file, an sf table's shape as GeoParquet; kg_read_sf() it as sf again;
#         kg_provenance() the stamps
#
# Every built file says what built it, in the parquet's own key-value metadata: kg.repo, kg.commit, kg.dirty,
# kg.script, kg.built, kg.rows and kg.inputs (name=md5 of each input file).

.kg_git <- function() {
  g <- function(...) tryCatch(system2("git", c(...), stdout = TRUE, stderr = FALSE),
                              warning = function(e) NA_character_, error = function(e) NA_character_)
  sha <- g("rev-parse", "HEAD"); st <- g("status", "--porcelain")
  list(commit = if (length(sha)) sha[1] else NA_character_, dirty = length(st) > 0 && !all(is.na(st)))
}

kg_write <- function(d, path, inputs = character(), script = NA_character_) {
  stopifnot(is.data.frame(d))
  geom <- NA_character_
  if (inherits(d, "sf")) {
    stopifnot("kg_write(): an sf table is in EPSG:4326" = isTRUE(sf::st_crs(d)$epsg == 4326))
    geom <- attr(d, "sf_column")
    wkb <- unclass(sf::st_as_binary(sf::st_geometry(d)))   # a plain list of raw, which DuckDB takes as BLOB
    d <- as.data.frame(sf::st_drop_geometry(d))
    d[[geom]] <- wkb
  }
  g <- .kg_git()
  ex <- inputs[file.exists(inputs)]
  kv <- c("kg.repo" = "kaenugardr", "kg.commit" = g$commit, "kg.dirty" = tolower(as.character(g$dirty)),
          "kg.script" = script, "kg.built" = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), "kg.rows" = as.character(nrow(d)),
          "kg.inputs" = if (length(ex)) paste(sprintf("%s=%s", basename(ex), unname(tools::md5sum(ex))), collapse = ";") else NA_character_,
          "kg.geometry" = geom)
  kv <- kv[!is.na(kv)]
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  con <- DBI::dbConnect(duckdb::duckdb()); on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  duckdb::duckdb_register(con, "t", d)
  meta <- paste(sprintf("%s: %s", shQuote(names(kv), type = "sh"), shQuote(unname(kv), type = "sh")), collapse = ", ")
  sel <- "SELECT * FROM t"
  if (!is.na(geom)) {
    DBI::dbExecute(con, "LOAD spatial")
    sel <- sprintf('SELECT * REPLACE (ST_GeomFromWKB("%s") AS "%s") FROM t', geom, geom)
  }
  DBI::dbExecute(con, sprintf("COPY (%s) TO %s (FORMAT parquet, COMPRESSION zstd, KV_METADATA {%s})", sel, shQuote(path, type = "sh"), meta))
  invisible(path)
}

kg_provenance <- function(path) {
  con <- DBI::dbConnect(duckdb::duckdb()); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  m <- DBI::dbGetQuery(con, sprintf("SELECT decode(key) AS key, decode(value) AS value FROM parquet_kv_metadata(%s)", shQuote(path, type = "sh")))
  m[startsWith(m$key, "kg."), ]
}

kg_read_sf <- function(path) {
  m <- kg_provenance(path)
  gcol <- m$value[m$key == "kg.geometry"]
  if (!length(gcol)) stop("no shape recorded in ", path, call. = FALSE)
  con <- DBI::dbConnect(duckdb::duckdb()); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbExecute(con, "LOAD spatial")
  d <- DBI::dbGetQuery(con, sprintf('SELECT * REPLACE (ST_AsWKB("%s") AS "%s") FROM read_parquet(%s)', gcol, gcol, shQuote(path, type = "sh")))
  d[[gcol]] <- sf::st_as_sfc(structure(d[[gcol]], class = "WKB"), EWKB = TRUE, crs = 4326)
  sf::st_as_sf(d, sf_column_name = gcol)
}

# A built table without its shape, as a plain data frame
kg_read <- function(path) {
  con <- DBI::dbConnect(duckdb::duckdb()); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  g <- kg_provenance(path); g <- g$value[g$key == "kg.geometry"]
  DBI::dbGetQuery(con, sprintf("SELECT * %s FROM read_parquet(%s)", if (length(g)) sprintf('EXCLUDE ("%s")', g) else "",
                               shQuote(path, type = "sh")))
}
