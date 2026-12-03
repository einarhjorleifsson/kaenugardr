# paths.R — the one place that resolves where kaenugardr's data lie.
#
# Input:  environment variable KAENUGARDR_DATA (or the repository's own .Renviron, not tracked)
# Output: kg_raw(), kg_staging(), kg_built(), kg_ledger_dir()
#
# Nothing is written into this repository, and no script holds an absolute path. Under $KAENUGARDR_DATA:
#   raw/      each list as fetched or supplied, never modified
#   staging/  the feature table, every list in one shape
#   built/    the sites, the features with their outcomes, the check
#   ledger/   the numbers given, one file per allocation, never rewritten

kg_root <- function() {
  root <- Sys.getenv("KAENUGARDR_DATA", unset = "")
  if (!nzchar(root) && file.exists(".Renviron")) { readRenviron(".Renviron"); root <- Sys.getenv("KAENUGARDR_DATA", unset = "") }
  if (!nzchar(root)) stop("KAENUGARDR_DATA is not set: add KAENUGARDR_DATA=/path/to/the/data to .Renviron", call. = FALSE)
  if (!dir.exists(root)) stop("KAENUGARDR_DATA points at a directory that does not exist: ", root, call. = FALSE)
  normalizePath(root)
}
.kg_writable <- function(layer, ...) {
  p <- file.path(kg_root(), layer, ...)
  d <- if (grepl("[.][A-Za-z0-9]+$", basename(p))) dirname(p) else p
  if (!dir.exists(d)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  p
}
# raw/ is input: no directory is made there, so a mistyped path fails
kg_raw        <- function(...) file.path(kg_root(), "raw", ...)
kg_staging    <- function(...) .kg_writable("staging", ...)
kg_built      <- function(...) .kg_writable("built", ...)
kg_ledger_dir <- function() file.path(kg_root(), "ledger")
