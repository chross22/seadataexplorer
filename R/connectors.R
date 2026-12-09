# Data-source connectors: any tabular point data (one row per record, with a position and a date) described by a short
# YAML file in connectors/, fetched, placed on the app grid, and turned into map layers.
#
# A connector names where the data live (a file, a folder of files, a web address, a server, a datamatch download of
# environmental fields, or an OBIS download of species records), which
# columns hold latitude, longitude and date, optional row filters, and one or more layers. Each layer is a numerator and a denominator per
# grid cell and month, like every other layer in the app:
#
#   stat     numerator              denominator          shown as
#   mean     value                  1 per record         mean of the value over records
#   sum      value                  –                    total of the value
#   count    1 per record           –                    number of records
#   ratio    value                  `per` column         scale * sum(value) / sum(per), e.g. % or per-100-km rates
#
# A layer's optional `where` (column -> values) keeps only matching rows for that layer, so one table of sightings
# gives one layer per species: where: {Species: [Humpback whale]}.
#
# A connector with `static: true` has no date column: a field that does not change with time, such as depth. Each
# square's records are combined once and the value is shown in every month.
#
# `value` and `per` are a column name or a list of columns that are added together. Specs hold no code: filters are
# column/value lists and `dates` a from/to range, so a connector cannot run anything on the machine that reads it.
#
# The built output of connector <id> is <out_dir>/<id>.rds: the spec, the layer tables (cell, month, num, den), a
# record count, the date range, the fingerprint of the input it was built from, and a status (ok or the error).
# See README.md, Section 7, for the spec fields with an example; scripts/refresh_sources.R runs every connector.
#
# A datamatch source (source.type: datamatch) downloads gridded environmental fields with the datamatch R package
# (github.com/chross22/datamatch) over the region's bounding box and puts each month on the app grid, as
# scripts/grid_to_csv.R does for files: averaged where the download is finer than the grid, interpolated where coarser.
# service: copernicus (monthly Copernicus Marine products; needs an account), erddap (daily NOAA satellite products
# such as MUR SST and VIIRS chlorophyll; no account) or hycom (the HYCOM ocean model over OPeNDAP, 1994 to 2024; no
# account). ERDDAP and HYCOM days are fetched a few at a time and averaged into months, optionally every step_days-th
# day only, so a year of daily data never has to fit in memory at once. A HYCOM day is one snapshot (12:00 UTC), not a
# daily mean; `archive` is GLBv53X (the 1994-2015 reanalysis, one consistent run) or continuous (the reanalysis, then
# the operational runs to September 2024; the change of run is a seam in the series).
# Nothing passes through the app's upload. Its records have the columns lon, lat, date and one column per variable,
# so its spec needs no columns. It is fetched again only when the spec changes. docs/01-setup-and-data-sources.md,
# Section 6.1.
#
# Data kept elsewhere: a cloud-synced folder (OneDrive, Google Drive, Dropbox, Box) or a mounted network share is an
# ordinary folder on disk, so a file or folder source reads it and picks up files as they sync (cloud_folders() finds
# them for the app's form). A share link to a single file (OneDrive, SharePoint, Dropbox, Google Drive) is a url source:
# direct_url() turns it into its direct-download form. A server reached over SFTP is a server source (source.type:
# server, host, path, optional port, key and pattern): files are listed and fetched with the system sftp command and
# an SSH key, never a password, so nothing secret is stored in the spec. docs/01-setup-and-data-sources.md, Section 6.6.

suppressMessages({ library(data.table); library(yaml) })

CONNECTOR_STATS <- c("mean", "sum", "count", "ratio")
SOURCE_TYPES <- c("file", "folder", "url", "server", "datamatch", "obis")
DATE_FORMATS <- c("%Y-%m-%d", "%Y-%m-%d %H:%M:%S", "%Y-%m-%dT%H:%M:%S", "%m/%d/%Y", "%m/%d/%y", "%d-%b-%y", "%d-%b-%Y",
                  "%Y/%m/%d", "%d/%m/%Y", "%b %d %Y")

# ---- Spec ----------------------------------------------------------------------------------------------------------
read_spec <- function(path) {
  s <- yaml::read_yaml(path)
  s$spec_file <- normalizePath(path)
  if (is.null(s$id)) s$id <- tools::file_path_sans_ext(basename(path))
  s
}

# Problems with a spec, as a character vector (empty when the spec is usable).
check_spec <- function(s) {
  e <- character()
  if (!grepl("^[a-z0-9_]+$", s$id %||% "")) e <- c(e, "id must be lower-case letters, digits and _")
  if (is.null(s$name)) e <- c(e, "name is missing")
  src <- s$source
  if (is.null(src$type) || !src$type %in% SOURCE_TYPES) e <- c(e, paste("source.type must be one of", paste(SOURCE_TYPES, collapse = ", ")))
  else if (src$type %in% c("file", "folder") && is.null(src$path)) e <- c(e, "source.path is missing")
  else if (src$type == "url" && !grepl("^(https?|ftps?)://", src$url %||% "")) e <- c(e, "source.url must start with https://, http://, ftp:// or ftps://")
  else if (src$type == "server" && (!nzchar(src$host %||% "") || !nzchar(src$path %||% ""))) e <- c(e, "a server source needs source.host (user@host) and source.path")
  else if (src$type == "datamatch") {
    if (!length(src$vars)) e <- c(e, "source.vars is missing (datamatch names such as SST; datamatch::variable_dictionary())")
    if (!tolower(src$service %||% "copernicus") %in% c("copernicus", "erddap", "hycom")) e <- c(e, "source.service must be copernicus, erddap or hycom")
    y <- suppressWarnings(as.integer(unlist(src$years)))
    if (!length(y) || anyNA(y) || length(y) > 2) e <- c(e, "source.years must be a year or [first, last]")
  }
  else if (src$type == "obis") {
    if (!length(unlist(src$taxa))) e <- c(e, "source.taxa is missing (scientific names, e.g. Calanus finmarchicus)")
    y <- suppressWarnings(as.integer(unlist(src$years)))
    if (length(y) && (anyNA(y) || length(y) > 2)) e <- c(e, "source.years must be a year or [first, last]")
    if (!is.null(src$bbox) && length(unlist(src$bbox)) != 4) e <- c(e, "source.bbox must be [west, south, east, north]")
  }
  if (!src$type %in% c("datamatch", "obis")) for (k in c("lat", "lon", if (!isTRUE(s$static)) "date")) if (is.null(s$columns[[k]])) e <- c(e, sprintf("columns.%s is missing", k))
  if (!length(s$layers) && is.null(s$survey)) e <- c(e, "no layers")
  if (!is.null(s$survey)) {
    if (!nzchar(s$survey$species %||% "")) e <- c(e, "survey.species is missing (the species column)")
    if (!is.null(s$survey$distance) && !(s$survey$distance_units %||% "m") %in% c("m", "km", "nmi")) e <- c(e, "survey.distance_units must be m, km or nmi")
  }
  for (k in c("from", "to")) if (!is.null(s$dates[[k]]) && is.na(suppressWarnings(as.Date(as.character(s$dates[[k]]), "%Y-%m-%d"))))
    e <- c(e, sprintf("dates.%s must be a date, YYYY-MM-DD", k))
  for (L in s$layers) {
    if (!grepl("^[a-z0-9_]+$", L$id %||% "")) e <- c(e, "every layer needs an id (lower-case letters, digits, _)")
    if (!(L$stat %||% "") %in% CONNECTOR_STATS) e <- c(e, sprintf("layer %s: stat must be one of %s", L$id, paste(CONNECTOR_STATS, collapse = ", ")))
    if (!identical(L$stat, "count") && is.null(L$value)) e <- c(e, sprintf("layer %s: value is missing", L$id))
    if (identical(L$stat, "ratio") && is.null(L$per)) e <- c(e, sprintf("layer %s: a ratio needs per", L$id))
  }
  e
}

# ---- Input -----------------------------------------------------------------------------------------------------------
# The files a connector reads now (a folder: every file matching its pattern).
source_files <- function(s) {
  src <- s$source
  if (src$type == "file") return(path.expand(src$path))
  if (src$type == "folder") return(sort(list.files(path.expand(src$path), pattern = src$pattern %||% "\\.(csv|tsv|txt)$",
                                                   full.names = TRUE, recursive = isTRUE(src$recursive))))
  character()
}

# A fingerprint of the input: file sizes and modification times, or the web server's ETag / Last-Modified. A web
# source that gives neither is fetched again every `refresh_minutes` (default 60).
source_fingerprint <- function(s) {
  if (s$source$type == "datamatch") return(paste("datamatch", jsonlite::toJSON(s$source, auto_unbox = TRUE)))   # fixed until the spec changes
  if (s$source$type == "obis")   # the spec, and a stamp that changes every refresh_days: OBIS gains datasets over time
    return(paste("obis", jsonlite::toJSON(s$source, auto_unbox = TRUE), floor(as.numeric(Sys.time()) / (86400 * (s$source$refresh_days %||% 30)))))
  if (s$source$type == "server") {   # names, sizes and times of the remote files
    l <- sftp_list(s$source); return(paste("server", s$source$host, paste(l$name, l$size, l$mtime, collapse = "|")))
  }
  if (s$source$type == "url") {
    h <- tryCatch(curl::curl_fetch_memory(direct_url(s$source$url), handle = curl::new_handle(nobody = TRUE, timeout = 20)),
                  error = function(e) NULL)
    hd <- if (is.null(h)) "" else paste(grep("^(etag|last-modified):", strsplit(rawToChar(h$headers), "\r\n")[[1]],
                                            ignore.case = TRUE, value = TRUE), collapse = "|")
    if (!nzchar(hd)) hd <- format(floor(as.numeric(Sys.time()) / (60 * (s$source$refresh_minutes %||% 60))))
    return(paste("url", s$source$url, hd))
  }
  f <- source_files(s)
  if (!length(f)) return("no files")
  i <- file.info(f)
  paste(c(basename(f), i$size, format(as.numeric(i$mtime))), collapse = "|")
}

# The columns a connector uses: positions, date, filters, and every layer's value, per and where columns. Only these
# are read from a table, so a wide file (a survey track with 150 columns) is read in a fraction of the time and memory.
spec_columns <- function(s) unique(as.character(unlist(c(s$columns[c("lat", "lon", "date")], names(s$filter),
  lapply(s$layers, function(L) c(L$value, L$per, names(L$where))),
  s$survey[c("species", "names", "number", "distance", "sighting_lat", "sighting_lon")], names(s$survey$on_effort)))))

read_records <- function(s, grid = NULL) {
  src <- s$source
  if (src$type == "datamatch") return(fetch_datamatch(src, grid))
  if (src$type == "obis") return(fetch_obis(src, grid))
  cols <- spec_columns(s)
  if (identical(s$survey$clean, "narwcr")) { sc <- cols; cols <- function(h) unique(c(intersect(sc, h), narwcr_columns(h))) }   # the columns narwcr uses
  rd <- function(x) { h <- names(fread(x, nrows = 0, sep = src$delimiter %||% "auto"))   # header only; missing columns are reported later
    fread(x, showProgress = FALSE, sep = src$delimiter %||% "auto", na.strings = c("", "NA", "NaN"), select = if (is.function(cols)) cols(h) else intersect(cols, h)) }
  if (src$type == "url") {
    tmp <- tempfile(fileext = ".csv"); on.exit(unlink(tmp))
    curl::curl_download(direct_url(src$url), tmp, handle = curl::new_handle(timeout = 120))
    return(rd(tmp))
  }
  if (src$type == "server") {
    f <- sftp_get(src)
    if (!length(f)) stop("no matching files on ", src$host, " at ", src$path)
    return(rbindlist(lapply(f, rd), fill = TRUE))
  }
  f <- source_files(s)
  if (!length(f)) stop("no input files found at ", src$path)
  rbindlist(lapply(f, rd), fill = TRUE)
}

# A datamatch download over the grid's bounding box, as a table: lon, lat (grid square centers), date (first of the
# month) and one column per variable, each month averaged or interpolated onto the grid.
fetch_datamatch <- function(src, grid) {
  if (!requireNamespace("datamatch", quietly = TRUE))
    stop("the datamatch package is not installed; install it with remotes::install_github(\"chross22/datamatch\")")
  if (is.null(grid)) stop("a datamatch source needs the app grid")
  if (identical(tolower(src$service %||% "copernicus"), "erddap")) return(fetch_erddap(src, grid))
  if (identical(tolower(src$service %||% "copernicus"), "hycom")) return(fetch_hycom(src, grid))
  y <- as.integer(unlist(src$years)); vars <- unlist(src$vars)
  pad <- 2 * grid$res   # a margin, so squares on the edge of the region have neighbors to interpolate from
  bb <- list(xmin = grid$xmin - pad, xmax = grid$xmax + pad, ymin = grid$ymin - pad, ymax = grid$ymax + pad)
  x <- datamatch::accessCopernicus(vars = vars, years = seq(min(y), max(y)), months = as.integer(unlist(src$months %||% 1:12)),
                                   bounding_box = bb, depth = as.numeric(unlist(src$depth %||% c(0, 1))),
                                   n_workers = as.integer(src$workers %||% 4))
  xy <- sf::st_coordinates(x); a <- sf::st_drop_geometry(x)
  vars <- intersect(vars, names(a))
  if (!length(vars)) stop("datamatch returned none of the requested variables")
  d <- data.table(x = xy[, 1], y = xy[, 2], date = as.Date(sprintf("%d-%02d-01", as.integer(a$YEAR), as.integer(a$MONTH))))
  for (v in vars) d[[v]] <- as.numeric(a[[v]])
  d <- d[, lapply(.SD, mean, na.rm = TRUE), by = .(x, y, date), .SDcols = vars]   # one value per point and month
  tmpl <- terra::rast(xmin = grid$xmin, xmax = grid$xmax, ymin = grid$ymin, ymax = grid$ymax, resolution = grid$res, crs = "EPSG:4326")
  step <- stats::median(diff(sort(unique(round(d$x, 6)))))
  method <- if (is.finite(step) && step > 1.5 * grid$res) "bilinear" else "average"
  cxy <- terra::xyFromCell(tmpl, seq_len(terra::ncell(tmpl)))
  rbindlist(lapply(split(d, by = "date"), function(m) {
    r <- terra::rast(as.data.frame(m[, c("x", "y", vars), with = FALSE]), type = "xyz", crs = "EPSG:4326", digits = 4)
    g <- terra::resample(r, tmpl, method = method)
    out <- data.table(lon = cxy[, 1], lat = cxy[, 2], date = m$date[1])
    for (v in vars) out[[v]] <- terra::values(g[[v]], mat = FALSE)
    out[Reduce(`|`, lapply(vars, function(v) is.finite(out[[v]])))]
  }))
}

# Daily ERDDAP fields (datamatch::accessERDDAP) as monthly means on the app grid. Days are requested `chunk` at a time
# (a MUR day over the Gulf of Maine is about 140,000 points); each chunk is added into running sums per grid square and
# month and then dropped. Both shipped products are finer than a 1/12 degree grid, so points are averaged into the
# square they fall in. Days outside the dataset's record, or not yet published, are skipped.
fetch_erddap <- function(src, grid, chunk = 5L) {
  ds <- src$dataset %||% "MUR"; vars <- unlist(src$vars)
  cat_ds <- tryCatch(datamatch::erddap_datasets()[[ds]], error = function(e) NULL)
  if (is.null(cat_ds)) stop("unknown ERDDAP dataset '", ds, "'; one of ", paste(names(datamatch::erddap_datasets()), collapse = ", "))
  first <- as.Date(cat_ds$start %||% "1900-01-01")
  last <- min(if (length(cat_ds$end) && !is.na(cat_ds$end)) as.Date(cat_ds$end) else Sys.Date() - 3, Sys.Date() - 3)   # recent days may not be out yet
  days <- source_days(src, first, last, ds)
  bb <- list(xmin = grid$xmin, xmax = grid$xmax, ymin = grid$ymin, ymax = grid$ymax)
  daily_to_monthly(days, grid, vars, ds, chunk, function(k) datamatch::accessERDDAP(vars = vars, dates = k, bounding_box = bb, dataset = ds))
}

# HYCOM (datamatch::accessHYCOM over OPeNDAP) as monthly means on the app grid. The GLBv0.08 grid (0.08 degree in
# longitude, 0.04 in latitude) is finer than a 1/12 degree square, so points are averaged into the square they fall in.
# Each day is one 12:00 UTC snapshot; the month is the mean of the snapshots taken (every step_days-th day).
HYCOM_RECORD <- c(GLBv53X = "1994-01-01/2015-12-31", continuous = "1994-01-01/2024-09-05")
fetch_hycom <- function(src, grid, chunk = 5L) {
  arch <- src$archive %||% "continuous"
  if (!arch %in% c(names(HYCOM_RECORD), tryCatch(names(datamatch::hycom_archives()), error = function(e) character())))
    stop("unknown HYCOM archive '", arch, "'; GLBv53X (reanalysis) or continuous")
  rec <- if (arch %in% names(HYCOM_RECORD)) as.Date(strsplit(HYCOM_RECORD[[arch]], "/")[[1]])
         else { a <- datamatch::hycom_archives()[[arch]]; as.Date(c(a$start, a$end)) }
  vars <- unlist(src$vars); days <- source_days(src, rec[1], rec[2], paste("HYCOM", arch))
  bb <- list(xmin = grid$xmin, xmax = grid$xmax, ymin = grid$ymin, ymax = grid$ymax)
  daily_to_monthly(days, grid, vars, paste("HYCOM", arch), chunk, function(k)
    suppressWarnings(datamatch::accessHYCOM(vars = vars, dates = k, bounding_box = bb, archive = arch, frequency = "daily", hour = 12L)))
}

# The days a daily source reads: every step_days-th day of the requested years and months, inside the record.
source_days <- function(src, first, last, what) {
  y <- as.integer(unlist(src$years)); mons <- as.integer(unlist(src$months %||% 1:12)); step <- max(1L, as.integer(src$step_days %||% 1))
  days <- do.call(c, lapply(seq(min(y), max(y)), function(yy) do.call(c, lapply(mons, function(m) {
    d <- seq(as.Date(sprintf("%d-%02d-01", yy, m)), by = "day", length.out = 31); d <- d[format(d, "%m") == sprintf("%02d", m)]
    d[seq(1, length(d), by = step)] }))))
  days <- days[days >= first & days <= last]
  if (!length(days)) stop(sprintf("no days of %s in the requested years (the record runs %s to %s)", what, first, last))
  days
}

# Daily fields, read `chunk` days at a time by get(days), added into running sums per grid square and month and then
# dropped, so a long series never has to fit in memory. Returns lon, lat (square centres), date and one mean per variable.
daily_to_monthly <- function(days, grid, vars, what, chunk, get) {
  acc <- NULL
  for (k in split(days, ceiling(seq_along(days) / chunk))) {
    x <- get(k)
    if (!nrow(x)) next
    xy <- sf::st_coordinates(x); a <- sf::st_drop_geometry(x)
    d <- data.table(cell = grid_cell(xy[, 1], xy[, 2], grid), date = as.Date(sprintf("%d-%02d-01", as.integer(a$YEAR), as.integer(a$MONTH))))
    for (v in intersect(vars, names(a))) { d[[paste0("s_", v)]] <- as.numeric(a[[v]]) }
    d <- d[!is.na(cell)]
    sc <- grep("^s_", names(d), value = TRUE)
    g <- d[, c(lapply(.SD, function(z) sum(z, na.rm = TRUE)), setNames(lapply(.SD, function(z) sum(!is.na(z))), sub("^s_", "n_", sc))),
           by = .(cell, date), .SDcols = sc]
    acc <- rbind(acc, g)[, lapply(.SD, sum), by = .(cell, date)]
    rm(x, a, d, g); invisible(gc(FALSE))
    message(format(Sys.time(), "%H:%M:%S"), "  ", what, " ", format(min(k)), " to ", format(max(k)), " done")
  }
  if (is.null(acc)) stop(what, " returned no data for the requested days")
  nc <- round((grid$xmax - grid$xmin) / grid$res)
  out <- data.table(lon = grid$xmin + ((acc$cell - 1) %% nc + 0.5) * grid$res, lat = grid$ymax - ((acc$cell - 1) %/% nc + 0.5) * grid$res, date = acc$date)
  for (v in vars) if (paste0("s_", v) %in% names(acc)) out[[v]] <- ifelse(acc[[paste0("n_", v)]] > 0, acc[[paste0("s_", v)]] / acc[[paste0("n_", v)]], NA_real_)
  out
}

# ---- OBIS --------------------------------------------------------------------------------------------------------------
# Species occurrence records from OBIS, the Ocean Biodiversity Information System (obis.org; api.obis.org/v3, no
# account). A source names one or more taxa (scientific names; a genus or family includes everything under it), the
# years, and optionally a bounding box (default: the map area). Records come in pages of `page` (at most 10,000), sorted
# by record id, and are fetched again every refresh_days (default 30) as new datasets are published. Absence records
# and records OBIS's quality checks dropped are left out. Each record keeps its position, date (the middle of its
# event date) and name, a 1 in the column of each requested taxon it belongs to (obis_<taxon>), and the individual count
# where the dataset gives one. OBIS records are presence records from many surveys: their number in a square shows
# where sampling and reporting happened as much as where the animal is. docs/01-setup-and-data-sources.md, Section 6.7.
OBIS_API <- "https://api.obis.org/v3"

obis_get <- function(path, query = list(), timeout = 120) {
  q <- paste(names(query), vapply(query, function(v) curl::curl_escape(as.character(v)), ""), sep = "=", collapse = "&")
  u <- paste0(OBIS_API, "/", path, if (nzchar(q)) paste0("?", q))
  r <- curl::curl_fetch_memory(u, handle = curl::new_handle(timeout = timeout, useragent = "SeaDataExplorer"))
  if (r$status_code != 200) stop(sprintf("OBIS answered %d for %s", r$status_code, path))
  jsonlite::fromJSON(rawToChar(r$content), simplifyVector = TRUE)
}
obis_slug <- function(x) gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", tolower(x)))
obis_box <- function(src, grid) {
  b <- unlist(src$bbox)   # [west, south, east, north]
  if (length(b) != 4) { if (is.null(grid)) stop("an OBIS source needs source.bbox or the app grid"); b <- c(grid$xmin, grid$ymin, grid$xmax, grid$ymax) }
  sprintf("POLYGON((%s %s,%s %s,%s %s,%s %s,%s %s))", b[1], b[2], b[3], b[2], b[3], b[4], b[1], b[4], b[1], b[2])
}
obis_query <- function(src, grid, taxon) {
  y <- as.integer(unlist(src$years))
  c(list(scientificname = taxon, geometry = obis_box(src, grid)),
    if (length(y)) list(startdate = sprintf("%d-01-01", min(y)), enddate = sprintf("%d-12-31", max(y))))
}
# How many records OBIS holds for each taxon over the area and years, and the name OBIS knows it by (NA: not found).
obis_check <- function(src, grid) {
  rbindlist(lapply(unlist(src$taxa), function(t) {
    tx <- tryCatch(obis_get(paste0("taxon/", curl::curl_escape(t)), timeout = 30)$results, error = function(e) NULL)
    n <- if (length(tx) && NROW(tx)) tryCatch(obis_get("occurrence", c(obis_query(src, grid, t), size = 0), timeout = 60)$total, error = function(e) NA) else 0
    data.table(taxon = t, found = length(tx) > 0 && NROW(tx) > 0, rank = if (length(tx) && NROW(tx)) tx$taxonRank[1] else NA_character_, records = n)
  }))
}
fetch_obis <- function(src, grid, page = 10000L) {
  taxa <- unlist(src$taxa); flds <- "id,decimalLongitude,decimalLatitude,date_mid,eventDate,individualCount,scientificName"
  out <- list()
  for (t in taxa) {
    after <- NULL; got <- 0
    repeat {
      r <- obis_get("occurrence", c(obis_query(src, grid, t), list(size = page, fields = flds), if (!is.null(after)) list(after = after)))
      x <- as.data.table(r$results); if (!nrow(x)) break
      got <- got + nrow(x); after <- x$id[nrow(x)]
      for (k in setdiff(c("date_mid", "eventDate", "individualCount", "scientificName"), names(x))) x[[k]] <- NA
      date <- as.Date(as.POSIXct(as.numeric(x$date_mid) / 1000, origin = "1970-01-01", tz = "UTC"))
      miss <- is.na(date); date[miss] <- suppressWarnings(as.Date(substr(as.character(x$eventDate[miss]), 1, 10)))
      out[[length(out) + 1]] <- data.table(id = x$id, lon = as.numeric(x$decimalLongitude), lat = as.numeric(x$decimalLatitude), date = date,
        name = as.character(x$scientificName), individuals = suppressWarnings(as.numeric(x$individualCount)), taxon = t)
      message(format(Sys.time(), "%H:%M:%S"), "  OBIS ", t, ": ", format(got, big.mark = ","), " of ", format(r$total, big.mark = ","), " records")
      if (nrow(x) < page) break
    }
  }
  if (!length(out)) stop("OBIS has no records of ", paste(taxa, collapse = ", "), " in this area and these years")
  d <- rbindlist(out)
  # A record under two requested taxa (a species and its genus) is kept once, with a 1 in each taxon's column.
  for (t in taxa) { k <- paste0("obis_", obis_slug(t)); ids <- d$id[d$taxon == t]; d[, (k) := as.numeric(id %in% ids)] }
  unique(d[, !"taxon"], by = "id")
}

# ---- Surveys with effort ------------------------------------------------------------------------------------------
# A survey table (survey: in the spec) holds a ship or aircraft track, one row per position fix, with sightings in the
# rows where the species column is filled, as in NARWC-format data read by the narwcr package (LEGTYPE, LEGSTAGE,
# SPECCODE, NUMBER, TRKDIST) and in the Maine DMR exports. Fields:
#
#   species        column naming the species of a sighting (a code or a name); rows where it is empty are track only
#   names          optional column of species names, used for labels when `species` holds codes
#   species_list   which species get layers (default: the 6 seen most often)
#   number         optional group-size column (missing or blank: 1 animal)
#   distance       optional column of the distance travelled since the previous fix; distance_units m, km or nmi
#   on_effort      column -> values marking rows on effort, e.g. {LEGTYPE: [2]} (narwcr's default) or
#                  {LEGTYPE_BK: [1, 2, 3]} (dsmfit's, used for the Maine DMR build). Default: every row
#   max_step_km    steps longer than this are gaps in the track, not effort (default 2)
#   sighting_lat, sighting_lon   optional animal position (S_LAT, S_LONG); the fix position where these are blank
#
# Layers, with a distance column: survey effort (km on effort), and per species: seen in surveyed squares (the share
# of square-months with effort in which the species was sighted on effort; 0 where surveyed and not seen, empty where
# not surveyed), animals per 100 km on effort, and every sighting (count, on or off effort). Without a distance
# column: sightings and animals per species, with no effort. docs/01-setup-and-data-sources.md, Section 6.3.
survey_layers <- function(sv, d, cell, month, keep, keep_t, grid) {
  n <- nrow(d); col <- function(k) { if (!k %in% names(d)) stop("column not found: ", k); d[[k]] }
  sp <- trimws(as.character(col(sv$species))); has <- !is.na(sp) & nzchar(sp) & sp != "NA"
  nm <- if (!is.null(sv$names)) trimws(as.character(col(sv$names))) else sp
  cnt <- if (!is.null(sv$number)) suppressWarnings(as.numeric(col(sv$number))) else rep(1, n); cnt[is.na(cnt)] <- 1
  on <- rep(TRUE, n)
  for (k in names(sv$on_effort)) on <- on & as.character(col(k)) %in% as.character(unlist(sv$on_effort[[k]]))
  scell <- cell
  if (!is.null(sv$sighting_lat) && !is.null(sv$sighting_lon)) {
    sc <- grid_cell(suppressWarnings(as.numeric(col(sv$sighting_lon))), suppressWarnings(as.numeric(col(sv$sighting_lat))), grid)
    scell <- ifelse(is.na(sc), cell, sc)
  }
  sg <- data.table(cell = scell, month = month, sp = sp, name = nm, n = cnt, on = on)[has & keep_t & !is.na(scell)]
  lst <- unlist(sv$species_list) %||% names(sort(table(sg$sp), decreasing = TRUE))[seq_len(min(6, uniqueN(sg$sp)))]
  lab <- function(v) { x <- sg$name[sg$sp == v]; if (length(x)) names(sort(table(x), decreasing = TRUE))[1] else v }
  slug <- function(x) gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", tolower(x)))
  out <- list()
  eff <- NULL
  if (!is.null(sv$distance)) {
    km <- suppressWarnings(as.numeric(col(sv$distance))) * c(m = 1e-3, km = 1, nmi = 1.852)[[sv$distance_units %||% "m"]]
    ok <- keep & on & !is.na(km) & km >= 0 & km <= (sv$max_step_km %||% 2)
    eff <- data.table(cell = cell[ok], month = month[ok], km = km[ok])[, .(km = sum(km)), by = .(cell, month)][km > 0]
    out$effort_km <- list(meta = list(id = "effort_km", label = "Survey effort (km on effort)", units = "km", stat = "sum"),
                          table = eff[, .(cell, month, num = km, den = 0)])
  }
  for (v in lst) {
    x <- sg[sp == v]; L <- lab(v); id <- slug(v)
    if (!is.null(eff)) {
      xo <- x[on == TRUE, .(s = .N, a = sum(n)), by = .(cell, month)]
      m <- merge(eff, xo, by = c("cell", "month"), all.x = TRUE); m[is.na(s), `:=`(s = 0, a = 0)]
      out[[paste0(id, "_seen")]] <- list(meta = list(id = paste0(id, "_seen"), label = paste0(L, ": seen in surveyed squares"),
        units = "% of surveyed square-months", stat = "ratio", scale = 100), table = m[, .(cell, month, num = as.numeric(s > 0), den = 1)])
      out[[paste0(id, "_rate")]] <- list(meta = list(id = paste0(id, "_rate"), label = paste0(L, ": animals per 100 km on effort"),
        units = "animals per 100 km", stat = "ratio", scale = 100), table = m[, .(cell, month, num = a, den = km)])
    } else
      out[[paste0(id, "_animals")]] <- list(meta = list(id = paste0(id, "_animals"), label = paste0(L, ": animals"), units = "animals", stat = "sum"),
        table = x[, .(num = sum(n), den = 0), by = .(cell, month)])
    out[[paste0(id, "_sightings")]] <- list(meta = list(id = paste0(id, "_sightings"), label = paste0(L, ": sightings (all)"), units = "sightings", stat = "count"),
      table = x[, .(num = as.numeric(.N), den = 0), by = .(cell, month)])
  }
  out
}

# Survey data cleaned with the narwcr package (survey.clean: narwcr) before mapping: read_narwc() puts the columns on
# the NARWC handbook names and units, fill_narwc() fills survey-state columns left blank until they change (sea state,
# visibility, glare; never a sighting), and flag_effort() marks each record on or off effort by the CETAP standard:
# LEGTYPE in survey.narwcr.legtype (narwcr's default 2, line transect), Beaufort at most max_beaufort (3), visibility
# at least min_visibility_nmi (2 nmi) and, for aircraft, altitude below max_alt_m (366 m; null for ships). Species
# names, when the spec names a names column, are kept from the raw table, since narwcr keeps the code only. Returns the
# cleaned table and the survey and column settings that point at narwcr's names (LATITUDE, SPECCODE, TRKDIST in m,
# OnOff.Effort). Reference: Kenney (2023), the NARWC database guide; docs/01-setup-and-data-sources.md, Section 6.3.
# The columns of a header that narwcr reads: those its own mapping renames (narwc_column_mapping() on a one-row table)
# and those already spelled as a handbook name or alias, compared without case or separators. Reading only these keeps
# a wide survey export (150 columns) to the twenty or so the cleaning uses.
narwcr_columns <- function(h) {
  if (!requireNamespace("narwcr", quietly = TRUE)) return(h)
  one <- as.data.frame(setNames(rep(list(NA), length(h)), h))
  m <- tryCatch(narwcr::narwc_column_mapping(suppressWarnings(narwcr::read_narwc(one, drop_missing_position = FALSE, quiet = TRUE))), error = function(e) NULL)
  sch <- narwcr::narwc_schema(); norm <- function(x) toupper(gsub("[^A-Za-z0-9]", "", x))
  known <- norm(c(sch$required, sch$optional, names(sch$aliases), "DATE"))
  unique(c(m$original, h[norm(h) %in% known]))
}

clean_narwcr <- function(d, sv) {
  if (!requireNamespace("narwcr", quietly = TRUE)) stop("survey.clean is narwcr, but the narwcr package is not installed")
  o <- sv$narwcr %||% list()
  nm_lookup <- NULL
  if (!is.null(sv$names) && !is.null(sv$species) && all(c(sv$names, sv$species) %in% names(d))) {
    z <- data.table(c = as.character(d[[sv$species]]), n = as.character(d[[sv$names]]))[!is.na(c) & nzchar(c) & !is.na(n) & nzchar(n)]
    nm_lookup <- z[, .N, by = .(c, n)][order(-N)][!duplicated(c)]
  }
  x <- suppressWarnings(narwcr::read_narwc(as.data.frame(d), quiet = TRUE))
  x <- narwcr::fill_narwc(x, quiet = TRUE)
  nul <- function(k, def) if (k %in% names(o)) o[[k]] else def   # a null in the spec drops the criterion
  x <- narwcr::flag_effort(x, max_beaufort = nul("max_beaufort", 3), max_alt_m = nul("max_alt_m", 366),
                           min_visibility_nmi = nul("min_visibility_nmi", 2), legtype_on_effort = as.integer(unlist(o$legtype %||% 2L)))
  x <- as.data.table(x)
  if (!is.null(nm_lookup)) x[, SPECNAME := nm_lookup$n[match(as.character(SPECCODE), nm_lookup$c)]]
  if (!"TRKDIST" %in% names(x)) stop("narwcr found no track distance (TRKDIST); the survey needs one for effort")
  sv2 <- list(species = "SPECCODE", names = if (!is.null(nm_lookup)) "SPECNAME", species_list = sv$species_list, number = if ("NUMBER" %in% names(x)) "NUMBER",
              distance = "TRKDIST", distance_units = "m", on_effort = list(OnOff.Effort = list(1L)), max_step_km = sv$max_step_km,
              sighting_lat = if ("S_LAT" %in% names(x)) "S_LAT", sighting_lon = if ("S_LONG" %in% names(x)) "S_LONG", clean = "narwcr")
  list(data = x, survey = Filter(Negate(is.null), sv2), columns = list(lat = "LATITUDE", lon = "LONGITUDE", date = "DATE"))
}

parse_dates <- function(x, fmt = NULL) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x))
  x <- as.character(x)
  for (f in c(fmt, DATE_FORMATS)) {
    d <- suppressWarnings(as.Date(x, format = f))
    if (mean(!is.na(d[!is.na(x)])) > 0.9) return(d)
  }
  stop("dates in column could not be read; set columns.date_format (e.g. \"%d/%m/%Y\")")
}

# ---- Grid --------------------------------------------------------------------------------------------------------
grid_cell <- function(lon, lat, g) {
  nc <- round((g$xmax - g$xmin) / g$res); nr <- round((g$ymax - g$ymin) / g$res)
  c <- floor((lon - g$xmin) / g$res) + 1; r <- floor((g$ymax - lat) / g$res) + 1
  ok <- !is.na(c) & !is.na(r) & c >= 1 & c <= nc & r >= 1 & r <= nr
  ifelse(ok, (r - 1) * nc + c, NA_integer_)
}
grid_month <- function(date, months) match(as.Date(format(date, "%Y-%m-01")), months)

col_sum <- function(d, cols) {
  cols <- unlist(cols); miss <- setdiff(cols, names(d))
  if (length(miss)) stop("column not found: ", paste(miss, collapse = ", "))
  v <- rep(0, nrow(d)); for (k in cols) v <- v + suppressWarnings(as.numeric(d[[k]]))
  v
}

# ---- Build ---------------------------------------------------------------------------------------------------------
# Build one connector. Returns the built object (also written to out_dir); errors are caught into its status, and the
# previous good layers are kept so a broken feed does not blank the map.
build_source <- function(spec_path, grid, months, out_dir, fingerprint = NULL) {
  s <- read_spec(spec_path)
  out <- file.path(out_dir, paste0(s$id, ".rds"))
  prev <- if (file.exists(out)) tryCatch(readRDS(out), error = function(e) NULL)
  res <- tryCatch({
    bad <- check_spec(s); if (length(bad)) stop(paste(bad, collapse = "; "))
    fp <- fingerprint %||% source_fingerprint(s)
    d <- read_records(s, grid); n_read <- nrow(d)
    for (k in names(s$filter)) {
      if (!k %in% names(d)) stop("filter column not found: ", k)
      d <- d[as.character(d[[k]]) %in% as.character(unlist(s$filter[[k]]))]
    }
    cl <- if (s$source$type %in% c("datamatch", "obis")) list(lat = "lat", lon = "lon", date = "date") else s$columns
    # The date range (dates: from / to) is applied as soon as the table is read, so later steps (narwcr's cleaning, a
    # survey's effort) handle only the chosen dates: for a large archive, the years wanted out of decades.
    if (!isTRUE(s$static) && length(s$dates) && !is.null(s$columns$date) && s$columns$date %in% names(d)) {
      dd <- parse_dates(d[[s$columns$date]], s$columns$date_format); w <- rep(TRUE, nrow(d))
      if (!is.null(s$dates$from)) w <- w & !is.na(dd) & dd >= as.Date(s$dates$from)
      if (!is.null(s$dates$to)) w <- w & !is.na(dd) & dd <= as.Date(s$dates$to)
      d <- d[w]; rm(dd)
    }
    svx <- s$survey   # the survey settings used, pointed at narwcr's column names after cleaning (the spec is kept as written)
    if (identical(svx$clean, "narwcr")) { cn <- clean_narwcr(d, svx); d <- cn$data; svx <- cn$survey; cl <- cn$columns }
    static <- isTRUE(s$static)
    for (k in c(cl$lat, cl$lon, if (!static) cl$date)) if (!k %in% names(d)) stop("column not found: ", k)
    date <- if (static) rep(as.Date(NA), nrow(d)) else parse_dates(d[[cl$date]], cl$date_format)
    cell <- grid_cell(as.numeric(d[[cl$lon]]), as.numeric(d[[cl$lat]]), grid)
    month <- if (static) rep(1L, nrow(d)) else grid_month(date, months)   # static: one slot, shown in every month
    keep_t <- !is.na(month)
    # Optional date range (dates: from / to, YYYY-MM-DD), e.g. to keep only the publicly released years.
    if (!static && !is.null(s$dates$from)) keep_t <- keep_t & !is.na(date) & date >= as.Date(s$dates$from)
    if (!static && !is.null(s$dates$to)) keep_t <- keep_t & !is.na(date) & date <= as.Date(s$dates$to)
    keep <- keep_t & !is.na(cell)
    layers <- lapply(s$layers, function(L) {
      num <- switch(L$stat, count = rep(1, nrow(d)), col_sum(d, L$value))
      if (identical(L$stat, "sum") && !is.null(L$scale)) num <- num * L$scale   # the app shows sums as they are
      den <- switch(L$stat, mean = rep(1, nrow(d)), ratio = col_sum(d, L$per), rep(0, nrow(d)))
      ok <- keep & !is.na(num) & !is.na(den)
      # where: column -> values, for this layer only, e.g. where: {Species: [Humpback whale]} for one species' sightings.
      for (k in names(L$where)) { if (!k %in% names(d)) stop("column not found: ", k); ok <- ok & as.character(d[[k]]) %in% as.character(unlist(L$where[[k]])) }
      t <- data.table(cell = cell[ok], month = month[ok], num = num[ok], den = den[ok])[, .(num = sum(num), den = sum(den)), by = .(cell, month)]
      # OBIS: a square-month with records of other names only is left empty for this name, not shown as 0 (presence records).
      if (identical(s$source$type, "obis")) t <- t[num > 0]
      list(meta = L, table = t)
    })
    names(layers) <- vapply(s$layers, `[[`, "", "id")
    if (!is.null(svx)) layers <- c(layers, survey_layers(svx, d, cell, month, keep, keep_t, grid))
    msg <- sprintf("%s of %s rows placed on the map", format(sum(keep), big.mark = ","), format(n_read, big.mark = ","))
    if (!is.null(s$survey) && !is.null(layers$effort_km))   # a survey: effort and sightings, the figures a user checks
      msg <- sprintf("%s%s km on effort; %s sightings of %d species mapped", if (identical(s$survey$clean, "narwcr")) "Cleaned with narwcr. " else "", format(round(sum(layers$effort_km$table$num)), big.mark = ","),
                     format(sum(vapply(layers[grep("_sightings$", names(layers))], function(l) sum(l$table$num), 0)), big.mark = ","),
                     length(grep("_sightings$", names(layers))))
    list(id = s$id, spec = s, layers = layers, status = "ok", message = msg,
         n_read = n_read, n_placed = sum(keep), dates = if (!static && any(keep)) range(date[keep]) else NULL,
         fingerprint = fp, built = Sys.time())
  }, error = function(e) {
    p <- prev %||% list(id = s$id, spec = s, layers = list())
    p$spec <- s; p$status <- "error"; p$message <- conditionMessage(e); p$built <- Sys.time()
    if (identical(s$source$type, "datamatch") && identical(tolower(s$source$service %||% "copernicus"), "copernicus"))   # most Copernicus failures are setup: account, login, or the Toolbox not found
      p$message <- paste(p$message, "If this is about the Copernicus login or the copernicusmarine program, see Data tab \u2192 Add a data source \u2192",
                         "How to set up Copernicus access (setup guide, Section 6.1.2).")
    p$fingerprint <- fingerprint %||% "error"   # retried on the next change or refresh
    p
  })
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(out, ".tmp"); saveRDS(res, tmp); file.rename(tmp, out)   # atomic swap: the app never reads half a file
  res
}

# Start building a connector in a separate R process (a plain Rscript, independent of the app), so a long download
# does not hold up the app. A placeholder with status "fetching", the process ID and any earlier layers is written
# first; the finished build replaces it. The grid and months go to the process in a small job file beside the output.
build_in_background <- function(spec_path, grid, months, out_dir, fingerprint, root = ".") {
  s <- read_spec(spec_path); out <- file.path(out_dir, paste0(s$id, ".rds"))
  prev <- if (file.exists(out)) tryCatch(readRDS(out), error = function(e) NULL)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  root <- normalizePath(root); out_dir <- normalizePath(out_dir)
  job <- file.path(out_dir, paste0(s$id, ".job"))   # not .rds: the app reads every .rds here as a source
  log <- file.path(out_dir, paste0(s$id, ".log"))
  saveRDS(list(root = root, spec = normalizePath(spec_path), grid = grid, months = months, out_dir = out_dir, fingerprint = fingerprint), job)
  code <- paste0("j <- readRDS(", deparse(job), "); source(file.path(j$root, 'R', 'connectors.R')); ",
                 "b <- build_source(j$spec, j$grid, j$months, j$out_dir, fingerprint = j$fingerprint); ",
                 "cat(format(Sys.time()), b$status, b$message, '\\n'); unlink(", deparse(job), ")")
  # R reads ~/.Rprofile (or the project's, which reads it) at start, e.g. the Copernicus client's location.
  pid <- sys::exec_background(file.path(R.home("bin"), "Rscript"), c("-e", code), std_out = log, std_err = log)
  p <- prev %||% list(id = s$id, spec = s, layers = list())
  p$spec <- s; p$status <- "fetching"; p$fingerprint <- fingerprint; p$built <- Sys.time(); p$pid <- pid; p$log <- log
  p$message <- sprintf("%s (started %s). Layers appear when it finishes; large requests take a while.",
                       if (identical(s$source$type, "obis")) "Downloading from OBIS" else if (identical(s$survey$clean, "narwcr")) "Reading and cleaning with narwcr" else "Downloading with datamatch", format(Sys.time(), "%H:%M"))
  tmp <- paste0(out, ".tmp"); saveRDS(p, tmp); file.rename(tmp, out)
  invisible(p)
}

# Whether a background build is still running (its process exists).
build_running <- function(b) !is.null(b$pid) && isTRUE(tryCatch(tools::pskill(b$pid, 0L), error = function(e) FALSE))

# A background build whose process ended without writing its result: status error, with the end of its log.
mark_failed <- function(b, out) {
  tail_log <- if (!is.null(b$log) && file.exists(b$log)) paste(utils::tail(readLines(b$log, warn = FALSE), 3), collapse = " ") else ""
  b$status <- "error"; b$fingerprint <- "error"; b$built <- Sys.time()
  b$message <- paste("The download stopped before finishing.", tail_log,
                     if (identical(b$spec$source$type, "datamatch") && identical(tolower(b$spec$source$service %||% "copernicus"), "copernicus")) paste("If this is about the Copernicus login or the copernicusmarine program, see Data tab \u2192 Add a data source \u2192",
                     "How to set up Copernicus access (setup guide, Section 6.1.2)."))
  tmp <- paste0(out, ".tmp"); saveRDS(b, tmp); file.rename(tmp, out)
  b
}

# Rebuild every connector whose input changed since its last build (or all, with force). Returns a table of results.
# With background = TRUE (the app), datamatch sources are built in a separate process (build_in_background); one
# already downloading is left alone while its process runs.
refresh_sources <- function(conn_dir, grid, months, out_dir, force = FALSE, background = FALSE, root = ".") {
  specs <- list.files(conn_dir, pattern = "\\.ya?ml$", full.names = TRUE)
  ids <- tools::file_path_sans_ext(basename(specs))
  # Built sources whose spec was deleted are removed.
  for (f in setdiff(list.files(out_dir, pattern = "\\.rds$"), paste0(ids, ".rds"))) file.remove(file.path(out_dir, f))
  if (!length(specs)) return(data.table(id = character(), action = character(), message = character()))   # none left (the last one removed)
  rbindlist(lapply(specs, function(p) {
    s <- tryCatch(read_spec(p), error = function(e) NULL)
    if (is.null(s)) return(data.table(id = basename(p), action = "error", message = "spec could not be read"))
    out <- file.path(out_dir, paste0(s$id, ".rds"))
    prev <- if (file.exists(out)) tryCatch(readRDS(out), error = function(e) NULL)
    fp <- tryCatch(source_fingerprint(s), error = function(e) "error")
    spec_changed <- is.null(prev) || file.info(p)$mtime > prev$built
    if (identical(prev$status, "fetching") && !spec_changed) {
      if (build_running(prev)) return(data.table(id = s$id, action = "fetching", message = prev$message))
      prev <- mark_failed(prev, out)   # ended without replacing the placeholder
      return(data.table(id = s$id, action = "error", message = prev$message))
    }
    if (!force && !spec_changed && identical(fp, prev$fingerprint)) return(data.table(id = s$id, action = "unchanged", message = prev$message))
    if (background && (s$source$type %in% c("datamatch", "obis") || identical(s$survey$clean, "narwcr"))) {
      r <- build_in_background(p, grid, months, out_dir, fp, root)
      return(data.table(id = s$id, action = "fetching", message = r$message))
    }
    r <- build_source(p, grid, months, out_dir, fingerprint = fp)
    data.table(id = s$id, action = if (r$status == "ok") "built" else "error", message = r$message)
  }))
}

# A connector spec written from the app's form (a list) to connectors/<id>.yml.
write_spec <- function(s, conn_dir) {
  s$spec_file <- NULL
  dir.create(conn_dir, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(conn_dir, paste0(s$id, ".yml"))
  yaml::write_yaml(s, path)
  path
}

# ---- Cloud folders, share links and servers -----------------------------------------------------------------------
# Folders on this computer that a sync app or a network share keeps in step with somewhere else, named for the form:
# OneDrive, Google Drive, Dropbox and Box (macOS ~/Library/CloudStorage, the home folder, Windows' OneDrive variables)
# and mounted network shares (smb, afp, nfs, WebDAV) under /Volumes. Disk images and the startup disk are left out.
# Other folders can be listed with options(seadata.cloud_folders = c("Lab share" = "/mnt/lab")).
cloud_folders <- function() {
  home <- path.expand("~")
  cs <- list.dirs(file.path(home, "Library", "CloudStorage"), recursive = FALSE)
  nice <- function(b) { k <- sub("-.*", "", b); rest <- if (grepl("-", b)) sub("^[^-]*-", "", b) else ""
    k <- c(OneDrive = "OneDrive", GoogleDrive = "Google Drive", Dropbox = "Dropbox", Box = "Box")[k] %|NA|% k
    if (nzchar(rest) && rest != "Box") sprintf("%s (%s)", k, rest) else unname(k) }
  out <- setNames(cs, vapply(basename(cs), nice, ""))
  for (d in c(Sys.glob(file.path(home, "OneDrive*")), file.path(home, c("Dropbox", "Google Drive", "Box")),
              Sys.getenv(c("OneDriveCommercial", "OneDriveConsumer", "OneDrive"))))
    if (nzchar(d) && dir.exists(d) && !normalizePath(d) %in% normalizePath(out)) out[basename(d)] <- d
  net <- tryCatch(system2("mount", stdout = TRUE, stderr = FALSE), error = function(e) character(), warning = function(w) character())
  net <- sub("^.* on (/Volumes/.*) \\((smbfs|afpfs|nfs|webdav)[,)].*$", "\\1", grep(" on /Volumes/.* \\((smbfs|afpfs|nfs|webdav)[,)]", net, value = TRUE))
  for (d in net) out[paste("Network drive:", basename(d))] <- d
  out <- c(out, getOption("seadata.cloud_folders"))   # more folders, named, e.g. a Linux mount (in .Rprofile)
  out[dir.exists(out)]
}
`%|NA|%` <- function(a, b) { if (!length(a)) return(b); a <- unname(a); ifelse(is.na(a), b, a) }

# The direct-download address of a share link: Dropbox ?dl=1, Google Drive's uc?export=download, and OneDrive or
# SharePoint download=1. Other addresses are returned unchanged. A link restricted to people in an organization
# still needs a sign-in, which a download cannot give; such a file is better read from the synced folder.
direct_url <- function(u) {
  u <- trimws(u)
  if (grepl("dropbox\\.com/", u)) return(if (grepl("[?&]dl=0", u)) sub("([?&])dl=0", "\\1dl=1", u) else if (grepl("[?&]dl=1", u)) u else paste0(u, if (grepl("\\?", u)) "&" else "?", "dl=1"))
  id <- regmatches(u, regexec("drive\\.google\\.com/(?:file/d/|open\\?id=)([A-Za-z0-9_-]+)", u, perl = TRUE))[[1]]
  if (length(id) == 2) return(paste0("https://drive.google.com/uc?export=download&id=", id[2]))
  if (grepl("1drv\\.ms/|onedrive\\.live\\.com/|sharepoint\\.com/", u) && !grepl("[?&]download=1", u))
    return(paste0(u, if (grepl("\\?", u)) "&" else "?", "download=1"))
  u
}

# SFTP with the system sftp command. BatchMode refuses a password prompt, so a server is reached with an SSH key only
# (the user's own keys in ~/.ssh, or source.key). A host is trusted on first contact (StrictHostKeyChecking=accept-new,
# recorded in ~/.ssh/known_hosts); a host whose key later changes is refused. Option seadata.ssh_options adds ssh
# options. Returns the command's output lines; stops with the server's message on failure.
sftp_run <- function(src, cmds) {
  b <- tempfile(fileext = ".sftp"); on.exit(unlink(b)); writeLines(cmds, b)
  args <- c("-b", b, "-o", "BatchMode=yes", "-o", "ConnectTimeout=20", "-o", "StrictHostKeyChecking=accept-new",
            as.vector(rbind("-o", getOption("seadata.ssh_options", character()))), if (!is.null(src$port)) c("-P", src$port),
            if (nzchar(src$key %||% "")) c("-i", path.expand(src$key)), src$host)
  r <- sys::exec_internal("sftp", args, error = FALSE)
  out <- strsplit(rawToChar(r$stdout), "\n")[[1]]
  if (r$status != 0) { err <- trimws(rawToChar(r$stderr)); stop("sftp to ", src$host, " failed: ", if (nzchar(err)) err else paste(tail(out, 2), collapse = " ")) }
  out
}
sq <- function(p) paste0('"', gsub('"', '\\\\"', p), '"')   # a path quoted for an sftp batch file
# The files a server source reads: its path when that is a file, else the files in that folder matching the pattern.
# A table of name (full remote path), size and mtime.
sftp_list <- function(src) {
  out <- sftp_run(src, paste("ls -ln", sq(src$path)))
  l <- grep("^[-dl][rwxsStT-]{9}", out, value = TRUE)
  f <- strsplit(trimws(l), "\\s+")
  d <- data.table(dir = substr(l, 1, 1) == "d", size = vapply(f, `[`, "", 5), mtime = vapply(f, function(x) paste(x[6:8], collapse = " "), ""),
                  name = vapply(f, function(x) paste(x[-(1:8)], collapse = " "), ""))
  d <- d[dir == FALSE]
  if (nrow(d) == 1 && (d$name == src$path || basename(d$name) == basename(src$path))) { d$name <- src$path; return(d) }   # a file
  d[, name := ifelse(startsWith(name, "/"), name, file.path(sub("/$", "", src$path), basename(name)))]
  d[grepl(src$pattern %||% "\\.(csv|tsv|txt)$", basename(name), ignore.case = TRUE)][order(name)]
}
# Fetch a server source's files into a temporary folder; returns the local paths (first n only, if given).
sftp_get <- function(src, n = Inf) {
  l <- sftp_list(src); if (!nrow(l)) return(character())
  l <- head(l, n); dir <- tempfile("sftp"); dir.create(dir)
  loc <- file.path(dir, make.unique(basename(l$name), sep = "_"))
  sftp_run(src, paste("get", sq(l$name), sq(loc)))
  loc[file.exists(loc)]
}
# Copy local files to a folder on a server (for saving a report there).
sftp_put <- function(src, files, remote_dir) {
  sftp_run(src, c(paste("-mkdir", sq(remote_dir)), paste("put", sq(files), sq(file.path(sub("/$", "", remote_dir), basename(files))))))
  invisible(TRUE)
}

`%||%` <- function(a, b) if (is.null(a)) b else a
