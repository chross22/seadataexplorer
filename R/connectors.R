# Data-source connectors: any tabular point data (one row per record, with a position and a date) described by a short
# YAML file in connectors/, fetched, placed on the app grid, and turned into map layers.
#
# A connector names where the data live (a file, a folder of files, a web address, or a datamatch download), which
# columns hold latitude, longitude and date, optional row filters, and one or more layers. Each layer is a numerator and a denominator per
# grid cell and month, like every other layer in the app:
#
#   stat     numerator              denominator          shown as
#   mean     value                  1 per record         mean of the value over records
#   sum      value                  –                    total of the value
#   count    1 per record           –                    number of records
#   ratio    value                  `per` column         scale * sum(value) / sum(per), e.g. % or per-100-km rates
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
# service: copernicus (monthly Copernicus Marine products; needs an account) or erddap (daily NOAA satellite products
# such as MUR SST and VIIRS chlorophyll; no account). ERDDAP days are fetched a few at a time and averaged into months,
# optionally every step_days-th day only, so a year of daily data never has to fit in memory at once.
# Nothing passes through the app's upload. Its records have the columns lon, lat, date and one column per variable,
# so its spec needs no columns. It is fetched again only when the spec changes. docs/01-setup-and-data-sources.md,
# Section 6.1.

suppressMessages({ library(data.table); library(yaml) })

CONNECTOR_STATS <- c("mean", "sum", "count", "ratio")
SOURCE_TYPES <- c("file", "folder", "url", "datamatch")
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
  else if (src$type == "url" && !grepl("^https?://", src$url %||% "")) e <- c(e, "source.url must start with http:// or https://")
  else if (src$type == "datamatch") {
    if (!length(src$vars)) e <- c(e, "source.vars is missing (datamatch names such as SST; datamatch::variable_dictionary())")
    if (!tolower(src$service %||% "copernicus") %in% c("copernicus", "erddap")) e <- c(e, "source.service must be copernicus or erddap")
    y <- suppressWarnings(as.integer(unlist(src$years)))
    if (!length(y) || anyNA(y) || length(y) > 2) e <- c(e, "source.years must be a year or [first, last]")
  }
  if (!identical(src$type, "datamatch")) for (k in c("lat", "lon", if (!isTRUE(s$static)) "date")) if (is.null(s$columns[[k]])) e <- c(e, sprintf("columns.%s is missing", k))
  if (!length(s$layers)) e <- c(e, "no layers")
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
  if (s$source$type == "url") {
    h <- tryCatch(curl::curl_fetch_memory(s$source$url, handle = curl::new_handle(nobody = TRUE, timeout = 20)),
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

read_records <- function(s, grid = NULL) {
  src <- s$source
  if (src$type == "datamatch") return(fetch_datamatch(src, grid))
  rd <- function(x) fread(x, showProgress = FALSE, sep = src$delimiter %||% "auto", na.strings = c("", "NA", "NaN"))
  if (src$type == "url") {
    tmp <- tempfile(fileext = ".csv"); on.exit(unlink(tmp))
    curl::curl_download(src$url, tmp, handle = curl::new_handle(timeout = 120))
    return(rd(tmp))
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
  y <- as.integer(unlist(src$years)); mons <- as.integer(unlist(src$months %||% 1:12)); step <- max(1L, as.integer(src$step_days %||% 1))
  days <- do.call(c, lapply(seq(min(y), max(y)), function(yy) do.call(c, lapply(mons, function(m) {
    d <- seq(as.Date(sprintf("%d-%02d-01", yy, m)), by = "day", length.out = 31); d <- d[format(d, "%m") == sprintf("%02d", m)]
    d[seq(1, length(d), by = step)] }))))
  days <- days[days >= first & days <= last]
  if (!length(days)) stop(sprintf("no days of %s in the requested years (the record runs %s to %s)", ds, first, last))
  bb <- list(xmin = grid$xmin, xmax = grid$xmax, ymin = grid$ymin, ymax = grid$ymax)
  acc <- NULL
  for (k in split(days, ceiling(seq_along(days) / chunk))) {
    x <- datamatch::accessERDDAP(vars = vars, dates = k, bounding_box = bb, dataset = ds)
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
    message(format(Sys.time(), "%H:%M:%S"), "  ", ds, " ", format(min(k)), " to ", format(max(k)), " done")
  }
  if (is.null(acc)) stop("ERDDAP returned no data for the requested days")
  nc <- round((grid$xmax - grid$xmin) / grid$res)
  out <- data.table(lon = grid$xmin + ((acc$cell - 1) %% nc + 0.5) * grid$res, lat = grid$ymax - ((acc$cell - 1) %/% nc + 0.5) * grid$res, date = acc$date)
  for (v in vars) if (paste0("s_", v) %in% names(acc)) out[[v]] <- ifelse(acc[[paste0("n_", v)]] > 0, acc[[paste0("s_", v)]] / acc[[paste0("n_", v)]], NA_real_)
  out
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
    cl <- if (identical(s$source$type, "datamatch")) list(lat = "lat", lon = "lon", date = "date") else s$columns
    static <- isTRUE(s$static)
    for (k in c(cl$lat, cl$lon, if (!static) cl$date)) if (!k %in% names(d)) stop("column not found: ", k)
    date <- if (static) rep(as.Date(NA), nrow(d)) else parse_dates(d[[cl$date]], cl$date_format)
    cell <- grid_cell(as.numeric(d[[cl$lon]]), as.numeric(d[[cl$lat]]), grid)
    month <- if (static) rep(1L, nrow(d)) else grid_month(date, months)   # static: one slot, shown in every month
    keep <- !is.na(cell) & !is.na(month)
    # Optional date range (dates: from / to, YYYY-MM-DD), e.g. to keep only the publicly released years.
    if (!static && !is.null(s$dates$from)) keep <- keep & !is.na(date) & date >= as.Date(s$dates$from)
    if (!static && !is.null(s$dates$to)) keep <- keep & !is.na(date) & date <= as.Date(s$dates$to)
    layers <- lapply(s$layers, function(L) {
      num <- switch(L$stat, count = rep(1, nrow(d)), col_sum(d, L$value))
      den <- switch(L$stat, mean = rep(1, nrow(d)), ratio = col_sum(d, L$per), rep(0, nrow(d)))
      ok <- keep & !is.na(num) & !is.na(den)
      t <- data.table(cell = cell[ok], month = month[ok], num = num[ok], den = den[ok])[, .(num = sum(num), den = sum(den)), by = .(cell, month)]
      list(meta = L, table = t)
    })
    names(layers) <- vapply(s$layers, `[[`, "", "id")
    list(id = s$id, spec = s, layers = layers, status = "ok", message = sprintf("%s of %s rows placed on the map", format(sum(keep), big.mark = ","), format(n_read, big.mark = ",")),
         n_read = n_read, n_placed = sum(keep), dates = if (!static && any(keep)) range(date[keep]) else NULL,
         fingerprint = fp, built = Sys.time())
  }, error = function(e) {
    p <- prev %||% list(id = s$id, spec = s, layers = list())
    p$spec <- s; p$status <- "error"; p$message <- conditionMessage(e); p$built <- Sys.time()
    if (identical(s$source$type, "datamatch"))   # most datamatch failures are setup: account, login, or the Toolbox not found
      p$message <- paste(p$message, "If this is about the Copernicus login or the copernicusmarine program, see Data tab, Add a data source,",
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
  p$message <- sprintf("Downloading with datamatch (started %s). Layers appear when it finishes; large requests take a while.", format(Sys.time(), "%H:%M"))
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
                     "If this is about the Copernicus login or the copernicusmarine program, see Data tab, Add a data source,",
                     "How to set up Copernicus access (setup guide, Section 6.1.2).")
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
    if (background && identical(s$source$type, "datamatch")) {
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

`%||%` <- function(a, b) if (is.null(a)) b else a
