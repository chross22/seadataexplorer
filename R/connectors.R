# Data-source connectors: any tabular point data (one row per record, with a position and a date) described by a short
# YAML file in connectors/, fetched, placed on the app grid, and turned into map layers.
#
# A connector names where the data live (a file, a folder of files, or a web address), which columns hold latitude,
# longitude and date, optional row filters, and one or more layers. Each layer is a numerator and a denominator per
# grid cell and month, like every other layer in the app:
#
#   stat     numerator              denominator          shown as
#   mean     value                  1 per record         mean of the value over records
#   sum      value                  –                    total of the value
#   count    1 per record           –                    number of records
#   ratio    value                  `per` column         scale * sum(value) / sum(per), e.g. % or per-100-km rates
#
# `value` and `per` are a column name or a list of columns that are added together. Specs hold no code: filters are
# column/value lists and `dates` a from/to range, so a connector cannot run anything on the machine that reads it.
#
# The built output of connector <id> is <out_dir>/<id>.rds: the spec, the layer tables (cell, month, num, den), a
# record count, the date range, the fingerprint of the input it was built from, and a status (ok or the error).
# See README.md, Section 7, for the spec fields with an example; scripts/refresh_sources.R runs every connector.

suppressMessages({ library(data.table); library(yaml) })

CONNECTOR_STATS <- c("mean", "sum", "count", "ratio")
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
  if (is.null(src$type) || !src$type %in% c("file", "folder", "url")) e <- c(e, "source.type must be file, folder or url")
  else if (src$type %in% c("file", "folder") && is.null(src$path)) e <- c(e, "source.path is missing")
  else if (src$type == "url" && !grepl("^https?://", src$url %||% "")) e <- c(e, "source.url must start with http:// or https://")
  for (k in c("lat", "lon", "date")) if (is.null(s$columns[[k]])) e <- c(e, sprintf("columns.%s is missing", k))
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

read_records <- function(s) {
  src <- s$source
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
    d <- read_records(s); n_read <- nrow(d)
    for (k in names(s$filter)) {
      if (!k %in% names(d)) stop("filter column not found: ", k)
      d <- d[as.character(d[[k]]) %in% as.character(unlist(s$filter[[k]]))]
    }
    cl <- s$columns
    for (k in c(cl$lat, cl$lon, cl$date)) if (!k %in% names(d)) stop("column not found: ", k)
    date <- parse_dates(d[[cl$date]], cl$date_format)
    cell <- grid_cell(as.numeric(d[[cl$lon]]), as.numeric(d[[cl$lat]]), grid)
    month <- grid_month(date, months)
    keep <- !is.na(cell) & !is.na(month)
    # Optional date range (dates: from / to, YYYY-MM-DD), e.g. to keep only the publicly released years.
    if (!is.null(s$dates$from)) keep <- keep & !is.na(date) & date >= as.Date(s$dates$from)
    if (!is.null(s$dates$to)) keep <- keep & !is.na(date) & date <= as.Date(s$dates$to)
    layers <- lapply(s$layers, function(L) {
      num <- switch(L$stat, count = rep(1, nrow(d)), col_sum(d, L$value))
      den <- switch(L$stat, mean = rep(1, nrow(d)), ratio = col_sum(d, L$per), rep(0, nrow(d)))
      ok <- keep & !is.na(num) & !is.na(den)
      t <- data.table(cell = cell[ok], month = month[ok], num = num[ok], den = den[ok])[, .(num = sum(num), den = sum(den)), by = .(cell, month)]
      list(meta = L, table = t)
    })
    names(layers) <- vapply(s$layers, `[[`, "", "id")
    list(id = s$id, spec = s, layers = layers, status = "ok", message = sprintf("%s of %s rows placed on the map", format(sum(keep), big.mark = ","), format(n_read, big.mark = ",")),
         n_read = n_read, n_placed = sum(keep), dates = if (any(keep)) range(date[keep]) else NULL,
         fingerprint = fp, built = Sys.time())
  }, error = function(e) {
    p <- prev %||% list(id = s$id, spec = s, layers = list())
    p$spec <- s; p$status <- "error"; p$message <- conditionMessage(e); p$built <- Sys.time()
    p$fingerprint <- fingerprint %||% "error"   # retried on the next change or refresh
    p
  })
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(out, ".tmp"); saveRDS(res, tmp); file.rename(tmp, out)   # atomic swap: the app never reads half a file
  res
}

# Rebuild every connector whose input changed since its last build (or all, with force). Returns a table of results.
refresh_sources <- function(conn_dir, grid, months, out_dir, force = FALSE) {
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
    if (!force && !spec_changed && identical(fp, prev$fingerprint)) return(data.table(id = s$id, action = "unchanged", message = prev$message))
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
