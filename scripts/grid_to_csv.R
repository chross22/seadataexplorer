# Gridded environmental fields (NetCDF, GeoTIFF, or any raster terra reads) to the table a connector reads: one row
# per app grid cell and month, with columns lon, lat, date and one column per variable.
#
# Each input layer is cropped to the region, averaged onto the app grid (config/region.yml, or app/data/env.rds when
# present), and dated by the layer's own time stamp, or else by a YYYY-MM-DD or YYYY-MM date in the file name. Layers
# dated within one month are averaged, so daily or weekly files give monthly means. Cells with no value are left out.
#
#   Rscript scripts/grid_to_csv.R --var sst --out data/environment/sst.csv  path/to/files/*.nc
#   Rscript scripts/grid_to_csv.R --var sst --layer thetao --out data/environment/sst.csv  path/to/files/*.nc
#
#   --var     the column name to write (also the connector's `value`)
#   --layer   optional: the variable inside a multi-variable NetCDF file (e.g. thetao); default: the first
#   --out     the CSV to write; point a connector at it, or at its folder (docs/01-setup-and-data-sources.md, Section 6.1.3)
#
# Several variables: run once per variable into separate files in one folder and give the connector one layer per
# file's column; or merge the files on lon, lat and date. Requires the terra package.

suppressMessages({ library(terra); library(data.table) })
source("R/region.R")
args <- commandArgs(trailingOnly = TRUE)
opt <- function(k, default = NULL) { i <- which(args == k); if (length(i)) args[i + 1] else default }
var <- opt("--var"); out <- opt("--out"); lay <- opt("--layer")
flags <- which(args %in% c("--var", "--out", "--layer")); files <- args[-c(flags, flags + 1)]
if (is.null(var) || is.null(out) || !length(files)) stop("usage: Rscript scripts/grid_to_csv.R --var NAME --out FILE.csv [--layer NAME] FILES...")

AG <- app_grid(".")
g <- AG$grid
tmpl <- rast(xmin = g$xmin, xmax = g$xmax, ymin = g$ymin, ymax = g$ymax, resolution = g$res, crs = "EPSG:4326")

date_from_name <- function(f) {
  m <- regmatches(basename(f), regexpr("[12][0-9]{3}-[01][0-9](-[0-3][0-9])?", basename(f)))
  if (length(m)) as.Date(if (nchar(m) == 7) paste0(m, "-01") else m) else NA
}

rows <- list()
for (f in files) {
  r <- if (is.null(lay)) rast(f) else rast(f, subds = lay)
  tm <- tryCatch(as.Date(time(r)), error = function(e) rep(NA, nlyr(r)))
  if (all(is.na(tm))) tm <- rep(date_from_name(f), nlyr(r))
  if (any(is.na(tm))) stop(f, ": no date in the file or its name (add YYYY-MM-DD or YYYY-MM to the file name)")
  r <- crop(r, ext(tmpl) + 2 * g$res, snap = "out")
  a <- resample(r, tmpl, method = "average")
  xy <- xyFromCell(tmpl, seq_len(ncell(tmpl)))
  for (i in seq_len(nlyr(a))) {
    v <- values(a[[i]], mat = FALSE); ok <- is.finite(v)
    rows[[length(rows) + 1]] <- data.table(lon = round(xy[ok, 1], 5), lat = round(xy[ok, 2], 5),
                                           date = as.Date(format(tm[i], "%Y-%m-01")), v = v[ok])
  }
  message(basename(f), ": ", nlyr(a), " layer(s)")
}
d <- rbindlist(rows)[, .(v = mean(v)), by = .(lon, lat, date)]
setnames(d, "v", var); setorder(d, date, lat, lon)
dir.create(dirname(out), recursive = TRUE, showWarnings = FALSE)
fwrite(d, out)
message(sprintf("Wrote %s: %s rows, %s to %s", out, format(nrow(d), big.mark = ","), format(min(d$date), "%Y-%m"), format(max(d$date), "%Y-%m")))
