# Uploaded places: sets of named polygons (lobster management zones, closure areas, wind lease areas, ...) read from
# a shapefile, GeoJSON, KML, GeoPackage or a table of coordinates, and turned into named places on the app grid.
#
# A place is the set of grid squares whose centers fall inside its polygon; a polygon smaller than one square takes
# the squares it overlaps instead. Each place also keeps a simplified outline for the map. A set is saved as
# app/data/places/<id>.rds and offered with the region's own named places (config/region.yml): in the Areas step
# under "Named places", and as places in the Compare question. Guide: docs/01-setup-and-data-sources.md, Section 4.1.
#
# Tables of coordinates (CSV or TSV) take one of three forms, recognized by their columns:
#   vertices   a longitude and a latitude column, one row per corner, in drawing order; a name column groups the rows
#              into places, and an optional part (or ring, polygon) column splits a place into several polygons
#   boxes      lon_min, lon_max, lat_min, lat_max (or west, east, south, north): one rectangle per row
#   WKT        a column of POLYGON or MULTIPOLYGON text (wkt, geometry, geom): one place per row
# Coordinates are decimal degrees, WGS84, west of Greenwich negative.

suppressMessages({ library(data.table) })

PLACES_DIR <- function(data_dir) file.path(data_dir, "places")

# Read uploaded files into an sf table of polygons in WGS84. `files` is a data frame like shiny's fileInput value
# (name, datapath); several files make one shapefile (.shp, .shx, .dbf, .prj, ...), a .zip may hold one.
read_place_files <- function(files) {
  if (!requireNamespace("sf", quietly = TRUE)) stop("reading shapes needs the sf R package: install.packages(\"sf\")")
  ext <- tolower(tools::file_ext(files$name))
  dir <- tempfile("places_"); dir.create(dir)
  file.copy(files$datapath, file.path(dir, files$name))   # original names, so a shapefile's parts find each other
  for (z in files$name[ext == "zip"]) utils::unzip(file.path(dir, z), exdir = dir)
  all <- list.files(dir, recursive = TRUE, full.names = TRUE); all <- all[!grepl("__MACOSX|/\\._", all)]
  e <- tolower(tools::file_ext(all))
  pick <- function(x) all[e %in% x][1]
  path <- pick("shp"); if (is.na(path)) path <- pick(c("geojson", "json")); if (is.na(path)) path <- pick("gpkg")
  if (is.na(path)) path <- pick("kml"); if (is.na(path)) path <- pick("kmz")
  if (!is.na(path)) {
    if (tolower(tools::file_ext(path)) == "shp" && !file.exists(sub("\\.shp$", ".dbf", path, ignore.case = TRUE)) &&
        !file.exists(sub("\\.shp$", ".DBF", path, ignore.case = TRUE)))
      stop("a shapefile needs its .shp, .shx and .dbf files together (and .prj for its coordinates): select them all, or upload a .zip")
    x <- suppressWarnings(sf::st_read(path, quiet = TRUE))
    if (is.na(sf::st_crs(x))) { warning("no coordinate system given (.prj missing); read as longitude and latitude (WGS84)"); sf::st_crs(x) <- 4326 }
    return(polys_only(sf::st_transform(sf::st_zm(x), 4326), basename(path)))
  }
  path <- pick(c("csv", "tsv", "txt"))
  if (is.na(path)) stop("no shapes found: upload a shapefile (.shp with .shx, .dbf and .prj, or a .zip of them), GeoJSON, KML, GeoPackage, or a CSV of coordinates")
  polys_only(table_to_sf(fread(path)), basename(path))
}

# Keep polygons; repair them; drop empty ones.
polys_only <- function(x, file) {
  g <- sf::st_geometry(x); keep <- sf::st_geometry_type(g) %in% c("POLYGON", "MULTIPOLYGON", "GEOMETRYCOLLECTION")
  if (!any(keep)) stop(file, " holds no polygons (only ", paste(unique(sf::st_geometry_type(g)), collapse = ", "), ")")
  x <- x[keep, ]; x <- suppressWarnings(sf::st_make_valid(x))
  x <- suppressWarnings(sf::st_collection_extract(x, "POLYGON")) |> (\(y) y[!sf::st_is_empty(y), ])()
  attr(x, "file") <- file; x
}

# A table of coordinates as polygons (the three forms above).
table_to_sf <- function(d) {
  nm <- names(d); low <- tolower(gsub("[^a-z0-9]", "", tolower(nm)))
  col <- function(...) { i <- match(c(...), low); i <- i[!is.na(i)]; if (length(i)) nm[i[1]] else NULL }
  name_col <- col("name", "zone", "place", "area", "label", "region", "id")
  wkt <- col("wkt", "geometry", "geom", "shape")
  if (!is.null(wkt) && any(grepl("POLYGON", d[[wkt]], ignore.case = TRUE))) {
    x <- sf::st_as_sf(d, wkt = wkt, crs = 4326); return(x)
  }
  w <- col("lonmin", "xmin", "west", "minlon", "lonwest"); e <- col("lonmax", "xmax", "east", "maxlon", "loneast")
  s <- col("latmin", "ymin", "south", "minlat", "latsouth"); n <- col("latmax", "ymax", "north", "maxlat", "latnorth")
  if (!any(vapply(list(w, e, s, n), is.null, TRUE))) {
    g <- lapply(seq_len(nrow(d)), function(i) { b <- as.numeric(c(d[[w]][i], d[[e]][i], d[[s]][i], d[[n]][i]))
      sf::st_polygon(list(rbind(c(b[1], b[3]), c(b[2], b[3]), c(b[2], b[4]), c(b[1], b[4]), c(b[1], b[3])))) })
    out <- data.frame(name = if (!is.null(name_col)) as.character(d[[name_col]]) else paste("Box", seq_len(nrow(d))))
    return(sf::st_sf(out, geometry = sf::st_sfc(g, crs = 4326)))
  }
  lon <- col("lon", "long", "longitude", "x", "decimallongitude", "lng"); lat <- col("lat", "latitude", "y", "decimallatitude")
  if (is.null(lon) || is.null(lat))
    stop("the table needs longitude and latitude columns (one row per corner), or lon_min, lon_max, lat_min, lat_max (one box per row), or a WKT column")
  part <- col("part", "ring", "polygon", "poly", "piece")
  d <- data.table(name = if (!is.null(name_col)) as.character(d[[name_col]]) else "Place 1",
                  part = if (!is.null(part)) as.character(d[[part]]) else "1",
                  x = as.numeric(d[[lon]]), y = as.numeric(d[[lat]]))[is.finite(x) & is.finite(y)]
  d[, name := factor(name, levels = unique(name))]
  g <- lapply(split(d, by = "name", sorted = FALSE), function(p) {
    rings <- lapply(split(p, by = "part", sorted = FALSE), function(r) { m <- as.matrix(r[, .(x, y)])
      if (nrow(m) < 3) stop("'", r$name[1], "' has fewer than 3 corners")
      if (any(m[1, ] != m[nrow(m), ])) m <- rbind(m, m[1, ]); list(m) })
    sf::st_multipolygon(rings) })
  sf::st_sf(data.frame(name = names(g)), geometry = sf::st_sfc(g, crs = 4326))
}

# Columns that could name the places: text or integer columns, most distinct values first, a name-like one first.
place_name_cols <- function(x) {
  d <- sf::st_drop_geometry(x); if (!ncol(d)) return(character())
  ok <- vapply(d, function(v) is.character(v) || is.factor(v) || (is.numeric(v) && all(v == round(v), na.rm = TRUE)), TRUE)
  cand <- names(d)[ok]; if (!length(cand)) return(character())
  nuniq <- vapply(cand, function(k) length(unique(d[[k]])), 0)
  like <- grepl("name|zone|label|area|region|id", cand, ignore.case = TRUE)
  cand[order(-like, -nuniq)]
}

# Turn polygons into places on the grid. `name_col` names the places (features with the same name are merged);
# NULL numbers them. Returns the set as saved: id, name, file, made, and places (key, label, cells, bbox, outline).
make_place_set <- function(x, set_name, name_col, env, ocean, id = NULL) {
  old <- suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(old)))
  lab <- if (!is.null(name_col) && name_col %in% names(x)) as.character(x[[name_col]]) else paste("Place", seq_len(nrow(x)))
  lab[is.na(lab) | !nzchar(trimws(lab))] <- "(no name)"; lab <- trimws(lab)
  g <- sf::st_geometry(x); u <- unique(lab)
  geo <- do.call(c, lapply(u, function(k) suppressMessages(sf::st_union(g[lab == k]))))
  res <- env$grid$res; oc <- which(ocean)
  pts <- sf::st_as_sf(data.frame(cell = oc, x = env$lon[oc], y = env$lat[oc]), coords = c("x", "y"), crs = 4326)
  hit <- suppressMessages(sf::st_intersects(geo, pts))
  id <- id %||% substr(gsub("[^a-z0-9]+", "_", tolower(set_name)), 1, 30)
  places <- lapply(seq_along(u), function(i) {
    cells <- oc[hit[[i]]]
    if (!length(cells)) {   # smaller than a square: the squares it overlaps
      b <- sf::st_bbox(geo[i]); near <- oc[env$lon[oc] >= b[["xmin"]] - res & env$lon[oc] <= b[["xmax"]] + res &
                                           env$lat[oc] >= b[["ymin"]] - res & env$lat[oc] <= b[["ymax"]] + res]
      if (length(near)) {
        sq <- sf::st_sfc(lapply(near, function(cc) { x0 <- env$lon[cc] - res / 2; y0 <- env$lat[cc] - res / 2
          sf::st_polygon(list(rbind(c(x0, y0), c(x0 + res, y0), c(x0 + res, y0 + res), c(x0, y0 + res), c(x0, y0)))) }), crs = 4326)
        cells <- near[lengths(suppressMessages(sf::st_intersects(sq, geo[i]))) > 0]
      }
    }
    b <- as.numeric(sf::st_bbox(geo[i])[c("xmin", "xmax", "ymin", "ymax")])
    simp <- suppressWarnings(sf::st_simplify(geo[i], dTolerance = res / 6, preserveTopology = TRUE))
    co <- sf::st_coordinates(simp)
    grp <- do.call(paste, c(as.data.frame(co[, intersect(c("L1", "L2", "L3"), colnames(co)), drop = FALSE]), sep = "."))
    rings <- lapply(split(seq_len(nrow(co)), grp), function(j) round(co[j, c("X", "Y"), drop = FALSE], 5))
    list(key = sprintf("u.%s.%d", id, i), label = u[i], cells = sort(as.integer(cells)), bbox = round(b, 4), outline = unname(rings))
  })
  list(id = id, name = set_name, file = attr(x, "file") %||% "", made = Sys.time(), places = places)
}

# Every saved set in the data folder, in the order they were made.
load_place_sets <- function(data_dir) {
  f <- list.files(PLACES_DIR(data_dir), "\\.rds$", full.names = TRUE)
  s <- lapply(f, function(p) tryCatch(readRDS(p), error = function(e) NULL)); s <- Filter(Negate(is.null), s)
  s[order(vapply(s, function(z) as.numeric(z$made), 0))]
}
save_place_set <- function(set, data_dir) {
  dir.create(PLACES_DIR(data_dir), showWarnings = FALSE, recursive = TRUE)
  saveRDS(set, file.path(PLACES_DIR(data_dir), paste0(set$id, ".rds")))
}
remove_place_set <- function(id, data_dir) unlink(file.path(PLACES_DIR(data_dir), paste0(id, ".rds")))
