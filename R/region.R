# Region settings: the map grid, the monthly time axis, the region's name, and its named places.
#
# The grid and time axis come from app/data/env.rds when the environmental build (scripts/01_build_env.R) has been
# run, so the built-in Copernicus fields and every other layer share its grid. Without it (a copy of the app with no
# data, in which every layer is a connected source) they come from config/region.yml. The region's name and named
# places always come from config/region.yml when it exists.
#
# config/region.yml fields (see docs/01-setup-and-data-sources.md, Section 4):
#   name        shown in the title bar
#   bounds      west, east, south, north in decimal degrees (west of Greenwich negative)
#   resolution  grid cell size in degrees: a number or a fraction such as "1/12"
#   months      from, to as YYYY-MM: the first and last month of the time axis
#   places      optional: name -> [west, east, south, north], offered as ready-made areas

suppressMessages(library(yaml))

read_fraction <- function(x) {
  if (is.numeric(x)) return(x)
  p <- strsplit(as.character(x), "/", fixed = TRUE)[[1]]
  if (length(p) == 2) as.numeric(p[1]) / as.numeric(p[2]) else as.numeric(x)
}

read_region <- function(path) {
  if (!file.exists(path)) return(NULL)
  r <- yaml::read_yaml(path)
  b <- r$bounds; res <- read_fraction(r$resolution %||% "1/12")
  bad <- c(if (is.null(b) || !all(c("west", "east", "south", "north") %in% names(b))) "bounds needs west, east, south and north",
           if (!is.finite(res) || res <= 0) "resolution must be a positive number of degrees",
           if (!is.null(b) && all(c("west", "east") %in% names(b)) && b$west >= b$east) "bounds: west must be less than east",
           if (!is.null(b) && all(c("south", "north") %in% names(b)) && b$south >= b$north) "bounds: south must be less than north")
  if (length(bad)) stop(path, ": ", paste(bad, collapse = "; "))
  m <- r$months %||% list(from = "2003-01", to = format(Sys.Date(), "%Y-%m"))
  months <- seq(as.Date(paste0(m$from, "-01")), as.Date(paste0(m$to, "-01")), by = "month")
  places <- lapply(r$places %||% list(), function(x) as.numeric(unlist(x)))
  list(name = r$name %||% "", bounds = b, res = res, months = months, places = places)
}

# The grid, cell centres and time axis described by a region, in the form env.rds stores them. Every cell counts as
# ocean: the app has no land mask of its own, so squares with no data are drawn transparent.
region_env <- function(reg) {
  b <- reg$bounds; res <- reg$res
  nc <- round((b$east - b$west) / res); nr <- round((b$north - b$south) / res)
  grid <- list(xmin = b$west, xmax = b$west + nc * res, ymin = b$north - nr * res, ymax = b$north, res = res, ncol = nc, nrow = nr)
  cell <- seq_len(nc * nr); col <- (cell - 1) %% nc + 1; row <- (cell - 1) %/% nc + 1
  list(grid = grid, lon = grid$xmin + (col - 0.5) * res, lat = grid$ymax - (row - 0.5) * res,
       ocean = rep(TRUE, nc * nr), months = reg$months, vars = list(), built = Sys.time())
}

# The grid and time axis every layer is placed on: from env.rds when it exists, else from config/region.yml.
app_grid <- function(root = ".", data_dir = file.path(root, "app", "data")) {
  f <- file.path(data_dir, "env.rds")
  if (file.exists(f)) { e <- readRDS(f); return(list(grid = e$grid, months = e$months)) }
  reg <- read_region(file.path(root, "config", "region.yml"))
  if (is.null(reg)) stop("No grid: run scripts/01_build_env.R or write config/region.yml (docs/01-setup-and-data-sources.md, Section 4).")
  e <- region_env(reg); list(grid = e$grid, months = e$months)
}

`%||%` <- function(a, b) if (is.null(a)) b else a
