# Sea Data Explorer: survey data and environmental fields of the Gulf of Maine on one map, for comparing places and
# times without writing code.
#
# Every layer sits on one grid (1/12 degree, the Copernicus GLORYS grid) and one monthly time axis (2003-01 to
# 2026-06), so any layer can be averaged over any set of years and months, compared between hand-drawn regions, and
# plotted against any other layer. Layers:
#   Environment       Copernicus monthly fields and depth (scripts/01_build_env.R)
#   Marine mammals    Maine DMR vessel and aerial surveys, 2024 to 2026: sighting rates and effort (scripts/02_build_medmr.R)
#   Zooplankton       NOAA NEFSC EcoMon bongo tows, 2003 to 2023 (public): mean density per tow and tow counts (scripts/03_build_ecomon.R)
#   Connected sources any point data described by a connector in connectors/ (R/connectors.R); added from the Data
#                     tab or by writing a YAML file, rebuilt automatically when the data change
#
# How any layer is summarized: each layer is a pair of cell x month arrays, a numerator and a denominator, and every
# summary (a square of the map, a region, a year, a bin of another variable) is sum(numerator) / sum(denominator).
# For a field the numerator is the value and the denominator counts the months with data, so the summary is the mean.
# For a survey rate the numerator is animals and the denominator is km on watch, so the summary is the
# effort-weighted rate: animals per 100 km over all the effort in that square, region, or bin.
#
# Data: app/data/, written by the build scripts; no data are kept in this repository. Private sources are marked in
# the app; where they may be hosted is set out in docs/01-setup-and-data-sources.md, Section 8.
#
#   Rscript -e 'shiny::runApp("app")'          # from the repository root

suppressPackageStartupMessages({ library(shiny); library(data.table) })
# The three built-in sources are optional. Each is loaded when its build script has been run; a copy of the app with
# none of them (every layer a connected source) takes its grid and time axis from config/region.yml (R/region.R).
# HAS_ENV, HAS_DMR and HAS_ECO say which are present; the panels, tabs and tour steps of an absent source are left out.
ROOT <- if (file.exists("R/region.R")) "." else ".."   # the project folder, whether started from it or from app/
data_dir <- file.path(ROOT, "app", "data")
source(file.path(ROOT, "R", "connectors.R"))
source(file.path(ROOT, "R", "region.R"))
source(file.path(ROOT, "R", "places.R"))
read_opt <- function(f) { p <- file.path(data_dir, f); if (file.exists(p)) readRDS(p) }
env <- read_opt("env.rds"); med <- read_opt("medmr.rds"); eco <- read_opt("ecomon.rds")
HAS_ENV <- !is.null(env); HAS_DMR <- !is.null(med); HAS_ECO <- !is.null(eco)
REGION <- read_region(file.path(ROOT, "config", "region.yml"))
if (!HAS_ENV) {
  if (is.null(REGION)) stop("No grid: write config/region.yml (docs/01-setup-and-data-sources.md, Section 4) or run scripts/01_build_env.R.")
  env <- region_env(REGION)
}
REGION_NAME <- if (nzchar(REGION$name %||% "")) REGION$name else "Gulf of Maine"
# Empty stand-ins, so code shared by every source runs unchanged when a built-in source is absent.
if (!HAS_DMR) med <- list(
  effort = data.table(cell = numeric(), month = integer(), platform = character(), km = numeric(), days = integer()),
  sightings = data.table(date = as.IDate(character()), time = character(), month = integer(), cell = numeric(), lon = numeric(),
                         lat = numeric(), position = character(), platform = character(), on_effort = logical(), code = character(),
                         number = integer(), calves = integer(), beaufort = integer(), survey_type = character(),
                         sighting = character(), trip = character()),
  species = data.table(code = character(), name = character(), group = character(), n_sightings = integer(), n_animals = integer()),
  source = "")
if (!HAS_ECO) eco <- list(tows = data.table(tow = character(), date = as.Date(character()), month = integer(), cell = numeric(),
                                           lon = numeric(), lat = numeric(), biovol = numeric()),
                          dens = matrix(0, 0, 0), taxa = data.table(col = character(), name = character(), rank = character(),
                                                                     group = character(), n_tows = integer()), source = "")
CONN_DIR <- file.path(ROOT, "connectors")          # connector specs (YAML)
CONN_OUT <- file.path(data_dir, "sources")         # built connector layers
CONN_INBOX <- file.path(normalizePath(ROOT), "data", "incoming")  # files added through the app's form; a full path, so the
                                                                  # connector also works from scripts/refresh_sources.R
HAS_NARWCR <- requireNamespace("narwcr", quietly = TRUE)   # survey cleaning in the form (R/connectors.R, clean_narwcr)
CONN_EXT <- "\\.(csv|tsv|txt)$"                       # table files the form and folder connectors read
CLOUD <- cloud_folders()                            # OneDrive, Google Drive, Dropbox, Box and network-share folders found here
PREFS_FILE <- file.path(data_dir, "prefs.rds")      # this machine's choices kept between visits (where reports are saved)
prefs <- function() if (file.exists(PREFS_FILE)) tryCatch(readRDS(PREFS_FILE), error = function(e) list()) else list()
set_pref <- function(...) { p <- modifyList(prefs(), list(...)); dir.create(dirname(PREFS_FILE), showWarnings = FALSE, recursive = TRUE); saveRDS(p, PREFS_FILE) }
options(shiny.maxRequestSize = 2 * 1024^3)          # uploads up to 2 GB in all (a folder of files); Shiny's default is 5 MB
`%|NA|%` <- function(a, b) { if (!length(a)) return(b); a <- unname(a); ifelse(is.na(a), b, a) }   # a, or b where a is missing

# Which columns of a table are longitude, latitude and date, guessed from names first and then from the values:
# longitude and latitude are the numeric columns whose values fall inside the map area (with a 1-degree margin), the
# date the first column whose values read as dates. Headerless files (V1, V2, V3) are guessed from values alone.
# Returns the guesses, a line of evidence for each, the remaining numeric columns, and a suggested name and units
# for each of those. The form shows all of it for the user to check.
guess_columns <- function(d, g) {
  nm <- names(d); asnum <- function(k) suppressWarnings(as.numeric(d[[k]]))
  isdate <- function(k) inherits(d[[k]], c("Date", "POSIXt"))
  num <- nm[vapply(nm, function(k) { x <- d[[k]]; !isdate(k) && (is.numeric(x) || mean(is.finite(asnum(k))[!is.na(x) & nzchar(as.character(x))]) > 0.95) }, TRUE)]
  fr <- function(k, lo, hi) { x <- asnum(k); x <- x[is.finite(x)]; if (length(x)) mean(x >= lo & x <= hi) else 0 }
  span_txt <- function(k) { x <- asnum(k); x <- x[is.finite(x)]; if (length(x)) sprintf("values %s to %s", signif(min(x), 4), signif(max(x), 4)) else "" }
  # A coordinate column: every value a valid coordinate (|lon| <= 180, |lat| <= 90) and its range overlapping the map
  # area (1-degree margin). A file may cover more than the map, and its first rows only a corner of it, so overlap is
  # asked rather than every value inside. Ties go to the column with the most values inside the area.
  pick <- function(pat, lo, hi, lim, not) {
    ok <- function(k) { x <- asnum(k); x <- x[is.finite(x)]; length(x) && all(abs(x) <= lim) && max(x) >= lo && min(x) <= hi }
    for (k in setdiff(grep(pat, nm, ignore.case = TRUE, value = TRUE), not)) if (k %in% num && ok(k)) return(list(col = k, why = paste("Named", k, "with", span_txt(k))))
    cand <- Filter(ok, setdiff(num, not))
    if (length(cand)) { k <- cand[which.max(vapply(cand, fr, 0, lo, hi))]; return(list(col = k, why = sprintf("%s: %s, overlapping the map area", k, span_txt(k)))) }
    list(col = NA, why = "No column found; choose one")
  }
  lo <- pick("^lon|^long|longitude|^x$", g$xmin - 1, g$xmax + 1, 180, character())
  la <- pick("^lat|latitude|^y$", g$ymin - 1, g$ymax + 1, 90, lo$col)
  dt <- list(col = NA, why = "No date column found: treated as not changing with time (e.g. depth). Choose one if there is a date.")
  for (k in setdiff(unique(c(Filter(isdate, nm), grep("date|time|day", nm, ignore.case = TRUE, value = TRUE), setdiff(nm, num))), c(lo$col, la$col))) {
    x <- tryCatch(parse_dates(d[[k]]), error = function(e) NULL)
    if (!is.null(x) && any(!is.na(x))) { dt <- list(col = k, why = sprintf("%s: dates %s to %s", k, format(min(x, na.rm = TRUE)), format(max(x, na.rm = TRUE)))); break }
  }
  vals <- setdiff(num, c(lo$col, la$col, dt$col))
  label <- setNames(lapply(vals, function(k) { x <- asnum(k); x <- x[is.finite(x)]
    if (grepl("depth|bathy", k, ignore.case = TRUE)) return(list(label = "Depth", units = "m", why = ""))
    if (grepl("elev|topo|^z$", k, ignore.case = TRUE)) return(list(label = "Elevation", units = "m", why = ""))
    if (grepl("temp|sst|^t$", k, ignore.case = TRUE)) return(list(label = "Temperature", units = "°C", why = ""))
    if (grepl("sal|sss", k, ignore.case = TRUE)) return(list(label = "Salinity", units = "PSU", why = ""))
    if (grepl("chl", k, ignore.case = TRUE)) return(list(label = "Chlorophyll-a", units = "mg/m³", why = ""))
    if (is.na(dt$col) && length(x) && min(x) < 0 && diff(range(x)) > 50)   # no date, values below zero over a wide spread: likely elevation
      return(list(label = "Elevation (negative below sea level)", units = "m", why = sprintf("Looks like elevation or depth (%s); check the sign.", span_txt(k))))
    list(label = k, units = "", why = span_txt(k)) }), vals)
  warn <- if (is.na(lo$col) || is.na(la$col)) sprintf("No column has longitudes and latitudes inside the map area (%s to %s, %s to %s). Check the file, or the region in config/region.yml.",
                                                     signif(g$xmin, 4), signif(g$xmax, 4), signif(g$ymin, 4), signif(g$ymax, 4))
  idlike <- grepl("(^|_)(id|index|row|obs|n?r)$|^id", vals, ignore.case = TRUE)
  list(lon = lo$col, lat = la$col, date = dt$col, vals = vals, default = c(vals[!idlike], vals)[1], label = label, warn = warn,
       why = list(lon = lo$why, lat = la$why, date = dt$why))
}

# Survey columns (R/connectors.R, survey_layers) guessed from names, using the NARWC names and the aliases the narwcr
# package accepts (narwcr::narwc_schema()). A table is taken for a survey when it has a species column and either a
# distance or an effort column. Effort values follow narwcr (LEGTYPE 2, line transect) or, for LEGTYPE_BK, dsmfit
# (1, 2 or 3), as in the Maine DMR build.
guess_survey <- function(nm) {
  f <- function(pats) { for (p in pats) { k <- grep(p, nm, ignore.case = TRUE, value = TRUE); if (length(k)) return(k[1]) }; NA_character_ }
  sp <- f(c("^SPECCODE$", "^SPEC_?CODE$", "^species$", "^species_?code$", "species", "^taxon", "^spec$"))
  nmc <- if (!is.na(sp) && grepl("code", sp, ignore.case = TRUE)) f(c("^species$", "common.?name", "^species_?name$")) else NA_character_
  dist <- f(c("^TRKDIST", "^trk_?dist", "track_?dist", "^dist(ance)?(_m|_km|_nm)?$"))
  units <- if (is.na(dist)) "m" else if (grepl("_?km$", dist, ignore.case = TRUE)) "km" else if (grepl("_?nmi?$", dist, ignore.case = TRUE)) "nmi" else "m"
  eff <- f(c("^LEGTYPE_BK$", "^LEGTYPE$", "^leg_?type", "^on_?off", "^on_?effort$", "^effort$"))
  ev <- if (is.na(eff)) character() else if (grepl("_BK$", eff, ignore.case = TRUE)) c("1", "2", "3") else if (grepl("legtype", eff, ignore.case = TRUE)) "2"
        else c("1", "TRUE", "On", "on", "ON")
  list(is = !is.na(sp) && (!is.na(dist) || !is.na(eff)), species = sp, names = nmc, number = f(c("^NUMBER$", "^group_?size$", "^num$", "^best$", "^count$")),
       distance = dist, units = units, effort = eff, effort_values = ev, slat = f(c("^S_LAT$", "^sighting_?lat")), slon = f(c("^S_LONG?$", "^sighting_?lon")))
}

# ERDDAP products datamatch reads without an account (NOAA CoastWatch: MUR SST, VIIRS chlorophyll), for the form.
ERD <- if (requireNamespace("datamatch", quietly = TRUE)) tryCatch(datamatch::erddap_datasets(), error = function(e) NULL)
ERD_LABEL <- c(SST = "Sea surface temperature (satellite)", SST_ERROR = "SST analysis error (satellite)", ICE = "Sea ice fraction (satellite)",
               CHL = "Chlorophyll-a (satellite)")
# HYCOM variables datamatch reads over OPeNDAP (no account), for the form.
HY <- if (requireNamespace("datamatch", quietly = TRUE)) tryCatch(datamatch::hycom_variables(), error = function(e) NULL)
HY_PAL <- c(SST = "inferno", BOTT = "inferno", SSS = "mako", BOTS = "mako", SSH = "mako")
# Variables datamatch can download (Copernicus Marine), for the form; empty when datamatch is not installed.
DM_VARS <- if (requireNamespace("datamatch", quietly = TRUE)) tryCatch(as.data.frame(datamatch::variable_dictionary()), error = function(e) NULL)
DM_PAL <- c(SST = "inferno", BOTT = "inferno", SSS = "mako", BOTS = "mako", MLD = "mako", SSH = "mako", CHL = "viridis",
            CHL_MODEL = "viridis", PP = "viridis", NPP_MODEL = "viridis", WSPD = "cividis", TAU = "cividis")
# What a Copernicus Marine download through datamatch needs on this machine: the datamatch package, the Copernicus
# Marine Toolbox (the copernicusmarine command, a Python program), and a saved login. Checked when the form opens and
# on "Check again". docs/01-setup-and-data-sources.md, Section 6.1.2.
dm_checks <- function() {
  opt <- getOption("datamatch.copernicusmarine")
  client <- if (!is.null(opt) && file.exists(path.expand(opt))) path.expand(opt) else unname(Sys.which("copernicusmarine"))
  login <- file.exists(file.path(path.expand("~"), ".copernicusmarine", ".copernicusmarine-credentials")) ||
           nzchar(Sys.getenv("COPERNICUSMARINE_SERVICE_USERNAME"))
  list(datamatch = requireNamespace("datamatch", quietly = TRUE), client = nzchar(client), client_path = client, login = login)
}
dm_help <- function() tagList(
  p("Copernicus Marine data are free, but each user needs an account, and the download program has to be installed and ",
    "logged in once on the computer that runs the app. This takes about ten minutes."),
  tags$ol(
    tags$li(tags$b("Create an account. "), "Register at ", tags$a(href = "https://data.marine.copernicus.eu/register", target = "_blank",
            "data.marine.copernicus.eu/register"), " and confirm the e-mail it sends."),
    tags$li(tags$b("Install the Copernicus Marine Toolbox. "), "It is a Python program. In a terminal (on Windows, the Anaconda Prompt):",
            tags$pre("pip install copernicusmarine"), "or, with conda: ", tags$code("conda install -c conda-forge copernicusmarine"),
            ". Installation help: ", tags$a(href = "https://help.marine.copernicus.eu/en/collections/9080063-copernicus-marine-toolbox",
            target = "_blank", "Copernicus Marine help center"), "."),
    tags$li(tags$b("Log in once. "), "In the same terminal:", tags$pre("copernicusmarine login"),
            "and enter the account's username and password. They are saved in your home folder and used for every download."),
    tags$li(tags$b("Install datamatch in R. "), tags$pre('install.packages("remotes")\nremotes::install_github("chross22/datamatch")')),
    tags$li(tags$b("If the app cannot find the Toolbox "), "(common when R is started from RStudio rather than a terminal): find its ",
            "location with ", tags$code("which copernicusmarine"), " (Windows: ", tags$code("where copernicusmarine"), ") and add this line ",
            "to the file ", tags$code(".Rprofile"), " in your home folder, with that location:",
            tags$pre('options(datamatch.copernicusmarine = "/full/path/to/copernicusmarine")')),
    tags$li(tags$b("Restart the app "), "and choose ", tags$em("Check again"), ": all three items should be ticked.")),
  p(class = "small text-muted", "The setup guide, docs/01-setup-and-data-sources.md, Section 6.1.2, has the same steps and what to do when a download fails."))

CONN_COLS <- c("#9FDA3A", "#4AC16D", "#1FA187", "#277F8E", "#365C8D", "#46337E")
eco$taxa <- eco$taxa[n_tows > 0]

# ---- Grid and time axis -------------------------------------------------------------------------------------------
G <- env$grid; NC <- G$ncol; NR <- G$nrow; NCELL <- NC * NR
MONTHS <- env$months; NM <- length(MONTHS)
M_YEAR <- as.integer(format(MONTHS, "%Y")); M_MON <- as.integer(format(MONTHS, "%m"))
YEARS <- sort(unique(M_YEAR))
# The time window shown first: 2024-2025 when the axis covers it (the years the Maine DMR surveys and the environment
# overlap), else the last two years of the axis.
YEARS_START <- if (all(2024:2025 %in% YEARS)) c(2024, 2025) else c(max(min(YEARS), max(YEARS) - 1), max(YEARS))
CELL_COL <- (seq_len(NCELL) - 1) %% NC + 1; CELL_ROW <- (seq_len(NCELL) - 1) %/% NC + 1
OCEAN <- env$ocean
CELL_KM2 <- (G$res * 111.32)^2 * cos(env$lat * pi / 180)
# A size in degrees as text: "1/12°" when it is a whole fraction of a degree, else a decimal. The km figure is the side
# of a square of the same area at the region's middle latitude.
deg_text <- function(x) { n <- 1 / x; if (abs(n - round(n)) < 1e-6 && round(n) > 1) sprintf("1/%d°", round(n)) else sprintf("%s°", signif(x, 3)) }
CELL_TEXT <- deg_text(G$res)
BLOCK_SIZES <- setNames(c(1, 2, 3, 6), vapply(c(1, 2, 3, 6), function(k)
  sprintf("%s (about %d km)", deg_text(k * G$res), round(k * G$res * 111.32 * sqrt(cos(mean(range(env$lat)) * pi / 180)))), ""))
# Interface colors: discrete steps of the viridis scale, so the whole site reads as one palette.
#   VIR: viridis(8), used for theme accents. Areas take four steps (end 0.8, so D stays legible on white);
#   sighting groups five; data sources seven. Pinned sightings use a neutral ink so they never read as an area.
VIR <- c("#440154", "#46337E", "#365C8D", "#277F8E", "#1FA187", "#4AC16D", "#9FDA3A", "#FDE725")
ink_on <- function(col) {   # white or dark text, whichever contrasts with a background color
  rgb <- grDevices::col2rgb(col) / 255; lum <- sum(c(0.2126, 0.7152, 0.0722) * ifelse(rgb <= 0.03928, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4))
  if (lum > 0.3) "#1d1b2e" else "#ffffff"
}
REGION_COL <- c(A = "#440154", B = "#39568C", C = "#1F988B", D = "#7AD151")
PIN_COL <- "#1d1b2e"
# What the Spatial map of Analyze data shows. Each view is computed per square from the layer over the window (period
# 1): its value, how it differs from all years or from period 2, and three summaries of its yearly or monthly values.
MAP_VIEWS <- c("Map shows: average" = "mean", "Difference from normal (all years)" = "anom",
               "Change: period 1 minus period 2" = "change", "Trend per decade" = "trend",
               "Year-to-year variability (SD)" = "sd", "Seasonal range (highest minus lowest month)" = "seas",
               "Coverage: months with data" = "cover")
MAP_DIVERGING <- c("anom", "change", "trend")   # drawn on a red-blue scale centred on zero
# Colour schemes for the charts in Analyze data. "area" keeps the map's area and place colours; the others
# give the series, in the order they are drawn, the scheme's colours in turn (greys, such as the whole map, stay grey).
CHART_PALS <- c("Colours: as on the map" = "area", "Colour-blind safe (Okabe–Ito)" = "okabe", "Viridis" = "viridis",
                "Tableau 10" = "tableau", "Dark 2" = "dark2", "Set 1" = "set1")
chart_pal_cols <- function(name, n) switch(name,
  okabe = unname(grDevices::palette.colors(9, "Okabe-Ito"))[c(2:8)], viridis = grDevices::hcl.colors(max(n, 2), "viridis"),
  tableau = unname(grDevices::palette.colors(10, "Tableau 10")), dark2 = unname(grDevices::palette.colors(8, "Dark 2")),
  set1 = unname(grDevices::palette.colors(9, "Set 1")), character())
# Plotting code for a report figure: the chart as drawn in the browser (Plotly's data and layout, after the colour,
# plot type and style choices) written out as an R script that redraws it with the plotly package. The values are
# embedded in the script, so it runs on its own. Hover text and Plotly's internal keys are left out.
PLOT_TRACE_KEYS <- c("type", "mode", "x", "y", "name", "legendgroup", "showlegend", "marker", "line", "fill", "fillcolor", "opacity",
                     "error_y", "error_x", "q1", "median", "q3", "lowerfence", "upperfence", "mean", "boxmean", "boxpoints", "width",
                     "orientation", "base", "text", "textposition", "xaxis", "yaxis", "connectgaps")
PLOT_AXIS_KEYS <- c("title", "type", "showgrid", "zeroline", "categoryorder", "categoryarray", "tickvals", "ticktext", "tickformat",
                    "rangemode", "side", "overlaying", "anchor", "domain", "autorange", "range")
PLOT_LAYOUT_KEYS <- c("title", "font", "legend", "showlegend", "barmode", "boxmode", "shapes", "annotations")
plot_code <- function(fig, title = "", caption = "", srcs = "") {
  f <- tryCatch(jsonlite::fromJSON(fig, simplifyVector = TRUE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE), error = function(e) NULL)
  if (is.null(f$data)) return(NULL)
  tidy <- function(z) {
    if (is.call(z) || is.name(z)) return(z)
    if (is.list(z)) { if (!is.null(names(z))) z <- z[!startsWith(names(z), "_")]; return(lapply(z, tidy)) }
    if (is.numeric(z)) signif(z, 5) else z }
  dep <- function(z, indent = "  ") paste(deparse(tidy(z), width.cutoff = 100), collapse = paste0("\n", indent))
  args <- function(z) sub("^list\\(", "", dep(z))
  is_months <- function(v) is.character(v) && length(v) >= 6 && all(grepl("^\\d{4}-\\d{2}-01$", v)) &&
    identical(as.character(seq(as.Date(v[1]), by = "month", length.out = length(v))), v)
  used <- character(0)
  vname <- function(nm) { b <- tolower(gsub("^_+|_+$", "", gsub("[^A-Za-z0-9]+", "_", nm %||% "")))
    if (!nzchar(b) || grepl("^[0-9]", b)) b <- paste0("series_", b); b <- substr(b, 1, 30)
    if (exists(b, envir = baseenv()) || b %in% c("p", "months_of", "ts")) b <- paste0(b, "_data")
    v <- b; k <- 1; while (v %in% used) { k <- k + 1; v <- paste0(b, "_", k) }; used <<- c(used, v); v }
  data_lines <- character(0); any_ts <- FALSE
  trs <- vapply(f$data, function(tr) {
    tr <- tr[intersect(PLOT_TRACE_KEYS, names(tr))]
    if (!length(tr)) return("")
    ty <- tr$type %||% "scatter"; md <- tr$mode %||% ""
    # Plotly fills in defaults (error bars, marker colours, hover labels); only what changes the drawing is kept.
    for (e in c("error_x", "error_y")) if (!is.null(tr[[e]]) && is.null(tr[[e]]$array) && is.null(tr[[e]]$value)) tr[[e]] <- NULL
    if (ty == "scatter" && !grepl("markers", md)) tr$marker <- NULL
    if (!grepl("text", md) && is.null(tr$textposition)) tr$text <- NULL
    if (ty %in% c("bar", "box")) tr$mode <- NULL
    for (k in c("xaxis", "yaxis")) if (identical(tr[[k]], substr(k, 1, 1))) tr[[k]] <- NULL
    # The values go in named objects above the plotting code: a monthly run as a ts() (start year and month,
    # 12 a year), any other series as plain vectors.
    if (length(tr$y) > 1 || length(tr$x) > 1) {
      v <- vname(tr$name)
      if (is_months(tr$x) && is.numeric(unlist(tr$y)) && length(tr$y) == length(tr$x)) {
        st <- as.integer(strsplit(tr$x[1], "-")[[1]][1:2]); any_ts <<- TRUE
        data_lines <<- c(data_lines, sprintf("%s <- ts(%s,\n  start = c(%d, %d), frequency = 12)", v, dep(unlist(tr$y)), st[1], st[2]))
        tr$x <- call("months_of", as.name(v)); tr$y <- call("as.numeric", as.name(v))
      } else {
        cols <- Filter(function(k) length(tr[[k]]) > 1 && is.atomic(tr[[k]]), c("x", "y", "q1", "median", "q3", "lowerfence", "upperfence", "mean"))
        if (length(cols)) {
          data_lines <<- c(data_lines, sprintf("%s <- data.frame(\n  %s)", v, paste(vapply(cols, function(k) paste(k, "=", dep(tr[[k]], "    ")), ""), collapse = ",\n  ")))
          for (k in cols) tr[[k]] <- call("$", as.name(v), as.name(k))
        }
      }
    }
    paste0("p <- add_trace(p, ", args(tr)) }, "")
  lay <- f$layout %||% list()
  for (k in grep("^[xy]axis[0-9]*$", names(lay), value = TRUE)) {
    a <- lay[[k]][intersect(PLOT_AXIS_KEYS, names(lay[[k]]))]
    if (!isFALSE(a$autorange)) a$range <- NULL
    if (isTRUE(all.equal(as.numeric(unlist(a$domain)), c(0, 1)))) a$domain <- NULL
    a$autorange <- NULL; lay[[k]] <- a }
  lay <- lay[c(intersect(PLOT_LAYOUT_KEYS, names(lay)), grep("^[xy]axis[0-9]*$", names(lay), value = TRUE))]
  com <- function(x) if (nzchar(x %||% "")) paste0("# ", strwrap(x, 100), collapse = "\n") else NULL
  paste(c(paste0("# ", title), com(caption), com(if (nzchar(srcs %||% "")) paste("Data:", srcs)),
          sprintf("# Written by the Sea Data Explorer, %s. Needs the plotly package: install.packages(\"plotly\").", format(Sys.Date(), "%Y-%m-%d")),
          "library(plotly)", "",
          if (any_ts) c("# The first day of each month of a monthly series", "months_of <- function(x) seq(as.Date(sprintf(\"%d-%02d-01\", start(x)[1], start(x)[2])), by = \"month\", length.out = length(x))", ""),
          if (length(data_lines)) c("# ---- Data", data_lines, ""),
          "# ---- Plot", "p <- plot_ly()", trs[nzchar(trs)],
          if (length(lay)) paste0("p <- layout(p, ", args(lay)),
          "p   # htmlwidgets::saveWidget(p, \"figure.html\") saves it; plotly::save_image(p, \"figure.png\") needs kaleido"), collapse = "\n")
}
# The same figure as ggplot2 code: one geom per Plotly series (lines, points, bars, areas, steps, filled bands,
# box plots from their statistics, error bars), colours and fills set by series name, the shaded period as a
# rectangle, and the axis titles, font size, gridlines and legend position of the chart. Several panels are drawn
# into one, so a chart with panels needs facet_wrap() added by hand.
plot_code_gg <- function(fig, title = "", caption = "", srcs = "") {
  f <- tryCatch(jsonlite::fromJSON(fig, simplifyVector = TRUE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE), error = function(e) NULL)
  if (is.null(f$data)) return(NULL)
  hexcol <- function(x) {   # Plotly's rgb()/rgba() strings as hex colours R understands
    if (!is.character(x) || length(x) != 1 || is.na(x)) return(NULL)
    m <- regmatches(x, regexec("^rgba?\\(\\s*([0-9.]+)\\s*,\\s*([0-9.]+)\\s*,\\s*([0-9.]+)\\s*(?:,\\s*([0-9.]+))?", x, perl = TRUE))[[1]]
    if (length(m) < 4) return(x)
    a <- if (length(m) >= 5 && nzchar(m[5])) as.numeric(m[5]) else 1
    grDevices::rgb(as.numeric(m[2]), as.numeric(m[3]), as.numeric(m[4]), if (a < 1) a * 255 else NULL, maxColorValue = 255) }
  dep <- function(z, indent = "  ") paste(deparse(if (is.numeric(z)) signif(z, 5) else z, width.cutoff = 100), collapse = paste0("\n", indent))
  is_months <- function(v) is.character(v) && length(v) >= 6 && all(grepl("^\\d{4}-\\d{2}-01$", v)) &&
    identical(as.character(seq(as.Date(v[1]), by = "month", length.out = length(v))), v)
  is_dates <- function(v) is.character(v) && length(v) > 0 && all(grepl("^\\d{4}-\\d{2}-\\d{2}", v[!is.na(v)]))
  used <- character(0)
  vname <- function(nm) { b <- tolower(gsub("^_+|_+$", "", gsub("[^A-Za-z0-9]+", "_", nm %||% "")))
    if (!nzchar(b) || grepl("^[0-9]", b)) b <- paste0("series_", b); b <- substr(b, 1, 30)
    if (exists(b, envir = baseenv()) || b %in% c("g", "months_of", "ts")) b <- paste0(b, "_data")
    v <- b; k <- 1; while (v %in% used) { k <- k + 1; v <- paste0(b, "_", k) }; used <<- c(used, v); v }
  data_lines <- character(0); geoms <- character(0); cols <- c(); fills <- c(); any_ts <- FALSE; any_date <- FALSE
  for (tr in f$data) {
    ty <- tr$type %||% "scatter"; md <- tr$mode %||% "lines"; nm <- tr$name %||% ""
    lc <- hexcol(tr$line$color) %||% hexcol(tr$marker$color); fc <- hexcol(tr$fillcolor) %||% hexcol(tr$marker$color) %||% lc
    v <- vname(nm); x <- tr$x; y <- unlist(tr$y)
    if (ty == "box") {
      st <- c("q1", "median", "q3", "lowerfence", "upperfence")
      if (!all(st %in% names(tr))) next
      data_lines <- c(data_lines, sprintf("%s <- data.frame(x = %s, q1 = %s, median = %s, q3 = %s, low = %s, high = %s%s)", v, dep(unlist(x)),
        dep(unlist(tr$q1)), dep(unlist(tr$median)), dep(unlist(tr$q3)), dep(unlist(tr$lowerfence)), dep(unlist(tr$upperfence)),
        if (!is.null(tr$mean)) paste0(", mean = ", dep(unlist(tr$mean))) else ""))
      geoms <- c(geoms, sprintf("  geom_boxplot(data = %s, aes(x = x, lower = q1, middle = median, upper = q3, ymin = low, ymax = high, fill = %s), stat = \"identity\", colour = %s, alpha = 0.35, width = 0.6)",
                                v, dep(nm), dep(lc %||% "grey30")),
                if (!is.null(tr$mean)) sprintf("  geom_point(data = %s, aes(x = x, y = mean), shape = 5, size = 2.5, colour = %s)", v, dep(lc %||% "grey30")))
      fills[nm] <- fc %||% "grey60"; next
    }
    if (is.null(x) || !length(y)) next
    # the values
    if (is_months(x) && length(x) == length(y)) {
      st <- as.integer(strsplit(x[1], "-")[[1]][1:2]); any_ts <- TRUE
      data_lines <- c(data_lines, sprintf("%s <- ts(%s,\n  start = c(%d, %d), frequency = 12)", v, dep(y), st[1], st[2]))
      dat <- sprintf("data.frame(x = months_of(%s), y = as.numeric(%s))", v, v)
    } else {
      xs <- if (is_dates(x)) { any_date <- TRUE; sprintf("as.Date(%s)", dep(substr(unlist(x), 1, 10))) } else dep(unlist(x))
      extra <- if (!is.null(tr$error_y$array)) sprintf(",\n  lo = %s,\n  hi = %s", dep(y - unlist(tr$error_y$arrayminus %||% tr$error_y$array)), dep(y + unlist(tr$error_y$array))) else ""
      data_lines <- c(data_lines, sprintf("%s <- data.frame(\n  x = %s,\n  y = %s%s)", v, xs, dep(y), extra))
      dat <- v
    }
    dash <- switch(tr$line$dash %||% "solid", dot = "dotted", dash = "dashed", dashdot = "dotdash", longdash = "longdash", "solid")
    lw <- (tr$line$width %||% 2) / 2.2; ps <- (tr$marker$size %||% 6) / 3
    fill <- tr$fill %||% "none"
    if (ty == "bar") { geoms <- c(geoms, sprintf("  geom_col(data = %s, aes(x = x, y = y, fill = %s)%s)", dat, dep(nm),
                                               if (!is.null(tr$marker$opacity)) sprintf(", alpha = %s", tr$marker$opacity) else ""))
                       fills[nm] <- fc %||% "grey60"
    } else if (fill %in% c("toself", "tonexty", "tonextx")) {
      geoms <- c(geoms, sprintf("  geom_polygon(data = %s, aes(x = x, y = y, fill = %s), colour = NA)", dat, dep(nm))); fills[nm] <- fc %||% "grey80"
    } else if (fill %in% c("tozeroy")) {
      geoms <- c(geoms, sprintf("  geom_area(data = %s, aes(x = x, y = y, fill = %s), alpha = 0.5)", dat, dep(nm))); fills[nm] <- lc %||% "grey60"
    } else {
      if (grepl("lines", md)) { geoms <- c(geoms, sprintf("  %s(data = %s, aes(x = x, y = y, colour = %s), linewidth = %s%s)",
                                                         if (identical(tr$line$shape, "hv")) "geom_step" else "geom_line", dat, dep(nm), signif(lw, 2),
                                                         if (dash != "solid") sprintf(", linetype = \"%s\"", dash) else ""))
                                cols[nm] <- lc %||% "grey30" }
      if (grepl("markers", md)) { geoms <- c(geoms, sprintf("  geom_point(data = %s, aes(x = x, y = y, colour = %s), size = %s)", dat, dep(nm), signif(ps, 2)))
                                  cols[nm] <- hexcol(tr$marker$color) %||% lc %||% "grey30" }
      if (nzchar(extra <- if (!is.null(tr$error_y$array)) "e" else ""))
        geoms <- c(geoms, sprintf("  geom_errorbar(data = %s, aes(x = x, ymin = lo, ymax = hi, colour = %s), width = 0.15)", dat, dep(nm)))
    }
  }
  lay <- f$layout %||% list()
  shapes <- vapply(lay$shapes %||% list(), function(sh) {
    if (!identical(sh$type, "rect") || !identical(sh$yref, "paper")) return("")
    xv <- function(z) if (is.character(z) && grepl("^\\d{4}-\\d{2}-\\d{2}", z)) sprintf("as.Date(\"%s\")", substr(z, 1, 10)) else dep(z)
    sprintf("  annotate(\"rect\", xmin = %s, xmax = %s, ymin = -Inf, ymax = Inf, fill = %s)", xv(sh$x0), xv(sh$x1), dep(hexcol(sh$fillcolor) %||% "#7878781F")) }, "")
  ttl <- function(a) { t <- a$title; t <- if (is.list(t)) t$text %||% "" else t %||% ""
    gsub("<[^>]+>", "", gsub("<br ?/?>", "\n", t)) }
  xa <- lay$xaxis %||% list(); ya <- lay$yaxis %||% list()
  leg <- if (isFALSE(lay$showlegend)) "none" else if (identical(lay$legend$orientation, "v")) "right" else if (isTRUE((lay$legend$y %||% -1) > 1)) "top" else "bottom"
  fs <- lay$font$size %||% 12
  scales <- c(if (length(cols)) sprintf("  scale_colour_manual(NULL, values = %s)", dep(as.list(cols))) else NULL,
              if (length(fills)) sprintf("  scale_fill_manual(NULL, values = %s)", dep(as.list(fills))) else NULL,
              if (identical(ya$type, "log")) "  scale_y_log10()" else NULL,
              if (length(xa$categoryarray)) sprintf("  scale_x_discrete(limits = %s)", dep(unlist(xa$categoryarray)))
              else if (length(xa$tickvals) && length(xa$ticktext) == length(xa$tickvals) && is.numeric(unlist(xa$tickvals)))
                sprintf("  scale_x_continuous(breaks = %s, labels = %s)", dep(unlist(xa$tickvals)), dep(unlist(xa$ticktext))) else NULL)
  scales <- sub("= list\\(", "= c(", scales)
  com <- function(x) if (nzchar(x %||% "")) paste0("# ", strwrap(x, 100), collapse = "\n") else NULL
  panels <- length(grep("^xaxis[0-9]+$", names(lay))) > 0
  parts <- c(shapes[nzchar(shapes)], geoms, scales,
             sprintf("  labs(x = %s, y = %s)", dep(ttl(xa)), dep(ttl(ya))),
             sprintf("  theme_minimal(base_size = %s)", fs),
             sprintf("  theme(legend.position = \"%s\"%s)", leg, if (isFALSE(ya$showgrid)) ", panel.grid = element_blank()" else ""))
  paste(c(paste0("# ", title), com(caption), com(if (nzchar(srcs %||% "")) paste("Data:", srcs)),
          sprintf("# Written by the Sea Data Explorer, %s. Needs ggplot2: install.packages(\"ggplot2\").", format(Sys.Date(), "%Y-%m-%d")),
          if (panels) "# The chart had several panels; they are drawn into one here (add facet_wrap() to split them).",
          "library(ggplot2)", "",
          if (any_ts) c("# The first day of each month of a monthly series", "months_of <- function(x) seq(as.Date(sprintf(\"%d-%02d-01\", start(x)[1], start(x)[2])), by = \"month\", length.out = length(x))", ""),
          if (length(data_lines)) c("# ---- Data", data_lines, ""),
          "# ---- Plot", "g <- ggplot() +", paste0(parts, c(rep(" +", length(parts) - 1), "")),
          "g   # ggsave(\"figure.png\", g, width = 8, height = 4.5, dpi = 300) saves it"), collapse = "\n")
}
# "Plot as": the same values drawn another way. Line charts (Time series, The average year) can be redrawn as lines,
# lines and points, points, bars, areas or steps; the box plots of Places compared as boxes, bars of the mean, or the
# median as a point with the middle 50% as an error bar. Bands (filled ranges) are left as they are.
PLOT_AS_LINES <- c("Lines" = "lines", "Lines and points" = "lines_markers", "Points" = "markers", "Bars" = "bars",
                   "Area" = "area", "Steps" = "step")
PLOT_AS_BOX <- c("Box plots" = "box", "Bars: mean" = "mean_bars", "Points: median ± middle 50%" = "median_points")
retype <- function(b, kind) {
  if (is.null(kind) || kind %in% c("lines", "box")) return(b)
  b$x$data <- lapply(b$x$data, function(tr) {
    ty <- tr$type %||% "scatter"
    if (ty == "box") {
      if (kind == "mean_bars") return(Filter(Negate(is.null), list(type = "bar", x = tr$x, y = tr$mean, name = tr$name, legendgroup = tr$legendgroup,
                                           showlegend = tr$showlegend, marker = list(color = tr$marker$color), xaxis = tr$xaxis, yaxis = tr$yaxis,
                                           hovertemplate = "mean %{y:.3g}<extra>%{x}</extra>")))
      if (kind == "median_points") return(Filter(Negate(is.null), list(type = "scatter", mode = "markers", x = tr$x, y = tr$median, name = tr$name,
                                               legendgroup = tr$legendgroup, showlegend = tr$showlegend, xaxis = tr$xaxis, yaxis = tr$yaxis,
                                               marker = list(color = tr$marker$color, size = 11),
                                               error_y = list(type = "data", symmetric = FALSE, array = unlist(tr$q3) - unlist(tr$median),
                                                              arrayminus = unlist(tr$median) - unlist(tr$q1), color = tr$marker$color, thickness = 2, width = 6),
                                               hovertemplate = "median %{y:.3g}<extra>%{x}</extra>")))
      return(tr)
    }
    if (ty != "scatter" || !grepl("lines", tr$mode %||% "") || !is.null(tr$fill) && !identical(tr$fill, "none")) return(tr)
    switch(kind,
      lines_markers = { tr$mode <- "lines+markers"; tr$marker <- modifyList(tr$marker %||% list(), list(color = tr$line$color, size = 5)) },
      markers = { tr$mode <- "markers"; tr$marker <- modifyList(tr$marker %||% list(), list(color = tr$line$color, size = 6)); tr["line"] <- list(NULL) },
      bars = { tr <- list(type = "bar", x = tr$x, y = tr$y, name = tr$name, legendgroup = tr$legendgroup, showlegend = tr$showlegend,
                          marker = list(color = tr$line$color, opacity = if (identical(tr$line$dash, "dot")) 0.45 else 0.9),
                          xaxis = tr$xaxis, yaxis = tr$yaxis, hovertemplate = tr$hovertemplate) },
      area = { tr$fill <- "tozeroy"; tr$fillcolor <- NULL },
      step = { tr$line$shape <- "hv" })
    Filter(Negate(is.null), tr)
  })
  b
}
# "Chart style": font size, line width, point size, gridlines and legend position for every Analyze data chart.
CHART_LEGEND <- c("Legend below" = "bottom", "Legend right" = "right", "Legend above" = "top", "No legend" = "none")
restyle <- function(b, st) {
  fs <- st$font %||% 12; lw <- (st$lw %||% 2) / 2; ms <- st$ms %||% 1
  b$x$layout$font <- modifyList(b$x$layout$font %||% list(), list(size = fs))
  for (k in grep("^[xy]axis[0-9]*$", names(b$x$layout), value = TRUE)) b$x$layout[[k]]$showgrid <- !isFALSE(st$grid)
  b$x$layout$showlegend <- !identical(st$legend, "none")
  b$x$layout$legend <- switch(st$legend %||% "bottom", right = list(orientation = "v", x = 1.02, y = 1),
                              top = list(orientation = "h", y = 1.12), list(orientation = "h", y = -0.18))
  b$x$data <- lapply(b$x$data, function(tr) {
    ty <- tr$type %||% "scatter"
    if (ty == "scatter" && grepl("lines", tr$mode %||% "lines")) tr$line$width <- (tr$line$width %||% 2) * lw
    if (!is.null(tr$marker$size) && is.numeric(tr$marker$size)) tr$marker$size <- tr$marker$size * ms
    else if (ty == "scatter" && grepl("markers", tr$mode %||% "")) tr$marker$size <- 6 * ms
    tr })
  b
}
# Recolour a plotly chart: every non-grey colour found in its traces (marker, line, fill), in order of first use, is
# replaced by the next colour of the scheme, keeping any transparency.
recolor <- function(p, pal) {
  if (is.null(p) || is.null(pal) || identical(pal, "area")) return(p)
  b <- plotly::plotly_build(p)
  key <- function(x) { if (!is.character(x) || length(x) != 1 || is.na(x)) return(NA_character_)
    m <- regmatches(x, regexec("^rgba?\\(\\s*([0-9.]+)\\s*,\\s*([0-9.]+)\\s*,\\s*([0-9.]+)", x))[[1]]
    rgb <- if (length(m) == 4) as.numeric(m[2:4]) else tryCatch(as.numeric(grDevices::col2rgb(x)[, 1]), error = function(e) NULL)
    if (is.null(rgb) || diff(range(rgb)) < 20) return(NA_character_)    # greys, black and white stay as they are
    sprintf("#%02X%02X%02X", round(rgb[1]), round(rgb[2]), round(rgb[3])) }
  alpha_of <- function(x) { m <- regmatches(x, regexec("^rgba\\([^,]+,[^,]+,[^,]+,\\s*([0-9.]+)", x))[[1]]; if (length(m) == 2) as.numeric(m[2]) else 1 }
  paths <- list(c("marker", "color"), c("line", "color"), "fillcolor", c("marker", "line", "color"))
  seen <- character()
  for (tr in b$x$data) for (pth in paths) { k <- key(tryCatch(tr[[pth]], error = function(e) NULL)); if (!is.na(k)) seen <- union(seen, k) }
  if (!length(seen)) return(b)
  new <- chart_pal_cols(pal, length(seen)); if (!length(new)) return(b)
  new <- rep_len(new, length(seen)); names(new) <- seen
  swap <- function(x) { k <- key(x); if (is.na(k)) return(x); a <- alpha_of(x); v <- as.numeric(grDevices::col2rgb(new[[k]])[, 1])
    if (a < 1) sprintf("rgba(%d,%d,%d,%s)", v[1], v[2], v[3], a) else new[[k]] }
  b$x$data <- lapply(b$x$data, function(tr) { for (pth in paths) { v <- tryCatch(tr[[pth]], error = function(e) NULL)
    if (is.character(v) && length(v) == 1) tr[[pth]] <- swap(v) }; tr })
  b
}
SEASONS <- list(All = 1:12, Winter = c(12, 1, 2), Spring = 3:5, Summer = 6:8, Autumn = 9:11)
# Each month's season (1 winter to 4 autumn) and season-year: December belongs to the next year's winter, so winter
# 2024 is December 2023 to February 2024. A season is drawn at its middle month (January, April, July, October).
SEASON_NAMES <- c("Winter", "Spring", "Summer", "Autumn")
M_SEAS <- c(1, 1, 2, 2, 2, 3, 3, 3, 4, 4, 4, 1)[M_MON]
M_SYEAR <- M_YEAR + (M_MON == 12)
season_date <- function(sy, s) as.Date(sprintf("%d-%02d-15", sy, c(1, 4, 7, 10)[s]))
GROUP_COL <- c("Large whales" = "#440154", "Dolphins and porpoises" = "#3E4B89", "Seals" = "#25848E",
               "Sharks, fish and turtles" = "#38B977", "Other" = "#BBDF27")
DMR_FIRST <- if (HAS_DMR) min(med$effort$month) else NA_integer_

# Named places for quick areas: approximate boxes (lon min, lon max, lat min, lat max) from config/region.yml, ocean
# cells only.
PLACES <- REGION$places %||% list()
# Named places (config/region.yml) as choices for comparisons, next to the marked areas, each with its own color.
PLACE_CH <- if (length(PLACES)) setNames(paste0("P:", names(PLACES)), names(PLACES)) else character()
PLACE_COL <- setNames(rep_len(c("#8C6D31", "#7B4173", "#3182BD", "#E6550D", "#31A354", "#843C39", "#5254A3", "#BD9E39", "#AD494A", "#637939"),
                              length(PLACES)), names(PLACES))
# Uploaded places (R/places.R): sets of polygons such as lobster zones, saved in app/data/places/ and shared by every
# session. UPL$places holds each place by key ("u.<set>.<n>"); a session reloads it when a set is added or removed.
UPL <- new.env()
upl_load <- function() { s <- load_place_sets(data_dir); UPL$sets <- s
  UPL$places <- setNames(unlist(lapply(s, function(z) lapply(z$places, function(p) c(p, set = z$name, set_id = z$id))), recursive = FALSE),
                         unlist(lapply(s, function(z) vapply(z$places, `[[`, "", "key")))) %||% list(); invisible(s) }
upl_load()
UPL_PAL <- c("#1B7837", "#762A83", "#B35806", "#01665E", "#8E0152", "#2D004B", "#7F3B08", "#053061")
place_label <- function(key) if (startsWith(key, "u.")) UPL$places[[key]]$label %||% key else if (key == "dmr") "DMR survey area" else if (key == "eco") "EcoMon tows" else key
place_col <- function(key) if (startsWith(key, "u.")) UPL_PAL[(match(key, names(UPL$places)) - 1) %% length(UPL_PAL) + 1] else PLACE_COL[[key]] %||% "#555555"
place_cells <- function(name) {
  if (name == "dmr") return(sort(intersect(unique(med$effort$cell), which(OCEAN))))
  if (name == "eco") return(sort(intersect(unique(eco$tows$cell), which(OCEAN))))
  if (startsWith(name, "u.")) return(intersect(UPL$places[[name]]$cells %||% integer(), which(OCEAN)))
  b <- PLACES[[name]]; which(OCEAN & env$lon >= b[1] & env$lon <= b[2] & env$lat >= b[3] & env$lat <= b[4])
}

# Environment at each sighting: the value of every environmental layer in the sighting's 1/12° cell and month.
# Monthly fields end in December 2025, so later sightings have depth only.
med$sightings[, sid := .I]
# Pinning sightings and comparing their conditions needs both the surveys and the environmental fields.
HAS_PINS <- HAS_DMR && HAS_ENV
SIGHT_ENV <- if (HAS_PINS) as.data.table(lapply(env$vars, function(v)
  if (ncol(v$values) == 1) v$values[med$sightings$cell, 1] else v$values[cbind(med$sightings$cell, med$sightings$month)])) else data.table(x = integer(nrow(med$sightings)))
SIGHT_ENV[, sid := med$sightings$sid]
ENV_SHORT <- c(sst = "SST", bt = "Bottom T", sss = "Salinity", mld = "Mixed layer", cur = "Current", chl = "Chl-a",
               wind = "Wind", depth = "Depth")

# Squares of k x k grid cells. A square is drawn and selectable if it holds an ocean cell.
blocks_for <- function(k) {
  bc <- (CELL_COL - 1) %/% k; br <- (CELL_ROW - 1) %/% k; id <- br * 1000 + bc
  ids <- sort(unique(id[OCEAN]))
  b <- data.frame(id = ids, bc = ids %% 1000, br = ids %/% 1000)
  b$lng1 <- G$xmin + b$bc * k * G$res; b$lng2 <- pmin(b$lng1 + k * G$res, G$xmax)
  b$lat2 <- G$ymax - b$br * k * G$res; b$lat1 <- pmax(b$lat2 - k * G$res, G$ymin)
  list(k = k, cell_block = id, blocks = b)
}
BLOCKS <- lapply(BLOCK_SIZES, blocks_for); names(BLOCKS) <- as.character(BLOCK_SIZES)

# ---- Data sources -------------------------------------------------------------------------------------------------
# One entry per data source. Every layer names its source (`src`); the app shows the source's badge wherever the
# layer's values appear (layer picker, map, tabs, Data tab), so it is always clear where a number comes from.
# The environment layers were fetched with the datamatch R package (C. H. Ross), whose cache taupatch keeps. Its
# guides explain each source, how to match the same fields to your own points, and how to fetch more.
DM_URL <- "https://camilleross.org/datamatch/"
DATAMATCH <- list(home = DM_URL, start = paste0(DM_URL, "articles/datamatch.html"),
                  matching = paste0(DM_URL, "articles/datamatch.html#matching"),
                  sources = paste0(DM_URL, "articles/sources.html"), covariates = paste0(DM_URL, "articles/covariates.html"),
                  terrain = paste0(DM_URL, "articles/covariates.html#seafloor-terrain"),
                  working = paste0(DM_URL, "articles/working-with-data.html"),
                  resampling = paste0(DM_URL, "articles/working-with-data.html#resampling"))
dm_link <- function(key, text) tags$a(href = DATAMATCH[[key]], target = "_blank", rel = "noopener", text)
dm_guide <- function(key, text) span(class = "text-muted", "Fetched with datamatch: ", dm_link(key, text))

SOURCES <- list(
  glorys = list(short = "Copernicus GLORYS12", col = "#440154", provider = "Copernicus Marine Service (EU)",
    what = "Ocean model reanalysis, assimilating satellite and in-situ observations", product = "GLOBAL_MULTIYEAR_PHY_001_030",
    res = "1/12°, monthly", dates = "Jan 2003 – Dec 2025", use = "Public; Copernicus Marine license",
    file = "taupatch/data/copernicus_cache (monthly NetCDF)", guide = dm_guide("sources", "choosing a data source")),
  globcolour = list(short = "Copernicus GlobColour", col = "#453581", provider = "Copernicus Marine Service (EU)",
    what = "Satellite ocean color, merged sensors, gap-filled (L4)", product = "OCEANCOLOUR_GLO_BGC_L4_MY_009_104",
    res = "4 km averaged to 1/12°, monthly", dates = "Jan 2003 – Dec 2025", use = "Public; Copernicus Marine license",
    file = "taupatch/data/copernicus_cache (monthly NetCDF)", guide = dm_guide("sources", "choosing a data source")),
  cwind = list(short = "Copernicus WIND", col = "#34618D", provider = "Copernicus Marine Service (EU)",
    what = "Satellite scatterometer winds blended with a reanalysis (L4)", product = "WIND_GLO_PHY_CLIMATE_L4_MY_012_003",
    res = "0.25° interpolated to 1/12°, monthly", dates = "Jan 2003 – Dec 2025", use = "Public; Copernicus Marine license",
    file = "taupatch/data/copernicus_cache (monthly NetCDF)", guide = dm_guide("sources", "choosing a data source")),
  etopo = list(short = "NOAA ETOPO", col = "#24868E", provider = "NOAA NCEI, read with the marmap R package through datamatch",
    what = "Global relief model (bathymetry)", product = "ETOPO, 2 arc-minute",
    res = "2 arc-min averaged to 1/12°; static", dates = "Does not change with time", use = "Public",
    file = "taupatch/data/copernicus_cache/bathymetry (marmap CSV)", guide = dm_guide("terrain", "seafloor terrain")),
  dmr = list(short = "Maine DMR surveys", col = "#25AB82", provider = "Maine Department of Marine Resources",
    what = "Marine mammal vessel and aerial surveys: track on watch and sightings", product = med$source,
    res = "Each track fix and sighting placed in its 1/12° square", dates = "Mar 2024 – Jun 2026",
    use = "Private: belongs to the Maine DMR program; keep on this machine, do not share", file = "dsmfit/data/whale"),
  ecomon = list(short = "NOAA EcoMon", col = "#66CB5D", provider = "NOAA Northeast Fisheries Science Center",
    what = "Ecosystem Monitoring zooplankton bongo tows (333 µm, oblique)", product = eco$source,
    res = "Each tow placed in its 1/12° square", dates = if (HAS_ECO) sprintf("Jan 2003 – %s (public release)", format(max(eco$tows$date), "%b %Y")) else "", use = "Public",
    file = "tauocc/data/ECOMON/Updated"),
  user = list(short = "Connected source", col = "#C9E120", provider = "", what = "", product = "", res = "", dates = "", use = "", file = ""))
# Connected sources add their entries at run time (key "c:<id>"); src_info() looks in both.
CONN_REG <- new.env()
src_info <- function(key) if (!is.null(SOURCES[[key]])) SOURCES[[key]] else CONN_REG[[key]] %||% SOURCES$user
ENV_SRC <- c(sst = "glorys", bt = "glorys", sss = "glorys", mld = "glorys", cur = "glorys", chl = "globcolour",
             wind = "cwind", depth = "etopo")
src_badge <- function(key, text = src_info(key)$short)
  span(class = "src-badge", style = sprintf("background:%s;color:%s", src_info(key)$col, ink_on(src_info(key)$col)), text)
# One "Data:" line naming the sources of some layers, with the product and dates of each.
src_line <- function(L, extra = NULL) {
  keys <- unique(c(vapply(L, function(l) l$src %||% "user", ""), extra))
  div(class = "src-line", span(class = "text-muted me-1", "Data:"),
      lapply(keys, function(k) span(class = "me-2", src_badge(k),
        span(class = "text-muted", sprintf(" %s, %s", src_info(k)$what, src_info(k)$dates)))))
}

# ---- Layers -------------------------------------------------------------------------------------------------------
# A layer's `cube` is list(num, den): cell x month matrices. stat "mean" and "ratio" report scale * num / den;
# "sum" reports num (survey effort, record counts), with zero shown as no data on the map.
ENV_LAYERS <- lapply(env$vars, function(v) list(
  id = paste0("env:", v$key), label = v$label, units = v$units, src = ENV_SRC[[v$key]],
  group = "Environment — Copernicus Marine, NOAA ETOPO", source = v$source,
  stat = "mean", scale = 1, palette = v$palette, log = isTRUE(v$log), static = isTRUE(v$static)))
names(ENV_LAYERS) <- vapply(ENV_LAYERS, `[[`, "", "id")
DMR_LAYERS <- list(
  "dmr:rate" = list(id = "dmr:rate", label = "Marine mammals: animals per 100 km", units = "animals / 100 km",
                    group = "Marine mammals — Maine DMR surveys", stat = "ratio", scale = 100, palette = "plasma"),
  "dmr:grate" = list(id = "dmr:grate", label = "Marine mammals: sightings per 100 km", units = "sightings / 100 km",
                     group = "Marine mammals — Maine DMR surveys", stat = "ratio", scale = 100, palette = "plasma"),
  "dmr:effort" = list(id = "dmr:effort", label = "Marine mammals: survey effort", units = "km on watch",
                      group = "Marine mammals — Maine DMR surveys", stat = "sum", scale = 1, palette = "viridis"))
# One layer per whale species: that species' sightings on watch per 100 km on watch, whatever species the sidebar picks
# (the sidebar's platforms and least effort still apply). Named whales only (not "unidentified" records), most
# sighted first; the pilot whale, listed by the surveys with dolphins, is a whale and is included.
WHALE_SP <- med$species[(group == "Large whales" & !startsWith(code, "UN")) | code == "PIWH"][order(-n_sightings)]
for (i in seq_len(nrow(WHALE_SP))) { w <- WHALE_SP[i]; id <- paste0("dmr:sp:", w$code)
  DMR_LAYERS[[id]] <- list(id = id, label = sprintf("%s: sightings per 100 km", w$name), units = "sightings / 100 km",
                           group = "Whales by species — Maine DMR surveys", stat = "ratio", scale = 100, palette = "plasma",
                           species = w$code, n_sightings = w$n_sightings) }
for (k in names(DMR_LAYERS)) DMR_LAYERS[[k]] <- modifyList(list(log = FALSE, static = FALSE, src = "dmr",
  source = sprintf("Maine DMR marine mammal vessel and aerial surveys (%s)", med$source)), DMR_LAYERS[[k]])
# EcoMon: the mean over tows of the density of the taxa chosen (num = summed densities, den = tows). Densities span
# five orders of magnitude, so the map colors on a log scale, with anything under 1 per 100 m³ colored as 1.
ECO_LAYERS <- list(
  "eco:abund" = list(id = "eco:abund", label = "Zooplankton: animals per 100 m³", units = "animals / 100 m³",
                     stat = "mean", scale = 1, palette = "viridis", log = TRUE, floor = 1),
  "eco:biovol" = list(id = "eco:biovol", label = "Zooplankton: biovolume", units = "ml / 100 m³",
                      stat = "mean", scale = 1, palette = "viridis", log = TRUE, floor = 1),
  "eco:tows" = list(id = "eco:tows", label = "Zooplankton: plankton tows", units = "tows",
                    stat = "sum", scale = 1, palette = "viridis", log = FALSE))
for (k in names(ECO_LAYERS)) ECO_LAYERS[[k]] <- modifyList(list(static = FALSE, src = "ecomon", group = "Zooplankton — NOAA EcoMon tows",
  source = sprintf("NOAA NEFSC EcoMon bongo tows, 333 µm, oblique (%s)", eco$source)), ECO_LAYERS[[k]])

dense <- function(cell, month, x) {   # cell x month matrix of sums
  m <- matrix(0, NCELL, NM); ok <- !is.na(cell) & !is.na(month)
  if (any(ok)) { a <- data.table(cell = cell[ok], month = month[ok], x = x[ok])[, .(x = sum(x)), by = .(cell, month)]
                 m[cbind(a$cell, a$month)] <- a$x }
  m
}
eco_ones <- dense(eco$tows$cell, eco$tows$month, rep(1, nrow(eco$tows)))
eco_biovol <- list(num = dense(eco$tows$cell, eco$tows$month, eco$tows$biovol), den = eco_ones)

taxon_choices <- function() {
  tx <- eco$taxa
  c(list("All zooplankton" = c("All taxa" = "all")),
    list("Groups" = setNames(paste0("grp:", unique(tx$group)), paste0("All ", tolower(unique(tx$group))))),
    lapply(split(tx, factor(tx$group, unique(tx$group))), function(d) setNames(d$col, sprintf("%s (in %d tows)", d$name, d$n_tows))))
}
taxon_cols <- function(sel) {
  if (is.null(sel) || !length(sel) || "all" %in% sel) return(eco$taxa$col)
  unique(unlist(lapply(sel, function(s) if (startsWith(s, "grp:")) eco$taxa$col[eco$taxa$group == sub("grp:", "", s)] else s)))
}
taxon_label <- function(sel) {
  cols <- taxon_cols(sel)
  if (is.null(sel) || !length(sel) || "all" %in% sel) return("all zooplankton")
  nm <- ifelse(startsWith(sel, "grp:"), tolower(sub("grp:", "all ", sel)), eco$taxa$name[match(sel, eco$taxa$col)])
  if (length(nm) > 2) paste(length(cols), "taxa") else paste(nm, collapse = " + ")
}
logv <- function(L, x) log10(pmax(x, L$floor %||% 1e-6))

env_cube_cache <- new.env()
env_cube <- function(key) {
  if (!is.null(env_cube_cache[[key]])) return(env_cube_cache[[key]])
  V <- env$vars[[key]]$values
  if (ncol(V) == 1) V <- matrix(V[, 1], NCELL, NM)
  den <- (!is.na(V)) * 1; V[is.na(V)] <- 0
  env_cube_cache[[key]] <- list(num = V, den = den)
}

species_choices <- function() {
  sp <- med$species
  grp <- unique(sp$group)
  c(list("All animals" = c("All species" = "all")),
    list("Groups" = setNames(paste0("grp:", grp), paste0("All ", tolower(grp)))),
    lapply(split(sp, sp$group), function(d) setNames(d$code, sprintf("%s (%d)", d$name, d$n_sightings))))
}
species_codes <- function(sel) {
  if (is.null(sel) || !length(sel) || "all" %in% sel) return(med$species$code)
  unique(unlist(lapply(sel, function(s) if (startsWith(s, "grp:")) med$species$code[med$species$group == sub("grp:", "", s)] else s)))
}

# ---- Helpers ------------------------------------------------------------------------------------------------------
fmt <- function(x, units = NULL) {
  out <- ifelse(is.na(x) | !is.finite(x), "–",
                ifelse(abs(x) >= 100, formatC(x, format = "f", digits = 0, big.mark = ","),
                       formatC(signif(x, 3), format = "fg", digits = 3, flag = "#")))
  out <- sub("\\.$", "", out)
  if (!is.null(units)) out <- ifelse(out == "–", out, paste(out, units))
  out
}
finish <- function(L, num, den, min_den = 0) {
  if (L$stat == "sum") return(num)
  v <- L$scale * num / den
  v[!(den > 0) | den < min_den] <- NA
  v
}
pal_cols <- function(name, n = 256) {
  # Grayscale (sidebar option, for printing): light for low values, dark for high. Its diverging form runs from dark
  # (below the reference) through mid gray (no change) to light (above), so the legend is needed to read the sign.
  if (name == "greys") return(colorRampPalette(c("#f2f2f2", "#111111"))(n))
  if (name == "greys_div") return(colorRampPalette(c("#111111", "#8c8c8c", "#f7f7f7"))(n))
  if (name == "RdBu") return(colorRampPalette(rev(RColorBrewer::brewer.pal(11, "RdBu")))(n))   # blue (low) - white - red (high)
  opt <- c(viridis = "D", magma = "A", inferno = "B", plasma = "C", cividis = "E", mako = "G", rocket = "F", turbo = "H")[[name]]
  viridisLite::viridis(n, option = opt, begin = if (opt %in% c("B", "A", "G", "F")) 0.1 else 0, end = if (opt %in% c("B", "A", "F")) 0.95 else 1)
}
# Map color scales offered in the sidebar, by name. Viridis is the default; the others are the rest of the viridis
# family, a diverging blue-white-red scale, and grayscale for printing. Maps of change (difference from a reference)
# always use a diverging scale: blue-white-red, or its grayscale form when grayscale is chosen.
MAP_PALETTES <- c("Viridis" = "viridis", "Magma" = "magma", "Inferno" = "inferno", "Plasma" = "plasma", "Cividis" = "cividis",
                  "Mako" = "mako", "Rocket" = "rocket", "Turbo" = "turbo", "Blue–white–red" = "RdBu", "Grayscale (for printing)" = "greys")
pal_css <- function(name) sprintf("linear-gradient(90deg, %s)", paste(substr(pal_cols(name, 7), 1, 7), collapse = ", "))
PAL_JS <- jsonlite::toJSON(setNames(lapply(unname(MAP_PALETTES), pal_css), unname(MAP_PALETTES)), auto_unbox = TRUE)   # swatches for the picker

month_label <- function(sel) {
  sel <- sort(as.integer(sel))
  for (s in names(SEASONS)) if (setequal(sel, SEASONS[[s]])) return(if (s == "All") "all months" else tolower(s))
  paste(month.abb[sel], collapse = ", ")
}
# A position as text with the hemisphere from the sign: 43.10°N, 68.25°W.
ll_text <- function(lat, lon) sprintf("%.2f°%s, %.2f°%s", abs(lat), ifelse(lat < 0, "S", "N"), abs(lon), ifelse(lon < 0, "W", "E"))
# What one value of a layer for a place and period is: how its data are pooled over space (the squares) and time
# (the months). Shown beside every comparison so a number is never read without it.
value_how <- function(L) switch(L$stat %||% "mean",
  mean = "the mean of every value in the place and period, all squares and months pooled",
  sum = , count = "the total over the place and period: every square and month added up",
  ratio = "a pooled rate: the total over the place and period divided by the total effort",
  "pooled over the place's squares and the period's months")
value_short <- function(L) switch(L$stat %||% "mean", mean = "mean of all values", sum = , count = "total", ratio = "pooled rate", "pooled")
month_label_cap <- function(sel) { x <- month_label(sel); if (x == "all months") "All months" else paste0(toupper(substr(x, 1, 1)), substring(x, 2)) }
year_label <- function(y) if (y[1] == y[2]) as.character(y[1]) else paste0(y[1], "–", y[2])

# Outline of a set of cells: the cell edges with no neighbor in the set, as one NA-separated polyline.
outline <- function(cells) {
  if (!length(cells)) return(NULL)
  inr <- logical(NCELL); inr[cells] <- TRUE
  c <- CELL_COL[cells]; r <- CELL_ROW[cells]
  x0 <- G$xmin + (c - 1) * G$res; x1 <- x0 + G$res; y1 <- G$ymax - (r - 1) * G$res; y0 <- y1 - G$res
  nb <- function(dc, dr) { cc <- c + dc; rr <- r + dr; ok <- cc >= 1 & cc <= NC & rr >= 1 & rr <= NR
    out <- logical(length(cells)); out[ok] <- inr[(rr[ok] - 1) * NC + cc[ok]]; out }
  segs <- rbind(
    cbind(x0, y1, x1, y1)[!nb(0, -1), , drop = FALSE], cbind(x0, y0, x1, y0)[!nb(0, 1), , drop = FALSE],
    cbind(x0, y0, x0, y1)[!nb(-1, 0), , drop = FALSE], cbind(x1, y0, x1, y1)[!nb(1, 0), , drop = FALSE])
  list(lng = as.vector(rbind(segs[, 1], segs[, 3], NA)), lat = as.vector(rbind(segs[, 2], segs[, 4], NA)))
}

# ---- UI -----------------------------------------------------------------------------------------------------------
# Two working tabs share one sidebar (what to show, and when):
#   Explore: one map to look at a layer; hover a square for its value, click it for its history; sightings.
#   Analyze data: a second map where areas are marked by dragging boxes, periods 1 and 2, and every
#     comparison (value boxes, the comparison builder, time series, seasonal cycle, relationships, profiles).
month_boxes <- checkboxGroupInput("months", NULL, choices = setNames(1:12, substr(month.abb, 1, 3)), selected = 1:12, inline = TRUE)

sidebar <- bslib::sidebar(
  id = "sb", width = 340,
  do.call(bslib::accordion, c(list(id = "sb_acc",
    open = c("Map layer", "Time window"), multiple = TRUE),
    Filter(Negate(is.null), list(
    uiOutput("sb_empty"),
    bslib::accordion_panel("Map layer",
      selectInput("layer", NULL, choices = NULL),
      uiOutput("layer_source"),
      selectInput("block", "Square size", BLOCK_SIZES, selected = 1),
      if (HAS_DMR) checkboxInput("show_sightings", "Show Maine DMR sightings as dots", FALSE),
      selectizeInput("map_pal", "Map colors", MAP_PALETTES, selected = "viridis",
        options = list(render = I(sprintf("{option: function(d, esc) { return '<div class=\"pal-opt\"><span class=\"pal-sw\" style=\"background:' + (%s[d.value] || '') + '\"></span>' + esc(d.label) + '</div>'; },
                                           item: function(d, esc) { return '<div class=\"pal-opt\"><span class=\"pal-sw\" style=\"background:' + (%s[d.value] || '') + '\"></span>' + esc(d.label) + '</div>'; }}",
                                           PAL_JS, PAL_JS))))),
    bslib::accordion_panel("Time window",
      div(class = "when-label", "Years", span(class = "when-tip", "click a bar for one year, shift-click for a span")),
      uiOutput("year_strip"),
      sliderInput("years", NULL, min = min(YEARS), max = max(YEARS), value = YEARS_START, step = 1, sep = "", width = "100%"),
      uiOutput("year_quick"),
      checkboxInput("years_follow", "Match the years to the selected layer's data", TRUE),
      div(class = "when-label mt-2", "Months"),
      uiOutput("season_chips"),
      month_boxes),
    # Areas are marked on the Explore map: pick an area, then drag a box (app/www/explorer.js); named places and
    # hotspots mark areas in one click. The marked areas are the places Analyze data compares.
    bslib::accordion_panel("Areas",
      div(class = "where-panel",
          div(class = "panel-label", "Area"), uiOutput("area_chips"),
          div(class = "panel-label", "Tool"), uiOutput("area_tools"),
          div(class = "panel-label", "Name (optional)"),
          div(class = "name-row", uiOutput("name_label", inline = TRUE),
              textInput("area_name", NULL, placeholder = "e.g. Inshore", width = "100%")),
          tags$details(class = "panel-more", tags$summary("📍 Named places"), uiOutput("place_row")),
          tags$details(class = "panel-more hs-box", tags$summary("🔥 Find hotspots"),
            p(class = "small text-muted mb-1", "Marks the squares with the highest values of a layer, in period 1, as areas: one square per area."),
            selectInput("hs_layer", NULL, choices = NULL, width = "100%"),
            div(class = "d-flex gap-2",
                selectInput("hs_n", "How many", 1:4, selected = 2, width = "50%"),
                selectInput("hs_k", "Square size", BLOCK_SIZES, selected = BLOCK_SIZES[min(2, length(BLOCK_SIZES))], width = "50%")),
            actionButton("hs_go", "Mark hotspots (replaces current areas)", class = "btn-sm btn-primary w-100"),
            uiOutput("hs_msg")),
          div(class = "d-flex flex-wrap gap-2 mt-2",
              actionButton("clear_region", "Clear this area", class = "btn-sm btn-outline-secondary"),
              actionButton("clear_all", "Clear all", class = "btn-sm btn-outline-secondary")))),
    if (HAS_DMR) bslib::accordion_panel("Marine mammal options (Maine DMR)",
      selectInput("species", "Species", species_choices(), selected = "grp:Large whales", multiple = TRUE),
      checkboxGroupInput("platform", "Platform", c("Vessel" = "vessel", "Aerial" = "aerial"), selected = c("vessel", "aerial"), inline = TRUE),
      numericInput("min_km", "Minimum survey effort in a square (km on watch)", value = 10, min = 0, step = 5),
      helpText("Rates are animals (or sightings) seen on watch per 100 km of track on watch. They are not corrected",
               "for detection: they mix where animals are with how easily they are seen (sea state, platform).",
               "Surveys run March 2024 to June 2026; environment layers end in December 2025.")),
    if (HAS_ECO) bslib::accordion_panel("Zooplankton options (NOAA EcoMon)",
      selectInput("taxa", "Taxa", taxon_choices(), selected = "CALANUS_FINMARCHICUS_100M3", multiple = TRUE),
      helpText("Animals per 100 m³ is the average over the tows in a square (or area, or month) of the density of the",
               "taxa chosen, added together. Taxa are counted once each, so a group is the sum of its members.",
               "Tows are 333 µm bongo nets from the surface to near the bottom (at most 200 m): small copepods are",
               sprintf("under-caught. Tows run every season, 2003 to %s (the public release), but most squares are towed only a few times.",
                       if (HAS_ECO) format(max(eco$tows$date), "%B %Y") else "")))))))
)

# ---- Explore tab ----------------------------------------------------------------------------------------------
# A button under a chart that adds a picture of it to the report (www/explorer.js takes the picture).
report_btn <- function(plot, label = "＋ Add chart to report")
  span(class = "d-inline-flex gap-2",
       tags$button(type = "button", class = "btn btn-sm btn-outline-primary add-report", `data-plot` = plot, label),
       tags$button(type = "button", class = "btn btn-sm btn-outline-secondary show-code", `data-plot` = plot,
                   title = "The R code that redraws this chart as it is drawn now", "</> Plotting code"))

explore <- div(
  uiOutput("no_data"),
  bslib::card(full_screen = TRUE, class = "map-card",
    # One title row (what the map shows, and the view menu), one quiet line (whole-map value, source, what a click does).
    bslib::card_header(class = "emap-head",
      div(class = "d-flex justify-content-between align-items-center gap-3",
          div(class = "emap-title", textOutput("emap_title", inline = TRUE)),
          div(class = "map-mode", selectInput("mode", NULL, MAP_VIEWS, width = "260px"))),
      div(class = "emap-sub", uiOutput("emap_stat", inline = TRUE), uiOutput("map_source", inline = TRUE),
          span(class = "emap-hint", "Click a square for its history · mark areas under ", actionLink("open_areas", "Areas"), " in the sidebar · ",
               "to compare places and periods, open ", actionLink("go_compare", "Analyze data →")))),
    uiOutput("area_hint"),
    leaflet::leafletOutput("map", height = 580)),
  do.call(bslib::navset_card_tab, c(list(id = "etabs", full_screen = TRUE), Filter(Negate(is.null), list(
    bslib::nav_panel("Clicked square over time",
      uiOutput("sq_note"), plotly::plotlyOutput("sq_plot", height = 320), uiOutput("src_sq"), report_btn("sq_plot")),
    if (HAS_PINS) bslib::nav_panel("Compare sightings",
      p(class = "small text-muted", "Turn on ", tags$em("Show Maine DMR sightings as dots"), ", then click dots on the map to pin them here.",
        "Each environmental value is that layer's monthly mean in the 1/12° square (about 8 km) and month of the sighting, not a measurement at the animal.",
        "To match environmental data to your own points at their own resolution, see the datamatch guide",
        tags$a(href = DATAMATCH$matching, target = "_blank", "Matching"), "."),
      div(class = "d-flex flex-wrap gap-3 align-items-end small",
          selectInput("pin_var", "Chart", setNames(names(ENV_SHORT), vapply(env$vars[names(ENV_SHORT)], function(v) paste0(v$label, " (", v$units, ")"), "")), width = "300px"),
          checkboxInput("pin_context", "Also draw each square's normal (its average for each calendar month, all years)", TRUE),
          actionButton("pin_clear", "Clear pinned sightings", class = "btn-sm btn-outline-secondary mb-3")),
      uiOutput("pin_diff"),
      plotly::plotlyOutput("pin_plot", height = 380), report_btn("pin_plot"),
      DT::DTOutput("pin_tbl"), uiOutput("src_pin")),
    if (HAS_DMR) bslib::nav_panel("Sightings",
      p(class = "small text-muted", "Maine DMR sightings in the time window, for the species and platforms selected, inside the areas marked on the map (Areas, in the sidebar; everywhere if none is marked)."),
      DT::DTOutput("sightings_tbl"), uiOutput("src_sight"))))))
)

# ---- Analyze data tab (Compare) ---------------------------------------------------------------------------------
# One screen, no sidebar: the question and its answer first; below them, side by side, the places and the periods the
# question uses; then the charts. Period 1 and the layer are the same as Explore's (kept in step by the server), so
# the sidebar is not needed here.
compare <- div(class = "cmp-page",
  uiOutput("no_data_cmp"),
  # What to analyze, shared by the three kinds of analysis below: variables, places and the time window (period 1, the
  # same as Explore's sidebar), and period 2 for comparisons of two spans of years.
  bslib::card(class = "cmp-setup-bar",
    div(class = "setup-grid",
      div(div(class = "panel-label", "Variables"),
          selectizeInput("cmp_layer", NULL, choices = NULL, multiple = TRUE, width = "100%",
                         options = list(maxItems = 4, plugins = list("remove_button"), placeholder = "pick up to four"))),
      div(div(class = "panel-label", "Places"),
          selectizeInput("cmp_sel", NULL, choices = c("Whole map" = "whole"), selected = "whole", multiple = TRUE, width = "100%",
                         options = list(plugins = list("remove_button"), placeholder = "the whole map, areas, named places"))),
      div(div(class = "panel-label", "Years", span(class = "text-muted small fw-normal text-transform-none", " · same as Explore")),
          sliderInput("p1_years", NULL, min = min(YEARS), max = max(YEARS), value = YEARS_START, step = 1, sep = "", width = "100%")),
      div(div(class = "panel-label", "Months"),
          checkboxGroupInput("p1_months", NULL, choices = setNames(1:12, month.abb), selected = 1:12, inline = TRUE))),
    # Period 2: only when the map shows a change or the Space and time tab is open.
    conditionalPanel("input.mode == 'change' || input.atype == 'Space and time'",
      div(class = "d-flex align-items-center gap-3 setup-p2", span(class = "panel-label m-0 text-nowrap", "Period 2 years"),
          div(class = "flex-grow-1", style = "max-width: 520px", sliderInput("years_b", NULL, min = min(YEARS), max = max(YEARS),
              value = c(min(YEARS), min(max(YEARS), min(YEARS) + 4)), step = 1, sep = "", width = "100%")),
          span(class = "small text-muted", "same months as above"))),
    uiOutput("cmp_layer_opts")),
  bslib::navset_pill(id = "atype",
    # ---- 1. Time series: one place (or several) through time ------------------------------------------------------
    bslib::nav_panel("Time series",
      bslib::card(class = "an-card", full_screen = TRUE,
        bslib::card_header(tags$b("Over time"), span(class = "text-muted small ms-2", "each place picked above, every month or season of every year")),
          div(class = "d-flex flex-wrap gap-4 small",
              radioButtons("ts_step", NULL, c("Month by month" = "month", "Season by season" = "season"), inline = TRUE),
              div(class = "plot-as", selectInput("as_ts_plot", NULL, setNames(PLOT_AS_LINES, paste("Plot as:", names(PLOT_AS_LINES))), width = "190px")),
              checkboxInput("ts_anom", "As anomaly (difference from that month's average)", FALSE),
              checkboxInput("ts_whole", "Also draw the whole map", FALSE)),
        plotly::plotlyOutput("ts_plot", height = 380), uiOutput("src_ts"), report_btn("ts_plot")),
      bslib::card(class = "an-card", full_screen = TRUE,
        bslib::card_header(class = "d-flex align-items-center flex-wrap gap-2",
          tags$b("The average year"), span(class = "text-muted small", "each calendar month over the years of period 1, ± 1 SD between years"),
          div(class = "plot-as ms-auto", selectInput("as_season_plot", NULL, setNames(PLOT_AS_LINES, paste("Plot as:", names(PLOT_AS_LINES))), width = "190px"))),
        plotly::plotlyOutput("season_plot", height = 340), uiOutput("src_season"), report_btn("season_plot"))),
    # ---- 2. Spatial: places and squares within period 1 ----------------------------------------------------------
    bslib::nav_panel("Spatial",
      div(class = "small text-muted mb-2 sp-note", "Places are the areas marked on the ", actionLink("go_areas", "Explore map (Areas, in its sidebar)"),
          " and the named places; pick which to compare in ", tags$b("Places"), " above. The map's views (trend, variability, and others) are on Explore too."),
      bslib::navset_card_pill(id = "sp_tabs", full_screen = TRUE,
        bslib::nav_panel("Places compared",
          p(class = "small text-muted mb-2", "Each place picked above, for each variable: the box spans the middle 50% of its values, the whiskers the range chosen here, ",
            "the line is the median and the diamond the mean. Each value is one square (at the square size set in Explore) in one month of period 1."),
          div(class = "small d-flex flex-wrap gap-3", selectInput("as_ml_plot", "Plot as", PLOT_AS_BOX, width = "250px"),
              selectInput("ml_q", "Whiskers", width = "260px", selected = "0.1",
                              c("Middle 80% (10th–90th percentile)" = "0.1", "Middle 90% (5th–95th)" = "0.05",
                                "Middle 50% (25th–75th)" = "0.25", "Full range (lowest–highest)" = "0"))),
          uiOutput("ml_note"),
          uiOutput("ml_plot_ui"),
          uiOutput("ml_tbl"), uiOutput("src_ml"), report_btn("ml_plot")),
        bslib::nav_panel("Relationship",
          div(class = "d-flex flex-wrap gap-3 small",
              selectInput("rel_x", "Across (x)", choices = NULL, width = "260px"),
              selectInput("rel_y", "Up (y)", choices = NULL, width = "260px"),
              radioButtons("rel_kind", "Chart", c("Average of y for ranges of x" = "bin", "Scatter: every square and month" = "scatter"), width = "240px"),
              numericInput("rel_bins", "Bins", 8, min = 3, max = 20, width = "90px")),
          uiOutput("rel_note"),
          plotly::plotlyOutput("rel_plot", height = 380), uiOutput("src_rel"), report_btn("rel_plot")),
        bslib::nav_panel("Area statistics",
          p(class = "small text-muted", "Every layer averaged over each marked area for the time window (period 1). The Source column says where each row comes from; the Data tab lists the sources in full."),
          DT::DTOutput("profile")),
        )),
    # ---- 3. Space and time: places compared across periods, seasons or months -------------------------------------
    bslib::nav_panel("Space and time",
      bslib::card(class = "an-card", full_screen = TRUE,
        div(class = "d-flex flex-wrap gap-4 align-items-end small",
            selectizeInput("cmp_per", "Periods", choices = NULL, multiple = TRUE, width = "320px",
                           options = list(plugins = list("remove_button"), placeholder = "periods")),
            radioButtons("cmp_split", "Break down by", c("Season" = "season", "Month" = "month", "Whole period" = "none"), inline = TRUE)),
        radioButtons("cmp_chart", NULL, c("Values" = "bars", "Dots" = "dots", "Difference from the reference" = "diff",
                     "Spread across squares" = "spread", "Through the year" = "year_mon", "Year by year" = "years"), inline = TRUE),
        plotly::plotlyOutput("cmp_plot", height = 420), uiOutput("src_cmp"),
        div(class = "d-flex flex-wrap gap-2 mt-1", report_btn("cmp_plot"),
            actionButton("cmp_report", "＋ Add result with statistics to report", class = "btn-sm btn-outline-primary")))),
    # which variable the charts draw (when several are picked) and the colours of every chart on the page (recolor())
    bslib::nav_spacer(),
    bslib::nav_item(uiOutput("cmp_chart_var_ui", inline = TRUE)),
    bslib::nav_item(div(class = "chart-pal", selectInput("chart_pal", NULL, CHART_PALS, width = "230px"))),
    bslib::nav_item(bslib::popover(
      tags$button(type = "button", class = "btn btn-sm btn-outline-primary chart-style-btn", "Aa  Chart style"),
      title = "Chart style (every chart on this page)",
      sliderInput("chart_font", "Font size", min = 9, max = 22, value = 12, step = 1, width = "100%"),
      sliderInput("chart_lw", "Line width", min = 0.5, max = 6, value = 2, step = 0.5, width = "100%"),
      sliderInput("chart_ms", "Point size (× normal)", min = 0.5, max = 3, value = 1, step = 0.25, width = "100%"),
      checkboxInput("chart_grid", "Gridlines", TRUE),
      selectInput("chart_legend", NULL, CHART_LEGEND, width = "100%"),
      placement = "bottom"))))

# ---- Report tab -----------------------------------------------------------------------------------------------
# Charts and results added with the "＋ Add to report" buttons. The report holds pictures of charts and results in
# words, never data tables, so it can be shared without handing over the data (Maine DMR items are marked private).
report_tab <- div(class = "container-lg py-3", style = "max-width: 1000px",
  bslib::card(bslib::card_header("Report"),
    p(class = "small text-muted", "Charts and comparison results added with ", tags$b("＋ Add to report"), " collect here. ",
      "Reorder them, add a note under each, then download the report as HTML (it opens in any browser) or a Word ",
      "document, or print it and save as PDF. The report holds pictures of the charts and the results in words; it contains no data tables."),
    bslib::layout_columns(col_widths = c(7, 5),
      textInput("rep_title", "Title", sprintf("%s: comparison report", REGION_NAME), width = "100%"),
      textInput("rep_author", "Prepared by", "", width = "100%")),
    textAreaInput("rep_intro", "Introduction (optional)", rows = 2, width = "100%"),
    checkboxInput("rep_code", "Include each figure's plotting code (R: ggplot2 and plotly) in the HTML and Word files", TRUE),
    div(class = "d-flex flex-wrap gap-2",
        downloadButton("rep_dl", "Download report (HTML)", class = "btn-primary"),
        downloadButton("rep_docx", "Download report (Word)", class = "btn-primary"),
        actionButton("rep_print", "Print or save as PDF", class = "btn-outline-primary"),
        downloadButton("rep_code_dl", "Plotting code (R)", class = "btn-outline-primary"),
        actionButton("rep_clear", "Remove everything", class = "btn-outline-secondary ms-auto")),
    tags$details(class = "mt-3 rep-save", tags$summary("Save to a cloud folder or server"),
      div(class = "d-flex flex-wrap gap-2 align-items-end mt-2",
        div(style = "flex:2; min-width: 14rem", selectInput("rep_dest", "Where", c(if (length(CLOUD)) setNames(CLOUD, names(CLOUD)),
            "A folder on this computer" = "local", "A server (SFTP)" = "server"), selected = prefs()$rep_dest, width = "100%")),
        div(style = "flex:3; min-width: 14rem", textInput("rep_dest_path", "Folder", prefs()$rep_dest_path %||% "", width = "100%",
            placeholder = "Reports  (inside the chosen place; a full path for a folder on this computer)")),
        conditionalPanel("input.rep_dest == 'server'", style = "flex:2; min-width: 12rem",
          textInput("rep_host", "Server", prefs()$rep_host %||% "", placeholder = "user@host", width = "100%")),
        actionButton("rep_save", "Save HTML and Word document", class = "btn-outline-primary mb-3")),
      div(class = "form-text", "Both files are written there with today's date in the name. A cloud folder is uploaded by its ",
          "sync app. A report with private data goes only where your organization allows those data."),
      uiOutput("rep_save_msg"))),
  uiOutput("rep_items"))

data_tab <- div(class = "container-lg py-3",
  bslib::card(class = "add-source", bslib::card_header("Add a data source"),
    bslib::layout_columns(col_widths = c(7, 5),
      div(
        radioButtons("cs_type", "1. Where are the data?", c(
          "Upload files or a folder" = "upload",
          "Cloud or network folder (OneDrive, Google Drive, Dropbox, shared drive)" = "cloud",
          "File path on this computer" = "path",
          "Web address or share link" = "url",
          "Server (SFTP, with an SSH key)" = "server",
          "Download: Copernicus Marine (free account)" = "datamatch",
          "Download: NOAA satellite, ERDDAP (no account)" = "erddap",
          "Download: HYCOM ocean model (no account)" = "hycom",
          "Download: OBIS species records (no account)" = "obis")),
        conditionalPanel("input.cs_type == 'upload'",
          uiOutput("cs_up_inputs"),   # the file and folder pickers; drawn anew by Clear
          div(class = "d-flex align-items-center gap-2 mb-1",
            actionButton("cs_clear", "Clear", class = "btn-sm btn-outline-secondary", title = "Remove the chosen files and start again"),
            uiOutput("cs_up_note", inline = TRUE)),
          if (length(CLOUD)) selectInput("cs_up_dest", "Keep the files in", c("This app's data folder" = "", setNames(CLOUD, names(CLOUD))), width = "100%"),
          div(class = "form-text mb-2", "Files of one layout: the same columns in each. Only .csv, .tsv and .txt files are kept; ",
              "identical files are kept once. They are copied into ", if (length(CLOUD)) "the folder chosen above (in a cloud folder: ",
              if (length(CLOUD)) tags$code("Sea Data Explorer/<name>"), if (length(CLOUD)) "), " else "the app's data/incoming/ folder, ",
              "where later files saved there are picked up.")),
        conditionalPanel("input.cs_type == 'cloud'",
          if (!length(CLOUD)) div(class = "alert alert-secondary py-2 small", "No OneDrive, Google Drive, Dropbox or Box folder, and no network ",
            "drive, was found on this computer. Install the provider's sync app and sign in (its folder then appears here), ",
            "connect the network drive in Finder or File Explorer, or use ", tags$em("File path on this computer"), ".")
          else tagList(
            selectInput("cs_cloud_root", NULL, CLOUD, width = "100%"),
            uiOutput("cs_cloud_where"),
            selectInput("cs_cloud_item", NULL, NULL, selectize = FALSE, size = 8, width = "100%"),
            div(class = "form-text mb-2", "Choose a file, or keep ", tags$em("every table file in this folder"), ". A folder name ",
                "opens it. Files are read where they are; files the sync app adds or updates later are picked up. Files kept ",
                "online only are downloaded by the sync app when read."))),
        conditionalPanel("input.cs_type == 'server'",
          div(class = "d-flex gap-2",
            div(style = "flex:3", textInput("cs_host", "Server", placeholder = "user@data.example.org")),
            div(style = "flex:1", numericInput("cs_port", "Port", 22, min = 1, max = 65535))),
          textInput("cs_rpath", "File or folder on the server", placeholder = "/data/surveys/ or /data/surveys/2025.csv", width = "100%"),
          textInput("cs_key", "SSH key file (optional)", placeholder = "~/.ssh/id_ed25519; blank: your usual keys", width = "100%"),
          div(class = "d-flex align-items-center gap-2 mb-1",
            actionButton("cs_srv_test", "Look on the server", class = "btn-sm btn-outline-primary"), uiOutput("cs_srv_note", inline = TRUE)),
          div(class = "form-text mb-2", "Files are fetched with SFTP and an SSH key; passwords are not used or stored. ",
              "Set up the key once (setup guide, Section 6.6). The server is checked for changed files like any other source.")),
        conditionalPanel("input.cs_type == 'path'", textInput("cs_path", NULL, placeholder = "/full/path/to/file.csv or /full/path/to/folder"),
          div(class = "form-text mb-2", "A file or folder on the computer running the app. It is read where it is, and changes to it are picked up.")),
        conditionalPanel("input.cs_type == 'datamatch'",
          uiOutput("dm_status"),
          div(class = "d-flex gap-2 mb-2",
            actionButton("dm_help", "How to set up Copernicus access", class = "btn-sm btn-outline-primary"),
            actionButton("dm_recheck", "Check again", class = "btn-sm btn-outline-secondary")),
          if (!is.null(DM_VARS)) tagList(
            selectizeInput("cs_dm_vars", "Variables (one layer each, monthly mean)", multiple = TRUE,
                           choices = setNames(DM_VARS$name, sprintf("%s (%s, %s)", DM_VARS$label, DM_VARS$name, DM_VARS$units)),
                           options = list(plugins = list("remove_button"), placeholder = "e.g. Sea surface temperature")),
            sliderInput("cs_dm_years", "Years", min = as.integer(format(min(MONTHS), "%Y")), max = as.integer(format(max(MONTHS), "%Y")),
                        value = as.integer(format(max(MONTHS), "%Y")) - c(1, 0), step = 1, sep = "", width = "100%"),
            div(class = "form-text mb-2", "Downloaded over the whole map area and placed on its squares. The download runs in the ",
                "background: the app stays usable, and the layers appear when it finishes (minutes for a few variables and ",
                "years, longer for more). Variables from different Copernicus products are best added as separate sources."))),
        conditionalPanel("input.cs_type == 'erddap'",
          if (is.null(ERD)) div(class = "alert alert-warning py-2 small", "Needs the datamatch R package: ",
                                tags$code('remotes::install_github("chross22/datamatch")'), ", then restart the app.")
          else tagList(
            selectInput("cs_erd_ds", "Product", setNames(names(ERD), vapply(ERD, function(d) sprintf("%s (%s, since %s)", d$label, d$resolution,
                        format(d$start, "%Y")), "")), width = "100%"),
            uiOutput("cs_erd_vars"),
            sliderInput("cs_erd_years", "Years", min = max(2002L, as.integer(format(min(MONTHS), "%Y"))), max = as.integer(format(max(MONTHS), "%Y")),
                        value = rep(as.integer(format(max(MONTHS), "%Y")) - 1L, 2), step = 1, sep = "", width = "100%"),
            selectInput("cs_erd_step", "Days averaged into each month", c("Every day" = 1, "Every 3rd day" = 3, "Every 5th day (faster)" = 5,
                        "Every 10th day (fastest)" = 10), selected = 5),
            div(class = "form-text mb-2", "Daily satellite fields from NOAA CoastWatch, averaged into monthly means on the map's squares. ",
                "No account is needed. MUR sea surface temperature takes about 2 seconds a day downloaded (a year of every day: about ",
                "12 minutes); VIIRS chlorophyll well under a second. The download runs in the background.")),
          div(class = "form-text mb-2", "Satellite SST is the temperature just below the surface skin and reads somewhat cooler than a model's top layer.")),
        conditionalPanel("input.cs_type == 'hycom'",
          if (is.null(HY)) div(class = "alert alert-warning py-2 small", "Needs the datamatch R package: ",
                               tags$code('remotes::install_github("chross22/datamatch")'), ", then restart the app.")
          else tagList(
            checkboxGroupInput("cs_hy_vars", "Variables (one layer each, monthly mean)", selected = c("SST", "BOTT"),
              setNames(names(HY), vapply(HY, function(v) sprintf("%s (%s)", v$label, sub("^degrees C$", "°C", v$units)), ""))),
            radioButtons("cs_hy_arch", "Model run", c("Reanalysis only, 1994–2015 (one consistent run)" = "GLBv53X",
                         "Reanalysis, then the operational runs to September 2024" = "continuous"), selected = "continuous"),
            sliderInput("cs_hy_years", "Years", min = max(1994L, as.integer(format(min(MONTHS), "%Y"))), max = 2024L,
                        value = c(2015L, 2015L), step = 1, sep = "", width = "100%"),
            selectInput("cs_hy_step", "Days averaged into each month", c("Every day" = 1, "Every 3rd day" = 3, "Every 5th day (faster)" = 5,
                        "Every 10th day (fastest)" = 10), selected = 5),
            div(class = "form-text mb-2", "The HYCOM + NCODA ocean model (GOFS 3.1), read over OPeNDAP from tds.hycom.org with the ",
                "datamatch package; no account. It is a different model from Copernicus GLORYS12, so its layers are a second, ",
                "independent estimate, and it gives bottom salinity as a field. Each day is one 12:00 UTC snapshot, not a daily mean; ",
                "the month is the mean of the days read. A day takes about 5 seconds, so a year at every 5th day takes about 6 minutes. ",
                "After 2015 the values come from the operational runs, and the change of run can show as a step in the series. ",
                "The download runs in the background."),
            div(class = "form-text mb-2", dm_link("sources", "datamatch: choosing a data source")))),
        conditionalPanel("input.cs_type == 'obis'",
          selectizeInput("cs_obis_taxa", "Species or groups (scientific names)", NULL, multiple = TRUE, width = "100%",
                         options = list(create = TRUE, plugins = list("remove_button"), persist = FALSE,
                                        placeholder = "Type a name and press Enter, e.g. Eubalaena glacialis or Calanus")),
          sliderInput("cs_obis_years", "Years", min = as.integer(format(min(MONTHS), "%Y")), max = as.integer(format(max(MONTHS), "%Y")),
                      value = range(as.integer(format(MONTHS, "%Y"))), step = 1, sep = "", width = "100%"),
          div(class = "d-flex align-items-center gap-2 mb-1",
            actionButton("cs_obis_test", "Check OBIS", class = "btn-sm btn-outline-primary"), uiOutput("cs_obis_note", inline = TRUE)),
          div(class = "form-text mb-2", "Occurrence records from the Ocean Biodiversity Information System (obis.org), over the ",
              "whole map area. A genus or family includes every species under it; common names are not recognized. Each name ",
              "becomes a layer of how many records fall in each square and month. The download runs in the background and is ",
              "repeated every 30 days to pick up newly published datasets."),
          div(class = "form-text mb-2", "OBIS holds presence records from many surveys and collections: more records in a square ",
              "can mean more sampling there, not more animals. Compare places and years with that in mind.")),
        conditionalPanel("input.cs_type == 'url'", textInput("cs_url", NULL, placeholder = "https://…/data.csv, or a OneDrive, Dropbox or Google Drive share link", width = "100%"),
                         div(class = "form-text mb-2", "A share link must be open to anyone with the link. For a file shared only within ",
                             "your organization, use its synced folder instead (", tags$em("Cloud or network folder"), ")."),
                         numericInput("cs_minutes", "Fetch again every (minutes), if the server gives no change marker", 60, min = 5)),
        tags$label(class = "form-label fw-semibold", "2. Describe it"),
        textInput("cs_name", NULL, placeholder = "Name, e.g. Acoustic detections 2025"),
        textInput("cs_provider", NULL, placeholder = "Provider, e.g. Gulf of Maine Research Institute"),
        radioButtons("cs_access", NULL, c("Private: keep on this machine" = "private", "Public" = "public"), selected = "private", inline = TRUE),
        uiOutput("cs_priv_note"),
        tags$label(class = "form-label fw-semibold", "3. Columns and layers"),
        uiOutput("cs_cols"),
        actionButton("cs_save", "Connect this source", class = "btn-primary mt-2"),
        uiOutput("cs_msg")),
      div(p(class = "small", "Any table with one row per record works: a latitude column, a longitude column (decimal degrees, ",
            "west negative) and a date column. Each numeric column you pick becomes a layer showing its mean; ",
            tags$em("count records"), " adds a layer of how many records fall in each square and month, for detections or sightings."),
          p(class = "small text-muted", "Rates such as detections per hour, filters on rows, and log color scales are set in the ",
            "connector file below, which the form writes to ", tags$code("connectors/"), " and can be edited."),
          div(class = "cs-preview", tableOutput("cs_preview")),
          tags$label(class = "form-label small fw-semibold", "Connector file"),
          div(class = "cs-yaml", verbatimTextOutput("cs_yaml"))))),
  bslib::card(class = "regions-card", bslib::card_header("Regions and places"),
    p(class = "small text-muted", "Polygons from a file (lobster management zones, closures, lease areas, survey strata): each becomes a named place made of ",
      "the map squares whose centers fall inside it. Places can then be put in an area (Explore, ", tags$b("Areas"), ") and compared in Analyze data. ",
      "Shapefiles (.shp with .shx, .dbf and .prj, or all of them in one .zip), GeoJSON, KML, KMZ, GeoPackage, or a CSV of coordinates."),
    div(class = "mb-2", actionButton("pl_add_data", "＋ Upload regions (shapefile, GeoJSON, KML or CSV)", class = "btn-primary")),
    uiOutput("place_sets_tbl")),
  bslib::card(bslib::card_header("Where each layer comes from"),
    p(class = "small text-muted", "Every source behind the map's layers: those built into this app and those you added below. The colored badge for each source appears next to the layer picker, on the map, and under each chart."),
    uiOutput("sources_tbl")),
  bslib::card(bslib::card_header("Layers"), DT::DTOutput("layers_tbl", height = "auto", fill = FALSE)),   # grows with the layer list
  bslib::card(bslib::card_header(class = "d-flex justify-content-between align-items-center", "Sources you added",
                                  actionButton("conn_check", "Check for new data now", class = "btn-sm btn-outline-primary")),
    p(class = "small text-muted", "Sources added with the form above or a connector file: their status, and Remove. The app checks each one every 30 seconds and rebuilds it ",
      "when its data change: a file is saved again, a new file lands in a watched folder, or a web address serves a new version. ",
      "Connectors are YAML files in ", tags$code("connectors/"), "; add one with the form above or by writing the file (README, Section 7)."),
    uiOutput("conn_tbl")),
  if (HAS_DMR || HAS_ECO) bslib::layout_columns(col_widths = c(6, 6),
    if (HAS_DMR) bslib::card(bslib::card_header("Maine DMR species"), DT::DTOutput("species_tbl")),
    if (HAS_ECO) bslib::card(bslib::card_header("EcoMon zooplankton taxa (tows on the map, 2003–2023)"), DT::DTOutput("taxa_tbl"))))

help_tab <- div(class = "container-lg py-3", style = "max-width: 900px",
  div(class = "d-flex align-items-center gap-3 mb-3 p-3 bg-white rounded-3 shadow-sm",
      tags$img(src = "whale-icon.svg", style = "height: 44px", alt = ""),
      div(class = "flex-grow-1", tags$b("New to the explorer?"), br(),
          span(class = "text-muted small", "A two-minute guided tour points at each part of the screen and can do each step for you.")),
      tags$button(type = "button", class = "btn btn-primary tour-start", "▶ Take the tour")),
  bslib::card(bslib::card_header("What is Sea Data Explorer?"),
    p("Sea Data Explorer puts any ocean data for any region on one map, on one grid of squares, so different kinds of",
      "data can be looked at and compared side by side: model and satellite fields, survey sightings, net tows, or your own",
      "files. The region is set in one configuration file, and sources are connected in the Data tab, where each one",
      "updates on its own when its data change. Pick a layer, a span of years and months, and the map shows its average.",
      "Mark areas on the map, then compare them over time, through the seasons, and against other layers."),
    if (HAS_ENV || HAS_DMR || HAS_ECO)
      p(class = "small text-muted mb-0", sprintf("This copy is set up for the %s:", REGION_NAME),
        "environmental fields from Copernicus (temperature, salinity, chlorophyll, currents, wind, depth), Maine DMR",
        "marine mammal surveys and NOAA EcoMon zooplankton tows, plus any source connected in the Data tab.")
    else
      p(class = "small text-muted mb-0", sprintf("This copy is set up for the %s region and has no sources yet.", REGION_NAME),
        "The setup guide in", tags$code("docs/01-setup-and-data-sources.md"), "explains how to set the region and connect each kind of data.")),
  bslib::card(bslib::card_header("Steps"),
    p("The app has two working tabs. ", tags$b("Explore"), ", with the sidebar on the left, is for looking at one layer; ",
      tags$b("Analyze data"), " is for analysis over time, across space, or both, with its own settings bar kept in step with the sidebar."),
    tags$ol(
      if (!(HAS_ENV || HAS_DMR || HAS_ECO)) tags$li(tags$b("Connect data"), " (Data tab → Add a data source). Until a source is connected, the map has no layers."),
      tags$li(tags$b("Pick a layer"), " (sidebar → Map layer). The colored label under it names its source."),
      tags$li(tags$b("Choose when"), " (sidebar → Time window). The box at the top states the window in words. Each bar ",
              "is a year, taller where more months have data: click a bar for one year, or shift-click a second bar for a ",
              "span. The shortcuts (Latest year, Last 5 years, ...) and the slider set years too. The month buttons pick ",
              "months; the season shortcuts fill them in."),
      tags$li(tags$b("Explore:"), " hover a square for its value; click a square to see its whole history below the map, ",
              "with the months in the window highlighted."),
      tags$li(tags$b("Analyze data"), " has a settings bar and three tabs. The bar sets the ", tags$em("Variables"), " (up to four layers), the ",
              tags$em("Places"), " (the whole map, marked areas and named places), and the ", tags$em("Years"), " and ", tags$em("Months"),
              ", which are Explore's time window: changing them on either tab changes both. The first variable is Explore's map layer. ",
              "For a survey or plankton layer, the species or taxa are those set in Explore's sidebar, as the line under the bar says. ",
              "With several variables, ", tags$em("Charts show"), " picks the one drawn; the colour menu beside it sets the colours of every chart, and ",
              tags$em("Aa Chart style"), " their font size, line width, point size, gridlines and legend. ", tags$em("Plot as"),
              " redraws a chart another way: lines, lines and points, points, bars, area or steps over time; box plots, bars of the mean, or medians with the middle 50% in Places compared."),
      tags$li(tags$b("Time series:"), " each place month by month or season by season across every year, to follow a site through time; ",
              tags$em("As anomaly"), " subtracts each month's average to show warm and cold years. ", tags$em("The average year"),
              " below shows each calendar month over the years in the window, with the spread between years (± 1 SD)."),
      tags$li(tags$b("Areas"), " (Explore sidebar). Areas are marked on the Explore map. Pick an area (A, B, C, D) ",
              "and drag a box: the squares it covers join that area; a click adds or removes one square. ", tags$em("Erase"), " removes squares, ",
              tags$em("Move map"), " pans (and a click then shows a square's history), ", tags$em("Reset"), " clears every area (with Undo). ", tags$em("📍 Named places"),
              " marks known places in one click, and ", tags$em("＋ Add places from a file"), " there adds your own (shapefile, GeoJSON, KML or CSV). ",
              tags$em("🔥 Find hotspots"), " marks the squares with the highest values of a layer as areas."),
      tags$li(tags$b("Map views"), " (the menu above the Explore map). For each square: ",
              "the average; the difference from normal (all years); the change from period 2; the trend per decade (least-squares slope of the yearly values, 3 or more years); ",
              "the year-to-year variability (SD of the yearly values); the seasonal range (highest minus lowest monthly average); or the coverage (months with data)."),
      tags$li(tags$b("Spatial"), " (Analyze data): places compared within the time window. ", tags$em("Places compared"), " shows each place's range of values for each variable (box: middle 50%; whiskers: ",
              "middle 80%, 90%, 50% or the full range), ", tags$em("Relationship"), " plots one layer against another, and ",
              tags$em("Area statistics"), " lists every layer for each area."),
      tags$li(tags$b("Space and time:"), " places compared across periods (the time window, a second span of years, or all years), ",
              "broken down by season or month. The chart shows values, dots, differences from the reference (the first place picked), ",
              "the spread across squares, the months through the year, or year by year. ", tags$em("＋ Add result with statistics to report"),
              " adds, for each variable, every place's mean with its 95% confidence interval (across years), its 10–90% quantiles, ",
              "the difference from the reference and whether it holds year to year, with the periods, season months and each place's bounds stated."),
      tags$li(tags$b("Report:"), " ", tags$em("＋ Add chart to report"), " under any chart and ", tags$em("＋ Add result to report"),
              " in Space and time collect items in the Report tab, each with a caption written from the chart's settings. ",
              "Add notes, reorder, then download the report as HTML or a Word document, or print it to PDF. The report holds pictures and ",
              "results in words, not data tables; items that use Maine DMR data are marked private. Each chart also carries the R code that redraws it ",
              "(ggplot2 and plotly, values included). ", tags$em("</> Plotting code"), " beside any chart's add button shows it without adding the chart, to copy or download. In the report it is shown under the chart, included in the HTML and Word files unless unticked, and downloaded as one script with ",
              tags$em("Plotting code (R)"), "."),
      if (HAS_PINS) tags$li(tags$b("Sightings:"), " tick ", tags$em("Show Maine DMR sightings as dots"), " and click dots to pin them; ",
              tags$em("Compare sightings"), ", under the Explore map, shows the temperature and other conditions at each ",
              "pinned sighting, and pinned sightings can be picked as places in Space and time."))),
  if (HAS_ENV) bslib::card(bslib::card_header("Going further with datamatch"),
    p("The ocean layers (Copernicus GLORYS12, GlobColour, WIND, and ETOPO depth) were fetched with the datamatch R package. ",
      "Its guides cover the same data outside this app:"),
    tags$ul(
      tags$li(dm_link("start", "Getting started"), ": fetch a variable and match it to points (sightings, stations, tags) ",
              "in space and time, at the data's own resolution."),
      tags$li(dm_link("sources", "Choosing a data source"), ": the seven sources side by side, what each is good for, and how to cite them."),
      tags$li(dm_link("working", "Working with what comes back"), ": resampling between resolutions, filling satellite gaps, and plotting."),
      tags$li(dm_link("covariates", "Static and basin-scale covariates"), ": seafloor terrain from ETOPO and climate indices."))),
  if (HAS_DMR) bslib::card(bslib::card_header("Reading the marine mammal layers"),
    tags$ul(
      tags$li("Animals per 100 km is the number of animals seen while on watch, divided by the km of track on watch, ",
              "pooled over everything in the square, area or bin. Squares with less effort than the minimum are left blank."),
      tags$li("Rates are not corrected for detection. Aircraft and vessels see different shares of the animals, and ",
              "sea state matters; compare like with like (Platform) when the question is about where animals are."),
      tags$li("Two years of surveys give few repeat visits to most squares: a high rate from one survey day is weak evidence. ",
              "The effort layer shows where the rates rest on many km."),
      tags$li("The Relationship tab in binned form gives the effort-weighted rate in each bin of an environmental ",
              "variable: a simple view of which conditions the animals were seen in, relative to where the survey looked."))),
  if (HAS_ECO) bslib::card(bslib::card_header("Reading the zooplankton layers"),
    tags$ul(
      tags$li("Choose taxa under Zooplankton options: one species such as ", tags$em("Calanus finmarchicus"), ", a group, ",
              "or several. Animals per 100 m³ is the density of those taxa added together, averaged over the tows."),
      tags$li("EcoMon samples the whole shelf a few times a year, so most squares are towed only a handful of times over 2003–2023. ",
              "Use larger squares, longer time windows, or areas to pool tows; the tows layer shows where the averages rest on many tows."),
      tags$li("A tow mixes the whole water column. The 333 µm net misses most small copepods (Oithona, young stages), so ",
              "their densities are low and should be compared only with themselves."),
      tags$li("EcoMon is public through 2023, so the tows end in November 2023 on this map. The Maine DMR surveys begin in ",
              "March 2024: the two do not overlap. Compare zooplankton with the environment layers, or compare averaged seasons."))),
  bslib::card(bslib::card_header("How a value is computed"),
    p("Each layer is a numerator and a denominator for every square and month. Any summary, whether a square over a",
      "window, an area in one month, or a bin of another variable, is the sum of the numerators over the sum of the",
      "denominators. For an environmental field that is the mean of the monthly values; for a survey rate it is total",
      "animals over total effort. Anomaly = window value − the value over all years for the same months.")))

# Local scripts and styles are linked with their modification time, so a browser never runs a stale cached copy.
asset <- function(f) sprintf("%s?v=%d", f, as.integer(file.mtime(file.path("www", f))))

ui <- bslib::page_navbar(
  selected = "Explore",
  # The title with the whale diving below a wave line under it (whale.svg: C. H. Ross's right whale drawing). The sky
  # (navbar gradient) and the sea below the wave (.sea-wide) have separate gradients.
  title = span(class = "brand", span(class = "brand-text", "Sea Data Explorer"),
    span(class = "brand-water", span(class = "sea-wide"),   # the sea: a wave line and water across the whole header
      # A second whale, rising toward the surface (no bubbles: a whale breathes from its blowhole, not its mouth). It swims to sit under the selected tab
      # (explorer.js) and stays under the tour button when the tabs fold into the menu.
      HTML('<svg class="whale-rise" viewBox="0 0 80 44" aria-hidden="true">
      <g transform="translate(36 28) rotate(-24) translate(-26 -9.6)"><image href="whale.svg" width="52" height="19.1"/></g></svg>'),
      HTML('<svg class="brand-sea" viewBox="0 0 210 36" aria-hidden="true">
      <g transform="translate(40 32) rotate(19) translate(-31 -11.4)"><image href="whale.svg" width="62" height="22.8"/></g>
      <circle cx="61" cy="24" r="1.4" fill="none" stroke="#e3eef9" stroke-opacity="0.75" stroke-width="0.7"/>
      <circle cx="58" cy="20.5" r="1" fill="none" stroke="#e3eef9" stroke-opacity="0.65" stroke-width="0.6"/></svg>'))), id = "nav",
  window_title = "Sea Data Explorer",
  theme = bslib::bs_theme(version = 5, bg = "#ffffff", fg = "#1d1b2e", primary = VIR[3], secondary = "#6b6880",
                          success = VIR[5], info = VIR[4], warning = "#C9A800", danger = "#B3261E",
                          base_font = bslib::font_collection("Inter", "-apple-system", "BlinkMacSystemFont", "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
                          "body-bg" = "#f4f4f8", "border-radius" = "0.6rem", "card-border-color" = "transparent",
                          "navbar-bg" = "#4a3d7a", "link-color" = VIR[3], "font-size-base" = "0.92rem"),
  fillable = FALSE, sidebar = sidebar,
  header = tagList(tags$head(tags$link(rel = "icon", type = "image/svg+xml", href = "whale-icon.svg"),
                                tags$link(rel = "stylesheet", href = asset("tour.css")), tags$link(rel = "stylesheet", href = asset("explorer.css")),
                                tags$script(HTML(sprintf("window.SEA_DATA = %s;", jsonlite::toJSON(list(region = REGION_NAME, builtin = HAS_ENV && HAS_DMR && HAS_ECO), auto_unbox = TRUE)))),
                                tags$script(src = asset("explorer.js"), defer = NA), tags$script(src = asset("tour.js"), defer = NA)), tags$style(HTML(
    "/* navbar: the sky, soft purple fading to light blue; the sea below the wave (.sea-wide) is a deeper teal to navy */
     .navbar {background: linear-gradient(90deg, #5f559c 0%, #6c73b5 32%, #84a3d4 64%, #bcd9f1 100%) !important;   /* a lighter dusk */
              box-shadow: 0 2px 8px rgba(29,27,46,0.25); border: none;}
     .navbar .nav-link {color: rgba(255,255,255,0.8) !important; font-weight: 500;}
     /* one mark for the selected tab: a white bar. Hover only brightens the text and shows a faint bar, so a tab under
        the pointer never looks selected. bslib's own nav-underline border (teal) is turned off: it doubled the bar. */
     .navbar .nav-underline .nav-link, .navbar .nav-underline .nav-link:hover {border-bottom-color: transparent !important;}
     .navbar .nav-link.active {color: #fff !important; box-shadow: inset 0 -3px 0 #ffffff;}
     .navbar .nav-link:not(.active):hover {color: #fff !important; box-shadow: inset 0 -2px 0 rgba(207,228,246,0.35);}
     .brand {display: inline-flex; flex-direction: column; align-items: flex-start; color: #fff; font-weight: 700; letter-spacing: 0.01em; line-height: 1.1;}
     .navbar {overflow: hidden;}
     .brand-water {display: block;}
     .brand-text {font-size: 1.6rem;}   /* header 1.28 times the navbar's default: title, whale and waves scaled together */
     .navbar {padding-top: 0.75rem; padding-bottom: 2.4rem;}
     .navbar .nav-link {font-size: 1.08rem;}
     .brand-sea {width: 270px; height: 46px; margin: 0 0 -8px; overflow: visible; display: block; position: relative; z-index: 1;}
     .sea-wide {position: absolute; left: 0; right: 0; height: 200px; pointer-events: none; z-index: 0;
       /* one image for the wave line and the water under it: no seam between them */
       background: url(\"data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 240 65.5' preserveAspectRatio='none'%3E%3Cdefs%3E%3ClinearGradient id='w' x1='0' y1='0' x2='0' y2='1'%3E%3Cstop offset='0' stop-color='%232f7fa8' stop-opacity='0.9'/%3E%3Cstop offset='0.5' stop-color='%23215f8c' stop-opacity='0.95'/%3E%3Cstop offset='1' stop-color='%23143d66'/%3E%3C/linearGradient%3E%3C/defs%3E%3Cpath d='M0 6 C4.4 6 5.9 3.8 9.9 3.8 C13.6 3.8 16.3 6.5 22.0 6 C28.8 6 31.2 2.6 37.3 2.6 C43.1 2.6 47.2 6.8 56.0 6 C59.6 6 60.9 4.5 64.1 4.5 C67.2 4.5 69.3 6.4 74.0 6 C82.2 6 85.1 3.1 92.5 3.1 C99.4 3.1 104.3 6.7 115.0 6 C120.2 6 122.0 4.0 126.7 4.0 C131.1 4.0 134.2 6.5 141.0 6 C147.2 6 149.4 2.9 154.9 2.9 C160.2 2.9 163.9 6.8 172.0 6 C176.0 6 177.4 4.7 181.0 4.7 C184.4 4.7 186.8 6.3 192.0 6 C201.6 6 205.0 3.4 213.6 3.4 C221.8 3.4 227.5 6.7 240.0 6 V65.5 H0Z' fill='url(%23w)'/%3E%3Cpath d='M0 6 C4.4 6 5.9 3.8 9.9 3.8 C13.6 3.8 16.3 6.5 22.0 6 C28.8 6 31.2 2.6 37.3 2.6 C43.1 2.6 47.2 6.8 56.0 6 C59.6 6 60.9 4.5 64.1 4.5 C67.2 4.5 69.3 6.4 74.0 6 C82.2 6 85.1 3.1 92.5 3.1 C99.4 3.1 104.3 6.7 115.0 6 C120.2 6 122.0 4.0 126.7 4.0 C131.1 4.0 134.2 6.5 141.0 6 C147.2 6 149.4 2.9 154.9 2.9 C160.2 2.9 163.9 6.8 172.0 6 C176.0 6 177.4 4.7 181.0 4.7 C184.4 4.7 186.8 6.3 192.0 6 C201.6 6 205.0 3.4 213.6 3.4 C221.8 3.4 227.5 6.7 240.0 6' fill='none' stroke='%23d7e6f5' stroke-width='1.2' stroke-opacity='0.8' vector-effect='non-scaling-stroke'/%3E%3C/svg%3E\") repeat-x 0 0 / 308px 84px,
         linear-gradient(#143d66, #143d66) 0 83px / 100% 100% no-repeat;   /* deep water continues to the header's bottom edge */
       -webkit-mask-image: linear-gradient(90deg, #000 0%, #000 55%, rgba(0,0,0,0.8) 100%);
               mask-image: linear-gradient(90deg, #000 0%, #000 55%, rgba(0,0,0,0.8) 100%);}
     .brand-text, .navbar-nav, .navbar .tour-start, .navbar-toggler {position: relative; z-index: 1;}
     /* Add a data source: inputs fill their column and rows wrap, so nothing spills into the preview beside it */
     .add-source .shiny-input-container:not(.shiny-input-container-inline) {width: 100% !important; max-width: 100%;}
     .add-source .d-flex.gap-2 {flex-wrap: wrap;}
     .add-source .d-flex.gap-2 > div {flex: 1 1 10rem !important; min-width: 0;}
     .add-source .survey-box {background: #fafaff;}
     .add-source .cs-preview {overflow-x: auto; max-width: 100%;}
     .add-source .cs-yaml pre {max-height: 460px; overflow: auto; white-space: pre; font-size: 0.78rem;}
     .src-tbl td {overflow-wrap: break-word;}
     .cell-more summary {cursor: pointer; white-space: nowrap; color: var(--bs-primary);}
     .cell-more summary::marker {color: #9a98ad;}
     .cell-more[open] .cell-more-body {font-size: 0.85em; margin-top: 0.2rem; max-width: 22rem;}
     .whale-rise {position: absolute; right: 40px; top: 65px; z-index: 0; width: 100px; height: 55px;}   /* just below the selected tab's underline (62 px at 1280 px) */
     /* explorer.js moves it under the selected tab along a sine wave, facing the way it swims */
     .whale-rise {transform-origin: 50% 50%; will-change: left, transform;}
     @media (max-width: 991.98px) {.whale-rise {right: 70px;}}
     @media (max-width: 600px) {.whale-rise {display: none;}}   /* too narrow for two whales */
     @media (min-width: 992px) {.navbar > .container-fluid {align-items: flex-start;} .navbar-nav {margin-top: -0.1rem;}}
     .brand-mark {width: 26px; height: 18px; border-radius: 4px;
                  background: linear-gradient(90deg, #440154 0 12.5%, #46337E 0 25%, #365C8D 0 37.5%, #277F8E 0 50%, #1FA187 0 62.5%, #4AC16D 0 75%, #9FDA3A 0 87.5%, #FDE725 0);
                  box-shadow: 0 0 0 2px rgba(255,255,255,0.85);}
     /* cards and value boxes */
     .card, .bslib-value-box {border: none !important; box-shadow: 0 1px 2px rgba(29,27,46,0.06), 0 4px 14px rgba(29,27,46,0.07);}
     .card-header {background: #fff; border-bottom: 1px solid #ececf2; font-weight: 600;}
     .bslib-value-box {border-radius: 0.8rem !important;}
     .bslib-value-box .value-box-value {font-size: 1.35rem; font-weight: 700;} .bslib-value-box .value-box-title {font-size: 0.8rem; text-transform: uppercase; letter-spacing: 0.04em; opacity: 0.85;}
     .vb-cmp {border-left: 6px solid transparent !important; border-image: linear-gradient(180deg, #440154, #277F8E, #4AC16D, #FDE725) 1 !important;}
     /* sidebar */
     .bslib-sidebar-layout > .sidebar {background: #fbfbfd; border-right: 1px solid #ececf2;}
     .accordion {--bs-accordion-border-color: #ececf2;}
     .accordion-button {padding: 0.6rem 0.9rem; font-weight: 600; font-size: 0.85rem; text-transform: uppercase; letter-spacing: 0.04em; color: #46337E;}
     .accordion-button:not(.collapsed) {background: linear-gradient(90deg, rgba(70,51,126,0.10), rgba(31,161,135,0.06)); color: #440154; box-shadow: inset 3px 0 0 #277F8E;}
     .form-check-input:checked {background-color: #365C8D; border-color: #365C8D;}
     .irs--shiny .irs-bar {background: #277F8E; border-color: #277F8E;} .irs--shiny .irs-from, .irs--shiny .irs-to, .irs--shiny .irs-single {background: #365C8D;}
     .nav-tabs .nav-link.active, .nav-underline .nav-link.active {color: #440154; font-weight: 600; border-bottom-color: #1FA187;}
     .nav-tabs .nav-link {color: #46337E;}
     .btn-primary {background: #365C8D; border-color: #365C8D;} .btn-primary:hover {background: #46337E; border-color: #46337E;}
     .leaflet-control.legend, .info.legend {border-radius: 8px; box-shadow: 0 2px 8px rgba(29,27,46,0.15);}
     .optgroup-header {color: #46337E !important; font-weight: 700 !important; font-size: 0.75rem; text-transform: uppercase; letter-spacing: 0.04em;}
     .leaflet-container {background: #eef0f5; border-radius: 0 0 0.6rem 0.6rem;}
     .cmp-grid {display: grid; grid-template-columns: 1fr 190px 1fr; gap: 0.8rem; align-items: center;}
     .cmp-grid-many {display: grid; grid-template-columns: 180px 1fr 260px; gap: 0.8rem;}
     .cmp-term {border: 1px solid #e4e3ee; border-radius: 10px; padding: 0.5rem 0.8rem 0; background: #fbfbfd;} .cmp-head {font-weight: 600; margin-bottom: 0.2rem;}
     .cmp-op .form-group {margin-bottom: 0.4rem;} .cmp-op select, .cmp-op .selectize-input {font-weight: 600; text-align: center;}
     .cmp-result {font-size: 1.6rem; font-weight: 700; color: #440154;}
     .src-badge {display: inline-block; padding: 1px 8px; border-radius: 999px; font-size: 0.72rem; font-weight: 600; white-space: nowrap;}
     .src-line {font-size: 0.8rem; margin-top: 0.4rem;} .layer-src {font-size: 0.8rem; margin: -0.4rem 0 0.8rem; line-height: 1.35;}
     .src-tbl td {vertical-align: top; font-size: 0.85rem; padding: 0.35rem 0.5rem;} .src-tbl th {font-size: 0.8rem;}
     .card-header .shiny-text-output {font-weight: 500;}
     .accordion-button {padding: 0.6rem 0.9rem;}"))),
  # Tabs: the map first, then the data behind it, the comparison, the report, and the help. The app opens on Explore.
  bslib::nav_panel("Explore", explore),
  bslib::nav_panel("Data", data_tab),
  bslib::nav_panel("Analyze data", compare),
  bslib::nav_panel(span(.noWS = "inside", "Report", span(id = "rep_n", class = "shiny-text-output rep-count", .noWS = "outside")),
                   report_tab, value = "Report"),   # the count is its own badge: empty and space-free with no items
  bslib::nav_panel("How to use", help_tab),
  bslib::nav_spacer(),
  bslib::nav_item(tags$button(id = "tour_start", type = "button", class = "btn btn-sm tour-start", "▶ Take the tour"))
)

# ---- Server -------------------------------------------------------------------------------------------------------
server <- function(input, output, session) {
  # ---- Connected sources ------------------------------------------------------------------------------------------
  # Every 30 s the app rebuilds connectors whose data changed (a file saved, a file added to a watched folder, a new
  # version at a web address) and reloads any built source that changed on disk, including ones refreshed by
  # scripts/refresh_sources.R. New data appear on the map without restarting the app.
  load_conns <- function() {
    f <- sort(list.files(CONN_OUT, pattern = "\\.rds$", full.names = TRUE))
    out <- lapply(f, function(x) tryCatch(readRDS(x), error = function(e) NULL)); out <- Filter(Negate(is.null), out)
    for (i in seq_along(out)) { b <- out[[i]]; sp <- b$spec
      assign(paste0("c:", b$id), list(short = sp$short %||% sp$name, col = CONN_COLS[(i - 1) %% length(CONN_COLS) + 1],
        provider = sp$provider %||% "", what = sp$what %||% sp$name,
        product = if (identical(sp$source$type, "obis")) paste("OBIS:", paste(unlist(sp$source$taxa), collapse = ", "))
                  else if (identical(sp$source$type, "datamatch")) paste("datamatch:", paste(unlist(sp$source$vars), collapse = ", "))
                  else basename(sp$source$path %||% sp$source$url %||% ""),
        res = if (identical(sp$source$type, "datamatch")) sprintf("Downloaded fields averaged%s to %s squares, monthly",
                    if (identical(sp$source$service, "erddap") || identical(sp$source$service, "hycom")) (if ((sp$source$step_days %||% 1) == 1) " (every day)" else sprintf(" (every %s day)", c("3" = "3rd", "5" = "5th", "10" = "10th")[as.character(sp$source$step_days)] %|NA|% paste0(sp$source$step_days, "th"))) else " or interpolated", CELL_TEXT)
              else if (identical(sp$source$type, "obis")) sprintf("Each OBIS occurrence record placed in its %s square, by the middle of its event date", CELL_TEXT)
              else sprintf("Each record placed in its %s square", CELL_TEXT),
        dates = if (isTRUE(sp$static)) "Does not change with time" else if (length(b$dates)) paste(format(b$dates, "%b %Y"), collapse = " – ") else "no data yet",
        use = sp$use %||% if (identical(sp$access, "private")) "Private" else "Public", private = identical(sp$access, "private"),
        file = if (identical(sp$source$type, "server")) paste0(sp$source$host, ":", sp$source$path)
               else if (identical(sp$source$type, "obis")) sprintf("api.obis.org: %s, %s", paste(unlist(sp$source$taxa), collapse = ", "), paste(unique(range(unlist(sp$source$years))), collapse = "–"))
               else sp$source$path %||% sp$source$url %||%
               sprintf("%s: %s, %s", if (identical(sp$source$service, "erddap")) paste("ERDDAP", sp$source$dataset) else if (identical(sp$source$service, "hycom")) paste("HYCOM", sp$source$archive %||% "continuous") else "Copernicus Marine", paste(unlist(sp$source$vars), collapse = ", "), paste(unique(range(unlist(sp$source$years))), collapse = "–"))),
        envir = CONN_REG) }
    setNames(out, vapply(out, `[[`, "", "id"))
  }
  conns <- reactiveVal(load_conns())
  conn_sig <- function() { f <- list.files(CONN_OUT, pattern = "\\.rds$", full.names = TRUE); i <- file.info(f)   # sizes and sub-second times:
    paste(f, i$size, sprintf("%.3f", as.numeric(i$mtime)), collapse = "|") }                                     # a quick build can end in the same second
  last_sig <- conn_sig()
  conn_refresh <- function(force = FALSE) {
    r <- tryCatch(refresh_sources(CONN_DIR, G, MONTHS, CONN_OUT, force = force, background = TRUE, root = ROOT), error = function(e) NULL)
    sig <- conn_sig()
    if (!identical(sig, last_sig)) { last_sig <<- sig; conns(load_conns())
      ch <- if (!is.null(r) && "action" %in% names(r)) r[action != "unchanged"] else NULL   # no sources: an empty table
      if (length(ch) && nrow(ch)) showNotification(paste("Data sources changed:", paste(sprintf("%s (%s)", vapply(ch$id, function(i) conns()[[i]]$spec$name %||% i, ""),
                                                   c(built = "updated", fetching = "downloading", error = "error")[ch$action] %|NA|% ch$action), collapse = ", ")),
                                                   type = if (any(ch$action == "error")) "warning" else "message", duration = 6) }
    r
  }
  observe({ invalidateLater(30000); isolate(conn_refresh()) })
  conn_layers <- reactive({
    out <- list()
    for (b in conns()) for (lid in names(b$layers)) {
      m <- b$layers[[lid]]$meta; sp <- b$spec; id <- sprintf("src:%s:%s", b$id, lid)
      st <- switch(m$stat, count = "sum", sum = "sum", m$stat)
      un <- m$units %||% ""; if (!nzchar(un)) un <- if (m$stat == "count") "records" else paste(unlist(m$value), collapse = " + ")
      out[[id]] <- list(id = id, label = m$label %||% lid, units = un,
                        group = sprintf("%s — %s", sp$name, sp$provider %||% "connected source"), src = paste0("c:", b$id),
                        source = sp$what %||% sp$name, stat = st, scale = m$scale %||% 1, palette = m$palette %||% "viridis",
                        log = isTRUE(m$log), floor = if (isTRUE(m$log)) 1e-3 else NULL, static = isTRUE(sp$static))
    }
    out
  })
  all_layers <- reactive({
    E <- ECO_LAYERS; E[["eco:abund"]]$label <- paste("Zooplankton:", taxon_label(input$taxa))
    c(if (HAS_ENV) ENV_LAYERS, if (HAS_DMR) DMR_LAYERS, if (HAS_ECO) E, conn_layers())
  })
  # With nothing connected yet (a fresh copy of the app), the Explore and Compare tabs say where to start.
  no_data_note <- function() if (!length(all_layers()))
    div(class = "alert alert-info d-flex flex-wrap align-items-center gap-3 mb-3",
        div(class = "flex-grow-1", tags$b("No data connected yet."), br(),
            "Connect a file, a folder, a web address, a cloud folder or a server: Data tab → Add a data source. ",
            "The setup guide (", tags$code("docs/01-setup-and-data-sources.md"), ") explains how to prepare environmental fields, ",
            "plankton samples and whale surveys so they appear here as map layers."),
        actionButton("go_data", "Open the Data tab", class = "btn-primary btn-sm"))
  output$no_data <- renderUI(no_data_note())
  output$sb_empty <- renderUI(if (!length(all_layers())) div(class = "small text-muted mb-2", "Connect a data source (Data tab → Add a data source) to use these controls."))
  output$no_data_cmp <- renderUI(no_data_note())
  observeEvent(input$go_data, bslib::nav_select("nav", "Data"))
  want_layer <- reactiveVal(NULL)   # a layer to show once it is in the list (the first layer of a source just connected)
  layer_choices <- reactive({
    L <- all_layers(); if (!length(L)) return(list())
    g <- vapply(L, `[[`, "", "group")
    lapply(split(names(L), factor(g, unique(g))), function(ids) setNames(ids, vapply(L[ids], `[[`, "", "label")))
  })
  observe({
    ch <- layer_choices()
    ids <- unlist(ch, use.names = FALSE)
    # Keep the current choice if it still exists, else the preferred default, else the n-th layer in the list.
    keep <- function(v, default, n = 1) if (!is.null(v) && nzchar(v) && v %in% ids) v else if (default %in% ids) default else ids[min(n, length(ids))]
    w <- isolate(want_layer()); if (!is.null(w) && w %in% ids) { want_layer(NULL); cur <- w } else cur <- isolate(input$layer)
    updateSelectInput(session, "layer", choices = ch, selected = keep(cur, "env:sst"))
    updateSelectInput(session, "rel_x", choices = ch, selected = keep(isolate(input$rel_x), "env:sst"))
    updateSelectInput(session, "rel_y", choices = ch, selected = keep(isolate(input$rel_y), "dmr:rate", 2))
  })

  # Survey arrays for the species and platforms chosen.
  dmr_eff <- reactive({ e <- med$effort[platform %in% input$platform]; dense(e$cell, e$month, e$km) })
  dmr_sig <- reactive({
    s <- med$sightings[on_effort & platform %in% input$platform & code %in% species_codes(input$species)]
    list(animals = dense(s$cell, s$month, s$number), groups = dense(s$cell, s$month, rep(1, nrow(s))))
  })
  # One species' sightings on watch, for the whale-by-species layers (the sidebar's species picker does not apply).
  dmr_sp <- function(code_) { s <- med$sightings[on_effort & platform %in% input$platform & code == code_]; dense(s$cell, s$month, rep(1, nrow(s))) }
  eco_abund <- reactive({
    x <- rowSums(eco$dens[, taxon_cols(input$taxa), drop = FALSE])
    list(num = dense(eco$tows$cell, eco$tows$month, x), den = eco_ones)
  })
  cube <- function(id) {
    if (startsWith(id, "env:")) return(env_cube(sub("env:", "", id)))
    if (id == "dmr:effort") return(list(num = dmr_eff(), den = matrix(1, NCELL, NM)))
    if (id == "dmr:rate") return(list(num = dmr_sig()$animals, den = dmr_eff()))
    if (id == "dmr:grate") return(list(num = dmr_sig()$groups, den = dmr_eff()))
    if (startsWith(id, "dmr:sp:")) return(list(num = dmr_sp(sub("dmr:sp:", "", id)), den = dmr_eff()))
    if (id == "eco:abund") return(eco_abund())
    if (id == "eco:biovol") return(eco_biovol)
    if (id == "eco:tows") return(list(num = eco_ones, den = matrix(1, NCELL, NM)))
    p <- strsplit(id, ":", fixed = TRUE)[[1]]; b <- conns()[[p[2]]]; t <- b$layers[[p[3]]]$table; L <- all_layers()[[id]]
    if (is.null(t)) return(list(num = matrix(0, NCELL, NM), den = matrix(0, NCELL, NM)))
    if (isTRUE(L$static)) {   # one value per square, the same in every month
      a <- t[, .(num = sum(num), den = sum(den)), by = cell]; n <- d <- numeric(NCELL); n[a$cell] <- a$num; d[a$cell] <- a$den
      return(list(num = matrix(n, NCELL, NM), den = if (L$stat == "sum") matrix(1, NCELL, NM) else matrix(d, NCELL, NM)))
    }
    list(num = dense(t$cell, t$month, t$num), den = if (L$stat == "sum") matrix(1, NCELL, NM) else dense(t$cell, t$month, t$den))
  }
  min_den <- function(id) if (startsWith(id, "dmr:") && id != "dmr:effort") max(0, input$min_km %|NA|% 0) else 0   # an emptied box counts as 0
  # A layer can vanish while selected (its connected source removed): fall back to sea surface temperature.
  layer <- reactive({ req(input$layer); L <- all_layers()[[input$layer]]
    if (is.null(L)) { ids <- names(all_layers()); if (length(ids)) updateSelectInput(session, "layer", selected = ids[1]); req(FALSE) }
    L })
  layer_cube <- reactive({ layer(); cube(input$layer) })

  mon_sel <- reactive({ m <- as.integer(input$months); if (!length(m)) 1:12 else m })
  win_idx <- function(yrs) which(M_YEAR >= yrs[1] & M_YEAR <= yrs[2] & M_MON %in% mon_sel())
  idx_a <- reactive(win_idx(input$years))
  idx_b <- reactive(win_idx(input$years_b))
  idx_clim <- reactive(which(M_MON %in% mon_sel()))

  has_data <- function(C, L) if (L$stat == "sum") colSums(C$num[OCEAN, , drop = FALSE]) > 0 else colSums(C$den[OCEAN, , drop = FALSE]) > 0
  layer_has <- reactive(has_data(layer_cube(), layer()))

  # ---- Time window controls -------------------------------------------------------------------------------------
  # Clickable pieces send events with Shiny.setInputValue: year_pick (a bar of the year strip), year_set (a quick
  # range), season_pick (a season chip). Every one only moves the ordinary inputs (years, months).
  send <- function(id, val) sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'})", id, val)
  observeEvent(input$season_pick, { s <- input$season_pick
    if (s %in% names(SEASONS)) updateCheckboxGroupInput(session, "months", selected = SEASONS[[s]]) })
  observeEvent(input$year_pick, {
    y <- as.integer(input$year_pick$y)
    v <- if (isTRUE(input$year_pick$shift)) range(c(input$years, y)) else c(y, y)
    updateSliderInput(session, "years", value = v)
  })
  observeEvent(input$year_set, updateSliderInput(session, "years", value = as.integer(unlist(input$year_set))))
  data_years <- reactive({ h <- layer_has(); if (!any(h)) range(YEARS) else range(M_YEAR[h]) })
  # With "Match the years to the selected layer's data" on, choosing a layer (or new data arriving for it) sets the
  # years to the first and last year it has data. Not at start-up, so the opening window stays as configured.
  observeEvent(list(data_years(), input$years_follow), {
    if (isTRUE(input$years_follow) && !identical(as.integer(input$years), as.integer(data_years())))
      updateSliderInput(session, "years", value = data_years())
  }, ignoreInit = TRUE)

  output$when_summary <- renderUI({
    i <- idx_a(); n <- sum(layer_has()[i]); L <- layer()
    div(class = paste("when-summary", if (n == 0 && !isTRUE(L$static)) "when-empty"),
        div(class = "when-big", HTML(sprintf("<b>%s</b> of <b>%s</b>", month_label_cap(mon_sel()), year_label(input$years)))),
        div(class = "when-small", if (isTRUE(L$static)) "This layer does not change with time." else
            sprintf("%d month%s in the window, %d with data for %s", length(i), if (length(i) == 1) "" else "s", n, tolower(L$label))))
  })
  output$year_strip <- renderUI({
    L <- layer(); if (isTRUE(L$static)) return(NULL)
    ms <- M_MON %in% mon_sel()
    n <- tapply(layer_has() & ms, M_YEAR, sum); tot <- tapply(ms, M_YEAR, sum); y <- as.integer(names(n))
    on <- y >= input$years[1] & y <= input$years[2]
    div(class = "ystrip-wrap",
      div(class = "ystrip", lapply(seq_along(y), function(j)
        tags$span(class = paste("yb", if (on[j]) "on", if (n[j] == 0) "none"),
                  style = sprintf("height:%.0fpx", if (n[j] == 0) 3 else 6 + 20 * n[j] / max(tot[j], 1)),
                  title = sprintf("%d: data in %d of %d months", y[j], n[j], tot[j]),
                  onclick = send("year_pick", sprintf("{y: %d, shift: event.shiftKey}", y[j]))))))
  })
  output$year_quick <- renderUI({
    r <- data_years(); last <- r[2]
    q <- list(`Latest year` = c(last, last), `Last 5 years` = c(max(r[1], last - 4), last),
              `Last 10 years` = c(max(r[1], last - 9), last), `All years with data` = r)
    div(class = "chip-row", lapply(names(q), function(nm) {
      v <- q[[nm]]
      tags$button(type = "button", class = paste("chip", if (all(v == input$years)) "on"), title = year_label(v),
                  onclick = send("year_set", sprintf("[%d, %d]", v[1], v[2])), nm)
    }))
  })
  output$season_chips <- renderUI({
    ms <- mon_sel()
    div(class = "chip-row", lapply(names(SEASONS), function(s)
      tags$button(type = "button", class = paste("chip", if (setequal(ms, SEASONS[[s]])) "on"),
                  title = paste(month.abb[SEASONS[[s]]], collapse = " "),
                  onclick = send("season_pick", sprintf("'%s'", s)), if (s == "All") "All months" else s)))
  })
  # Analyze data has no sidebar: its period 1 (p1_years, p1_months) and its question's layer move with Explore's years,
  # months and map layer, both ways, so the two tabs always describe the same window and layer.
  same_int <- function(a, b) identical(as.integer(a %||% integer()), as.integer(b %||% integer()))
  observeEvent(input$years, if (!same_int(input$years, input$p1_years)) updateSliderInput(session, "p1_years", value = input$years))
  observeEvent(input$p1_years, if (!same_int(input$years, input$p1_years)) updateSliderInput(session, "years", value = input$p1_years))
  observeEvent(input$months, ignoreNULL = FALSE,
    if (!same_int(input$months, input$p1_months)) updateCheckboxGroupInput(session, "p1_months", selected = as.character(input$months %||% character())))
  observeEvent(input$p1_months, ignoreNULL = FALSE,
    if (!same_int(input$months, input$p1_months)) updateCheckboxGroupInput(session, "months", selected = as.character(input$p1_months %||% character())))
  # The first variable picked in Analyze data is Explore's map layer.
  cmp_ids <- reactive(intersect(input$cmp_layer, names(all_layers())))
  observeEvent(input$cmp_layer, {
    id <- cmp_ids()[1]
    if (!is.na(id) && !identical(id, input$layer)) updateSelectInput(session, "layer", selected = id)
  })
  # A survey or plankton layer also depends on the options in Explore's sidebar; say which apply, with a way there.
  output$cmp_layer_opts <- renderUI({
    ids <- input$cmp_layer %||% ""
    pooled <- ids[startsWith(ids, "dmr:") & !startsWith(ids, "dmr:sp:") & ids != "dmr:effort"]   # layers that use the sidebar's species
    txt <- if (any(startsWith(ids, "dmr:")) && HAS_DMR)
      sprintf("%s%s · at least %s km on watch per square", if (length(pooled)) sprintf("Species: %s · ",
              if (is.null(input$species) || "all" %in% input$species) "all" else paste(sub("^grp:", "all ", tolower(input$species)), collapse = ", ")) else "",
              paste(input$platform, collapse = " and "), input$min_km %|NA|% 0)
      else if (any(startsWith(ids, "eco:")) && HAS_ECO) paste("Taxa:", taxon_label(input$taxa))
    if (is.null(txt)) return(NULL)
    div(class = "small text-muted cmp-opts", txt, " · ", actionLink("cmp_opts_go", "change in Explore"))
  })
  observeEvent(input$cmp_opts_go, bslib::nav_select("nav", "Explore"))
  observeEvent(input$open_areas, bslib::accordion_panel_open("sb_acc", "Areas"))
  observeEvent(input$go_areas, { bslib::nav_select("nav", "Explore"); bslib::accordion_panel_open("sb_acc", "Areas") })

  # ---- Values per square ----------------------------------------------------------------------------------------
  blk <- reactive(BLOCKS[[as.character(input$block)]])
  # Numerator and denominator of every ocean cell summed over a set of months, then over squares.
  square_vals <- function(C, L, idx, id) {
    b <- blk(); oc <- which(OCEAN); g <- b$cell_block[oc]
    num <- rowsum(rowSums(C$num[oc, idx, drop = FALSE]), g)[, 1]; den <- rowsum(rowSums(C$den[oc, idx, drop = FALSE]), g)[, 1]
    v <- finish(L, num, den, min_den(id)); unname(v[as.character(b$blocks$id)])
  }
  # Explore map: the layer over period 1. Compare map: period 1, its anomaly, or the change to period 2.
  ex_vals <- reactive({
    L <- layer(); v <- square_vals(layer_cube(), L, idx_a(), input$layer)
    if (L$stat == "sum") v[!is.na(v) & v == 0] <- NA
    v
  })
  # Values of each square in groups of months (one column per group): yearly values, or one per calendar month.
  square_groups <- function(C, L, idx, id, g) sapply(split(idx, g), function(ii) square_vals(C, L, ii, id))
  map_vals <- reactive({
    mode <- input$mode %||% "mean"
    if (mode == "mean") return(ex_vals())
    L <- layer(); C <- layer_cube(); id <- input$layer; idx <- idx_a(); a <- square_vals(C, L, idx, id)
    v <- switch(mode,
      anom = a - square_vals(C, L, idx_clim(), id),
      change = a - square_vals(C, L, idx_b(), id),
      trend = {   # least-squares slope of the yearly values against the year, per decade; needs 3 years with data
        Y <- square_groups(C, L, idx, id, M_YEAR[idx]); if (!is.matrix(Y)) return(rep(NA_real_, length(a)))
        x <- as.numeric(colnames(Y)); w <- is.finite(Y); n <- rowSums(w); Y0 <- ifelse(w, Y, 0); X <- w * rep(x, each = nrow(Y))
        xm <- rowSums(X) / n; ym <- rowSums(Y0) / n
        sxy <- rowSums(w * (X - xm) * (Y0 - ym)); sxx <- rowSums(w * (X - xm)^2)
        ifelse(n >= 3 & sxx > 0, 10 * sxy / sxx, NA_real_) },
      sd = { Y <- square_groups(C, L, idx, id, M_YEAR[idx]); if (!is.matrix(Y)) return(rep(NA_real_, length(a)))
        apply(Y, 1, function(y) { y <- y[is.finite(y)]; if (length(y) >= 2) sd(y) else NA_real_ }) },
      seas = { Y <- square_groups(C, L, idx, id, M_MON[idx]); if (!is.matrix(Y)) return(rep(NA_real_, length(a)))
        apply(Y, 1, function(y) { y <- y[is.finite(y)]; if (length(y) >= 2) diff(range(y)) else NA_real_ }) },
      cover = { Y <- square_groups(C, L, idx, id, idx); if (!is.matrix(Y)) Y <- matrix(Y, ncol = 1)
        n <- rowSums(is.finite(Y) & (L$stat != "sum" | Y > 0)); ifelse(n > 0, n, NA_real_) })
    if (isTRUE(L$static) && mode != "cover") v[] <- NA
    v
  })
  # Units of the map's values for each view.
  map_units <- reactive({ u <- layer()$units
    switch(input$mode %||% "mean", mean = u, anom = , change = paste("Δ", u), trend = paste(u, "per decade"), sd = , seas = u, cover = "months") })
  win_text <- reactive(sprintf("%s, %s", year_label(input$years), month_label(mon_sel())))
  map_title <- reactive({
    L <- layer()
    switch(input$mode %||% "mean", mean = sprintf("%s (%s): %s", L$label, L$units, win_text()),
           anom = sprintf("%s anomaly (%s): %s minus all years", L$label, L$units, win_text()),
           change = sprintf("%s change (%s): %s minus %s, %s", L$label, L$units, year_label(input$years),
                            year_label(input$years_b), month_label(mon_sel())),
           trend = sprintf("%s trend (%s per decade): slope of the yearly values, %s; squares with 3 or more years", L$label, L$units, win_text()),
           sd = sprintf("%s year-to-year variability (SD, %s): %s; squares with 2 or more years", L$label, L$units, win_text()),
           seas = sprintf("%s seasonal range (%s): highest minus lowest monthly average, %s", L$label, L$units, win_text()),
           cover = sprintf("%s coverage: months with data, %s", L$label, win_text()))
  })
  output$emap_title <- renderText(map_title())
  # The whole-map figure is sum(numerator) / sum(denominator) over every ocean square and month of the window, so
  # what it means depends on the layer's statistic; the label says which.
  whole_map_label <- function(L, id) {
    if (isTRUE(L$static)) return("Whole map, mean over all ocean squares")
    switch(L$stat,
      sum = "Whole map, total over all ocean squares and months in the window",
      ratio = if (startsWith(id, "dmr:")) "Whole map, all survey effort pooled (total animals or sightings ÷ total km on watch)"
              else "Whole map, all records pooled (total ÷ total)",
      if (startsWith(id, "env:")) "Whole map, mean over all ocean squares and months with data"
      else if (startsWith(id, "eco:")) "Whole map, mean over all plankton tows in the window"
      else "Whole map, mean over all records in the window")
  }
  output$emap_stat <- renderUI(if (identical(input$mode %||% "mean", "mean")) span(class = "emap-stat", title = whole_map_label(layer(), input$layer), "Whole map: ",
                                    tags$b(fmt(region_value(which(OCEAN), idx_a()), layer()$units))))
  output$layer_source <- renderUI({
    L <- layer(); S <- src_info(L$src %||% "user")
    # The badge and the resolution and dates on one line; the provider and guide fold away under "About".
    div(class = "layer-src", src_badge(L$src %||% "user"), span(class = "text-muted ms-1", sprintf("%s, %s", S$res, S$dates)),
        tags$details(class = "layer-about", tags$summary("About this source"),
          span(class = "text-muted", sprintf("%s. %s.", S$provider, L$source)), if (!is.null(S$guide)) div(class = "small", S$guide)),
        if (identical(L$src, "dmr") || isTRUE(S$private)) div(class = "text-danger small", S$use))
  })
  map_src <- function(title = NULL) renderUI({
    L <- layer()
    span(if (!is.null(title)) span(class = "small text-muted me-2", title()),
         src_badge(L$src %||% "user"), if (isTRUE(input$show_sightings)) span(" ", src_badge("dmr", "Dots: Maine DMR sightings")))
  })
  output$map_source <- map_src()
  output$src_ts <- renderUI(src_line(list(layer())))
  output$src_season <- renderUI(src_line(list(layer())))
  output$src_sq <- renderUI(src_line(list(layer())))
  output$src_rel <- renderUI({ L <- all_layers(); req(input$rel_x, input$rel_y); src_line(L[c(input$rel_x, input$rel_y)]) })
  output$src_cmp <- renderUI({
    req(length(cmp_ids())); src_line(unname(all_layers()[cmp_ids()]), if (any(startsWith(input$cmp_sel %||% "", "S:"))) "dmr")
  })
  output$src_pin <- renderUI(src_line(list(ENV_LAYERS[[paste0("env:", input$pin_var %||% "sst")]]), "dmr"))
  output$src_sight <- renderUI(src_line(ENV_LAYERS[c("env:sst", "env:depth")], "dmr"))
  observeEvent(input$go_compare, bslib::nav_select("nav", "Analyze data"))

  # ---- Maps -----------------------------------------------------------------------------------------------------
  # One map (Explore), where the layer is drawn and areas are marked. It is drawn once its tab is first shown.
  # The scroll wheel scrolls the page, not the map, until the map is clicked (app/www/explorer.js, end).
  base_map <- function() leaflet::leaflet(options = leaflet::leafletOptions(preferCanvas = TRUE, scrollWheelZoom = FALSE)) |>
    leaflet::addProviderTiles("Esri.WorldGrayCanvas") |>
    leaflet::fitBounds(G$xmin, G$ymin, G$xmax, G$ymax) |>
    leaflet::addScaleBar("bottomleft", options = leaflet::scaleBarOptions(imperial = FALSE))
  output$map <- leaflet::renderLeaflet(base_map())
  ready <- reactiveValues(map = FALSE)
  observeEvent(input$map_zoom, ready$map <- TRUE, once = TRUE)
  ready_maps <- function() if (isTRUE(ready$map)) "map" else character()

  draw_squares <- function(map_id, v, div_mode, units = NULL) {
    L <- layer(); b <- blk()$blocks
    m <- leaflet::leafletProxy(map_id) |> leaflet::clearGroup("squares") |> leaflet::removeControl("legend") |>
      leaflet::removeControl("nodata")
    uu <- units %||% (if (div_mode) paste("Δ", L$units) else L$units); raw <- is.null(units) || identical(units, L$units)
    tv <- if (L$log && !div_mode && raw) logv(L, v) else v
    ok <- is.finite(tv)
    if (!any(ok)) {
      msg <- if (isTRUE(L$static) && div_mode) sprintf("%s does not change with time.", L$label) else "No data for this layer in this window."
      m <- m |> leaflet::addControl(msg, position = "topright", layerId = "nodata")
      lim <- c(0, 1)
    } else if (div_mode) {
      a <- stats::quantile(abs(tv[ok]), 0.98, names = FALSE); a <- if (a > 0) a else 1; lim <- c(-a, a)
    } else {
      lim <- if (!raw) c(0, stats::quantile(tv[ok], 0.98, names = FALSE))
             else if (L$stat == "mean" && !startsWith(L$id, "src:")) stats::quantile(tv[ok], c(0.02, 0.98), names = FALSE)
             else c(0, stats::quantile(tv[ok], 0.98, names = FALSE))
      if (diff(lim) <= 0) lim <- lim + c(-1, 1) * max(abs(lim[1]) * 0.05, 1e-3)
    }
    pal <- input$map_pal %||% "viridis"; grey <- identical(pal, "greys")
    cols <- if (div_mode) pal_cols(if (grey) "greys_div" else "RdBu") else pal_cols(pal)
    pal <- leaflet::colorNumeric(cols, domain = lim, na.color = "transparent")
    fill <- ifelse(ok, pal(pmin(pmax(tv, lim[1]), lim[2])), "#ffffff")
    lab <- sprintf("%s: %s", ll_text((b$lat1 + b$lat2) / 2, (b$lng1 + b$lng2) / 2), fmt(v, uu))
    m <- m |> leaflet::addRectangles(b$lng1, b$lat1, b$lng2, b$lat2, layerId = paste0("k_", b$id), group = "squares",
                                     fillColor = fill, fillOpacity = ifelse(ok, 0.85, 0.05), stroke = TRUE,
                                     color = "#ffffff", weight = 0.3, opacity = 0.6, label = lab)
    if (any(ok)) {
      rp <- leaflet::colorNumeric(rev(cols), domain = lim)
      tf <- if (L$log && !div_mode && raw) function(x) signif(10^sort(x, decreasing = TRUE), 2) else function(x) signif(sort(x, decreasing = TRUE), 3)
      m <- m |> leaflet::addLegend("bottomright", pal = rp, values = lim, layerId = "legend",
                                   title = uu,
                                   labFormat = leaflet::labelFormat(transform = tf))
    }
    m
  }
  # The one map (Explore): the layer in the chosen view, the marked areas, and the clicked square.
  observe({ req(ready$map); md <- input$mode %||% "mean"
    m <- draw_squares("map", map_vals(), md %in% MAP_DIVERGING, if (md == "mean") NULL else map_units())
    isolate({ m <- redraw_regions(m); draw_sel(m) }) })

  # ---- Explore: a clicked square's history ----------------------------------------------------------------------
  sq_sel <- reactiveVal(NULL)   # list(b = block id, k = square size) of the clicked square
  observeEvent(input$map_shape_click, {
    id <- input$map_shape_click$id
    if (is.null(id) || !startsWith(id, "k_") || area_tool() != "off") return()   # while marking areas a click marks squares
    sq_sel(list(b = as.numeric(sub("k_", "", id)), k = blk()$k))
    bslib::nav_select("etabs", "Clicked square over time")
  })
  sq_cells <- reactive({ s <- sq_sel(); req(s); which(BLOCKS[[as.character(s$k)]]$cell_block == s$b & OCEAN) })
  draw_sel <- function(m = leaflet::leafletProxy("map")) {
    m <- m |> leaflet::clearGroup("sel"); s <- sq_sel(); if (is.null(s)) return(m)
    r <- BLOCKS[[as.character(s$k)]]$blocks; r <- r[r$id == s$b, ]
    m |> leaflet::addRectangles(r$lng1, r$lat1, r$lng2, r$lat2, group = "sel", fill = FALSE, color = "#1d1b2e", weight = 5, opacity = 0.9,
                                options = leaflet::pathOptions(interactive = FALSE)) |>
      leaflet::addRectangles(r$lng1, r$lat1, r$lng2, r$lat2, group = "sel", fill = FALSE, color = "#FDE725", weight = 2.5, opacity = 1,
                             options = leaflet::pathOptions(interactive = FALSE))
  }
  observe({ req(ready$map); sq_sel(); draw_sel() })
  output$sq_note <- renderUI({
    s <- sq_sel(); if (!length(all_layers())) return(NULL)
    if (is.null(s)) return(p(class = "text-muted mt-2", "Click any square on the map above to see how this layer has changed there, month by month."))
    cells <- sq_cells(); L <- layer()
    a <- region_value(cells, idx_a()); clim <- region_value(cells, idx_clim())
    km <- round(sqrt(sum(CELL_KM2[cells])))
    div(class = "small mb-1", HTML(sprintf("Square at <b>%s</b> (about %d × %d km). %s: <b>%s</b>. All years, same months: %s.%s",
      ll_text(mean(env$lat[cells]), mean(env$lon[cells])), km, km, win_text(), fmt(a, L$units), fmt(clim, L$units),
      if (is.finite(a) && is.finite(clim) && !isTRUE(L$static)) sprintf(" Anomaly: <b>%s</b>.", fmt(a - clim, paste("Δ", L$units))) else "")))
  })
  output$sq_plot <- plotly::renderPlotly({
    req(sq_sel()); L <- layer(); C <- layer_cube(); id <- input$layer; cells <- sq_cells()
    if (isTRUE(L$static)) return(plotly::plotly_empty() |> plotly::layout(title = list(text = "This layer does not change over time.", font = list(size = 13))))
    d <- region_series(cells, id, L, C, "month", 1:12)
    w <- d[seq_len(.N) %in% idx_a()]
    plotly::plot_ly() |>
      plotly::add_trace(data = d, x = ~t, y = ~v, type = "scatter", mode = "lines", name = "Every month",
                        line = list(color = "#b9b8c8", width = 1.2), connectgaps = FALSE,
                        hovertemplate = paste0("%{x|%b %Y}: %{y:.3g} ", L$units, "<extra></extra>")) |>
      plotly::add_markers(data = w, x = ~t, y = ~v, name = "In the time window", marker = list(color = VIR[3], size = 6),
                          hovertemplate = paste0("%{x|%b %Y}: %{y:.3g} ", L$units, "<extra>in window</extra>")) |>
      plotly::layout(xaxis = list(title = "", range = if (startsWith(id, "dmr:")) c(as.Date("2024-01-01"), max(MONTHS) + 31) else range(MONTHS) + c(-31, 31)),
                     yaxis = list(title = L$units), legend = list(orientation = "h", y = -0.15), margin = list(t = 10))
  })

  # ---- Compare: marking areas -----------------------------------------------------------------------------------
  # An area is a set of grid cells. The toolbar above the Compare map picks the area being marked (area_k) and the
  # tool (draw, erase, or off to pan). explorer.js draws the box while the mouse is dragged and sends its corner
  # squares as input$area_box; a click without a drag sends one square.
  regions <- reactiveValues(A = integer(), B = integer(), C = integer(), D = integer())
  region_list <- reactive({ r <- reactiveValuesToList(regions)[names(REGION_COL)]; r[lengths(r) > 0] })
  area_k <- reactiveVal("A"); area_tool <- reactiveVal("off")   # Move map: clicks show a square's history
  area_names <- reactiveValues(A = "", B = "", C = "", D = "")
  aname <- function(k) { n <- area_names[[k]]; if (nzchar(n)) sprintf("%s (%s)", n, k) else paste("Area", k) }

  redraw_regions <- function(m = leaflet::leafletProxy("map")) {
    m <- m |> leaflet::clearGroup("regions")
    r <- reactiveValuesToList(regions)
    for (k in names(REGION_COL)) {
      o <- outline(r[[k]]); if (is.null(o)) next
      col <- REGION_COL[[k]]; cc <- r[[k]]
      m <- m |> leaflet::addPolylines(o$lng, o$lat, group = "regions", color = "white", weight = 6, opacity = 0.95,
                                      options = leaflet::pathOptions(interactive = FALSE)) |>
        leaflet::addPolylines(o$lng, o$lat, group = "regions", color = col, weight = 3, opacity = 1,
                              options = leaflet::pathOptions(interactive = FALSE)) |>
        leaflet::addLabelOnlyMarkers(mean(env$lon[cc]), mean(env$lat[cc]), label = if (nzchar(area_names[[k]])) paste(k, "·", area_names[[k]]) else k,
          group = "regions", labelOptions = leaflet::labelOptions(noHide = TRUE, textOnly = TRUE, direction = "center",
            style = list("font-weight" = "700", "font-size" = "12px", color = ink_on(col), background = col, padding = "1px 8px",
                         "border-radius" = "999px", "box-shadow" = "0 0 0 2px #fff, 0 1px 4px rgba(0,0,0,0.3)", "white-space" = "nowrap")))
    }
    m
  }
  observe({ req(ready$map); reactiveValuesToList(regions); reactiveValuesToList(area_names); redraw_regions() })

  take <- function(k, cells) for (o in setdiff(names(REGION_COL), k)) if (any(regions[[o]] %in% cells)) regions[[o]] <- setdiff(regions[[o]], cells)
  observeEvent(input$area_box, {
    e <- input$area_box; k <- blk()$k
    bc <- (CELL_COL - 1) %/% k; br <- (CELL_ROW - 1) %/% k
    cells <- which(OCEAN & bc >= e$bc1 & bc <= e$bc2 & br >= e$br1 & br <= e$br2)
    if (!length(cells)) return()
    a <- area_k(); cur <- regions[[a]]
    if (identical(e$op, "erase")) { for (o in names(REGION_COL)) regions[[o]] <- setdiff(regions[[o]], cells); return() }
    if (isTRUE(e$click) && all(cells %in% cur)) { regions[[a]] <- setdiff(cur, cells); return() }   # a click toggles a square
    take(a, cells); regions[[a]] <- sort(union(cur, cells))
  })
  observeEvent(input$area_pick, { k <- input$area_pick
    if (k %in% names(REGION_COL)) { area_k(k); if (area_tool() != "draw") area_tool("draw") } })
  observeEvent(input$area_tool, if (input$area_tool %in% c("draw", "erase", "off")) area_tool(input$area_tool))
  observe({   # what explorer.js needs to draw boxes that snap to the squares on the map
    k <- area_k(); b <- blk()
    session$sendCustomMessage("areas_cfg", list(k = k, col = unname(REGION_COL[[k]]), tool = area_tool(), xmin = G$xmin,
                                                ymax = G$ymax, step = b$k * G$res, ocean = b$blocks$id))
  })
  observeEvent(area_k(), updateTextInput(session, "area_name", value = area_names[[area_k()]]))
  observeEvent(input$area_name, area_names[[isolate(area_k())]] <- trimws(input$area_name), ignoreInit = TRUE)
  # Named places: one click marks the area being marked with that place (replacing what it held).
  BASE_KEYS <- c(setNames(names(PLACES), names(PLACES)), if (HAS_DMR) c("DMR survey area" = "dmr"), if (HAS_ECO) c("EcoMon tows" = "eco"))
  place_sets <- reactiveVal(UPL$sets)   # uploaded sets; set again after an upload or a removal
  place_keys <- reactive({ s <- place_sets()
    c(BASE_KEYS, unlist(lapply(s, function(z) setNames(vapply(z$places, `[[`, "", "key"), vapply(z$places, `[[`, "", "label"))))) })
  # Places as choices for comparisons and charts: the region's own, then one group per uploaded set.
  place_groups <- reactive({ s <- place_sets()
    c(if (length(PLACE_CH)) list(`Named places` = PLACE_CH),
      setNames(lapply(s, function(z) setNames(paste0("P:", vapply(z$places, `[[`, "", "key")), vapply(z$places, `[[`, "", "label"))),
               vapply(s, `[[`, "", "name"))) })
  # An area can hold several places (e.g. Jeffreys Ledge + Wilkinson Basin): a click adds the place to the area being
  # marked, a second click takes it out again, and a place moves if another area held it. While the area's name is
  # empty or still the one made from its places, the name follows the places.
  area_places <- reactiveValues(A = character(), B = character(), C = character(), D = character())
  place_name <- function(keys) paste(vapply(keys, place_label, ""), collapse = " + ")
  set_places <- function(k, new) {
    old_auto <- place_name(area_places[[k]]); area_places[[k]] <- new
    if (!nzchar(area_names[[k]]) || identical(area_names[[k]], old_auto)) {
      area_names[[k]] <- place_name(new)
      if (k == area_k()) updateTextInput(session, "area_name", value = area_names[[k]])
    }
  }
  observeEvent(input$place_pick, {
    pl <- input$place_pick; req(pl %in% place_keys()); k <- area_k(); cells <- place_cells(pl); old <- area_places[[k]]
    if (pl %in% old) {
      rest <- setdiff(old, pl); keep <- unlist(lapply(rest, place_cells))
      regions[[k]] <- sort(union(setdiff(regions[[k]], cells), keep))
      set_places(k, rest)
    } else {
      take(k, cells)
      for (o in setdiff(names(REGION_COL), k)) if (pl %in% area_places[[o]]) set_places(o, setdiff(area_places[[o]], pl))
      regions[[k]] <- sort(union(regions[[k]], cells))
      set_places(k, c(old, pl))
    }
  })
  observeEvent(input$clear_region, { k <- area_k(); regions[[k]] <- integer(); area_names[[k]] <- ""; area_places[[k]] <- character()
    updateTextInput(session, "area_name", value = "") })
  # Reset: every area and name cleared, back to area A and the Draw tool. The previous state is kept for one Undo.
  undo_state <- reactiveVal(NULL)
  reset_areas <- function(note = "All areas cleared. ") {
    r <- reactiveValuesToList(regions)[names(REGION_COL)]
    if (!any(lengths(r) > 0)) return()
    undo_state(list(regions = r, names = reactiveValuesToList(area_names)[names(REGION_COL)],
                    places = reactiveValuesToList(area_places)[names(REGION_COL)], k = area_k()))
    for (k in names(REGION_COL)) { regions[[k]] <- integer(); area_names[[k]] <- ""; area_places[[k]] <- character() }
    area_k("A"); area_tool("off")
    updateTextInput(session, "area_name", value = "")
    showNotification(id = "area_reset_note", duration = 8, span(note,
      actionLink("area_undo", "Undo", style = "font-weight:600")))
  }
  observeEvent(input$clear_all, reset_areas())
  observeEvent(input$area_reset, reset_areas())
  observeEvent(input$area_undo, {
    u <- undo_state(); req(u)
    for (k in names(REGION_COL)) { regions[[k]] <- u$regions[[k]]; area_names[[k]] <- u$names[[k]]; area_places[[k]] <- u$places[[k]] }
    area_k(u$k); updateTextInput(session, "area_name", value = u$names[[u$k]])
    undo_state(NULL); removeNotification("area_reset_note")
  })

  output$area_chips <- renderUI({
    cur <- area_k(); r <- reactiveValuesToList(regions)
    div(class = "area-chips", lapply(names(REGION_COL), function(k) {
      n <- length(r[[k]]); col <- REGION_COL[[k]]
      tags$button(type = "button", class = paste("area-chip", if (k == cur) "on", if (n) "marked"),
                  style = sprintf("--c:%s; --ink:%s", col, ink_on(col)), onclick = send("area_pick", sprintf("'%s'", k)),
                  title = if (n) sprintf("%s: %d squares, %s km²", aname(k), n, fmt(sum(CELL_KM2[r[[k]]]))) else sprintf("Mark area %s", k),
                  span(class = "chip-k", k),
                  span(class = "chip-name", if (nzchar(area_names[[k]])) area_names[[k]] else if (n) sprintf("%s km²", fmt(sum(CELL_KM2[r[[k]]]))) else "empty"))
    }))
  })
  output$area_tools <- renderUI({
    t <- area_tool()
    tool <- function(id, icon, lab, tip) tags$button(type = "button", class = paste("tool", if (t == id) "on"), title = tip,
                                                     onclick = send("area_tool", sprintf("'%s'", id)), span(class = "tool-icon", icon), lab)
    div(class = "area-tools", tool("draw", "▭", "Draw", "Drag a box to add squares; click a square to add or remove it"),
        tool("erase", "⌫", "Erase", "Drag or click over marked squares to remove them"),
        tool("off", "✋", "Move map", "Drag to move the map; clicks mark nothing"),
        tags$button(type = "button", class = "tool tool-reset", title = "Clear every area and start again (can be undone)",
                    disabled = if (!length(region_list())) NA, onclick = send("area_reset", "Date.now()"),
                    span(class = "tool-icon", "↺"), "Reset"))
  })
  output$place_row <- renderUI({
    k <- area_k(); col <- REGION_COL[[k]]; ap <- reactiveValuesToList(area_places)
    div(class = "place-row", style = sprintf("--c:%s; --ink:%s", col, ink_on(col)),
      div(class = "place-lead", HTML(sprintf("📍 <b>Or add named places</b> to %s (combine several; click again to remove):", k))),
      lapply(seq_along(BASE_KEYS), function(i) place_chip(BASE_KEYS[[i]], names(BASE_KEYS)[i], k, ap)),
      lapply(place_sets(), function(z) div(class = "place-set",
        div(class = "place-set-head", span(class = "fw-semibold", z$name), span(class = "text-muted", sprintf(" · %d places, from %s", length(z$places), z$file)),
            tags$button(type = "button", class = "btn btn-link btn-sm p-0 ms-2 text-danger", title = "Remove this set of places from the app",
                        onclick = send("pl_rm", sprintf("'%s'", z$id)), "Remove")),
        lapply(z$places, function(p) place_chip(p$key, p$label, k, ap)))),
      if (length(place_sets())) checkboxInput("pl_outlines", "Show outlines of uploaded places on the map", isolate(input$pl_outlines) %||% TRUE),
      div(class = "mt-2", actionLink("pl_add", "＋ Add places from a file (shapefile, GeoJSON, KML or CSV of coordinates)", class = "small fw-semibold")))
  })
  output$place_sets_tbl <- renderUI({
    z <- place_sets()
    if (!length(z)) return(div(class = "small text-muted", "No regions uploaded yet."))
    tags$table(class = "table table-sm small mb-0", tags$thead(tags$tr(tags$th("Set"), tags$th("Places"), tags$th("From file"), tags$th(""))),
      tags$tbody(lapply(z, function(x) tags$tr(tags$td(tags$b(x$name)),
        tags$td(paste(vapply(x$places, `[[`, "", "label"), collapse = ", ")), tags$td(x$file),
        tags$td(tags$button(type = "button", class = "btn btn-link btn-sm p-0 text-danger", onclick = send("pl_rm", sprintf("'%s'", x$id)), "Remove"))))))
  })
  place_chip <- function(key, nm, k, ap) {
    b <- if (startsWith(key, "u.")) UPL$places[[key]]$bbox else PLACES[[key]]
    ol <- if (startsWith(key, "u.")) jsonlite::toJSON(lapply(UPL$places[[key]]$outline, function(r) r[, c(2, 1), drop = FALSE]), digits = 5)
    empty <- startsWith(key, "u.") && !length(place_cells(key))   # an uploaded place outside the map's squares
    owner <- names(REGION_COL)[vapply(names(REGION_COL), function(a) key %in% ap[[a]], TRUE)]
    tags$button(type = "button", class = paste("place-chip", if (length(owner)) "used", if (k %in% owner) "on"), disabled = if (empty) NA,
                `data-bbox` = if (!is.null(b)) paste(b, collapse = ","), `data-outline` = ol,
                style = if (length(owner)) sprintf("--o:%s", REGION_COL[[owner[1]]]),
                title = if (empty) sprintf("%s lies outside the map's squares", nm) else if (k %in% owner) sprintf("%s is part of area %s: click to take it out", nm, k) else if (length(owner)) sprintf("%s is in area %s: click to move it to %s", nm, owner[1], k) else if (is.null(b)) sprintf("Every square where %s data exist", if (key == "dmr") "Maine DMR survey" else "EcoMon tow") else sprintf("Add %s to area %s", nm, k),
                onclick = send("place_pick", sprintf("'%s'", key)),
                if (length(owner)) span(class = "place-owner", owner[1]), nm)
  }

  # ---- Uploading places (R/places.R) --------------------------------------------------------------------------------
  # A dialog takes the files, reads them at once, and shows what each place covers on the grid before anything is
  # kept. "Add these places" saves the set in app/data/places/ for every session; Remove deletes that saved copy (the
  # uploaded file is not kept). Areas that hold a removed place keep their squares.
  pl_x <- reactiveVal(NULL); pl_warn <- reactiveVal(character())
  observeEvent(list(input$pl_add, input$pl_add_data), ignoreInit = TRUE, { req(isTRUE((input$pl_add %||% 0) + (input$pl_add_data %||% 0) > 0)); pl_x(NULL); pl_warn(character())
    showModal(modalDialog(title = "Add places from a file", size = "l", easyClose = TRUE,
      p(class = "small text-muted", "Lobster management zones, closures, lease areas or any other polygons. Each one becomes a named place made of ",
        "the map squares whose centers fall inside it, ready to add to an area in one click and to compare like any other place."),
      fileInput("pl_files", NULL, multiple = TRUE, width = "100%", buttonLabel = "Choose files…", placeholder = "no file chosen",
                accept = c(".zip", ".shp", ".shx", ".dbf", ".prj", ".cpg", ".sbn", ".sbx", ".qix", ".geojson", ".json", ".kml", ".kmz", ".gpkg", ".csv", ".tsv", ".txt")),
      uiOutput("pl_read"),
      footer = tagList(modalButton("Cancel"), actionButton("pl_save", "Add these places", class = "btn-primary")))) })
  observeEvent(input$pl_files, { w <- character()
    x <- tryCatch(withCallingHandlers(read_place_files(input$pl_files),
                                      warning = function(e) { w <<- c(w, conditionMessage(e)); invokeRestart("muffleWarning") }),
                  error = function(e) e)
    pl_warn(w); pl_x(x) })
  output$pl_read <- renderUI({
    x <- pl_x()
    if (is.null(x)) return(div(class = "small",
      tags$ul(class = "mb-0",
        tags$li(tags$b("Shapefile:"), " select its .shp, .shx, .dbf and .prj files together, or upload them as one .zip."),
        tags$li(tags$b("GeoJSON, KML, KMZ or GeoPackage:"), " one file."),
        tags$li(tags$b("CSV of coordinates:"), " columns ", tags$code("name, lon, lat"), " with one row per corner in drawing order ",
                "(an optional ", tags$code("part"), " column splits a place into several polygons); or ", tags$code("name, west, east, south, north"),
                " with one box per row; or ", tags$code("name, wkt"), " with POLYGON text. Decimal degrees, west negative."))))
    if (inherits(x, "error")) return(div(class = "alert alert-danger py-2 small", "Could not read the file: ", conditionMessage(x)))
    cols <- place_name_cols(x); f <- attr(x, "file")
    tagList(
      div(class = "small mb-2", sprintf("%d polygon%s read from %s.", nrow(x), if (nrow(x) == 1) "" else "s", f),
          lapply(pl_warn(), function(w) div(class = "text-warning", w))),
      div(class = "d-flex gap-3 flex-wrap",
        div(style = "flex: 1 1 14rem", textInput("pl_set_name", "Name of this set", width = "100%",
                                                 value = tools::toTitleCase(gsub("[_-]+", " ", tools::file_path_sans_ext(f))))),
        div(style = "flex: 1 1 14rem", selectInput("pl_name_col", "Name each place by", width = "100%",
                                                   choices = c(setNames(cols, cols), "Number them (Place 1, 2, ...)" = ""), selected = cols[1] %||% ""))),
      uiOutput("pl_preview"))
  })
  pl_set <- reactive({ x <- pl_x(); req(inherits(x, "sf"))
    nc <- input$pl_name_col %||% ""
    make_place_set(x, "Places", if (nzchar(nc)) nc, env, OCEAN, id = "preview") })
  output$pl_preview <- renderUI({
    s <- pl_set(); n <- vapply(s$places, function(p) length(p$cells), 0L)
    div(class = "small",
      div(class = "fw-semibold mb-1", sprintf("%d place%s:", length(n), if (length(n) == 1) "" else "s")),
      div(class = "pl-preview", tags$table(class = "table table-sm mb-0", tags$thead(tags$tr(tags$th("Place"), tags$th(class = "num", "Squares"), tags$th(class = "num", "km²"))),
        tags$tbody(lapply(seq_along(n), function(i) tags$tr(class = if (!n[i]) "text-muted",
          tags$td(s$places[[i]]$label), tags$td(class = "num", if (n[i]) n[i] else "none: outside the map"),
          tags$td(class = "num", if (n[i]) fmt(sum(CELL_KM2[s$places[[i]]$cells])) else "")))))),
      if (any(n == 0)) div(class = "text-warning mt-1", "Places outside the map's squares are kept but cannot be marked."))
  })
  observeEvent(input$pl_save, {
    x <- pl_x(); req(inherits(x, "sf")); nm <- trimws(input$pl_set_name %||% ""); if (!nzchar(nm)) nm <- "Places"
    base <- substr(gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", tolower(nm))), 1, 30); if (!nzchar(base)) base <- "places"
    id <- base; i <- 1; while (id %in% vapply(UPL$sets, `[[`, "", "id")) { i <- i + 1; id <- paste0(base, "_", i) }
    nc <- input$pl_name_col %||% ""
    s <- make_place_set(x, nm, if (nzchar(nc)) nc, env, OCEAN, id = id)
    save_place_set(s, data_dir); upl_load(); place_sets(UPL$sets); removeModal()
    showNotification(sprintf("Added %d places from %s as '%s'. They are under Named places, and in the Compare and chart place lists.",
                             length(s$places), s$file, nm), duration = 8)
  })
  observeEvent(input$pl_rm, { id <- input$pl_rm; z <- Filter(function(s) s$id == id, UPL$sets); req(length(z)); z <- z[[1]]
    showModal(modalDialog(title = sprintf("Remove '%s'?", z$name),
      p(sprintf("Its %d places leave the app for everyone using it (the saved copy app/data/places/%s.rds is deleted). Areas already marked with them keep their squares.",
                length(z$places), id)),
      footer = tagList(modalButton("Cancel"), actionButton("pl_rm_ok", "Remove", class = "btn-danger")))) })
  observeEvent(input$pl_rm_ok, { id <- req(input$pl_rm); keys <- names(UPL$places)[startsWith(names(UPL$places), paste0("u.", id, "."))]
    for (k in names(REGION_COL)) if (any(area_places[[k]] %in% keys)) area_places[[k]] <- setdiff(area_places[[k]], keys)
    remove_place_set(id, data_dir); upl_load(); place_sets(UPL$sets); removeModal()
    showNotification("Removed.", duration = 4) })
  # Outlines of uploaded places on the Areas map, with their names, so zone boundaries show while areas are marked.
  observe({ req(ready$map); s <- place_sets()
    m <- leaflet::leafletProxy("map") |> leaflet::clearGroup("places_up")
    if (!isTRUE(input$pl_outlines %||% TRUE)) return()
    for (z in s) for (p in z$places) {
      col <- place_col(p$key)
      lng <- unlist(lapply(p$outline, function(r) c(r[, 1], NA))); lat <- unlist(lapply(p$outline, function(r) c(r[, 2], NA)))
      m <- m |> leaflet::addPolylines(lng, lat, group = "places_up", color = col, weight = 2, opacity = 0.9, dashArray = "5 4",
                                      options = leaflet::pathOptions(interactive = FALSE))
      cc <- place_cells(p$key)
      if (length(cc)) m <- m |> leaflet::addLabelOnlyMarkers(mean(env$lon[cc]), mean(env$lat[cc]), label = p$label, group = "places_up",
        labelOptions = leaflet::labelOptions(noHide = TRUE, textOnly = TRUE, direction = "center",
          style = list("font-size" = "11px", "font-weight" = "600", color = col, "text-shadow" = "0 0 3px #fff, 0 0 3px #fff")))
    }
  })
  output$area_hint <- renderUI({   # only while marking: with Move map the map tip above says what to do
    if (area_tool() == "off") return(NULL)
    k <- area_k(); col <- REGION_COL[[k]]; r <- reactiveValuesToList(regions)
    chip <- span(class = "hint-chip", style = sprintf("background:%s;color:%s", col, ink_on(col)), aname(k))
    nxt <- setdiff(names(REGION_COL)[lengths(r[names(REGION_COL)]) == 0], k)
    body <- switch(area_tool(),
      draw = tagList(tags$b("Drag"), " a box to add squares to ", chip, ". ", tags$b("Click"), " one square to add or remove it.",
                     if (length(r[[k]]) && length(nxt))
                       tags$button(type = "button", class = "btn btn-sm next-area ms-2", style = sprintf("--c:%s", REGION_COL[[nxt[1]]]),
                                   onclick = send("area_pick", sprintf("'%s'", nxt[1])), sprintf("Done: mark area %s next →", nxt[1]))),
      erase = tagList(tags$b("Drag"), " or ", tags$b("click"), " over marked squares to remove them from any area."),
      off = tagList(tags$b("Drag"), " to move the map. Choose an area or ", tags$b("Draw"), " to mark again."))
    div(class = paste("area-hint", paste0("t-", area_tool())), body)
  })

  # ---- Value boxes ----------------------------------------------------------------------------------------------
  region_value <- function(cells, idx, id = input$layer, L = layer(), C = layer_cube()) {
    if (!length(cells)) return(NA_real_)
    finish(L, sum(C$num[cells, idx]), sum(C$den[cells, idx]), min_den(id))
  }
  region_shown <- function(cells) {
    if (isTRUE(layer()$static) && input$mode != "mean") return(NA_real_)   # a static layer has no anomaly or change
    if (!length(cells)) return(NA_real_)
    a <- region_value(cells, idx_a())
    switch(input$mode, mean = a, anom = a - region_value(cells, idx_clim()), change = a - region_value(cells, idx_b()))
  }
  vb_units <- reactive(if (input$mode == "mean") layer()$units else paste("Δ", layer()$units))

  # ---- Hotspots: mark the squares with the highest values of a layer -----------------------------------------------
  # The layer is summed over period 1 in squares of the chosen size (sum(numerator) / sum(denominator), as on the map;
  # mammal rates need the sidebar's least effort). The highest square becomes area A, the next highest that does not
  # touch an area already chosen becomes B, and so on, so two hotspots are never one patch split in two.
  observe({
    ch <- layer_choices(); cur <- isolate(input$hs_layer)
    def <- if (!is.null(cur) && cur %in% unlist(ch)) cur else { u <- as.character(unlist(ch)); d <- u[startsWith(u, "dmr:") & u != "dmr:effort"]; if (length(d)) d[1] else input$layer }
    updateSelectInput(session, "hs_layer", choices = ch, selected = def)
  })
  hs_note <- reactiveVal(NULL)
  observeEvent(input$hs_go, {
    id <- input$hs_layer; req(id %in% names(all_layers()))
    L <- all_layers()[[id]]; C <- cube(id); b <- BLOCKS[[as.character(input$hs_k)]]; n <- as.integer(input$hs_n)
    oc <- which(OCEAN); g <- b$cell_block[oc]; idx <- idx_a()
    num <- rowsum(rowSums(C$num[oc, idx, drop = FALSE]), g)[, 1]; den <- rowsum(rowSums(C$den[oc, idx, drop = FALSE]), g)[, 1]
    v <- finish(L, num, den, min_den(id)); v <- v[is.finite(v)]
    if (identical(L$stat, "sum")) v <- v[v > 0]
    if (!length(v)) { hs_note(div(class = "small text-danger mt-1", "No square has a value in the time window. Widen it, or lower the minimum survey effort.")); return() }
    v <- sort(v, decreasing = TRUE); ids <- as.numeric(names(v)); pick <- integer()
    for (i in seq_along(ids)) {
      near <- any(abs(ids[i] %/% 1000 - ids[pick] %/% 1000) <= 1 & abs(ids[i] %% 1000 - ids[pick] %% 1000) <= 1)
      if (!near) pick <- c(pick, i)
      if (length(pick) == n) break
    }
    reset_areas("Hotspots replaced your areas. ")
    ks <- names(REGION_COL)[seq_along(pick)]
    for (j in seq_along(pick)) { k <- ks[j]
      regions[[k]] <- which(OCEAN & b$cell_block == ids[pick[j]])
      area_names[[k]] <- sprintf("Hotspot %d", j); area_places[[k]] <- character() }
    area_k(ks[1]); updateTextInput(session, "area_name", value = area_names[[ks[1]]])
    hs_note(div(class = "small mt-1", tags$b(sprintf("Marked %s.", paste(ks, collapse = ", "))),
      sprintf(" Highest %s, %s: %s.", L$label, win_text(), paste(sprintf("%s %s", ks, vapply(v[pick], fmt, "", L$units)), collapse = ", ")),
      if (length(pick) < n) sprintf(" Only %d squares that do not touch were found.", length(pick)),
      " Now pick the variables to compare in the settings bar at the top."))
  })
  output$hs_msg <- renderUI(hs_note())
  output$name_label <- renderUI({ k <- area_k(); col <- REGION_COL[[k]]
    tags$label(`for` = "area_name", class = "name-label", style = sprintf("--c:%s; --ink:%s", col, ink_on(col)),
               span(class = "name-k", k), "✎ Name area ", k) })

  # ---- Sightings dots (both maps) -------------------------------------------------------------------------------
  sight_now <- reactive({
    s <- med$sightings[platform %in% input$platform & code %in% species_codes(input$species) & month %in% idx_a()]
    merge(s, med$species[, .(code, name, group)], by = "code", sort = FALSE)
  })
  draw_sightings <- function(map_id) {
    m <- leaflet::leafletProxy(map_id) |> leaflet::clearGroup("sightings") |> leaflet::removeControl("sleg")
    if (!isTRUE(input$show_sightings)) return()
    s <- sight_now(); if (!nrow(s)) return()
    e <- SIGHT_ENV[match(s$sid, SIGHT_ENV$sid)]
    pop <- sprintf("<b>%s</b><br>%s, %s<br>%d animal%s%s<br>%s%s<hr style='margin:4px 0'>SST %s<br>Bottom T %s<br>Depth %s<br><i>Clicked: pinned in Compare sightings (Explore tab)</i><br><span style='color:#666;font-size:0.8em'>Sighting: Maine DMR survey. SST, bottom T: Copernicus GLORYS12. Depth: NOAA ETOPO.</span>",
                   s$name, format(s$date, "%d %b %Y"), s$platform,
                   s$number, ifelse(s$number == 1, "", "s"), ifelse(!is.na(s$calves) & s$calves > 0, sprintf(" (%d calves)", s$calves), ""),
                   ifelse(s$on_effort, "on watch", "off watch"), ifelse(is.na(s$beaufort), "", sprintf(", Beaufort %d", s$beaufort)),
                   fmt(e$sst, "°C"), fmt(e$bt, "°C"), fmt(e$depth, "m"))
    m |> leaflet::addCircleMarkers(s$lon, s$lat, group = "sightings", radius = 2.5 + 1.2 * log2(s$number), layerId = paste0("s_", s$sid),
                                   color = "#222", weight = 0.5, fillColor = unname(GROUP_COL[s$group]), fillOpacity = 0.9, popup = pop) |>
      leaflet::addLegend("topright", colors = unname(GROUP_COL[unique(s$group)]), labels = unique(s$group), layerId = "sleg",
                         title = "Sightings", opacity = 0.9)
  }
  observe({ req(ready$map); draw_sightings("map") })

  # ---- Compare sightings ----------------------------------------------------------------------------------------
  pinned <- reactiveVal(integer())   # sighting ids, in the order clicked
  pin <- function(id) {
    if (is.null(id) || !startsWith(id, "s_")) return()
    sid <- as.integer(sub("s_", "", id)); p <- pinned()
    if (sid %in% p) return()
    pinned(c(p, sid))
    showNotification(sprintf("Sighting %d pinned: see Compare sightings under the Explore map.", length(p) + 1), duration = 3)
  }
  observeEvent(input$map_marker_click, pin(input$map_marker_click$id))
  observeEvent(input$pin_clear, pinned(integer()))
  pin_data <- reactive({
    p <- pinned(); if (!length(p)) return(NULL)
    s <- med$sightings[match(p, sid)]; s <- merge(s, med$species[, .(code, name)], by = "code", sort = FALSE)
    s <- s[match(p, sid)]; s[, pin := seq_len(.N)]
    cbind(s, SIGHT_ENV[match(p, SIGHT_ENV$sid), names(ENV_SHORT), with = FALSE])
  })
  draw_pins <- function(map_id) {   # numbered rings on the pinned dots
    m <- leaflet::leafletProxy(map_id) |> leaflet::clearGroup("pinned")
    d <- pin_data(); if (is.null(d)) return()
    m |> leaflet::addCircleMarkers(d$lon, d$lat, group = "pinned", radius = 11, color = PIN_COL, weight = 2.5, fill = FALSE,
                                   options = leaflet::pathOptions(interactive = FALSE)) |>
      leaflet::addLabelOnlyMarkers(d$lon, d$lat, label = as.character(d$pin), group = "pinned",
        labelOptions = leaflet::labelOptions(noHide = TRUE, textOnly = TRUE, direction = "top", offset = c(0, -10),
          style = list("font-weight" = "bold", "font-size" = "13px", color = PIN_COL, "text-shadow" = "0 0 3px #fff, 0 0 3px #fff")))
  }
  observe({ req(ready$map); draw_pins("map") })
  output$pin_diff <- renderUI({
    d <- pin_data(); if (is.null(d) || nrow(d) < 2) return(p(class = "small", if (is.null(d)) "No sightings pinned yet." else "Pin a second sighting to compare."))
    v <- input$pin_var; u <- env$vars[[v]]$units; a <- d[[v]][1]; b <- d[[v]][2]
    div(class = "alert alert-info py-2 small", HTML(sprintf("<b>%s</b>: sighting 1 (%s, %s) %s; sighting 2 (%s, %s) %s; <b>2 minus 1 = %s</b>.",
      env$vars[[v]]$label, d$name[1], format(d$date[1], "%d %b %Y"), fmt(a, u), d$name[2], format(d$date[2], "%d %b %Y"), fmt(b, u), fmt(b - a, u))))
  })
  # A time series at each pinned sighting: the variable month by month in the sighting's square, from a year before the
  # first sighting to six months after the last, with the sighting marked on its date. The dotted line in the same
  # colour is the square's normal (its mean for each calendar month over every year), so a warm or cold month shows
  # as the gap between the two. A layer with one value per square (depth) is drawn as bars instead.
  output$pin_plot <- plotly::renderPlotly({
    d <- pin_data(); req(d); v <- input$pin_var; V <- env$vars[[v]]
    cols <- rep_len(unname(grDevices::palette.colors(9, "Okabe-Ito"))[c(6, 7, 4, 8, 3, 2, 5)], nrow(d))
    nm <- sprintf("%d. %s, %s", d$pin, d$name, format(d$date, "%d %b %Y"))
    ylab <- paste0(V$label, " (", V$units, ")")
    if (ncol(V$values) == 1)
      return(plotly::plot_ly(x = factor(nm, levels = nm), y = d[[v]], type = "bar", marker = list(color = cols),
                             hovertemplate = paste0("%{y:.3g} ", V$units, "<extra></extra>")) |>
               plotly::layout(xaxis = list(title = ""), yaxis = list(title = ylab), margin = list(t = 10)))
    last <- max(which(colSums(!is.na(V$values)) > 0))   # the field's last month with data
    lo <- max(1, min(d$month) - 12); hi <- max(min(last, max(d$month) + 6), lo); mi <- lo:hi
    p <- plotly::plot_ly()
    for (k in seq_len(nrow(d))) {
      x <- V$values[d$cell[k], ]
      p <- p |> plotly::add_lines(x = MONTHS[mi], y = x[mi], name = nm[k], legendgroup = nm[k], line = list(color = cols[k], width = 2),
                                  hovertemplate = paste0("%{x|%b %Y}: %{y:.3g} ", V$units, "<extra>", d$pin[k], "</extra>"))
      if (isTRUE(input$pin_context)) {
        norm <- tapply(x, M_MON, mean, na.rm = TRUE)[as.character(M_MON[mi])]
        p <- p |> plotly::add_lines(x = MONTHS[mi], y = as.numeric(norm), name = paste0(d$pin[k], ": normal"), legendgroup = nm[k], showlegend = FALSE,
                                    line = list(color = cols[k], width = 1.3, dash = "dot"),
                                    hovertemplate = paste0("normal for %{x|%b}: %{y:.3g} ", V$units, "<extra>", d$pin[k], "</extra>"))
      }
      p <- p |> plotly::add_markers(x = MONTHS[d$month[k]], y = d[[v]][k], name = nm[k], legendgroup = nm[k], showlegend = FALSE,
                                    marker = list(color = cols[k], size = 13, line = list(color = "#fff", width = 2)),
                                    text = as.character(d$pin[k]), hovertemplate = paste0(nm[k], ": %{y:.3g} ", V$units, "<extra>sighting</extra>"))
    }
    p |> plotly::add_annotations(x = MONTHS[d$month], y = d[[v]], text = as.character(d$pin), showarrow = FALSE, yshift = 16,
                                 font = list(size = 12, color = "#1d1b2e")) |>
      plotly::layout(xaxis = list(title = ""), yaxis = list(title = ylab), hovermode = "closest",
                     legend = list(orientation = "h", y = -0.15), margin = list(t = 10))
  })
  output$pin_tbl <- DT::renderDT({
    d <- pin_data(); req(d)
    out <- d[, .(`#` = pin, Species = name, Date = date, Animals = number, Platform = platform, Lat = round(lat, 4), Lon = round(lon, 4))]
    for (k in names(ENV_SHORT)) out[[paste0(ENV_SHORT[[k]], " (", env$vars[[k]]$units, ")")]] <- fmt(d[[k]])
    DT::datatable(out, rownames = FALSE, options = list(dom = "t", pageLength = 50, scrollX = TRUE), class = "compact stripe")
  })

  # ---- Compare: one question, every answer ----------------------------------------------------------------------
  # "Compare <layer> for <places> in <periods>, measured against <reference>." Each place in each period is a row; a
  # pinned sighting is one row in its own month. A row's value is sum(numerator) / sum(denominator) over the place's
  # cells and the period's months (the value-box number). Every row is set against the reference: difference, ratio
  # and % difference, with a summary across all rows, so no operation has to be chosen.
  cmp_things <- reactive({
    r <- reactiveValuesToList(regions); d <- pin_data()
    reg <- setNames(paste0("R:", names(REGION_COL)), sprintf("%s%s", vapply(names(REGION_COL), aname, ""), ifelse(lengths(r[names(REGION_COL)]) > 0, "", " (not marked yet)")))
    sig <- if (is.null(d)) character() else setNames(paste0("S:", d$sid), sprintf("Sighting %d: %s, %s", d$pin, d$name, format(d$date, "%d %b %Y")))
    c(list(Map = c("Whole map" = "whole"), Areas = reg), place_groups(), if (length(sig)) list(`Pinned sightings` = sig))
  })
  cmp_periods <- reactive({
    w <- month_label(mon_sel())
    setNames(c("a", "b", "clim"), c(sprintf("Period 1 (%s, %s)", year_label(input$years), w),
                                    sprintf("Period 2 (%s, %s)", year_label(input$years_b), w),
                                    sprintf("All years (%s)", w)))
  })
  # Choices follow the layer list; Explore's map layer becomes the first variable unless the question already has it.
  observe({
    ch <- layer_choices(); ids <- unlist(ch, use.names = FALSE); lay <- input$layer
    cur <- intersect(isolate(input$cmp_layer), ids)
    sel <- if (!length(cur)) lay else if (lay %in% cur) cur else c(lay, cur[-1])
    updateSelectizeInput(session, "cmp_layer", choices = ch, selected = sel)
  })
  observe({
    th <- cmp_things(); ids <- unlist(th, use.names = FALSE); cur <- isolate(input$cmp_sel)
    marked <- paste0("R:", names(region_list()))
    sel <- if (length(cur) && all(cur %in% ids)) cur else if (length(marked)) marked else "whole"
    updateSelectizeInput(session, "cmp_sel", choices = th, selected = sel)
  })
  observe({ pe <- cmp_periods(); cur <- isolate(input$cmp_per)
    updateSelectizeInput(session, "cmp_per", choices = pe, selected = if (length(cur) && all(cur %in% pe)) cur else "a") })
  cmp_marked_prev <- character()   # areas join the comparison when marked and leave it when cleared
  observeEvent(names(region_list()), {
    marked <- paste0("R:", names(region_list())); cur <- isolate(input$cmp_sel) %||% character()
    new <- setdiff(marked, cmp_marked_prev); gone <- setdiff(cmp_marked_prev, marked); cmp_marked_prev <<- marked
    sel <- union(setdiff(cur, gone), new)
    if (length(new) && identical(cur, "whole")) sel <- c("whole", new)
    if (!length(sel)) sel <- "whole"
    if (!setequal(sel, cur)) updateSelectizeInput(session, "cmp_sel", selected = sel)
  }, ignoreInit = TRUE)

  # One row of the comparison: a layer's value for a place (the whole map, an area or a sighting) in a period, over
  # the period's months or, when the answer is broken down, over one season's or one month's share of them.
  term <- function(id, thing, period, months = NULL, part = "") {
    L <- all_layers()[[id]]; C <- cube(id)
    flat <- unlist(unname(cmp_things())); lab <- names(flat)[match(thing, flat)]
    lab <- sub(" \\(not marked yet\\)", "", lab %||% thing)
    col <- if (startsWith(thing, "R:")) REGION_COL[[sub("R:", "", thing)]] else if (startsWith(thing, "P:")) place_col(sub("P:", "", thing))
           else if (startsWith(thing, "S:")) PIN_COL else "#555555"
    if (startsWith(thing, "S:")) {
      s <- med$sightings[sid == as.integer(sub("S:", "", thing))]
      v <- if (!nrow(s) || is.na(s$cell)) NA_real_ else finish(L, C$num[s$cell, s$month], C$den[s$cell, s$month], 0)
      return(list(key = thing, v = v, label = lab, short = sub(":.*", "", lab), period = format(s$date, "%b %Y"), pkey = "s", col = col,
                  part = "", mon = if (nrow(s)) M_MON[s$month] else NA, cells = integer(), idx = integer(), pidx = integer(), id = id))
    }
    cells <- if (thing == "whole") which(OCEAN) else if (startsWith(thing, "P:")) place_cells(sub("P:", "", thing)) else regions[[sub("R:", "", thing)]]
    pidx <- switch(period, a = idx_a(), b = idx_b(), clim = idx_clim())
    idx <- if (is.null(months)) pidx else pidx[M_MON[pidx] %in% months]
    v <- if (!length(cells) || !length(idx)) NA_real_ else finish(L, sum(C$num[cells, idx]), sum(C$den[cells, idx]), min_den(id))
    list(key = thing, v = v, label = lab, short = if (startsWith(thing, "R:")) sub("R:", "", thing) else lab,
         period = sub(" \\(.*", "", names(cmp_periods())[cmp_periods() == period]), pkey = period, col = col, part = part,
         cells = cells, idx = idx, pidx = pidx, id = id)
  }
  # How the answer is broken down: the whole period, each season, or each month (of the sidebar's months).
  cmp_parts <- reactive({ ms <- mon_sel()
    switch(input$cmp_split %||% "season",
      season = Filter(Negate(is.null), lapply(1:4, function(k) { m <- intersect(SEASONS[[k + 1]], ms)
        if (length(m)) list(name = SEASON_NAMES[k], months = m) })),
      month = lapply(sort(ms), function(m) list(name = month.abb[m], months = m)),
      list(list(name = "", months = NULL))) })
  cmp_rows_for <- function(id) {
    req(id, id %in% names(all_layers())); things <- input$cmp_sel; per <- input$cmp_per
    req(length(things) > 0, length(per) > 0 || all(startsWith(things, "S:")))
    parts <- cmp_parts(); rows <- list()
    for (pt in parts) for (th in things) {
      if (startsWith(th, "S:")) { if (identical(pt, parts[[1]])) rows[[length(rows) + 1]] <- term(id, th, "a") }
      else for (p in per) rows[[length(rows) + 1]] <- term(id, th, p, pt$months, pt$name)
    }
    rows
  }
  row_key <- function(t) paste(t$key, t$pkey, sep = "|")
  row_label <- function(t, many_periods) if (many_periods || t$pkey == "s") sprintf("%s, %s", t$label, t$period) else t$label
  part_label <- function(t) if (nzchar(t$part)) sprintf("%s · ", t$part) else ""
  # ---- Spread and context, so that a result read on its own (in the report) cannot be misread ----------------------
  # A place's extent as latitude and longitude bounds (square edges, not centres).
  ext_text <- function(cells) {
    la <- range(env$lat[cells]) + c(-1, 1) * G$res / 2; lo <- range(env$lon[cells]) + c(-1, 1) * G$res / 2
    ns <- function(x) sprintf("%.2f°%s", abs(x), ifelse(x < 0, "S", "N")); ew <- function(x) sprintf("%.2f°%s", abs(x), ifelse(x < 0, "W", "E"))
    sprintf("%s to %s, %s to %s", ns(la[1]), ns(la[2]), ew(lo[1]), ew(lo[2]))
  }
  # Spread behind one row's value: quantiles of its square-month values (one square in one month), and its value in
  # each year (each season-year when broken down by season), whose range and standard deviation show how much the
  # value moves from year to year.
  year_groups <- function() if (identical(input$cmp_split, "season")) M_SYEAR else M_YEAR
  row_stats <- function(t, L) {
    if (!length(t$cells) || !length(t$idx)) return(NULL)
    C <- cube(t$id); md <- min_den(t$id); g <- year_groups()[t$idx]
    num <- C$num[t$cells, t$idx, drop = FALSE]; den <- C$den[t$cells, t$idx, drop = FALSE]
    sm <- finish(L, num, den, md); sm <- sm[is.finite(sm)]
    yv <- finish(L, rowsum(colSums(num), g)[, 1], rowsum(colSums(den), g)[, 1], md); yv <- yv[is.finite(yv)]
    v <- finish(L, sum(num), sum(den), md); ny <- length(yv)
    half <- if (ny > 1 && is.finite(v)) qt(0.975, ny - 1) * sd(yv) / sqrt(ny) else NA_real_
    list(n = length(sm), q = if (length(sm)) quantile(sm, c(0.1, 0.25, 0.5, 0.75, 0.9), names = FALSE) else rep(NA_real_, 5),
         ny = ny, yr = if (ny) range(yv) else c(NA_real_, NA_real_), ysd = if (ny > 1) sd(yv) else NA_real_, ci = v + c(-1, 1) * half)
  }
  yr_word <- function() if (identical(input$cmp_split, "season")) "season-years" else "years"
  spread_text <- function(t, u) { st <- t$st
    if (is.null(st) || !st$n) return("")
    yrs <- if (identical(input$cmp_split, "season")) "season-years" else "years"
    sprintf(" Median %s; middle 50%% %s to %s, middle 80%% %s to %s (%s square-months).%s", fmt(st$q[3], u), fmt(st$q[2]), fmt(st$q[4], u),
            fmt(st$q[1]), fmt(st$q[5], u), format(st$n, big.mark = ","),
            if (st$ny > 1) sprintf(" Over %d %s the value ranged %s to %s (SD %s).", st$ny, yrs, fmt(st$yr[1]), fmt(st$yr[2], u), fmt(st$ysd, u))
            else if (st$ny == 1) sprintf(" One %s only, so no year-to-year spread.", sub("s$", "", yrs)) else "") }
  # What, when and where, in words: the caption of a comparison in the report.
  cmp_context <- function(r) {
    L <- r$layer; rows <- r$rows; w <- month_label(mon_sel())
    pk <- setdiff(unique(vapply(rows, `[[`, "", "pkey")), "s")
    when <- vapply(pk, function(p) switch(p, a = sprintf("period 1 is %s, %s", year_label(input$years), w),
                                          b = sprintf("period 2 is %s, %s", year_label(input$years_b), w),
                                          clim = sprintf("all years is %s, %s", year_label(range(YEARS)), w)), "")
    seas <- switch(input$cmp_split %||% "season",
      season = "Seasons: winter is December to February (a December counts with the January and February after it), spring March to May, summer June to August, autumn September to November; each season uses only its months that fall in the period, so a period that starts in January or ends in December has partial winters at its ends. ",
      month = "Each month uses only that calendar month of the period's years. ", "")
    keys <- unique(vapply(rows, `[[`, "", "key"))
    where <- vapply(keys, function(k) { t <- rows[[match(k, vapply(rows, `[[`, "", "key"))]]
      if (t$pkey == "s") return(sprintf("%s is the single %s square and month of that sighting", t$label, CELL_TEXT))
      if (!length(t$cells)) return(sprintf("%s is not marked", t$label))
      sprintf("%s is %s %s squares, %s", if (k == "whole") sprintf("Whole map (the %s grid)", REGION_NAME) else t$label,
              format(length(t$cells), big.mark = ","), CELL_TEXT, ext_text(t$cells)) }, "")
    paste0(sprintf("%s (%s). Each value is %s. ", L$label, L$units, value_how(L)),
           if (length(when)) paste0("When: ", paste(when, collapse = "; "), ". ") else "", seas,
           "Where: ", paste(where, collapse = "; "), ". ",
           sprintf("95%% CI: the mean plus or minus t(0.975, n − 1) × SD / √n, where SD is the standard deviation of the place's value in each of its n %s (each %s one sample, since neighbouring squares and months are not independent); no CI with fewer than two. ",
                   yr_word(), sub("s$", "", yr_word())),
           sprintf("Quantiles are of the square-month values (one %s square in one month), so they show the spread across the place and period, not the uncertainty of the mean. ", CELL_TEXT),
           "Within each season or month, each difference is from the first place picked (the reference).")
  }
  # A title that says what, by what, where and when: "Bottom temperature by season: Jordan Basin (A), Whole map; period 1 (2024–2025)".
  cmp_title <- function(r) {
    rows <- r$rows; labs <- unique(vapply(rows, `[[`, "", "label")); pk <- setdiff(unique(vapply(rows, `[[`, "", "pkey")), "s")
    by <- switch(input$cmp_split %||% "season", season = " by season", month = " by month", "")
    pers <- vapply(pk, function(p) switch(p, a = sprintf("period 1 (%s)", year_label(input$years)), b = sprintf("period 2 (%s)", year_label(input$years_b)),
                                          clim = "all years"), "")
    sprintf("%s%s: %s%s", r$layer$label, by, paste(labs, collapse = ", "), if (length(pers)) paste0("; ", paste(pers, collapse = ", ")) else "")
  }
  cmp_result_for <- function(id) {
    rows <- cmp_rows_for(id); L <- all_layers()[[id]]; u <- L$units
    rows <- lapply(rows, function(t) { t$st <- row_stats(t, L); t }); mp <- length(input$cmp_per) > 1
    # Everything picked is compared with everything else. Within each season or month (or the whole period), the
    # reference is the first place picked (in its first period): each other row is given as its difference from it,
    # so the yardstick is the same place in every season. The year-to-year check takes every pair.
    parts <- vapply(rows, `[[`, "", "part"); vals <- vapply(rows, `[[`, 0, "v"); is_ref <- logical(length(rows))
    for (p in unique(parts)) { j <- which(parts == p); jj <- j[is.finite(vals[j])]
      is_ref[if (length(jj)) jj[1] else j[1]] <- TRUE }
    # Each row is measured against the reference in the same season or month (a sighting: the part holding its month).
    ref_of <- function(t) { p <- t$part
      if (t$pkey == "s" && length(unique(parts)) > 1) { pp <- Filter(function(x) t$mon %in% x$months, cmp_parts()); p <- if (length(pp)) pp[[1]]$name else parts[1] }
      j <- which(is_ref & parts == p); if (length(j)) rows[[j[1]]] else rows[[which(is_ref)[1]]] }
    sentence <- function(t) { ref <- ref_of(t); lead <- part_label(t)
      if (!is.finite(t$v)) return(sprintf("%s%s: no value (not marked, no data in that period, or too little survey effort).", lead, row_label(t, mp)))
      if (!is.finite(ref$v)) return(sprintf("%s%s: %s. The reference (%s) has no value, so no difference is given.", lead, row_label(t, mp), fmt(t$v, u), row_label(ref, mp)))
      d <- t$v - ref$v; pc <- if (ref$v != 0) 100 * d / abs(ref$v) else NA
      if (abs(d) < 1e-12) return(sprintf("%s%s: %s, the same as %s.", lead, row_label(t, mp), fmt(t$v, u), row_label(ref, mp)))
      sprintf("%s%s: %s, %s %s than %s (%s)%s.", lead, row_label(t, mp), fmt(t$v, u), fmt(abs(d), u), if (d > 0) "higher" else "lower",
              row_label(ref, mp), fmt(ref$v, u), if (is.finite(pc) && !isTRUE(L$static)) sprintf(", %s%s%%", if (pc > 0) "+" else "−", fmt(abs(pc))) else "")
    }
    others <- rows[!is_ref]; ri <- which(is_ref)[1]; ref <- rows[[ri]]
    ord <- order(match(parts, unique(parts)), !is_ref)   # by season or month, the reference first, then in the order picked
    lines <- vapply(ord, function(k) { t <- rows[[k]]
      n_part <- sum(parts == t$part)
      if (is_ref[k]) sprintf("%s%s: %s%s.", part_label(t), row_label(t, mp), fmt(t$v, u), if (n_part > 1 && is.finite(t$v)) " (the reference)" else "")
      else sentence(t) }, "")
    # For the report: one self-contained line per row, with the mean, its 95% CI, the quantiles and the difference.
    lines_full <- vapply(ord, function(k) { t <- rows[[k]]; st <- t$st; ref <- ref_of(t)
      head <- sprintf("%s%s: ", part_label(t), row_label(t, mp))
      if (!is.finite(t$v)) return(paste0(head, "no value."))
      ci <- if (!is.null(st) && all(is.finite(st$ci))) sprintf(" (95%% CI %s to %s, %d %s)", fmt(st$ci[1]), fmt(st$ci[2], u), st$ny, yr_word())
            else if (!is.null(st)) sprintf(" (no CI: %d %s)", st$ny, sub("s$", "", yr_word())) else ""
      qs <- if (!is.null(st) && st$n) sprintf("; quantiles 10%% %s, 25%% %s, median %s, 75%% %s, 90%% %s (%s square-months)",
                                              fmt(st$q[1]), fmt(st$q[2]), fmt(st$q[3]), fmt(st$q[4]), fmt(st$q[5], u), format(st$n, big.mark = ",")) else ""
      df <- if (is_ref[k] || !is.finite(ref$v)) "" else { d <- t$v - ref$v; pc <- if (ref$v != 0) 100 * d / abs(ref$v) else NA
        sprintf("; %s%s from %s%s", if (d > 0) "+" else if (d < 0) "−" else "", fmt(abs(d), u), row_label(ref, mp),
                if (is.finite(pc) && !isTRUE(L$static)) sprintf(" (%s%s%%)", if (pc > 0) "+" else if (pc < 0) "−" else "", fmt(abs(pc))) else "") }
      sprintf("%smean %s%s%s%s.", head, fmt(t$v, u), ci, qs, df) }, "")
    first <- if (length(others)) others[[1]] else ref; fref <- ref_of(first)
    v <- if (length(others)) first$v - fref$v else ref$v
    x <- vapply(rows, `[[`, 0, "v"); x <- x[is.finite(x)]
    summary <- if (length(x) > 2 && !any(nzchar(parts))) sprintf("Across these %d: mean %s, lowest %s, highest %s, range %s.", length(x), fmt(mean(x), u),
                                          fmt(min(x), u), fmt(max(x), u), fmt(diff(range(x)), u)) else NULL
    list(v = v, units = u, text = fmt(v, u), layer = L, rows = rows, ref = ri, is_ref = is_ref, ref_of = ref_of, lines = lines, summary = summary,
         lines_full = lines_full,
         short = if (!length(others)) ref$short else if (first$pkey != ref$pkey && first$pkey != "s")
                   sprintf("%s (%s) − %s (%s)", first$short, sub("Period ", "P", first$period), ref$short, sub("Period ", "P", ref$period))
                 else sprintf("%s − %s", first$short, ref$short),
         desc = if (length(others)) sprintf("%s, %s", L$label, sub("\\.$", "", lines[1])) else sprintf("%s in %s", L$label, row_label(ref, mp)),
         terms = rows, private = any(startsWith(input$cmp_sel, "S:")) || identical(L$src, "dmr"))
  }
  cmp_results <- reactive({ ids <- cmp_ids(); req(length(ids)); setNames(lapply(ids, cmp_result_for), ids) })
  # The chart, the Periods card's comparison line and the chart's report item use one variable: the one picked above the chart.
  chart_pick <- reactiveVal(NULL)   # the variable picked above the chart, or the one just added
  observeEvent(input$cmp_chart_var, chart_pick(input$cmp_chart_var))
  chart_id <- reactive({ ids <- cmp_ids(); v <- chart_pick(); if (length(v) && v %in% ids) v else ids[1] })
  cmp_result <- reactive(cmp_results()[[chart_id()]])
  answer_ui <- function(r) {
    sp <- switch(input$cmp_split %||% "season", season = " Seasons: winter Dec–Feb, spring Mar–May, summer Jun–Aug, autumn Sep–Nov, each using only its months in the period.",
                 month = " Each month uses only that month of the period's years.", "")
    div(class = "cmp-answer-head2", tags$b(sprintf("%s (%s)", r$layer$label, r$units)),
        span(class = "small text-muted", sp))
  }
  # One row per place (and period) within each season or month: the mean with its 95% CI over years, the quantiles
  # of the square-month values, and the difference from the reference (the first place picked).
  table_ui <- function(r) {
    u <- r$units; mp <- length(input$cmp_per) > 1
    pp <- vapply(r$rows, `[[`, "", "part"); split <- any(nzchar(pp))
    ref1 <- r$rows[[r$ref]]; nref <- row_label(ref1, mp)
    n_col <- 10 + mp
    na <- function(x, uu = NULL) if (is.finite(x)) fmt(x, uu) else "–"
    rowtr <- function(i) { t <- r$rows[[i]]; st <- t$st; is_ref <- r$is_ref[i]; ref <- r$ref_of(t)
      d <- t$v - ref$v; pc <- if (is.finite(ref$v) && ref$v != 0) 100 * d / abs(ref$v) else NA
      q <- if (!is.null(st)) st$q else rep(NA_real_, 5)
      tags$tr(class = if (is_ref) "ref-row",
        tags$td(class = "place", span(class = "dot", style = sprintf("background:%s", t$col)), t$label),
        if (mp) tags$td(t$period),
        tags$td(class = "num mean", na(t$v)),
        tags$td(class = "num ci", if (!is.null(st) && all(is.finite(st$ci))) sprintf("%s to %s", fmt(st$ci[1]), fmt(st$ci[2])) else "–"),
        lapply(q, function(x) tags$td(class = "num q", na(x))),
        tags$td(class = "num n", if (!is.null(st)) sprintf("%d · %s", st$ny, format(st$n, big.mark = ",")) else "–"),
        tags$td(class = "num", if (is_ref) span(class = "ref-tag", "reference") else if (is.finite(d))
          sprintf("%s%s%s", if (d > 0) "+" else if (d < 0) "−" else "", fmt(abs(d)),
                  if (is.finite(pc) && !isTRUE(r$layer$static)) sprintf(" (%s%s%%)", if (pc > 0) "+" else if (pc < 0) "−" else "", fmt(abs(pc))) else "") else "–"))
    }
    body <- unlist(lapply(unique(pp), function(p) { j <- which(pp == p); j <- j[order(!r$is_ref[j])]
      c(if (split) list(tags$tr(class = "grp", tags$td(colspan = n_col, p))), lapply(j, rowtr)) }), recursive = FALSE)
    div(class = "table-responsive",
      tags$table(class = "table table-sm cmp-stats",
        tags$thead(
          tags$tr(tags$th(rowspan = 2, "Place"), if (mp) tags$th(rowspan = 2, "Period"),
                  tags$th(rowspan = 2, class = "num", sprintf("Mean (%s)", u)), tags$th(rowspan = 2, class = "num", "95% CI"),
                  tags$th(colspan = 5, class = "num grp-h", "Quantiles of square-month values"),
                  tags$th(rowspan = 2, class = "num", title = sprintf("%s with data · square-months with data", yr_word()), sprintf("n (%s · sq-mo)", sub("season-", "", yr_word()))),
                  tags$th(rowspan = 2, class = "num", sprintf("Difference from %s", nref))),
          tags$tr(lapply(c("10%", "25%", "50%", "75%", "90%"), function(x) tags$th(class = "num", x)))),
        tags$tbody(body)),
      div(class = "small text-muted cmp-foot",
          sprintf("Mean: pooled over the place's squares and the period's months. 95%% CI: from the spread of the place's value across its %s (t interval; each counts as one sample); – with fewer than two. ", yr_word()),
          sprintf("Quantiles: of the values in each %s square and month, so they describe the spread across the place, not the uncertainty of the mean. ", CELL_TEXT),
          sprintf("Differences are from %s in the same %s.", nref, if (split) tolower(switch(input$cmp_split, season = "season", month = "month")) else "period")))
  }
  # Does the difference hold from year to year? Each year is one sample: the row and its reference are computed for
  # every year (season-years when broken down by season, so a winter runs December to February). Same period: the
  # yearly differences are paired; a 95% interval from the t distribution, and how many years go the same way.
  # Different periods: the two sets of years are compared with Welch's t interval. Squares and months within a year
  # are not counted as separate samples, since neighbors in space and time are not independent.
  sure_res <- function(r) {
    L <- r$layer; u <- r$units; mp <- length(input$cmp_per) > 1
    grp <- if (identical(input$cmp_split, "season")) M_SYEAR else M_YEAR
    yv <- function(t) { if (!length(t$cells) || !length(t$idx)) return(numeric()); C <- cube(t$id); g <- grp[t$idx]
      v <- finish(L, rowsum(colSums(C$num[t$cells, t$idx, drop = FALSE]), g)[, 1], rowsum(colSums(C$den[t$cells, t$idx, drop = FALSE]), g)[, 1], min_den(t$id))
      setNames(v, sort(unique(g)))[is.finite(v)] }
    one <- function(t, ref) { a <- yv(t); b <- yv(ref); lead <- sprintf("%s%s vs %s", part_label(t), row_label(t, mp), row_label(ref, mp))
      if (t$pkey == ref$pkey) {
        yrs <- intersect(names(a), names(b)); d <- a[yrs] - b[yrs]; n <- length(d)
        if (n < 3) return(list(cls = "unclear", txt = sprintf("%s: only %d year%s with data in both, too few to tell.", lead, n, if (n == 1) "" else "s")))
        m <- mean(d); h <- qt(0.975, n - 1) * sd(d) / sqrt(n); k <- sum(sign(d) == sign(m))
        cls <- if (abs(m) > h) (if (k == n) "every" else "holds") else if (k >= 0.75 * n) "mostly" else "unclear"
        list(cls = cls, txt = sprintf("%s: %s in %d of %d years; mean difference %s (95%% interval %s to %s).", lead,
                                      if (m < 0) "lower" else "higher", k, n, fmt(m, u), fmt(m - h), fmt(m + h, u)))
      } else {
        if (length(a) < 2 || length(b) < 2) return(list(cls = "unclear", txt = sprintf("%s: too few years in one of the periods to tell.", lead)))
        tt <- tryCatch(t.test(a, b), error = function(e) NULL); if (is.null(tt)) return(list(cls = "unclear", txt = sprintf("%s: the years do not vary enough to test.", lead)))
        ci <- tt$conf.int; m <- mean(a) - mean(b)
        list(cls = if (ci[1] > 0 || ci[2] < 0) "holds" else "unclear",
             txt = sprintf("%s: years of %s (%d) against years of %s (%d); difference of means %s (95%% interval %s to %s).", lead,
                           t$period, length(a), ref$period, length(b), fmt(m, u), fmt(ci[1]), fmt(ci[2], u)))
      } }
    # Every pair within a season or month (or the whole period), the higher one first: up to 12 pairs.
    rs <- Filter(function(t) length(t$cells) > 0, r$rows); pairs <- list()
    for (p in unique(vapply(rs, `[[`, "", "part"))) { x <- Filter(function(t) t$part == p, rs)
      x <- x[order(-vapply(x, function(t) if (is.finite(t$v)) t$v else -Inf, 0))]
      if (length(x) > 1) for (i in seq_len(length(x) - 1)) for (j in (i + 1):length(x)) pairs[[length(pairs) + 1]] <- list(x[[j]], x[[i]]) }
    if (!length(pairs)) return(NULL)
    more_pairs <- length(pairs) > 12; pairs <- head(pairs, 12)
    list(res = lapply(pairs, function(pr) one(pr[[1]], pr[[2]])), more = more_pairs)
  }
  SURE_BADGE <- c(every = "Holds every year", holds = "Clear difference", mostly = "Same way most years, not clear", unclear = "Not clear")
  sure_ui <- function(r) {
    s <- sure_res(r); if (is.null(s)) return(NULL); res <- s$res; more_pairs <- s$more
    lab <- function(x) SURE_BADGE[[x$cls]]
    div(class = "cmp-sure mt-2",
      div(class = "cmp-answer-head", "Does it hold year to year?"),
      tags$ul(class = "list-unstyled mb-1", lapply(res, function(x) tags$li(span(class = paste("sure-tag", if (x$cls == "every") "holds" else x$cls), lab(x)), " ", x$txt))),
      div(class = "small text-muted", "Each year counts as one sample. A difference is clear when its 95% interval does not include zero; ",
          "with few years the interval is wide. Squares and months within a year are not counted separately, because neighbors are alike.",
          if (more_pairs) " Only the first 12 pairs are shown; pick fewer places or periods to see the rest."))
  }
  output$cmp_chart_var_ui <- renderUI({
    ids <- cmp_ids(); if (length(ids) < 2) return(NULL); AL <- all_layers()
    div(class = "chart-var d-flex align-items-center gap-2", span(class = "panel-label m-0", "Charts show"),
        selectInput("cmp_chart_var", NULL, setNames(ids, vapply(AL[ids], `[[`, "", "label")), selected = isolate(chart_id()), width = "230px"))
  })
  # The answer drawn six ways, picked above the chart: values, dots, differences from the reference, the spread over
  # the squares of each place, the calendar months of each period, and year by year. A broken-down answer puts the
  # seasons or months along the x axis.
  # The charts in Analyze data, drawn in the colour scheme picked at the right of its tab row.
  render_chart <- function(expr, id) { e <- substitute(expr); env <- parent.frame()
    plotly::renderPlotly({
      b <- recolor(eval(e, env), input$chart_pal); if (is.null(b)) return(b)
      b <- retype(if (inherits(b, "plotly") && is.null(b$x$data)) plotly::plotly_build(b) else b, input[[paste0("as_", id)]])
      restyle(b, list(font = input$chart_font, lw = input$chart_lw, ms = input$chart_ms, grid = input$chart_grid, legend = input$chart_legend))
    }) }
  output$cmp_plot <- render_chart({
    r <- cmp_result(); rows <- r$rows; mp <- length(input$cmp_per) > 1; u <- r$units; L <- r$layer; kind <- input$cmp_chart %||% "bars"
    split <- any(nzchar(vapply(rows, `[[`, "", "part")))
    series <- unique(vapply(rows, row_key, ""))   # one trace per place and period
    first_of <- function(k) rows[[match(k, vapply(rows, row_key, ""))]]
    pdash <- c(a = "solid", b = "dash", clim = "dot", s = "solid"); pop <- c(a = 1, b = 0.6, clim = 0.35, s = 1)
    nm <- function(t) row_label(t, mp)
    hv <- function(what) paste0(what, ": %{y:.3g} ", u, "<extra>%{fullData.name}</extra>")
    p <- plotly::plot_ly(); lay <- list(yaxis = list(title = u))
    if (kind %in% c("bars", "diff", "dots")) {
      for (k in series) { rs <- Filter(function(t) row_key(t) == k, rows); t0 <- rs[[1]]
        if (kind == "diff" && all(r$is_ref[vapply(rows, row_key, "") == k])) next
        x <- if (split) vapply(rs, `[[`, "", "part") else rep(if (mp) t0$period else nm(t0), length(rs))
        y <- vapply(rs, function(t) if (kind == "diff") t$v - r$ref_of(t)$v else t$v, 0)
        if (kind == "dots")
          p <- p |> plotly::add_trace(type = "scatter", mode = if (split) "lines+markers" else "markers", x = x, y = y, name = nm(t0),
                                      marker = list(color = t0$col, size = 12, opacity = pop[[t0$pkey]], line = list(color = "#fff", width = 1)),
                                      line = list(color = t0$col, width = 1.5, dash = pdash[[t0$pkey]]), hovertemplate = hv("%{x}"))
        else p <- p |> plotly::add_bars(x = x, y = y, name = nm(t0), hovertemplate = hv("%{x}"),
                                        marker = list(color = if (kind == "diff") ifelse(y < 0, "#2166AC", "#B2182B") else t0$col,
                                                      opacity = pop[[t0$pkey]], line = list(color = t0$col, width = if (kind == "diff") 2 else 0)))
      }
      if (!split && !mp) lay$xaxis <- list(categoryorder = "array", categoryarray = unique(vapply(rows, nm, "")))
      if (split) lay$xaxis <- list(categoryorder = "array", categoryarray = vapply(cmp_parts(), `[[`, "", "name"))
      if (kind == "diff") lay$yaxis <- list(title = paste0("Difference from the reference (", u, ")"), zeroline = TRUE, zerolinewidth = 2)
      lay$barmode <- "group"
    } else if (kind == "spread") {   # every square of the place (at the sidebar's square size) over the row's months
      b <- blk()
      for (t in rows) { if (!length(t$cells) || !length(t$idx)) next
        C <- cube(t$id); g <- b$cell_block[t$cells]
        v <- finish(L, rowsum(rowSums(C$num[t$cells, t$idx, drop = FALSE]), g)[, 1], rowsum(rowSums(C$den[t$cells, t$idx, drop = FALSE]), g)[, 1], min_den(t$id))
        v <- v[is.finite(v)]; if (!length(v)) next
        x <- if (split) rep(t$part, length(v)) else rep(nm(t), length(v))
        p <- p |> plotly::add_trace(type = "box", x = x, y = v, name = nm(t), legendgroup = row_key(t), showlegend = identical(t$part, rows[[1]]$part),
                                    boxpoints = if (length(v) <= 400) "all" else "outliers", jitter = 0.4, pointpos = 0, boxmean = TRUE,
                                    marker = list(color = t$col, size = 4, opacity = 0.6), line = list(color = t$col), fillcolor = paste0(t$col, "33"),
                                    hovertemplate = paste0("%{y:.3g} ", u, "<extra>", nm(t), "</extra>"))
      }
      lay$boxmode <- "group"; lay$yaxis$title <- paste(u, "(one point per square)")
      if (split) lay$xaxis <- list(categoryorder = "array", categoryarray = vapply(cmp_parts(), `[[`, "", "name"))
    } else if (kind == "year_mon") {   # through the year: each calendar month of the period's years
      for (k in series) { t <- first_of(k); if (!length(t$cells)) next; C <- cube(t$id)
        v <- vapply(1:12, function(mo) { i <- t$pidx[M_MON[t$pidx] == mo]
          if (!length(i)) NA_real_ else finish(L, sum(C$num[t$cells, i]), sum(C$den[t$cells, i]), min_den(t$id)) }, 0)
        if (L$stat == "sum") v <- v / vapply(1:12, function(mo) max(1, length(unique(M_YEAR[t$pidx][M_MON[t$pidx] == mo]))), 0)
        p <- p |> plotly::add_trace(type = "scatter", mode = "lines+markers", x = 1:12, y = v, name = nm(t), connectgaps = FALSE,
                                    line = list(color = t$col, width = 2.5, dash = pdash[[t$pkey]]), marker = list(color = t$col, size = 7),
                                    text = month.name, hovertemplate = paste0("%{text}: %{y:.3g} ", u, "<extra>", nm(t), "</extra>"))
      }
      lay$xaxis <- list(tickvals = 1:12, ticktext = month.abb, title = "")
    } else if (kind == "years") {   # year by year: the row's months in each year of its period
      for (t in rows) { if (!length(t$cells) || !length(t$idx)) next; C <- cube(t$id); yrs <- sort(unique(M_YEAR[t$idx]))
        v <- vapply(yrs, function(y) { i <- t$idx[M_YEAR[t$idx] == y]; finish(L, sum(C$num[t$cells, i]), sum(C$den[t$cells, i]), min_den(t$id)) }, 0)
        p <- p |> plotly::add_trace(type = "scatter", mode = "lines+markers", x = yrs, y = v, name = paste0(part_label(t), nm(t)),
                                    line = list(color = t$col, width = 2, dash = if (split) c("solid", "dash", "dot", "dashdot")[(match(t$part, vapply(cmp_parts(), `[[`, "", "name")) - 1) %% 4 + 1] else pdash[[t$pkey]]),
                                    marker = list(color = t$col, size = 7), hovertemplate = paste0("%{x}: %{y:.3g} ", u, "<extra>", part_label(t), nm(t), "</extra>"))
      }
      lay$xaxis <- list(title = "", dtick = 1, tickformat = "d")
    }
    do.call(plotly::layout, c(list(p), lay, list(legend = list(orientation = "h", y = -0.15), margin = list(t = 20))))
  }, "cmp_plot")
  cmp_srcs <- reactive(srcs_of(chart_id(), if (any(startsWith(input$cmp_sel %||% "", "S:"))) "dmr"))

  # ---- Layers & areas: several layers, several areas, with ranges ------------------------------------------------
  # Values are square-months: each square (at the sidebar's square size) in each month, pooled over the cells of the
  # square that fall in the area. "Range over the time window" summarizes the square-months of period 1 (box: 25th to
  # 75th percentile; whiskers: the chosen range; line: median; diamond: the pooled mean that the value boxes show).
  # "Over time" gives, for each month (or year), the median and range across the area's squares; "Seasonal cycle", for
  # each calendar month, the median and range across squares and the years of period 1.
  ml_area_choices <- reactive({
    r <- reactiveValuesToList(regions)
    c(list(Map = c("Whole map" = "whole"), Areas = setNames(paste0("R:", names(REGION_COL)),
      sprintf("%s%s", vapply(names(REGION_COL), aname, ""), ifelse(lengths(r[names(REGION_COL)]) > 0, "", " (not marked yet)")))),
      place_groups())
  })

  # The places picked in the settings bar as groups of squares (pinned sightings are not areas and are left out).
  place_groups_of <- function(a)
    lapply(a, function(x) {
      if (x == "whole") return(list(key = x, name = "Whole map", cells = which(OCEAN), col = "#555555"))
      if (startsWith(x, "P:")) { k <- sub("P:", "", x); return(list(key = x, name = place_label(k), cells = place_cells(k), col = place_col(k))) }
      k <- sub("R:", "", x); list(key = x, name = aname(k), cells = regions[[k]], col = REGION_COL[[k]])
    })
  picked_areas <- reactive({ a <- intersect(input$cmp_sel, unlist(ml_area_choices(), use.names = FALSE))
    a <- a[!startsWith(a, "R:") | lengths(reactiveValuesToList(regions)[sub("R:", "", a)]) > 0]   # marked areas only
    if (length(a)) a else "whole" })
  ml_groups <- reactive(place_groups_of(picked_areas()))
  # Square x month values of a layer within a set of cells, at the current square size.
  sq_month <- function(id, cells) {
    L <- all_layers()[[id]]; C <- cube(id); g <- blk()$cell_block[cells]
    num <- rowsum(C$num[cells, , drop = FALSE], g); den <- rowsum(C$den[cells, , drop = FALSE], g)
    v <- finish(L, num, den, min_den(id))
    if (L$stat == "sum") v[v == 0] <- NA
    list(v = v, num = num, den = den, L = L)
  }
  qrange <- function(x, q) {
    x <- x[is.finite(x)]
    if (!length(x)) return(c(lo = NA, q1 = NA, med = NA, q3 = NA, hi = NA, n = 0))
    v <- stats::quantile(x, c(q, 0.25, 0.5, 0.75, 1 - q), names = FALSE)
    c(lo = v[1], q1 = v[2], med = v[3], q3 = v[4], hi = v[5], n = length(x))
  }
  ml_q <- reactive(as.numeric(input$ml_q %||% "0.1"))
  ml_range_label <- reactive(c("0.25" = "25th–75th percentile", "0.1" = "10th–90th percentile", "0.05" = "5th–95th percentile",
                               "0" = "lowest–highest")[[as.character(input$ml_q %||% "0.1")]])
  ml_stats <- reactive({   # one row per layer x area: pooled mean, quantiles of the square-months of period 1
    ids <- cmp_ids(); req(length(ids) > 0); ids <- intersect(ids, names(all_layers())); req(length(ids) > 0)
    rbindlist(lapply(ids, function(id) rbindlist(lapply(ml_groups(), function(g) {
      if (!length(g$cells)) return(data.table(id = id, area = g$name, col = g$col, mean = NA_real_, lo = NA_real_, q1 = NA_real_,
                                              med = NA_real_, q3 = NA_real_, hi = NA_real_, n = 0))
      m <- sq_month(id, g$cells); i <- idx_a()
      q <- qrange(m$v[, i, drop = FALSE], ml_q())
      data.table(id = id, area = g$name, col = g$col, mean = region_value(g$cells, i, id, m$L, cube(id)),
                 lo = q[["lo"]], q1 = q[["q1"]], med = q[["med"]], q3 = q[["q3"]], hi = q[["hi"]], n = q[["n"]])
    }))))
  })
  # req(length(x)) does not stop on an empty selection (0 counts as a value to req), so emptiness is tested with > 0,
  # and this note is the one place that says what is missing; the chart, table and source line stay blank meanwhile.
  output$ml_note <- renderUI({
    no_layers <- !length(intersect(cmp_ids(), names(all_layers()))); no_areas <- !length(picked_areas())
    if (no_layers || no_areas) return(div(class = "small text-muted mb-1", sprintf("Pick %s above to draw the chart.",
      if (no_layers && no_areas) "at least one layer and the whole map or an area" else if (no_layers) "at least one layer" else "the whole map or an area")))
    g <- ml_groups(); empty <- vapply(g, function(x) !length(x$cells), TRUE)
    if (any(empty)) div(class = "small text-danger mb-1", sprintf("Not marked yet: %s. Mark it on the map above.", paste(vapply(g[empty], `[[`, "", "name"), collapse = ", ")))
  })
  output$ml_plot_ui <- renderUI(if (length(cmp_ids()) && length(picked_areas())) plotly::plotlyOutput("ml_plot", height = sprintf("%dpx", 90 + 230 * max(1, length(cmp_ids())))))
  output$ml_plot <- render_chart({
    ids <- intersect(cmp_ids(), names(all_layers())); req(length(ids) > 0); groups <- ml_groups(); q <- ml_q()
    AL <- all_layers(); view <- "dist"
    panels <- lapply(seq_along(ids), function(j) {
      id <- ids[j]; L <- AL[[id]]; p <- plotly::plot_ly(); first <- j == 1
      ytitle <- sprintf("%s<br>(%s)", L$label, L$units)
      if (view == "dist") {
        st <- ml_stats()[id == ids[j]]
        for (r in seq_len(nrow(st))) { x <- st[r]
          if (!is.finite(x$med)) next
          p <- p |> plotly::add_trace(type = "box", x = I(x$area), q1 = I(x$q1), median = I(x$med), q3 = I(x$q3), lowerfence = I(x$lo),
                                      upperfence = I(x$hi), mean = I(x$mean), boxmean = TRUE, name = x$area, legendgroup = x$area, showlegend = first,
                                      marker = list(color = x$col), line = list(color = x$col), fillcolor = paste0(x$col, "55"),
                                      hoverinfo = "y")
        }
        p <- p |> plotly::layout(yaxis = list(title = ytitle, type = if (isTRUE(L$log)) "log" else "linear"),
                                 xaxis = list(categoryorder = "array", categoryarray = vapply(groups, `[[`, "", "name")))
      } else {
        for (g in groups) {
          if (!length(g$cells)) next
          m <- sq_month(id, g$cells)
          d <- if (view == "time" && identical(input$ml_step, "season")) {
            keep <- M_MON %in% mon_sel(); key <- M_SYEAR * 10 + M_SEAS; ks <- sort(unique(key[keep]))
            nm <- sapply(ks, function(k) rowSums(m$num[, key == k & keep, drop = FALSE]))
            dn <- sapply(ks, function(k) rowSums(m$den[, key == k & keep, drop = FALSE]))
            v <- finish(L, nm, dn, min_den(id)); if (L$stat == "sum") v[v == 0] <- NA
            as.data.table(t(apply(matrix(v, ncol = length(ks)), 2, qrange, q = q)))[, t := season_date(ks %/% 10, ks %% 10)]
          } else if (view == "time") {
            v <- m$v; v[, !(M_MON %in% mon_sel())] <- NA
            as.data.table(t(apply(v, 2, qrange, q = q)))[, t := MONTHS]
          } else {
            yr <- M_YEAR >= input$years[1] & M_YEAR <= input$years[2]
            as.data.table(t(sapply(1:12, function(mo) qrange(m$v[, yr & M_MON == mo, drop = FALSE], q))))[, t := 1:12]
          }
          d[n == 0, c("lo", "med", "hi") := NA]
          p <- p |>
            plotly::add_ribbons(data = d, x = ~t, ymin = ~lo, ymax = ~hi, name = paste(g$name, "range"), legendgroup = g$name,
                                showlegend = FALSE, line = list(width = 0), fillcolor = paste0(g$col, "33"), hoverinfo = "skip") |>
            plotly::add_lines(data = d, x = ~t, y = ~med, name = g$name, legendgroup = g$name, showlegend = first,
                              line = list(color = g$col, width = 2), connectgaps = FALSE,
                              hovertemplate = paste0("median %{y:.3g} ", L$units, "<extra>", g$name, "</extra>"))
        }
        p <- p |> plotly::layout(yaxis = list(title = ytitle, type = if (isTRUE(L$log)) "log" else "linear"),
                                 xaxis = if (view == "season") list(tickvals = 1:12, ticktext = month.abb) else list())
      }
      p
    })
    plotly::subplot(panels, nrows = length(panels), shareX = TRUE, titleY = TRUE, margin = 0.04) |>
      plotly::layout(legend = list(orientation = "h", y = 1.02, yanchor = "bottom", x = 0), margin = list(t = 30, l = 70),
                     boxmode = "group")
  }, "ml_plot")
  output$ml_tbl <- renderUI({
    st <- ml_stats(); req(nrow(st) > 0); AL <- all_layers()
    rows <- lapply(seq_len(nrow(st)), function(r) { x <- st[r]; u <- AL[[x$id]]$units
      tags$tr(tags$td(AL[[x$id]]$label, div(class = "text-muted", style = "font-size:.8em", value_short(AL[[x$id]]))), tags$td(span(class = "dot", style = sprintf("background:%s", x$col)), x$area),
              tags$td(fmt(x$mean, u)), tags$td(fmt(x$med, u)), tags$td(sprintf("%s to %s", fmt(x$lo), fmt(x$hi, u))),
              tags$td(sprintf("%s to %s", fmt(x$q1), fmt(x$q3, u))), tags$td(format(x$n, big.mark = ","))) })
    div(class = "mt-2", tags$table(class = "table table-sm small ml-tbl mb-1",
      tags$thead(tags$tr(lapply(c("Layer", "Area", "Value for the area", "Typical square-month (median)", paste("Square-months,", ml_range_label()), "Middle 50% of square-months", "Square-months with data"), tags$th))),
      tags$tbody(rows)),
      div(class = "small text-muted", sprintf("Period 1 (%s). Value for the area: all its data pooled over space and time, the mean of every value for averaged layers and the total for counts and effort (as in Periods → values in each area). The other columns spread the area into square-months, one %s square in one month, and describe them: their median, range and middle half.",
                                              win_text(), names(BLOCK_SIZES)[BLOCK_SIZES == blk()$k] %||% "map")))
  })
  output$src_ml <- renderUI({ ids <- intersect(cmp_ids(), names(all_layers())); req(length(ids) > 0); src_line(all_layers()[ids]) })

  # ---- Report ---------------------------------------------------------------------------------------------------
  # Items: list(id, kind = "chart" | "result", title, caption, img (PNG data URL, charts only), note, srcs, private).
  report <- reactiveVal(list())
  rep_seq <- 0
  srcs_of <- function(ids, extra = NULL) unique(c(vapply(all_layers()[intersect(ids, names(all_layers()))], function(l) l$src %||% "user", ""), extra))
  private_text <- function(keys) {   # "Maine DMR surveys, Acoustic detections": the private sources among keys
    k <- keys[vapply(keys, function(k) identical(k, "dmr") || isTRUE(src_info(k)$private), TRUE)]
    paste(unique(vapply(k, function(x) src_info(x)$short %||% x, "")), collapse = ", ") }
  is_private <- function(keys) any(vapply(keys, function(k) identical(k, "dmr") || isTRUE(src_info(k)$private), TRUE))
  area_names_txt <- function(g) paste(vapply(g, `[[`, "", "name"), collapse = ", ")
  # What a chart shows, in words, from the settings it was drawn with.
  chart_context <- function(plot) {
    L <- layer(); per <- sprintf("Period 1: %s", win_text())
    switch(plot,
      ts_plot = list(title = sprintf("%s over time", L$label),
                     caption = sprintf("%s (%s), %s, in %s. %s.%s", L$label, L$units, if (input$ts_step == "season") "season by season (selected months of each season pooled)" else "month by month",
                                       area_names_txt(series_groups()), per, if (isTRUE(input$ts_anom)) " Shown as anomalies from each area's mean for the calendar month." else ""),
                     srcs = srcs_of(input$layer)),
      season_plot = list(title = sprintf("Seasonal cycle of %s", tolower(L$label)),
                         caption = sprintf("Mean %s (%s) for each calendar month over %s, ± 1 SD between years, in %s.", tolower(L$label), L$units,
                                           year_label(input$years), area_names_txt(series_groups())), srcs = srcs_of(input$layer)),
      rel_plot = { AL <- all_layers()
        list(title = sprintf("%s against %s", AL[[input$rel_y]]$label, AL[[input$rel_x]]$label),
             caption = sprintf("%s (%s) against %s (%s): %s, square-months of %s, %s.", AL[[input$rel_y]]$label, AL[[input$rel_y]]$units,
                               AL[[input$rel_x]]$label, AL[[input$rel_x]]$units,
                               if (input$rel_kind == "bin") sprintf("%s bins of x", input$rel_bins) else "every square and month",
                               win_text(), if (length(region_list())) "inside the marked areas" else "whole map"),
             srcs = srcs_of(c(input$rel_x, input$rel_y))) },
      cmp_plot = { r <- cmp_result()
        list(title = cmp_title(r), lines = c(r$lines_full, r$summary), caption = cmp_context(r), srcs = cmp_srcs()) },
      ml_plot = { ids <- intersect(cmp_ids(), names(all_layers())); AL <- all_layers()
        list(title = sprintf("%s by area", paste(vapply(AL[ids], `[[`, "", "label"), collapse = ", ")),
             caption = sprintf("%s in %s. %s. Values are square-months at %s; %s.", paste(vapply(AL[ids], function(l) sprintf("%s (%s)", l$label, l$units), ""), collapse = "; "),
                               area_names_txt(ml_groups()), per, names(BLOCK_SIZES)[BLOCK_SIZES == blk()$k] %||% "",
                               switch("dist", dist = switch(input$as_ml_plot %||% "box",
                                        mean_bars = "bars are the pooled mean",
                                        median_points = "points are the median, error bars the 25th–75th percentile",
                                        sprintf("boxes span the 25th–75th percentile, whiskers the %s, the line is the median and the diamond the pooled mean", ml_range_label())),
                                      time = sprintf("lines are the median across squares, bands the %s, %s", ml_range_label(), if (identical(input$ml_step, "season")) "season by season" else "by month"),
                                      season = sprintf("lines are the median for each calendar month across squares and years, bands the %s", ml_range_label()))),
             srcs = srcs_of(ids)) },
      sq_plot = { cells <- sq_cells()
        list(title = sprintf("%s at %s", L$label, ll_text(mean(env$lat[cells]), mean(env$lon[cells]))),
             caption = sprintf("Monthly %s (%s) in one square; months in the time window (%s) highlighted.", tolower(L$label), L$units, win_text()),
             srcs = srcs_of(input$layer)) },
      pin_plot = { V <- env$vars[[input$pin_var]]
        list(title = sprintf("%s at pinned sightings", V$label),
             caption = sprintf("%s (%s), month by month in the %s square of each pinned Maine DMR sighting, from a year before the first sighting to six months after the last; each sighting is marked on its date%s.", V$label, V$units, CELL_TEXT,
                               if (isTRUE(input$pin_context)) sprintf("; dotted: the square's normal, its mean for each calendar month over %s", year_label(range(YEARS))) else ""),
             srcs = c(ENV_SRC[[input$pin_var]], "dmr")) },
      NULL)
  }
  add_item <- function(item) {
    rep_seq <<- rep_seq + 1
    item$id <- paste0("r", rep_seq); item$note <- ""; item$private <- is_private(item$srcs)
    report(c(report(), list(item)))
    showNotification(span(tags$b("Added to the report: "), item$title, ". ", actionLink("rep_go", "Open the Report tab")), duration = 4)
  }
  observeEvent(input$report_add, {
    e <- input$report_add
    if (!is.character(e$img) || !grepl("^data:image/png;base64,[A-Za-z0-9+/=]+$", e$img) || nchar(e$img) > 12e6) {
      showNotification("That chart could not be captured.", type = "error"); return()
    }
    ctx <- tryCatch(chart_context(e$plot), error = function(err) NULL)
    if (is.null(ctx)) { showNotification("Draw the chart first, then add it.", type = "warning"); return() }
    code <- if (is.character(e$fig) && nchar(e$fig) < 2e7)
      tryCatch(plot_code(e$fig, ctx$title, ctx$caption, paste(vapply(ctx$srcs, function(k) src_info(k)$short, ""), collapse = "; ")),
               error = function(err) NULL)
    code_gg <- if (!is.null(code)) tryCatch(plot_code_gg(e$fig, ctx$title, ctx$caption, paste(vapply(ctx$srcs, function(k) src_info(k)$short, ""), collapse = "; ")),
                                            error = function(err) NULL)
    add_item(c(ctx, list(kind = "chart", img = e$img, code = code, code_gg = code_gg)))
  })
  observeEvent(input$cmp_report, {   # one report item per variable in the question
    for (id in names(cmp_results())) { r <- cmp_results()[[id]]; sr <- sure_res(r)
      add_item(list(kind = "result", title = cmp_title(r), caption = cmp_context(r),
                    lines = c(r$lines_full, r$summary,
                              if (!is.null(sr)) sprintf("Year to year, %s: %s", tolower(vapply(sr$res, function(x) SURE_BADGE[[x$cls]], "")), vapply(sr$res, `[[`, "", "txt"))),
                    srcs = srcs_of(id, if (any(startsWith(input$cmp_sel %||% "", "S:"))) "dmr"))) }
  })
  observeEvent(input$rep_go, bslib::nav_select("nav", "Report"))
  observeEvent(input$rep_note, { e <- input$rep_note; it <- report()
    i <- which(vapply(it, `[[`, "", "id") == e$id); if (length(i)) { it[[i]]$note <- substr(as.character(e$text), 1, 5000); report(it) } })
  observeEvent(input$rep_move, { e <- input$rep_move; it <- report(); ids <- vapply(it, `[[`, "", "id"); i <- which(ids == e$id)
    if (!length(i)) return()
    if (e$dir == "del") { report(it[-i]); return() }
    j <- i + if (e$dir == "up") -1 else 1
    if (j >= 1 && j <= length(it)) { it[c(i, j)] <- it[c(j, i)]; report(it) } })
  rep_undo <- reactiveVal(NULL)
  observeEvent(input$rep_clear, { if (!length(report())) return()
    rep_undo(report()); report(list())
    showNotification(id = "rep_clear_note", duration = 8, span("Report cleared. ", actionLink("rep_undo", "Undo", style = "font-weight:600"))) })
  observeEvent(input$rep_undo, { req(rep_undo()); report(rep_undo()); rep_undo(NULL); removeNotification("rep_clear_note") })
  observe(session$sendCustomMessage("rep_empty", length(report()) == 0))   # the download buttons do nothing while empty
  output$rep_n <- renderText({ n <- length(report()); if (n) n else "" })

  output$rep_items <- renderUI({
    it <- report()
    if (!length(it)) return(div(class = "rep-empty", tags$b("Nothing in the report yet."), br(),
      "Use ", tags$b("＋ Add chart to report"), " under any chart (Explore and Compare), or ", tags$b("＋ Add result to report"),
      " next to a comparison."))
    tagList(lapply(seq_along(it), function(i) { x <- it[[i]]
      btn <- function(dir, lab, tip) tags$button(type = "button", class = "btn btn-sm btn-light", title = tip,
                                                 onclick = send("rep_move", sprintf("{id: '%s', dir: '%s'}", x$id, dir)), lab)
      bslib::card(class = "rep-item",
        bslib::card_header(class = "d-flex justify-content-between align-items-center gap-2",
          span(span(class = "rep-no", i), x$title),
          div(class = "d-flex gap-1", btn("up", "↑", "Move up"), btn("down", "↓", "Move down"), btn("del", "✕", "Remove"))),
        if (identical(x$kind, "chart")) tags$img(src = x$img, class = "rep-img", alt = x$title),
        if (!is.null(x$code)) tags$details(class = "rep-code", tags$summary("R code for this figure (plotly)"), tags$pre(x$code)),
        if (!is.null(x$code_gg)) tags$details(class = "rep-code", tags$summary("R code for this figure (ggplot2)"), tags$pre(x$code_gg)),
        if (length(x$lines)) tags$ul(class = "rep-lines", lapply(x$lines, tags$li)),
        p(class = "small mb-1", x$caption),
        div(class = "small mb-2", span(class = "text-muted me-1", "Data:"), lapply(x$srcs, function(k) span(class = "me-1", src_badge(k))),
            if (isTRUE(x$private)) span(class = "text-danger ms-1", sprintf("Private: contains %s; do not distribute.", private_text(x$srcs)))),
        tags$textarea(class = "form-control form-control-sm rep-note", rows = 2, placeholder = "Add a note or interpretation (optional)",
                      onchange = sprintf("Shiny.setInputValue('rep_note', {id: '%s', text: this.value}, {priority: 'event'})", x$id), x$note))
    }))
  })

  # The report as one self-contained HTML file: pictures embedded, no data, no scripts.
  report_html <- function() {
    it <- report(); esc <- htmltools::htmlEscape
    keys <- unique(unlist(lapply(it, `[[`, "srcs")))
    keys <- keys[nzchar(keys)]; private <- is_private(keys)
    by <- trimws(input$rep_author %||% "")
    head <- sprintf("<h1>%s</h1><p class='by'>%s%s.%s</p>", esc(input$rep_title %||% "Report"), if (nzchar(by)) paste0(esc(by), ". ") else "",
                    format(Sys.Date(), "%Y-%m-%d"),
                    if (private) sprintf(" <span class='priv'>Private: contains %s; not for publication or distribution.</span>", esc(private_text(keys))) else "")
    intro <- if (nzchar(trimws(input$rep_intro %||% ""))) sprintf("<p>%s</p>", gsub("\n", "<br>", esc(input$rep_intro))) else ""
    body <- paste(vapply(seq_along(it), function(i) { x <- it[[i]]
      sprintf("<section><h2>%d. %s</h2>%s%s%s<p class='cap'>%s</p>%s<p class='src'>Data: %s</p></section>", i, esc(x$title),
              if (identical(x$kind, "chart")) sprintf("<img src='%s' alt='%s'>", x$img, esc(x$title)) else "",
              if (!isFALSE(input$rep_code) && !is.null(x$code)) paste0(sprintf("<details><summary>R code for this figure (plotly)</summary><pre>%s</pre></details>", esc(x$code)),
                if (!is.null(x$code_gg)) sprintf("<details><summary>R code for this figure (ggplot2)</summary><pre>%s</pre></details>", esc(x$code_gg)) else "") else "",
              if (length(x$lines)) sprintf("<ul>%s</ul>", paste(sprintf("<li>%s</li>", esc(x$lines)), collapse = "")) else "",
              esc(x$caption), if (nzchar(x$note)) sprintf("<p class='note'>%s</p>", gsub("\n", "<br>", esc(x$note))) else "",
              esc(paste(vapply(x$srcs, function(k) src_info(k)$short, ""), collapse = "; ")))
    }, ""), collapse = "\n")
    src_rows <- paste(vapply(keys, function(k) { S <- src_info(k)
      sprintf("<li><b>%s</b>: %s. %s%s. %s, %s. Use: %s.</li>", esc(S$short), esc(S$provider), esc(S$what),
              if (nzchar(S$product %||% "")) paste0(" (", esc(S$product), ")") else "", esc(S$res), esc(S$dates), esc(S$use)) }, ""), collapse = "")
    dm <- if (any(keys %in% c("glorys", "globcolour", "cwind", "etopo")))
      sprintf("<p class='src'>Ocean layers fetched with the datamatch R package (C. H. Ross): <a href='%s'>%s</a>.</p>", DATAMATCH$home, DATAMATCH$home) else ""
    css <- "body{font-family:-apple-system,'Segoe UI',Roboto,Helvetica,Arial,sans-serif;color:#1d1b2e;max-width:900px;margin:2rem auto;padding:0 1rem;line-height:1.45}
            h1{color:#440154;margin-bottom:.2rem}h2{font-size:1.1rem;color:#46337E;margin-top:1.8rem}.by{color:#6b6880;margin-top:0}
            .priv{color:#B3261E;font-weight:600}img{max-width:100%;border:1px solid #ececf2;border-radius:6px}
            .cap{font-size:.92rem}.note{background:#f4f4f8;border-left:3px solid #277F8E;padding:.4rem .7rem;font-size:.92rem}
            .src{font-size:.8rem;color:#6b6880}details{margin:.4rem 0;font-size:.85rem}summary{color:#365C8D;cursor:pointer}
            pre{background:#f4f4f8;padding:.6rem;border-radius:6px;overflow-x:auto;font-size:.75rem;max-height:30rem}section{page-break-inside:avoid}footer{margin-top:2rem;border-top:1px solid #ececf2;font-size:.85rem}
            @media print{body{margin:0}}"
    sprintf("<!DOCTYPE html><html><head><meta charset='utf-8'><title>%s</title><style>%s</style></head><body>%s%s%s%s<footer><h2>Data sources</h2><ul>%s</ul>%s<p class='src'>Made with the Sea Data Explorer.</p></footer></body></html>",
            esc(input$rep_title %||% "Report"), css, head, intro, body, "", src_rows, dm)
  }
  output$rep_dl <- downloadHandler(
    filename = function() rep_file(".html"),
    content = function(file) writeLines(report_html(), file, useBytes = TRUE))
  # The same report as a Word document (officer): title, byline, introduction, then each item with its picture,
  # results, caption, note and sources, then the data sources. Pictures are the PNGs taken in the browser.
  png_size <- function(raw) {   # width and height in pixels, from the PNG header
    b <- as.integer(raw[17:24]); c(w = sum(b[1:4] * 256^(3:0)), h = sum(b[5:8] * 256^(3:0)))
  }
  report_docx <- function(file) {
    it <- report(); keys <- unique(unlist(lapply(it, `[[`, "srcs"))); private <- is_private(keys)
    d <- officer::read_docx()
    d <- officer::body_add_par(d, input$rep_title %||% "Report", style = "heading 1")
    by <- trimws(input$rep_author %||% "")
    d <- officer::body_add_fpar(d, officer::fpar(officer::ftext(sprintf("%s%s.", if (nzchar(by)) paste0(by, ". ") else "", format(Sys.Date(), "%Y-%m-%d")),
                                                                officer::fp_text(italic = TRUE, color = "#6b6880")),
      if (private) officer::ftext(sprintf(" Private: contains %s; not for publication or distribution.", private_text(keys)),
                                  officer::fp_text(bold = TRUE, color = "#B3261E"))))
    if (nzchar(trimws(input$rep_intro %||% ""))) d <- officer::body_add_par(d, input$rep_intro, style = "Normal")
    for (i in seq_along(it)) { x <- it[[i]]
      d <- officer::body_add_par(d, sprintf("%d. %s", i, x$title), style = "heading 2")
      if (identical(x$kind, "chart")) {
        raw <- base64enc::base64decode(sub("^data:image/png;base64,", "", x$img))
        f <- tempfile(fileext = ".png"); writeBin(raw, f); sz <- png_size(raw)
        d <- officer::body_add_img(d, f, width = 6.3, height = 6.3 * sz[["h"]] / sz[["w"]])
      }
      for (l in x$lines) d <- officer::body_add_par(d, l, style = "Normal")
      d <- officer::body_add_par(d, x$caption, style = "Normal")
      if (nzchar(x$note)) d <- officer::body_add_fpar(d, officer::fpar(officer::ftext(x$note, officer::fp_text(italic = TRUE))))
      d <- officer::body_add_fpar(d, officer::fpar(officer::ftext(paste("Data:", paste(vapply(x$srcs, function(k) src_info(k)$short, ""), collapse = "; ")),
                                                                  officer::fp_text(font.size = 9, color = "#6b6880"))))
    }
    codes <- Filter(function(i) !is.null(it[[i]]$code), seq_along(it))
    if (!isFALSE(input$rep_code) && length(codes)) {
      d <- officer::body_add_par(d, "Plotting code", style = "heading 2")
      d <- officer::body_add_par(d, "Each figure as R scripts that redraw it, with the plotly package and with ggplot2; the values are in the scripts.", style = "Normal")
      for (i in codes) for (v in c("plotly", "ggplot2")) { cd <- if (v == "plotly") it[[i]]$code else it[[i]]$code_gg
        if (is.null(cd)) next
        d <- officer::body_add_par(d, sprintf("Figure %d (%s). %s", i, v, it[[i]]$title), style = "heading 3")
        for (l in strsplit(cd, "\n")[[1]])
          d <- officer::body_add_fpar(d, officer::fpar(officer::ftext(l, officer::fp_text(font.family = "Courier New", font.size = 7)))) }
    }
    d <- officer::body_add_par(d, "Data sources", style = "heading 2")
    for (k in keys) { S <- src_info(k)
      d <- officer::body_add_par(d, sprintf("%s: %s. %s%s. %s, %s. Use: %s.", S$short, S$provider, S$what,
                                            if (nzchar(S$product %||% "")) paste0(" (", S$product, ")") else "", S$res, S$dates, S$use), style = "Normal") }
    if (any(keys %in% c("glorys", "globcolour", "cwind", "etopo")))
      d <- officer::body_add_par(d, paste("Ocean layers fetched with the datamatch R package (C. H. Ross):", DATAMATCH$home), style = "Normal")
    print(d, target = file)
  }
  # "</> Plotting code": the chart's code in a window, without adding it to the report; copy or download it there.
  code_now <- reactiveVal(""); code_gg_now <- reactiveVal("")
  observeEvent(input$code_preview, {
    e <- input$code_preview
    ctx <- tryCatch(chart_context(e$plot), error = function(err) { message("chart_context(", e$plot, "): ", conditionMessage(err)); NULL })
    if (is.null(ctx) || !is.character(e$fig) || !nzchar(e$fig)) { showNotification("Draw the chart first.", type = "warning"); return() }
    code <- tryCatch(plot_code(e$fig, ctx$title, ctx$caption, paste(vapply(ctx$srcs, function(k) src_info(k)$short, ""), collapse = "; ")),
                     error = function(err) { message("plot_code: ", conditionMessage(err)); NULL })
    if (is.null(code)) { showNotification("The code for this chart could not be written.", type = "error"); return() }
    code_gg <- tryCatch(plot_code_gg(e$fig, ctx$title, ctx$caption, paste(vapply(ctx$srcs, function(k) src_info(k)$short, ""), collapse = "; ")),
                        error = function(err) { message("plot_code_gg: ", conditionMessage(err)); NULL })
    code_now(code); code_gg_now(code_gg %||% "# This chart could not be written as ggplot2 code.")
    showModal(modalDialog(title = paste("Plotting code (R):", ctx$title), size = "l", easyClose = TRUE,
      p(class = "small text-muted", "Redraws the chart as it is drawn now (colours, plot type, style), with ggplot2 or with the plotly package; the plotted values are in the script.",
        if (isTRUE(is_private(ctx$srcs))) span(class = "text-danger", sprintf(" Private: contains %s; do not distribute.", private_text(ctx$srcs)))),
      bslib::navset_tab(id = "code_kind",
        bslib::nav_panel("ggplot2", value = "gg", tags$pre(id = "code-preview-gg", class = "code-preview", code_gg_now()),
          div(class = "d-flex gap-2", tags$button(type = "button", class = "btn btn-sm btn-outline-primary", onclick = "navigator.clipboard.writeText(document.getElementById('code-preview-gg').textContent); this.textContent = '✓ Copied';", "Copy"),
              downloadButton("code_gg_dl", "Download ggplot2 code (.R)", class = "btn-sm btn-outline-primary"))),
        bslib::nav_panel("plotly", value = "plotly", tags$pre(id = "code-preview", class = "code-preview", code),
          div(class = "d-flex gap-2", tags$button(type = "button", class = "btn btn-sm btn-outline-primary", onclick = "navigator.clipboard.writeText(document.getElementById('code-preview').textContent); this.textContent = '✓ Copied';", "Copy"),
              downloadButton("code_one_dl", "Download plotly code (.R)", class = "btn-sm btn-outline-primary")))),
      footer = modalButton("Close")))
  })
  output$code_gg_dl <- downloadHandler(filename = function() paste0("figure-ggplot2-", format(Sys.Date(), "%Y%m%d"), ".R"),
                                       content = function(file) writeLines(code_gg_now(), file, useBytes = TRUE))
  output$code_one_dl <- downloadHandler(filename = function() paste0("figure-", format(Sys.Date(), "%Y%m%d"), ".R"),
                                        content = function(file) writeLines(code_now(), file, useBytes = TRUE))
  for (o in c("code_gg_dl", "code_one_dl")) outputOptions(output, o, suspendWhenHidden = FALSE)   # they live in a window
  output$rep_code_dl <- downloadHandler(   # every figure's plotting code in one R script
    filename = function() rep_file(".R"),
    content = function(file) { it <- report()
      parts <- unlist(lapply(seq_along(it), function(i) if (!is.null(it[[i]]$code))
        c(sprintf("# ---- Figure %d, plotly %s", i, strrep("-", 80)), it[[i]]$code, "",
          if (!is.null(it[[i]]$code_gg)) c(sprintf("# ---- Figure %d, ggplot2 %s", i, strrep("-", 80)), it[[i]]$code_gg, ""))))
      writeLines(if (length(parts)) parts else "# The report has no charts.", file, useBytes = TRUE) })
  output$rep_docx <- downloadHandler(
    filename = function() rep_file(".docx"),
    content = function(file) report_docx(file))
  # Save both report files to a cloud folder, a folder on this computer, or a server (SFTP). The choice is kept for
  # the next visit (prefs.rds in the app's data folder).
  rep_file <- function(ext) paste0(gsub("[^A-Za-z0-9]+", "-", trimws(input$rep_title %||% "report")), "-", format(Sys.Date(), "%Y%m%d"), ext)
  session$onFlushed(function() { p <- prefs()
    if (!is.null(p$rep_dest)) updateSelectInput(session, "rep_dest", selected = p$rep_dest)
    if (!is.null(p$rep_dest_path)) updateTextInput(session, "rep_dest_path", value = p$rep_dest_path)
    if (!is.null(p$rep_host)) updateTextInput(session, "rep_host", value = p$rep_host) })
  observeEvent(input$rep_save, {
    msg <- function(cls, ...) output$rep_save_msg <- renderUI(div(class = paste("alert py-2 small mt-2", cls), ...))
    if (!length(report())) return(msg("alert-warning", "The report is empty: add charts or results first."))
    dest <- input$rep_dest; sub <- trimws(input$rep_dest_path %||% "")
    tmp <- file.path(tempfile("report"), c(rep_file(".html"), rep_file(".docx"))); dir.create(dirname(tmp[1]))
    r <- tryCatch({
      writeLines(report_html(), tmp[1], useBytes = TRUE); report_docx(tmp[2])
      if (identical(dest, "server")) {
        host <- trimws(input$rep_host %||% ""); if (!nzchar(host) || !nzchar(sub)) stop("give the server (user@host) and a folder on it")
        sftp_put(list(host = host), tmp, sub); paste0(host, ":", sub)
      } else {
        dir <- if (identical(dest, "local")) path.expand(sub) else file.path(dest, sub)
        if (identical(dest, "local") && !nzchar(sub)) stop("give the full path of a folder")
        dir.create(dir, recursive = TRUE, showWarnings = FALSE)
        if (!all(file.copy(tmp, dir, overwrite = TRUE))) stop("could not write to ", dir)
        normalizePath(dir)
      } }, error = function(e) e)
    if (inherits(r, "error")) return(msg("alert-danger", "Not saved: ", conditionMessage(r), "."))
    set_pref(rep_dest = dest, rep_dest_path = sub, rep_host = input$rep_host %||% "")
    msg("alert-success", sprintf("Saved %s and %s to %s.", basename(tmp[1]), basename(tmp[2]), r))
  })
  observeEvent(input$rep_print, {
    if (!length(report())) { showNotification("The report is empty.", type = "warning"); return() }
    session$sendCustomMessage("report_print", report_html())
  })

  # ---- Over time ------------------------------------------------------------------------------------------------
  # The places picked in the settings bar; "Also draw the whole map" adds it for reference.
  series_groups <- reactive({
    a <- picked_areas(); if (isTRUE(input$ts_whole) && !"whole" %in% a) a <- c("whole", a)
    Filter(function(g) length(g$cells) > 0, place_groups_of(a))
  })
  region_series <- function(cells, id, L, C, step, months_sel) {
    num <- colSums(C$num[cells, , drop = FALSE]); den <- colSums(C$den[cells, , drop = FALSE])
    keep <- M_MON %in% months_sel
    if (step == "month") {
      v <- finish(L, num, den, min_den(id)); v[!keep] <- NA
      if (L$stat == "sum") v[den == 0] <- NA
      data.table(t = MONTHS, v = v, mon = M_MON, year = M_YEAR)
    } else {   # season by season: the selected months of each season pooled (totals for counts and effort)
      a <- data.table(sy = M_SYEAR, s = M_SEAS, num, den)[keep, .(num = sum(num), den = sum(den)), by = .(sy, s)]
      data.table(t = season_date(a$sy, a$s), v = finish(L, a$num, a$den, min_den(id)), year = a$sy, mon = a$s,
                 when = sprintf("%s %d", SEASON_NAMES[a$s], a$sy))
    }
  }
  output$ts_plot <- render_chart({
    id <- chart_id(); L <- all_layers()[[id]]; C <- cube(id)
    if (isTRUE(L$static)) return(plotly::plotly_empty() |> plotly::layout(title = list(text = sprintf("%s does not change over time.", L$label), font = list(size = 13))))
    p <- plotly::plot_ly()
    for (g in series_groups()) {
      d <- region_series(g$cells, id, L, C, input$ts_step, mon_sel())
      if (isTRUE(input$ts_anom)) {
        d[, v := v - mean(v, na.rm = TRUE), by = mon]   # each calendar month, or each season, against its own mean
      }
      p <- p |> plotly::add_trace(data = d, x = ~t, y = ~v, type = "scatter", mode = if (input$ts_step == "season") "lines+markers" else "lines",
                                  name = g$name, line = list(color = g$col, width = if (g$name == "Whole map") 1.2 else 2,
                                                             dash = if (g$name == "Whole map") "dot" else "solid"),
                                  marker = if (input$ts_step == "season") list(color = g$col, size = 5), connectgaps = FALSE,
                                  text = if (input$ts_step == "season") d$when else format(d$t, "%b %Y"),
                                  hovertemplate = paste0("%{text}: %{y:.3g} ", L$units, "<extra>", g$name, "</extra>"))
    }
    shade <- list(type = "rect", xref = "x", yref = "paper", y0 = 0, y1 = 1, fillcolor = "rgba(120,120,120,0.12)", line = list(width = 0),
                  x0 = as.Date(paste0(input$years[1], "-01-01")), x1 = as.Date(paste0(input$years[2], "-12-31")))
    # The x axis spans the months the layer has data in, so a source covering two years is not drawn in a corner of
    # the whole 2003-to-now axis.
    h <- layer_has(); rng <- (if (any(h)) range(MONTHS[h]) else range(MONTHS)) + c(-31, 31)
    p |> plotly::layout(shapes = list(shade), xaxis = list(title = "", range = rng),
                        yaxis = list(title = paste0(if (isTRUE(input$ts_anom)) "Anomaly, " else "", L$units), zeroline = isTRUE(input$ts_anom)),
                        legend = list(orientation = "h", y = -0.15), margin = list(t = 10))
  }, "ts_plot")

  # ---- Seasonal cycle -------------------------------------------------------------------------------------------
  output$season_plot <- render_chart({
    id <- chart_id(); L <- all_layers()[[id]]; C <- cube(id)
    if (isTRUE(L$static)) return(plotly::plotly_empty() |> plotly::layout(title = list(text = sprintf("%s does not change through the year.", L$label), font = list(size = 13))))
    yr <- M_YEAR >= input$years[1] & M_YEAR <= input$years[2]
    p <- plotly::plot_ly()
    for (g in series_groups()) {
      num <- colSums(C$num[g$cells, , drop = FALSE]); den <- colSums(C$den[g$cells, , drop = FALSE])
      d <- data.table(mon = M_MON, year = M_YEAR, num, den)[yr]
      # A total (effort, counts) is a mean of the yearly totals; other layers pool every year's data.
      pooled <- if (L$stat == "sum") d[, .(v = mean(num)), by = mon] else d[, .(v = finish(L, sum(num), sum(den), min_den(id))), by = mon]
      spread <- d[, .(v = finish(L, num, den, min_den(id)), mon)][, .(sd = sd(v, na.rm = TRUE), n = sum(!is.na(v))), by = mon]
      a <- merge(data.table(mon = 1:12), merge(pooled, spread, by = "mon"), by = "mon", all.x = TRUE)
      a[L$stat == "sum" & v == 0, v := NA]
      p <- p |> plotly::add_trace(data = a, x = ~mon, y = ~v, type = "scatter", mode = "lines+markers", name = g$name,
                                  line = list(color = g$col, dash = if (g$name == "Whole map") "dot" else "solid"),
                                  marker = list(color = g$col),
                                  error_y = list(type = "data", array = ~ifelse(is.na(sd), 0, sd), color = g$col, thickness = 1, width = 3),
                                  text = ~paste(n, "years with data"),
                                  hovertemplate = paste0("%{y:.3g} ", L$units, " (%{text})<extra>", g$name, "</extra>"))
    }
    p |> plotly::layout(xaxis = list(title = "", tickvals = 1:12, ticktext = month.abb), yaxis = list(title = L$units),
                        legend = list(orientation = "h", y = -0.15), margin = list(t = 10))
  }, "season_plot")

  # ---- Relationship ---------------------------------------------------------------------------------------------
  # Unit: one square (of the chosen size) in one month of period 1. With regions drawn, the squares are cut to the
  # regions and colored by region; otherwise every ocean square is used.
  rel_data <- reactive({
    req(input$rel_x, input$rel_y)
    Lx <- all_layers()[[input$rel_x]]; Ly <- all_layers()[[input$rel_y]]; req(Lx, Ly)
    Cx <- cube(input$rel_x); Cy <- cube(input$rel_y)
    r <- region_list(); idx <- idx_a()
    cells <- if (length(r)) unlist(r) else which(OCEAN)
    reg <- if (length(r)) rep(names(r), lengths(r)) else rep("All", length(cells))
    key <- paste(reg, blk()$cell_block[cells])
    sumby <- function(M) rowsum(M[cells, idx, drop = FALSE], key)
    xn <- sumby(Cx$num); xd <- sumby(Cx$den); yn <- sumby(Cy$num); yd <- sumby(Cy$den)
    d <- data.table(region = sub(" .*", "", rownames(xn))[row(xn)], month = MONTHS[idx][col(xn)],
                    xn = as.vector(xn), xd = as.vector(xd), yn = as.vector(yn), yd = as.vector(yd))
    d[, x := finish(Lx, xn, xd, min_den(input$rel_x))]
    d <- d[is.finite(x) & yd > 0]
    if (Lx$stat == "sum") d <- d[x > 0]
    list(d = d, Lx = Lx, Ly = Ly, idy = input$rel_y)
  })
  output$rel_note <- renderUI({
    R <- rel_data(); d <- R$d
    if (!nrow(d)) return(div(class = "alert alert-warning py-2 small", "No square-months have both layers in this window.",
      if (HAS_ENV && HAS_DMR && HAS_ECO) "Environment layers end in December 2025; marine mammal surveys run March 2024 to June 2026; zooplankton tows run 2003 to November 2023 (the public EcoMon record)."
      else "The Data tab gives the dates each source covers."))
    div(class = "small text-muted", sprintf("%s square-months (%s squares, period 1, %s), %s.", format(nrow(d), big.mark = ","),
        names(BLOCK_SIZES)[BLOCK_SIZES == input$block], month_label(mon_sel()),
        if (length(region_list())) "inside the marked areas, colored by area" else "whole map; mark areas to split by area"))
  })
  output$rel_plot <- render_chart({
    R <- rel_data(); d <- copy(R$d); Lx <- R$Lx; Ly <- R$Ly
    req(nrow(d) > 0)
    cols <- c(REGION_COL, All = VIR[4])
    xlab <- paste0(Lx$label, " (", Lx$units, ")"); ylab <- paste0(Ly$label, " (", Ly$units, ")")
    if (input$rel_kind == "scatter") {
      d[, y := finish(Ly, yn, yd, min_den(R$idy))]; d <- d[is.finite(y)]
      req(nrow(d) > 0)
      rho <- suppressWarnings(stats::cor(d$x, d$y, method = "spearman"))
      if (nrow(d) > 6000) d <- d[sample(.N, 6000)]
      p <- plotly::plot_ly()
      for (g in unique(d$region)) p <- p |> plotly::add_markers(data = d[region == g], x = ~x, y = ~y, name = if (g == "All") "Squares" else aname(g),
        marker = list(color = cols[[g]], size = 6, opacity = 0.55), text = ~format(month, "%b %Y"),
        hovertemplate = "%{text}<br>x %{x:.3g}<br>y %{y:.3g}<extra></extra>")
      p |> plotly::layout(xaxis = list(title = xlab, type = if (Lx$log) "log" else "linear"),
                          yaxis = list(title = ylab, type = if (Ly$log) "log" else "linear"),
                          annotations = list(list(x = 0.01, y = 0.98, xref = "paper", yref = "paper", showarrow = FALSE, xanchor = "left",
                                                  text = sprintf("Spearman ρ = %.2f, n = %s", rho, format(nrow(d), big.mark = ",")))),
                          legend = list(orientation = "h", y = -0.2), margin = list(t = 10))
    } else {
      nb <- max(3, min(20, input$rel_bins %|NA|% 8))   # an emptied box means the default
      br <- unique(stats::quantile(if (Lx$log) logv(Lx, d$x) else d$x, seq(0, 1, length.out = nb + 1), names = FALSE))
      if (Lx$log) { br <- 10^br; br[1] <- min(br[1], min(d$x)) }
      req(length(br) > 2)
      d[, bin := cut(x, br, include.lowest = TRUE, dig.lab = 3)]
      a <- d[, .(y = finish(Ly, sum(yn), sum(yd), 0), den = sum(yd), xm = stats::median(x), n = .N), by = .(region, bin)]
      a[Ly$stat == "sum", y := y / n]   # a count per square-month, so bins of different size compare
      setorder(a, region, bin)
      den_lab <- if (startsWith(R$idy, "dmr:") && R$idy != "dmr:effort") sprintf("%s km on watch", fmt(a$den))
                 else if (R$idy %in% c("eco:abund", "eco:biovol")) sprintf("%s tows", fmt(a$den)) else sprintf("%s square-months", a$n)
      p <- plotly::plot_ly()
      for (g in unique(a$region)) { s <- a$region == g
        p <- p |> plotly::add_bars(x = as.character(a$bin[s]), y = a$y[s], name = if (g == "All") Ly$label else aname(g),
          marker = list(color = cols[[g]]), text = den_lab[s], textposition = "none",
          hovertemplate = paste0("x in %{x}<br>%{y:.3g} ", Ly$units, "<br>%{text}<extra></extra>")) }
      p |> plotly::layout(barmode = "group", xaxis = list(title = paste(xlab, "— bins with equal numbers of square-months"), categoryorder = "array",
                                                       categoryarray = levels(d$bin)),
                          yaxis = list(title = if (Ly$stat == "sum") paste(Ly$units, "per square-month") else ylab),
                          legend = list(orientation = "h", y = -0.25), margin = list(t = 10))
    }
  }, "rel_plot")

  # ---- Area statistics --------------------------------------------------------------------------------------------
  profile <- reactive({
    r <- region_list(); if (length(r)) names(r) <- vapply(names(r), aname, ""); r <- c(list(`Whole map` = which(OCEAN)), r)
    L <- all_layers(); idx <- idx_a(); req(length(L) > 0)
    rows <- lapply(names(L), function(id) {
      C <- cube(id); vals <- vapply(r, function(cc) finish(L[[id]], sum(C$num[cc, idx]), sum(C$den[cc, idx]), min_den(id)), 0)
      data.table(Layer = L[[id]]$label, Units = L[[id]]$units, Source = src_info(L[[id]]$src %||% "user")$short, t(vals))
    })
    d <- rbindlist(rows); setnames(d, c("Layer", "Units", "Source", names(r))); d
  })
  output$profile <- DT::renderDT({
    validate(need(length(all_layers()) > 0, "No layers yet: connect a data source in the Data tab."))
    d <- copy(profile()); for (k in names(d)[-(1:3)]) set(d, j = k, value = fmt(d[[k]]))
    DT::datatable(d, rownames = FALSE, options = list(dom = "t", pageLength = 50, ordering = FALSE), class = "compact stripe")
  })

  # ---- Sightings table ------------------------------------------------------------------------------------------
  output$sightings_tbl <- DT::renderDT({
    s <- copy(sight_now()); r <- region_list()
    s[, region := "–"]
    if (length(r)) { for (k in names(r)) s[cell %in% r[[k]], region := aname(k)]; s <- s[region != "–"] }
    e <- SIGHT_ENV[match(s$sid, SIGHT_ENV$sid)]; s[, `:=`(sst = round(e$sst, 2), bt = round(e$bt, 2), depth = round(e$depth))]
    DT::datatable(s[order(date), .(Date = date, Species = name, Animals = number, Calves = calves, Area = region, Platform = platform,
                                   `SST (°C)` = sst, `Bottom T (°C)` = bt, `Depth (m)` = depth,
                                   `On watch` = ifelse(on_effort, "yes", "no"), Beaufort = beaufort, Lat = round(lat, 4), Lon = round(lon, 4))],
                  rownames = FALSE, filter = "top", options = list(pageLength = 15), class = "compact stripe")
  })

  # ---- Data tab -------------------------------------------------------------------------------------------------
  output$layers_tbl <- DT::renderDT({
    L <- all_layers()
    d <- rbindlist(lapply(names(L), function(id) {
      has <- if (startsWith(id, "dmr:")) colSums(dmr_eff()[OCEAN, , drop = FALSE]) > 0 else has_data(cube(id), L[[id]])
      cov <- if (isTRUE(L[[id]]$static)) "static" else if (any(has)) sprintf("%s to %s (%d months)", format(min(MONTHS[has]), "%b %Y"), format(max(MONTHS[has]), "%b %Y"), sum(has)) else "–"
      data.table(Source = src_info(L[[id]]$src %||% "user")$short, Layer = L[[id]]$label, Units = L[[id]]$units, Coverage = cov, Product = L[[id]]$source)
    }))
    # Columns are fixed so the table draws with no layers too; no paging, so the card grows as sources are added.
    if (!nrow(d)) d <- data.table(Source = character(), Layer = character(), Units = character(), Coverage = character(), Product = character())
    DT::datatable(d, rownames = FALSE, class = "compact stripe",
                  options = list(dom = "t", paging = FALSE, language = list(emptyTable = "No layers yet. Connect a data source below and its layers are listed here.")))
  })
  # Long cells of the source tables collapse to a one-line summary that opens on click, so a source with many layers
  # (a survey: three per species) or a long path does not stretch the table down the page.
  more <- function(summary, body) if (is.null(body) || !length(body) || identical(body, "")) NULL else
    tags$details(class = "cell-more", tags$summary(summary), div(class = "cell-more-body", body))
  layer_cell <- function(labs) { labs <- labs[nzchar(labs)]
    if (length(labs) <= 2) paste(labs, collapse = "; ") else more(sprintf("%d layers", length(labs)), tags$ul(class = "mb-0 ps-3", lapply(labs, tags$li))) }
  output$sources_tbl <- renderUI({
    L <- all_layers(); lay_src <- vapply(L, function(l) l$src %||% "user", "")
    used <- unique(lay_src)
    rows <- lapply(used, function(k) { S <- src_info(k)
      tags$tr(tags$td(src_badge(k)), tags$td(S$provider), tags$td(S$what, if (nzchar(S$product)) div(class = "text-muted", S$product)),
              tags$td(layer_cell(sub("^[^:]+: ", "", vapply(L[lay_src == k], `[[`, "", "label")))),
              tags$td(S$res), tags$td(style = "white-space:nowrap", S$dates), tags$td(if (k == "dmr" || isTRUE(S$private)) span(class = "text-danger", S$use) else S$use),
              tags$td(class = "text-muted", more("Where", tagList(S$file, if (!is.null(S$guide)) div(S$guide))))) })
    if (!length(rows)) rows <- list(tags$tr(tags$td(colspan = 8, class = "text-muted", "No data sources connected yet.")))
    tags$table(class = "table table-sm src-tbl mb-0",
      tags$thead(tags$tr(lapply(c("Source", "Provider", "What it is", "Layers", "Resolution", "Dates", "Use", "Local copy"), tags$th))),
      tags$tbody(rows))
  })
  output$taxa_tbl <- DT::renderDT(DT::datatable(eco$taxa[, .(Taxon = name, Rank = rank, Group = group, `Tows with it` = n_tows,
                                                               `Mean per 100 m³` = round(mean))],
                                                rownames = FALSE, options = list(pageLength = 20, dom = "ftp"), class = "compact stripe"))
  output$species_tbl <- DT::renderDT(DT::datatable(med$species[, .(Code = code, Species = name, Group = group, Sightings = n_sightings, Animals = n_animals)],
                                                   rownames = FALSE, options = list(pageLength = 40, dom = "ft"), class = "compact stripe"))

  # ---- Connected sources: status and the add-a-source form ------------------------------------------------------
  observeEvent(input$conn_check, { r <- conn_refresh(force = FALSE)
    nm <- function(id) conns()[[id]]$spec$name %||% id
    act <- c(unchanged = "no change", built = "updated", fetching = "downloading", error = "error")
    showNotification(if (is.null(r) || !nrow(r)) "No sources added yet. Add one below." else sprintf("Checked %d source%s: %s.", nrow(r), if (nrow(r) == 1) "" else "s",
      paste(sprintf("%s (%s)", vapply(r$id, nm, ""), act[r$action] %|NA|% r$action), collapse = ", ")), duration = 6) })
  # Remove a connected source: its connector file is deleted (the next check removes its built layers). Uploaded
  # files are left where they are.
  observeEvent(input$conn_rm, { id <- input$conn_rm; b <- conns()[[id]]; req(b)
    showModal(modalDialog(title = sprintf("Remove '%s'?", b$spec$name %||% id),
      p(sprintf("Its layers leave the map and the connector file connectors/%s.yml is deleted. The data files themselves are not touched.", id)),
      footer = tagList(modalButton("Cancel"), actionButton("conn_rm_ok", "Remove", class = "btn-danger")))) ; conn_rm_id(id) })
  conn_rm_id <- reactiveVal(NULL)
  observeEvent(input$conn_rm_ok, { id <- req(conn_rm_id()); nm <- conns()[[id]]$spec$name %||% id; removeModal()
    unlink(file.path(CONN_DIR, paste0(id, ".yml"))); conn_refresh(force = FALSE); last_sig <<- conn_sig(); conns(load_conns())
    showNotification(sprintf("Removed '%s'.", nm), duration = 4) })
  output$conn_tbl <- renderUI({
    B <- conns()
    if (!length(B)) return(p(class = "text-muted small", "No connected sources yet."))
    rows <- lapply(B, function(b) { S <- src_info(paste0("c:", b$id)); sp <- b$spec
      tags$tr(tags$td(src_badge(paste0("c:", b$id))), tags$td(sp$name, div(class = "text-muted", sp$provider %||% "")),
              tags$td(if (b$status == "ok") more(span(class = "text-success fw-semibold", "OK"), span(class = "text-muted", b$message))
                      else tagList(if (b$status == "fetching") span(class = "text-primary fw-semibold", "Working") else span(class = "text-danger fw-semibold", "Error"),
                                   div(class = if (b$status == "error") "text-danger" else "text-muted", b$message))),
              tags$td(layer_cell(vapply(b$layers, function(l) l$meta$label %||% "", ""))),
              tags$td(style = "white-space:nowrap", S$dates), tags$td(style = "white-space:nowrap", format(b$built, "%d %b %H:%M")),
              tags$td(class = "text-muted", more(c(file = "File", folder = "Folder", url = "Web", server = "Server", datamatch = "Download", obis = "OBIS")[[sp$source$type]] %||% sp$source$type, S$file)),
              tags$td(if (isTRUE(S$private)) span(class = "text-danger", S$use) else S$use),
              tags$td(tags$button(type = "button", class = "btn btn-sm btn-link text-danger p-0", title = "Remove this source",
                                  onclick = send("conn_rm", sprintf("'%s'", b$id)), "Remove"))) })
    tags$table(class = "table table-sm src-tbl mb-0",
      tags$thead(tags$tr(lapply(c("Source", "Name", "Status", "Layers", "Dates", "Last built", "Reads from", "Use", ""), tags$th))),
      tags$tbody(rows))
  })

  # File and folder pickers. Clear draws them anew with new ids (a file input cannot be emptied in place), so the
  # chosen files are forgotten.
  up_k <- reactive(input$cs_clear %||% 0)
  output$cs_up_inputs <- renderUI({ k <- up_k()
    div(class = "d-flex gap-2",
      fileInput(paste0("cs_file_", k), NULL, multiple = TRUE, accept = c(".csv", ".tsv", ".txt", "text/csv"),
                buttonLabel = "Files…", placeholder = "one or more files", width = "50%"),
      # webkitdirectory makes the browser pick a whole folder (with its subfolders); all major browsers support it.
      htmltools::tagAppendAttributes(fileInput(paste0("cs_dir_", k), NULL, buttonLabel = "Folder…", placeholder = "a folder", width = "50%"),
                                     webkitdirectory = NA, directory = NA, .cssSelector = "input")) })

  # The chosen files (from both pickers), other file types dropped. Files with identical contents are kept once
  # (checked by MD5), so the same data chosen twice is not counted twice. Repeated names (a folder's subfolders can
  # hold files of the same name) get a number before the extension: tows.csv, tows_2.csv.
  cs_chosen <- reactive({ k <- up_k(); pick <- function(f) if (is.null(f)) NULL else f[, c("name", "datapath")]
    rbind(pick(input[[paste0("cs_file_", k)]]), pick(input[[paste0("cs_dir_", k)]])) })
  cs_up <- reactive({
    u <- cs_chosen()
    if (is.null(u) || !nrow(u)) return(NULL)
    u <- u[grepl(CONN_EXT, u$name, ignore.case = TRUE), , drop = FALSE]
    if (!nrow(u)) return(NULL)
    u <- u[!duplicated(unname(tools::md5sum(u$datapath))), , drop = FALSE]
    nm <- basename(u$name); k <- ave(seq_along(nm), tolower(nm), FUN = seq_along)
    u$name <- ifelse(k > 1, paste0(tools::file_path_sans_ext(nm), "_", k, ".", tools::file_ext(nm)), nm); u
  })
  output$cs_up_note <- renderUI({ u <- cs_up(); a <- cs_chosen(); n_all <- if (is.null(a)) 0 else nrow(a)
    if (!n_all) return(span(class = "small text-muted", "No files chosen."))
    if (is.null(u)) return(span(class = "small text-danger", "None of the chosen files is a .csv, .tsv or .txt table."))
    n_tab <- sum(grepl(CONN_EXT, a$name, ignore.case = TRUE)); n_dup <- n_tab - nrow(u); n_other <- n_all - n_tab
    pl <- function(n, w) sprintf("%d %s%s", n, w, if (n == 1) "" else "s")
    span(class = "small text-muted", sprintf("%s chosen%s; columns are read from %s.", pl(nrow(u), "table file"),
      paste0(if (n_dup) paste0("; ", pl(n_dup, "duplicate"), " left out") else "", if (n_other) paste0("; ", pl(n_other, "other file"), " left out") else ""),
      u$name[1])) })

  # Cloud or network folder: a small file browser. The list holds "every table file in this folder", the subfolders
  # (choosing one opens it) and the table files; the source reads the chosen file, or the whole folder.
  cloud_dir <- reactiveVal(NULL)
  observeEvent(input$cs_cloud_root, cloud_dir(input$cs_cloud_root))
  output$cs_cloud_where <- renderUI({ d <- req(cloud_dir()); rel <- substring(d, nchar(input$cs_cloud_root) + 2)
    div(class = "small text-muted mb-1", "In: ", tags$b(names(CLOUD)[match(input$cs_cloud_root, CLOUD)] %|NA|% basename(input$cs_cloud_root)), if (nzchar(rel)) paste0(" / ", gsub("/", " / ", rel))) })
  observe({ d <- req(cloud_dir())
    sub <- list.dirs(d, full.names = FALSE, recursive = FALSE); sub <- sub[nzchar(sub) & !startsWith(sub, ".")]
    f <- list.files(d, pattern = CONN_EXT, ignore.case = TRUE)
    ch <- c(setNames("", sprintf("✓ Every table file in this folder (%d)", length(f))),
            if (d != input$cs_cloud_root) c("◂ Up one folder" = ".."), if (length(sub)) setNames(paste0("dir:", sub), paste0("▸ ", sub, "/")), if (length(f)) setNames(f, f))
    updateSelectInput(session, "cs_cloud_item", choices = ch, selected = "") })
  observeEvent(input$cs_cloud_item, { it <- input$cs_cloud_item
    if (identical(it, "..")) cloud_dir(dirname(cloud_dir())) else if (startsWith(it %||% "", "dir:")) cloud_dir(file.path(cloud_dir(), sub("^dir:", "", it))) })
  cloud_path <- reactive({ d <- req(cloud_dir()); it <- input$cs_cloud_item %||% ""
    if (!nzchar(it) || it == ".." || startsWith(it, "dir:")) d else file.path(d, it) })
  # Server (SFTP): the source as the form describes it, and a look at what it would read.
  srv_src <- reactive({ h <- trimws(input$cs_host %||% ""); pth <- trimws(input$cs_rpath %||% ""); req(nzchar(h), nzchar(pth))
    c(list(type = "server", host = h, path = pth), if (!is.na(input$cs_port %||% NA) && input$cs_port != 22) list(port = as.integer(input$cs_port)),
      if (nzchar(trimws(input$cs_key %||% ""))) list(key = trimws(input$cs_key))) })
  srv_look <- reactiveVal(NULL)
  observeEvent(input$cs_srv_test, srv_look(tryCatch({ l <- sftp_list(srv_src()); list(n = nrow(l), first = if (nrow(l)) sftp_get(srv_src(), 1)) },
                                                   error = function(e) list(err = conditionMessage(e)))))
  observeEvent(list(input$cs_host, input$cs_rpath, input$cs_port, input$cs_key), srv_look(NULL), ignoreInit = TRUE)
  output$cs_srv_note <- renderUI({ x <- srv_look(); if (is.null(x)) return(NULL)
    if (!is.null(x$err)) span(class = "small text-danger", x$err)
    else if (!x$n) span(class = "small text-danger", "Reached the server, but no .csv, .tsv or .txt file is there.")
    else span(class = "small text-success", sprintf("Found %d table file%s; columns are read from %s.", x$n, if (x$n == 1) "" else "s", basename(x$first))) })

  output$cs_priv_note <- renderUI({
    away <- input$cs_type %in% c("cloud", "server", "url") || (identical(input$cs_type, "upload") && nzchar(input$cs_up_dest %||% ""))
    if (identical(input$cs_access, "private") && away) div(class = "form-text text-danger mt-n2 mb-2", "These files are also kept outside ",
      "this computer. Keep private data only where your organization allows them (for example its own OneDrive or server).") })
  cs_url_d <- debounce(reactive(input$cs_url), 800); cs_path_d <- debounce(reactive(input$cs_path), 800)   # read once typing pauses
  # First rows of the data the form points at, to pick columns from.
  cs_sample <- reactive({
    rd <- function(x) tryCatch(fread(x, nrows = 5000, showProgress = FALSE), error = function(e) NULL)   # enough rows to guess columns from
    switch(input$cs_type,
      upload = , folder = { u <- req(cs_up()); rd(u$datapath[1]) },
      path = , cloud = { pth <- if (input$cs_type == "cloud") cloud_path() else path.expand(trimws(req(cs_path_d())))
               if (dir.exists(pth)) { f <- list.files(pth, pattern = CONN_EXT, ignore.case = TRUE, full.names = TRUE); req(length(f) > 0); rd(f[1]) }
               else if (file.exists(pth)) rd(pth) else NULL },
      url = { u <- trimws(req(cs_url_d())); req(grepl("^(https?|ftps?)://", u)); rd(direct_url(u)) },
      server = { x <- req(srv_look()); req(length(x$first)); rd(x$first) },
      NULL)
  })
  cs_guess <- reactive({ d <- cs_sample(); if (is.null(d)) NULL else guess_columns(d, G) })
  # Copernicus setup checklist and help (datamatch choice of the form).
  output$dm_status <- renderUI({
    input$dm_recheck; k <- dm_checks()
    item <- function(ok, txt) div(class = if (ok) "text-success" else "text-danger", if (ok) "✓ " else "✗ ", txt)
    div(class = paste("small mb-2 p-2 rounded border", if (k$datamatch && k$client && k$login) "border-success" else "border-danger"),
      tags$b("Copernicus Marine setup on this computer"),
      item(k$datamatch, "datamatch R package installed"),
      item(k$client, if (k$client) paste("Copernicus Marine Toolbox found:", k$client_path) else "Copernicus Marine Toolbox (copernicusmarine) found"),
      item(k$login, "Logged in to Copernicus Marine"),
      if (!k$datamatch) div(class = "mt-1", "Install datamatch and restart the app to choose variables."))
  })
  observeEvent(input$dm_help, showModal(modalDialog(title = "Setting up Copernicus Marine downloads", dm_help(), size = "l", easyClose = TRUE)))

  output$cs_erd_vars <- renderUI({ d <- ERD[[req(input$cs_erd_ds)]]; v <- names(d$variables)
    checkboxGroupInput("cs_erd_v", "Variables (one layer each, monthly mean)", setNames(v, sprintf("%s (%s, %s)", ERD_LABEL[v] %|NA|% v, v, d$units[v])),
                       selected = v[1], inline = TRUE) })
  observeEvent(input$cs_erd_ds, { st <- as.integer(format(ERD[[input$cs_erd_ds]]$start, "%Y")); en <- ERD[[input$cs_erd_ds]]$end
    lo <- max(st, as.integer(format(min(MONTHS), "%Y"))); hi <- if (length(en) && !is.na(en)) as.integer(format(en, "%Y")) else as.integer(format(max(MONTHS), "%Y"))
    v <- pmin(pmax(input$cs_erd_years, lo), hi)
    updateSliderInput(session, "cs_erd_years", min = lo, max = hi, value = v) })

  # Check OBIS: whether each name is known to OBIS, and how many records it holds over the map area and the years.
  obis_note <- reactiveVal(NULL); output$cs_obis_note <- renderUI(obis_note())
  observeEvent(input$cs_obis_taxa, obis_note(NULL), ignoreNULL = FALSE)
  observeEvent(input$cs_obis_test, {
    tx <- trimws(input$cs_obis_taxa); tx <- tx[nzchar(tx)]
    if (!length(tx)) { obis_note(span(class = "small text-danger", "Type a scientific name first.")); return() }
    r <- tryCatch(obis_check(list(taxa = as.list(tx), years = as.list(input$cs_obis_years)), G), error = function(e) e)
    if (inherits(r, "error")) { obis_note(span(class = "small text-danger", "OBIS could not be reached: ", conditionMessage(r))); return() }
    obis_note(span(class = "small", lapply(seq_len(nrow(r)), function(i) span(class = if (!r$found[i] || r$records[i] %in% 0) "text-danger d-block" else "text-success d-block",
      if (!r$found[i]) sprintf("%s: not a name OBIS knows (check the spelling; use the scientific name).", r$taxon[i])
      else sprintf("%s (%s): %s records here in %s.", r$taxon[i], tolower(r$rank[i]), format(r$records[i], big.mark = ","),
                   paste(unique(input$cs_obis_years), collapse = "–")))))) })

  # Private is the default for the organization's own data (uploads, folders, links, servers); downloads of public
  # products (OBIS, ERDDAP, Copernicus Marine) start as public. Either can be changed before connecting.
  observeEvent(input$cs_type, updateRadioButtons(session, "cs_access",
    selected = if (input$cs_type %in% c("obis", "erddap", "hycom", "datamatch")) "public" else "private"), ignoreInit = TRUE)

  # ---- Survey tables (track and sightings): species against effort ----------------------------------------------
  # The local files behind the form's choice, so a column's values can be counted over the whole table (the first
  # rows of a survey track are often all track, with no sighting); other choices fall back to the form's sample.
  cs_files <- reactive(switch(input$cs_type,
    upload = , folder = { u <- cs_up(); if (is.null(u)) character() else u$datapath },
    path = , cloud = { pth <- if (input$cs_type == "cloud") cloud_path() else path.expand(trimws(cs_path_d() %||% ""))
                       if (dir.exists(pth)) list.files(pth, pattern = CONN_EXT, ignore.case = TRUE, full.names = TRUE) else if (file.exists(pth)) pth else character() },
    character()))
  col_counts <- function(k) { if (!nzchar(k %||% "")) return(NULL)
    f <- cs_files(); x <- if (length(f)) unlist(lapply(f, function(p) tryCatch(fread(p, select = k, colClasses = "character", showProgress = FALSE)[[1]], error = function(e) NULL)))
                      else as.character(cs_sample()[[k]])
    x <- trimws(x); x <- x[!is.na(x) & nzchar(x) & x != "NA"]; if (!length(x)) return(NULL)
    sort(table(x), decreasing = TRUE) }
  sv_species <- reactive({ req(input$cs_sv_sp); n <- col_counts(input$cs_sv_sp); if (is.null(n)) return(NULL)
    lab <- names(n)
    if (nzchar(input$cs_sv_nm %||% "") && length(cs_files())) {   # codes: name each by its most common name
      d <- rbindlist(lapply(cs_files(), function(p) fread(p, select = c(input$cs_sv_sp, input$cs_sv_nm), colClasses = "character", showProgress = FALSE)))
      setnames(d, c("c", "n")); d <- d[!is.na(c) & nzchar(c) & !is.na(n) & nzchar(n), .N, by = .(c, n)][order(-N)][!duplicated(c)]
      nn <- d$n[match(lab, d$c)]; lab <- ifelse(is.na(nn), lab, sprintf("%s (%s)", nn, lab))
    }
    list(codes = names(n), labels = sprintf("%s: %s sightings", lab, prettyNum(as.integer(n), big.mark = ","))) })
  sv_platform <- function() { d <- cs_sample(); k <- grep("^platform$", names(d), ignore.case = TRUE, value = TRUE)[1]
    if (is.na(k)) return("ship"); v <- tolower(paste(head(unique(na.omit(as.character(d[[k]]))), 5), collapse = " "))
    if (grepl("air|plane|aerial", v)) "air" else "ship" }
  sv_effort_vals <- reactive({ k <- input$cs_sv_eff; if (!nzchar(k %||% "")) return(NULL); col_counts(k) })
  output$cs_sv_ui <- renderUI({
    d <- cs_sample(); req(d); nm <- names(d); g <- guess_survey(nm); opt <- function(x) c("None" = "", nm)
    tagList(
      div(class = "form-text mb-2", "Each row is a position on the track; a row with a species is a sighting. The layers show, for each species, ",
          "where it was seen against where the survey looked: ", tags$em("seen in surveyed squares"), " (0 where surveyed and not seen, ",
          "empty where not surveyed), ", tags$em("animals per 100 km on effort"), ", and all its sightings; plus the survey effort itself."),
      div(class = "d-flex gap-2",
        div(style = "flex:1", selectInput("cs_sv_sp", "Species column", nm, g$species %|NA|% nm[1])),
        div(style = "flex:1", selectInput("cs_sv_nm", "Species names (if the column holds codes)", opt(), g$names %|NA|% ""))),
      uiOutput("cs_sv_list_ui"),
      if (HAS_NARWCR) div(class = "mb-2",
        checkboxInput("cs_sv_narwcr", tags$span(tags$b("Clean with narwcr first"), " (NARWC handbook columns, blanks in sea state and visibility filled, effort by the CETAP standard)"), FALSE),
        conditionalPanel("input.cs_sv_narwcr",
          div(class = "d-flex gap-2",
            div(style = "flex:1", selectizeInput("cs_sv_n_leg", "LEGTYPE on effort", c("1", "2", "3", "4", "5"), selected = if (!is.na(g$effort) && grepl("_BK$", g$effort, ignore.case = TRUE)) c("1", "2", "3") else "2",
                                               multiple = TRUE, options = list(plugins = list("remove_button")))),
            div(style = "flex:0 0 7rem", numericInput("cs_sv_n_bf", "Beaufort at most", 3, min = 0, max = 12)),
            div(style = "flex:0 0 8rem", numericInput("cs_sv_n_vis", "Visibility at least (nmi)", 2, min = 0, step = 0.5)),
            div(style = "flex:0 0 8rem", selectInput("cs_sv_n_plat", "Platform", c("Ship (no altitude limit)" = "ship", "Aircraft (below 366 m)" = "air"),
                                                     sv_platform()))),
          div(class = "form-text", "narwcr's default is LEGTYPE 2 (line transect); the Maine DMR and dsmfit builds count 1, 2 and 3. ",
              "Distance and effort then come from narwcr, so the two rows below are not used. Large files take a minute and are built in the background."))),
      div(class = "d-flex gap-2",
        div(style = "flex:1", selectInput("cs_sv_num", "Group size", c("None: 1 animal per sighting" = "", nm), g$number %|NA|% "")),
        div(style = "flex:1", selectInput("cs_sv_dist", "Distance since the last position", c("None: no effort recorded" = "", nm), g$distance %|NA|% "")),
        div(style = "flex:0 0 6rem", selectInput("cs_sv_units", "Units", c("m", "km", "nmi"), g$units))),
      div(class = "d-flex gap-2",
        div(style = "flex:1", selectInput("cs_sv_eff", "On-effort column", c("None: every row" = "", nm), g$effort %|NA|% "")),
        div(style = "flex:1", uiOutput("cs_sv_effv_ui"))),
      div(class = "d-flex gap-2",
        div(style = "flex:1", selectInput("cs_sv_slat", "Sighting latitude (animal position)", c("None: use the track position" = "", nm), g$slat %|NA|% "")),
        div(style = "flex:1", selectInput("cs_sv_slon", "Sighting longitude", c("None: use the track position" = "", nm), g$slon %|NA|% ""))),
      div(class = "form-text", "Steps longer than 2 km are gaps in the track, not effort. Sightings count toward the rate and ",
          tags$em("seen"), " only when made on effort; ", tags$em("sightings (all)"), " includes those off effort."))
  })
  output$cs_sv_list_ui <- renderUI({ x <- sv_species()
    if (is.null(x)) return(div(class = "small text-danger mb-2", "No sightings in that column."))
    selectizeInput("cs_sv_list", sprintf("Species to map (%d in the data, most seen first)", length(x$codes)), setNames(x$codes, x$labels),
                   selected = head(x$codes, 3), multiple = TRUE, width = "100%", options = list(plugins = list("remove_button"))) })
  output$cs_sv_effv_ui <- renderUI({ v <- sv_effort_vals(); if (is.null(v)) return(NULL)
    g <- guess_survey(names(cs_sample())); sel <- intersect(if (identical(input$cs_sv_eff, g$effort)) g$effort_values else character(), names(v))
    tip <- if (grepl("^LEGTYPE$", input$cs_sv_eff, ignore.case = TRUE)) "narwcr's default: 2 (line transect)"
           else if (grepl("LEGTYPE_BK", input$cs_sv_eff, ignore.case = TRUE)) "1, 2 or 3, as in the Maine DMR and dsmfit builds" else "the values that mean on effort"
    selectizeInput("cs_sv_effv", sprintf("On effort when it is (%s)", tip), setNames(names(v), sprintf("%s (%s rows)", names(v), prettyNum(as.integer(v), big.mark = ","))),
                   selected = sel, multiple = TRUE, options = list(plugins = list("remove_button"))) })

  # Read only a range of dates: the whole date column is read once to show the span the file covers.
  cs_dr_span <- reactive({ req(isTRUE(input$cs_dr_on), nzchar(input$cs_date %||% "")); k <- input$cs_date
    f <- cs_files(); x <- if (length(f)) unlist(lapply(f, function(p) tryCatch(as.character(fread(p, select = k, showProgress = FALSE)[[1]]), error = function(e) NULL)))
                      else as.character(cs_sample()[[k]])
    d <- tryCatch(parse_dates(x), error = function(e) NULL); if (is.null(d) || all(is.na(d))) NULL else range(d, na.rm = TRUE) })
  output$cs_dr_ui <- renderUI({ r <- cs_dr_span()
    if (is.null(r)) return(div(class = "small text-danger", "The dates in that column could not be read."))
    tagList(dateRangeInput("cs_dr", NULL, start = r[1], end = r[2], min = r[1], max = r[2], width = "100%"),
            div(class = "form-text", sprintf("The file covers %s to %s. Rows outside the range are dropped as soon as the file is read, before any cleaning.",
                                             format(r[1], "%d %b %Y"), format(r[2], "%d %b %Y")))) })

  output$cs_cols <- renderUI({
    if (input$cs_type %in% c("datamatch", "erddap", "hycom", "obis")) return(p(class = "small text-muted", "Not needed: downloaded records already have positions and dates."))
    d <- cs_sample()
    if (is.null(d)) return(p(class = "small text-muted", if (identical(input$cs_type, "server")) "Press Look on the server to see the columns."
      else if (identical(input$cs_type, "path") && nzchar(trimws(input$cs_path %||% "")) && !file.exists(path.expand(trimws(input$cs_path))))
        span(class = "text-danger", "Nothing found at that path. Check it, or use Upload.")
      else "Point to the data above to see its columns."))
    gs <- cs_guess(); nm <- names(d); ev <- function(k) div(class = "form-text mt-n2 mb-1", gs$why[[k]] %||% ""); sv <- guess_survey(nm)
    tagList(
      p(class = "small mb-1", "Guessed from the column names and values; check each one."),
      if (length(gs$warn)) div(class = "alert alert-warning py-1 px-2 small", gs$warn),
      div(class = "d-flex gap-2",
        div(style = "flex:1", selectInput("cs_lon", "Longitude", nm, gs$lon %|NA|% nm[1]), ev("lon")),
        div(style = "flex:1", selectInput("cs_lat", "Latitude", nm, gs$lat %|NA|% nm[min(2, length(nm))]), ev("lat")),
        div(style = "flex:1", selectInput("cs_date", "Date", c("None: does not change with time" = "", nm), gs$date %|NA|% ""), ev("date"))),
      if (!identical(gs$date %|NA|% "", "")) div(class = "mb-2",
        checkboxInput("cs_dr_on", "Read only a range of dates", FALSE),
        conditionalPanel("input.cs_dr_on", uiOutput("cs_dr_ui"))),
      div(class = "survey-box p-2 mb-2 rounded border",
        checkboxInput("cs_sv", tags$span(tags$b("Survey with sightings and effort"), tags$span(class = "text-muted small", " marine mammals; NARWC format, as narwcr reads it")), sv$is),
        conditionalPanel("input.cs_sv", uiOutput("cs_sv_ui"))),
      selectizeInput("cs_vals", if (sv$is) "Also map these values (optional)" else "Map these values (one layer each)", gs$vals,
                     selected = if (sv$is) NULL else gs$default, multiple = TRUE, options = list(plugins = list("remove_button"))),
      uiOutput("cs_val_labels"),
      checkboxInput("cs_count", "Also map the number of records (rows)", !sv$is && !identical(gs$date %|NA|% "", "")))
  })
  # A name and units for each value layer: suggested from the column, edited here, so a layer is not called "V3".
  output$cs_val_labels <- renderUI({ v <- input$cs_vals; gs <- cs_guess(); if (!length(v) || is.null(gs)) return(NULL)
    tagList(lapply(seq_along(v), function(i) { sg <- gs$label[[v[i]]] %||% list(label = v[i], units = "", why = "")
      div(class = "d-flex gap-2 align-items-end",
        div(style = "flex:2", textInput(paste0("cs_vl_", i), sprintf("Layer name for %s", v[i]), sg$label)),
        div(style = "flex:1", textInput(paste0("cs_vu_", i), "Units", sg$units)),
        if (nzchar(sg$why)) div(class = "form-text mb-3", style = "flex:2", sg$why)) })) })
  output$cs_preview <- renderTable(head(cs_sample(), 5), spacing = "xs")

  cs_id <- reactive({
    nm <- trimws(input$cs_name %||% "")
    if (!nzchar(nm) && identical(input$cs_type, "datamatch") && length(input$cs_dm_vars)) nm <- paste(c("copernicus", input$cs_dm_vars), collapse = "_")
    if (!nzchar(nm) && identical(input$cs_type, "obis") && length(input$cs_obis_taxa)) nm <- paste(c("obis", input$cs_obis_taxa), collapse = "_")
    if (!nzchar(nm) && identical(input$cs_type, "erddap") && length(input$cs_erd_v)) nm <- paste(c("erddap", input$cs_erd_ds, input$cs_erd_v), collapse = "_")
    if (!nzchar(nm) && identical(input$cs_type, "hycom") && length(input$cs_hy_vars)) nm <- paste(c("hycom", input$cs_hy_vars, input$cs_hy_years[1]), collapse = "_")
    n <- gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", tolower(nm))); if (nzchar(n)) n else "new_source" })
  cs_spec <- reactive({
    if (identical(input$cs_type, "obis")) {
      tx <- req(trimws(input$cs_obis_taxa)); tx <- unique(tx[nzchar(tx)]); req(length(tx)); y <- input$cs_obis_years
      nm <- if (nzchar(trimws(input$cs_name %||% ""))) trimws(input$cs_name) else paste("OBIS:", paste(tx, collapse = ", "))
      lay <- lapply(tx, function(t) list(id = obis_slug(t), label = paste("Records of", t), units = "records", stat = "sum", value = paste0("obis_", obis_slug(t))))
      if (length(tx) > 1) lay <- c(lay, list(list(id = "records", label = "Records, all names", units = "records", stat = "count")))
      return(list(id = cs_id(), name = nm, short = nm, provider = if (nzchar(trimws(input$cs_provider %||% ""))) trimws(input$cs_provider) else "OBIS (Ocean Biodiversity Information System)",
                  what = paste("Occurrence records of", paste(tx, collapse = ", ")), access = input$cs_access,
                  use = if (input$cs_access == "private") "Private: keep on this machine, do not share" else "Public; cite OBIS and the source datasets",
                  source = list(type = "obis", taxa = as.list(tx), years = if (y[1] == y[2]) y[1] else as.list(y)),
                  layers = lay))
    }
    if (identical(input$cs_type, "erddap")) {
      ds <- req(input$cs_erd_ds); v <- req(input$cs_erd_v); y <- input$cs_erd_years; D <- ERD[[ds]]
      lab <- unname(ERD_LABEL[v] %|NA|% v); lab[is.na(lab)] <- v[is.na(lab)]
      nm <- if (nzchar(trimws(input$cs_name %||% ""))) trimws(input$cs_name) else paste(lab, collapse = ", ")
      return(list(id = cs_id(), name = nm, short = nm, provider = if (nzchar(trimws(input$cs_provider %||% ""))) trimws(input$cs_provider) else "NOAA CoastWatch ERDDAP",
                  what = D$label, access = input$cs_access, use = if (input$cs_access == "private") "Private: keep on this machine, do not share" else "Public",
                  source = list(type = "datamatch", service = "erddap", dataset = ds, vars = as.list(v), years = if (y[1] == y[2]) y[1] else as.list(y),
                                step_days = as.integer(input$cs_erd_step)),
                  layers = lapply(seq_along(v), function(i) list(id = tolower(v[i]), label = lab[i], units = sub("m3$", "m³", sub("^degrees C$", "°C", unname(D$units[v[i]]))),
                    stat = "mean", value = v[i], palette = if (v[i] == "CHL") "viridis" else if (v[i] == "ICE") "mako" else "inferno",
                    log = v[i] == "CHL"))))
    }
    if (identical(input$cs_type, "hycom")) {
      v <- req(input$cs_hy_vars); y <- input$cs_hy_years; arch <- input$cs_hy_arch %||% "continuous"
      lab <- paste(vapply(v, function(k) HY[[k]]$label, ""), "(HYCOM)")
      nm <- if (nzchar(trimws(input$cs_name %||% ""))) trimws(input$cs_name) else paste("HYCOM:", paste(vapply(v, function(k) HY[[k]]$label, ""), collapse = ", "))
      return(list(id = cs_id(), name = nm, short = nm, provider = if (nzchar(trimws(input$cs_provider %||% ""))) trimws(input$cs_provider) else "HYCOM consortium (tds.hycom.org), read with datamatch",
                  what = if (arch == "GLBv53X") "HYCOM + NCODA GOFS 3.1 reanalysis (GLBv0.08 expt_53.X), 12:00 UTC snapshots"
                         else "HYCOM + NCODA GOFS 3.1 reanalysis to 2015, then operational runs, 12:00 UTC snapshots",
                  access = input$cs_access, use = if (input$cs_access == "private") "Private: keep on this machine, do not share" else "Public; cite HYCOM (Chassignet et al. 2007)",
                  source = list(type = "datamatch", service = "hycom", archive = arch, vars = as.list(v),
                                years = if (y[1] == y[2]) y[1] else as.list(y), step_days = as.integer(input$cs_hy_step)),
                  layers = lapply(seq_along(v), function(i) list(id = tolower(v[i]), label = lab[i], units = sub("^degrees C$", "°C", HY[[v[i]]]$units),
                    stat = "mean", value = v[i], palette = unname(HY_PAL[v[i]] %|NA|% "viridis")))))
    }
    if (identical(input$cs_type, "datamatch")) {
      v <- req(input$cs_dm_vars); y <- input$cs_dm_years; D <- DM_VARS[match(v, DM_VARS$name), ]
      nm <- if (nzchar(trimws(input$cs_name %||% ""))) trimws(input$cs_name) else paste(D$label, collapse = ", ")
      return(list(id = cs_id(), name = nm, short = nm, provider = if (nzchar(trimws(input$cs_provider %||% ""))) trimws(input$cs_provider) else "Copernicus Marine Service",
                  what = paste(sprintf("%s (%s)", D$label, D$product), collapse = "; "), access = input$cs_access,
                  use = if (input$cs_access == "private") "Private: keep on this machine, do not share" else "Public; Copernicus Marine license",
                  source = list(type = "datamatch", service = "copernicus", vars = as.list(v), years = if (y[1] == y[2]) y[1] else as.list(y)),
                  layers = lapply(seq_along(v), function(i) list(id = tolower(v[i]), label = D$label[i], units = sub("m3", "m³", sub("^degrees C$", "°C", D$units[i])),
                                                                 stat = "mean", value = v[i], palette = unname(DM_PAL[v[i]] %|NA|% "viridis")))))
    }
    req(input$cs_lat, input$cs_lon); static <- !nzchar(input$cs_date %||% "")
    id <- cs_id()
    src <- switch(input$cs_type,
      upload = , folder = list(type = "folder", pattern = "\\.(csv|tsv|txt)$", path = normalizePath(mustWork = FALSE,
        if (nzchar(input$cs_up_dest %||% "")) file.path(input$cs_up_dest, "Sea Data Explorer", id) else file.path(CONN_INBOX, id))),
      server = srv_src(),
      path = , cloud = { pth <- normalizePath(if (input$cs_type == "cloud") cloud_path() else path.expand(trimws(input$cs_path)), mustWork = FALSE)
               if (dir.exists(pth)) list(type = "folder", path = pth, pattern = "\\.(csv|tsv|txt)$") else list(type = "file", path = pth) },
      url = list(type = "url", url = trimws(input$cs_url), refresh_minutes = max(5, input$cs_minutes %|NA|% 60)))
    lay <- lapply(seq_along(input$cs_vals), function(i) { v <- input$cs_vals[i]
      lab <- trimws(input[[paste0("cs_vl_", i)]] %||% ""); un <- trimws(input[[paste0("cs_vu_", i)]] %||% "")
      list(id = tolower(gsub("[^A-Za-z0-9]+", "_", v)), label = if (nzchar(lab)) lab else v, units = un, stat = "mean", value = v) })
    if (isTRUE(input$cs_count)) lay <- c(lay, list(list(id = "records", label = "Number of records", units = "records", stat = "count")))
    nz <- function(k) { v <- input[[k]] %||% ""; if (length(v) && nzchar(v[1])) v }
    sv <- if (isTRUE(input$cs_sv) && !is.null(nz("cs_sv_sp")))
      Filter(Negate(is.null), list(species = nz("cs_sv_sp"), names = nz("cs_sv_nm"), species_list = if (length(input$cs_sv_list)) as.list(input$cs_sv_list),
           number = nz("cs_sv_num"), distance = nz("cs_sv_dist"), distance_units = if (!is.null(nz("cs_sv_dist"))) input$cs_sv_units,
           on_effort = if (!is.null(nz("cs_sv_eff")) && length(input$cs_sv_effv)) setNames(list(as.list(input$cs_sv_effv)), input$cs_sv_eff),
           sighting_lat = if (!is.null(nz("cs_sv_slat")) && !is.null(nz("cs_sv_slon"))) nz("cs_sv_slat"),
           sighting_lon = if (!is.null(nz("cs_sv_slat")) && !is.null(nz("cs_sv_slon"))) nz("cs_sv_slon"),
           clean = if (HAS_NARWCR && isTRUE(input$cs_sv_narwcr)) "narwcr",
           narwcr = if (HAS_NARWCR && isTRUE(input$cs_sv_narwcr)) list(legtype = as.list(as.integer(input$cs_sv_n_leg %||% "2")), max_beaufort = input$cs_sv_n_bf %|NA|% 3,
                                                                        min_visibility_nmi = input$cs_sv_n_vis %|NA|% 2, max_alt_m = if (identical(input$cs_sv_n_plat, "air")) 366 else NULL)))
    Filter(Negate(is.null), list(id = id, name = trimws(input$cs_name), short = trimws(input$cs_name), provider = trimws(input$cs_provider %||% ""),
         what = trimws(input$cs_name), access = input$cs_access,
         use = if (input$cs_access == "private") "Private: keep on this machine, do not share" else "Public",
         source = src, static = if (static) TRUE, columns = c(list(lat = input$cs_lat, lon = input$cs_lon), if (!static) list(date = input$cs_date)),
         dates = if (isTRUE(input$cs_dr_on) && length(input$cs_dr) == 2 && !anyNA(input$cs_dr)) list(from = format(input$cs_dr[1]), to = format(input$cs_dr[2])),
         survey = sv, layers = lay))
  })
  output$cs_yaml <- renderText({ s <- tryCatch(cs_spec(), error = function(e) NULL)
    if (is.null(s)) "Point to the data and pick its columns to see the connector." else yaml::as.yaml(s) })
  cs_msg <- reactiveVal(NULL); output$cs_msg <- renderUI(cs_msg())
  observeEvent(input$cs_show, bslib::nav_select("nav", "Explore"))
  observeEvent(input$cs_save, {
    s <- tryCatch(cs_spec(), error = function(e) NULL)
    if (is.null(s)) { cs_msg(div(class = "alert alert-warning py-2 small mt-2", switch(input$cs_type,
      datamatch = if (is.null(DM_VARS)) "Install datamatch first (see the checklist above)." else "Pick at least one variable.",
      erddap = if (is.null(ERD)) "Install datamatch first (see the note above)." else "Pick at least one variable.",
      hycom = if (is.null(HY)) "Install datamatch first (see the note above)." else "Pick at least one variable.",
      obis = "Type at least one scientific name and press Enter.",
      server = "Press Look on the server, then check the columns.",
      "Point to the data and check its columns first."))); return() }
    if (!nzchar(s$name)) { cs_msg(div(class = "alert alert-warning py-2 small mt-2", "Give the source a name.")); return() }
    bad <- check_spec(s)
    if (length(bad)) { cs_msg(div(class = "alert alert-danger py-2 small mt-2", paste(bad, collapse = "; "))); return() }
    if (file.exists(file.path(CONN_DIR, paste0(s$id, ".yml")))) {
      cs_msg(div(class = "alert alert-warning py-2 small mt-2", sprintf("A source named '%s' is already connected (connectors/%s.yml): choose another name.", s$name, s$id))); return() }
    if (input$cs_type %in% c("upload", "folder")) {
      dir.create(s$source$path, recursive = TRUE, showWarnings = FALSE)
      u <- cs_up(); file.copy(u$datapath, file.path(s$source$path, u$name), overwrite = TRUE)
    }
    path <- write_spec(s, CONN_DIR)
    if (s$source$type %in% c("datamatch", "obis") || identical(s$survey$clean, "narwcr")) {   # long download or cleaning: in a separate R process; the 30-second check loads the result
      b <- tryCatch(build_in_background(path, G, MONTHS, CONN_OUT, source_fingerprint(read_spec(path)), ROOT), error = function(e) e)
      if (inherits(b, "error")) { cs_msg(div(class = "alert alert-danger py-2 small mt-2", sprintf("Saved connectors/%s.yml, but the download could not start: %s", s$id, conditionMessage(b)))); return() }
      last_sig <<- conn_sig(); conns(load_conns())
      cs_msg(div(class = "alert alert-info py-2 small mt-2", if (s$source$type == "obis") sprintf("Downloading '%s' from OBIS. ", s$name)
                 else if (identical(s$survey$clean, "narwcr")) sprintf("Reading '%s' and cleaning it with narwcr. ", s$name)
                 else sprintf("Downloading '%s' with datamatch: %s. ", s$name, paste(unlist(s$source$vars), collapse = ", ")),
        "The app stays usable; the layers appear in the layer list when it finishes. Progress is under Sources you added, above."))
      return()
    }
    b <- build_source(path, G, MONTHS, CONN_OUT)
    last_sig <<- conn_sig(); conns(load_conns())
    if (b$status == "ok") {
      cs_msg(div(class = "alert alert-success py-2 small mt-2", sprintf("Connected '%s': %s. Its layers are in the layer list under '%s'. ",
        s$name, b$message, sprintf("%s — %s", s$name, if (nzchar(s$provider)) s$provider else "connected source")),
        actionLink("cs_show", "Show it on the map →", style = "font-weight:600"),
        if (input$cs_type %in% c("upload", "folder")) div(sprintf("%d file%s copied to %s; new files saved there are picked up automatically.",
                                                   nrow(cs_up()), if (nrow(cs_up()) == 1) "" else "s", s$source$path))))
      want_layer(sprintf("src:%s:%s", s$id, s$layers[[1]]$id))
    } else cs_msg(div(class = "alert alert-danger py-2 small mt-2", sprintf("Saved connectors/%s.yml, but it did not build: %s", s$id, b$message)))
  })

}

shinyApp(ui, server)
