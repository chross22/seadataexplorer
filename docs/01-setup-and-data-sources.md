# Sea Data Explorer: setup and connecting data sources

*C. H. Ross. 2026-12-07. Private: not for publication or distribution.*

## 1. Scope

This chapter describes how to install the Sea Data Explorer from a copy with no data in it, set it to a region, and
connect an organization's own data sources: environmental fields, zooplankton samples, and whale surveys. It covers
the region settings, the connector file that describes a source, one worked case per kind of data, keeping sources
up to date, and sharing the app. The app itself (maps, areas, periods, charts, report) is explained in its own
*How to use* tab and guided tour.

Terms used throughout:

| Term | Meaning |
|---|---|
| Grid | The squares every value is placed on: a fixed cell size (1/12° by default, about 8 km) over the region's bounds |
| Time axis | One entry per calendar month between a first and a last month |
| Layer | One mapped quantity, such as sea surface temperature or whales per 100 km |
| Source | One data set (a file, a folder of files, or a web address) that provides one or more layers |
| Connector | A short text file in `connectors/` that says where a source is, which columns hold position and date, and which layers to make from it |
| Record | One row of a source: a sample, a tow, a survey segment, a sighting, or a grid value in one month |

## 2. What the copy contains

The copy is written by `scripts/make_template.sh` in the original repository and is sent as a folder or a zip file.
It holds code, settings and documentation only. It holds no data files and no built layers, and its `connectors/`
folder is empty.

| Path | Contents |
|---|---|
| `app.R` | Launcher: starts the app from the top folder |
| `.Rprofile` | Opens the app in the web browser when started from a terminal (Section 3) |
| `app/app.R`, `app/www/` | The app, its scripts, styles and icons |
| `app/data/` | Empty. Built layers are written here (`app/data/sources/`), uploaded places in `app/data/places/` |
| `R/connectors.R` | Reads a connector's data, places each record on the grid, builds its layers |
| `R/region.R` | Reads `config/region.yml` |
| `R/places.R` | Reads uploaded places (shapefiles, GeoJSON, KML, coordinate tables) and puts them on the grid (Section 4.1) |
| `config/region.yml` | Region name, bounds, cell size, time axis and named places (Section 4) |
| `connectors/` | One `.yml` connector per source (Section 5) |
| `scripts/refresh_sources.R` | Rebuilds sources outside the app (Section 7) |
| `scripts/grid_to_csv.R` | Converts gridded files (NetCDF, GeoTIFF) to a table a connector reads (Section 6.1.3) |
| `docs/examples/` | One example connector per kind of data, with placeholder paths |

## 3. Installing and running

R 4.1 or later is required (the copy was tested with R 4.6.1). The packages are installed once:

```r
install.packages(c("shiny", "bslib", "data.table", "leaflet", "plotly", "DT", "officer", "yaml", "viridisLite",
                   "RColorBrewer", "htmltools", "base64enc", "curl", "jsonlite", "terra", "sys", "sf", "remotes"))
```

`terra` is needed only by `scripts/grid_to_csv.R`. The app is started from the copy's top folder:

```
Rscript -e 'shiny::runApp()'
```

or, in RStudio, by opening `app.R` in the top folder (or `app/app.R`) and pressing *Run App*. The top-level `app.R` is a
launcher for `app/`; `shiny::runApp("app")` starts the same app. The copy's `.Rprofile` makes the app open in
the default web browser when started from a terminal in the top folder; R started from a terminal is not interactive,
and Shiny otherwise starts the app without opening a browser. The `.Rprofile` reads the user's own `~/.Rprofile` first.
The app is also reached at the address printed after *Listening on* (for example `http://127.0.0.1:4321`). It stops
when the terminal command is stopped (Ctrl-C). With no source connected, the Explore and Compare tabs
show the message *No data connected yet* and a button to the Data tab. The map, time window and tour work from the
start; layers appear as sources are connected.

## 4. Setting the region

The grid and time axis are set in `config/region.yml`. The copy ships with the Gulf of Maine settings as a starting
point.

| Field | Meaning | Example |
|---|---|---|
| `name` | Shown in the title bar and the How to use tab | `Gulf of Maine` |
| `bounds.west`, `east`, `south`, `north` | Edges of the map in decimal degrees; west of Greenwich is negative | `-71.04167`, `-65.54167`, `41.625`, `45.29167` |
| `resolution` | Cell size in degrees: a number or a fraction | `"1/12"` |
| `months.from`, `months.to` | First and last month of the time axis, `YYYY-MM` | `2003-01`, `2026-06` |
| `places` | Optional: name → `[west, east, south, north]`, offered under *Named places* as ready-made areas | `Jordan Basin: [-68.00, -67.20, 43.20, 43.80]` |

Rules for choosing the settings:

1. The cell size sets the finest detail the map can show. Every record is credited to the cell it falls in; the app
   then offers squares of 1, 2, 3 and 6 cells. For monthly model or satellite fields, the cell size of those fields
   is the natural choice (1/12° for Copernicus GLORYS12).
2. Records outside the bounds or outside the time axis are dropped when a source is built. The Data tab reports how
   many rows of each source were placed on the map.
3. The number of cells is (east − west) / resolution × (north − south) / resolution; the Gulf of Maine default has
   66 × 44 = 2,904. The map draws one square per cell at the finest square size, so a much larger grid draws more
   slowly; a coarser `resolution` or smaller bounds keep it quick.
4. After `config/region.yml` is changed, the app is restarted and every source is rebuilt, because built layers store
   cell numbers of the old grid:

   ```
   Rscript scripts/refresh_sources.R --force
   ```

The app has no land mask of its own. Every cell counts as ocean, and cells with no data are drawn transparent over the
base map.

### 4.1 Uploaded places

Places with real boundaries, such as lobster management zones, closed areas or lease areas, are added from a file in
the app: Compare places & times → 1 Areas → 📍 Named places → *＋ Add places from a file*. Each polygon becomes a named
place made of the grid squares whose centers fall inside it. A polygon too small to hold any square's center takes the
squares it overlaps. Features with the same name are merged into one place. Places are then used like the places in
`config/region.yml`: one click adds a place to the area being marked, several can be combined in one area, and each
place is offered by name in the Compare question and the chart place lists, grouped under its set's name.

| Format | What to upload | How places are named |
|---|---|---|
| Shapefile | The `.shp`, `.shx`, `.dbf` and `.prj` files together, or one `.zip` holding them | A column chosen in the dialog (a name-like column is suggested) |
| GeoJSON, KML, KMZ, GeoPackage | One file | As for shapefiles |
| CSV of corners | Columns `name`, `lon`, `lat`: one row per corner, in drawing order; an optional `part` column splits a place into several polygons | The `name` column (or `zone`, `area`, `label`, `id`) |
| CSV of boxes | Columns `name`, `west`, `east`, `south`, `north` (or `lon_min`, `lon_max`, `lat_min`, `lat_max`): one rectangle per row | As above |
| CSV of WKT | Columns `name` and `wkt` holding `POLYGON` or `MULTIPOLYGON` text | As above |

Shapes in any coordinate system with a `.prj` (or a CRS in the file) are reprojected to longitude and latitude
(WGS84). A shapefile without a `.prj` is read as longitude and latitude, with a warning. Tables are read as decimal
degrees, WGS84, west of Greenwich negative. Shapes are read with the sf package (Reference 10); point-in-polygon tests
are planar in longitude and latitude, which at this scale moves a boundary by well under one square.

Before a set is kept, the dialog lists each place with its number of squares and its area in km². A place outside the
map's squares is kept but cannot be marked. *Add these places* saves the set as `app/data/places/<id>.rds`, which holds
each place's squares and a simplified outline, not the uploaded file. Saved sets are offered to everyone using the app
and, like all of `app/data/`, are not committed to git. While a set exists, its outlines and names are drawn on the
Areas map (the checkbox *Show outlines of uploaded places* turns them off). *Remove* next to a set's name deletes its
saved copy after confirmation; areas already marked with its places keep their squares.

Squares are fixed by the grid. After the region's grid is changed (Section 4, rule 4), each set is uploaded again, since
its saved squares belong to the old grid.

## 5. How a connector works

A connector is a YAML file in `connectors/`, named `<id>.yml`. It holds no code: column names, value lists and dates
only. The app reads every connector, places each record in its grid cell and month, and writes the result to
`app/data/sources/<id>.rds`.

### 5.1 Fields

| Field | Required | Meaning |
|---|---|---|
| `id` | yes | Lower-case letters, digits and `_`; the file name without `.yml` |
| `name` | yes | Shown as the group heading in the layer list |
| `short`, `provider`, `what` | no | Shown on the source badge and in the Data tab's list of sources |
| `access`, `use` | no | `public` or `private`, and the terms of use shown with the data. Private sources are marked in red wherever their values appear, including in reports |
| `source.type` | yes | `file` (one file), `folder` (every CSV, TSV or TXT file in a folder, read together), `url` (an `https`, `http`, `ftp` or `ftps` address, or a share link), `server` (a file or folder on a server reached over SFTP, Section 6.6), `datamatch` (a download of environmental fields, Section 6.1.1), or `obis` (species occurrence records from OBIS, Section 6.7) |
| `source.path` / `source.url` | yes, except `datamatch` and `obis` | Where the data are. For `server`, `path` is the file or folder on the server |
| `source.host`, `source.port`, `source.key` | `server` only | `user@host`; the SSH port (default 22); an SSH key file (default: the user's own keys) |
| `source.service`, `source.vars`, `source.years`, `source.dataset`, `source.step_days` | `datamatch` only | What to download (Section 6.1.1) |
| `source.taxa`, `source.years`, `source.bbox`, `source.refresh_days` | `obis` only | Scientific names; first and last year; `[west, south, east, north]` (default: the map area); days between fetches (default 30). Section 6.7 |
| `survey` | no | A track-and-sightings survey table: species, effort and sighting columns (Section 6.3.1) |
| `layers[].where` | no | Column → values; only matching rows count toward that layer, e.g. `where: {Species: [Humpback whale]}` |
| `source.pattern` | no | For a folder: which files to read (a regular expression); default `\.(csv\|tsv\|txt)$` |
| `source.delimiter` | no | Column separator; detected when omitted |
| `source.refresh_minutes` | no | For a web address that gives no change marker: how often to fetch again (default 60) |
| `columns.lat`, `columns.lon`, `columns.date` | yes, except `datamatch` and `obis`; no `date` when `static` | The columns holding latitude, longitude (decimal degrees) and date |
| `static` | no | `true` for a field that does not change with time, such as depth: no date column; each square's value is shown in every month |
| `columns.date_format` | no | Needed only when dates are not in a common form, e.g. `"%d/%m/%Y"` |
| `filter` | no | Column → list of values to keep, e.g. `species: [Fin whale, Humpback whale]`. Values are compared as text |
| `dates.from`, `dates.to` | no | Keep only records dated in this range (`YYYY-MM-DD`). Applied as soon as the table is read, before narwcr cleaning and survey effort, so a long archive is cleaned only for the years wanted. The form's *Read only a range of dates* sets it, showing the span the file covers |
| `layers` | yes, unless `survey` | One entry per map layer (Section 5.2) |

### 5.2 Layers and how values are summarized

Every layer is stored as a numerator and a denominator for each cell and month. Every value the app shows, whether a
square over a time window, a marked area, one month, or a bin of another layer, is the sum of the numerators divided
by the sum of the denominators over everything it covers.

| `stat` | Numerator | Denominator | Shown as | Use for |
|---|---|---|---|---|
| `mean` | `value` | 1 per record | Mean of `value` over the records | Environmental fields, densities per sample |
| `ratio` | `value` | `per` | `scale` × total `value` / total `per` | Rates over effort: animals per 100 km, detections per hour |
| `sum` | `value` | none | Total of `value` | Effort (km, hours), animals counted |
| `count` | 1 per record | none | Number of records | Samples taken, sightings reported |

Layer fields:

| Field | Meaning |
|---|---|
| `id` | Lower-case letters, digits and `_`, unique within the connector |
| `label`, `units` | Shown in the layer list, on the map legend and on charts |
| `stat` | One of the four above |
| `value` | A column, or a list of columns added together row by row (`[col_a, col_b]`) |
| `per` | For `ratio`: the effort column, or a list of columns added together |
| `scale` | For `ratio`: a multiplier, e.g. `100` for "per 100 km" |
| `log` | `true` colors the map on a log scale, for values spanning several orders of magnitude |
| `palette` | Not used by the map: its colors are chosen in the sidebar (*Map colors*: viridis by default, magma, inferno, plasma, cividis, mako, rocket, turbo, blue–white–red, or grayscale). Accepted for compatibility |

Rows with an empty `value` or `per` are left out of that layer only. A `ratio` pools before dividing, so a square with
many km of survey weighs more than a square with few, and an area's rate is total animals over total km, not a mean of
square rates.

## 6. Connecting each kind of data

Each case below has an example connector in `docs/examples/`. To use one, copy it into `connectors/`, change
`source.path` and the column names to match the data, and save. The running app picks it up within 30 seconds, or at
once with *Check for new data now* on the Data tab.

### 6.1 Environmental fields

Monthly gridded fields (temperature, salinity, chlorophyll, wind, currents, depth) come from models and satellites.
They are connected in one of two ways:

| Route | Use when | Section |
|---|---|---|
| Download with datamatch: Copernicus Marine | One of the 25 Copernicus Marine model and satellite variables; needs a free account | 6.1.1, 6.1.2 |
| Download with datamatch: NOAA ERDDAP | Satellite sea surface temperature (MUR, from 2002) or chlorophyll (VIIRS); no account | 6.1.1 |
| Download with datamatch: HYCOM | A second, independent ocean model (temperature, salinity, sea surface height, currents, at the surface and the bottom), 1994 to 2024; no account | 6.1.1 |
| Convert files | The files are already on the computer, or come from another provider | 6.1.3 |

Gridded fields are usually too large for the form's upload. Neither route uploads them.

#### 6.1.1 Downloading with datamatch

The datamatch R package [4] downloads Copernicus Marine products over a bounding box and time range. A connector of
type `datamatch` names the variables and years. The bounding box is the region's (Section 4), with a margin of two grid
squares. Each month is averaged onto the app grid where the product is finer than the grid, and interpolated
(bilinear) where it is coarser. The form writes such a connector: in the Data tab, *Add a data source*, choose
*Download environmental data (Copernicus Marine, with datamatch)*, pick the variables and years, and choose *Connect
this source*.

```yaml
id: copernicus_sst_mld
name: Sea surface temperature, Mixed layer depth
provider: Copernicus Marine Service
source:
  type: datamatch
  service: copernicus
  vars: [SST, MLD]           # names from datamatch::variable_dictionary()
  years: [2023, 2024]        # first and last year; one number for one year
  months: [1, 2, 3]          # optional; default all twelve
  depth: [0, 1]              # optional, metres below the surface; default [0, 1]
layers:
  - {id: sst, label: Sea surface temperature, units: °C, stat: mean, value: SST, palette: inferno}
  - {id: mld, label: Mixed layer depth, units: m, stat: mean, value: MLD, palette: mako}
```

The form's *Download: NOAA satellite, ERDDAP (no account)* choice writes the ERDDAP form of the connector. ERDDAP
products are daily; each month's value is the mean of its days, optionally of every 3rd, 5th or 10th day only
(`step_days`), which shortens the download in proportion. Days are requested five at a time and added into monthly
sums, so a long record is not held in memory at once.

```yaml
source:
  type: datamatch
  service: erddap
  dataset: MUR               # MUR (SST, SST_ERROR, ICE; 0.01°, from 2002), VIIRSCHL (CHL, from 2020), VIIRSCHL2018
  vars: [SST]
  years: [2023, 2024]
  step_days: 5               # optional; default 1 (every day)
layers:
  - {id: sst, label: Sea surface temperature (satellite), units: °C, stat: mean, value: SST, palette: inferno}
```

| Product | Download time over the Gulf of Maine, tested | Compared with the Copernicus layer, June 2024 |
|---|---|---|
| MUR SST, every 5th day | 13 s per month | Correlation 0.90 across 2,023 squares; MUR 0.5 °C cooler on average |
| VIIRS chlorophyll, every day | 28 s per month | Spearman correlation 0.98 across 1,307 squares |

MUR measures the foundation temperature, below the daily warm skin, and is a gap-free analysis; a model's sea surface
temperature is its top level. The two are related but not interchangeable. Datasets and their references are listed
by `datamatch::erddap_datasets()`.

The form's *Download: HYCOM ocean model (no account)* choice writes the HYCOM form. HYCOM + NCODA GOFS 3.1 [9] is read
over OPeNDAP from tds.hycom.org with `datamatch::accessHYCOM()`. Its grid (0.08° in longitude, 0.04° in latitude) is
finer than a 1/12° square, so the points in each square are averaged. HYCOM publishes instantaneous fields every three
hours and no daily or monthly mean; a day is the 12:00 UTC snapshot, and a month is the mean of the days read
(`step_days`, as for ERDDAP).

```yaml
source:
  type: datamatch
  service: hycom
  archive: continuous        # GLBv53X: the 1994-2015 reanalysis only; continuous: then the operational runs to 2024-09-05
  vars: [SST, BOTT, BOTS]    # names from datamatch::hycom_variables(): SST, SSS, BOTT, BOTS, SSH, UO, VO, UO_BOTTOM, VO_BOTTOM
  years: 2015
  step_days: 10
layers:
  - {id: sst, label: Sea surface temperature (HYCOM), units: °C, stat: mean, value: SST, palette: inferno}
  - {id: bots, label: Bottom salinity (HYCOM), units: PSU, stat: mean, value: BOTS, palette: mako}
```

| Term | Meaning |
|---|---|
| Reanalysis (`GLBv53X`) | One run of the model over 1994 to 2015, internally consistent |
| Operational runs | The model as it ran at the time, in a chain of shorter experiments to September 2024. With `archive: continuous` each day is read from the reanalysis where it reaches and from the earliest operational run after that; the change of run is a discontinuity in how values were made, and can show as a step in a series |
| Snapshot | One instant of the model; on a tidal shelf a 12:00 UTC value is not the day's mean |

HYCOM is a different model from Copernicus GLORYS12. Agreement between the two is evidence about a result that either
alone is not; a HYCOM layer is labelled *(HYCOM)* so the two are never confused. HYCOM gives bottom salinity as a field,
which GLORYS12 does not.

No `columns` are given: the downloaded records have `lon`, `lat`, `date` and one column per variable. Variables from
different Copernicus products (for example `SST` from the physics reanalysis and `CHL` from the ocean-colour product)
are fetched in separate requests; they are best added as separate sources.

The download runs in a separate R process. The app stays usable, the connector shows *Downloading* under *Connected
sources*, and the layers appear when it finishes. Two variables for one year over the Gulf of Maine took 30 seconds in
testing; decades of several variables take longer. datamatch keeps the downloaded files in its cache, so a connector
rebuilt with the same request does not download again. A datamatch connector is fetched again only when its file
changes, for example when `years` is extended.

#### 6.1.2 Copernicus Marine account

Copernicus Marine data are free, but every download needs an account, and the download program has to be installed
and logged in on the computer that runs the app. The form's datamatch option shows three checks (datamatch installed,
Toolbox found, logged in) and a *How to set up Copernicus access* button with the same steps as this section.

1. Register at <https://data.marine.copernicus.eu/register> and confirm the e-mail.
2. Install the Copernicus Marine Toolbox, a Python program, in a terminal (on Windows, the Anaconda Prompt):
   `pip install copernicusmarine`, or `conda install -c conda-forge copernicusmarine`. Installation help is in the
   Copernicus Marine help center [5].
3. Log in once: `copernicusmarine login`, then the account's username and password. The login is saved in
   `~/.copernicusmarine/` and used for every download.
4. Install datamatch in R: `install.packages("remotes")`, then `remotes::install_github("chross22/datamatch")`.
5. If the app does not find the Toolbox (common when R is started from RStudio rather than a terminal, which gives R a
   different search path), find its location with `which copernicusmarine` (Windows: `where copernicusmarine`) and
   add to the file `.Rprofile` in the home folder:
   `options(datamatch.copernicusmarine = "/full/path/to/copernicusmarine")`.
6. Restart the app and choose *Check again*.

| Message | Cause | Correction |
|---|---|---|
| *The datamatch package is not installed* | Step 4 not done | Install datamatch; restart the app |
| ✗ *Copernicus Marine Toolbox found* | The Toolbox is not installed, or not on R's search path | Step 2, then step 5 |
| ✗ *Logged in to Copernicus Marine* | No saved login | Step 3 |
| A connector shows *Error* mentioning credentials or login | Wrong or expired username or password | Run `copernicusmarine login` again |
| *The download stopped before finishing* | The download process ended early (network, login, or the computer slept) | Read the message and `app/data/sources/<id>.log`; choose *Check for new data now* to try again |

#### 6.1.3 Converting files

Files already on the computer, usually NetCDF or GeoTIFF, are converted to tables with
`scripts/grid_to_csv.R`. It crops each file to the region, averages it onto the app grid, dates each layer from the
file's time stamp (or a `YYYY-MM` or `YYYY-MM-DD` date in the file name), averages layers that fall in the same month,
and writes one row per cell and month:

```
Rscript scripts/grid_to_csv.R --var sst --layer thetao --out data/environment/sst.csv  /path/to/copernicus/*.nc
Rscript scripts/grid_to_csv.R --var sss --layer so     --out data/environment/sss.csv  /path/to/copernicus/*.nc
```

`--layer` names the variable inside a multi-variable NetCDF file; `--var` names the column written. Each variable goes
to its own file in one folder. The connector reads the folder and makes one `mean` layer per column
(`docs/examples/environment_monthly_fields.yml`):

```yaml
source:
  type: folder
  path: /full/path/to/data/environment
columns: {lat: lat, lon: lon, date: date}
layers:
  - {id: sst, label: Sea surface temperature, units: °C, stat: mean, value: sst, palette: inferno}
  - {id: sss, label: Sea surface salinity, units: PSU, stat: mean, value: sss, palette: mako}
```

Rows from `sst.csv` have no `sss` value and are left out of the salinity layer, and the reverse, so the two files share
one connector. New months are added by converting the new files into the same folder. A field already held as a table
(one row per grid point and month, with longitude, latitude, date and value columns) needs no conversion.

A static field such as depth is converted the same way with any one date inside the time axis; it then shows in that
month only.

### 6.2 Zooplankton and other samples

Samples taken at stations (net tows, water samples, trawls) are tables with one row per sample, a position, a date,
and one column per taxon or measurement. Each taxon becomes a `mean` layer: the mean over the samples in a square, area
or month (`docs/examples/zooplankton_tows.yml`):

```yaml
layers:
  - {id: calfin, label: Calanus finmarchicus, units: animals / 100 m³, stat: mean,
     value: calanus_finmarchicus_100m3, log: true}
  - {id: copepods, label: Calanus and Pseudocalanus together, units: animals / 100 m³, stat: mean,
     value: [calanus_finmarchicus_100m3, pseudocalanus_100m3], log: true}
  - {id: tows, label: Number of tows, units: tows, stat: count}
```

A list under `value` adds taxa together within each sample before averaging, which gives group totals. The `count`
layer shows how many samples each average rests on; it is worth keeping for every sampled source, because most squares
are visited only a few times. The data must hold one row per sample in wide form (one column per taxon). Data in long
form (one row per sample and taxon) are filtered to one taxon per connector with `filter`, or reshaped to wide form
before connecting.

### 6.3 Whale surveys with effort

A survey that records where observers looked (line transects from vessels or aircraft) supports rates: animals seen per
distance or time on watch. The connector needs both in the same rows. The usual form is a segment table, one row per
stretch of track on watch, with its midpoint, date, length and the animals seen on it
(`docs/examples/whale_survey_segments.yml`):

```yaml
columns: {lat: mid_lat, lon: mid_lon, date: date}
filter:
  on_effort: [1]
layers:
  - {id: rate, label: Whales per 100 km, units: animals / 100 km, stat: ratio, value: n_whales, per: km, scale: 100}
  - {id: effort, label: Survey effort, units: km on watch, stat: sum, value: km}
```

Segments of 10 km or less keep each segment within one or two cells. When effort (track) and sightings are kept in
separate files, they are joined into one table first: one row per track segment and one row per sighting, with `km`
set to 0 on sighting rows and `n_whales` set to 0 on track rows. Rows with an empty `km` or `n_whales` would be left
out of the rate. Species are chosen by a column of counts per species or group (one layer each), or by `filter` on a
species column with one connector per species group.

Rates are not corrected for detection: they combine where animals are with how easily they are seen (platform, sea
state). The effort layer shows where a rate rests on many km.

#### 6.3.1 Track-and-sightings tables (NARWC format)

Survey exports in the NARWC format (Reference 7; read by the narwcr package, Reference 8), and others like them such as the Maine DMR exports, hold one row per
position fix along the track, with a sighting in the rows where the species column is filled. A `survey` block maps
such a table directly, without first building segments. The form's *Survey with sightings and effort* box writes it,
and is ticked when the table has a species column and a distance or effort column. Column names are guessed from the
NARWC handbook names and the aliases the narwcr package accepts (`narwcr::narwc_schema()`).

```yaml
columns: {lat: TrkLatitude, lon: TrkLongitude, date: TrkTime_UTC}
survey:
  species: SPECCODE
  names: Species
  species_list: [HUWH, FIWH, MIWH, RIWH]
  number: NUMBER
  distance: TrkDist_m
  distance_units: m
  on_effort: {LEGTYPE_BK: [1, 2, 3]}
  sighting_lat: S_LAT
  sighting_lon: S_LONG
layers: []
```

| Field | Meaning |
|---|---|
| `species` | Column naming the species of a sighting; a row where it is empty is track only |
| `names` | Optional column of species names, used for labels when `species` holds codes |
| `species_list` | Species that get layers; default the six seen most often. The form lists every species in the file with its number of sightings, counted over the whole file |
| `number` | Optional group-size column; blank or missing counts as 1 animal |
| `distance`, `distance_units` | Distance travelled since the previous fix (`m`, `km` or `nmi`). Without it no effort is computed |
| `on_effort` | Column → values marking rows on effort. narwcr's default is `LEGTYPE` 2 (line transect); the Maine DMR build counts `LEGTYPE_BK` 1, 2 and 3. Default: every row |
| `max_step_km` | Steps longer than this are gaps in the track, not effort (default 2) |
| `sighting_lat`, `sighting_lon` | Animal position; the fix position is used where blank |
| `clean`, `narwcr` | `clean: narwcr` cleans the table with narwcr first (Section 6.3.2) |

Each step's distance is credited to the square and month of the fix that ends it. The layers:

| Layer | Numerator / denominator | Reading |
|---|---|---|
| Survey effort (km on effort) | km on effort | Where and how much the survey looked |
| *Species*: seen in surveyed squares | square-months with an on-effort sighting / square-months with effort, × 100 | Presence against effort: 0 where surveyed and not seen, empty where not surveyed. Over a period or area, the share of surveyed square-months with a sighting |
| *Species*: animals per 100 km on effort | animals sighted on effort / km on effort, × 100 | Encounter rate |
| *Species*: sightings (all) | sightings on or off effort | Every record of the species, effort or not |

Without a distance column, each species gets its sightings and its animals, with no effort. Only the columns a
connector uses are read from the file: the Maine DMR export (901 MB, 150 columns, 1.34 million fixes) is read in
about 5 seconds.

#### 6.3.2 Cleaning with narwcr

With *Clean with narwcr first* (`clean: narwcr`), the table is passed through the narwcr package before mapping:

| Step | narwcr function | Effect |
|---|---|---|
| Standardize | `read_narwc()` | Columns renamed to the NARWC handbook names and converted to its units (for example `TrkDist_m` to `TRKDIST`, `TrkAltitude_m` to `ALT`); records without a position dropped |
| Fill | `fill_narwc()` | Survey-state columns left blank until they change (Beaufort, visibility, glare, cloud) filled within each file and day. Sighting columns are never filled |
| Flag effort | `flag_effort()` | On effort when `LEGTYPE` is in `narwcr.legtype`, Beaufort at most `max_beaufort` (default 3), visibility at least `min_visibility_nmi` (default 2 nmi) and, for aircraft, altitude below `max_alt_m` (366 m; `null` for ships). These are the CETAP criteria |

Only the columns narwcr uses are read (its own column mapping, applied to the header). Species names are kept from
the raw table, since narwcr keeps the code only. The cleaning runs in the background in the app. On the Maine DMR
export it took 22 seconds and 3.6 GB of memory, and gave 87,090 km on effort against 107,193 km without it: the
difference is effort in sea states above Beaufort 3 or visibility under 2 nmi.

### 6.4 Sightings without effort

Opportunistic reports, whale-watch logs and citizen-science records have no effort. They are mapped as counts
(`docs/examples/whale_sightings_only.yml`):

```yaml
columns: {lat: latitude, lon: longitude, date: sighting_date, date_format: "%m/%d/%Y"}
filter:
  species: [Humpback whale, Fin whale, North Atlantic right whale]
layers:
  - {id: reports, label: Sightings reported, units: sightings, stat: count}
  - {id: animals, label: Animals reported, units: animals, stat: sum, value: group_size}
```

Counts without effort show where animals were reported, which follows where people were. They are not comparable
between places as measures of abundance.

### 6.5 Adding a source from the app

The Data tab's *Add a data source* form connects a source without editing files. Its choices:

| Choice | Behavior |
|---|---|
| Upload files or a folder | *Files…* picks one or more files, *Folder…* a whole folder. Only `.csv`, `.tsv` and `.txt` files are kept; files with identical contents (by MD5) are kept once; repeated names are numbered. The files are copied to `data/incoming/<id>/`, or, with *Keep the files in* set to a cloud folder, to `Sea Data Explorer/<id>/` inside it; that folder then works as a watched folder. *Clear* empties both pickers. Uploads are limited to 2 GB in all |
| Cloud or network folder | A folder kept in step by OneDrive, Google Drive, Dropbox or Box, or a mounted network drive (Section 6.6). Browsed in the form; a file or the whole folder is read where it is |
| File path on this computer | A file or folder on the machine running the app, read where it is; changes to it are picked up. For data too large to upload |
| Web address or share link | A CSV served over `https`, `http`, `ftp` or `ftps`, or a OneDrive, SharePoint, Dropbox or Google Drive share link (Section 6.6) |
| Server (SFTP, with an SSH key) | A file or folder on a server; *Look on the server* lists it and reads the columns from the first file (Section 6.6) |
| Download: Copernicus Marine | Section 6.1.1; account setup, Section 6.1.2 |
| Download: NOAA satellite, ERDDAP | Section 6.1.1; no account |
| Download: HYCOM ocean model | Section 6.1.1; no account. Variables, model run (reanalysis only, or reanalysis then operational), years and the days read per month |
| Download: OBIS species records | Section 6.7; no account. *Check OBIS* reports, for each name, whether OBIS knows it and how many records it holds over the map area and the chosen years |

For tables, the columns are guessed and shown with the evidence for each guess, for the user to check. Longitude and
latitude are taken by name when a column is named so, and otherwise from the values: the numeric columns whose values
are valid coordinates and overlap the map area. The date is the first column whose values read as dates. A table
without a date column (a field such as depth) is connected as `static`. Files without a header row (columns `V1`,
`V2`, `V3`) are guessed from their values alone. Each value column chosen gets a layer name and units, suggested from
its name or values (a dateless column with values below zero over a wide spread is suggested as elevation) and edited
in the form. It previews the columns, guesses the latitude, longitude and date columns, makes a `mean` layer for each
value column chosen and, optionally, a `count` layer, shows the connector it will write, and on *Connect this source*
writes `connectors/<id>.yml` and builds it. Ratios, sums, filters, date ranges and log scales are then set by editing
that file.

The access choice starts as *Private: keep on this machine* for uploads, folders, web addresses and servers, which
usually hold the organization's own data, and as *Public* for the OBIS, ERDDAP, HYCOM and Copernicus Marine downloads. It is
changed in the form before *Connect this source*, or later in the connector's `access` and `use` fields.

A connected source is removed with *Remove* in its row of the *Sources you added* table: its connector file is deleted
and its layers leave the map at once. The data files are not touched.

### 6.6 Cloud folders, share links and servers

Data kept outside the computer running the app are reached in three ways.

| Where the data are | How the app reads them | Set up |
|---|---|---|
| OneDrive, Google Drive, Dropbox, Box | Through the provider's sync app, which keeps a folder on this computer in step with the cloud. The folder is read like any other; files the sync app adds or changes are picked up at the next check. Files kept online only are downloaded by the sync app when read | Install the provider's sync app and sign in. The folder then appears under *Cloud or network folder*. On macOS the app looks in `~/Library/CloudStorage`, on Windows in the `OneDrive` folders, and in the home folder for `Dropbox`, `Google Drive` and `Box` |
| A network drive (smb, afp, nfs, WebDAV) | As a folder, once connected in Finder or File Explorer | Connect the drive. Other folders, for example a Linux mount, are listed with `options(seadata.cloud_folders = c("Lab share" = "/mnt/lab"))` in `.Rprofile` |
| A share link to one file | Downloaded over `https` by the connector. `direct_url()` (in `R/connectors.R`) turns a OneDrive, SharePoint, Dropbox or Google Drive share link into its direct-download form | The link must be open to anyone who has it. A file shared only within an organization needs a sign-in, which the connector cannot give: read it from the synced folder instead |
| A server | Listed and fetched with the system `sftp` command (macOS, Linux and Windows 10 or later). Files are compared by name, size and time at each check | An SSH key: create one with `ssh-keygen -t ed25519` and add the public key (`~/.ssh/id_ed25519.pub`) to `~/.ssh/authorized_keys` on the server, or ask its administrator to. Passwords are not used or stored; a server is trusted on first contact and refused if its host key later changes |

Reports are saved to the same places: Report tab → *Save to a cloud folder or server* writes the web page and the Word
document to a cloud folder, a folder on this computer or a server (SFTP), and remembers the choice in
`app/data/prefs.rds`.

Private data placed in a cloud folder or on a server are copied to that service. The form warns when a private source
is kept outside the computer. Keep private data only where the organization allows them.

### 6.7 Species records from OBIS

The Ocean Biodiversity Information System (OBIS) gathers occurrence records of marine species from surveys, museum
collections and monitoring programs worldwide (Reference 6). An `obis` source downloads the records of named taxa over
the map area from the OBIS API (`api.obis.org/v3`), which needs no account.

```yaml
id: obis_right_whale_calanus
name: "OBIS: Eubalaena glacialis, Calanus finmarchicus"
provider: OBIS (Ocean Biodiversity Information System)
use: Public; cite OBIS and the source datasets
source:
  type: obis
  taxa: [Eubalaena glacialis, Calanus finmarchicus]
  years: [2015, 2020]
layers:
  - {id: eubalaena_glacialis, label: Records of Eubalaena glacialis, units: records, stat: sum, value: obis_eubalaena_glacialis}
  - {id: calanus_finmarchicus, label: Records of Calanus finmarchicus, units: records, stat: sum, value: obis_calanus_finmarchicus}
  - {id: records, label: "Records, all names", units: records, stat: count}
```

| Step | Rule |
|---|---|
| Names | Scientific names only; common names are not recognized. A genus, family or higher group includes every taxon under it in the WoRMS classification OBIS uses |
| Query | Per name: the map area's bounding box (or `source.bbox`) as a polygon, 1 January of the first year to 31 December of the last. Absence records and records OBIS's quality checks dropped are excluded (the API's defaults) |
| Paging | 10,000 records a request, ordered by record id, continued after the last id received |
| Date | The middle of the record's event date (`date_mid`); the first ten characters of `eventDate` when that is missing |
| Columns | `lon`, `lat`, `date`, `name` (as reported), `individuals` (the dataset's `individualCount`, often blank), and `obis_<name>` = 1 for each requested name the record falls under. A record under two requested names (a species and its genus) is kept once |
| Layers | The form makes one `sum` layer of `obis_<name>` per name (*Records of …*) and, for several names, a `count` layer of all records. A square-month with records of other names only is left empty for a name, not shown as 0 |
| Updates | Fetched again every `refresh_days` (default 30) to pick up newly published datasets, and whenever the connector file changes. The download runs in the background in the app |

OBIS records are presence records. Their number in a square reflects where surveys sampled and reported as much as
where the animal occurs, and survey coverage changes from year to year. Record counts are therefore not abundance, and
comparisons between places or years show reporting as well as the animal. For zooplankton and whales with effort, the
EcoMon-style samples and effort-based survey connectors (Sections 6.2 and 6.3) are the comparable measures.

## 7. Keeping sources up to date

| Step | Rule |
|---|---|
| Change detection | OBIS sources: the connector file, and a new fetch every `refresh_days` (default 30). Files and folders (cloud and network folders included): name, size and modification time of every input file. Servers: name, size and time of every remote file, listed over SFTP. Web addresses: the server's ETag or Last-Modified header, else a new fetch every `refresh_minutes` |
| In the app | Every 30 seconds the app rebuilds connectors whose data or connector file changed and reloads them, with a notification. *Check for new data now* on the Data tab runs the same check at once |
| Outside the app | `Rscript scripts/refresh_sources.R` rebuilds changed sources; `--force` rebuilds all; `--watch 60` keeps checking every 60 seconds. Suitable for a scheduled task |
| Failures | A source that fails to build keeps its last good layers and shows *Error* with the reason in the Data tab's *Sources you added* table |
| Removal | Deleting a connector file removes its layers at the next refresh |

A folder source is the simplest way to grow a data set: each new file dropped into the folder is read with the others
at the next check.

## 8. Sharing the app

The app runs R on a server: it cannot be hosted as a static web page (for example GitHub Pages). Options:

| Option | Access | Notes |
|---|---|---|
| Each user runs it on their own computer | Whoever has the folder | Simplest. Data stay on that computer |
| An institutional Posit Connect or Shiny Server | Institutional login | Ask the institution's IT or research computing group |
| shinyapps.io (Posit) | Password-protected apps need a paid plan | Files written on the server (connectors added from the form) do not persist between restarts; connect sources by editing `connectors/` before deploying |
| A small virtual server running Shiny Server behind a password | Password set by the administrator | Full control; needs upkeep |

Private sources (`access: private`) are marked in the app and in reports, but the app does not restrict who sees them:
anyone who can open the app sees every layer. Private data belong only on a machine or server that every user is
entitled to see them on.

### 8.1 Keeping the copy in a git repository

The copy can be kept in a private git repository (for example on GitHub) and cloned by each user. The repository then
holds the code, the region settings, the guide and the connector files; it holds no data. The copy's `.gitignore`
excludes:

| Excluded | Reason |
|---|---|
| `app/data/` (except `.keep`) | Built layers, rebuilt from the connectors on each machine |
| `data/` at the top of the copy | Converter output (Section 6.1.3) and files uploaded from the form (Section 6.5) |
| `.csv`, `.tsv`, `.txt`, `.xlsx`, `.xls`, `.nc`, `.nc4`, `.tif`, `.tiff`, `.rds`, `.RData`, `.parquet` anywhere | Data files placed elsewhere in the copy by mistake |

Data files are kept outside the copy or under `data/`, and connectors point at them by full path. Connector files are
committed. A `path` in a connector is valid only on the machine it names, so each user either keeps data at the same
path or edits the `path` field locally. A user whose data must not be seen by other users of the repository keeps that
connector uncommitted (`git update-index --skip-worktree connectors/<id>.yml`) or outside the repository.

`git status` is checked before each commit: no data file is listed. GitHub refuses files over 100 MB, which most
NetCDF collections exceed. Updates to the app are taken with `git pull`; data and built layers are not touched by it.
Local edits to `app/app.R` can conflict with updates.

## 9. Troubleshooting

| Symptom | Cause | Correction |
|---|---|---|
| Started from a terminal, no browser window opens and no error is shown | `Rscript` runs R non-interactively, so Shiny does not open a browser by default; `.Rprofile` is read only from the folder R is started in | Start R in the copy's top folder, where `.Rprofile` opens the browser; or add `launch.browser = TRUE`; or open the address printed after *Listening on* |
| The app stops at start with *No grid* | `config/region.yml` is missing or unreadable | Restore it from the copy; check the indentation of `bounds` |
| A source shows *Error: column not found* | A column name in the connector does not match the file's header | Copy the header exactly, including capitals |
| *dates in column could not be read* | Dates are in an unusual form | Set `columns.date_format`, e.g. `"%d/%m/%Y"` or `"%d-%b-%y"` |
| Few rows placed on the map | Records outside the bounds or time axis, longitudes east-positive in the west, or rows removed by `filter` or `dates` | Check longitudes are negative west of Greenwich; widen `bounds` or `months` |
| A layer is blank in the chosen window | No records in those years and months | The time window panel states how many months have data for the layer |
| Layers in the wrong place after changing the region | Built layers hold the old grid's cell numbers | Restart the app and run `Rscript scripts/refresh_sources.R --force` |
| `grid_to_csv.R` reports *no date* | The file has no time stamp and no date in its name | Rename files to include `YYYY-MM` |

## 10. Limitations

1. Values are monthly. Records are credited to their calendar month; finer timing is not kept.
2. Each record is credited to the single cell holding its position. A long survey segment or tow is not split between
   the cells it crosses.
3. Connectors read tables only. Gridded files are downloaded with datamatch (Copernicus Marine variables only, Section
   6.1.1) or converted first (Section 6.1.3).
4. A `ratio` needs its numerator and denominator in the same rows (Section 6.3); rates across two sources are not
   computed.
5. There is no land mask; cells over land are empty rather than hidden.
6. The app has no user accounts. Access to the app is access to every connected source.
7. A server is reached with an SSH key only. Servers that accept only a password, and cloud storage without a sync app
   (for example a SharePoint library not synced to the computer), are not read directly.
8. OBIS layers count presence records (Section 6.7). They carry no sampling effort and are not abundance.
9. An uploaded place is a set of whole squares (Section 4.1). Its edge follows the grid, not the polygon's line, so a
   narrow zone, or the part of a zone along its boundary, is resolved only to one square (about 8 km at 1/12°).

## 11. Verification performed

The copy was written with `scripts/make_template.sh` and checked on 2026-12-07:

| Test | Result |
|---|---|
| The copy contains no `.rds`, `.csv`, `.tsv`, `.nc` or `.xlsx` files | Passed (the script refuses to write the zip otherwise) |
| The app starts with no sources and no built data | Passed: *No data connected yet* shown on Explore and Compare; no errors in the server log |
| Survey-specific panels, tabs and tour steps of the original app are absent | Passed: no marine mammal or zooplankton options, no sightings tabs; the tour skips its two survey steps |
| `grid_to_csv.R` on six monthly Copernicus GLORYS12 files (January to June 2024) | 12,468 cell-months written; values agree with the original app's own build to within 0.0001 °C on the 12,144 cells both hold |
| The four example connectors, built from the converted fields and from made-up test files | All built; every layer drawn on the map, Over time, Seasonal cycle, Layers & areas, Relationship and Area profiles without errors |
| Whole-map figures against figures computed directly from the files | Whales per 100 km 7.89, effort 1,242 km, 29 sightings reported, 60 animals, mean temperature 6.89 °C: all equal |
| A source added through the Data tab's form | Connector written and built; its layers appeared in the layer list |
| Folder upload (2026-12-08): two files of the same name, one notes file | Both tables copied (the second renamed), 5 of 5 rows placed, the notes file left out |
| Duplicate upload: one file chosen twice under two names, plus another table | Kept once: "2 table files chosen; 1 duplicate left out"; *Clear* emptied both pickers |
| Column guessing on a headerless marmap depth file (`V1`, `V2`, `V3`) | Longitude `V1`, latitude `V2`, no date (static), `V3` suggested as elevation; built as a static layer equal to the original app's depth on all 1,962 ocean cells (−elevation − depth ≤ 2e−13 m) |
| Copernicus SST through datamatch, January and February 2024 | Equal to the original app's GLORYS12 build within 0.00007 °C on all 4,048 ocean cell-months |
| Copernicus SST and mixed layer depth, 2024, from the form | Downloaded in the background in about 30 s; the app stayed usable; 24,936 cell-months placed; drawn on the map |
| VIIRS chlorophyll through ERDDAP, 2024, every 10th day, from the form | Downloaded in the background in about 48 s; 12 months, 29,585 cell-months placed |
| HYCOM through datamatch (2026-12-09): SST, bottom temperature and bottom salinity, 2015, every 10th day, `archive: continuous`, from the form | Downloaded in the background in about 2 minutes (37 days); 12 months, 23,388 rows on 1,949 squares; bottom salinity 25.2–35.4 PSU, whole-map mean 33.7 PSU; drawn on the map. July 2015 SST against Copernicus GLORYS12: correlation 0.83 across 1,937 squares, HYCOM 0.04 °C warmer on average |
| HYCOM fetcher on single days (GLBv53X, July 2015; continuous, 1 July 2023) | 1/12° squares filled from the 0.08° × 0.04° grid; SST 10.8–22.3 °C (2015) and 11.3–22.1 °C (2023) |
| A background download whose process has died | Shown as *Error* with the end of its log, not left as *Downloading* |
| Cloud folder (2026-12-08): a stand-in OneDrive folder listed with `seadata.cloud_folders`, browsed two folders down, whole folder connected | 175 of 200 rows placed; layer drawn on the map; private-data warning shown |
| Server: an SFTP server on 127.0.0.1 with a key, a folder of two files (one name with a space) | Listed and fetched; 175 of 200 rows placed; a third file added on the server was picked up by *Check for new data now* (239 rows); a wrong key gave "Permission denied (publickey)" |
| Share links | Dropbox, Google Drive, OneDrive and SharePoint links rewritten to their download form; other addresses unchanged |
| Report saved to the stand-in cloud folder | Web page and Word document written to `Reports/`; downloads disabled while the report is empty |
| *Remove* on a connected source | Connector file deleted after confirmation; layers removed |
| OBIS (2026-12-08): *Eubalaena glacialis* and *Calanus finmarchicus*, 2015–2020, from the form | *Check OBIS* reported 1,243 and 456 records over the map area, equal to the API's own totals; downloaded in the background; 1,699 of 1,699 records placed; layers drawn on the map; an unknown name reported as not known to OBIS |
| OBIS paging: *Calanus*, 2015–2020, 500 records a request | 2,123 records, 2,123 distinct ids, equal to the API's total |
| Survey box on the Maine DMR export (2026-12-09) | Every survey column guessed (species `SPECCODE`, names `Species`, group size `NUMBER`, distance `TrkDist_m`, effort `LEGTYPE_BK` 1–3, sighting position `S_LAT`/`S_LONG`); 36 species listed. Effort 107,192.6 km and sightings per species equal to the app's own DMR build (`scripts/02_build_medmr.R`) |
| Survey with narwcr cleaning, from the form, four whale species | Built in the background; 87,090 km on effort, 465 sightings; reading only narwcr's 45 columns gave the same result as reading all 150 |
| Removing the last added source | No error; the refresh check returns an empty table |
| Survey with narwcr cleaning limited to 1 June to 31 August 2024 | 3,647 km on effort, 62 sightings; 3.5 s and 1.6 GB, against 22 s and 3.6 GB for the whole file |
| Uploaded places (2026-12-09): a test shapefile of seven zones in UTM zone 19N (EPSG:26919), uploaded as a `.zip` and as its four files | Reprojected and read in 0.3 s; 47 to 198 squares per zone; zones added to area A one by one and combined; outlines and names drawn on the Areas map; two zones compared in the Compare question (10.4 and 10.3 °C) |
| Uploaded places from CSV: corners (two polygons), boxes (one smaller than a square), WKT | 9 and 5 squares; 18 squares and 1 (the square it overlaps); 12 squares |
| A `.shp` uploaded without its `.dbf` | Refused with a message naming the missing files |
| *Remove* on an uploaded set | Saved copy deleted after confirmation; the set left the place lists; an area holding two of its places kept its squares |
| *Match the years to the selected layer's data* | Years set to 2024–2026 (whale surveys), 2003–2023 (EcoMon), 2003–2025 (SST) on choosing each layer; left unchanged with the option off |

## 12. Planned work

1. Read NetCDF and GeoTIFF files directly in a connector, without the conversion step.
2. A land mask from the region's bathymetry, so squares over land are not drawn.
3. Rates whose numerator and denominator come from two sources (sightings and effort kept apart).

## 13. References

1. Hijmans, R. J. terra: Spatial Data Analysis. R package. https://rspatial.github.io/terra/
2. Chang, W. et al. shiny: Web Application Framework for R. R package. https://shiny.posit.co/
3. Copernicus Marine Service. Global Ocean Physics Reanalysis (GLOBAL_MULTIYEAR_PHY_001_030).
   https://doi.org/10.48670/moi-00021
4. Ross, C. H. datamatch: Fetch Ocean Data from Several Sources and Match It in Space and Time. R package, version 0.3.0.
   https://github.com/chross22/datamatch
5. Copernicus Marine Service. Copernicus Marine Toolbox: help center.
   https://help.marine.copernicus.eu/en/collections/9080063-copernicus-marine-toolbox
6. OBIS (2026). Ocean Biodiversity Information System. Intergovernmental Oceanographic Commission of UNESCO.
   https://obis.org. API: https://api.obis.org/v3
7. Kenney, R. D. (2023). The North Atlantic Right Whale Consortium Database: A Guide for Users and Contributors,
   Version 8. NARWC Reference Document 2023-01.
8. Ross, C. H. narwcr: Read and Standardise North Atlantic Right Whale Consortium Survey Data. R package, version
   0.1.0. https://github.com/chross22/narwcr
9. Chassignet, E. P., Hurlburt, H. E., Smedstad, O. M., Halliwell, G. R., Hogan, P. J., Wallcraft, A. J., Baraille, R.,
   Bleck, R. (2007). The HYCOM (HYbrid Coordinate Ocean Model) data assimilative system. Journal of Marine Systems
   65:60–83. https://doi.org/10.1016/j.jmarsys.2005.09.016
10. Pebesma, E. (2018). Simple Features for R: Standardized Support for Spatial Vector Data. The R Journal 10(1):439–446.
    https://doi.org/10.32614/RJ-2018-009
