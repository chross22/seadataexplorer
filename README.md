# Sea Data Explorer

*C. H. Ross. 2026-12-16. Released under the MIT License (`LICENSE`).*

## 1. Scope

A Shiny app that puts an organization's ocean data on one map and one monthly time axis, so environmental fields,
plankton samples and whale surveys can be averaged over chosen years and months, compared between marked areas, and
plotted against each other without writing code. This copy holds no data. Every layer comes from a data source the
organization connects, described by a short connector file.

![The Explore tab: monthly sea surface temperature from Copernicus GLORYS12, averaged over 2024–2025 on 1/12° squares across the Gulf of Maine](docs/figures/app-home.png)

*Figure 1. The Explore tab with the sea surface temperature layer (Copernicus GLORYS12, all months of 2024–2025). Screenshot from
a copy with sources connected; a new copy opens with no layers.*

## 2. Getting started

```
Rscript -e 'shiny::runApp()'               # from this folder; opens in the web browser with no layers
```

In RStudio, open `app.R` in this folder (or `app/app.R`) and press Run App.

Then follow `docs/01-setup-and-data-sources.md`: set the region (Section 4), connect each source (Section 6), and
keep them up to date (Section 7). Example connector files for each kind of data are in `docs/examples/`.

## 3. Contents

| Path | Contents |
|---|---|
| `app.R` | Launcher: starts the app from this folder |
| `.Rprofile` | Opens the app in the web browser when started from a terminal; reads `~/.Rprofile` first |
| `app/` | The app (`app.R`) and its scripts, styles and icons (`www/`) |
| `R/connectors.R` | Reads a connector's data, places each record on the grid, and builds its layers |
| `R/region.R` | Reads `config/region.yml`: the grid, time axis, region name and named places |
| `R/places.R` | Reads uploaded places (lobster zones and other polygons) from shapefiles, GeoJSON, KML or CSV |
| `config/region.yml` | The region settings |
| `connectors/` | Connector files (`.yml`), one per data source; empty until a source is added |
| `scripts/refresh_sources.R` | Rebuilds connected sources outside the app (on a schedule, or after large changes) |
| `scripts/grid_to_csv.R` | Turns gridded environmental files (NetCDF, GeoTIFF) into a table a connector reads |
| `docs/` | The setup guide, the example connectors and the figures (`docs/figures/`) |
| `LICENSE` | MIT License |
