# UNIFI Spectra Viewer

A Shiny application for browsing UNIFI folders, analyses, samples, and components,
and for displaying individual MS and MS2 (high energy) spectra.

This app uses the `arcMS` R package for all API communication with UNIFI,
replacing the JavaScript-based approach from the previous `unifi-plists-app-2`.

## Features

- Connect to UNIFI API using `arcMS::create_connection_params()`
- Browse folders, analyses, and samples
- View components of a selected sample
- Display MS1 (low energy) and MS2 (high energy) spectra for a selected marker
- Control RT tolerance, DT tolerance, scan combining, and bin combining
- IMS (Ion Mobility Spectrometry) support with aligned drift time

## Requirements

- R >= 4.1
- `arcMS` package (installed from the local repository or GitHub)
- `shiny`, `shinydashboard`, `shinyjs`, `plotly`, `DT`, `data.table`

## Usage

```r
shiny::runApp("unifi-spectra-viewer")
```

Or from the arcMS package:

```r
arcMS::run_app()
```
