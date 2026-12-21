# geotopshinyapp

<p align="center">
  <a href="https://github.com/ecor/geotopbricks"><img src="https://raw.githubusercontent.com/ecor/geotopbricks/master/inst/sticker/sticker_geotopbricks_v1.png" alt="geotopbricks logo" height="180"/></a>
  &nbsp;&nbsp;
  <a href="https://github.com/ecor/geotopbricks"><img src="https://raw.githubusercontent.com/ecor/geotopbricks/master/inst/sticker/sticker_geotopbricks_v2_.png" alt="geotopbricks logo" height="180"/></a>
</p>

An R/Shiny app to explore the results of **[GEOtop](http://www.geotop.org)** hydrological simulations: distributed maps, weather forcings, point and soil-profile time series, discharge at the outlet and basin-averaged variables. It is built to **compare many runs of the same set-up** (e.g. a calibration or sensitivity analysis): a *reference* run and a set of *secondary* runs are shown together, with goodness-of-fit (GOF) scores against observations.

The app reads the GEOtop input/output files directly through the R package [geotopbricks](https://github.com/ecor/geotopbricks): no pre-processing or database is needed.

The repository currently contains one case study, **`dischma/`** (Dischma catchment, Switzerland).

## Features

| Tab | Content |
|---|---|
| **Results** | Leaflet map of a distributed output (soil water content / pressure / temperature, snow, radiation, energy fluxes, ET, precipitation…) at a chosen time and soil layer. Every run loaded on the map (see *Which runs are on the map and in the click popup* below) is a map layer, selectable in the layers control (one visible at a time, common color scale). Clicking a cell shows its value for every run loaded on the map; the run currently visible is in bold. Only the maps written by GEOtop (keyword with a value in the reference run's `geotop.inpts`) are listed, and the output interval of each map is taken from its keyword (`Output*Maps`). Weather stations and control points are shown as markers. |
| **Weather_Forcings** | Forcings of the clicked weather station: precipitation / air temperature, short-wave radiation / relative humidity / cloud transmissivity, wind. Only the variables available in the station's MeteoFile are drawn. |
| **Control Point Time Series** | Point outputs (e.g. snow depth, SWE) of the clicked control point for all selected runs, optional observations, a GOF table and the table of the runs' scalar parameters. |
| **Control Point Time (soil profiles)** | One plot per soil layer (up to 4) of a soil-profile output (water content, ice, pressure, temperature) at the clicked control point, one line per run, zoom synchronized across plots. |
| **Discharge Time Series** | Discharge at the outlet for all runs vs. observations, with a GOF table (N, NSE, KGE, PBIAS %, RMSE, MAE) including an *optimum* row (observations vs. themselves). |
| **Basin Time Series** | Basin-averaged outputs (precipitation, evaporation, transpiration, mass-balance error…). |

### Which runs are on the map and in the click popup

The runs compared in the app are always the **reference run** plus the **secondary runs selected in the sidebar**:

| Where | What it shows |
|---|---|
| Sidebar, *Secondary GEOtop Simulation* | the secondary runs currently selected; runs can be added or removed at any time |
| Map, layers control (top right of the map) | one layer per run: the reference run, marked *(reference)*, and every selected secondary run; one layer is visible at a time |
| Popup after a click on the map | the value of the clicked cell for **every run in the layers control**, reference first; the run whose layer is visible is in **bold** |

- **At start-up** the selected secondary runs are those listed in `DefaultGEOtopWorkingPaths` (`geotop.shiny.inpts`).
- **To add runs**, select them in *Secondary GEOtop Simulation*: the map is reloaded, the new runs appear as layers in the layers control and their values are shown in the popup at the next click. Removing a run removes its layer and its value.
- **Only the runs listed in `MaxVGEOtopWorkingPaths`** can be selected; to use other runs, add them to that keyword and restart the app.
- The same selection is used by the time-series tabs (control points, soil profiles, discharge, basin).
- If you switch layer in the layers control, the bold run in the popup is updated at the next click.
- Every selected run is read at each map update: with many runs the map is slower.

**Run colors** are shared by the discharge and soil-profile plots: reference run green (thickest line), the two runs with the best discharge KGE blue and brown, observations black, all other runs in light colors. The legend shows each highlighted run's KGE and rank.

## Requirements

R (≥ 4.1) with the packages:

```r
install.packages(c("shiny", "shinydashboard", "leaflet", "sf", "dygraphs", "zoo",
                   "data.table", "dplyr", "lubridate", "hydroGOF", "stringr", "DT"))
install.packages("geotopbricks")   # or the development version from GitHub: ecor/geotopbricks
```

and the output of one or more GEOtop runs (each run in its own working directory, with its `geotop.inpts`).

## Quick start

```r
shiny::runApp("dischma")
```

or deploy the `dischma/` folder on a Shiny Server. After changing the code or the configuration on Shiny Server, `touch dischma/restart.txt` restarts the app.

## Configuration: `geotop.shiny.inpts`

The app is configured by `dischma/geotop.shiny.inpts`, written with the **same keyword syntax as GEOtop's `geotop.inpts`** (`Keyword=value`, comments starting with `!`). Everything about the simulations themselves (meteo stations, control points, output files, headers, dates) is read from the `geotop.inpts` of each run.

### Runs

| Keyword | Meaning |
|---|---|
| `GEOtopTrainWorkingPath` | Folder that contains one sub-folder per run (absolute path; the simulations may be several TB and stay on the server). |
| `GEOtopWorkingPath` | Name of the **reference** run (sub-folder of `GEOtopTrainWorkingPath`), e.g. `H38`. |
| `MaxVGEOtopWorkingPaths` | Runs that can be selected as secondary runs. Use **at least 2** names and **include the reference run**: with a single name the filter is ignored and all sub-folders are loaded. |
| `DefaultGEOtopWorkingPaths` | Secondary runs selected at start-up (keeping this list short makes the app faster). |

### Display

| Keyword | Meaning |
|---|---|
| `BaseMaps` | Leaflet base maps ([provider names](https://leaflet-extras.github.io/leaflet-providers/preview/)). |
| `TimeZone` | Time zone of the simulations, e.g. `Etc/GMT-1`. |
| `ScaleBarPosition` | Position of the map scale bar (default `topleft`). |
| `MinPsi`, `MaxPsi`, `DeltaPsi` | Classes of the color scale of soil water pressure maps [mm]. |
| `CheckPointDefault` | Control point (`CoordinatePointID`) shown at start-up. |
| `PointVariableDefault` | Point output variables shown by default. |
| `DischargeVariableDefault` | Discharge variables shown by default, e.g. `Qtot.m3.s.,Qoutbottom.m3.s.`. |
| `MaxSoilProfileLayers` | Maximum number of soil layers plotted in the soil-profile tab (default 4). |
| `ScalarParameter` | GEOtop scalar parameters listed in the parameter table (e.g. `SnowCorrFactor`, `RainCorrFactor`, snow parameters). |

### Files and formats

| Keyword | Meaning |
|---|---|
| `MeteoAndControlPointsSuffixes` | Suffixes of the meteo-station / control-point keywords, e.g. `Code,Name,Elevation`. |
| `MeteoAndControlPointsSuffixesForBZ`, `IsBZ` | Same, for South Tyrol set-ups with German/Italian station names (`IsBZ=1`). |
| `DischargeDateField` | Name of the date column of the DischargeFile (default `DATE.day.month.year.hour.min.`). |

### What is read from each run's `geotop.inpts`

- weather stations: `MeteoStation*` keywords, `MeteoFile` and the `Header*` keywords (`HeaderIPrec`, `HeaderAirTemp`, `HeaderSWglobal`, `HeaderRH`, `HeaderWindVelocity`, …)
- control points: `CoordinatePoint*` keywords, `PointOutputFile`, soil-profile files (`SoilLiqContentProfileFile`, `SoilIceContentProfileFile`, `SoilLiqWaterPressProfileFile`, `SoilTotWaterPressProfileFile`, `SoilAveragedTempProfileFile`)
- maps: soil tensor files and 2D map files (`SoilTotWaterPressTensorFile`, `SWEMapFile`, `SnowDepthMapFile`, …) and their output intervals (`OutputSoilMaps`, `OutputSnowMaps`, `OutputSurfEBALMaps`, `OutputMeteoMaps`, …). The interval keyword of each map is given by `geotop_output_mapfile_timestep_keyword()` (exported by recent geotopbricks versions, otherwise defined in `global.R`); see `?geotopbricks::brickFromOutputSoil3DTensor` for the list of GEOtop output keywords.
- discharge and basin: `DischargeFile`, `BasinOutputFile`
- observations (optional): `PointObservationFile`, `DischargeObservationFile`

## How it works

```
dischma/
├── global.R               # reads geotop.shiny.inpts and the reference run's geotop.inpts;
│                          # variables, palettes, stations, control points; helpers
│                          # (meteo_dygraph, gof_table, run_styles,
│                          #  geotop_output_mapfile_timestep_keyword)
├── ui.R                   # shinydashboard layout: sidebar controls + result tabs
├── server.R               # reactives: map, marker clicks, time series, GOF tables
├── geotop.shiny.inpts     # app configuration (see above)
├── icons/                 # marker icons
└── restart.txt            # touch to restart the app on Shiny Server
```

- The reference run is the first in every comparison; secondary runs are chosen in the sidebar (*Secondary GEOtop Simulation*).
- The selection (clicked weather station, clicked control point, last map raster) is stored per session with `reactiveValues`, so several users can use the app at the same time.
- GOF scores are computed with `hydroGOF::gof()` only where observations and simulation overlap; runs without overlapping data get `NA`.

## Performance notes

Each click on a control point and each map update reads the files of **all selected runs**. With many runs and multi-year hourly outputs the app can be slow and use a lot of memory (on the server and in the browser). To keep it responsive:

- keep `DefaultGEOtopWorkingPaths` (and the runs selected in the sidebar) short;
- select few soil layers in the soil-profile tab;
- narrow the time window (`time0` – `time`).

## License

GPL-3, see [LICENSE](LICENSE).

## Author

Emanuele Cordano — [Rendena100.eu](https://www.rendena100.eu)
