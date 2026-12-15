# vhtoolbox <img src="man/figures/logo.png" align="right" height="300" alt="vhtoolbox logo" />

<!-- badges: start -->
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![License: GPL v3](https://img.shields.io/badge/License-GPLv3-blue.svg)](https://www.gnu.org/licenses/gpl-3.0)
<!-- badges: end -->

**R toolbox by Vital Heim for movement ecology and telemetry, statistics, data wrangling and
visualisation.**

A growing collection of (mostly documented and hopefully) reusable R functions and scripts from my analyses of
animal movement data (e.g. satellite and acoustic telemetry of sharks): data cleaning and
filtering, spatial calculations, statistics and plotting. Whenever possible, functions are written so they work
with any data layout (column names are arguments).

I do my best to document all functions in roxygen2 style. However, life, time constraints,
other projects, fieldwork, etc. may keep me from properly documenting functions, so
that fully documented versions of some functions may only be available at a later time.
Function names are written following the `snake_case` naming convention.

New tools are added as they come up in projects.

## Quick overview

```mermaid
---
config:
  theme: default
  themeVariables:
    fontSize: 20px
    lineColor: "#BDBDBD"
  themeCSS: ".marker { overflow: visible; } .marker path { transform: scale(1.5); transform-origin: 10px 5px; }"
  look: classic
  layout: dagre
  flowchart:
    curve: monotoneX
    wrappingWidth: 400
---
flowchart LR
  subgraph L1["`**Repository**`"]
    R["vhtoolbox"]
  end
  subgraph L2["`**Topics**`"]
    T1["Data wrangling"]
    T2["Statistics"]
    T3["General spatial calculations"]
    T4["Movement & Telemetry 1:<br/><i>Miscellaneous</i>"]
    T5["Movement & telemetry 2:<br/><i>Argos derived satellite tracking data</i>"]
    T6["Visualisation"]
  end
  subgraph L3["`**Functions**`"]
    F1["convert_tz()"]
    F2["coming soon"]
    F3["get_buffered_bbox()<br/>get_gshhg_land()"]
    F4["summarise_tracks()"]
    F5["make_unique()<br/>check_duplicated_ts()<br/>sdafilter_plus()<br/>sdafilter_ends()<br/>import_sda_data()"]
    F6["add_horiz_bar_labels()"]
    F7["my_color_range()"]
    F8["plot_track_map()<br/>plot_location_map()"]
    F9["movegroup::plotUDmap()<br/><i>in the movegroup package</i>"]
  end
  subgraph L4["`**Examples**`"]
    E1["coming soon<br/><i>example1(), example2()</i>"]
    E2["coming soon"]
    E3["coming soon"]
    E4["coming soon"]
    E5["coming soon"]
    E6["Butterfly plot<br/><i>add_horiz_bar_labels()</i>"]
    E7["Movement track maps<br/><i>my_color_range(), plot_track_map(), plot_location_map()</i><br/>coming soon"]
    E8["Utilization distribution maps<br/><i>movegroup::plotUDmap()</i><br/>coming soon"]
    G6["Example plots<br/><i>gallery/</i>"]
  end

  R --> T1 & T2 & T3 & T4 & T5 & T6
  T1 --> F1 --> E1
  T2 --> F2 --> E2
  T3 --> F3 --> E3
  T4 --> F4 --> E4
  T5 --> F5 --> E5
  T6 --> F6 --> E6
  T6 --> F7 & F8
  F7 & F8 --> E7
  T6 -.-> F9
  F9 -.-> E8
  T6 ---> G6

  %% One example box per topic: replace "coming soon" with the example name(s),
  %% each followed by the functions it uses in italics, e.g.
  %%   E4["Rexample_sdafilter_plus.R<br/><i>sdafilter_plus(), sdafilter_ends()</i>"]
  %% ---> (three dashes) skips one column: Visualisation -> gallery box in the Examples column
  %% F7 & F8 --> E7: two functions merge into one example box

  classDef repo     fill:#E0E0E0,stroke:#616161,color:#000;
  classDef topic    fill:#D9EAD3,stroke:#38761D,color:#000;
  classDef func     fill:#DCE8F7,stroke:#1F5FAD,color:#000;
  classDef external fill:#DCE8F7,stroke:#1F5FAD,stroke-width:2px,stroke-dasharray:6 3,color:#000;
  classDef example  fill:#FFF4D6,stroke:#B8860B,color:#000;
  classDef gallery  fill:#F3E5F5,stroke:#7B1FA2,color:#000;
  classDef level    fill:none,stroke:#BDBDBD,stroke-dasharray:4 4,color:#BDBDBD;
  class R repo;
  class T1,T2,T3,T4,T5,T6 topic;
  class F1,F2,F3,F4,F5,F6,F7,F8 func;
  class F9 external;
  class E1,E2,E3,E4,E5,E6,E7,E8 example;
  class G6 gallery;
  class L1,L2,L3,L4 level;
  linkStyle default stroke:#BDBDBD,stroke-width:2.0px;
```

Grey = repository · green = topics · blue = functions · blue dashed = function from another
package (link in the table) · gold = examples (functions used by each example in *italics*) ·
magenta = gallery

Descriptions, documentation status, examples and background for each function are in the
[topic sections below](#functions-and-examples-to-be-continued).

Example plots made with the visualisation functions are in the [gallery](gallery/).

## Installation

The functions are not a package yet. Just load them all with `source()`:

```r
fun_dir <- "path/to/vhtoolbox"
for (f in list.files(fun_dir, pattern = "^Rfun_.*\\.R$", full.names = TRUE)) source(f)
```
## Functions and examples (to be continued)

### Data wrangling

#### Functions

| Function | Description | Status |
|----------|-------------|--------|
| `convert_tz()` | Quick timezone change if e.g. tagging data is local TZ but tracking equipment set to UTC | not documented |

### Statistics

*Coming soon.*

### General spatial calculations

#### Functions

| Function | Description | Status |
|----------|-------------|--------|
| `get_buffered_bbox()` | Find the bounding box (bbox) around your location data, with an optional buffer | documented |
| `get_gshhg_land()` | Get high-resolution land polygons (coastline) from GSHHG for a requested map extent (given as a bbox or as positions) | documented |

### Movement & telemetry 1: Miscellaneous

Collection of general functions and examples for summarising or analysing movement/tracking data.

#### Functions

| Function | Description | Status |
|----------|-------------|--------|
| `summarise_tracks()` | Quick summary of track metrics such as days at liberty and track lengths | documented |

### Movement & telemetry 2: Argos derived satellite tracking data

Filtering, quality control, and simulation of Argos derived satellite tracking data.

#### Functions

| Function | Description | Status |
|----------|-------------|--------|
| *(A) Pre-processing*|||
| `make_unique()` | Short wrapper to deal with near duplicate datetime-stamps when working with tracking data | not documented |
| `check_duplicated_ts()` | Find duplicated time stamps in datetime column of e.g. animal tracking data | not documented |
| *(B) Speed-distance-angle filters* |||
| `sdafilter_plus()` | **Main function.** End-location check after `argosfilter::sdafilter()`; returns one filter status per location | documented |
| `sdafilter_ends()` | `argosfilter::sdafilter()` that keeps the angle result for rows 2 and n−1 (GPL, derived from argosfilter) | documented |
| *(C) State-space models (SSMs)* |||
| `import_sda_data()` | Function to find and select most recent (sda-filtered) datasets for SSM-input | documented |

<details>
<summary>Why an additional end-location check?</summary>

`argosfilter::sdafilter()` (Freitas et al. 2008) cannot test the first two and last two
locations of a track: its speed step needs two neighbours on each side, and it overwrites the
angle result for rows 2 and n−1 with `"end_location"`. Implausible end locations, e.g. the
first fix after tagging, therefore stay in the track. `sdafilter_plus()` applies the same two
tests to these locations (angle: argosfilter's own result; speed: root mean square over the neighbours
that exist). The first location (tagging location) is never tested.

```
argosfilter::sdafilter()                  separate step, run first
sdafilter_plus()
 ├─ sdafilter_ends()                      angle test, rows 2 and n−1
 └─ .argos_end_speed_check()  (internal)  speed test, rows 2, n−1, n
         └─ geosphere::distGeo()          (WGS84 distances)
```

Requirements: location class Z removed; at least 5 locations per individual; POSIXct
times; no NA in coordinates or times.
</details>

#### Examples

| Example | Shows | Uses |
|---------|-------|------|
| *Coming soon* | | |

### Visualisation

#### Functions

| Function | Description | Status |
|----------|-------------|--------|
| `add_horiz_bar_labels()` | Add value labels in boxes next to bars on horizontal barplots | documented |
| `my_color_range()` | Custom colour range from a start to an end colour, optionally through one or two middle colours, e.g. one colour per individual | documented |
| `plot_track_map()` | Map of movement tracks (paths and locations) with optional bathymetry, topography, landmass, EEZ boundaries, scale bar, and north arrow; downloads the map layers and lists their citations | documented |
| `plot_location_map()` | Map locations coloured by a variable (e.g. depth, temperature, days since tagging, or sex), with optional movement paths, isobaths, elevation lines, landmass, EEZ boundaries, scale bar, and north arrow; downloads the map layers and lists their citations | documented |
| [`movegroup::plotUDmap()`](https://github.com/SimonDedman/movegroup/blob/main/R/plotUDmap.R) | Map a group-level utilization distribution (UD) from [movegroup](https://github.com/SimonDedman/movegroup): core and general UD contours or the full UD surface, with optional bathymetry, topography, land, state borders, EEZ boundaries, receivers, positions and centre of activity; downloads the map layers and lists their citations | documented, **part of the movegroup package** (not in this repo) |

`plot_track_map()` and `plot_location_map()` need `get_buffered_bbox()` (see [General spatial calculations](#general-spatial-calculations)), `my_color_range()` when `col_range` is a set of 2 to 4 colours (in `plot_location_map()` only for a categorical `colour_by`), and `get_gshhg_land()` when `land_source = "gshhg"`.

I wrote `plotUDmap()` for the [movegroup](https://github.com/SimonDedman/movegroup) package, so the 
function lives within the `movegroup` package and not in vhtoolbox. 
Install movegroup from Github or CRAN as described [here](https://github.com/SimonDedman/movegroup).

#### Examples

| Example | Shows | Uses |
|---------|-------|------|
| [Butterfly plot](gallery/README.md#butterfly-plot-two-panels-reversed-left-axis) | Value labels on a horizontal (butterfly) barplot | `add_horiz_bar_labels()` |
| [Movement track maps](gallery/README.md#plot_track_map)  | Track maps with bathymetry, landmasses, and EEZ boundaries | `my_color_range()`, `plot_track_map()`, `plot_location_map()` |
| [Utilization distribution (UD) maps](gallery/README.md#movegroupplotudmap)  | UD map with bathymetry, landmasses, EEZ boundaries, scalebar, and north arrow | `movegroup::plotUDmap()` |

Example plots: [gallery](gallery/).

## Conventions

| Type | Folder | File name |
|------|--------|-----------|
| Function | `R/` | `Rfun_<topic>_<name>.R` (e.g. `Rfun_sdafilter_plus.R`) |
| Example (workflow) | `inst/examples/` | `Rexample_<topic>.R` (e.g. `Rexample_sdafilter_plus.R`) |
<!--| Gallery code | `gallery/code/` | `gallery_<function>.R` (e.g. `gallery_add_horiz_bar_labels.R`) | -->
<!--| Gallery image | `gallery/img/` | `<function>_<variant>.png` (e.g. `add_horiz_bar_labels_butterfly.png`) | -->

- **One function per file**, named `Rfun_<topic>_<name>.R` (e.g. `Rfun_sdafilter_plus.R`).
  Internal helpers start with a dot (`.prepare_track()`) and live in the file of the function
  that uses them.
- **Documentation in roxygen2 style** (`#' @param`, `@return`, `@examples`, `@references`)
- **Data columns in functions are arguments** (`lat = "lat"`, `datetime = "date"`), not fixed names.
- **No hidden global objects**: every parameter is an argument; species-specific values have
  no default.

**If you want to contribute to this repo you are very welcome to do so.**
Adding a function: write `Rfun_<topic>_<name>.R` → add an example `Rexample_<topic>.R` →
add a row to the topic table above and a box to the
[overview](#quick-overview). Add your name to the authors list below.

## Dependencies

| Package | Version |
|---------|---------|
| [argosfilter](https://CRAN.R-project.org/package=argosfilter) | 0.70 |
| [geosphere](https://CRAN.R-project.org/package=geosphere) | 1.6-8 |
| [ggplot2](https://CRAN.R-project.org/package=ggplot2) | 4.0.3 |
| [sf](https://CRAN.R-project.org/package=sf) | 1.1.1 |
| [viridisLite](https://CRAN.R-project.org/package=viridisLite) | 0.4.3 |
| [marmap](https://CRAN.R-project.org/package=marmap) (optional, bathymetry) | 1.0.12 |
| [rnaturalearth](https://CRAN.R-project.org/package=rnaturalearth) (optional, land) | 1.2.0 |
| [ggspatial](https://CRAN.R-project.org/package=ggspatial) (optional, scale bar, north arrow) | 1.1.10 |
| [ggnewscale](https://CRAN.R-project.org/package=ggnewscale) (optional) | 0.5.0 |
| [terra](https://CRAN.R-project.org/package=terra) (optional, projected rasters) | 1.9.34 |
| [raster](https://CRAN.R-project.org/package=raster) (optional) | 3.6.32 |
| [elevatr](https://CRAN.R-project.org/package=elevatr) (optional, fine topography) | 0.99.1 |
| [rnaturalearthhires](https://github.com/ropensci/rnaturalearthhires) (optional, offline land) | 1.0.0.9000 |
| [geomtextpath](https://CRAN.R-project.org/package=geomtextpath) (optional, isobath and elevation line labels) | 0.1.5 |
| [svglite](https://CRAN.R-project.org/package=svglite) (optional, saving maps as .svg) | 2.1.3 |
| [dplyr](https://CRAN.R-project.org/package=dplyr) | 1.2.1 |
| [purrr](https://CRAN.R-project.org/package=purrr) | 1.2.2 |
| [movegroup](https://github.com/SimonDedman/movegroup) (optional, `plotUDmap()`) | development version |
## Licence

[GNU General Public License v3.0](https://www.gnu.org/licenses/gpl-3.0) (GPL-3), see
`LICENSE`. You may use, modify and share the code; modified versions that are shared must
also be released under GPL-3.

## Citation

If you use functions, examples or plots from this repository in your work (analyses,
publications, reports, teaching material), please give credit by citing it:

> Heim V (2026). *vhtoolbox: R toolbox for movement ecology and telemetry, statistics,
> data wrangling and visualisation.* GitHub repository. https://github.com/vheim/vhtoolbox

Where functions build on published methods (e.g. `sdafilter_plus()` on Freitas et al. 2008),
please also cite the original publications listed under [References](#references).

Maps made with `plot_track_map()` or `plot_location_map()` use external data (NOAA ETOPO 2022,
Marine Regions EEZ boundaries, Natural Earth or GSHHG, optionally AWS Terrain Tiles). With `cite = TRUE` (default) the
function prints the citations of the data used in each map; please cite them too. Land from
`get_gshhg_land()` (GSHHG 2.3.7, LGPL-3) should be cited as Wessel & Smith (1996), see
[References](#references).

## Third-party code

Some functions contain or are derived from code by other authors. Their copyright notices and
licences are kept in the file headers; changes are dated. Only code under GPL-3-compatible
licences (e.g. GPL >= 2, LGPL, MIT, BSD, Apache-2.0, CC BY-SA 4.0) or with the author's written
permission is included.

| Function | Original author | Source | Licence | Modified |
|----------|-----------------|--------|---------|----------|
| `sdafilter_ends()` | Carla Freitas | `argosfilter::sdafilter()`, [argosfilter](https://CRAN.R-project.org/package=argosfilter) 0.70 | GPL (>= 2) | yes: keeps the angle result for rows 2 and n−1 (2026-11-10); restyled, guard for < 3 locations (2026-11-12) |

Algorithms taken from publications (without copying code) are cited in the function
documentation and under [References](#references).

## Use of AI

All functions in this repository are based on my own code, developed for and used in
real-world analyses (e.g. satellite and acoustic telemetry of sharks). The aims, the methods
and the logic of each function are mine.

However, for functions that should be generally applicable, AI tools (Claude by
Anthropic) were used to guarantee reproducibility and general applicability, i.e. 
by helping me with adding input checks, clear error messages and documentation, and 
adding examples based on synthetic data to the function documentation.
All AI-assisted code was reviewed, tested, and (where I saw potential improvements) 
edited by me prior to addition to the repository.

## References

- Freitas C, Lydersen C, Fedak MA, Kovacs KM (2008). A simple new algorithm to filter marine
  mammal Argos locations. *Marine Mammal Science* 24(2): 315–325.
  doi:10.1111/j.1748-7692.2007.00180.x
- Karney CFF (2013). Algorithms for geodesics. *Journal of Geodesy* 87: 43–55.
- McConnell BJ, Chambers C, Fedak MA (1992). Foraging ecology of southern elephant seals in
  relation to the bathymetry and productivity of the Southern Ocean. *Antarctic Science* 4:
  393–398.
- Wessel P, Smith WHF (1996). A global, self-consistent, hierarchical, high-resolution
  shoreline database. *Journal of Geophysical Research* 101(B4): 8741–8743.
  doi:10.1029/96JB00104

## Author(s)

- Vital Heim (primary)