# REDD-Abacus 2

[![R Version](https://img.shields.io/badge/R-%E2%89%A5_4.3.0-blue.svg)](https://www.r-project.org/)
[![Shiny](https://img.shields.io/badge/Shiny-1.8+-orange.svg)](https://shiny.posit.co/)
[![bslib](https://img.shields.io/badge/Bootstrap-5.3_(bslib)-purple.svg)](https://rstudio.github.io/bslib/)
[![Documentation](https://img.shields.io/badge/Docs-GitHub_Pages-2ea44f.svg)](https://degi.github.io/redd-abacus/)

**REDD-Abacus 2** is an interactive R Shiny application for analyzing land use and land cover change (LULCC), estimating associated greenhouse gas (GHG) emissions, comparing reference and intervention scenarios (including FREL/BAU baselines), and evaluating economic trade-offs such as opportunity costs and abatement cost curves.

Originally developed as **REDD-Abacus SP** by the **World Agroforestry Centre (ICRAF)**, this updated version brings the full suite of REDD Abacus tools into a modern, reactive R Shiny interface powered by Bootstrap 5, high-performance spatial raster/vector processing (`stars` and `sf`), interactive visualizations (`plotly` and `leaflet`), and dedicated analytical widgets (`abacuslib`).

> **User Manual & Documentation:** Read the online documentation, methods guide, and data appendix at **[https://degi.github.io/redd-abacus/](https://degi.github.io/redd-abacus/)**.
>
> **Online Test App:** Try REDD-Abacus 2 in your browser at **[https://degi.shinyapps.io/redd-abacus/](https://degi.shinyapps.io/redd-abacus/)** for quick testing and small tasks. For heavy use or large spatial datasets, running it as a local app is recommended.

---

## Table of Contents

- [REDD-Abacus 2](#redd-abacus-2)
  - [Table of Contents](#table-of-contents)
  - [Key Features](#key-features)
  - [Methodological Modules](#methodological-modules)
    - [1. Land Cover Module](#1-land-cover-module)
    - [2. Emission Module](#2-emission-module)
    - [3. Projection Module (FREL \& Scenarios)](#3-projection-module-frel--scenarios)
    - [4. Economic Trade-Off Module (Opportunity Costs)](#4-economic-trade-off-module-opportunity-costs)
  - [Example Screenshots](#example-screenshots)
    - [Land-cover maps](#land-cover-maps)
    - [Intervention scenario](#intervention-scenario)
    - [Abatement cost curve](#abatement-cost-curve)
  - [System Requirements](#system-requirements)
  - [Installation \& How to Run](#installation--how-to-run)
    - [Online Test App (Small Tasks)](#online-test-app-small-tasks)
    - [Method 1: Run Directly from GitHub (Quickest)](#method-1-run-directly-from-github-quickest)
    - [Method 2: Clone and Run Locally (Recommended)](#method-2-clone-and-run-locally-recommended)
    - [Method 3: Standalone Command-Line Execution](#method-3-standalone-command-line-execution)
  - [Dependencies](#dependencies)
  - [Project Structure](#project-structure)
  - [Citation](#citation)
    - [BibTeX](#bibtex)
    - [Origins \& Historical References](#origins--historical-references)
  - [Author \& Development](#author--development)
    - [License](#license)

---

## Key Features

- **Multi-Temporal Spatial Analysis**: Ingest and align multi-year land cover rasters (GeoTIFF) and vector planning units/zonation layers with automatic grid harmonization.
- **ALUCT Transition Dynamics**: Cross-tabulate historical land cover transitions, quantify persistence vs. conversion, and compute Markovian transition probability matrices.
- **Carbon and GHG Accounting**: Estimate biomass carbon-stock changes using IPCC guidance and add recurring non-biomass GHG fluxes (such as peat oxidation) when suitable factors are available.
- **Forward-Looking Scenario Modeling**: Simulate future landscape trajectories under Business-As-Usual (BAU) and user-defined policy interventions (e.g., zero-deforestation moratoria, peat restoration, agroforestry expansion).
- **Interactive Multi-Scenario Benchmarking**: Compare cumulative emissions trajectories across multiple scenarios, toggle between Net, Gross, and Sequestration flux types, and evaluate offset percentages.
- **Bottom-Up Abatement Cost Curves**: Perform opportunity cost analysis ($/t CO₂e) to determine the cost-effectiveness of emission reduction options against user-defined carbon price thresholds.
- **Integrated Project Management**: Save, export, and load complete project workspaces (`.zip` format) to ensure reproducible analyses.

---

## Methodological Modules

### 1. Land Cover Module
**Land Cover Maps:** Ingest categorical GeoTIFF rasters representing land-cover distributions over time, plus optional zonation layers such as administrative districts or peat-soil domains. Spatial operations use `stars` and `sf` for raster and vector processing.

**Land Cover Changes:** Compare selected dates to summarize class areas and transitions, track area trajectories, and filter results by zone. Transition probabilities are calculated as:

$$
P_{i,j} = \frac{A_{i,j}}{A_i(t_1)}
\quad \text{with} \quad \sum_j P_{i,j} = 1
$$

### 2. Emission Module
**Carbon Stock Change Emissions:** Estimate biomass emissions or removals from the change in carbon stock between two dates, converted to CO2 equivalent:

$$
E_{C,i,j} = (C_i - C_j) \times \frac{44}{12} \times A_{i,j}
\quad (\text{t CO}_2\text{e})
$$

**GHG Flux Emissions:** Account for recurring annual factors, such as peat oxidation, across the selected period. The annual factor is averaged between the initial and final land-cover classes:

$$
E_{\text{flux},i,j}
= \frac{F_i + F_j}{2} \times T \times A_{i,j}
\quad (\text{t CO}_2\text{e})
$$

**Emissions Summary:** Combine biomass stock-change emissions with included fluxes and review spatial intensity maps and transition summaries. Results depend on the input pools, factors, zones, and period; they are not necessarily a complete GHG inventory.

### 3. Projection Module (FREL & Scenarios)
**Intervention Scenarios:** Project land-cover areas with an iterative transition matrix:

$$
L(t + 1) = L(t) \times P
$$

Use the historical transition assumptions for a reference/BAU trajectory, then define intervention scenarios by changing transition probabilities or applying zonation and stock assumptions. Scenario outcomes depend on these inputs and are not forecasts.

**Projection Summary:** Compare cumulative emission trajectories and their deviations from the selected baseline. Results can be filtered by emission type: net emissions, positive emissions, and negative emissions (removals).

### 4. Economic Trade-Off Module (Opportunity Costs)

**Net Present Value (NPV):** Assess the lifecycle profitability of each land use system ($\$/\text{ha}$) using discounted cash flows under private or social accounting stances.

**Abatement Cost Curve:** Construct empirical, bottom-up marginal abatement cost curves (Opportunity Cost Curves). Land transitions are sorted by cost per unit emission avoided ($\$/\text{t CO}_2\text{e}$) against cumulative emissions reduced, identifying "win-win" options (negative opportunity costs) and evaluating financial viability against carbon price cutoffs.

**Emission intensity** $I_{i,j}$ integrates biomass carbon-stock change and non-biomass GHG flux emissions:

$$
I_{i,j} = (C_i - C_j) \times \frac{44}{12} +
\left( \frac{F_i + F_j}{2} \right) \times T
\quad (\text{t CO}_2\text{e / ha})
$$

**Opportunity cost per unit of avoided emission** is:

$$
\text{Abatement Cost}_{i,j}
= \frac{\Delta \text{NPV}_{i,j}}{I_{i,j}}
= \frac{\text{NPV}_j - \text{NPV}_i + \text{NPV}_{\text{conversion}}}{I_{i,j}}
\quad (\text{currency}/\text{t CO}_2\text{e})
$$

**Total emission volume per transition** (bar width on the $x$-axis) is:

$$
E_{i,j} = A_{i,j} \times I_{i,j}
\quad (\text{t CO}_2\text{e})
$$

---

## Example Screenshots

### Land-cover maps

![Example land-cover maps for 1990 and 1994](docs/images/land-cover-maps-1990-1994.png)

*Example input maps for a multi-year land-cover change analysis.*

### Intervention scenario

![Intervention scenario overview](docs/images/intervention-scenario-overview.png)

*Configure and inspect a land-use intervention scenario.*

### Abatement cost curve

![Abatement cost curve](docs/images/abatement-cost-curve.png)

*Compare transition opportunity costs and associated emissions.*

---

## System Requirements

- **R**: Version $\ge 4.3.0$ (tested on R 4.3.x and 4.4.x).
- **Operating System**: Windows, macOS, or Linux.
- **System Spatial Libraries** (primarily Linux/macOS when building from source):
  - `GDAL` ($\ge 3.0$)
  - `GEOS` ($\ge 3.8$)
  - `PROJ` ($\ge 7.0$)
- **Web Browser**: Modern browser (Google Chrome, Mozilla Firefox, Microsoft Edge, or Safari).

---

## Installation & How to Run

### Online Test App (Small Tasks)

You can test-run REDD-Abacus 2 directly in your browser without installing R:

- **[https://degi.shinyapps.io/redd-abacus/](https://degi.shinyapps.io/redd-abacus/)**

The hosted instance works well for quick testing and small tasks. For heavy use, large rasters, or sustained workflows, it is recommended to run REDD-Abacus 2 as a local app using one of the methods below.

---

### Method 1: Run Directly from GitHub (Quickest)

You can launch the app directly from your R or RStudio console without manually downloading files:

```r
# Ensure shiny is installed
if (!requireNamespace("shiny", quietly = TRUE)) {
  install.packages("shiny")
}

# Run app directly from GitHub
shiny::runGitHub("redd-abacus", "degi")
```

> **Note**: In an interactive R session, missing CRAN packages may be installed on first launch. For non-interactive servers, install all dependencies before deployment; startup does not install packages or contact GitHub.

---

### Method 2: Clone and Run Locally (Recommended)

Cloning the repository is recommended when working with large local spatial datasets or custom projects.

1. **Clone the repository**:
   ```bash
   git clone https://github.com/degi/redd-abacus.git
   cd redd-abacus
   ```

2. **Install R dependencies**:
   Open R or RStudio in the project folder and run:
   ```r
   # Install CRAN dependencies
   install.packages(c(
     "shiny", "shinyWidgets", "bslib", "htmltools", "markdown",
     "reactable", "plotly", "leaflet", "stars", "sf",
     "excelR", "RColorBrewer", "jsonlite", "httr", "reshape2",
     "yaml", "paletteer", "pak"
   ))

   # Install the companion widget library (abacuslib)
   pak::pak("degi/abacuslib")
   ```

3. **Launch the app**:
   ```r
   shiny::runApp()
   ```

#### Large raster memory profile

The app automatically uses a larger raster-processing profile in interactive R sessions and a conservative profile in non-interactive sessions such as hosted deployment. To override the selection, set the environment variable before launching:

```r
Sys.setenv(REDD_ABACUS_MEMORY_PROFILE = "local")  # or "server"
shiny::runApp()
```

Set `REDD_ABACUS_RASTER_DIAGNOSTICS=true` to enable raster-processing and project-restore diagnostics in the R console.

---

### Method 3: Standalone Command-Line Execution

You can run the application directly from the system terminal:

```bash
# Using run_abacus.R (sets host to 127.0.0.1 and port to 3838)
Rscript run_abacus.R

# Or using run_app.R
Rscript run_app.R
```

Once running, navigate to:
```text
http://127.0.0.1:3838
```

---

## Dependencies

The application relies on the following R packages:

| Package | Purpose | Source |
| :--- | :--- | :--- |
| `shiny`, `shinyWidgets` | Reactive web UI and advanced controls | CRAN |
| `bslib`, `htmltools` | Modern Bootstrap 5 UI theming and dashboard layouts | CRAN |
| `markdown` | Rendering in-app Markdown reference guides | CRAN |
| `stars`, `sf` | Spatial raster and vector processing, warping, and mapping | CRAN |
| `leaflet` | Interactive map visualization | CRAN |
| `plotly` | Interactive projection and emission trend charts | CRAN |
| `reactable`, `excelR` | Interactive, editable data tables and spreadsheets | CRAN |
| `jsonlite`, `httr`, `yaml`, `reshape2` | Data serialization, API requests, configuration, and matrix reshaping | CRAN |
| `RColorBrewer`, `paletteer` | Palette and color scale management for maps and plots | CRAN |
| `abacuslib` | Specialized scenario editor and abatement cost curve widgets | [degi/abacuslib](https://github.com/degi/abacuslib) |

---

## Project Structure

```text
redd-abacus/
├── global.R               # App setup, package loading, and shared helpers
├── ui.R                   # Shiny interface
├── server.R               # Reactive app logic and processing
├── run_abacus.R           # Local launcher (127.0.0.1:3838)
├── run_app.R              # Simple local Shiny launcher
├── data/
│   ├── landcover/          # Example maps, legend, and citation
│   └── redd_abacus_project_example.zip
├── R/
│   ├── abacus_func.R
│   ├── abacus_projection.R
│   ├── abacus_zones.R
│   ├── abacus_info_docs.R
│   ├── carbon_stock_lookup.R
│   └── npv_lookup.R
├── www/                    # App CSS, JavaScript, and images
├── docs/                  # Docsify GitHub Pages site (https://degi.github.io/redd-abacus/)
│   ├── index.html           # Static site entry point; no Jekyll build required
│   ├── _navbar.md           # Header navigation and References dropdown
│   ├── _sidebar.md          # Documentation sidebar
│   ├── *.md                 # Pages rendered directly from Markdown
│   ├── images/              # Manual screenshots and logo
│   └── ref/                 # Reference Markdown also read directly by the app
├── LICENSE
└── README.md
```

---

## Citation

To cite **REDD Abacus 2** in publications, reports, or modeling studies, please use the following citation (APA Style):

> **Asmara, D. H.** REDD Abacus 2: A Tool for Modeling Land Use Opportunity Costs and Emissions Reduction Scenarios. Software available from https://github.com/degi/redd-abacus

### BibTeX

```bibtex
@manual{asmara_redd_abacus2,
  title  = {REDD Abacus 2: A Tool for Modeling Land Use Opportunity Costs and Emissions Reduction Scenarios},
  author = {Asmara, Degi Harja},
  note   = {Software available from \url{https://github.com/degi/redd-abacus}},
  url    = {https://github.com/degi/redd-abacus}
}
```

### Origins & Historical References

REDD Abacus 2 is the modern R/Shiny successor to **REDD Abacus SP**, originally developed at the **World Agroforestry Centre (ICRAF) Southeast Asia Regional Program** in collaboration with Sonya Dewi, Meine van Noordwijk, Andree Ekadinata, and Arief Rahmanulloh. Supported historically through the ALLREDDI (European Commission) and REALU (BMU / Norad) initiatives.

1. **Harja D, Dewi S, van Noordwijk M, Ekadinata A, Rahmanulloh A.** (2011). *REDD Abacus SP - User Manual and Software*. World Agroforestry Centre (ICRAF), Southeast Asia Regional Office, Bogor, Indonesia. 89p.
2. **van Noordwijk M, Dewi S, Suyanto, Minang P, White D, Robiglio V, Hoang MH, Ekadinata A, Mulia R, Harja D.** (2011). *Abatement cost curves relating past greenhouse gas emissions to the economic gains they allowed*. Project Report. ICRAF Southeast Asia.
3. **Ekadinata A, Rahmanulloh A, Pambudhi F, et al.** (2010). *Carbon Emissions from Land Use, Land Use Change and Forestry (LULUCF) in Berau District, East Kalimantan, Indonesia*. ICRAF.
4. **Hairiah K, Dewi S, Agus F, van Noordwijk M, Rahayu S, Velarde SJ.** (2010). *Measuring Carbon Stocks Across Land Use Systems: A Manual*. World Agroforestry Centre (ICRAF), Brawijaya University, and ICALRRD.
5. **IPCC.** (2006). *2006 IPCC Guidelines for National Greenhouse Gas Inventories: Volume 4 Agriculture, Forestry and Other Land Use (AFOLU)*. IGES, Japan.

---

## Author & Development

- **Degi Harja Asmara** — Software Architect, Modeler & Lead Developer  
  Email: [degiharja@gmail.com](mailto:degiharja@gmail.com)  
  GitHub: [@degi](https://github.com/degi)

### License

Licensed under the [GNU General Public License, version 3](LICENSE).
