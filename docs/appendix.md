---
layout: page
title: Data Formats and Glossary
permalink: /appendix/
---

# Data Formats and Glossary

Use this appendix alongside the [user manual]({{ '/manual/' | relative_url }}). The example project archive is the most reliable way to inspect a complete, app-generated project. The bundled example ZIP is an older format with map rasters embedded in `project.rds`; archives downloaded from the current app store rasters separately under `maps/` to reduce restore memory use.

## Example project files

Download [redd_abacus_project_example.zip](https://github.com/degi/redd-abacus/raw/refs/heads/main/data/redd_abacus_project_example.zip). It contains a saved project state and readable files, including:

| File | Purpose |
| --- | --- |
| `project.rds` | Serialized project state used when restoring the complete archive |
| `config.yaml` | Project configuration |
| `landcover.csv` | Land-cover class legend |
| `lc_changes.csv` | Land-cover change information |
| `carbonstock.csv` | Carbon stocks by class |
| `npv.csv` | NPV values by class |
| `other_emission.csv` | Saved annual flux factors |
| `zonation.csv` | Zone information |
| `conversion_cost_matrix.csv` | One-time transition revenues/costs |

Use **Options → Upload Project Archive (.zip)** to restore the complete archive. Do not treat every file inside it as an independently uploadable input; individual app controls may require a different CSV shape.

## Common input columns

| Data | Columns | Description |
| --- | --- | --- |
| Land-cover legend | `lc_id,color,label,description` | Class ID, display color, class label, and optional description |
| Carbon stock | `lc_id,c` | Carbon stock `c` in t C/ha |
| NPV | `lc_id,npv` | NPV per hectare; record currency, price year, discount rate, and horizon separately |
| Direct flux-table upload | `applies_to,efactor,source` | Applicability, annual factor, and source |
| Saved archive flux table | `zone_id,lc_id,efactor,source` | Expanded zone/class representation of the flux data |

For a direct GHG flux-table upload, follow the header names shown in the app. In the archived `other_emission.csv`, `applies_to` has been normalized into `zone_id` and `lc_id`; these formats are not interchangeable at the direct-upload control.

The conversion-cost matrix uses land-cover IDs for its row and column headings. Each cell represents a one-time net revenue (+) or cost (-) per hectare for a conversion. Confirm which row is the starting class and which column is the destination class before editing.

## Dependencies

The application relies on the following R packages:

| Package | Purpose | Source |
| :--- | :--- | :--- |
| `shiny`, `shinyWidgets` | Reactive web UI and advanced controls | CRAN |
| `bslib`, `htmltools` | Modern Bootstrap 5 UI theming and dashboard layouts | CRAN |
| `stars`, `sf` | Spatial raster and vector processing, warping, and mapping | CRAN |
| `leaflet` | Interactive map visualization | CRAN |
| `plotly` | Interactive projection and emission trend charts | CRAN |
| `reactable`, `excelR` | Interactive, editable data tables and spreadsheets | CRAN |
| `jsonlite`, `httr`, `yaml`, `reshape2` | Data serialization, API requests, configuration, and matrix reshaping | CRAN |
| `RColorBrewer`, `paletteer` | Palette and color scale management for maps and plots | CRAN |
| `abacuslib` | Specialized scenario editor and abatement cost curve widgets | [degi/abacuslib](https://github.com/degi/abacuslib) |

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

## Glossary

| Term | Meaning |
| --- | --- |
| **Abatement cost** | Economic cost or benefit per tonne of emissions avoided for a land-use transition |
| **Carbon stock** | Carbon stored per unit area, commonly in t C/ha |
| **Emission intensity** | Emissions or removals per unit area, commonly in t CO2e/ha |
| **Flux factor** | Annual GHG emissions per unit area for a specified class/zone |
| **Land-use transition** | A change from a starting land-cover class to a destination class between dates |
| **Land-cover class ID (`lc_id`)** | Numeric code stored in a categorical land-cover map |
| **Markov transition matrix (`P`)** | Matrix of probabilities describing transitions from each starting class to destination classes |
| **NPV** | Net present value of a land-use system per hectare, based on a specified discounting and price basis |
| **Project archive** | Exported ZIP that restores a project, including spatial data and saved parameters |
| **Reference level / baseline** | Historical-transition-based trajectory used for comparison with intervention scenarios |
| **Time-averaged carbon stock** | Average carbon stock over a crop or land-use cycle, where that estimate is available |
| **Zonation** | A spatial layer used to divide the study area into zones for analysis or reporting |

## Units and sign conventions

- Carbon stock: t C/ha.
- Biomass-change emission intensity: t CO2e/ha.
- Annual flux factor: t CO2e/ha/year.
- NPV and conversion values: currency/ha; record the currency and basis used.
- Biomass stock decrease produces positive emissions; stock increase produces negative emissions/removals.
- In projection comparisons, a negative scenario-minus-baseline deviation indicates lower cumulative emissions than the baseline.
- In the conversion matrix, positive values are net revenues and negative values are costs.

If a source reports another unit, convert it before importing and preserve the original value and conversion method in your project notes.
