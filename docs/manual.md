---
layout: page
title: User Manual
permalink: /manual/
---

# REDD-Abacus 2 User Manual

REDD-Abacus 2 is a browser-based R Shiny application for exploring land-cover change, estimating associated greenhouse-gas emissions, projecting reference and intervention scenarios, and comparing economic trade-offs. This manual describes the current application, not the legacy Abacus SP installation process.

The workflow moves from mapped land-cover changes to emissions, scenario projections, and economic comparisons. The tab-by-tab guides include both step-by-step instructions and the calculations used in each module.

For quick testing and small tasks, you can run the hosted app at **[https://degi.shinyapps.io/redd-abacus/](https://degi.shinyapps.io/redd-abacus/)**. For heavy use or large spatial datasets, running it as a local app is recommended; see [Running the application](#running-the-application).

## Contents

- [Running the application](#running-the-application)
- [Quick start: analyze the example data](#quick-start-analyze-the-example-data)
- [Step-by-step guides by app tab](#step-by-step-guides-by-app-tab)
  - [Land Cover](/manual-land-cover)
  - [Emission](/manual-emission)
  - [Projection](/manual-projection)
  - [Economic Trade-Off](/manual-economic-trade-off)
- [Importing, saving, and exporting data](#importing-saving-and-exporting-data)
- [Interpreting results and limitations](#interpreting-results-and-limitations)
- [Troubleshooting](#troubleshooting)
- [Related pages](#related-pages)

## Running the application

### Online test app (small tasks)

A hosted instance is available for test-running the app at **[https://degi.shinyapps.io/redd-abacus/](https://degi.shinyapps.io/redd-abacus/)**. It works well for small tasks and exploring the interface, but for heavy use, large rasters, or full analyses, it is recommended to run REDD-Abacus 2 as a local app using one of the options below.

### Locally from GitHub

Install R (version 4.3.0 or later), then run the following in the R or RStudio console:

```r
if (!requireNamespace("shiny", quietly = TRUE)) {
  install.packages("shiny")
}
shiny::runGitHub("redd-abacus", "degi")
```

The app checks for its R package dependencies when it starts. If an automatic installation fails, follow the dependency instructions in the [project README](https://github.com/degi/redd-abacus#installation--how-to-run).

### Locally from a downloaded or cloned copy

1. Download or clone the [REDD-Abacus repository](https://github.com/degi/redd-abacus).
2. Open the project folder in R/RStudio.
3. Install the dependencies listed in the [README](https://github.com/degi/redd-abacus#installation--how-to-run), including the `abacuslib` package.
4. Start the app from that folder:

   ```r
   shiny::runApp()
   ```

Alternatively, run `Rscript run_abacus.R` from a terminal. That launcher uses `http://127.0.0.1:3838`. The simpler `run_app.R` launcher also starts the application from the current project folder.

## Quick start: analyze the example data

This walkthrough uses the example Tanjung Jabung Barat maps for 1990 and 2024. The same sequence applies to your own categorical land-cover rasters.

Screenshots throughout the tab guides illustrate the app interface and example project; the selected years, values, and scenario settings may vary between views.

### Prepare the example files

1. Download the [REDD-Abacus example project ZIP](https://github.com/degi/redd-abacus/raw/refs/heads/main/data/redd_abacus_project_example.zip) and extract it on your computer. The archive includes example carbon-stock and NPV tables.
2. Download the example rasters: [tanjungjb_1990.tif](https://raw.githubusercontent.com/degi/redd-abacus/main/data/landcover/tanjungjb_1990.tif) and [tanjungjb_2024.tif](https://raw.githubusercontent.com/degi/redd-abacus/main/data/landcover/tanjungjb_2024.tif). Download the matching [landcover.csv legend](https://raw.githubusercontent.com/degi/redd-abacus/main/data/landcover/landcover.csv) as well.
3. Keep the extracted archive tables and downloaded map/legend files together. You will upload the two rasters and legend individually in the next steps. Alternatively, the ZIP can be restored using **Options → Upload Project Archive (.zip)**.

### Load maps and inspect changes

1. Open REDD-Abacus and select **Land Cover → Land Cover Maps**.
2. Add `tanjungjb_1990.tif`: drag it onto the upload area (or choose it), leave **Land cover map** selected, confirm the acquisition year is **1990**, and select **Add map**.
3. Repeat with `tanjungjb_2024.tif`, checking the year is **2024**.
4. In the **Land cover legend** card, open **Options → Import legend from CSV** and select `landcover.csv`. Confirm the class labels and colors now appear instead of generic class names.
5. Select **Land Cover Changes**. Review the trend and the transition matrix for **1990 → 2024**. Switch between **Matrix** and **Bar**, and between area and rate where useful. Use the period controls if you want to compare a different pair of years.

![Example land-cover trend and transition matrix](./images/land-cover-trend-transition-matrix.png)
{: width="900" }

*The trend spans the available map years; the matrix shown is filtered to 2009–2024.*

### Calculate emissions

1. Select **Emission → Carbon stock change emissions**. Confirm that the period is **1990 → 2024**.
2. Load carbon stocks into **Carbon stocks by land cover class**. Either import `carbonstock.csv` from the extracted example archive using **Options → Import C-stock from CSV**, or use **Apply general reference defaults** in the Options menu.
3. If applying defaults, review the confirmation and unmatched-class suggestions. Preserve existing local values where available; do not accept a guessed class match without checking it. Defaults are global estimates, not locally measured values.
4. Review the emission-intensity map and summary. Check the gross emission, sequestration, and net values; these are driven by the selected maps, transition area, and carbon-stock table.
5. Open **GHG flux emissions** to add any annual factors relevant to the study. For direct table import, use a CSV with `applies_to,efactor,source`. The archive's `other_emission.csv` uses expanded `zone_id,lc_id,efactor,source` columns; use the full archive restore for project state or convert/enter factors in the direct-upload format rather than uploading that file unchanged.
6. Open **Combined emissions** to review biomass-change emissions together with the selected flux sources.

![Carbon stocks and carbon emission summary](./images/carbon-stock-change-emissions.png)
{: width="900" }

*Carbon-stock emissions for the selected 2009–2024 period.*

### Create and compare a projection scenario

1. Select **Projection → Intervention scenarios**. If no scenario exists, the app opens the scenario setup form; otherwise select **Add**.
2. Enter a scenario name and optional description.
3. Choose the **Period (Land cover changes)** maps. For the example, use the historical period that you intend to use as the transition basis.
4. Set **Number of iterations** to the desired projection length.
5. Select any **Zonation maps** and **Flux emission sources** that should apply. Leave zonation unselected for an all-area scenario.
6. Select **Add scenario**. The baseline and the new scenario appear in the scenario editor.
7. Choose a zone and iteration/period in the editor. Review transition probabilities, and only change them where you have a documented intervention assumption.
8. Select **Projection summary** to compare cumulative emissions across the available scenarios. Use the available filters to inspect net, positive, and negative emissions.

### Compare economic trade-offs

1. Select **Economic Trade-Off → Net Present Value**.
2. Import `npv.csv` from the extracted example archive, or open **Options → Apply general reference defaults**. Use local per-hectare NPVs whenever available; check currency, discounting, time horizon, and price year before comparing values.
3. Open **Abatement Cost Curve**. Select historical or projected mode, then choose the period, zone, scenario, and flux sources you want included.
4. Review the curve and transition values. Conversion costs are optional; if used, they are one-time net revenue (+) or cost (−) per hectare. The **Initial Threshold** defaults to **5 $/tCO2**.

### Save your work

1. Select **Options** in the top navigation.
2. Under **Download Project Archive (.zip)**, select the download button.
3. Keep the ZIP as your working-project backup. The archive contains `project.rds` for project state, map GeoTIFFs in a `maps/` folder, and readable CSV/configuration files. Map rasters are loaded lazily when restoring. Older archives may embed the rasters in `project.rds` and require more memory to restore. Do not edit `project.rds` manually.

Use the example data to learn the workflow, not as a substitute for checking whether the maps, default carbon values, flux factors, or economic assumptions are appropriate for your own analysis.

## Step-by-step guides by app tab

Each guide follows the corresponding main tab in the app and includes instructions for its **Documentation** sub-tab and related reference pages.

- [Land Cover: maps, changes, and zonation](/manual-land-cover)
- [Emission: carbon stocks and GHG fluxes](/manual-emission)
- [Projection: scenarios and summaries](/manual-projection)
- [Economic Trade-Off: NPV and abatement costs](/manual-economic-trade-off)

## Importing, saving, and exporting data

### Project archive

Use **Options** in the navigation bar to manage a complete project:

- **Upload Project Archive (.zip)** restores a previously exported project, including maps, zonation, parameter tables, emissions, and projection scenarios.
- **Download Project Archive (.zip)** saves the current project data and uploaded maps in a portable archive. Map rasters are stored as GeoTIFF sidecars under `maps/` to reduce restore memory use.

Download an archive before closing or refreshing a session if you need to preserve your work. The archive contains `project.rds` for project state, map GeoTIFF sidecars under `maps/`, and readable CSV/configuration files. Do not edit `project.rds` manually.

To convert an older archive, restore it using an instance with enough memory, then download it again from the current app. The new archive stores map rasters separately and should use less memory when restored. The bundled example archive is an older format, so its first restore may still need a larger instance.

Google Drive integration is currently disabled by default and is intended for a hosted deployment. When it is enabled and configured, the same dialog offers:

- **Open from Drive** to select and restore a REDD-Abacus ZIP archive.
- **Save to Drive** to select a Drive folder for a new archive, or select an existing archive to replace it.

Drive access uses Google's sign-in and file picker. The app requests access to files that you explicitly select; it does not save Google credentials in the project archive.

![Project archive options](./images/project-archive-options.png)
{: width="750" }

*Upload an existing project archive or download the current project data and parameters.*

### Google Drive setup

Direct Drive access is optional and requires a Google Cloud project. Local ZIP upload and download continue to work independently. To enable Drive on a hosted deployment, set `REDD_ABACUS_GOOGLE_DRIVE_ENABLED=true` along with the Google configuration below. The Drive controls are hidden and Google scripts are not loaded unless this flag is enabled.

1. In Google Cloud Console, enable the **Google Drive API** and **Google Picker API**, and configure the OAuth consent screen.
2. Create an OAuth 2.0 **Web application** client. Add the exact origins used to open the app to its authorized JavaScript origins (for example `http://127.0.0.1:3838` for the local launcher, `http://localhost:3838` if you use that hostname, and the HTTPS origin of the hosted app).
3. Create an API key for the Picker API and restrict it to the app's allowed origins and the Google Picker API. Note the Google Cloud project number for the Picker app ID.
4. Set these environment variables for the R process that runs the app:

   ```text
   REDD_ABACUS_GOOGLE_CLIENT_ID=your-oauth-web-client-id
   REDD_ABACUS_GOOGLE_API_KEY=your-restricted-picker-api-key
   REDD_ABACUS_GOOGLE_APP_ID=your-google-cloud-project-number
   REDD_ABACUS_GOOGLE_DRIVE_ENABLED=true
   ```

   Set these in the hosting service's environment-variable configuration; do not commit credentials or secrets to the repository. Restart the R process after changing the variables. Do not enable this on a local deployment unless you specifically intend to test the hosted OAuth flow.

The OAuth client ID, Picker API key, and project number are browser-visible configuration values; protect the API key with origin and API restrictions. OAuth access tokens are short-lived and used only to complete the selected Drive operation.

### Common table formats

| Input | CSV columns | Units/notes |
| --- | --- | --- |
| Land-cover legend | `lc_id,color,label,description` | IDs must match raster cell values |
| Carbon stock | `lc_id,c` | `c` in t C/ha |
| NPV table | `lc_id,npv` | Per-hectare NPV; document currency and price basis |
| Direct GHG flux table upload | `applies_to,efactor,source` | Annual factor and source; see the [Emission guide](/manual-emission) |
| Saved archive flux table | `zone_id,lc_id,efactor,source` | Normalized representation written in the project archive |
| Conversion-cost matrix | Land-use IDs as row and column headings | One-time net revenue (+) or cost (−) per hectare |

The example archive also contains files such as `landcover.csv`, `lc_changes.csv`, `carbonstock.csv`, `npv.csv`, `other_emission.csv`, `zonation.csv`, and `conversion_cost_matrix.csv`. These files document the archived project; not all are intended for direct upload through an individual table control.

### Exporting results

Use the download controls provided with a table, chart, or map to save its available output. The formats offered depend on the selected view. Keep the project archive as well as any exported result tables or figures so that both the inputs and the analysis outputs can be reproduced.

## Interpreting results and limitations

- **Use consistent spatial inputs.** Maps must cover the intended area and use class IDs that match the legend. Review transitions for alignment or classification artifacts.
- **Do not infer causation from transitions.** Observed changes describe mapped patterns; they do not prove why a change occurred or guarantee it will continue.
- **Prefer local parameters.** Carbon-stock and NPV defaults are estimates based on published/global evidence. They are starting points, not substitutes for local measurements or published values.
- **Keep accounting boundaries consistent.** The biomass change calculation uses carbon stocks; do not add a soil or peat pool twice. Annual flux factors represent a separate component and need a suitable time interval.
- **Report omissions.** Carbon-stock and flux inputs may not include every pool, gas, or process. State relevant exclusions; results are not a complete inventory unless all required sources are represented.
- **Check units and sign conventions.** Biomass-change emissions are positive when carbon stock decreases and negative when it increases. Flux factors and NPV values must use compatible area, time, and currency bases.
- **Distinguish transition-based curve totals from landscape totals.** The Abatement Cost Curve evaluates only land-cover change transitions (`i ≠ j`) and excludes recurring GHG fluxes from persistent, unchanged land (`i = j`). Check the Abatement Cost Summary panel for persistent and combined flux totals whenever persistent flux emissions exist.
- **Treat projections as scenarios.** Projected land-cover and emission paths depend on the historical transitions and assumptions supplied. They are not forecasts or guarantees.
- **Compare compatible scenarios.** Baselines, time horizons, units, and accounting assumptions must be compatible for scenario or abatement comparisons to be meaningful.
- **Document assumptions.** Record sources, conversion values, scenario changes, chosen periods, and filters used to create each reported result.
- **Review reference sources.** Use the relevant guides in the [Emission](/manual-emission), [Projection](/manual-projection), and [Economic Trade-Off](/manual-economic-trade-off) sections to inspect methods and citations.

## Troubleshooting

| Issue | What to check |
| --- | --- |
| A map or class is missing | Confirm that the map is categorical, the legend IDs match its cell values, and each required map has finished uploading. |
| Transitions look implausible | Check class-ID consistency between years, legend labels, map alignment, and selected dates/zones. |
| Emissions are zero or incomplete | Check that carbon stocks are populated, the correct periods are selected, and any required flux sources are enabled. |
| A flux CSV is rejected | For direct table upload, use `applies_to,efactor,source`. Do not upload the archive's `zone_id,lc_id,...` file to that control. |
| The project does not restore | Make sure you selected the complete exported `.zip` archive rather than an extracted CSV or the internal `project.rds` file. |
| Work disappears after leaving the app | Restore the last downloaded archive; download an updated archive regularly to preserve recent changes. |

For installation and dependency issues, consult the [project README](https://github.com/degi/redd-abacus#installation--how-to-run).

## Related pages

- [About REDD-Abacus 2]({{ '/about/' | relative_url }})
- [Land Cover guide]({{ '/manual-land-cover/' | relative_url }})
- [Emission guide]({{ '/manual-emission/' | relative_url }})
- [Projection guide]({{ '/manual-projection/' | relative_url }})
- [Economic Trade-Off guide]({{ '/manual-economic-trade-off/' | relative_url }})
- [Data formats and glossary]({{ '/appendix/' | relative_url }})
- [References and citation]({{ '/references/' | relative_url }})
