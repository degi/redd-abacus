---
layout: page
title: User Manual
permalink: /manual/
---

# REDD-Abacus 2 User Manual

REDD-Abacus 2 is a browser-based R Shiny application for exploring land-cover change, estimating associated greenhouse-gas emissions, projecting reference and intervention scenarios, and comparing economic trade-offs. This manual describes the current application, not the legacy Abacus SP installation process.

The hosted application is currently inactive. See [Running the application](#running-the-application) for local setup instructions.

## Contents

- [Running the application](#running-the-application)
- [Quick start: analyze the example data](#quick-start-analyze-the-example-data)
- [How to work through the tabs](#how-to-work-through-the-tabs)
  - [Land Cover](#land-cover)
  - [Emission](#emission)
  - [Projection](#projection)
  - [Economic Trade-Off](#economic-trade-off)
- [Importing, saving, and exporting data](#importing-saving-and-exporting-data)
- [Interpreting results and limitations](#interpreting-results-and-limitations)
- [Troubleshooting](#troubleshooting)
- [Related pages](#related-pages)

## Running the application

The hosted application is currently inactive; use one of the local setup options below.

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

Screenshots throughout this manual illustrate the app interface and example project; the selected years, values, and scenario settings may vary between views.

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
3. Keep the ZIP as your working-project backup. The archive contains `project.rds` for restoring the full project state, as well as readable CSV/configuration files. Do not edit `project.rds` manually.

Use the example data to learn the workflow, not as a substitute for checking whether the maps, default carbon values, flux factors, or economic assumptions are appropriate for your own analysis.

## How to work through the tabs

The main workflow is to load land-cover maps and a legend, review land-cover transitions, enter or check carbon and flux parameters, and then compare projections and economic outcomes. The **Documentation** sub-tab in each main tab provides additional in-app methodology information.

### Land Cover

#### Land Cover Maps

1. Open **Land Cover → Land Cover Maps**.
2. Drag a map file onto the upload area or select it there. The upload accepts GeoTIFF files (`.tif`/`.tiff`) and shapefiles (`.shp` or a zipped shapefile).
3. In the **Map details** dialog, choose **Land cover map** and enter its acquisition year. To load a boundary or other zone layer, choose **Zonation map** and give it a label instead.
4. Select **Add map**. Repeat for each land-cover year and zonation layer you need.
5. Review the map and legend. Import a legend from the **Land cover legend → Options** menu if required.

![Land Cover Maps upload area](./images/land-cover-map-upload.png)
{: width="900" }

*Choose or drag a GeoTIFF or supported shapefile onto the upload area.*

![Map details dialog for selecting map type and acquisition year](./images/map-details-year-dialog.png)
{: width="900" }

*Set the map type and acquisition year before adding the uploaded file.*

Land-cover rasters should be categorical: their cell values identify classes, not continuous measurements. The raster cell values must correspond to the IDs in your land-cover legend. Keep the same class IDs and meanings across years; otherwise apparent transitions may reflect a changed coding scheme rather than land-cover change.

The legend associates each class ID with its display color, label, and optional description. If preparing a legend CSV, use these column names:

| Column | Meaning |
| --- | --- |
| `lc_id` | Integer class ID used in the categorical map |
| `color` | Display color for the class |
| `label` | Short land-cover name |
| `description` | Optional explanatory text |

Use the map controls to select or compare available years. Check that the mapped extent, class colors, and labels make sense before continuing. Different map sources may have different resolutions or coordinate reference systems; check the resulting map and transition totals after loading.

![Two example land-cover maps for 1990 and 1994](./images/land-cover-maps-1990-1994.png)
{: width="900" }

*Example maps after upload. Import a legend to replace generic class labels with meaningful names.*

#### Land Cover Changes

Choose the observation years and, where available, a zone to inspect the area assigned to each class and the transitions between classes. These summaries provide the historical land-cover-change basis used in later calculations.

Review the transitions for unexpected class IDs, missing areas, or implausible changes. An incorrect legend or inconsistent map coding will carry through to emissions and projections.

![Land-cover maps displayed with a peat zonation layer](./images/land-cover-maps-with-zonation.png)
{: width="900" }

*A zonation layer can be loaded alongside land-cover maps for zone-specific analysis.*

#### Zonation layers

Zonation layers divide the study area into reporting or analysis regions (for example, administrative zones or peat classes). Use the available zone selectors to compare results for a zone or for the whole study area. The **Options** dialog can import the supplied peat map as a zonation layer when land-cover maps are loaded.

### Emission

Emission calculations combine changes in biomass carbon stocks with any configured non-biomass greenhouse-gas fluxes. Check units, land-cover IDs, periods, and source selections before interpreting results.

![Emission module documentation and carbon-stock lookup](./images/emission-documentation.png)
{: width="900" }

*The in-app Documentation sub-tab includes methodology and reference information.*

#### Carbon stock change emissions

Enter or import the living-biomass carbon stock for each land-cover class. The table is shown in the Emission tab and can be edited directly or imported from the **Carbon stocks by land cover class → Options** menu. The table uses `lc_id` and `c`, where `c` is carbon stock in tonnes of carbon per hectare (t C/ha). Use comparable carbon pools and locally appropriate estimates across classes.

If you choose **Apply general reference defaults** in the carbon-stock table's Options menu, the app fills only zero or unset values. These cross-region median proxies are estimates, not local measurements. Prefer local values where available and review the published values using the **View default lookup table** link and the linked documentation page.

![Carbon-stock options with the reference-default action](./images/carbon-stock-default-options.png)
{: width="900" }

*Review the lookup information before applying estimated values.*

For a transition from class *i* to class *j*, the biomass-change intensity is:

```text
(C_i - C_j) × 44/12 = t CO2e/ha
```

The app multiplies the intensity by the transition area to calculate total emissions. A positive value represents emissions; a negative value represents removals. When using the app's default carbon-stock lookup, treat those values as global estimates: prioritize local measurements when available, and review the published sources linked from the carbon-stock documentation.

#### GHG flux emissions

Use this section for annual flux factors that are not represented by the biomass stock-change calculation. Enter a factor for the applicable land cover and, where relevant, zone. The table's factor is an annual quantity, expressed in t CO2e/ha/year; add a source so that the estimate can be traced.

For direct CSV import into this table, the expected columns are:

| Column | Meaning |
| --- | --- |
| `applies_to` | Land-cover/zone applicability selected for the factor |
| `efactor` | Annual emission factor |
| `source` | Citation or source note |

The project archive stores the expanded table in `other_emission.csv`, using `zone_id`, `lc_id`, `efactor`, and `source`. This archive representation is not the same as the direct table-upload format.

Fluxes are applied over time, so results depend on the duration of the selected interval. Check whether a factor is intended for your location, land-cover class, and gas accounting boundary before applying it.

![GHG flux emission factors and summary](./images/ghg-flux-emission-factors.png)
{: width="900" }

*Example annual peat factors are assigned to selected land-cover classes and a peat zone.*

#### Combined emissions

Use the combined-emissions view to inspect the biomass-change and configured flux contributions together. Select the relevant period, zone, and flux sources where those controls are available. Combined emissions are the sum of the included components; an omitted or unselected flux source is not included in the displayed total.

![Combined carbon-stock and flux emissions](./images/combined-emissions-summary.png)
{: width="900" }

*Combined emissions include both the carbon-stock change and the selected peat flux factors.*

### Projection

#### Intervention scenarios

Projection scenarios use historical land-cover transitions to establish a reference trajectory and allow alternative transition assumptions to be compared. The core land-cover projection is an iterative transition-matrix calculation:

```text
L(t + 1) = L(t) × P
```

Here, `L(t)` is the land-cover distribution at a time step and `P` is the transition-probability matrix. Scenario settings modify transition probabilities or areas relative to the reference assumptions. Review each scenario's settings and its zone/period selection before interpreting its results.

To create a scenario, select **Add First Scenario** (or **Add** when scenarios already exist). Give it a name, optionally add a description, and choose the before/after land-cover maps that define its transition period. Set the number of iterations, then choose any zonation maps and flux sources to apply. Select **Add scenario** to create it.

![Add scenario form](./images/add-projection-scenario.png)
{: width="750" }

*Choose the historical transition period, projection length, zones, and flux sources for a scenario.*

Select a scenario to view it. Use the **Scenario Editor** to review and modify transition assumptions by period and zone; use **Edit** to change the scenario details. The **Edited Items** tab lists changes and provides a reset control and CSV download. The application normalizes modified transition probabilities where required. Keep a record of the source and rationale for any manual adjustment; the software cannot determine whether a policy assumption is realistic.

For step-by-step instructions on locks, proportional redistribution, and a worked land-cover matrix example showing how ratio edits affect downstream matrices and projected class areas, see [Modifying Projection Items & Land-Cover Transitions]({{ '/ref/modifying-projection-items/' | relative_url }}).

![Scenario editor showing converted land-cover areas](./images/edit-projection-transition.png)
{: width="800" }

*Inspect and adjust converted areas for the selected period and land-cover transition.*

![Projection transition matrix by area](./images/projection-transition-areas.png)
{: width="800" }

*The matrix view reports transition areas for the selected interval.*

![Projection transition matrix by rate](./images/projection-transition-rates.png)
{: width="800" }

*Switch to rate view to compare transition proportions between land-cover classes.*

![Edited items in a projection scenario](./images/projection-edited-items.png)
{: width="900" }

*Review recorded changes, add rationale, reset edits, or download the edited-items table.*

#### Projection summary

Compare projected emissions across the baseline and intervention scenarios. Use the available filters to select a period, zone, scenario, and emission type. Net emissions combine positive emissions and removals; the positive and negative views help show those components separately.

![Intervention scenario editor and projected emissions](./images/intervention-scenario-overview.png)
{: width="900" }

*Example intervention scenario with projected land-cover areas and emissions compared with its baseline.*

![Projection summary comparing multiple scenarios](./images/projection-summary-scenarios.png)
{: width="900" }

*Compare cumulative emission trajectories and summary metrics across scenarios.*

### Economic Trade-Off

#### Net Present Value (NPV)

The NPV table supplies land-use values used in opportunity-cost calculations. Enter or import local, per-hectare NPV values when available. To apply the lookup, open **Net Present Value → Options** and choose **Apply general reference defaults**. Check the accounting basis, discount rate, time horizon, and price year for every value; values from different studies may not be directly comparable.

The general default lookup uses medians of documented observations grouped by land-use class. It is a broad global proxy, not a local estimate. Applying defaults fills only zero or unset values; it does not replace existing non-zero entries. Prioritize local evidence and review the original publications linked from the [NPV reference documentation](https://github.com/degi/redd-abacus/blob/main/docs/ref/Land_Use_NPV_References.md).

![Net Present Value table and land-conversion cost matrix](./images/net-present-value-table.png)
{: width="900" }

*Review per-hectare land-use values and any one-time conversion cost or revenue assumptions.*

#### Abatement Cost Curve

The curve ranks land-use transitions by estimated opportunity/abatement cost and summarizes the associated emissions reduction. Results depend on land-cover transitions, carbon stocks, flux factors, NPV values, and any conversion values supplied. Use the controls to select historical or projected results, period, zone, scenario, and applicable flux sources.

When one or more GHG flux sources are enabled (in either **Historical** or **Projected** mode), each transition bar incorporates both the biomass carbon-stock change and the time-averaged recurring flux over the interval duration `T` (`((F_i + F_j) / 2) × T`, matched by zone when zonation is active and summed across active sources). Both the bar width (total transition emission) and the abatement cost denominator reflect this combined intensity, and hovering over or annotating a bar displays the contributing flux source(s) alongside the Carbon stock vs. flux emission breakdown.

> **Note — Persistent emissions are not included on the curve:** The Abatement Cost Curve plots only **land-cover change transitions** (`i ≠ j`), because opportunity cost (`ΔNPV`) measures economic trade-offs from land conversion. **Persistent (unchanged) land covers** (`i = j`) undergo no conversion (`ΔNPV = 0`) and are excluded from the curve bars. Therefore, if recurring GHG fluxes occur on unchanged land (such as continuous peat oxidation on persistent drained peatland), **the cumulative emissions shown on the curve may be lower than total landscape emissions**. When persistent flux exists, the Abatement Cost Summary box reports **Persistent (unchanged)** and **Total &lt;flux&gt;** separately alongside the transition-based curve breakdown.

The conversion-cost matrix represents a one-time net revenue or cost per hectare for changing from one land use to another: positive values are revenues and negative values are costs. Enter values only when supported by the relevant analysis.

The **Initial Threshold ($/tCO2)** in the curve configuration defaults to **5**. It is a curve display/configuration setting; it does not validate the underlying NPV or emissions assumptions.

For a detailed explanation of opportunity cost concepts, four-step matrix construction, worked examples, REDD+ rents vs. costs, accounting stances, and methodological caveats, see [The Basic Methods for Estimating Opportunity Cost]({{ '/ref/opportunity-cost-basic-methods/' | relative_url }}).

![Abatement cost curve with emission and cost threshold summaries](./images/abatement-cost-curve.png)
{: width="900" }

*Review the ranked transitions, selected period, zone, flux sources, and threshold.*

## Importing, saving, and exporting data

### Project archive

Use **Options** in the navigation bar to manage a complete project:

- **Upload Project Archive (.zip)** restores a previously exported project, including maps, zonation, parameter tables, emissions, and projection scenarios.
- **Download Project Archive (.zip)** saves the current project data and uploaded maps in a portable archive.

Download an archive before closing or refreshing a session if you need to preserve your work. The archive contains `project.rds` for restoring the full project state, alongside readable CSV/configuration files. Do not edit `project.rds` manually.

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
| Direct GHG flux table upload | `applies_to,efactor,source` | Annual factor and source; see the GHG flux section |
| Saved archive flux table | `zone_id,lc_id,efactor,source` | Normalized representation written in the project archive |
| Conversion-cost matrix | Land-use IDs as row and column headings | One-time net revenue (+) or cost (−) per hectare |

The example archive also contains files such as `landcover.csv`, `lc_changes.csv`, `carbonstock.csv`, `npv.csv`, `other_emission.csv`, `zonation.csv`, and `conversion_cost_matrix.csv`. These files document the archived project; not all are intended for direct upload through an individual table control.

### Exporting results

Use the download controls provided with a table, chart, or map to save its available output. The formats offered depend on the selected view. Keep the project archive as well as any exported result tables or figures so that both the inputs and the analysis outputs can be reproduced.

## Interpreting results and limitations

- **Use consistent spatial inputs.** Maps must cover the intended area and use class IDs that match the legend. Review transitions for alignment or classification artifacts.
- **Prefer local parameters.** Carbon-stock and NPV defaults are estimates based on published/global evidence. They are starting points, not substitutes for local measurements or published values.
- **Keep accounting boundaries consistent.** The biomass change calculation uses carbon stocks; do not add a soil or peat pool twice. Annual flux factors represent a separate component and need a suitable time interval.
- **Check units and sign conventions.** Biomass-change emissions are positive when carbon stock decreases and negative when it increases. Flux factors and NPV values must use compatible area, time, and currency bases.
- **Distinguish transition-based curve totals from landscape totals.** The Abatement Cost Curve evaluates only land-cover change transitions (`i ≠ j`) and excludes recurring GHG fluxes from persistent, unchanged land (`i = j`). Check the Abatement Cost Summary panel for persistent and combined flux totals whenever persistent flux emissions exist.
- **Treat projections as scenarios.** Projected land-cover and emission paths depend on the historical transitions and assumptions supplied. They are not forecasts or guarantees.
- **Document assumptions.** Record sources, conversion values, scenario changes, chosen periods, and filters used to create each reported result.
- **Review reference sources.** Use the published [carbon-stock reference]({{ '/ref/carbon-stock-reference/' | relative_url }}), [NPV references]({{ '/ref/land-use-npv-references/' | relative_url }}), [projection modification guide]({{ '/ref/modifying-projection-items/' | relative_url }}), [opportunity-cost methods guide]({{ '/ref/opportunity-cost-basic-methods/' | relative_url }}), and in-app Documentation sub-tabs to inspect methods and citations.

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
- [Methods and calculations]({{ '/background/' | relative_url }})
- [Modifying projection items & land-cover transitions]({{ '/ref/modifying-projection-items/' | relative_url }})
- [Basic methods for estimating opportunity cost]({{ '/ref/opportunity-cost-basic-methods/' | relative_url }})
- [Data formats and glossary]({{ '/appendix/' | relative_url }})
- [References and citation]({{ '/references/' | relative_url }})
