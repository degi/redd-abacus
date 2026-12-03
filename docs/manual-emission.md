---
title: Emission Guide
---

# Emission

Emission calculations combine changes in biomass carbon stocks with any configured non-biomass greenhouse-gas fluxes. Check units, land-cover IDs, periods, and source selections before interpreting results.

**On this page**

- [Carbon stock change emissions](#carbon-stock-change-emissions)
  - [Enter carbon-stock values](#enter-carbon-stock-values)
  - [Calculate biomass-change emissions](#calculate-biomass-change-emissions)
  - [Interpret stock estimates](#interpret-stock-estimates)
- [GHG flux emissions](#ghg-flux-emissions)
  - [Enter annual factors](#enter-annual-factors)
  - [Apply factors over intervals](#apply-factors-over-intervals)
  - [Review flux references](#review-flux-references)
- [Combined emissions](#combined-emissions)
  - [Combine emission components](#combine-emission-components)
  - [Interpret combined totals](#interpret-combined-totals)
- [Related pages](#related-pages)
  - [Carbon Stock Reference]({{ '/ref/carbon-stock-reference/' | relative_url }})
    - [How to use these values]({{ '/ref/carbon-stock-reference/#carbon-how-to-use' | relative_url }})
    - [Tropical Southeast Asia]({{ '/ref/carbon-stock-reference/#carbon-se-asia' | relative_url }})
    - [Latin America]({{ '/ref/carbon-stock-reference/#carbon-latin-america' | relative_url }})
    - [Tropical Africa]({{ '/ref/carbon-stock-reference/#carbon-africa' | relative_url }})
    - [Global anchors and other regions]({{ '/ref/carbon-stock-reference/#carbon-global-anchors' | relative_url }})
    - [Soil, peat and add-on modules]({{ '/ref/carbon-stock-reference/#carbon-soil-peat' | relative_url }})
    - [Notes and limitations]({{ '/ref/carbon-stock-reference/#carbon-notes' | relative_url }})
  - [Peat GHG Flux Factors]({{ '/ref/peat-ghg-flux-factors/' | relative_url }})
    - [Southeast Asia benchmark]({{ '/ref/peat-ghg-flux-factors/#southeast-asia-benchmark-hergoualch--verchot-2014' | relative_url }})
    - [Other estimates by land cover]({{ '/ref/peat-ghg-flux-factors/#other-estimates-by-land-cover' | relative_url }})
    - [IPCC Tier 1 defaults, tropical peat]({{ '/ref/peat-ghg-flux-factors/#ipcc-tier-1-defaults-tropical-peat' | relative_url }})
    - [Other regions]({{ '/ref/peat-ghg-flux-factors/#other-regions' | relative_url }})
    - [Notes on units and gas weights]({{ '/ref/peat-ghg-flux-factors/#notes-on-units-and-gas-weights' | relative_url }})
  - [Mineral Soil GHG Flux Factors]({{ '/ref/mineral-soil-ghg-flux-factors/' | relative_url }})
    - [Soil carbon]({{ '/ref/mineral-soil-ghg-flux-factors/#soil-carbon' | relative_url }})
    - [Nitrous oxide from nitrogen inputs]({{ '/ref/mineral-soil-ghg-flux-factors/#nitrous-oxide-from-nitrogen-inputs' | relative_url }})
    - [Methane from flooded rice]({{ '/ref/mineral-soil-ghg-flux-factors/#methane-from-flooded-rice' | relative_url }})
    - [Field and synthesis studies]({{ '/ref/mineral-soil-ghg-flux-factors/#field-and-synthesis-studies' | relative_url }})
    - [Notes and assumptions]({{ '/ref/mineral-soil-ghg-flux-factors/#notes-and-assumptions' | relative_url }})

![Emission module documentation and carbon-stock lookup](./images/emission-documentation.png)
{: width="900" }

*The in-app Documentation sub-tab includes methodology and reference information.*

## Carbon stock change emissions

### Enter carbon-stock values

Enter or import the living-biomass carbon stock for each land-cover class. The table is shown in the Emission tab and can be edited directly or imported from the **Carbon stocks by land cover class → Options** menu. The table uses `lc_id` and `c`, where `c` is carbon stock in tonnes of carbon per hectare (t C/ha). Use comparable carbon pools and locally appropriate estimates across classes.

If you choose **Apply general reference defaults** in the carbon-stock table's Options menu, the app fills only zero or unset values. These cross-region median proxies are estimates, not local measurements. Prefer local values where available and review the published values in the [Carbon Stock Reference]({{ '/ref/carbon-stock-reference/' | relative_url }}) guide or under **Emission → Documentation → Carbon Stock Reference** in the app.

![Carbon-stock options with the reference-default action](./images/carbon-stock-default-options.png)
{: width="900" }

*Review the lookup information before applying estimated values.*

### Calculate biomass-change emissions

For a transition from class *i* to class *j*, the biomass-change intensity is:

```text
(C_i - C_j) × 44/12 = t CO2e/ha
```

The app multiplies the intensity by the transition area to calculate total emissions. A positive value represents emissions; a negative value represents removals. When using the app's default carbon-stock lookup, treat those values as global estimates: prioritize local measurements when available and review the published sources in the reference guide.

### Interpret stock estimates

`C_i` and `C_j` are carbon stocks in t C/ha; `I_biomass` is intensity in t CO2e/ha. The app documents above-ground and below-ground biomass stocks, including time-averaged stocks where the source provides them. If a source provides only above-ground biomass, the documented fallback estimates total biomass using a below-ground-to-above-ground ratio of 0.25. Treat that as an assumption, not a local measurement. Keep pools, region, stand age or rotation basis, and measurement methods comparable; do not add pools already included in a total.

## GHG flux emissions

### Enter annual factors

Use this section for annual flux factors that are not represented by the biomass stock-change calculation. Enter a factor for the applicable land cover and, where relevant, zone. The table's factor is an annual quantity, expressed in t CO2e/ha/year; add a source so that the estimate can be traced.

For direct CSV import into this table, the expected columns are:

| Column | Meaning |
| --- | --- |
| `applies_to` | Land-cover/zone applicability selected for the factor |
| `efactor` | Annual emission factor |
| `source` | Citation or source note |

The project archive stores the expanded table in `other_emission.csv`, using `zone_id`, `lc_id`, `efactor`, and `source`. This archive representation is not the same as the direct table-upload format.

### Apply factors over intervals

Flux factors represent recurring emissions such as peat oxidation, fertilizer N2O, or wetland CH4. They must match the applicable land-cover class, zone, period, and source. Overlapping applicable rows within one source are averaged for a pixel; factors from separate active sources are then summed.

For a transition period of `T` years, the flux intensity uses the mean of the applicable annual factors at the initial and final land-cover classes:

```text
I_flux = ((EF_at_t1 + EF_at_t2) / 2) × T
```

Here, `EF` is in t CO2e/ha/year and `I_flux` is in t CO2e/ha over the transition period. Fluxes are applied over time, so results depend on the duration of the selected interval. Check that the factor's time basis, location, land-cover class, and gases align with the analysis interval and accounting boundary.

### Review flux references

For published peat and mineral-soil factors, see [Peat GHG Flux Factors]({{ '/ref/peat-ghg-flux-factors/' | relative_url }}) and [Mineral Soil GHG Flux Factors]({{ '/ref/mineral-soil-ghg-flux-factors/' | relative_url }}). Both guides are also under **Emission → Documentation** in the app.

![GHG flux emission factors and summary](./images/ghg-flux-emission-factors.png)
{: width="900" }

*Example annual peat factors are assigned to selected land-cover classes and a peat zone.*

## Combined emissions

### Combine emission components

Use the combined-emissions view to inspect the biomass-change and configured flux contributions together. Select the relevant period, zone, and flux sources where those controls are available. Combined emissions are the sum of the included components; an omitted or unselected flux source is not included in the displayed total.

The combined pixel-level intensity is:

```text
I_total = I_biomass + I_flux
```

### Interpret combined totals

Landscape totals integrate the relevant pixel intensities over area. The result is not a complete GHG inventory unless all required gases, pools, and sources are represented.

![Combined carbon-stock and flux emissions](./images/combined-emissions-summary.png)
{: width="900" }

*Combined emissions include both the carbon-stock change and the selected peat flux factors.*

## Related pages

- [User Manual](/manual)
- [Carbon Stock Reference]({{ '/ref/carbon-stock-reference/' | relative_url }})
  - [How to use these values]({{ '/ref/carbon-stock-reference/#carbon-how-to-use' | relative_url }})
  - [Tropical Southeast Asia]({{ '/ref/carbon-stock-reference/#carbon-se-asia' | relative_url }})
  - [Latin America]({{ '/ref/carbon-stock-reference/#carbon-latin-america' | relative_url }})
  - [Tropical Africa]({{ '/ref/carbon-stock-reference/#carbon-africa' | relative_url }})
  - [Global anchors and other regions]({{ '/ref/carbon-stock-reference/#carbon-global-anchors' | relative_url }})
  - [Soil, peat and add-on modules]({{ '/ref/carbon-stock-reference/#carbon-soil-peat' | relative_url }})
  - [Notes and limitations]({{ '/ref/carbon-stock-reference/#carbon-notes' | relative_url }})
- [Peat GHG Flux Factors]({{ '/ref/peat-ghg-flux-factors/' | relative_url }})
  - [Southeast Asia benchmark]({{ '/ref/peat-ghg-flux-factors/#southeast-asia-benchmark-hergoualch--verchot-2014' | relative_url }})
  - [Other estimates by land cover]({{ '/ref/peat-ghg-flux-factors/#other-estimates-by-land-cover' | relative_url }})
  - [IPCC Tier 1 defaults, tropical peat]({{ '/ref/peat-ghg-flux-factors/#ipcc-tier-1-defaults-tropical-peat' | relative_url }})
  - [Other regions]({{ '/ref/peat-ghg-flux-factors/#other-regions' | relative_url }})
  - [Notes on units and gas weights]({{ '/ref/peat-ghg-flux-factors/#notes-on-units-and-gas-weights' | relative_url }})
- [Mineral Soil GHG Flux Factors]({{ '/ref/mineral-soil-ghg-flux-factors/' | relative_url }})
  - [Soil carbon]({{ '/ref/mineral-soil-ghg-flux-factors/#soil-carbon' | relative_url }})
  - [Nitrous oxide from nitrogen inputs]({{ '/ref/mineral-soil-ghg-flux-factors/#nitrous-oxide-from-nitrogen-inputs' | relative_url }})
  - [Methane from flooded rice]({{ '/ref/mineral-soil-ghg-flux-factors/#methane-from-flooded-rice' | relative_url }})
  - [Field and synthesis studies]({{ '/ref/mineral-soil-ghg-flux-factors/#field-and-synthesis-studies' | relative_url }})
  - [Notes and assumptions]({{ '/ref/mineral-soil-ghg-flux-factors/#notes-and-assumptions' | relative_url }})
- [Projection guide](/manual-projection)
