---
title: Economic Trade-Off Guide
---

# Economic Trade-Off

Use this tab to review per-hectare net present values and compare opportunity costs for land-cover transitions. Results depend on the land-cover transitions, carbon stocks, flux factors, NPV values, and any conversion values supplied.

**On this page**

- [Net Present Value (NPV)](#net-present-value-npv)
  - [Enter NPV values](#enter-npv-values)
  - [Understand NPV assumptions](#understand-npv-assumptions)
  - [Apply reference defaults](#apply-reference-defaults)
- [Abatement Cost Curve](#abatement-cost-curve)
  - [Select curve results](#select-curve-results)
  - [Understand curve coverage](#understand-curve-coverage)
  - [Set conversion values and threshold](#set-conversion-values-and-threshold)
  - [Calculate abatement cost](#calculate-abatement-cost)
- [Related pages](#related-pages)
  - [Opportunity Cost Reference]({{ '/ref/opportunity-cost-basic-methods/' | relative_url }})
    - [Overview: What Are Opportunity Costs in REDD+?]({{ '/ref/opportunity-cost-basic-methods/#overview' | relative_url }})
    - [Four Required Inputs and Harmonized Building Blocks]({{ '/ref/opportunity-cost-basic-methods/#four-inputs' | relative_url }})
    - [Core Equations and Sign Conventions]({{ '/ref/opportunity-cost-basic-methods/#core-equations' | relative_url }})
    - [Four Analytical Steps to Derive an Opportunity Cost Curve]({{ '/ref/opportunity-cost-basic-methods/#four-analytical-steps' | relative_url }})
    - [Worked Numerical Examples]({{ '/ref/opportunity-cost-basic-methods/#worked-examples' | relative_url }})
    - [Carbon Price Thresholds, Abatement Potential and REDD+ Rents]({{ '/ref/opportunity-cost-basic-methods/#thresholds-and-rents' | relative_url }})
    - [Accounting Stances and Methodological Safeguards]({{ '/ref/opportunity-cost-basic-methods/#stances-levels-safeguards' | relative_url }})
  - [Land Use NPV References]({{ '/ref/land-use-npv-references/' | relative_url }})
    - [Exchange rates used]({{ '/ref/land-use-npv-references/#exchange-rates-used' | relative_url }})
    - [Asia]({{ '/ref/land-use-npv-references/#asia' | relative_url }})
    - [Africa]({{ '/ref/land-use-npv-references/#africa' | relative_url }})
    - [South America]({{ '/ref/land-use-npv-references/#south-america' | relative_url }})
    - [Abatement cost cross-checks and notes]({{ '/ref/land-use-npv-references/#abatement-cost-cross-checks-and-notes' | relative_url }})

## Net Present Value (NPV)

### Enter NPV values

The NPV table supplies land-use values used in opportunity-cost calculations. Enter or import local, per-hectare NPV values when available. To apply the lookup, open **Net Present Value → Options** and choose **Apply general reference defaults**. Check the accounting basis, discount rate, time horizon, and price year for every value; values from different studies may not be directly comparable.

### Understand NPV assumptions

Net present value is the discounted value of benefits minus costs over the analysis horizon:

```text
NPV = sum from t = 0 to n of (B_t - C_t) / (1 + r)^t
```

`B_t` and `C_t` are benefits and costs in year `t`; `r` is the real discount rate. The module reports land-use NPV per hectare. Record currency, price year, discount rate, time horizon, and accounting stance (for example, private or social) so that compared values use compatible assumptions.

### Apply reference defaults

The general default lookup uses medians of documented observations grouped by land-use class. It is a broad global proxy, not a local estimate. Applying defaults fills only zero or unset values; it does not replace existing non-zero entries. The source studies may use different currencies, price years, discount rates, time horizons, accounting bases, and local conditions; the lookup does not harmonize those differences. Prioritize local evidence and review the original publications in the [Land Use NPV References]({{ '/ref/land-use-npv-references/' | relative_url }}) guide, also available under **Economic Trade-Off → Documentation** in the app.

![Net Present Value table and land-conversion cost matrix](./images/net-present-value-table.png)
{: width="900" }

*Review per-hectare land-use values and any one-time conversion cost or revenue assumptions.*

## Abatement Cost Curve

### Select curve results

The curve ranks land-use transitions by estimated opportunity/abatement cost and summarizes the associated emissions reduction. Use the controls to select historical or projected results, period, zone, scenario, and applicable flux sources.

### Understand curve coverage

When one or more GHG flux sources are enabled (in either **Historical** or **Projected** mode), each transition bar incorporates both the biomass carbon-stock change and the time-averaged recurring flux over the interval duration `T` (`((F_i + F_j) / 2) × T`, matched by zone when zonation is active and summed across active sources). Both the bar width (total transition emission) and the abatement cost denominator reflect this combined intensity, and hovering over or annotating a bar displays the contributing flux source(s) alongside the Carbon stock vs. flux emission breakdown.

> **Note — Persistent emissions are not included on the curve:** The Abatement Cost Curve plots only **land-cover change transitions** (`i ≠ j`), because opportunity cost (`ΔNPV`) measures economic trade-offs from land conversion. **Persistent (unchanged) land covers** (`i = j`) undergo no conversion (`ΔNPV = 0`) and are excluded from the curve bars. Therefore, if recurring GHG fluxes occur on unchanged land (such as continuous peat oxidation on persistent drained peatland), **the cumulative emissions shown on the curve may be lower than total landscape emissions**. When persistent flux exists, the Abatement Cost Summary box reports **Persistent (unchanged)** and **Total &lt;flux&gt;** separately alongside the transition-based curve breakdown.

### Set conversion values and threshold

The conversion-cost matrix represents a one-time net revenue or cost per hectare for changing from one land use to another: positive values are revenues and negative values are costs. Enter values only when supported by the relevant analysis.

The **Initial Threshold ($/tCO2)** in the curve configuration defaults to **5**. It is a curve display/configuration setting; it does not validate the underlying NPV or emissions assumptions.

### Calculate abatement cost

For a transition from *i* to *j* (`i ≠ j`), the documented per-tonne abatement cost is:

```text
emission intensity(i,j) = (C_i - C_j) × 44/12 + ((F_i + F_j) / 2) × T
abatement cost ($/t CO2e) =
  (NPV_j - NPV_i + conversion value) / emission intensity(i,j)
```

The emission intensity combines biomass stock change and selected recurring non-biomass GHG fluxes (`F_i`, `F_j` averaged over interval duration `T`, matched by zone where zonation applies and summed across active flux sources). Conversion values are one-time per-hectare amounts: positive values are net revenues and negative values are costs. Interpret the sign and direction in the context of the selected transition and accounting perspective.

For a detailed explanation of opportunity cost concepts, four-step matrix construction, worked examples, REDD+ rents vs. costs, accounting stances, and methodological caveats, see [The Basic Methods for Estimating Opportunity Cost]({{ '/ref/opportunity-cost-basic-methods/' | relative_url }}), also available under **Economic Trade-Off → Documentation** in the app.

![Abatement cost curve with emission and cost threshold summaries](./images/abatement-cost-curve.png)
{: width="900" }

*Review the ranked transitions, selected period, zone, flux sources, and threshold.*

## Related pages

- [User Manual](/manual)
- [Emission guide](/manual-emission)
- [Projection guide](/manual-projection)
- [Opportunity Cost Reference]({{ '/ref/opportunity-cost-basic-methods/' | relative_url }})
- [Land Use NPV References]({{ '/ref/land-use-npv-references/' | relative_url }})
