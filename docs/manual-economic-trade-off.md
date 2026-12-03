---
title: Economic Trade-Off Guide
---

# Economic Trade-Off

Use this tab to review per-hectare net present values and compare opportunity costs for land-cover transitions. Results depend on the land-cover transitions, carbon stocks, flux factors, NPV values, and any conversion values supplied.

## Net Present Value (NPV)

The NPV table supplies land-use values used in opportunity-cost calculations. Enter or import local, per-hectare NPV values when available. To apply the lookup, open **Net Present Value → Options** and choose **Apply general reference defaults**. Check the accounting basis, discount rate, time horizon, and price year for every value; values from different studies may not be directly comparable.

The general default lookup uses medians of documented observations grouped by land-use class. It is a broad global proxy, not a local estimate. Applying defaults fills only zero or unset values; it does not replace existing non-zero entries. Prioritize local evidence and review the original publications in the [Land Use NPV References]({{ '/ref/land-use-npv-references/' | relative_url }}) guide, also available under **Economic Trade-Off → Documentation** in the app.

![Net Present Value table and land-conversion cost matrix](./images/net-present-value-table.png)
{: width="900" }

*Review per-hectare land-use values and any one-time conversion cost or revenue assumptions.*

## Abatement Cost Curve

The curve ranks land-use transitions by estimated opportunity/abatement cost and summarizes the associated emissions reduction. Use the controls to select historical or projected results, period, zone, scenario, and applicable flux sources.

When one or more GHG flux sources are enabled (in either **Historical** or **Projected** mode), each transition bar incorporates both the biomass carbon-stock change and the time-averaged recurring flux over the interval duration `T` (`((F_i + F_j) / 2) × T`, matched by zone when zonation is active and summed across active sources). Both the bar width (total transition emission) and the abatement cost denominator reflect this combined intensity, and hovering over or annotating a bar displays the contributing flux source(s) alongside the Carbon stock vs. flux emission breakdown.

> **Note — Persistent emissions are not included on the curve:** The Abatement Cost Curve plots only **land-cover change transitions** (`i ≠ j`), because opportunity cost (`ΔNPV`) measures economic trade-offs from land conversion. **Persistent (unchanged) land covers** (`i = j`) undergo no conversion (`ΔNPV = 0`) and are excluded from the curve bars. Therefore, if recurring GHG fluxes occur on unchanged land (such as continuous peat oxidation on persistent drained peatland), **the cumulative emissions shown on the curve may be lower than total landscape emissions**. When persistent flux exists, the Abatement Cost Summary box reports **Persistent (unchanged)** and **Total &lt;flux&gt;** separately alongside the transition-based curve breakdown.

The conversion-cost matrix represents a one-time net revenue or cost per hectare for changing from one land use to another: positive values are revenues and negative values are costs. Enter values only when supported by the relevant analysis.

The **Initial Threshold ($/tCO2)** in the curve configuration defaults to **5**. It is a curve display/configuration setting; it does not validate the underlying NPV or emissions assumptions.

For a detailed explanation of opportunity cost concepts, four-step matrix construction, worked examples, REDD+ rents vs. costs, accounting stances, and methodological caveats, see [The Basic Methods for Estimating Opportunity Cost]({{ '/ref/opportunity-cost-basic-methods/' | relative_url }}), also available under **Economic Trade-Off → Documentation** in the app.

![Abatement cost curve with emission and cost threshold summaries](./images/abatement-cost-curve.png)
{: width="900" }

*Review the ranked transitions, selected period, zone, flux sources, and threshold.*

[Back to the User Manual](/manual)
