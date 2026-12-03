---
layout: page
title: Methods and Calculations
permalink: /background/
---

# Methods and Calculations

This page explains the main calculations documented in the REDD-Abacus 2 interface. Use the [user manual]({{ '/manual/' | relative_url }}) for current operating instructions and the [data appendix]({{ '/appendix/' | relative_url }}) for input formats and units.

## Analysis workflow and historical context

The application links four stages: land-cover change analysis, emissions accounting, scenario projection, and economic comparison. This carries forward useful Abacus SP concepts such as Analysis of Land Use and Cover Trajectory (ALUCT), spatial zonation, time-averaged carbon stocks, opportunity cost, and scenario simulation. The legacy manual is a methodological reference only; its installation steps, interface, and output procedures describe older software.

## Land-cover change and transition probabilities

Categorical land-cover maps provide class areas at each mapped date. The app compares selected maps to summarize class areas and transitions, optionally by zone. Consistent class IDs and legends are essential; verify map years, extent, resolution, and alignment before interpreting the comparisons. A transition table describes observed change, but does not establish its cause or guarantee that it will continue.

For a transition from class *i* to class *j*, the transition probability is the fraction of the area in class *i* at the first date that is class *j* at the second date:

```text
P(i,j) = area(i at t1 → j at t2) / area(i at t1)
```

Rows of `P` represent starting classes and columns represent destination classes. When a multi-year observed probability is expressed as an annualized rate over `T` years, the documented conversion is:

```text
annual rate = 1 - (1 - P(i,j))^(1/T)
```

Zonation lets the analysis distinguish spatial areas such as peat and mineral soils. Check the zone map and its class values against the study area; zone definitions affect which land-cover transitions and emission factors contribute to each result.

## Biomass carbon-stock change

For a transition from class *i* to class *j*, biomass carbon-stock change is converted to carbon dioxide equivalent:

```text
I_biomass(i,j) = (C_i - C_j) × 44/12
```

`C_i` and `C_j` are carbon stocks in t C/ha; `I_biomass` is emission intensity in t CO2e/ha. A positive value indicates a stock decrease and emissions; a negative value indicates a stock increase and removals. Total emissions or removals are calculated over the area of each transition.

The current module documents above-ground and below-ground biomass stocks, including time-averaged stock values where the source provides them. If a reference provides only above-ground biomass, the app's documented fallback estimates total biomass using a below-ground-to-above-ground ratio of 0.25. Treat that fallback as an assumption, not a local measurement. Keep pools, region, stand age or rotation basis, and measurement methods comparable; do not add pools already included in a total.

## Annual non-biomass GHG fluxes

Flux factors represent recurring emissions such as peat oxidation, fertilizer N2O, or wetland CH4. The factor must match the applicable land-cover class, zone, period, and source. In the documented calculation, overlapping applicable rows within one source are averaged for a pixel; factors from separate active sources are then summed.

For a transition period of `T` years, the flux intensity is calculated from the mean of the applicable annual factors at the initial and final land-cover classes:

```text
I_flux = ((EF_at_t1 + EF_at_t2) / 2) × T
```

Here, `EF` is in t CO2e/ha/year and `I_flux` is in t CO2e/ha over the transition period. Confirm that the factor's time basis and gases align with the analysis interval and accounting boundary.

The combined pixel-level intensity adds biomass change and flux emissions:

```text
I_total = I_biomass + I_flux
```

Landscape totals integrate the relevant pixel intensities over area. The result is not a complete GHG inventory unless all required gases, pools, and sources are represented.

## Reference and intervention projections

The projection module iterates land-cover areas with a transition-probability matrix:

```text
L(t + 1) = L(t) × P
```

`L(t)` is a row vector of areas by land-cover class, and `P` is the transition matrix. Reference or business-as-usual trajectories extend the transition assumptions used for the baseline. Intervention scenarios change transition probabilities and may apply zonation or carbon-stock settings; scenario rows are normalized where needed. See [Modifying Projection Items & Land-Cover Transitions]({{ '/ref/modifying-projection-items/' | relative_url }}) for step-by-step details and a worked matrix propagation example.

Projected cumulative emissions sum emissions over projection periods. The documented scenario comparison is:

```text
emission deviation = scenario cumulative emissions - baseline cumulative emissions
offset (%) = emission deviation / abs(baseline cumulative emissions) × 100
```

A negative deviation or offset indicates lower emissions or a larger sink than the baseline; a positive value indicates higher emissions or a smaller sink. These are conditional scenario comparisons, not predictions of future policy or land use.

## NPV and abatement-cost analysis

Net present value (NPV) is the discounted value of benefits minus costs over the analysis horizon:

```text
NPV = sum from t = 0 to n of (B_t - C_t) / (1 + r)^t
```

`B_t` and `C_t` are benefits and costs in year `t`; `r` is the real discount rate. The module reports land-use NPV per hectare. Record currency, price year, discount rate, time horizon, and accounting stance (for example, private or social) so that compared values use compatible assumptions.

For a transition from *i* to *j* (`i ≠ j`), the documented opportunity cost per tonne is:

```text
emission intensity(i,j) = (C_i - C_j) × 44/12 + ((F_i + F_j) / 2) × T
abatement cost ($/t CO2e) =
  (NPV_j - NPV_i + conversion value) / emission intensity(i,j)
```

The emission intensity used in this comparison combines biomass stock change and selected recurring non-biomass GHG fluxes (`F_i`, `F_j` averaged over the interval duration `T`, matched by zone where zonation applies and summed across active flux sources). Conversion values are one-time per-hectare amounts: positive values are net revenues and negative values are costs. The abatement-cost curve relates transition emission reductions to these per-tonne costs; interpret the sign and direction in the context of the selected transition and accounting perspective.

Because the curve evaluates only changing land-cover transitions (`i ≠ j`), **persistent (unchanged) areas (`i = j`, where `ΔNPV = 0`) are excluded from the curve bars**. If recurring fluxes occur on persistent land covers (for example, continuous oxidation on unchanged peatlands), cumulative emissions plotted on the abatement-cost curve will not include those persistent emissions and may be lower than total landscape emissions.

For the complete conceptual derivation, four-step matrix workflow, worked examples, REDD+ rents/costs interpretation, accounting stances, and methodological limitations, see [The Basic Methods for Estimating Opportunity Cost]({{ '/ref/opportunity-cost-basic-methods/' | relative_url }}).

Default NPV and carbon-stock lookups summarize published estimates as broad proxies. They do not harmonize currencies, price years, discount rates, time horizons, accounting bases, or local conditions. Review source notes and use locally appropriate data where available. See the [carbon-stock reference]({{ '/ref/carbon-stock-reference/' | relative_url }}), [land-use NPV references]({{ '/ref/land-use-npv-references/' | relative_url }}), [peat flux factors]({{ '/ref/peat-ghg-flux-factors/' | relative_url }}), and [mineral-soil flux factors]({{ '/ref/mineral-soil-ghg-flux-factors/' | relative_url }}).

## Methodological limits

- Results depend on input map quality, class crosswalks, spatial coverage, and the selected period.
- Transition rates and projection outcomes describe or extend assumptions; they do not prove causation or predict future outcomes.
- Carbon-stock and flux estimates may omit pools, gases, or processes. State those exclusions when reporting results.
- Scenario and abatement comparisons are only meaningful when their baselines, time horizons, units, and accounting assumptions are compatible.

For full citations and the historical Abacus SP source, see [References and Citation]({{ '/references/' | relative_url }}).
