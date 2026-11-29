---
layout: page
title: Methods and Assumptions
permalink: /background/
---

# Methods and Assumptions

This page summarizes the principal calculations described in the REDD-Abacus 2 interface and documentation. See the [user manual]({{ '/manual/' | relative_url }}) for step-by-step operation and the relevant in-app Documentation sub-tab for module-specific detail.

## Land-cover change

Categorical maps represent the land-cover class at each mapped time. The app compares selected maps to summarize class areas and transitions, optionally by zonation. The quality of later results depends on consistent class IDs, comparable spatial coverage, and suitable map alignment.

Transition areas are the spatial basis for historical emissions and economic comparisons. A transition table does not by itself explain why a transition occurred or whether it will continue.

## Biomass carbon-stock change

For transition from land-cover class *i* to *j*, the carbon-stock difference is converted to CO2 equivalent:

```text
Emission intensity (t CO2e/ha) = (C_i - C_j) × 44/12
```

Total emissions are the intensity multiplied by the area of that transition. `C_i` and `C_j` are carbon stocks in t C/ha. A positive result indicates a decrease in stock and emissions; a negative result indicates an increase in stock and removals.

This calculation is only as comparable as its stock inputs. Carbon pools, region, stand age/rotation basis, and measurement methods should be consistent between the before and after classes. Avoid adding soil, peat, deadwood, or litter values if they are already included in the stock estimates.

## Annual greenhouse-gas fluxes

Non-biomass fluxes use an annual factor for the applicable land-cover class and, if specified, zone. The app applies the factor over the selected interval and associates it with the relevant area. The factor and interval must use compatible units and accounting boundaries. Cite the source and confirm that it applies to the study location and conditions.

The combined-emissions result adds the included flux component(s) to biomass-change emissions. It should not be read as a complete GHG inventory unless all required gases, pools, and sources are represented.

## Land-cover projections

The core projection iterates the land-cover distribution using a transition-probability matrix:

```text
L(t + 1) = L(t) × P
```

`L(t)` is the class distribution at time step `t`, and `P` contains transition probabilities. Reference projections extend assumptions derived from observed transitions. Intervention scenarios modify transition assumptions, which are normalized where needed. Projected outcomes are conditional on those assumptions and are not predictions of future policy or land use.

## Opportunity and abatement costs

The abatement-cost curve combines transition areas and emission intensities with the difference in NPV between land uses and any supplied conversion value. A simplified transition cost per unit of avoided emissions is:

```text
Abatement cost ($/t CO2e) =
  (NPV_after - NPV_before + conversion value) / emission intensity
```

The exact interpretation depends on the application's selected mode and sign convention. NPV values must be per hectare and should have compatible currency, discounting, time horizon, and price-year assumptions. A positive conversion-matrix value is a net revenue; a negative value is a cost.

The default NPV lookup summarizes published values as broad proxies. It does not harmonize discount rates, time horizons, accounting bases, or inflation years. Use local estimates where available and review the cited source before reporting results.

## References for detailed methods

- [Carbon stock reference tables](https://github.com/degi/redd-abacus/blob/main/docs/files/Carbon_Stock_Reference.md)
- [Land-use NPV reference tables](https://github.com/degi/redd-abacus/blob/main/docs/files/Land_Use_NPV_References.md)
- [Peat GHG flux factors](https://github.com/degi/redd-abacus/blob/main/docs/files/Peat_GHG_Flux_Factors.md)
- [Mineral-soil GHG flux factors](https://github.com/degi/redd-abacus/blob/main/docs/files/Mineral_Soil_GHG_Flux_Factors.md)
