---
layout: page
title: Basic Methods for Estimating Opportunity Cost
permalink: /ref/opportunity-cost-basic-methods/
---

# The Basic Methods for Estimating Opportunity Cost

*Adopted from Section 3 of the REDD-Abacus SP User Manual (Harja et al., 2011) and elaborated with methodological foundations from "Estimating the Opportunity Costs of REDD+: A Training Manual" (White & Minang, 2011) and the REDD-ALERT synthesis (van Noordwijk et al., 2011).*

## Contents

- [1. Overview: What Are Opportunity Costs in REDD+?](#overview)
  - [Where Opportunity Costs Fit Within Total REDD+ Costs](#total-redd-costs)
- [2. Four Required Inputs and Harmonized Building Blocks](#four-inputs)
- [3. Core Equations and Sign Conventions](#core-equations)
  - [Emission Intensity per Hectare](#emission-intensity)
  - [Opportunity Cost per Tonne and per Hectare](#opportunity-cost-equations)
- [4. Four Analytical Steps to Derive an Opportunity Cost Curve](#four-analytical-steps)
  - [Post-Hoc UNFCCC Policy Eligibility Filtering](#unfccc-eligibility-filtering)
- [5. Worked Numerical Examples: Tradeoffs, Negative Costs & Sensitivity](#worked-examples)
  - [A. Four-Land-Use Conversion Comparison (Unit-Area Tradeoff Space)](#example-four-land-use)
  - [B. Step-Function Curve & Sensitivity to Economics vs. Carbon (Ch. 7)](#example-step-function)
- [6. Carbon Price Thresholds, Abatement Potential & REDD+ Rents](#thresholds-and-rents)
- [7. Accounting Stances, Analytical Levels & Methodological Safeguards](#stances-levels-safeguards)
  - [Accounting Stance: Who Bears Costs and Receives Benefits?](#accounting-stance)
  - [Empirical Scales & Stepwise Level Progression](#empirical-scales)
  - [Key Risks, Limitations, and Safeguards](#risks-and-safeguards)
- [References](#references)

---

<a id="overview"></a>

## 1. Overview: What Are Opportunity Costs in REDD+?

In land-use and climate mitigation analysis, **opportunity costs** represent the net economic gains that land users or a country forgo when a high-carbon land cover (such as natural or logged forest) is conserved or restored instead of converted to an alternative, more profitable land use (such as agriculture, pasture, or commercial tree plantations).

Because halting deforestation or forest degradation sacrifices land-based income while preventing greenhouse gas (GHG) releases, comparing the forgone profit per hectare against the avoided emissions per hectare produces an equivalent cost per tonne of carbon dioxide equivalent:

```text
Opportunity Cost ($ / t CO2e) = Net Forgone Profit ($ / ha) / Avoided Emissions (t CO2e / ha)
```

This metric links land-use economics directly to carbon pricing:

- If a carbon price or financial incentive exceeds the opportunity cost of avoiding a land-use transition (plus associated implementation and transaction costs), conserving carbon becomes financially attractive.
- Conversely, if opportunity costs exceed realistic carbon prices, financial carbon payments alone will not offset conversion pressure without complementary policies, co-benefits, or non-carbon livelihoods.

<a id="total-redd-costs"></a>

### Where Opportunity Costs Fit Within Total REDD+ Costs

As formalized in White & Minang (2011), opportunity costs are only one component—albeit typically the largest share (often **80–95%** in empirical reviews; Boucher, 2008)—of the full cost of an emission-reduction program:

| Cost Category | Definition & Analytical Scope | Typical Examples |
| :--- | :--- | :--- |
| **Opportunity Costs** | Forgone net economic benefits from choosing a higher-carbon land-use pathway over a lower-carbon alternative | • **Direct on-site:** Profit difference between conserved/restored forest and alternative agriculture, ranching, or logging (the core focus of REDD-Abacus)<br>• **Socio-cultural:** Non-monetary livelihood disruption, loss of traditional practices or social capital<br>• **Indirect off-site:** Downstream supply-chain effects, forgone tax revenues, and market-price feedbacks from restricted land supply |
| **Implementation Costs** | Direct up-front and recurring expenditures needed to execute emission-reduction actions on the ground | Forest guarding, reforestation/enrichment planting, agricultural intensification, tenure demarcation/titling, alternative livelihood programs, infrastructure rerouting |
| **Transaction Costs** | Administrative, procedural, and verification expenses required to establish credibility and manage agreements | Feasibility studies, baseline/REL setting, Free and Prior Informed Consent (FPIC) consultations, legal contracting, Measurement, Reporting & Verification (MRV), leakage stabilization |

Empirical bottom-up studies across tropical forest margins report a mean direct opportunity cost of about **US\$ 2.51 / t CO2e** (18 of 29 studies below US\$ 2 / t CO2e; Boucher, 2008), while combined project-level transaction, implementation, and administration costs often add roughly **US\$ 1 / t CO2e** or more depending on national governance and institutional scale.

---

<a id="four-inputs"></a>

## 2. Four Required Inputs and Harmonized Building Blocks

REDD-Abacus estimates the opportunity cost of land-use change across a landscape and analysis period from **four harmonized inputs** (Harja et al., 2011):

1. **A Harmonized Land-Use / Land-Cover Legend**
   Reconciles satellite-observable **land cover** classes (associated with carbon stock density) with socio-economic **land use systems** (associated with profits, labor, and management cycles). Consistent class boundaries are essential so biophysical and economic data map one-to-one without double counting or ambiguity. Dividing the study area into spatial **zones** (e.g., peatland vs. mineral soil, protected forest vs. concession zones, or high vs. low market access) further reduces aggregation error because both carbon stocks and profitability vary strongly with soils, topography, and transport distance.

2. **Typical (Time-Averaged) Carbon Stocks per Class (`t C / ha`)**
   For rotational or perennial systems—such as timber plantations, agroforestry, oil palm, or swidden crop-fallow cycles—carbon stock fluctuates over the lifecycle of harvest and regrowth. Opportunity cost analysis therefore uses the **time-averaged carbon stock** stored across a full rotation cycle rather than the peak carbon at harvest maturity. For systems at landscape equilibrium, this time-averaged value equals the spatial average across all age cohorts in that land use. In addition, REDD-Abacus 2 accommodates recurring **annual non-biomass GHG fluxes** (such as peat oxidation or wetland/soil fluxes in `t CO2e / ha / yr`).

3. **Net Present Value (`NPV`) per Land-Use System (`$ / ha`)**
   Multi-year revenues minus input costs (including materials, hired labor, and imputed family labor—while excluding land purchase/rental cost when comparing competing uses on existing land) are discounted to a common base year over a uniform time horizon (commonly 20–30 years) using a real discount rate `r`:

   ```text
   NPV = sum_{t=1}^{T} (Revenue_t - Cost_t) / (1 + r)^t
   ```

   Comparing systems requires keeping the **currency, price year, discount rate, time horizon, and accounting stance** strictly consistent across every class.

4. **An Internally Consistent Land-Use Transition Matrix (`A_{ij}`)**
   Quantifies areas (in hectares) transitioning from initial class `i` at time `t1` to final class `j` at time `t2` within each zone. The matrix may represent **observed historical change** (for a retrospective abatement cost curve) or a **business-as-usual / policy scenario** (for forward-looking projection analysis).

---

<a id="core-equations"></a>

## 3. Core Equations and Sign Conventions

<a id="emission-intensity"></a>

### Emission Intensity per Hectare

For any transition from initial land cover `i` to final land cover `j`, REDD-Abacus computes emission intensity (`t CO2e / ha`) from biomass carbon-stock change converted by the CO2-to-C molecular weight ratio (`44 / 12 ≈ 3.6667`):

```text
I_biomass(i, j) = (C_i - C_j) × (44 / 12)
```

When annual non-biomass GHG fluxes `F_i` and `F_j` (`t CO2e / ha / yr`, summed across active flux sources such as peat oxidation) are included over a transition interval of `T` years, REDD-Abacus 2 adds the mean interval flux:

```text
I_flux(i, j)  = ((F_i + F_j) / 2) × T
I_total(i, j) = I_biomass(i, j) + I_flux(i, j)
```

- Positive `I_total(i, j)` indicates **net GHG emissions** (`C_i > C_j` and/or positive flux).
- Negative `I_total(i, j)` indicates **net carbon sequestration / removals** (`C_i < C_j`).

<a id="opportunity-cost-equations"></a>

### Opportunity Cost per Tonne and per Hectare

Two complementary forms are used depending on the audience:

- **Per-hectare opportunity cost** (`ΔNPV`, in `$/ha`), which directly reflects income forgone or gained by landholders:

  ```text
  Net Economic Gain(i → j) = NPV_j - NPV_i + Conversion_Value(i → j)
  ```

  where `Conversion_Value(i → j)` captures optional one-time clearing revenues (e.g., commercial timber or charcoal sales) or clearing costs during transition.

- **Per-tonne opportunity cost** (`$/t CO2e`), which enables direct comparison across transitions and against carbon market prices:

  ```text
  OpCost(i → j) = (NPV_j - NPV_i + Conversion_Value(i → j)) / I_total(i, j)
  ```

> **Important Scope Rule for the Curve:** Because the abatement cost curve evaluates economic trade-offs across *land-cover changes*, only off-diagonal transitions (`i ≠ j`) appear as bars. Persistent (unchanged) cells on the diagonal (`i = j`, where `ΔNPV = 0`) are excluded from the curve—meaning any ongoing recurring flux on unchanged land (e.g., continuous oxidation on persistent drained peatland) appears in landscape emission totals but not in the abatement curve bars.

---

<a id="four-analytical-steps"></a>

## 4. Four Analytical Steps to Derive an Opportunity Cost Curve

Given the four harmonized inputs above, REDD-Abacus generates an opportunity cost curve in **four systematic steps** (Figure 1):

![Steps in deriving an opportunity cost curve]({{ '/images/opcost-curve-derivation.png' | relative_url }})

*Figure 1. Conceptual workflow for deriving an opportunity cost (OpCost) curve from harmonized land-use/land-cover classes, typical carbon stocks, NPV estimates, and a land-use transition matrix, with post-hoc UNFCCC policy eligibility filtering (Harja et al., 2011; adapted from van Noordwijk et al., 2010).*

1. **Step 1 — Convert Carbon Stock Differences (and Optional Fluxes) into Emission Intensities**
   Compute the pairwise matrix `I_total(i, j)` (`t CO2e / ha`) for every possible `i → j` transition using typical carbon stocks (`C_i`, `C_j`) scaled by `44 / 12` (plus interval GHG fluxes where enabled).

2. **Step 2 — Construct the Opportunity Cost Matrix (`OpCost_{ij}`)**
   Divide the pairwise economic gain `(NPV_j - NPV_i + Conversion_Value)` by the emission intensity `I_total(i, j)` for each transition `i → j` (`i ≠ j`) to obtain an `N × N` matrix expressed in `$/t CO2e` (representing the vertical axis of the curve).

3. **Step 3 — Compute Actual Emission Quantities per Matrix Cell (`E_{ij}`)**
   Multiply each cell's transition area `A_{ij}` (in hectares, from the zone-specific historical or scenario transition matrix) by its per-hectare emission intensity `I_total(i, j)`:

   ```text
   E_{ij} = A_{ij} × I_total(i, j)   (t CO2e)
   ```

   Summing across cells yields gross emissions (`I_total > 0`), gross sequestrations (`I_total < 0`), and net landscape emissions. Dividing total emissions by total area and period duration `T` gives annualized landscape emission intensity (`t CO2e / ha / yr`).

4. **Step 4 — Sort by Opportunity Cost and Cumulate Emissions**
   Rank all emitting transitions (per zone and land-cover pair) from lowest (`$/t CO2e`, including negative values) to highest opportunity cost. Plotting each transition as a rectangular bar with:
   - **Height** = `OpCost(i → j)` in `$/t CO2e`
   - **Width** = transition emission volume `E_{ij}` in `t CO2e` (or annualized `t CO2e / yr` / `t CO2e / ha / yr`)

   yields the cumulative two-dimensional **Opportunity Cost (Abatement Cost) Curve**.

<a id="unfccc-eligibility-filtering"></a>

### Post-Hoc UNFCCC Policy Eligibility Filtering

Because national and international definitions of "forest" differ—and institutional designations of forestland often do not match woody cover thresholds on the ground—REDD-Abacus treats policy eligibility as a **post-hoc filter** over the full transition matrix rather than excluding classes prior to analysis:

- **RED** *(Gross Deforestation)*: Only forest → non-forest transitions above the diagonal.
- **REDD** *(Deforestation + Degradation)*: Adds intra-forest transitions to lower carbon stock densities (forest degradation).
- **REDD+** *(+ Forest Enhancement / Conservation)*: Adds restocking within forests and reforestation/afforestation (plus peatlands under broader national commitments).
- **REALU / REDD++ / AFOLU** *(All Land Uses)*: Covers all carbon-stock-changing transitions across forests, peatlands, agroforests, croplands, and grasslands without dependence on narrow forest definitions.

---

<a id="worked-examples"></a>

## 5. Worked Numerical Examples: Tradeoffs, Negative Costs & Sensitivity

<a id="example-four-land-use"></a>

### A. Four-Land-Use Conversion Comparison (Unit-Area Tradeoff Space)

Following Chapter 1 of White & Minang (2011), consider comparing one hectare of **Natural Forest** against three alternative land uses using a conversion factor of `44/12 ≈ 3.67 t CO2e / t C`:

| Land Use | Typical C Stock (`t C / ha`) | CO2e Equivalent (`t CO2e / ha`) | Profit (`NPV, $/ha`) | Transition from Forest: `ΔNPV` (`$/ha`) | Avoided Loss (`t CO2e / ha`) | Opportunity Cost (`$/t CO2e`) | Policy Interpretation |
| :--- | :---: | :---: | :---: | :---: | :---: | :---: | :--- |
| **Natural Forest** *(baseline)* | 250 | 917.5 | $50 | — | — | — | High carbon, low private cash return |
| **Low-Prod. Pasture** | 5 | 18.4 | $40 | **-$10** | 899.1 | **-$0.01** | **Win-win ("low-hanging fruit"):** conserving forest leaves both C stock and NPV higher |
| **Intensive Agriculture** | 5 | 18.4 | $400 | **+$350** | 899.1 | **+$0.39** | Moderate tradeoff (`$350 / 899 = $0.39/t CO2e`, or `$1.43/t C`) |
| **Agroforest** | 80 | 293.6 | $800 | **+$750** | 623.9 | **+$1.20** | Steepest carbon-profit tradeoff among alternatives |

Notice the key asymmetry across indicators: **Agriculture** generates half the profit (`$400/ha`) of **Agroforestry** (`$800/ha`) yet releases far more carbon (`245 t C/ha` lost vs. `170 t C/ha`). Therefore, avoiding conversion from forest to agriculture costs only **\$0.39 / t CO2e**, whereas avoiding conversion to high-value agroforestry requires **\$1.20 / t CO2e**. Meanwhile, **Forest → Pasture** yields a negative opportunity cost (`-$0.01 / t CO2e`) because it loses both carbon and profit—a prime target for low-cost emission prevention or restoration if tenure, credit, or non-monetary barriers are addressed.

![Carbon-profit tradeoff space and step-function opportunity cost curve]({{ '/images/opcost-tradeoff-and-curve.png' | relative_url }})

*Figure 2. (A) Two-dimensional carbon–profitability tradeoff space from Chapter 1 of White & Minang (2011), showing conversion vectors from Natural Forest (`-$0.01`, `+$0.39`, and `+$1.20 / t CO2e`) and the characteristically empty high-C / high-NPV corner. (B) Step-function opportunity cost curve from Chapter 7 (`OppCost` spreadsheet exercise), contrasting baseline bars with Sensitivity A (raising Logged Forest NPV from `$300` to `$400/ha`), which shifts vertical bar heights while keeping horizontal emission widths fixed.*

<a id="example-step-function"></a>

### B. Step-Function Curve & Sensitivity to Economics vs. Carbon (Ch. 7)

In a landscape-scale `OppCost` curve (Figure 2B), transitions with higher economic return per tonne sit further right:

- **Negative costs on the far left** (`Agriculture → Agroforestry`, `-$0.78 / t CO2e`, `-171 Tg CO2e/yr` net sequestration/benefit): both carbon stock and NPV increase together.
- **Low-cost emissions** (`Logged forest → Agriculture`, `$0.43 / t CO2e`, `928.9 Tg CO2e/yr`): wide horizontal bar representing the largest low-cost abatement pool.
- **Higher-cost emissions** (`Logged forest → Agroforestry` at `$1.14 / t CO2e`, `293.3 Tg CO2e/yr`; `Natural forest → Logged forest` at `$1.47 / t CO2e`, `305.6 Tg CO2e/yr`): steeper marginal cost per avoided tonne.

Understanding how parameter uncertainty affects the curve is essential:

1. **Profitability Sensitivity (Sensitivity A — Economic Change Only):** Changing an NPV value (e.g., increasing Logged Forest NPV from `$300` to `$400/ha`) changes **only vertical bar heights** (`Logged → Agriculture` falls `$0.43 → $0.29`, `Logged → Agroforestry` falls `$1.14 → $0.91`, while `Natural → Logged` rises `$1.47 → $2.02`). Horizontal emission widths remain identical.
2. **Carbon Stock Sensitivity (Sensitivity B — Dual Impact):** Changing a class's carbon stock (e.g., revising Logged Forest from `200` to `150 t C/ha`) alters **both bar heights and emission widths simultaneously** (`Logged → Agriculture` shifts from `$0.44 → $0.58` and `928 → 855 Tg CO2e`; `Natural → Logged` shifts from `$1.47 → $1.95` and `305 → 611 Tg CO2e`).

---

<a id="thresholds-and-rents"></a>

## 6. Carbon Price Thresholds, Abatement Potential & REDD+ Rents

A central policy question answered by an opportunity cost curve is: **how much emission reduction is economically viable at a given carbon price `P*`?**

- **Default Feasibility Threshold:** In REDD-Abacus, **US\$ 5 / t CO2e** is commonly highlighted as a default policy benchmark leaving headroom for implementation, MRV, and transaction costs (Stern, 2007; Swallow et al., 2007; Harja et al., 2011). Users can interactively vary this threshold to inspect **Net Emission by Threshold**—the cumulative volume of transitions whose opportunity cost is at or below the threshold.
- **Economic Equilibrium and REDD+ Rents:** On a smooth marginal cost curve (Figure 3), comparing a carbon price `P*` against total REDD+ costs clarifies optimal abatement targets and Reference Emission Levels (RELs):

![REDD+ rents and costs across abatement levels]({{ '/images/redd-rents-and-costs.png' | relative_url }})

*Figure 3. Relationship between carbon price (`P*`), marginal REDD+ abatement costs, and economic rent (producer surplus) across abatement levels `A1`, `A*`, and `A2` (Harja et al., 2011; White & Minang, 2011, Figure 3.1).*

- **Optimal Abatement (`A*`):** Marginal cost equals carbon price (`P*`). Total payment is the rectangle `0P*mn`, total abatement cost is the area below the curve up to `A*`, and the difference is **REDD+ rent (producer surplus)**—net benefit earned by the host country or participating stakeholders.
- **Under-Abatement (`A1 < A*`):** Stopping short leaves potential emission reductions uncaptured and forfeits net REDD+ rent represented by triangle `tsm`.
- **Over-Abatement (`A2 > A*`):** Reducing emissions beyond `A*` incurs excess abatement costs (`nmwv`) exceeding the carbon payment `P*`.
- **Negative-Cost Transitions (Left Tail Below Axis):** Represent "no-regret" or "low-hanging fruit" where preventing degradation or restoring low-profit land yields positive private or social returns even before carbon payments—though overcoming non-financial barriers (capital access, tenure risk, labor constraints) often still requires targeted implementation support.

---

<a id="stances-levels-safeguards"></a>

## 7. Accounting Stances, Analytical Levels & Methodological Safeguards

<a id="accounting-stance"></a>

### Accounting Stance: Who Bears Costs and Receives Benefits?

Mixing economic perspectives introduces severe bias. White & Minang (2011) distinguish three accounting stances across **cost boundaries**, **valuation prices**, and **discount rates**:

| Dimension | Individual / Private (Financial) | Country / Social (Economic) | Government Agency (Budgetary) |
| :--- | :--- | :--- | :--- |
| **Included Items** | On-site private revenues & costs (plus any direct program compliance costs) | All domestic net costs & benefits across society (domestic transfers cancel out) | Fiscal revenues, program administration, enforcement, & transfer outlays |
| **Prices Used** | Observed **market/farmgate prices** including taxes & subsidies | **Shadow prices** correcting for taxes, subsidies, trade tariffs & externalities | Market/contract prices & statutory tax/subsidy rates |
| **Discount Rate** | Private cost of capital / loan rate (often 10–30% yr⁻¹) | Lower **social discount rate** (typically 5–10% yr⁻¹) | Public borrowing / treasury discount rate |

*Policy implication:* A commodity tariff (e.g., import tariffs inflating domestic rice prices) raises private NPV relative to social NPV, whereas an export tax (e.g., on oil palm or rubber) depresses private farmgate NPV below its true social value to the country. High private discount rates also penalize long-rotation agroforestry and forestry relative to quick-payback annual crops.

<a id="empirical-scales"></a>

### Empirical Scales & Stepwise Level Progression

1. **Three Empirical Approaches Compared (White & Minang, 2011; Boucher, 2008):**
   - **Bottom-up (Regional-Empirical, e.g. REDD-Abacus):** Uses sub-national land-use maps, plot carbon data, and household/enterprise budgets (`mean US$ 2.51 / t CO2e`); integrates cleanly with IPCC LULUCF/AFOLU inventories and reveals local equity and spatial variation, though it omits global commodity-price feedback.
   - **Area-based Models (e.g. Stern Review / Grieg-Gran):** Applies regional per-hectare returns to deforestation areas (`US$ 2.76–8.28 / t CO2e`); useful where detailed carbon stratification is lacking, but misses sub-national variation.
   - **Top-down Global Equilibrium Models (`GTM`, `DIMA`, `GCOMAP`):** Capture global timber/food price feedbacks under large REDD+ supply restrictions (often yielding higher cost estimates), at the expense of coarse spatial resolution and simplified local land-use representations.

2. **Stepwise Precision Matching Decision Needs:**
   Following both IPCC Tiers (1 → 2 → 3) and the REDD-ALERT four-level framework (van Noordwijk et al., 2011), analysts should match complexity to the stage of REDD+ planning:
   - *Initial Scoping (Level I / Tier 1):* Unit-area C-stock vs. NPV tradeoff plots using default or regional proxy data to screen whether carbon-profit tradeoffs exist.
   - *Project Idea Note / Sub-National Strategy (Level II / Tier 2 — REDD-Abacus):* Country/zone-specific historical transition matrices (`OpCost` curves) to identify major emission sources and feasible abatement thresholds.
   - *Project Design & Negotiations (Level III–IV / Tier 3):* Dynamic landscape simulation (e.g., `FALLOW`) or agent-based modeling incorporating household labor, capital constraints, alternative livelihoods, and scenario feedbacks.

<a id="risks-and-safeguards"></a>

### Key Risks, Limitations, and Safeguards

Opportunity cost estimates must be interpreted alongside five critical caveats:

- **Do not extrapolate blindly across heterogeneous landscapes:** Soil type (especially deep tropical peat), market distance, and agro-ecology alter both carbon density and NPV dramatically; stratify by zone wherever possible.
- **Opportunity cost ≠ total REDD+ cost:** Always account for implementation, MRV, and transaction costs before concluding that a carbon price makes conservation viable.
- **Forgone rural employment:** Land uses with lower carbon (e.g., intensive crops or plantations) often employ more rural workdays per hectare than intact forests (`workdays / ha / yr`), so conservation policies must address alternative job creation.
- **Unpriced externalities & co-benefits:** Standard on-site NPV omits watershed services (erosion control, water quality) and biodiversity conservation; accounting for co-benefits lowers net social opportunity cost and helps prioritize protection zones.
- **Tenure rights, legality, and safeguards:** Where statutory concessions overlap customary claims or informal forest uses, paying only formal titleholders or restricting access without equitable benefit sharing risks harming vulnerable communities ("do no harm" safeguards) and triggering displacement/leakage rather than durable emission reductions.

---

<a id="references"></a>

## References

- **Boucher, D.** (2008). *Out of the Woods: A realistic role for tropical forests in curbing global warming*. Union of Concerned Scientists, Washington, DC.
- **Harja, D., Dewi, S., van Noordwijk, M., Ekadinata, A., & Rahmanulloh, A.** (2011). *REDD Abacus SP: User Manual and Software*. World Agroforestry Centre (ICRAF), Southeast Asia Regional Office, Bogor, Indonesia.
- **Monke, E. A., & Pearson, S. R.** (1989 / 1995). *The Policy Analysis Matrix for Agricultural Development*. Cornell University Press, Ithaca, NY.
- **Pagiola, S., & Bosquet, B.** (2009). *Estimating the Costs of REDD+ at the Country Level* (Version 2.2). Forest Carbon Partnership Facility, World Bank, Washington, DC.
- **Stern, N.** (2007). *The Economics of Climate Change: The Stern Review*. Cambridge University Press, Cambridge, UK.
- **Swallow, B. M., van Noordwijk, M., Dewi, S., Murdiyarso, D., White, D., Gockowski, J., Hyman, G., et al.** (2007). *Opportunities for Avoided Deforestation with Sustainable Benefits: An Interim Report of the ASB Partnership for the Tropical Forest Margins*. ASB Working Paper 42, Nairobi, Kenya.
- **van Noordwijk, M., & Minang, P. A.** (2009). If we cannot define it, we cannot save it: fuzzy forest definition as a major bottleneck in reaching REDD+ agreements. *ETFRN News*, 50, 5–10.
- **van Noordwijk, M., Dewi, S., Suyanto, Minang, P., White, D., Robiglio, V., Hoang, M. H., Ekadinata, A., Mulia, R., & Harja, D.** (2011). *Abatement cost curves relating past greenhouse gas emissions to the economic gains they allowed*. REDD-ALERT Deliverable D2.2, World Agroforestry Centre (ICRAF), Bogor, Indonesia.
- **White, D., & Minang, P. (Eds.)** (2011). *Estimating the Opportunity Costs of REDD+: A Training Manual* (Version 1.3). World Bank Institute, Forest Carbon Partnership Facility, and ASB Partnership for the Tropical Forest Margins, Washington, DC.
