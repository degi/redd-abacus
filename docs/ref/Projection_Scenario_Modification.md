---
layout: page
title: Modifying Projection Items & Land-Cover Transitions
permalink: /ref/modifying-projection-items/
---

# Modifying Projection Items & Land-Cover Transitions

This guide explains step by step how to edit transition items in the **Projection → Intervention scenarios** editor, how locking and proportional redistribution update the Transition Probability Matrix (TPM), and how those changes reshape the projected land-cover change matrix and future land-cover areas across iterations.

## Contents

- [1. From Historical Transitions to Projected Land-Cover Area](#from-historical-transitions)
- [2. Step-by-Step: Modifying Projection Items](#modifying-projection-items)
  - [Step 1: Select the Scenario, Zone, and Period](#step-1-select-scenario-zone-period)
  - [Step 2: Open the Popup Item Editor](#step-2-open-popup-editor)
  - [Step 3: Edit Area (ha) or Rate (%) Values](#step-3-edit-values)
  - [Step 4: Use Locks (`🔒` / `🔓`) and Understand Proportional Redistribution](#step-4-locks-redistribution)
  - [Step 5: Click Update and Propagate Changes](#step-5-update-propagate)
- [3. How Edits Affect the Land-Cover Matrix and Future Projected Areas](#matrix-and-future-areas)
- [4. Worked Example: How Changing a Ratio Updates the Current and Next Matrices](#worked-example)
  - [Baseline Trajectory (No Edits)](#baseline-trajectory)
  - [Scenario Edit in Iteration 1: Halt Forest → Oil Palm Conversion](#scenario-edit-iter1)
  - [How That Edit Changes the Next Matrix (Iteration 2)](#next-matrix-iter2)
- [References](#references)

---

<a id="from-historical-transitions"></a>

## 1. From Historical Transitions to Projected Land-Cover Area

REDD-Abacus 2 simulates future land cover as a **Markov chain** built from the historical land-cover transition matrix between the selected reference dates (Iteration 0):

1. **Historical Transition Matrix (`A_base(i → j)`)**: Cross-tabulates hectares moving from source class `i` at `t1` to destination class `j` at `t2` within each zone (or across the whole landscape if no zonation map is used).
2. **Baseline Transition Probability Matrix (`P`)**: Normalizes every source row `i` so its conversion rates sum to `1.0` (`100%`):

   ```text
   r_base(i, j) = area_base(i → j) / sum_k area_base(i → k)
   sum_j r_base(i, j) = 1.0
   ```

3. **Step-by-Step Area Projection (`L(t + 1) = L(t) × P(t)`)**: For each future iteration `t >= 1`:
   - Each cell in the projected **land-cover change matrix** for iteration `t` is computed by multiplying the source class area at the start of the period (`A_i(t)`) by the active transition rate `r_{i,j}(t)`:

     ```text
     area(i → j, t) = A_i(t) × r(i, j, t)
     ```

   - The total **projected area of class `j`** at the end of iteration `t` (which becomes `A_j(t + 1)` at the start of iteration `t + 1`) is the **column sum** across all incoming sources `i`:

     ```text
     A_j(t + 1) = sum_i area(i → j, t)
     ```

> **Note on Iteration 0 (Baseline Reference Period):** Iteration 0 represents the observed historical period between your reference maps. It is fixed (highlighted in yellow and read-only in the popup editor) because policy interventions cannot alter past transitions; scenario edits begin at **Iteration 1** and onward.

---

<a id="modifying-projection-items"></a>

## 2. Step-by-Step: Modifying Projection Items

<a id="step-1-select-scenario-zone-period"></a>

### Step 1: Select the Scenario, Zone, and Period

1. Open **Projection → Intervention scenarios** and select an existing scenario (or click **Add First Scenario** / **+** to create one).
2. If your scenario uses zonation, select the **Zone** from the **Zone** dropdown (use **Map** to inspect the zonation map). Policies often differ across zones—for example, zero deforestation in conservation or peatland zones vs. targeted restoration elsewhere.
3. Select the **Period** (iteration step) you want to edit from the **Period** selector.
   - **Edit chronologically (`Iteration 1 → Iteration 2 → ...`):** If you plan to modify multiple future periods, always start from the **earliest** iteration first. Changing an earlier period alters the incoming class areas `A_i(t)` entering later periods; editing later periods first can cause starting areas (`sum_area`) to change once an earlier period is modified.

![Selecting scenario, zone, and period in Projection Intervention scenarios]({{ '/images/proj-step1-select-scenario-zone-period.png' | relative_url }})

*Figure 1: Step 1 — Scenario selector (`Scenario_2`), metadata card (`Peat zonation`), and **Zone** (`Peat`, with **Map** preview) and **Period** (`2024-2029`) selectors in the Scenario Editor.*

<a id="step-2-open-popup-editor"></a>

### Step 2: Open the Popup Item Editor

In the **Scenario Editor** chart toolbar, toggle between:
- **▬ Bar**: Horizontal stacked bars showing each source class `i` divided into its destination classes `j`. Hover to inspect exact transitions, or click any source bar to edit transitions from that class.
- **⊞ Matrix**: Full origin (`lc1_id`) × destination (`lc2_id`) table displaying either transition **Area (ha)** or **Rate (%)**. Click any cell or row to open the popup editor for that source class `i` (with the clicked destination class focused).

You can also open an already-modified source class directly from the **Edited Items** sub-tab.

![Scenario Editor Matrix view and Bar/Matrix toggle for opening the popup item editor]({{ '/images/proj-step2-open-item-editor.png' | relative_url }})

*Figure 2: Step 2 — Switching between **Bar** and **Matrix** (`Area (ha)` or `Rate (%)`) views in the Scenario Editor; clicking any source bar or matrix cell opens the popup item editor.*

<a id="step-3-edit-values"></a>

### Step 3: Edit Area (ha) or Rate (%) Values

Inside the **Conversion of: `<Source Land Cover>`** dialog, each row corresponds to a destination land cover `j`:
- **Baseline / `%` columns (when editable)**: The default projected area and percentage before modifying this source class.
- **Area (ha) & `%` input fields**: Click an input box to edit either hectares or percentage directly:
  - **Absolute values**: Enter hectares (e.g. `5000`) or percentage (e.g. `25` or `25%` in Area, or `25` in the `%` column).
  - **Relative adjustments from Baseline**: Prefix with `+` or `-` (e.g. `+500`, `-1000`, `+10%`, `-5%`) to increase or decrease relative to the baseline value.
- **No-op focus behavior**: Focusing a cell (including the `%` cell) and clicking away or pressing `Enter` without changing its value keeps the row **unlocked** (`🔓`) and preserves the underlying exact area without rounding drift.
- **Adding a new destination class**: If a desired destination land cover has zero historical baseline transition from class `i`, choose it from **— select land cover to add —** at the bottom of the dialog and click **Add**. Its baseline rate defaults to `0`, and if that class does not yet exist as a source class in the zone, its persistence (`r = 1.0`) is initialized so added area persists unless converted in a later edit.

Quick row and toolbar actions:
- **→ (Copy baseline arrow)**: Resets a single row back to its baseline value.
- **Set to no conversion**: Assigns `100%` of the source area (`sum_area`) to self-persistence (`i → i`) and unlocks all other rows—the fastest way to model complete protection (zero conversion) of a forest or conservation class.
- **Reset all to baseline**: Restores every destination row in this source class back to its baseline area and rate **and opens (unlocks) all locks**.

<div class="scenario-guide-figure">
  <img src="{{ '/images/proj-step3-edit-values.png' | relative_url }}" alt="Popup Item Editor showing baseline and editable Area (ha) and % fields" style="display: block; width: 400px; max-width: 100%; height: auto; margin: 1rem auto;">
</div>

*Figure 3: Step 3 — **Conversion of: Natural Forest** dialog displaying Baseline values, **→** copy-baseline buttons, editable **AREA (HA)** and **%** inputs, quick action buttons (**Reset all to baseline**, **Set to no conversion**), and destination class addition (**+ Add**).*

<a id="step-4-locks-redistribution"></a>

### Step 4: Use Locks (`🔒` / `🔓`) and Understand Proportional Redistribution

Because every hectare of source class `i` (`sum_area = A_i(t)`) must go somewhere (`sum_j area(i → j) = sum_area`), the editor divides rows into **locked** (`🔒`, red background) and **unlocked** (`🔓`, blue-green background):

1. **Auto-locking on change**: Whenever you change a row's **Area (ha)** or **%**, that row is automatically **locked** (`🔒`) at your target value. At least one row must remain unlocked (`🔓`) so the row total can always balance to `sum_area`.
2. **Proportional redistribution to unlocked rows**: After subtracting all locked areas (`A_locked`) from the source total (`sum_area`), the remaining unallocated area:

   ```text
   A_remain = sum_area - A_locked
   ```

   is distributed **proportionally** across all **unlocked (`🔓`)** destination rows according to their default (baseline) transition shares:

   ```text
   area_j = A_remain × (default_j / sum_{k unlocked} default_k)
   r(i, j) = area_j / sum_area
   ```

3. **Controlling where avoided conversion goes (legacy Abacus SP example)**:
   Suppose `1,000 ha` of *Undisturbed forest* has a baseline transition of `700 ha` staying *Undisturbed forest* (`70%`), `200 ha` becoming *Shrub* (`20%`), and `100 ha` becoming *Oil palm* (`10%`):
   - **Lock only `Oil palm = 0` (`🔒`)**: The avoided `100 ha` (`A_remain = 1,000 ha`) redistributes proportionally between unlocked `Undisturbed forest` (`700/900 × 1,000 = 777.8 ha`, `77.8%`) and unlocked `Shrub` (`200/900 × 1,000 = 222.2 ha`, `22.2%`).
   - **Lock both `Oil palm = 0` (`🔒`) and `Undisturbed forest = 800` (`🔒`)**: As illustrated in Section 5.2 of the *REDD Abacus SP User Manual*, shifting all avoided plantation expansion into forest conservation requires adding that `100 ha` explicitly to the diagonal (`700 + 100 = 800 ha`) and locking it, leaving unlocked `Shrub` at `200 ha` (`20%`).
4. **Unlocking a row manually**: Click the lock icon (`🔒 → 🔓`) on any locked row to release it back into proportional redistribution (`Update` recalculates all unlocked rows immediately).

<div class="scenario-guide-figure">
  <img src="{{ '/images/proj-step4-locks-redistribution.png' | relative_url }}" alt="Locked Oil Palm row in red and unlocked rows redistributed proportionally" style="display: block; width: 400px; max-width: 100%; height: auto; margin: 1rem auto;">
</div>

*Figure 4: Step 4 — Setting **Oil Palm = 0** locks that row in red (`🔒`), while the freed `4,005 ha` automatically redistributes proportionally across all unlocked (`🔓`, blue-green) destination classes (`Natural Forest` rises from `13,922` to `16,076 ha`, `Agriculture` from `2,310` to `2,668 ha`, etc.).*

<a id="step-5-update-propagate"></a>

### Step 5: Click Update and Propagate Changes

Click **Update** (or **Cancel** to discard edits made inside the dialog).

![Updated Projection view after clicking Update]({{ '/images/proj-step5-update-and-propagate.png' | relative_url }})

*Figure 5: Step 5 — Clicking **Update** marks **Natural Forest** as edited (`•` indicator) and immediately updates **Projected Land Cover Area (ha)** and **Projected Emission Deviation** (dropping from `+204.6%` to `+182.7%` compared with baseline).*

---

<a id="matrix-and-future-areas"></a>

## 3. How Edits Affect the Land-Cover Matrix and Future Projected Areas

When you click **Update**, REDD-Abacus 2 updates the scenario's transition table (`scenario_tpm`) and immediately re-runs `iterate_projection()` across every iteration step:

1. **Row-level replacement in the TPM (`P(t)`)**:
   - The full destination distribution (`r(i, j)` for every destination `j`) of source class `i` in that `(zone_id, iteration)` is saved into the scenario TPM.
2. **Forward inheritance across later periods**:
   - If you edit source class `i` at Iteration `t` (for example Iteration `1`) and do not override it again later, **subsequent iterations (`t + 1, t + 2, ...`) inherit the latest modified rate** (`d.iteration <= iteration`).
   - If you want a policy to apply only temporarily in Iteration `1` and revert (or tighten further) in Iteration `2`, explicitly edit Iteration `2` after Iteration `1`.
3. **Matrix recalculation (`area(i → j, t)`)**:
   - At iteration `t`, every cell in row `i` of the land-cover change matrix becomes `A_i(t) × r_scenario(i, j, t)`.
4. **Cascading effect on downstream land-cover areas (`A_j(t + 1)`)**:
   - Because `A_j(t + 1) = sum_i area(i → j, t)`, retaining more forest or diverting conversion in Iteration `1` changes the total hectares of forest, shrub, and plantation available at the start of Iteration `2`.
   - Even if Iteration `2`'s *transition rates* remain unchanged, the larger surviving forest area (and smaller converted class area) changes every cell's **absolute hectares** in Iteration `2`, compounding over the rest of the projection horizon (`Iteration 2, 3, ...`) and driving the cumulative emission deviation in both **Projected Emission Deviation** and **Projection summary**.
5. **Tracking and resetting edits**:
   - Open the **Edited Items** tab to inspect every modified transition (`Baseline Rate`, `Scenario Rate`, `Baseline Area`, `Scenario Area`), enter **Notes / Rationale** for documentation, download a CSV log, or click **Reset all edits** to revert the scenario to baseline.

---

<a id="worked-example"></a>

## 4. Worked Example: How Changing a Ratio Updates the Current and Next Matrices

Consider a `1,500 ha` landscape with three land-cover classes at the start of **Iteration 1**:
- **Forest**: `1,000 ha`
- **Shrub**: `300 ha`
- **Oil palm**: `200 ha`

From the historical period (`Iteration 0`), the **Baseline Transition Probability Matrix (`P_base`)** has the following ratios:

| Source (`t`) | → Forest | → Shrub | → Oil palm | Row total |
| :--- | ---: | ---: | ---: | ---: |
| **Forest** | `70%` (`0.70`) | `20%` (`0.20`) | `10%` (`0.10`) | `100%` |
| **Shrub** | `0%` (`0.00`) | `80%` (`0.80`) | `20%` (`0.20`) | `100%` |
| **Oil palm** | `0%` (`0.00`) | `0%` (`0.00`) | `100%` (`1.00`) | `100%` |

<a id="baseline-trajectory"></a>

### Baseline Trajectory (No Edits)

Multiplying each starting class area by `P_base` produces the **Baseline Iteration 1 Land-Cover Change Matrix**:

| From \ To (`Iter 1`) | → Forest (ha) | → Shrub (ha) | → Oil palm (ha) | Start area `A_i(1)` |
| :--- | ---: | ---: | ---: | ---: |
| **Forest** | `700.0` | `200.0` | `100.0` | `1,000.0` |
| **Shrub** | `0.0` | `240.0` | `60.0` | `300.0` |
| **Oil palm** | `0.0` | `0.0` | `200.0` | `200.0` |
| **End area `L_base(1)` (column sum)** | **`700.0`** | **`440.0`** | **`360.0`** | **`1,500.0`** |

The column sums `[700.0, 440.0, 360.0]` become the **row totals (`sum_area`)** entering **Iteration 2**, producing the **Baseline Iteration 2 Land-Cover Change Matrix** (using `P_base`):

| From \ To (`Iter 2`) | → Forest (ha) | → Shrub (ha) | → Oil palm (ha) | Start area `A_i(2)` |
| :--- | ---: | ---: | ---: | ---: |
| **Forest** (`× 0.70 / 0.20 / 0.10`) | `490.0` | `140.0` | `70.0` | `700.0` |
| **Shrub** (`× 0.00 / 0.80 / 0.20`) | `0.0` | `352.0` | `88.0` | `440.0` |
| **Oil palm** (`× 0.00 / 0.00 / 1.00`) | `0.0` | `0.0` | `360.0` | `360.0` |
| **End area `L_base(2)` (column sum)** | **`490.0`** | **`492.0`** | **`518.0`** | **`1,500.0`** |

---

<a id="scenario-edit-iter1"></a>

### Scenario Edit in Iteration 1: Halt Forest → Oil Palm Conversion

Now suppose in **Iteration 1** you open the **Forest** popup item editor (`1,000 ha`) and set:
- **Oil palm** = `0%` (`0 ha`, **locked `🔒`**)
- **Forest** = `80%` (`800 ha`, **locked `🔒`**) so the avoided `100 ha` goes to forest protection
- **Shrub** remains **unlocked (`🔓`)**, automatically keeping the remaining `20%` (`200 ha`)

The **Scenario Iteration 1 Matrix** becomes:

| From \ To (`Iter 1`) | → Forest (ha) | → Shrub (ha) | → Oil palm (ha) | Start area `A_i(1)` |
| :--- | ---: | ---: | ---: | ---: |
| **Forest** *(edited `0.80 / 0.20 / 0.00`)* | **`800.0`** | `200.0` | **`0.0`** | `1,000.0` |
| **Shrub** | `0.0` | `240.0` | `60.0` | `300.0` |
| **Oil palm** | `0.0` | `0.0` | `200.0` | `200.0` |
| **End area `L_scen(1)` (column sum)** | **`800.0`** *(+100)* | **`440.0`** *(0)* | **`260.0`** *(−100)* | **`1,500.0`** |

---

<a id="next-matrix-iter2"></a>

### How That Edit Changes the Next Matrix (Iteration 2)

Because the column sums of Iteration 1 feed the starting rows of Iteration 2 (`[800.0, 440.0, 260.0]` instead of `[700.0, 440.0, 360.0]`), **every affected row in the Iteration 2 matrix changes**:

#### 1. Default behavior (Iteration 2 inherits the edited Forest ratios `0.80 / 0.20 / 0.00`)

| From \ To (`Iter 2`) | → Forest (ha) | → Shrub (ha) | → Oil palm (ha) | Start area `A_i(2)` |
| :--- | ---: | ---: | ---: | ---: |
| **Forest** (`× 0.80 / 0.20 / 0.00`) | **`640.0`** | **`160.0`** | **`0.0`** | **`800.0`** |
| **Shrub** (`× 0.00 / 0.80 / 0.20`) | `0.0` | `352.0` | `88.0` | `440.0` |
| **Oil palm** (`× 0.00 / 0.00 / 1.00`) | `0.0` | `0.0` | **`260.0`** | **`260.0`** |
| **End area `L_scen(2)` (column sum)** | **`640.0`** *(+150)* | **`512.0`** *(+20)* | **`348.0`** *(−170)* | **`1,500.0`** |

Notice two effects in the Iteration 2 matrix:
- **Forest** (`800 ha`) generates `640.0 ha` persisting forest and `160.0 ha` shifting to shrub (up from `140.0 ha` in baseline, because `20%` now multiplies `800 ha` instead of `700 ha`).
- **Oil palm** enters Iteration 2 at `260.0 ha` instead of `360.0 ha`, lowering end-of-Iteration-2 Oil palm area by **`170.0 ha`** (`348.0` vs. `518.0 ha`).

#### 2. What if Iteration 2 is reset back to baseline ratios `(0.70 / 0.20 / 0.10)`?

Even when Iteration 2 keeps baseline transition ratios, the **Iteration 2 matrix still changes** because its starting areas are `[800.0, 440.0, 260.0]`:
- **Forest** (`800 ha × 0.70 / 0.20 / 0.10`) = `560.0 ha` Forest, `160.0 ha` Shrub, `80.0 ha` Oil palm.
- **End area at Iteration 2**: **`560.0 ha`** Forest (`+70`), **`512.0 ha`** Shrub (`+20`), **`428.0 ha`** Oil palm (`−90`).

*(Note: If you had locked only `Oil palm = 0` in Iteration 1 and left both `Forest` and `Shrub` unlocked, proportional redistribution would split the `1,000 ha` Forest row according to the `700 : 200` baseline weights—giving `77.78%` Forest (`777.8 ha`) and `22.22%` Shrub (`222.2 ha`) instead of `80% / 20%`.)*

---

<a id="references"></a>

## References

- Harja D, Dewi S, van Noordwijk M, Ekadinata A, Rahmanulloh A. (2011). *REDD Abacus SP — User Manual and Software*, Section 5: Simulation Scenario with ABACUS (pp. 45–56). World Agroforestry Centre (ICRAF), Bogor, Indonesia.
