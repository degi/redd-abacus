---
title: Projection Guide
---

# Projection

Projection scenarios use historical land-cover transitions to establish a reference trajectory and allow alternative transition assumptions to be compared. Review scenario settings and their zone/period selection before interpreting results.

**On this page**

- [Intervention scenarios](#intervention-scenarios)
  - [Create scenarios](#create-scenarios)
  - [Edit transition assumptions](#edit-transition-assumptions)
  - [Review matrix and changes](#review-matrix-and-changes)
- [Projection summary](#projection-summary)
  - [Compare scenario emissions](#compare-scenario-emissions)
  - [Interpret deviations and offsets](#interpret-deviations-and-offsets)
- [Related pages](#related-pages)
  - [Projection Scenario Modification]({{ '/ref/modifying-projection-items/' | relative_url }})
    - [From Historical Transitions to Projected Land-Cover Area]({{ '/ref/modifying-projection-items/#from-historical-transitions' | relative_url }})
    - [Step-by-Step: Modifying Projection Items]({{ '/ref/modifying-projection-items/#modifying-projection-items' | relative_url }})
    - [How Edits Affect the Land-Cover Matrix and Future Projected Areas]({{ '/ref/modifying-projection-items/#matrix-and-future-areas' | relative_url }})
    - [Worked Example]({{ '/ref/modifying-projection-items/#worked-example' | relative_url }})

## Intervention scenarios

The core land-cover projection is an iterative transition-matrix calculation:

```text
L(t + 1) = L(t) × P
```

Here, `L(t)` is a row vector of areas by land-cover class and `P` is the transition-probability matrix. Reference or business-as-usual trajectories extend the transition assumptions used for the baseline. Intervention scenarios change transition probabilities and may apply zonation or carbon-stock settings; scenario rows are normalized where needed. These are conditional scenarios, not predictions of future policy or land use.

### Create scenarios

To create a scenario, select **Add First Scenario** (or **Add** when scenarios already exist). Give it a name, optionally add a description, and choose the before/after land-cover maps that define its transition period. Set the number of iterations, then choose any zonation maps and flux sources to apply. Select **Add scenario** to create it.

![Add scenario form](./images/add-projection-scenario.png)
{: width="750" }

*Choose the historical transition period, projection length, zones, and flux sources for a scenario.*

### Edit transition assumptions

Select a scenario to view it. Use the **Scenario Editor** to review and modify transition assumptions by period and zone; use **Edit** to change the scenario details. The **Edited Items** tab lists changes and provides a reset control and CSV download. The application normalizes modified transition probabilities where required. Keep a record of the source and rationale for any manual adjustment; the software cannot determine whether a policy assumption is realistic.

For step-by-step instructions on locks, proportional redistribution, and a worked land-cover matrix example showing how ratio edits affect downstream matrices and projected class areas, see [Modifying Projection Items & Land-Cover Transitions]({{ '/ref/modifying-projection-items/' | relative_url }}). This is also available in the app under **Projection → Documentation → Modifying Scenarios Guide**.

### Review matrix and changes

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

## Projection summary

### Compare scenario emissions

Compare projected emissions across the baseline and intervention scenarios. Use the available filters to select a period, zone, scenario, and emission type. Net emissions combine positive emissions and removals; the positive and negative views help show those components separately.

### Interpret deviations and offsets

Projected cumulative emissions sum emissions over projection periods. The scenario comparison is:

```text
emission deviation = scenario cumulative emissions - baseline cumulative emissions
offset (%) = emission deviation / abs(baseline cumulative emissions) × 100
```

A negative deviation or offset indicates lower emissions or a larger sink than the baseline; a positive value indicates higher emissions or a smaller sink. Results depend on the historical transitions and assumptions supplied and should not be read as forecasts.

![Intervention scenario editor and projected emissions](./images/intervention-scenario-overview.png)
{: width="900" }

*Example intervention scenario with projected land-cover areas and emissions compared with its baseline.*

![Projection summary comparing multiple scenarios](./images/projection-summary-scenarios.png)
{: width="900" }

*Compare cumulative emission trajectories and summary metrics across scenarios.*

## Related pages

- [User Manual](/manual)
- [Land Cover guide](/manual-land-cover)
- [Emission guide](/manual-emission)
- [Projection Scenario Modification]({{ '/ref/modifying-projection-items/' | relative_url }})
  - [From Historical Transitions to Projected Land-Cover Area]({{ '/ref/modifying-projection-items/#from-historical-transitions' | relative_url }})
  - [Step-by-Step: Modifying Projection Items]({{ '/ref/modifying-projection-items/#modifying-projection-items' | relative_url }})
  - [How Edits Affect the Land-Cover Matrix and Future Projected Areas]({{ '/ref/modifying-projection-items/#matrix-and-future-areas' | relative_url }})
  - [Worked Example]({{ '/ref/modifying-projection-items/#worked-example' | relative_url }})
