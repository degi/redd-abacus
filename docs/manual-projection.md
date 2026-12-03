---
title: Projection Guide
---

# Projection

Projection scenarios use historical land-cover transitions to establish a reference trajectory and allow alternative transition assumptions to be compared. Review scenario settings and their zone/period selection before interpreting results.

## Intervention scenarios

The core land-cover projection is an iterative transition-matrix calculation:

```text
L(t + 1) = L(t) × P
```

Here, `L(t)` is the land-cover distribution at a time step and `P` is the transition-probability matrix. Scenario settings modify transition probabilities or areas relative to the reference assumptions.

To create a scenario, select **Add First Scenario** (or **Add** when scenarios already exist). Give it a name, optionally add a description, and choose the before/after land-cover maps that define its transition period. Set the number of iterations, then choose any zonation maps and flux sources to apply. Select **Add scenario** to create it.

![Add scenario form](./images/add-projection-scenario.png)
{: width="750" }

*Choose the historical transition period, projection length, zones, and flux sources for a scenario.*

Select a scenario to view it. Use the **Scenario Editor** to review and modify transition assumptions by period and zone; use **Edit** to change the scenario details. The **Edited Items** tab lists changes and provides a reset control and CSV download. The application normalizes modified transition probabilities where required. Keep a record of the source and rationale for any manual adjustment; the software cannot determine whether a policy assumption is realistic.

For step-by-step instructions on locks, proportional redistribution, and a worked land-cover matrix example showing how ratio edits affect downstream matrices and projected class areas, see [Modifying Projection Items & Land-Cover Transitions]({{ '/ref/modifying-projection-items/' | relative_url }}). This is also available in the app under **Projection → Documentation → Modifying Scenarios Guide**.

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

Compare projected emissions across the baseline and intervention scenarios. Use the available filters to select a period, zone, scenario, and emission type. Net emissions combine positive emissions and removals; the positive and negative views help show those components separately.

![Intervention scenario editor and projected emissions](./images/intervention-scenario-overview.png)
{: width="900" }

*Example intervention scenario with projected land-cover areas and emissions compared with its baseline.*

![Projection summary comparing multiple scenarios](./images/projection-summary-scenarios.png)
{: width="900" }

*Compare cumulative emission trajectories and summary metrics across scenarios.*

[Back to the User Manual](/manual)
