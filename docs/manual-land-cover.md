---
title: Land Cover Guide
---

# Land Cover

This guide follows the **Land Cover** tab in the app: load land-cover maps and a legend, inspect land-cover changes, and use optional zonation layers.

**On this page**

- [Land Cover Maps](#land-cover-maps)
  - [Upload maps](#upload-maps)
  - [Check map and legend data](#check-map-and-legend-data)
  - [Inspect mapped years](#inspect-mapped-years)
- [Land Cover Changes](#land-cover-changes)
  - [Review observed changes](#review-observed-changes)
  - [Calculate transition probabilities](#calculate-transition-probabilities)
- [Zonation layers](#zonation-layers)
  - [Use zonation layers](#use-zonation-layers)
- [Related pages](#related-pages)
  - [User Manual](/manual)
  - [Emission guide](/manual-emission)
  - [Projection guide](/manual-projection)
  - [Data formats and glossary](/appendix)

## Land Cover Maps

### Upload maps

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

### Check map and legend data

Land-cover rasters should be categorical: their cell values identify classes, not continuous measurements. The raster cell values must correspond to the IDs in your land-cover legend. Keep the same class IDs and meanings across years; otherwise apparent transitions may reflect a changed coding scheme rather than land-cover change.

The legend associates each class ID with its display color, label, and optional description. If preparing a legend CSV, use these column names:

| Column | Meaning |
| --- | --- |
| `lc_id` | Integer class ID used in the categorical map |
| `color` | Display color for the class |
| `label` | Short land-cover name |
| `description` | Optional explanatory text |

### Inspect mapped years

Use the map controls to select or compare available years. Check that the mapped extent, class colors, and labels make sense before continuing. Different map sources may have different resolutions or coordinate reference systems; check the resulting map and transition totals after loading.

![Two example land-cover maps for 1990 and 1994](./images/land-cover-maps-1990-1994.png)
{: width="900" }

*Example maps after upload. Import a legend to replace generic class labels with meaningful names.*

## Land Cover Changes

### Review observed changes

Choose the observation years and, where available, a zone to inspect the area assigned to each class and the transitions between classes. These summaries provide the historical land-cover-change basis used in later calculations.

Categorical land-cover maps provide class areas at each mapped date. The app compares selected maps to summarize class areas and transitions, optionally by zone. A transition table describes observed change; it does not establish its cause or guarantee that it will continue.

### Calculate transition probabilities

For a transition from class *i* to class *j*, the transition probability is the fraction of the area in class *i* at the first date that is class *j* at the second date:

```text
P(i,j) = area(i at t1 → j at t2) / area(i at t1)
```

Rows of `P` represent starting classes and columns represent destination classes. When a multi-year observed probability is expressed as an annualized rate over `T` years, the documented conversion is:

```text
annual rate = 1 - (1 - P(i,j))^(1/T)
```

Review the transitions for unexpected class IDs, missing areas, or implausible changes. An incorrect legend or inconsistent map coding will carry through to emissions and projections.

![Land-cover maps displayed with a peat zonation layer](./images/land-cover-maps-with-zonation.png)
{: width="900" }

*A zonation layer can be loaded alongside land-cover maps for zone-specific analysis.*

## Zonation layers

### Use zonation layers

Zonation layers divide the study area into reporting or analysis regions (for example, administrative zones or peat classes). Use the available zone selectors to compare results for a zone or for the whole study area. The **Options** dialog can import the supplied peat map as a zonation layer when land-cover maps are loaded. Zone definitions determine which transitions are grouped together and which zone-specific emission factors may apply downstream.

## Related pages

- [User Manual](/manual)
- [Emission guide](/manual-emission)
- [Projection guide](/manual-projection)
- [Data formats and glossary](/appendix)
