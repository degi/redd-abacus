---
layout: page
title: Carbon Stock Reference
permalink: /ref/carbon-stock-reference/
---

# Carbon Stock Reference for REDD Abacus

This document lists reference carbon stock values (Mg C ha⁻¹) for land use and land cover (LULC) classes in several regions. It is a supplement to REDD Abacus, an application for calculating emissions from land-cover change.

Every recommended value is living biomass carbon, above-ground plus below-ground (AGB+BGB), so any two classes can be subtracted. Rotational land uses use the time-averaged stock over the cycle. Soil, peat, deadwood and litter are given separately as optional modules.

**Coverage:** Indonesia (full set); Thailand, Vietnam and the Philippines (forest sets); Tanzania, Cameroon and Kenya (national reference values); Brazil, Peru and the Democratic Republic of the Congo (partial sets); agroforestry cross-checks from Asia merged into Sections 2, 3.4, 5.3 and 6; global anchors and sources for other regions.

**Contents**

- [1. How to use these values](#carbon-how-to-use)
  - [1.1 Carbon pools in each source](#carbon-pools)
- [2. Tropical Southeast Asia](#carbon-se-asia)
  - [2.1 Indonesia (full set)](#carbon-indonesia)
  - [2.2 Thailand (forest set)](#carbon-thailand)
  - [2.3 Vietnam (forest set)](#carbon-vietnam)
  - [2.4 Philippines (forest set and non-forest parameters)](#carbon-philippines)
- [3. Latin America](#carbon-latin-america)
  - [3.1 Amazonia forest types](#carbon-amazonia)
  - [3.2 Cerrado forest and woodland types](#carbon-cerrado)
  - [3.3 Plantation, crop and pasture classes](#carbon-plantations-crops-pasture)
  - [3.4 Peru (Amazon biome, forest eco-zones)](#carbon-peru)
- [4. Tropical Africa](#carbon-africa)
  - [4.1 DRC forest and woodland types](#carbon-drc-forest)
  - [4.2 DRC and Congo Basin: plantation, crop and pasture classes](#carbon-drc-plantations)
  - [4.3 Tanzania (Mainland, all land-cover classes)](#carbon-tanzania)
  - [4.4 Cameroon (southern humid zone)](#carbon-cameroon)
  - [4.5 Kenya (forest strata)](#carbon-kenya)
- [5. Global anchors and other regions](#carbon-global-anchors)
  - [5.1 Forest carbon density by biome](#carbon-forest-biomes)
  - [5.2 Tropical regional split](#carbon-tropical-split)
  - [5.3 Regions without a coefficient set](#carbon-other-regions)
  - [5.4 Global datasets](#carbon-global-datasets)
  - [5.5 Global lookup aggregation](#carbon-global-lookup)
- [6. Soil, peat and add-on modules](#carbon-soil-peat)
  - [6.1 Peat, mangrove and agroforestry total ecosystem carbon](#carbon-peat-mangrove-agroforestry)
  - [6.2 Global soil organic carbon by land-cover class](#carbon-global-soil)
  - [6.3 Soil carbon change after conversion](#carbon-soil-change)
- [7. Notes and limitations](#carbon-notes)
- [8. References](#carbon-references)

<a id="carbon-how-to-use"></a>

## 1. How to use these values

1. **One pool basis.** Use AGB+BGB only. Add deadwood, litter, soil or peat only as separate modules, and only when both the before and after classes have that pool.
2. **Time-averaged for rotational land uses.** Plantations, oil palm, rubber, agroforestry, crops, paddy, pasture and fallow use the stock averaged over a full cycle, not the stock of one sampled age.
3. **Standing stock for mature natural classes.** Primary forest, mangrove, swamp forest, savanna and woodland use the stock of the existing stand.
4. **Same region and source** for the before and after class, so that pool boundaries and carbon fractions match.

**Emission formula.** `E_CO2 = Σ A_ij × (C_i − C_j) × 44/12`, where A\_ij is the area (ha) converted from class i to class j and C is the AGB+BGB value (Mg C ha⁻¹). A negative result is a removal.

- The after class that is a rotational use takes its time-averaged stock (an equilibrium, or committed, estimate). A year-by-year estimate needs a stock-by-age curve instead; state which one is used.
- Conversion from one rotational use to another is the difference of two time-averaged values, not a clearing event.
- A time-averaged stock is the mean of the stock-by-age curve over one cycle. For a near-linear build-up from almost zero it is roughly half the end-of-cycle stock (approximate).
- Drained peat is better handled with an annual emission factor (IPCC 2013 Wetlands Supplement) than with a stock difference.

**Example.** Cerrado forested savanna to pasture: (40.61 to 75.42) − 8.05 = 32.6 to 67.4 Mg C ha⁻¹, about 119 to 247 Mg CO₂ ha⁻¹ (Section 3).

**Conversions and notation.** Dry biomass to carbon uses the source's carbon fraction: 0.47 (Indonesia, Brazilian Cerrado), 0.463 and 0.4536 (Brazilian plantations), 0.49 (DRC) and 0.5 (IPCC 2003 defaults); values are shown as the source converted them. CO₂ equivalent = C × 44/12. NR = not reported. Derived = calculated here from published inputs. Standing = stock of an existing stand. Time-averaged = mean over a full rotation or cycle.

<a id="carbon-pools"></a>

### 1.1 Carbon pools in each source

Total ecosystem carbon is the sum of five pools: `C_total = AGB + BGB + deadwood + litter + SOC`. The recommended values in this document cover the first two. The table shows which pools each source includes, so values are not mixed across different boundaries.

| Source (region) | AGB | BGB | Deadwood | Litter | SOC | Used for the recommended value |
| --- | --- | --- | --- | --- | --- | --- |
| Indonesia FRL 2022, forest | Yes (trees, saplings, understory) | Yes | Separate add-on | Separate add-on | No | AGB+BGB |
| Indonesia FRL 2022, non-forest | Yes (lifetime average) | Yes | Not reported | Not reported | No | AGB+BGB |
| Indonesia national inventory (Harja et al.) | Trees only | No | No | No | No | Cross-check only |
| Thailand 2021 | Yes | Yes | No | No | No | AGB+BGB |
| Vietnam 2020 | Yes | Yes | No | No | No | AGB+BGB |
| Philippines 2022 | Yes | Yes | No (about 1% of stock) | No | No | AGB+BGB |
| Brazil, Amazonia 2018 | Yes (incl. palms, vines) | Yes | No (adds 7.1 to 8.6%) | Yes (small share) | No | AGB+BGB plus small litter share |
| Brazil, Cerrado 2017 | Reported | Reported | Reported (in published total) | Reported (in published total) | No | AGB+BGB columns |
| Brazil, plantations (Sanquetta et al.) | Yes | Yes | Separate add-on | Separate add-on | No | AGB+BGB |
| Crops and pasture (IPCC 2003 defaults) | Perennial: above-ground only; annual: total biomass; pasture: reported | Derived (perennials, pasture split) | No | No | No | AGB+BGB (derived) |
| Peru 2016 | Yes (trees, palms, vines) | Yes | No | No | No | AGB+BGB |
| Peru coffee agroforestry (2024) | Yes | Yes (roots estimated) | No | Yes | Yes | AGB+BGB cross-check only |
| DRC (Xu et al.) | Yes (live trees) | Yes | No | No | No | AGB+BGB; cover types derived |
| Congo plantations | Yes | Derived (ratio 0.23) | No | No | No | AGB+BGB (derived) |
| Tanzania (Mauya et al.) | Yes | Yes | Separate column | Not reported | No | AGB+BGB |
| Cameroon (Pirker et al.) | Yes (trees) | Yes | No | No | No | AGB+BGB |
| Kenya 2019 | Yes | Yes | No | No | No | AGB+BGB |
| Asian agroforestry literature (Sections 2.1 to 2.4, 5.3, 6.1, 6.3) | Yes; some studies AGB only | Some studies; otherwise derived | No | No | Some include soil (flagged per row) | AGB+BGB where reported; otherwise derived or cross-check only |
| Peat and mangrove totals (Section 6.1) | All pools, including soil and peat |  |  |  |  | Total ecosystem; not added to AGB+BGB |
| Global SOC (Section 6.2) | No | No | No | No | Yes (0 to 1 m) | Soil module |
| Global forest densities (Section 5.1) | Biomass, dead wood, litter and soil to 1 m |  |  |  |  | Context only |

**Estimating total carbon.** Add deadwood and litter where listed (Sections 2.1, 3.2, 3.3 and 4.3) and soil carbon from Section 6 or local data, using the same region and soil depth for the before and after class. Where a source gives a total that already includes litter and dead wood (the Cerrado), use the AGB+BGB columns. Never add a total ecosystem value (peat, mangrove) to an AGB+BGB value.

<a id="carbon-se-asia"></a>

## 2. Tropical Southeast Asia

<a id="carbon-indonesia"></a>

### 2.1 Indonesia (full set)

Source: Indonesia's Second Forest Reference Level ([FRL, 2022](https://redd.unfccc.int/media/2nd_frl_indonesia_final_submit.pdf)). Forest values are sums of the published AGB and BGB components. Non-forest values are the published lifetime-average subtotals.

| LULC class | AGB C | BGB C | **AGB+BGB** | Stock type | Optional deadwood + litter |
| --- | --- | --- | --- | --- | --- |
| Primary dryland forest | 136.88 | 39.70 | **176.58** | Standing | 28.73 |
| Secondary dryland forest | 95.93 | 27.82 | **123.75** | Standing | 33.34 |
| Primary swamp forest | 116.93 | 25.73 | **142.66** | Standing | 22.96 |
| Secondary swamp forest | 96.17 | 21.15 | **117.32** | Standing | 24.27 |
| Primary mangrove | 111.00 | 34.52 | **145.52** | Standing | 6.44 |
| Secondary mangrove | 55.47 | 6.38 | **61.85** | Standing | 6.77 |
| Plantation forest | 75.78 | 24.63 | **100.40** | Time-averaged | NR |
| Estate-crop plantation (oil palm, rubber and others) | 48.10 | 15.63 | **63.74** | Time-averaged | NR |
| Mixed dryland agriculture / agroforestry | 64.64 | 12.93 | **77.56** | Time-averaged | NR |
| Pure dryland agriculture | 14.08 | 2.82 | **16.89** | Time-averaged | NR |
| Paddy field | 10.00 | 2.36 | **12.36** | Time-averaged | NR |
| Dry shrubland | 60.39 | 14.25 | **74.64** | Time-averaged | NR |
| Wet shrubland | 19.34 | 4.56 | **23.91** | Time-averaged | NR |
| Savanna / grassland | 4.06 | 0.96 | **5.02** | Time-averaged | NR |
| Settlement / built-up | 2.17 | 0.63 | **2.80** | Time-averaged | NR |
| Bare ground | 2.40 | 0.57 | **2.97** | Time-averaged | NR |
| Open water, open swamp, fishpond, mining | 0 | 0 | **0** | Not applicable | NR |

- Components may differ from published subtotals by 0.01 through rounding.
- The estate-crop value is an aggregate of commodities, not an oil palm or rubber coefficient.
- Zero values are terrestrial biomass only. Open swamp and pond sediments can hold carbon.
- Peat swamp and mangrove carry only their biomass here. Their soil and peat carbon is in Section 6.
- Secondary forest is a standing stock; if it is managed on a logging cycle, use a time-averaged value from local data.

### Other published values for cross-checking (Indonesia)

These are not recommended coefficients: their pool boundaries differ or they come from single-age sites.

| Class | Value (Mg C ha⁻¹) | Boundary | Source |
| --- | --- | --- | --- |
| Oil palm, company-managed, mineral soil | 42.07 | Time-averaged AGB | Khasanah et al. (2015) |
| Oil palm, smallholder, mineral soil | 37.76 | Time-averaged AGB | Khasanah et al. (2015) |
| Oil palm, company-managed, peat soil | 40.03 | Time-averaged AGB | Khasanah et al. (2015) |
| Oil palm, Indonesian review | 34 to 41 | Time-averaged biomass | Indonesian review |
| Rubber plantation, Indonesian review | 47 to 62 | Time-averaged biomass | Indonesian review |
| Rubber agroforest | 68 to 100 | Time-averaged total carbon | Indonesian review; van Noordwijk et al. (2012) |
| Coconut / tea / jatropha / Imperata grassland | 60 / 28 / 10 / 2 | Time-averaged carbon | Indonesian review |
| Secondary forest, East Luwu | 265.86 | Carbon stock, boundary unclear; single-age | Karuru et al. (2021) |
| Agroforestry / oil palm / paddy, East Luwu | 131.31 / 100.89 / 70.50 | Carbon stock, boundary unclear; single-age | Karuru et al. (2021) |
| Secondary forest / secondary peat forest, Katingan Hulu | 212.19 / 135.30 | Above-ground; single-age | Central Kalimantan REDD study |
| Forest with rattan / oil palm / rubber / shrubland, Katingan Hulu | 75.98 / 73.76 / 65.56 / 47.41 | Above-ground; single-age | Central Kalimantan REDD study |
| Forest, mean of national inventory plots (1,322 forest plots) | 80 to 100 | Above-ground only (Chave allometry, carbon factor 0.46); excludes monoculture plantations | Harja et al. (2011) |
| Forest by eco-region and category (typical values) | 16.92 to 92.73 | Above-ground only; highest in Sumatran peat-swamp forest, lowest in Lesser Sunda deciduous forest | Harja et al. (2011) |
| Non-forest inventory plots (245 plots) | 3.5 to 99.4 | Above-ground only; includes part of the agroforests | Harja et al. (2011) |
| Cacao without shade / cacao with several shade-tree species, Kulawi (Central Sulawesi) | 11 / 57 | AGB+BGB (roots included); 3 stands per system; single age | Abou Rajab et al. (2016) |
| Shaded cacao agroforest / natural forest, Sulawesi (6 plots) | 19 / about 150 | AGB+BGB including roots; single case study | Sulawesi cacao case study (Auckland repository) |
| Agroforestry, rustic / polyculture / primary forest, Bali | 144.72 ± 188.14 / 105.12 ± 48.65 / 277.96 ± 149.05 | Biomass from allometric equations; exact pools to be confirmed; large spread | Land 2025 (Bali) |
| Agroforestry / rubber forest / pine forest, Ngargoyoso, Karanganyar (Central Java) | 82.46 / 81.41 / 66.29 | Above-ground, trees and poles; carbon fraction 0.47; standing | Biodiversitas (Karanganyar study) |
| Homegarden, Lampung, mean age 13 years | 35.3 | Above-ground; standing, single age | Roshetko et al. (2002) |
| Homegarden, Lampung, projected | 30 to 123 | Above-ground; time-averaged (half the stock at maximum rotation); depends on management | Roshetko et al. (2002) |
| Imperata-cassava, Lampung | 2.2 | Above-ground; time-averaged | Roshetko et al. (2002) |
| Simple / complex agroforestry, Lore Lindu buffer zone (Central Sulawesi) | 37.30 (30.32 to 45.05) / 80.05 (71.99 to 85.45) | Pool boundary to be confirmed; cited in the West Java paper | Forests 2021, 12, 714 (literature summary) |
| Agroforestry on degraded land, West Java (5 districts), highest plot | 108.9 | Pool boundary to be confirmed | Forests 2021, 12, 714 |
| Agroforestry, 1 to 10 years / 11 to 30 years; mixed-tree agroforestry, Bengkulu | 37.7 / 72.6; about 95.2 (regardless of age) | Pool boundary to be confirmed; cited in the West Java paper | Forests 2021, 12, 714 (literature summary) |
| Cacao agroforest / cacao monoculture, Polewali Mandar (West Sulawesi) | 134.4 / 104.7 | Probably includes soil organic carbon (stock correlated with it); not AGB+BGB | Miharza et al. (2023) |
| Mixed garden, Rancakalong (Sumedang, West Java), 31 plots of 30 × 30 m | 104.95 (16,150.40 t in the mapped garden area) | Above-ground carbon; allometric biomass extrapolated with an NDVI regression; single time | Malik et al. (2023) |
| Primary highland forest, Indonesia (cited) | 103.16 | Boundary not stated; cited without source detail in the introduction | Malik et al. (2020) |
| Dryland forest, Kalimantan, intact to severely degraded | 357.2 ± 12.3 to 134.2 ± 6.1 Mg ha⁻¹ biomass (about 168 to 63 Mg C ha⁻¹ at 0.47, derived) | Above-ground biomass only; lidar, radar and 104 plots | Ferraz et al. (2018) |
| Natural forest, Riau (central Sumatra) / regrowth forest | 72 (map mean; plots 1.18 to 334.10) / 84.58 to 164.49 | Above-ground carbon; map accuracy ±23.5 | Carbon Balance and Management (2015) |
| Forest, Indonesia (average, 25% canopy threshold) | 155 | 1 km map; carbon basis to be confirmed | Saatchi et al. (2011) |
| Secondary forest, Gunung Kelam (West Kalimantan), 1 ha plot | 137 Mg ha⁻¹ biomass (about 64 Mg C ha⁻¹ at 0.47, derived) | Above-ground biomass; four allometric equations agree | Mansur and Brearley (2023) |
| Peat swamp forest / logged peat swamp forest / wet shrub / oil palm, Pematang Gadung (Ketapang, West Kalimantan) | 122 / 96 / 12 / 7 | Above-ground carbon; peat soil separate | Ketapang peat dome study (CIFOR) |
| Old secondary peat forest, Bukit Batu (Riau) / Muara Merang (South Sumatra) | 83.70 / 89.49 | Trees of 10 cm diameter or more, carbon | Land 2024, 13(5), 663 |
| Old secondary / young secondary peat forest / old shrubland, Bengkalis; degraded peat swamp forest, Meranti Islands (cited) | 151.14 / 43.42 / 36.37; 39.47 | Tree-level carbon; cited in the Land 2024 paper | Land 2024, 13(5), 663 (literature summary) |
| Mangrove, 39 stands at 8 sites in Indonesia | 211 ± 135 | Plant biomass pools: live and dead trees above ground, and roots | Murdiyarso et al. (2015) |
| Mangrove regrowth after abandonment | 3.6 ± 1.1 Mg C ha⁻¹ yr⁻¹; reaches undisturbed biomass after more than 25 years | Biomass accumulation rate; about 36 after 10 years (derived, approximate) | Sasmito et al. (2020) |
| Pristine mangrove, Pannikiang Island (South Sulawesi) | AGC 5.34 ± 0.17 / BGC 1.68 ± 0.04 | Very low for pristine mangrove, so units or stand size need checking; not used | Malik et al. |
| Acacia mangium 6 years / Pinus merkusii 16 years / Swietenia macrophylla 20 years and 14 years | 162.4 / 251.1 / 342.5 / 139.1 Mg ha⁻¹ biomass (about 81 / 126 / 171 / 70 Mg C ha⁻¹ at 0.5, derived) | AGB+BGB at stand age; site to be confirmed | Waseda repository record |
| Hybrid Eucalyptus plantation, four stand ages | 0.61 / 5.2 / 19.43 / 28.73 | Above-ground carbon (45% of biomass); ages not retrieved | Latifah and Sulistiyono (2013) |
| Eucalyptus pellita × E. brassiana, unfertilised / fertilised and weeded | 12.7 / 18.8 | Above-ground carbon; age not retrieved | Wirabuana et al. |
| Albizia plantation, upland Java | 62 t ha⁻¹ tree biomass at about 3.8 years; accumulation 8.4 t C ha⁻¹ yr⁻¹ | Above-ground, standing; single stand | Bois et Forêts des Tropiques (Java study) |
| Teak monoculture (with teak agroforestry plots of 7 years) | 202.60 (biomass 440.45 Mg ha⁻¹) | Unusually high for the stated age, so not used until checked | JSSM (2023) |
| Monoculture coffee, Sumber Jaya (Lampung) | 7 | Above-ground tree carbon | Hairiah et al. (Malang and Sumber Jaya paper) |
| Cassava monoculture / Imperata / Chromolaena fallow, Malang and Sumber Jaya | about 1.7 / 1.9 / 4.0 | Maximum above-ground carbon; order as read from the abstract, to be confirmed | Hairiah et al. (Malang and Sumber Jaya paper) |
| Rain-fed maize and cassava, Java terraces | 2.7 (harvested biomass 6.3 t ha⁻¹) | One year of harvested biomass, not a standing stock | Bois et Forêts des Tropiques (Java study) |
| Old shrub (dryland), Sumatra / Kalimantan | 36.61 to 72.50 / 47.94 to 144.07 | Carbon stock of old shrub typology; boundary to be confirmed | Sustainability 2023, 15(2), 1389 |
| Forest / shrub / Imperata grassland / plantation crops after conversion (Indonesia, review) | 132 to 300 / 15 to 40 / below 5 / 30 to 50 | Carbon stock, boundary not stated | Indonesian agriculture review (neliti) |
| Imperata grassland, Riau and East Kalimantan | 5.9 to 7.6 | Biomass carbon | Syahrinudin et al. (2020) |
| Imperata grassland, Manipur (Northeast India) | 11.17 | Vegetation carbon, above and below ground | Thokchom and Yadava (2016) |
| Urban green open space, Yogyakarta (87 plots) | 87.95 | Total carbon; pools to be confirmed; green patches, not the settlement average | BIO Web of Conferences (2026) |
| Urban forest, Banda Aceh (BNI, 7.15 ha) | 11.59 | Above-ground carbon; green patch | Muslih et al. (2022) |
| Institutional urban forest, East Java (0.8 ha) / Eduforest, Bekasi (highest growth class) | 45.38 / 39.90 | Above-ground carbon; green patches | Prisma Sains; Eduforest study |
| Coal post-mining reclamation, East Kutai: no shade trees / one shade species / several species; reference area | 2.9 / 37.8 / 51.9; 296.8 | Carbon stock, boundary not stated | Jurnal Penelitian Kehutanan Wallacea (2021) |
| Coal post-mining reclamation 10 years old, Berau (cited) | 0.53 to 60.3 | Vegetation carbon, cited in the Pongkor paper | Biodiversitas 2025 (literature summary) |
| Reclaimed coal-mine land, Bengkulu, 4 to 11 years | 99.71 to 234.66 | Implausibly high for vegetation alone; boundary to be confirmed; not used | Acta Fytotechnica et Zootechnica |

**Oil palm conversion (derived).** The three time-averaged Khasanah AGB values (37.76 to 42.07) become about 50 to 56 Mg C ha⁻¹ when BGB is added at the FRL estate-crop ratio of 0.325 (15.63 / 48.10). The converted system values each contribute once to the app's oil-palm lookup median, alongside other documented observations, and are compared here with the FRL aggregate of 63.74.

**Agroforestry cross-check (derived).** The FRL class mixed dryland agriculture / agroforestry (77.56) is an aggregate. The AGB+BGB observations above spread widely around it: cacao 11 without shade and 57 with several shade-tree species (Kulawi), against 105.12 (polyculture) and 144.72 (rustic) in Bali. For AGB-only values, adding BGB at the FRL agroforestry ratio of 0.20 (12.93 / 64.64) gives about 99 for the Karanganyar agroforestry (82.46) and about 42 for the 13-year Lampung homegarden (35.3). The Lampung time-averaged projection (30 to 123) becomes about 36 to 148, and Imperata-cassava (2.2) about 2.6. The spread from unshaded to complex systems is roughly tenfold (the Peruvian coffee systems in Section 3.4 show the same, 2.16 without shade against 62.94 with *Inga*), so the aggregate hides a shade and complexity difference. Where the legend allows, choose by system.

- The 0.20 ratio is a placeholder derived here. A 2013 review of more than 100 root studies in Southeast Asia reports BGB of 3 to 16 Mg C ha⁻¹ for non-swidden agroforestry (5 to 32 for rubber, 4 to 22 for oil palm), with few data for agroforests. At 0.20, the Karanganyar BGB is about 16.5, at the top of that range, so the derived total may be high.
- Roshetko's thesis (core.ac.uk record) gives 59 Mg ha⁻¹ for the 13-year stock in its Table 6, against 35.3 Mg C ha⁻¹ in the abstract. This may be a unit difference (biomass against carbon) but was not confirmed; check the paper before using either value.
- Rancakalong mixed garden (West Java; Malik et al., 2023): 104.95 Mg C ha⁻¹ above ground, close to the Bali polyculture value (105.12). With BGB at 0.20 it becomes about 126, above the FRL aggregate (77.56), so the aggregate sits below the Javanese and Balinese mixed-garden values. In the district-level study of the same area (Malik et al., 2024), mixed gardens held the largest share of above-ground carbon (64% in 2009, 52% in 2021), and the loss of mixed gardens to bare land and built-up land (the Cisumdawu Highway works) caused most of the 11,096 t decrease in district carbon between 2009 and 2021, while forests, shrubs and paddy fields increased slightly. The abstract gives no density per class, so no other class values are taken from it.
- Single-age values (Kulawi, Karanganyar, the 13-year Lampung stock) are standing stocks. The Lampung projection is the only time-averaged entry, and only for above-ground carbon.

**Reference count by class (Indonesia legend).** Counts are independent sources with a living-biomass value for the class in this document (Section 2.1, other countries' non-forest and forest sets, and global defaults). Soil-only and total-ecosystem values (Section 6) are not counted.

| Class | Recommended (FRL) | Other biomass sources in this document | Sources | Check against the recommended value |
| --- | --- | --- | --- | --- |
| Primary dryland forest | 176.58 | Harja (80 to 100, AGB); Ferraz (AGB about 168 intact); Saatchi (155); Riau map (72 mean, AGB); primary highland forest (103.16, cited, boundary unclear) | 6 | Sits within the range of the AGB-only and lidar values |
| Secondary dryland forest | 123.75 | Katingan Hulu (212.19, AGB); Mansur (about 64, AGB); Ferraz degraded (about 63, AGB); Riau regrowth (84.58 to 164.49); Thailand degraded rain forest (56.6, AGB) | 6 | Within the range; AGB-only values are lower |
| Primary swamp forest | 142.66 | Ketapang (122, AGB); Harja (up to 92.73, AGB) | 3 | Consistent once BGB is added |
| Secondary swamp forest | 117.32 | Ketapang logged (96); Katingan Hulu (135.30); Bukit Batu and Muara Merang (83.70 and 89.49); Bengkalis (43.42 to 151.14) | 5 | Within the range |
| Primary mangrove | 145.52 | Murdiyarso (211 ± 135); Thailand (84.58); Tanzania (67.2); Kenya dense (53.37) | 2 Indonesian, 5 with other countries | Lower than the Indonesian mean (211); within the regional range |
| Secondary mangrove | 61.85 | Sasmito (rate 3.6 Mg C ha⁻¹ yr⁻¹); Kenya moderate and open (29.75, 13.54) | 1 stock value for Indonesia | Below 3 Indonesian stock values; see note |
| Plantation forest | 100.40 | Waseda stands (about 70 to 171 at harvest age); Latifah (up to 28.73, AGB); Wirabuana (12.7 to 18.8); Albizia Java (62 t ha⁻¹ biomass) | 5 | High: half of the A. mangium 6-year stock is about 41 (derived) |
| Estate-crop plantation | 63.74 | Khasanah (37.76 to 42.07, AGB); rubber 47 to 62 and coconut 60 (review); plantation crops 30 to 50 (review); coffee monoculture 7; Pematang Gadung oil palm 7; Thailand mature rubber (91.5, AGB) and sugarcane (11.1) | 6 | Above the oil palm AGB values; see oil palm cross-check |
| Mixed dryland agriculture / agroforestry | 77.56 | See agroforestry cross-check above; Rancakalong mixed garden (104.95, AGB) | 11 or more | Within the spread; see above |
| Pure dryland agriculture | 16.89 | Hairiah (about 1.7 to 4.0); IPCC annual crops (5.0); Tanzania grain and herbaceous crops (3.1, 3.0); Philippines annual crop (4.70); Cha-un corn (about 5, AGB at harvest, derived) | 6 | High: other sources give about 2 to 5 |
| Paddy field | 12.36 | Bridhikitti irrigated rice (0.8 to 1.3, AGB, Thailand); Cha-un rain-fed rice (about 4 to 8 AGB+BGB at harvest, derived, Thailand); IPCC annual crops (5.0, generic); Tanzania grain crops (3.1); Karuru paddy 70.50 (boundary unclear) | 3 rice-specific (one derived), 3 generic | FRL value is above the other rice values (about 1 to 8); see note |
| Dry shrubland | 74.64 | Old shrub (36.61 to 144.07); review (15 to 40); Philippines brush and shrub (14.80, derived); Tanzania bushland (7.9 to 22.8) | 5 | High compared with the shrub review and Philippines |
| Wet shrubland | 23.91 | Ketapang wet shrub (12, AGB); Bengkalis old shrubland (36.37); review (15 to 40) | 4 | Within the range |
| Savanna / grassland | 5.02 | Syahrinudin (5.9 to 7.6); Roshetko (2.2); review (below 5); Thokchom (11.17); IPCC pasture (8.05, 4.35) | 6 | Consistent |
| Settlement / built-up | 2.80 | Urban green patches (11.59 to 87.95); Kenya, Cameroon, Vietnam (0) | 4 or more | Green patches are not the class mean; see note |
| Bare ground | 2.97 | Tanzania bare soil (2.5); East Kutai reclamation without shade (2.9); Berau (0.53 lower bound); Kenya and Vietnam (0) | 5 | Consistent |
| Open water, open swamp, fishpond, mining | 0 | Kenya, Vietnam (0); Tanzania inland water (6.1) and swamp (3.4) | 4 | Consistent with zero for water; swamp and wetland vegetation is above zero |

- Secondary mangrove: no Indonesian secondary mangrove biomass stock was found. Sasmito's accumulation rate (3.6 Mg C ha⁻¹ yr⁻¹) is the only quantitative evidence for Indonesia, and it implies that stands abandoned for more than 25 years recover the undisturbed biomass, which makes the FRL value (61.85) a degraded-state value. More Indonesian stock data are needed to reach three sources.
- Paddy field: three rice-specific living-biomass values exist: the FRL value (12.36), Bridhikitti's 0.8 to 1.3 above-ground carbon (likely grain-based) and a value of about 4 to 8 AGB+BGB at harvest derived from Cha-un et al. (2017). The derived value brackets the generic IPCC annual-crop default (5.0). All three non-FRL values are one-season peaks, so a time average for a rice field (crop present for about four months a year) would be lower still. The FRL value (12.36) is the highest and should be reviewed. The Cha-un value is derived from a rotation experiment on one site, so a measured stand-level value from another study would be a useful fourth source.
- Settlement: the urban values are tree patches inside cities. Indonesian spatial planning law asks for at least 30% green open space in a city (Gresik study), so a class mean would be the patch value weighted by the green fraction. For illustration (derived, above-ground trees only), 30% of 11.59 to 87.95 gives about 3.5 to 26 Mg C ha⁻¹ across the cities above, so the FRL value of 2.80 is at the low end.
- Checks against the recommended values: the plantation forest value (100.40) and the pure dryland agriculture value (16.89) are high against the sources above; the dry shrubland value (74.64) is high against the shrub review and Philippines but within the old-shrub range. These are not changed here because the recommended set is one FRL source, but they should be reviewed.
- Jambi (Guillaume et al., 2018) gives total carbon losses after rainforest conversion of 116 (jungle rubber), 159 (rubber) and 174 (oil palm) Mg C ha⁻¹, with 41 to 61% of the loss above ground; see Section 6.1 for the total-ecosystem figures. They are not counted as biomass sources.

<a id="carbon-thailand"></a>

### 2.2 Thailand (forest set)

Source: Thailand's modified FREL/FRL submission ([July 2021](https://redd.unfccc.int/files/modified_thailand_rl_july2021.pdf)), from National Forest Inventory (NFI) cycle 1 (reference year 2005) and cycle 3 (2017), stratified into conserved and reserved areas. Pools are AGB and BGB only. AGB and BGB are in tonnes of dry matter; carbon uses a fraction of 0.47 and root-to-shoot ratios of 0.37 (evergreen), 0.20 (deciduous) and 0.49 (mangrove).

| Forest type | Reference year | AGB (t dry matter ha⁻¹) | BGB (t dry matter ha⁻¹) | **AGB+BGB C (Mg C ha⁻¹)** |
| --- | --- | --- | --- | --- |
| Evergreen | 2005 | 130.88 | 48.43 | **84.27** |
| Evergreen | 2017 | 136.33 | 50.44 | **87.78** |
| Deciduous | 2005 | 54.81 | 10.96 | **30.92** |
| Deciduous | 2017 | 65.47 | 13.09 | **36.92** |
| Mangrove | 2016 to 2017 survey (one time point) | 120.78 | 59.18 | **84.58** |
| Non-forest (annual crop, IPCC default) | Not applicable | not split | not split | **5.0** |

- Evergreen covers tropical, hill and dry evergreen, pine, beach and swamp forest; deciduous covers mixed deciduous and dry dipterocarp forest. All are standing stocks.
- In 2017, evergreen AGB was 148.09 t ha⁻¹ in conserved areas and 97.82 in reserved areas; deciduous AGB was 72.69 and 56.91. The national value weights the two strata by area.
- Tree crops and exotic plantations (rubber, eucalyptus, oil palm) are outside Thailand's forest definition, so no plantation coefficient exists in the submission.
- The mangrove value comes from 37 plots of a 2016 to 2017 coastal survey, because the NFI had only seven mangrove plots.
- In a 60-tree check, the Thai allometric equations underestimated biomass by about 14% and the pan-tropical Chave equation overestimated it by about 16%. The national equations were used.
- Agroforestry cross-checks (rubber): in diversified rubber agroforestry in southern Thailand the non-rubber above-ground biomass rose from 622.64 to 2,348.57 kg ha⁻¹ (carbon stock 4.04 against 1.20 t CO₂e ha⁻¹ in monoculture), so the non-rubber component is small and the total is dominated by the rubber trees. For rubber plantations in Rayong (eastern Thailand), an age-based remote-sensing estimate gives mean tree carbon of 66.94 t C ha⁻¹ (tree biomass only), close to the Indonesian estate-crop aggregate (63.74, Section 2.1) and well above Viet Nam's planted forest (27.29, Section 2.3), which counts rubber.
- Field cross-check (Bridhikitti, 2017, Thailand; abstract only): above-ground biomass carbon of 0.8 to 1.3 for irrigated rice, 11.1 for sugarcane, 91.5 for mature Para rubber, 56.6 for degraded rain forest and 60.5 for mixed deciduous forest (Mg C ha⁻¹), from allometric equations or raw yield. These are standing, above-ground values, so the rubber value (a mature stand) is not time-averaged; half of it, about 46, is the approximate time-average (Section 1), before adding BGB. The mixed deciduous value is about twice the national deciduous AGB carbon (65.47 t dry matter ha⁻¹ × 0.47 is about 31, Section 2.2 table), so it is site-specific. The rice value is about one tenth of the Indonesian FRL paddy value (12.36, Section 2.1).
- Rice field cross-check (Cha-un et al., 2017, rain-fed rice rotation, Ratchaburi, western Thailand; derived here from the paper's tables): rain-fed rice yielded 2.8 to 4.7 t ha⁻¹ grain (4.31 to 4.72 in the 2010 wet season); rice straw (stems and leaves) incorporated after harvest was 9.4 to 10.7 t ha⁻¹ dry matter, carbon 40.54% in straw and 44.65% in grain, and root residue carbon was 105 to 197 g C m⁻². This gives about 1.2 to 2.1 Mg C ha⁻¹ in grain, up to about 4 in straw (about 1.7 if the paper's seasonal carbon-input figure is used instead, which is lower than the straw mass implies for rice), and about 1 to 2 in roots. Above-ground carbon at harvest is therefore about 3 to 6, and AGB+BGB about 4 to 8 Mg C ha⁻¹, as a one-season peak, not a time average. Dry-season corn (2011) left 10.5 t ha⁻¹ residue at 43% carbon, about 4.5 Mg C ha⁻¹, plus grain 1.35 t ha⁻¹ (about 0.6), so about 5 Mg C ha⁻¹ above ground at harvest. The grain alone (1.2 to 2.1) is of the same size as Bridhikitti's rice value (0.8 to 1.3), which suggests that value is grain-based (an inference, not checked).

<a id="carbon-vietnam"></a>

### 2.3 Vietnam (forest set)

Source: Viet Nam's Technical Annex on REDD+ ([December 2020](https://unfccc.int/sites/default/files/resource/Viet%20Nam_Technical%20Annex%20on%20REDD%20.pdf)), from National Forest Inventory, Monitoring and Assessment Programme (NFIMAP) cycle 4 (2010) and cycle 5 (2019). Pools are AGB and BGB (root-to-shoot 0.205 if AGB is below 125 t ha⁻¹, otherwise 0.235; carbon fraction 0.47). Carbon after deforestation and in non-forest land is taken as zero.

| Forest type | 2010 (Mg C ha⁻¹) | **2019 (Mg C ha⁻¹)** | Uncertainty 2019 (%) |
| --- | --- | --- | --- |
| Evergreen broadleaf, rich (timber volume above 200 m³ ha⁻¹) | 139.86 | **143.33** | 5.28 |
| Evergreen broadleaf, medium (100 to 200 m³ ha⁻¹) | 75.24 | **69.94** | 4.82 |
| Evergreen broadleaf, poor (below 100 m³ ha⁻¹) | 32.12 | **31.95** | 5.58 |
| Evergreen broadleaf, regrowth | 26.41 | **30.63** | 5.65 |
| Deciduous | 31.20 | **38.08** | 17.76 |
| Bamboo | 14.56 | **23.44** | 13.09 |
| Mixed timber and bamboo | 42.08 | **50.85** | 6.63 |
| Coniferous | 94.82 | **111.70** | 25.81 |
| Mixed broadleaf and coniferous | 66.64 | **91.45** | 26.78 |
| Limestone forest | 18.92 | **39.50** | 13.77 |
| Planted forest | 16.12 | **27.29** | 8.00 |

- All are standing stocks. The planted forest value is the mean over the stands found in the inventory, so it approximates an age average, but it is not species- or rotation-specific. Rubber is counted as planted forest.
- Regional values (2019) vary: rich evergreen from 123.60 (North Central Coast) to 153.24 (Central Highlands); planted forest from 21.83 (North West) to 35.37 (Central Highlands).
- The 2010 limestone forest value (18.92) is identical in every region, so treat it as low confidence (uncertainty 83%).
- The retrieved tables give no carbon density for mangrove forest (155,542 ha in 2018).
- Agroforestry cross-check: an ICRAF estimate (Mulia et al., 2018) gives an average of about 21.8 t C ha⁻¹ above-ground for agroforestry (coffee, rubber, acacia-based and similar, outside natural forest) over about 20 Mha by a trees-outside-forests approach, against an assumed 5 t C ha⁻¹ for baseline cultivated land. This is above-ground only and the same order as the 2019 planted forest value (27.29, AGB+BGB), so the two are comparable only after a BGB step.

<a id="carbon-philippines"></a>

### 2.4 Philippines (forest set and non-forest parameters)

Source: the Philippines' forest reference level submission ([December 2022](https://redd.unfccc.int/files/philippine_frl_document_final_6dec2022.pdf)), from the 2013 to 2019 Forest Resource Assessment (119 tracts). Forest is stratified by four climate types, not by forest type. AGB uses the Chave (2014) equation; root-to-shoot ratios come from IPCC; carbon fraction 0.47; pools are AGB and BGB only.

| Forest stratum (climate type) | AGB t dry matter ha⁻¹ (SE) | Tracts | Root-to-shoot | BGB t dry matter ha⁻¹ | **AGB+BGB C (Mg C ha⁻¹)** |
| --- | --- | --- | --- | --- | --- |
| Type 1 (two pronounced seasons, dry November to April) | 102.5 (12.6) | 41 | 0.323 | 33.11 | **63.74** |
| Type 2 (no dry season, rain peak December to February) | 201.5 (57.7) | 20 | 0.212 | 42.72 | **114.78** |
| Type 3 (short dry season of one to three months) | 107.7 (27.9) | 30 | 0.207 | 22.29 | **61.10** |
| Type 4 (rain evenly distributed) | 148.1 (26.1) | 28 | 0.212 | 31.40 | **84.37** |

The all-type mean AGB is 129.6 t dry matter ha⁻¹ (SE 14.8, 119 tracts). Non-forest land follows IPCC defaults:

| Non-forest class | Max AGB (t dry matter ha⁻¹) | Root-to-shoot | Max AGB+BGB C | Cycle (years, derived) | **Time-averaged AGB+BGB C (derived)** |
| --- | --- | --- | --- | --- | --- |
| Brush and shrub (fallow) | 47.0 | 0.34 | 29.60 | 5 | **14.80** |
| Perennial crop (shaded perennial) | 102.1 | 0.23 | 59.02 | 20 | **29.51** |
| Grassland | 6.2 | 1.6 | 7.58 | steady state | **7.58** |
| Annual crop | 10.0 | not needed | 4.70 | one year | **4.70** (peak) |
| Open or barren land; built-up | 0 | not applicable | 0 | not applicable | **0** |

- The forest strata follow climate type. Forest includes forestry plantations (including rubberwood), bamboo, palm and fern, but not coconut or oil palm, so there is no separate plantation value.
- Non-forest maximum stocks and growth rates come from IPCC 2019 Refinement Tables 5.1, 5.2 and 5.9 and IPCC 2006 Table 6.4, as listed in the submission. Halving the maximum stock of the two cycle-based classes for a time average is a step made here (Section 1).
- The grassland value is the same as the IPCC default used in Section 3.3 (total 16.1 t dry matter ha⁻¹), here at carbon fraction 0.47 instead of 0.5.
- Deadwood is described as about 1% of total carbon stock and is not included.
- Agroforestry cross-check (Claveria, Misamis Oriental, Mindanao): a field study of 19 smallholder land uses reports above-ground carbon of 2.9 to 234 Mg ha⁻¹, highest in preserved forest followed by homegardens and lowest in grassland. Reported accumulation rates (Mg ha⁻¹ yr⁻¹) were 17.9 for mango plantation and 13.6 for banana with fruit trees, and below 1 for coconut, coconut with banana, bush fallow and grassland; accumulation fell as tree diversity rose (Brakas and Aune, 2011). The derived time-averaged perennial crop value above (29.51) lies within this above-ground range. The values are standing, mixed-age and above-ground only.

<a id="carbon-latin-america"></a>

## 3. Latin America

Brazil (Sections 3.1 to 3.3). Sources: Brazil's reference-level submissions for [Amazonia (2018)](https://redd.unfccc.int/media/2018_frel_submission_brazil.pdf) and the [Cerrado (2017)](https://redd.unfccc.int/media/frelcerrado_en_20170629_br_v.2.pdf), the plantation inventory of [Sanquetta et al. (2018)](https://doi.org/10.1186/s13021-018-0106-4), and IPCC defaults for crops and pasture.

<a id="carbon-amazonia"></a>

### 3.1 Amazonia forest types (standing)

Values are living biomass (AGB+BGB, including palms and vines) plus a small litter share (about 3% of the fresh weight of living vegetation). Dead wood and soil are excluded.

| Forest type (IBGE class) | Carbon density (Mg C ha⁻¹) | Basis |
| --- | --- | --- |
| Biome weighted average, 22 forest types | 151.6 | 84% from survey plots, 16% from literature |
| Open and dense humid forest (Aa, Ab, As, Da, Db, Dm, Ds) and campinarana (La, Ld) | About 74 to 275 | Survey plots; the same type differs between survey volumes |
| Semi-deciduous seasonal forest (Fa, Fb, Fm, Fs) | 140.09 | Literature |
| Deciduous seasonal forest (Cb, Cs) | 116.27 | Literature |
| Forest with river or lake influence (Pa) | 105.64 | Literature |
| Forest with river and sea influence (Pf) | 98.16 | Literature |
| Forest with marine influence (Pm) | 94.48 | Literature |
| Forested savanna (Sd) | 77.8 | Literature |
| Wooded savanna (Sa) | 47.1 | Literature |
| Forested steppe savanna (Td) | 30.1 | Literature |
| Wooded steppe savanna (Ta) | 14.41 | Literature |

Dead wood adds about 7.1% (dense forest) or 8.6% (non-dense forest) of dry-biomass carbon, per Brazil's third national inventory. A comparison of Amazon biomass maps found this map differs strongly from others (Ometto et al., 2014), so cross-check it against a spatial biomass product.

<a id="carbon-cerrado"></a>

### 3.2 Cerrado forest and woodland types (standing)

AGB+BGB is summed here from the published pools. The last column is the published total including litter and dead wood.

| Vegetation type (share of biome) | State block | AGB C | BGB C | **AGB+BGB** | Published total |
| --- | --- | --- | --- | --- | --- |
| Wooded savanna, Sa (29.5%) | All states | 13.63 | 22.63 | **36.26** | 39.92 |
| Submontane semi-deciduous forest, Fs (12.0%) | PI, MA, BA | 39.96 | 7.99 | **47.95** | 54.98 |
| Submontane semi-deciduous forest, Fs | MG, TO, GO, SP, MT, MS | 61.83 | 14.84 | **76.67** | 87.55 |
| Forested savanna, Sd (9.3%) | MG, GO, DF, BA | 35.06 | 7.71 | **42.77** | 52.42 |
| Forested savanna, Sd | TO, MA, PI | 33.29 | 7.32 | **40.61** | 49.76 |
| Forested savanna, Sd | SP | 46.14 | 10.15 | **56.29** | 68.99 |
| Forested savanna, Sd | MT, MS | 60.20 | 15.22 | **75.42** | 103.45 |
| Montane semi-deciduous forest, Fm (3.6%) | All states | 82.24 | 16.12 | **98.36** | 106.88 |
| Alluvial semi-deciduous forest, Fa (2.9%) | MG, GO, DF, BA | 56.89 | 11.38 | **68.27** | 75.89 |
| Alluvial semi-deciduous forest, Fa | TO, PA | 71.52 | 17.16 | **88.68** | 98.27 |
| Alluvial semi-deciduous forest, Fa | SP, PR | 62.65 | 15.04 | **77.69** | 86.08 |
| Alluvial semi-deciduous forest, Fa | MT, MS | 121.92 | 29.26 | **151.18** | 167.52 |
| Submontane deciduous forest, Cs (2.6%) | MG, BA, GO, TO, PI, DF, MA | 42.51 | 8.50 | **51.01** | 62.70 |
| Submontane deciduous forest, Cs | MS, SP, MT | 84.38 | 20.25 | **104.63** | 127.83 |
| Lowland open humid forest, Ab (1.3%) | All states | 135.71 | 11.82 | **147.53** | 164.08 |
| Wooded steppe savanna, Ta (0.9%) | All states | 10.20 | 3.43 | **13.63** | 15.23 |
| Open submontane humid forest, As (0.6%) | All states | 71.10 | 7.11 | **78.21** | 88.17 |

- Montane deciduous forest (Cm) takes the same values as Cs. The types listed cover about 65% of the biome.
- In wooded savanna the source uses a root-to-shoot ratio of 1.66, so BGB exceeds AGB. An above-ground-only value would be about 38% of AGB+BGB.
- The other roughly 35% of the biome (grassland and open savanna) is outside the reference level. Park savanna, about 25% of the biome, has a total of about 27 Mg C ha⁻¹ across all four pools.

<a id="carbon-plantations-crops-pasture"></a>

### 3.3 Plantation, crop and pasture classes (time-averaged)

| Class | AGB C | BGB C | **AGB+BGB** | Basis and averaging | Optional deadwood + litter |
| --- | --- | --- | --- | --- | --- |
| Eucalyptus plantation (7-year rotation) | 46.13 | 7.84 | **53.97** | 2016 national stock divided by area, all ages from 0 to the rotation equally represented; fraction 0.463 | 2.79 |
| Pinus taeda plantation (20-year rotation) | 54.35 | 7.33 | **61.68** | Same method; fraction 0.4536 | 6.50 |
| Perennial woody crops, tropical moist (coffee, citrus) | 10.5 | 2.1 | **12.6** | Derived: half of the IPCC stock at harvest (21), BGB at 0.20 | NR |
| Perennial woody crops, tropical dry | 4.5 | 0.9 | **5.4** | Derived from the dry-zone default (9) | NR |
| Perennial woody crops, tropical wet | 25.0 | 5.0 | **30.0** | Derived from the wet-zone default (50) | NR |
| Annual crops | not split | not split | **5.0** | IPCC default, a one-year peak, not a time average | NR |
| Pasture, tropical moist and wet | 3.10 | 4.95 | **8.05** | IPCC grassland biomass 16.1 t dry matter ha⁻¹ (6.2 above-ground), fraction 0.5 | NR |
| Pasture, tropical dry | 1.15 | 3.20 | **4.35** | IPCC grassland biomass 8.7 t dry matter ha⁻¹ (2.3 above-ground), fraction 0.5 | NR |

- Plantation stocks assume a uniform age distribution plus one older class, so the area-weighted stock approximates a time average. Teak and acacia are reported only as a group and are excluded.
- IPCC defaults come from the Good Practice Guidance for LULUCF (2003): perennial crops are above-ground only (Table 3.3.2), annual crops are 5 Mg C ha⁻¹ (Tables 3.3.8 and 3.4.8), grassland biomass is in Tables 3.4.2 and 3.4.9. Each has an error of ±75%.
- Pasture and crop biomass vary strongly with management; replace these defaults with national data where available.
- Brazil's own approach counts gross emissions only, with the biomass after conversion set to zero.

<a id="carbon-peru"></a>

### 3.4 Peru (Amazon biome, forest eco-zones)

Source: Peru's forest reference emission level for the Peruvian Amazon ([2016 submission](https://redd.unfccc.int/media/frel__submission_peru_modified.pdf)). Values are carbon in living trees only (AGB+BGB), from 1,152 inventory plots supplied by 36 institutions after quality control. Peru reports tonnes CO₂e per hectare; carbon here is the published value divided by 44/12. AGB uses the Chave et al. (2005) equations for dry, moist and wet forest, BGB is 0.489 × AGB^0.89 (Mokany et al., 2006), and the carbon fraction is 0.47 (the source corrected an earlier 0.49).

| Eco-zone | Area (Mha) | Plots | AGB C | BGB C | **AGB+BGB** | 95% CI of total | Published total (t CO₂e ha⁻¹) |
| --- | --- | --- | --- | --- | --- | --- | --- |
| Selva Alta Accesible (accessible high forest) | 10.97 | 192 | 81.1 | 21.2 | **102.3** | 95.5 to 109.0 | 375.0 |
| Selva Alta Difícil (difficult high forest) | 11.13 | 131 | 94.1 | 24.2 | **118.3** | 110.7 to 125.7 | 433.6 |
| Selva Baja (lowland forest) | 47.47 | 816 | 112.0 | 28.3 | **140.2** | 136.6 to 143.8 | 514.1 |
| Zona Hidromorfica (flooded wetland forest) | 8.73 | 13 | 67.4 | 18.0 | **85.4** | 70.7 to 100.0 | 313.0 |

- Selva Baja lies at 100 to 500 m with trees up to 45 m; the two high-forest zones are hilly (500 to 3,800 m), and the hydromorphic zone is mostly flooded palm wetland (Mauritia flexuosa) with fewer tree species. The hydromorphic value rests on only 13 plots.
- Only living trees are counted. Deadwood, litter and soil carbon are excluded, so the flooded zone's peat and soil carbon is not represented.
- Peru uses a gross approach: carbon after clearing is set to zero, because no national data on the replacement land uses exist. For a net calculation, take the after-class from Section 3.3 (IPCC defaults) or local data.
- For context, the preliminary 2008 to 2011 land use after clearing was secondary vegetation 38.4%, cropland 32.8%, grassland and shrubland 24.3% and mining 3.6%; since 2008 cash crops were 78% coffee, 18% cocoa and 4% oil palm of the cultivated area.
- The submission states emission-factor uncertainty of 0.1% (Selva Baja), 0.3% (both high-forest zones) and 3.1% (hydromorphic) at 95%, which does not match its own table intervals shown above; confirm which applies.
- Forest is defined as crown cover of at least 30%, height of 5 m and a 0.09 ha minimum mapping unit.
- Peru's 2021 submission (assessed reference level 78.9 Mt CO₂e per year) adds an annex with updated carbon densities from the national forest and wildlife inventory. It was not read here ([technical assessment](https://unfccc.int/sites/default/files/resource/tar2021_PER_0.pdf)).

**Agroforestry-specific evidence for the general lookup.** Vallejos-Torres et al. (2024) measured coffee systems in Tabalosos, San Martín, Peru. The table below gives the mean of four 100 m² subplots per system, calculated from the study's shared dataset by summing its AGB and BGB columns. BGB was estimated using root equations. Shade coffee and coffee polyculture are now separate lookup groups; perennial agroforestry systems without a fixed rotation still provide comparable living-biomass stock estimates, though their standing-stock basis differs from time-averaged rotational values.

| Coffee system | AGB C | BGB C | **AGB+BGB C** (Mg C ha⁻¹) |
| --- | ---: | ---: | ---: |
| Without shade trees | 1.59 | 0.56 | **2.16** |
| With *Inga* shade trees | 53.37 | 9.57 | **62.94** |
| Polyculture (coffee, cedar, avocado and cocoa) | 20.76 | 3.40 | **24.15** |

- Each system was represented by one 30 × 30 m plot, with four subplots; the coffee farms were 9 to 13 years old. The subgroup medians are cross-region lookup proxies, not national/local coefficients or rotation averages.
- The lookup uses each subplot's AGB+BGB as an observation (four per system), rather than counting each system mean once: shade coffee 60.95, 48.43, 87.67 and 54.69; polyculture 16.26, 28.56, 29.37 and 22.41 Mg C ha⁻¹. These subplots are nested within one plot per system, not independent sites.
- The lookup also includes the two published AGB+BGB system means for Kulawi cacao (11 without shade and 57 with shade trees; three stands per system were sampled, but plot-level values were not available) and the Sulawesi shaded cacao value (19, roots included). A published system mean counts once unless individual observation values are available; the number of sampled plots is not used to duplicate it.
- The generic Agroforestry median is 29.37 Mg C ha⁻¹ across 19 observations from 8 sources, but the full range (5 to 125.94) reflects different system types. Use the narrower subgroup when the legend identifies one: shade coffee 57.82 (48.43 to 87.67; 1 source, 4 nested subplots), coffee polyculture 25.49 (16.26 to 29.37; 1 source, 4 nested subplots), cacao agroforestry 19 (11 to 57; 2 sources, 3 system means), and homegarden/mixed garden 98.95 (42.36 to 125.94; 3 sources, 3 observations). The coffee subgroups are supported by one study each, so retain their source-count caveat.
- Generic perennial tree crops are separated from agroforestry. Their median is 50.03 Mg C ha⁻¹ across 9 observations from 5 sources, including oil-palm values; the dedicated oil-palm class remains available.
- Other Asian entries are excluded where their pool boundary is unclear or not AGB+BGB: this includes Karuru et al.'s 131.31 Mg C ha⁻¹ agroforestry result, Bali's 105.12 and 144.72 biomass estimates, and soil-inclusive cacao stocks. AGB-only values are also excluded from this specific-system set unless a defensible belowground conversion is documented; see the cross-check notes above.
- The source separately measured herbaceous biomass, litter and soil organic carbon. Its total-system values include these additional pools and must not be used as AGB+BGB coefficients.
- For cocoa, a 2020 meta-analysis of 52 studies reported 2.5 times more carbon stored in cocoa agroforestry than in monocultures. This is a relative result, not a transferable absolute biomass coefficient; use local pool definitions and system data when possible.

<a id="carbon-africa"></a>

## 4. Tropical Africa

<a id="carbon-drc-forest"></a>

### 4.1 DRC forest and woodland types (standing)

Source: LiDAR-based national carbon map ([Xu et al., 2017](https://doi.org/10.1038/s41598-017-15050-z)). Living biomass only, with a carbon fraction of 0.49. The carbon column for cover types is **derived** here with the national ratio of 0.604 Mg C (AGB+BGB) per Mg AGB (139.9 / 231.67).

| DRC cover type | Above-ground biomass (Mg ha⁻¹, dry matter) | AGB+BGB carbon (Mg C ha⁻¹) | Status |
| --- | --- | --- | --- |
| All forest, national mean | 231.67 ± 9.09 | 139.9 ± 9.4 | Published |
| Humid terra firme forest | about 300 | about 181 | Derived |
| Hardwood-dominated swamp forest | 264 ± 21 | about 159 | Derived |
| Palm-dominated swamp forest | 71 ± 29 | about 43 | Derived |
| Miombo woodland | 53 (95% CI 0 to 171) | about 32 | Derived |
| Tree-grass savanna and riparian forest mosaic | 23 (95% CI 0 to 113) | about 14 | Derived |
| Savanna and shrubland | 3 (95% CI 0 to 9) | about 2 | Derived |

- Province means range from 35.5 (Haut-Katanga) to 195.7 (Tshopo) Mg C ha⁻¹.
- The map used 92 field plots with almost no miombo sampling; uncertainty is larger in the south. Forest means include degraded stands.
- Swamp forests cover about 9.5 Mha and sit on peat; peat carbon is excluded.
- DRC's own reference level counts only AGB and BGB. It puts deadwood and litter at about 8% of lost living biomass (illustrative IPCC defaults), so an optional add-on of about 8% is reasonable.
- The emission-factor table of the DRC submission could not be retrieved.

<a id="carbon-drc-plantations"></a>

### 4.2 DRC and Congo Basin: plantation, crop and pasture classes (time-averaged)

No DRC-specific values were found. These combine one plantation study from the Republic of Congo with the IPCC defaults of Section 3.3.

| Class | AGB C | BGB C | **AGB+BGB** | Basis and averaging |
| --- | --- | --- | --- | --- |
| Eucalyptus plantation, savanna (7 to 8-year rotation) | 25.6 | 5.9 | **31.5** | Derived: 109 t dry matter ha⁻¹ above-ground at harvest, fraction 0.47, halved, BGB at root-to-shoot 0.23 |
| Eucalyptus plantation, high-yield clones | 36.4 | 8.4 | **44.8** | Same steps from 155 t dry matter ha⁻¹ |
| Perennial woody crops, tropical wet (forest zone) | 25.0 | 5.0 | **30.0** | IPCC default (50), halved, BGB at 0.20 (derived) |
| Perennial woody crops, tropical moist | 10.5 | 2.1 | **12.6** | Same, from the default 21 |
| Perennial woody crops, tropical dry | 4.5 | 0.9 | **5.4** | Same, from the default 9 |
| Annual crops | not split | not split | **5.0** | IPCC default, a one-year peak |
| Grassland or pasture, tropical moist and wet | 3.10 | 4.95 | **8.05** | IPCC default, fraction 0.5 |
| Grassland or pasture, tropical dry | 1.15 | 3.20 | **4.35** | IPCC default, fraction 0.5 |

- Plantation data are from sandy savanna sites near Pointe-Noire (Safou-Matondo et al., 2005; root ratio from Levillain et al., 2011), not DRC plots. They are below the Brazilian Eucalyptus value (53.97), which uses a different method.
- A Congo savanna cross-check found about 5 t dry matter ha⁻¹ of above-ground biomass at the end of the rains (about 2.4 Mg C ha⁻¹), the same order as the IPCC peak of 3.10.
- Shifting cultivation has fallow periods of about 3 to 5 years. No time-averaged value was found, so it is not compiled. Oil palm and rubber are not compiled for Africa.

<a id="carbon-tanzania"></a>

### 4.3 Tanzania (Mainland, all land-cover classes)

Source: the National Forest Resources Monitoring and Assessment (NAFORMA, 2009 to 2014), analysed by [Mauya et al. (2019)](https://doi.org/10.1186/s13021-019-0120-1) and used for Tanzania's [reference level (2017)](https://redd.unfccc.int/files/2017_submission_frel_tanzania.pdf). Carbon pools are AGB, BGB and deadwood (DWC), from national allometric models with a carbon fraction of 0.47. AGB+BGB is the sum of the published AGC and BGC; the last column is the published deadwood carbon.

| Land-cover sub-class | Area (Mha) | AGC | BGC | **AGB+BGB** | Deadwood C |
| --- | --- | --- | --- | --- | --- |
| Forest: plantation | 0.54 | 20.0 | 4.8 | **24.8** | 0.4 |
| Forest: mangrove | 0.16 | 34.3 | 32.9 | **67.2** | 11.7 |
| Forest: humid montane | 0.95 | 62.0 | 15.5 | **77.5** | 4.8 |
| Forest: lowland | 1.66 | 43.7 | 10.9 | **54.6** | 3.4 |
| Woodland: closed (above 40%) | 9.01 | 32.4 | 13.9 | **46.3** | 1.6 |
| Woodland: open (10 to 40%) | 36.22 | 20.0 | 8.8 | **28.8** | 1.1 |
| Wooded crops: mixed tree cropping | 0.15 | 18.1 | 4.5 | **22.6** | 2.1 |
| Wooded crops | 1.49 | 10.9 | 3.5 | **14.4** | 0.7 |
| Wooded crops: scattered crop woodland | 2.52 | 9.0 | 4.2 | **13.2** | 0.8 |
| Bushland: thicket | 0.95 | 6.3 | 1.6 | **7.9** | 0.5 |
| Bushland: thicket with emergent trees | 0.30 | 14.7 | 8.1 | **22.8** | 2.2 |
| Bushland: dense | 1.96 | 9.0 | 2.2 | **11.2** | 0.6 |
| Bushland: emergent trees | 0.32 | 9.3 | 5.1 | **14.4** | 1.0 |
| Bushland: open | 2.80 | 10.0 | 4.0 | **14.0** | 0.2 |
| Bushland: scattered cultivation | 1.14 | 7.1 | 4.5 | **11.6** | 0.9 |
| Cultivated: agroforestry system | 1.35 | 4.0 | 1.0 | **5.0** | 0.5 |
| Cultivated: grain crops | 9.75 | 2.5 | 0.6 | **3.1** | 0.2 |
| Cultivated: herbaceous crops | 4.97 | 2.4 | 0.6 | **3.0** | 0.7 |
| Grassland: bushed | 0.43 | 3.3 | 1.4 | **4.7** | 0.1 |
| Grassland: open | 3.12 | 0.3 | 0.1 | **0.4** | 0.03 |
| Grassland: scattered cropland | 0.58 | 1.5 | 0.8 | **2.3** | 0.4 |
| Grassland: wooded | 4.67 | 4.8 | 2.2 | **7.0** | 0.2 |
| Open land: bare soil | 0.16 | 2.0 | 0.5 | **2.5** | 1.2 |
| Open land: rock outcrops | 0.09 | 4.8 | 1.2 | **6.0** | 0.1 |
| Wetland: inland water | 0.15 | 4.9 | 1.2 | **6.1** | 1.9 |
| Wetland: swamp | 1.00 | 2.7 | 0.7 | **3.4** | 0.3 |

- The values are standing means of inventory plots of all ages. Plantation, wooded crops and cropland classes are therefore approximate age averages, not rotation-specific time averages.
- Aggregated totals including deadwood (uncertainty is half the 95% interval): closed woodland 47.82 (0.62%), open woodland 29.93 (1.24%), plantation 25.19 (1.44%), mangrove 78.86 (0.78%), montane and lowland forest 66.90 (1.56%), thickets 12.40 (1.34%), wooded crops 14.77 (4.34%); all forest 33.35, wetland 4.28, non-forest 5.81.
- Forest is defined as crown cover of 10% or more, height of 3 m and 0.5 ha; wooded crops and thicket count as forest, while bushland, grassland and cropland count as non-forest.
- The table reports AGB, BGB and deadwood only; litter and soil carbon are not reported.

<a id="carbon-cameroon"></a>

### 4.4 Cameroon (southern humid zone)

Source: [Pirker et al. (2019)](https://doi.org/10.3390/f10121095), who re-analysed Cameroon's only national forest inventory (2003 to 2004) for a reference level of the humid south (9.3 Mha). Values are AGB+BGB in tonnes CO₂ per hectare, converted to carbon here by dividing by 44/12.

| Land cover | Published (t CO₂ ha⁻¹) | **AGB+BGB (Mg C ha⁻¹)** | Basis |
| --- | --- | --- | --- |
| Forest (45 plots) | 490.13 ± 35.39 | **133.7** | Published mean; converted |
| Non-forest, mean of annual and perennial crops (26 plots) | 174.99 ± 48 | **47.7** | Published mean; converted |
| Perennial crops | emission factor 226.8 | **71.8** | Derived: forest stock minus the emission factor |
| Annual crops | emission factor 347.7 | **38.8** | Derived in the same way |
| Fallow land | emission factor 332.1 | **43.1** | Derived in the same way |
| Built-up areas | emission factor 490.1 | **0** | All forest carbon lost |

- Emission-factor standard errors: annual crops 14.1%, perennial crops 31.2%, fallow 11.2%, built-up 4.3%. Biomass uses pan-tropical allometry with tree diameter and height, and root-to-shoot ratios for moist tropical forest.
- The non-forest values are woody biomass measured in sample plots on farmland (trees in fields and cocoa agroforests), not crop biomass. They are far above the IPCC defaults of Section 3.3, are not time-averaged, and should not be used as crop coefficients.
- Cameroon's forest definition (crown cover 10% or more, 3 m, 0.5 ha) excludes mono-specific oil palm, rubber and full-sun cocoa.
- Cameroon submitted its first national forest reference level in January 2026, which is under technical assessment ([submission](https://redd.unfccc.int/media/cmr_nrf_zero_final_20janvier2026_f.pdf)). It was not read here.

<a id="carbon-kenya"></a>

### 4.5 Kenya (forest strata)

Source: Kenya's national forest reference level ([December 2019](https://redd.unfccc.int/files/national_frl_report_for_redd__in_kenya.pdf)), from a pilot inventory of 121 plots (no national inventory exists yet), with plot averages per stratum. Pools are AGB and BGB; root-to-shoot ratios are 0.37 (montane), 0.28 (dryland), 0.20 (coastal and mangrove) and 0.27 (plantation); carbon fraction 0.47.

| Forest stratum | Canopy class | AGB (t dry matter ha⁻¹) | BGB (t dry matter ha⁻¹) | **AGB+BGB C (Mg C ha⁻¹)** |
| --- | --- | --- | --- | --- |
| Montane and western rainforest | Dense (65% or more) | 244.80 | 90.57 | **157.62** |
| Montane and western rainforest | Moderate (40 to 65%) | 58.43 | 21.62 | **37.62** |
| Montane and western rainforest | Open (15 to 40%) | 18.31 | 6.77 | **11.79** |
| Coastal and mangrove | Dense | 94.63 | 18.93 | **53.37** |
| Coastal and mangrove | Moderate | 52.75 | 10.55 | **29.75** |
| Coastal and mangrove | Open | 24.01 | 4.80 | **13.54** |
| Dryland forest | Dense | 42.43 | 11.88 | **25.53** |
| Dryland forest | Moderate | 34.52 | 9.67 | **20.77** |
| Dryland forest | Open | 14.26 | 3.99 | **8.58** |
| Public plantation | Not divided | 324.79 | 87.69 | **193.87** |
| Grassland | Not applicable | IPCC default | IPCC default | **4.09** |
| Cropland, wetland, settlement and other land | Not applicable | 0 | 0 | **0** |

- Non-forest values follow IPCC Tier 1: cropland, wetland and settlement are zero after conversion from forest, and grassland is the tropical dry grassland default (14.99 t CO₂, 4.09 Mg C ha⁻¹), the same default as the dry pasture value in Section 3.3.
- Forest is defined as canopy cover of 15% or more, 0.5 ha and 2 m height. Perennial tree crops such as coffee and tea are not forest.
- The plantation value is a plot mean, not a time average, and is far above other rotational values (for example Brazil's Eucalyptus value of 53.97); treat it with caution.
- Kenya's growth rates for removals (Mg C ha⁻¹ yr⁻¹, IPCC defaults): afforestation under 20 years, montane 6.44, dryland 1.44, coastal 2.82, plantation 5.97; canopy enhancement over 20 years, montane 2.00, dryland 1.08, coastal 0.73.

<a id="carbon-global-anchors"></a>

## 5. Global anchors and other regions

<a id="carbon-forest-biomes"></a>

### 5.1 Forest carbon density by biome

Global forest carbon is 861 ± 66 Pg C: about 44% soil (to 1 m), 42% live biomass, 9% dead wood and 5% litter ([Pan et al., 2011](https://doi.org/10.1126/science.1201609)).

| Biome | Total density (Mg C ha⁻¹) | Share of global forest stock | Pool structure |
| --- | --- | --- | --- |
| Tropical | 242 | about 55% (about 470 Pg C) | 56% biomass, 32% soil |
| Boreal | 239 | about 32% (about 270 Pg C) | 20% biomass, 60% soil |
| Temperate | about 155 | about 14% (about 120 Pg C) | Not compiled |

These cover forests only and include soil to 1 m. Do not apply them to non-forest classes or use them as class coefficients.

<a id="carbon-tropical-split"></a>

### 5.2 Tropical regional split

Tropical forest biomass carbon was 247 Pg C in the early 2000s ([Saatchi et al., 2011](https://pmc.ncbi.nlm.nih.gov/articles/PMC3116381)).

| Tropical region | Share of biomass carbon | Forest area with AGB above 100 Mg ha⁻¹ |
| --- | --- | --- |
| Latin America | 49% | 47% |
| Sub-Saharan Africa | 25% | 27% |
| Southeast Asia | 26% | 56% |

<a id="carbon-other-regions"></a>

### 5.3 Regions without a coefficient set

For these, extract class means from one consistent source, and add soil carbon from a separate source (Section 6).

| Region | Typical classes | Source to use | Special cases |
| --- | --- | --- | --- |
| East Asia | Temperate and plantation forest, cropland | National forest inventories; temperate density of Section 5.1 as a cross-check | Plantation age structure |
| Temperate North America and Europe | Temperate and mixed forest, cropland, grassland | National forest inventories; IPCC 2019 Tier 1 or 2 | Management and harvest history |
| Boreal (Canada, Russia, Nordic) | Needleleaf forest, peatland | Boreal density of Section 5.1; national inventories; soil carbon maps | Soil-dominated stock; deep peat; permafrost; SOC below 1 m |
| Drylands (Australia, Sahel, Central Asia) | Savanna, shrubland, grassland, cropland | Spatial biomass product; global SOC means (Section 6.2) | SOC often exceeds live biomass; fire and grazing |
| Coastal wetlands (all regions) | Mangrove, saltmarsh, seagrass | Donato et al. (2011); Sanderman et al. (2018); Kauffman and Donato (2012) | Sediment depth |
| Rest of tropical Latin America, Africa and Asia (including South Asia) | Forest, plantation, cropland, pasture, agroforestry | National inventories; spatial biomass product; IPCC 2019 Tier 1; Panwar et al. (2022) for Indian agroforestry | Peat in Amazonia and the Congo Basin; agroforestry varies by agro-climatic zone |

- **India, agroforestry (Panwar et al., 2022):** a review reports total biomass carbon of 1.84 to 131 Mg C ha⁻¹ across systems, lowest in agrihorticulture of western and central India and highest in southern coffee agroforests. Total biomass above 200 Mg ha⁻¹ (dry matter) is found in the humid tropics of the south and north-east, and below 50 Mg ha⁻¹ in the Indo-Gangetic plain and western and central India. Vegetation carbon sequestration rates range from 0.23 to 23.55 Mg C ha⁻¹ yr⁻¹ above ground and 0.03 to 5.08 below ground. Choose the agro-climatic zone that matches the study area rather than using the national range. For Tamil Nadu (Nilgiris), a 2025 systematic review reports 38.11 Mg C ha⁻¹ for agro-horticulture, about 32% above conventional agriculture; the pool boundary was not confirmed.

<a id="carbon-global-datasets"></a>

### 5.4 Global datasets

- **CTrees** global land carbon stocks, emissions and removals: annual, 1 km, forest and non-forest, live carbon = AGB+BGB.
- **Harmonized Global Biomass (HGB), 2010:** 300 m above- and below-ground biomass carbon.
- **IPCC 2006 Guidelines, 2013 Wetlands Supplement, 2019 Refinement:** methods and Tier 1 defaults by land category.
- **Sanderman et al. soil carbon maps:** global SOC to 1 m, for the soil module.

Use one spatial product with one legend and year for all classes of a region.

<a id="carbon-global-lookup"></a>

### 5.5 Global lookup aggregation

The app's overview lookup combines the compatible observations documented above with the existing national reference-level values. Each separately reported inventory stratum, forest type, subplot, or treatment contributes one value; a published source mean without underlying observations contributes once. The "references" count is the number of distinct source labels, while "values used" is the number of observations. Neither number is the sample size of the underlying studies.

AGB-only values converted for the lookup generally use BGB = 0.25 × AGB. Exceptions use the Indonesian FRL ratios: BGB = 0.325 × AGB for Khasanah's oil-palm system values and BGB = 0.20 × AGB for agroforestry. These are explicit fallbacks, not study-specific root measurements. A reported range contributes one midpoint only when no mean is available; range endpoints are not treated as independent measurements. Values based on unknown ages, single-age plantations, or non-plot national defaults remain flagged in the lookup and should not be mistaken for rotation-average estimates.

The lookup's **Natural forest** class is grouped to represent closed/high-volume tropical forest rather than every source category named "forest." Cerrado forest physiognomies, deciduous/dry forest strata, and open/dryland canopy strata are grouped with savanna/woodland values; the overview now separates these into Cerrado savanna, Cerrado woodland, African savanna/woodland, and open woodland/dry-forest subgroups where the source records allow. Vietnam's medium/poor-volume and bamboo strata, and Kenya's moderate-canopy montane stratum, are grouped with lower-stock secondary-forest proxies. These are crosswalk decisions for a general lookup; the original sources do not uniformly label those strata as secondary, woodland, or tropical rainforest. Higher-specificity local labels should be matched to the corresponding source class when available.

The minimum retained natural-forest value is 39.5 Mg C ha⁻¹ for Vietnam's limestone forest. This is a specialized tropical forest type with a lower stock, not a non-tropical observation.

Agriculture is retained as a broad fallback (median 22.51, range 1.31 to 125.94; 15 sources and 36 values), but it pools annual crops, paddy, perennial tree crops, oil palm, and agroforestry. Prefer the system-specific groups when the land-cover label permits: annual cropland 4.70 (3 to 16.89; 4 sources, 5 values), paddy/rice 6.00 (1.31 to 12.36; 3 sources, 3 values), perennial tree crops 21.30 (5.4 to 63.74; 2 sources, 4 values), and oil palm 53.04 (8.75 to 92.2; 3 sources, 5 values). The perennial group excludes oil-palm-specific records, but still includes one broad Indonesian estate-crop aggregate that is not an oil-palm-specific coefficient. Agroforestry is separated from generic perennial tree crops. The overview keeps both a pooled agroforestry median and narrower coffee, cacao, and homegarden/mixed-garden groups. The coffee groups each draw on one study and the cacao group on two, so their smaller ranges are system-specific summaries, not evidence of low uncertainty.

The broad **Savanna or woodland** umbrella (median 42.77, range 2 to 151.18; 8 sources, 33 values) spans different regions and physiognomies. The overview offers narrower evidence-based groups: Amazonian savanna 38.60 (14.41 to 77.80; 1 source, 4 values), Cerrado savanna 41.69 (13.63 to 75.42; 1 source, 6 values), Cerrado woodland 78.21 (47.95 to 151.18; 1 source, 11 values), African savanna/woodland 28.80 (2 to 46.30; 2 sources, 5 values), and open woodland/dry forest 23.15 (8.58 to 38.08; 3 sources, 6 values). The Amazonian and Cerrado groups are single-source regional summaries; use them only when the legend identifies those systems, not as globally representative coefficients. Dry shrubland 74.64 (1 source, 1 value) and wet shrubland 19.46 (15 to 23.91; 2 sources, 2 values) are likewise source-defined subgroups with limited coverage.

The former **Non-forest natural** composite is not offered as a default: pooling grassland, shrubland, and savanna/woodland obscures meaningful differences and can count a source class reported as both savanna and grassland more than once. Choose grassland/pasture, dry or wet shrubland where identified, or a savanna/woodland group instead. A generic label such as "non-forest natural" is left unmatched so users must select a more specific class.

For water, wetland, bare-ground, and mining classes, some national zero values are broad "other land" or after-conversion proxies rather than direct measurements of the mapped class. They are retained as low-biomass defaults with that limitation shown in the method notes. Urban tree-plot values, reclaimed-mine values with unclear pool boundaries, and Karuru et al. values with unclear pool boundaries are not used in the lookup.

<a id="carbon-soil-peat"></a>

## 6. Soil, peat and add-on modules

Soil, peat, deadwood and litter are not part of the AGB+BGB values. Add them only when both the before and after classes have the pool.

<a id="carbon-peat-mangrove-agroforestry"></a>

### 6.1 Peat, mangrove and agroforestry total ecosystem carbon

Use for total-stock reporting, replacing the biomass subtotal. For emissions, treat as a separate soil and peat module.

| Ecosystem | Total ecosystem C (Mg C ha⁻¹) | Location | Reference |
| --- | --- | --- | --- |
| Primary peat swamp forest | 1,770 ± 123 | Tanjung Puting, Central Kalimantan | Novita et al. (2021) |
| Secondary peat swamp forest | 533 ± 49 | Tanjung Puting, Central Kalimantan | Novita et al. (2021) |
| Oil palm on peat | 759 ± 87 | Tanjung Puting, Central Kalimantan | Novita et al. (2021) |
| Primary mangrove | 1,063 ± 91 | Indonesia | Arifanti et al. (2022) |
| Mangrove, Java | 587 | Java | Arifanti et al. (2022) |
| Mangrove, Sumatra | 1,319 | Sumatra | Arifanti et al. (2022) |
| Forest / shade coffee / sun coffee (time-averaged; above-ground, roots and soil to 0.3 m) | 262 / 82 / 52 | Sumber Jaya, Lampung | van Noordwijk et al. (2002) |
| Secondary forest / cocoa agroforestry aged 4 to 5 years / older cocoa agroforestry (five IPCC pools) | about 320 / 74 / 120 to 150 | Sulawesi | Land 2020, 9(9), 323 |
| Natural forest / cacao agroforests (above- and below-ground carbon including soil) | 227 to 362 / 82 to 211 | Sulawesi | Cacao carbon and biodiversity study (PLoS ONE) |
| Cacao agroforest / cacao monoculture (probably includes soil) | 134.4 / 104.7 | Polewali Mandar, West Sulawesi | Miharza et al. (2023) |
| Riverine peat swamp forest, mean (range 558 to 1,213) | 894.3 | Tanjung Puting, Central Kalimantan | Murdiyarso et al. (2009) |
| Restored secondary peat swamp forest (93% in peat soil) | 1,752 ± 401 | Central Kalimantan | Mitigation and Adaptation Strategies for Global Change (2018) |
| Soil C in peat under shrub / secondary peat swamp forest (soil only) | 949 ± 56 / 1,126 ± 147 | Central Kalimantan | Murdiyarso et al. (2019) |
| Mangrove, mean of 39 stands (95% range 442 to 1,567) | 1,083 ± 378 | Indonesia | Murdiyarso et al. (2015) |
| Mangrove, 25 forests (Indo-Pacific mean) | 1,023 | Indo-Pacific | Donato et al. (2011) |
| Undisturbed mangrove (182 to 2,730) | 1,087 ± 584 | Indo-Pacific (Indonesia included) | Sasmito et al. (2020) |
| Fringe mangrove / non-silvofishery aquaculture pond | 574 ± 119 / 261 ± 14 | Sawah Luhur, Banten | Frontiers in Ecology and Evolution (2024) |
| Rainforest / jungle rubber / rubber / oil palm (derived: 284 less the reported loss of 116, 159 and 174) | 284 ± 12 / about 168 / about 125 / about 110 | Jambi, Sumatra; above- and below-ground pools including soil to 50 cm | Guillaume et al. (2018) |

- The agroforestry rows come from single studies with different pool boundaries; compare only within a row. In the three most carbon-rich Sulawesi cacao agroforests, the carbon stock was about 60% of natural forest, according to the carbon and biodiversity study above.

<a id="carbon-global-soil"></a>

### 6.2 Global soil organic carbon by land-cover class (0 to 1 m)

Soil only, from [Sanderman et al. (2017)](https://doi.org/10.1073/pnas.1706103114) and the global mangrove soil map. Do not add to regional biomass values unless boundaries match.

| Land-cover class | Mean SOC (Mg C ha⁻¹) | Spatial range |
| --- | --- | --- |
| Evergreen needleleaf forest | 210 | 121 to 346 |
| Evergreen broadleaf forest | 151 | 85 to 271 |
| Deciduous needleleaf forest | 253 | 163 to 412 |
| Deciduous broadleaf forest | 134 | 83 to 223 |
| Mixed forest | 198 | 93 to 343 |
| Closed shrubland | 110 | 39 to 223 |
| Open shrubland | 169 | 49 to 329 |
| Woody savanna | 158 | 82 to 274 |
| Savanna | 112 | 52 to 201 |
| Grassland | 155 | 56 to 289 |
| Permanent wetland | 241 | 114 to 474 |
| Cropland | 127 | 60 to 200 |
| Cropland / natural vegetation mosaic | 136 | 58 to 238 |
| Mangrove forest | 361 | 94 to 628 |

Approximate mapping: evergreen broadleaf forest is closest to humid tropical forest; needleleaf and mixed forest to boreal and cool-temperate regions; savanna, shrubland and grassland to drylands and savannas; cropland spans all regions.

<a id="carbon-soil-change"></a>

### 6.3 Soil carbon change after conversion

A 2024 global synthesis of 5,980 observations reported approximate soil carbon changes of: forest to cropland −24.5%; grassland to cropland −22.7%; cropland to forest +28%; cropland to grassland +33.5%.

Brazilian Cerrado studies show that the direction depends on management:

| Study (depth) | Native Cerrado | Improved pasture or no-till | Degraded pasture or conventional |
| --- | --- | --- | --- |
| Rosendo and Rosa 2012 (0 to 20 cm, Mg C ha⁻¹) | 38.05 | 43.92 (improved pasture) | 34.63 (degraded pasture) |
| Queiroz et al. 2012 (0 to 40 cm, summed here, Mg C ha⁻¹) | 79.56 | 99.41 (pasture) | 91.57 (soybean) |

Tilled soybean and maize lost about 17% of soil carbon (0 to 40 cm) after 26 years, while no-till regained levels like native Cerrado after about 11 to 14 years (Corbeels et al. 2016, as cited in the Cerrado submission).

Asian agroforestry and rubber studies also show a management- and system-dependent direction:

| Study | Result (soil only) |
| --- | --- |
| Sumber Jaya, Lampung (0 to 30 cm; van Noordwijk et al., 2002) | Soil C of 79% (forest remnants), 60% (shade coffee) and 45% (sun coffee) of the value expected for primary forest |
| Sulawesi shaded cacao agroforest vs natural forest (to 250 cm) | 78 vs 134 Mg C ha⁻¹ soil C; biomass fell by about 130 and soil may lose a further 50 Mg C ha⁻¹ |
| Forest to rubber plantation, Xishuangbanna, China (1.2 m, 46 years) | −37.4 ± 4.7 Mg C ha⁻¹ (about −19% of the initial stock), larger than the published above-ground difference (−18 to +8 Mg C ha⁻¹) |
| Rain-fed rice field, Ratchaburi, Thailand (0 to 15 cm; Cha-un et al., 2017) | SOC 6.3 to 14.6 Mg C ha⁻¹ over two years (10.50 in the abandoned field at the start); fallow-rice lost SOC (6.8 at the end), while rice-rice, corn-rice and sorghum-rice maintained it (10.0 to 10.6); the paper cites 20.88 (continuous rice) and 19.35 (corn-rice) for another Thai site |
| Thailand (0 to 30 cm; Bridhikitti, 2017) | Topsoil C (Mg C ha⁻¹): irrigated rice 14.9 to 21.3, sugarcane 11.3 to 13.8, mature rubber 34.2, degraded rain forest 54.6, mixed deciduous forest 77.7 to 136.9 |
| Indian agroforestry (0 to 100 cm) | 10.0 (Ziziphus mauritiana with grass, arid Rajasthan) to 229.5 (multistrata homegardens, Mizoram) Mg C ha⁻¹; Panwar et al. report 12.26 to 170.43 across zones |

<a id="carbon-notes"></a>

## 7. Notes and limitations

- **Derived values** (calculated here, not published): DRC cover-type carbon, Congo plantation values, the time-averaging and BGB of perennial crops, the AGB and BGB split of pasture, and the oil palm cross-check.
- **IPCC defaults** are from the 2003 Good Practice Guidance, with an error of ±75%. The 2006 Guidelines and 2019 Refinement may differ; check before reporting. Annual crop values are one-year peaks, not time averages.
- **Read from excerpts only:** Pan et al. (2011) and Saatchi et al. (2011). The Amazonia range (about 74 to 275) is the lowest and highest numbers in a table whose headings did not extract cleanly. Confirm these against the originals.
- **Pool footing differs slightly:** Amazonia values include a small litter share; Cerrado and other values do not. Carbon fractions of 0.47 and 0.49 differ by about 4%.
- **Peat and mangrove totals** (Novita et al.; Arifanti et al.) and the Karuru et al. pool boundaries should be confirmed against the papers.
- **Single-age stand values** (including Katingan Hulu and some Eucalyptus and oil-palm observations) are not time-averaged. Where shown in the global lookup, they are flagged as standing observations and must not be interpreted as rotational coefficients.
- **Peru coffee agroforestry (2024):** the reported system means come from one plot per cover and one measurement period; they are cross-checks only, not time-averaged defaults.
- **Asian agroforestry cross-checks (Sections 2.1 to 2.4, 5.3, 6.1, 6.3):** single studies or reviews, not national coefficients. Only the Kulawi and Sulawesi cacao values are on the AGB+BGB basis; AGB-only values are converted with a BGB ratio of 0.20 taken from the Indonesian FRL, which is a derived placeholder. West Java literature values and the Polewali Mandar, Nilgiris and Bali values have pool boundaries still to be confirmed. The Roshetko 13-year stock (35.3 against 59) needs checking.
- **Class reference counts (Section 2.1):** every Indonesian class now has at least three sources in this document except secondary mangrove (one Indonesian stock value) and paddy field (now three rice-specific values, one of them derived; see the paddy note). Other regions' class sets are still single national sources; the harmonised classes in Section 2.1 are supported by other regions' values where listed. Several new sources give AGB only, or biomass with the carbon fraction not stated, and carry flags in the tables.
- **Bridhikitti (2017):** only the abstract was read (the PDF could not be opened). Values are above-ground biomass carbon; site, stand age, carbon fraction and number of plots were not checked. Verify against the full paper before use.
- **Cha-un et al. (2017):** the paper is about greenhouse gas emissions and soil carbon, not biomass stocks. The rice and corn living-biomass values are derived here from its residue masses, carbon fractions, yields and root-residue carbon, and are one-season peaks from one site over two years (the first dry-season crops failed in drought). The straw carbon in the paper's soil carbon budget table is about 40% of the straw mass times the carbon fraction for rice, so the derived above-ground range is wide.
- **Malik et al. (2024):** only the abstract and related papers by the same group could be read; the full text was not available, so its per-class carbon densities (forest, shrub, paddy field, dryland, mixed garden, built-up, bare land) are not in this document. The same group's earlier Rancakalong paper (Malik et al., 2023) supplies the mixed garden density. The 2024 paper is indexed as Global Journal of Environmental Science and Management 10(1) with DOI 10.22034/gjesm.2024.01.16; a thesis cites pages 1 to 22, not 245 to 266, so check the page range. Its values are above-ground carbon extrapolated from NDVI, not AGB+BGB.
- **Scale:** national reference values suit national or regional screening; local field data are better for site-level estimates.
- References marked "to be completed" lack full citation details.

* **Thailand, Vietnam and the Philippines:** all values come from national reference-level submissions (AGB and BGB only, carbon fraction 0.47). Forest definitions differ: Thailand excludes tree crops and exotic plantations, Vietnam counts rubber as planted forest, and the Philippines includes forestry plantations, bamboo and palm. Check the crosswalk to your legend.
* **Philippines:** the submission says BGB averages 37% of AGB, yet its root-to-shoot ratios are 0.21 to 0.32; confirm which is intended. Time-averaged non-forest values are derived here.
* **Vietnam:** the 2010 limestone value is the same in all regions and there is no mangrove value in the retrieved tables. Thai allometric equations underestimated biomass by about 14% in a 60-tree check.

- **Tanzania, Cameroon and Kenya:** values come from national sources on different footings. Tanzania gives plot means by cover class (carbon fraction 0.47, deadwood separate). Cameroon's non-forest values are derived from emission factors and include trees on farmland. Kenya's strata come from a 121-plot pilot inventory. The Kenyan plantation value (193.87) and Cameroon's crop-related values are not time-averaged and should not be used as rotational coefficients.
- **Cameroon:** values are the southern humid zone only. The 2026 national submission was not read.

* **Peru:** values are living trees only in four Amazon eco-zones, from a 2016 submission; the later 2021 densities were not read. The stated uncertainties do not match the published confidence intervals, and the hydromorphic zone has only 13 plots.

<a id="carbon-references"></a>

## 8. References

1. Government of Indonesia. (2022). *Second Forest Reference Level.* UNFCCC submission. https://redd.unfccc.int/media/2nd\_frl\_indonesia\_final\_submit.pdf
2. Khasanah, N., van Noordwijk, M., & Ningsih, H. (2015). Aboveground carbon stocks in oil palm plantations and the threshold for carbon-neutral vegetation conversion on mineral soils. *Cogent Environmental Science.* (DOI to be completed.)
3. Novita, N., et al. (2021). Carbon stocks from peat swamp forest and oil palm plantation in Central Kalimantan, Indonesia. (DOI to be completed.)
4. Arifanti, V. B., et al. (2022). Contributions of mangrove conservation and restoration to climate change mitigation in Indonesia. *Global Change Biology.* (DOI to be completed.)
5. Karuru, S. S., Rasyid, B., & Millang, S. (2021). Carbon stock estimation on some land cover: secondary forest, agroforestry, palm oil plantation and paddy fields. *IOP Conference Series: Earth and Environmental Science, 637,* 012056. https://doi.org/10.1088/1755-1315/637/1/012056
6. Above Ground Carbon Stock across Different Land Use Types in Central Kalimantan, Indonesia: First Step Toward REDD Implementation. (Katingan Hulu study; citation details to be completed.)
7. van Noordwijk, M., et al. (2012). Recommendations on the design of national monitoring systems relating the costs of monitoring to the expected benefits of higher quality of data. ICRAF report.
8. World Bank. *Opportunities for REDD+ in Indonesia:* time-averaged carbon stock of selected land-use systems.
9. Federative Republic of Brazil. (2018). *Forest Reference Emission Level for the Amazonia biome.* https://redd.unfccc.int/media/2018\_frel\_submission\_brazil.pdf
10. Federative Republic of Brazil. (2017). *Forest Reference Emission Level for the Cerrado biome.* https://redd.unfccc.int/media/frelcerrado\_en\_20170629\_br\_v.2.pdf
11. Ometto, J. P., et al. (2014). Amazon forest biomass density maps: tackling the uncertainty in carbon emission estimates. *Climatic Change, 124,* 545 to 560. (DOI to be completed.)
12. Sanquetta, C. R., et al. (2018). Dynamics of carbon and CO₂ removals by Brazilian forest plantations during 1990 to 2016. *Carbon Balance and Management, 13,* 20. https://doi.org/10.1186/s13021-018-0106-4
13. Xu, L., et al. (2017). Spatial distribution of carbon stored in forests of the Democratic Republic of Congo. *Scientific Reports, 7,* 15030. https://doi.org/10.1038/s41598-017-15050-z
14. UNFCCC. (2018). *Report of the technical assessment of the proposed forest reference emission level of the Democratic Republic of the Congo.* https://unfccc.int/sites/default/files/resource/tar2018\_COD.pdf
15. Safou-Matondo, R., Deleporte, P., Laclau, J.-P., & Bouillet, J.-P. (2005). Hybrid and clonal variability of nutrient content and nutrient use efficiency in Eucalyptus stands in Congo. *Forest Ecology and Management.* https://www.sidalc.net/search/Record/dig-cirad-fr-527544 (volume and pages to be completed)
16. Levillain, J., et al. (2011). Root biomass sampling in a 6-year-old Eucalyptus plantation in Congo. *Annals of Botany.* https://pmc.ncbi.nlm.nih.gov/articles/PMC3119613/ (title and authors to be confirmed)
17. Pan, Y., et al. (2011). A large and persistent carbon sink in the world's forests. *Science, 333,* 988 to 993. https://doi.org/10.1126/science.1201609
18. Saatchi, S. S., et al. (2011). Benchmark map of forest carbon stocks in tropical regions across three continents. *PNAS, 108*(24), 9899 to 9904. https://pmc.ncbi.nlm.nih.gov/articles/PMC3116381
19. Sanderman, J., Hengl, T., & Fiske, G. J. (2017). Soil carbon debt of 12,000 years of human land use. *PNAS, 114*(36), 9575 to 9580. https://doi.org/10.1073/pnas.1706103114
20. Sanderman, J., et al. (2018). A global map of mangrove forest soil carbon at 30 m spatial resolution. *Environmental Research Letters.* (DOI to be completed.)
21. Donato, D. C., et al. (2011). Mangroves among the most carbon-rich forests in the tropics. *Nature Geoscience, 4,* 293 to 297. https://doi.org/10.1038/ngeo1123
22. Land Use Change Alters Soil Organic Carbon: Constrained Global Patterns and Predictors. (2024). *Earth's Future.* https://doi.org/10.1029/2023EF004254
23. IPCC. (2003). *Good Practice Guidance for Land Use, Land-Use Change and Forestry,* Chapter 3, Sections 3.3 and 3.4. https://www.ipcc-nggip.iges.or.jp/public/gpglulucf/gpglulucf\_files/Chp3/Chp3\_3\_Cropland.pdf and https://www.ipcc-nggip.iges.or.jp/public/gpglulucf/gpglulucf\_files/Chp3/Chp3\_4\_Grassland.pdf
24. IPCC. (2006). *2006 Guidelines for National Greenhouse Gas Inventories, Volume 4;* (2013) *Wetlands Supplement;* (2019) *Refinement to the 2006 Guidelines.* https://www.ipcc-nggip.iges.or.jp/
25. Kauffman, J. B., & Donato, D. C. (2012). *Protocols for the measurement, monitoring and reporting of structure, biomass and carbon stocks in mangrove forests.* CIFOR.
26. CTrees. *Global land carbon stocks, emissions, and removals dataset.* https://ctrees.org/data/datasets/global-land-carbon-stocks-emissions-removals
27. Harmonized Global Biomass (HGB) for 2010. Global 300 m biomass carbon dataset.
28. Harja, D., Dewi, S., Heryawan, F. X., & van Noordwijk, M. (2011). *Forest carbon-stock estimates based on National Forest Inventory data.* ALLREDDI Brief 02. Bogor, Indonesia: World Agroforestry Centre (ICRAF) Southeast Asia Program. https://www.researchgate.net/publication/301614673
29. Government of Thailand. (2021). *Thailand's Forest Reference Emission Level and Forest Reference Level for REDD+ under the UNFCCC* (modified submission, July 2021). https://redd.unfccc.int/files/modified\_thailand\_rl\_july2021.pdf
30. Ministry of Agriculture and Rural Development, Viet Nam. (2020). *Technical Annex on REDD+ according to Decision 14/CP.19: results 2014 to 2018.* https://unfccc.int/sites/default/files/resource/Viet%20Nam\_Technical%20Annex%20on%20REDD%20.pdf
31. Republic of the Philippines, Forest Management Bureau. (2022). *Philippines' Forest Reference Level submission to the UNFCCC.* https://redd.unfccc.int/files/philippine\_frl\_document\_final\_6dec2022.pdf
32. Mauya, E. W., Mugasha, W. A., Njana, M. A., Zahabu, E., & Malimbwi, R. (2019). Carbon stocks for different land cover types in Mainland Tanzania. *Carbon Balance and Management, 14,* 4. https://doi.org/10.1186/s13021-019-0120-1
33. United Republic of Tanzania. (2017). *Tanzania's Forest Reference Emission Level submission to the UNFCCC.* https://redd.unfccc.int/files/2017\_submission\_frel\_tanzania.pdf
34. Pirker, J., Mosnier, A., Nana, T., Dees, M., Momo, A., Muys, B., Kraxner, F., & Siwe, R. (2019). Determining a carbon reference level for a high-forest-low-deforestation country. *Forests, 10*(12), 1095. https://doi.org/10.3390/f10121095
35. Republic of Cameroon. (2026). *Forest Reference Level submission* (in French; not read). https://redd.unfccc.int/media/cmr\_nrf\_zero\_final\_20janvier2026\_f.pdf
36. Republic of Kenya, Ministry of Environment and Forestry. (2019). *The National Forest Reference Level for REDD+ Implementation.* https://redd.unfccc.int/files/national\_frl\_report\_for\_redd\_\_in\_kenya.pdf

37) Republic of Peru. (2016). *Peru's submission of a Forest Reference Emission Level for reducing emissions from deforestation in the Peruvian Amazon* (modified). https://redd.unfccc.int/media/frel\_\_submission\_peru\_modified.pdf
38) UNFCCC. (2021). *Report on the technical assessment of the proposed forest reference emission level of Peru submitted in 2021.* https://unfccc.int/sites/default/files/resource/tar2021\_PER\_0.pdf
39) Vallejos-Torres, G., et al. (2024). Carbon reserves in coffee agroforestry in the Peruvian Amazon. *Frontiers in Plant Science, 15,* 1410418. https://doi.org/10.3389/fpls.2024.1410418
40) Marín, C. (2024). *Datos-final.xlsx* [Dataset]. Figshare. https://doi.org/10.6084/m9.figshare.27897243.v1
41) Niether, W., Jacobi, J., Blaser, W. J., Andres, C., & Armengot, L. (2020). Cocoa agroforestry systems versus monocultures: a multi-dimensional meta-analysis. *Environmental Research Letters, 15*(10), 104085. https://doi.org/10.1088/1748-9326/abb053
42) Abou Rajab, Y., et al. (2016). Cacao cultivation under diverse shade tree cover allows high carbon storage and sequestration without yield losses. *PLoS ONE, 11*(2), e0149949. https://doi.org/10.1371/journal.pone.0149949 (authors to be confirmed)
43) Sulawesi cacao agroforest versus natural forest, biomass and soil carbon pools (case study, 6 plots). University of Auckland ResearchSpace. https://researchspace.auckland.ac.nz/handle/2292/23207 (authors and citation to be completed)
44) Carbon storage in biomass of rustic and polyculture agroforestry in Bali, Indonesia. *Land, 14*(2), 344. https://mdpi.com/2073-445X/14/2/344 (authors to be completed)
45) Aboveground biomass and carbon stock of tree and pole vegetation in agroforestry, rubber forest and pine forest, Ngargoyoso, Karanganyar. *Biodiversitas.* https://www.smujo.id/cbd/article/download/22574/8734/1175798 (authors and volume to be completed)
46) Roshetko, J. M., Delaney, M., Hairiah, K., & Purnomosidhi, P. (2002). Carbon stocks in Indonesian homegarden systems: can smallholder systems be targeted for increased carbon storage? *American Journal of Alternative Agriculture, 17,* 138 to 148.
47) Brakas, S. G., & Aune, J. B. (2011). Biomass and carbon accumulation in land use systems of Claveria, the Philippines. In B. Kumar & P. Nair (Eds.), *Carbon Sequestration Potential of Agroforestry Systems* (Advances in Agroforestry, vol. 8). Springer. https://link.springer.com/chapter/10.1007/978-94-007-1630-8_9
48) Mulia, R., Nguyen, P. M., Pham, V. T., & Dinh, H. T. (2018). *Potential mitigation contribution from agroforestry to Viet Nam's NDC.* Hanoi: World Agroforestry Centre (ICRAF). https://samples.ccafs.cgiar.org/?p=2608
49) Carbon sequestration potential of agroforestry systems in degraded landscapes in West Java, Indonesia. (2021). *Forests, 12*(6), 714. https://doi.org/10.3390/f12060714 (authors to be completed)
50) Miharza, T., Wijayanto, N., Roshetko, J. M., & Siregar, I. Z. (2023). Carbon stocks and footprints of smallholder cacao systems in Polewali Mandar, West Sulawesi. *Frontiers in Environmental Science, 11,* 680984. https://doi.org/10.3389/fenvs.2023.680984
51) Panwar, P., et al. (2022). Biomass production and carbon sequestration potential of different agroforestry systems in India: a critical review. *Forests, 13*(8), 1274. https://mdpi.com/1999-4907/13/8/1274 (author list to be completed)
52) A systematic review on quantifying carbon sequestration potential in the North Western Ghats of Tamil Nadu. (2025). *Frontiers in Forests and Global Change.* https://doi.org/10.3389/ffgc.2025.1679982 (authors to be completed)
53) Agroforestry systems in India, carbon sequestration potential (book chapter). Springer, 2021. https://link.springer.com/10.1007/978-3-030-80060-4_15 (authors and title to be completed)
54) Uncertainty in below-ground carbon biomass for major land covers in Southeast Asia. (Manuscript, 2013). University of Edinburgh. https://www.pure.ed.ac.uk/ws/files/16641413/manuscript_18_sept2013.pdf (authors and journal to be completed)
55) van Noordwijk, M., et al. (2002). Carbon stock assessment for a forest-to-coffee conversion landscape in Sumber-Jaya (Lampung, Indonesia): from allometric equations to land use change analysis. *Science in China (Series C), 45* (Supp.). (author list to be confirmed)
56) Soil organic matter, mitigation of and adaptation to climate change in cocoa-based agroforestry systems. (2020). *Land, 9*(9), 323. https://www.mdpi.com/2073-445X/9/9/323 (authors to be completed)
57) Can joint carbon and biodiversity management in tropical agroforestry landscapes be optimized? *PLoS ONE.* https://www.ncbi.nlm.nih.gov/pmc/articles/PMC3471943/ (authors and year to be completed)
58) Tongkaemkaew, U., et al. Synergistic carbon-biodiversity gains in diversified rubber agroforestry systems, southern Thailand. *Thaksin University Journal.* https://ph02.tci-thaijo.org/index.php/tsujournal/article/view/261871 (full citation to be completed)
59) Age-based biomass carbon estimation and soil carbon assessment in rubber plantations integrating geospatial technologies and IPCC Tier 1 to 2 guidelines (Rayong, Thailand). *Forests, 16*(11), 1652. https://www.mdpi.com/1999-4907/16/11/1652 (authors to be completed)
60) Forest-to-rubber plantation conversion and soil carbon stocks in Xishuangbanna, Yunnan, China. *PLoS ONE.* https://pmc.ncbi.nlm.nih.gov/articles/PMC3716606 (authors and year to be completed)
61) Ferraz, A., et al. (2018). Carbon storage potential in degraded forests of Kalimantan, Indonesia. *Environmental Research Letters.* https://edepot.wur.nl/464430 (authors, volume and DOI to be confirmed)
62) Time-series maps of aboveground carbon stocks in the forests of central Sumatra. (2015). *Carbon Balance and Management, 10,* 23. https://doi.org/10.1186/s13021-015-0034-5 (authors to be completed)
63) Mansur, M., & Brearley, F. Q. (2023). Biomass and floristics of a secondary forest in West Kalimantan, Indonesia. *Tropics, 32*(2), 85 to 93. https://www.jstage.jst.go.jp/article/tropics/32/2/32_MS22-09/_article/-char/en
64) Carbon stocks and emissions from degradation and conversion of tropical peat swamp forests in West Kalimantan, Indonesia (Pematang Gadung peat dome, Ketapang). CIFOR-ICRAF. https://cifor-icraf.org/knowledge/publication/5004 (authors and year to be completed)
65) The dynamics of vegetation structure, composition and carbon stock in peatland ecosystem of old secondary forest in Riau and South Sumatra provinces. (2024). *Land, 13*(5), 663. https://mdpi.com/2073-445X/13/5/663/xml (authors to be completed)
66) Murdiyarso, D., Purbopuspito, J., Kauffman, J. B., Warren, M. W., Sasmito, S. D., Donato, D. C., Manuri, S., Krisnawati, H., Taberina, S., & Kurnianto, S. (2015). The potential of Indonesian mangrove forests for global climate change mitigation. *Nature Climate Change, 5,* 1089 to 1092. https://cifor-icraf.org/publications/pdf_files/articles/AMurdiyarso1501.pdf (journal details to be confirmed)
67) Murdiyarso, D., Donato, D., Kauffman, J. B., Kurnianto, S., Stidham, M., & Kanninen, M. (2009). *Carbon storage in mangrove and peatland ecosystems: a preliminary account from plots in Indonesia.* CIFOR Working Paper 48. https://cifor-icraf.org/publications/pdf_files/WPapers/WP48Murdiyarso.pdf
68) Sasmito, S. D., et al. (2020). Mangrove blue carbon stocks and dynamics are controlled by hydrogeomorphic settings and land-use change. *Global Change Biology.* https://researchonline.jcu.edu.au/83106/7/83106.pdf (title, authors and year to be confirmed)
69) Carbon stocks and greenhouse gas effluxes after mangrove conversion to aquaculture ponds in Sawah Luhur, Banten. (2024). *Frontiers in Ecology and Evolution.* https://frontiersin.org/articles/10.3389/fevo.2024.1340531/full (authors and title to be completed)
70) Malik, A., Sideng, U., & Jaelani. Biomass carbon stock assessment of mangrove ecosystem in Pannikiang Island, South Sulawesi, Indonesia. *Indonesian Journal of Geography.* https://journal.ugm.ac.id/ijg/article/download/46989/pdf (year to be completed)
71) Biomass of Acacia mangium, Pinus merkusii and Swietenia macrophylla plantation forests (above- and below-ground). Waseda University repository, record 23737. https://waseda.repo.nii.ac.jp/record/23737/files/105.pdf (authors, title and site to be completed)
72) Latifah, S., & Sulistiyono, N. (2013). Carbon sequestration potential in aboveground biomass of hybrid Eucalyptus plantation forest. *Jurnal Manajemen Hutan Tropika, 19*(1), 54 to 62. https://doi.org/10.7226/jtfm.19.1.54
73) Wirabuana, P. Y. A. P., Sadono, R., Juniarso, S., & Idris, F. Interaction of fertilization and weed control influences on growth, biomass, and carbon in Eucalyptus hybrid (E. pellita × E. brassiana). *Jurnal Manajemen Hutan Tropika.* https://journal.ipb.ac.id/jmht/article/view/29758 (year to be completed)
74) Masnang, A., et al. (2023). Teak agroforestry and monoculture land types, soil water-holding capacity and organic carbon. *Journal of Sustainability Science and Management, 18*(7). https://jssm.umt.edu.my/wp-content/uploads/2024/01/1-JSSM-Volume-18-Number-7-July-2023-FINAL.pdf (title and author list to be confirmed)
75) Albizia plantation, rain-fed cropping and soil carbon in an upland Java catchment. *Bois et Forêts des Tropiques.* https://revues.cirad.fr/index.php/BFT/article/view/20251/20010 (authors, title and year to be completed)
76) Hairiah, K., et al. Carbon stock assessment for a forest-to-coffee conversion landscape in Malang (East Java) and Sumber-Jaya (Lampung, Indonesia). ICRAF Southeast Asia. https://cifor-icraf.org/publications/sea/Publications/files/paper/PP0157-05.pdf (authors and year to be confirmed)
77) The vegetation composition and carbon stock of old shrub typology to support the rehabilitation program in Sumatra and Kalimantan islands, Indonesia. (2023). *Sustainability, 15*(2), 1389. https://www.mdpi.com/2071-1050/15/2/1389 (authors to be completed)
78) Syahrinudin, Denich, M., Becker, M., Hartati, W., & Vlek, P. L. G. (2020). Biomass and carbon distribution on Imperata cylindrica grasslands. *Biodiversitas, 21*(1), 74 to 79. https://doi.org/10.13057/biodiv/d210111
79) Thokchom, A., & Yadava, P. S. (2016). Carbon dynamics in an Imperata grassland in Northeast India. *Tropical Grasslands-Forrajes Tropicales, 4,* 19 to 28. https://doi.org/10.17138/TGFT(4)19-28
80) Environmental and sustainability issues of Indonesian agriculture (steepland, peatland, plantation). https://media.neliti.com/media/publications/123113-EN-environmental-and-sustainability-issues.pdf (authors, journal and year to be completed)
81) Tree species diversity and carbon storage potential across urban green open spaces in Yogyakarta, Indonesia. (2026). *BIO Web of Conferences, 242,* 01012. https://doi.org/10.1051/bioconf/202624201012 (authors to be completed)
82) Muslih, A. M., Nisa, A., Sugianto, Arlita, T., & Subhan. (2022). The role of urban forests as carbon sink: a case study in the urban forest of Banda Aceh, Indonesia. *Jurnal Sylva Lestari.* https://doaj.org/article/17729b09667d4fe98579c0f450a8614b (volume to be completed)
83) Estimating vegetation density changes, tree diversity, and carbon stock in Eduforest, Bekasi Regency, West Java, Indonesia. https://journal.ipb.ac.id/konservasi/article/download/56405/31583/367002 (authors, journal and year to be completed)
84) Carbon stock distribution in an institutional urban forest, East Java (68 trees, 0.8 ha). *Prisma Sains.* https://e-journal.undikma.ac.id/index.php/prismasains/article/download/21087/10388/85960 (authors and year to be completed)
85) Carbon-stock estimation in three types of coal post-mining reclamation at East Kutai Regency, East Kalimantan. (2021). *Jurnal Penelitian Kehutanan Wallacea, 10*(2), 189 to 197. https://doi.org/10.18330/jwallacea.2021.vol10iss2pp189-197 (authors to be completed)
86) Vegetation diversity and carbon stock in gold mining reclamation area in Pongkor, West Java, Indonesia. (2025). *Biodiversitas, 26*(10), 4932 to 4945. https://doi.org/10.13057/biodiv/d261009 (authors to be completed)
87) Carbon sequestration dynamics on reclaimed land: a coupled ecological-economic assessment in Indonesia (PT Inti Bara Perdana, Bengkulu). *Acta Fytotechnica et Zootechnica.* https://afz.fapz.uniag.sk/journal/article/view/782 (authors and year to be completed)
88) Guillaume, T., et al. (2018). Carbon costs and benefits of Indonesian rainforest conversion to plantations. *Nature Communications, 9.* https://doi.org/10.1038/s41467-018-04755-y (author list and article number to be confirmed)
89) Murdiyarso, D., Saragi-Sasmito, M. F., & Rustini, A. (2019). Greenhouse gas emissions in restored secondary tropical peat swamp forests. *Mitigation and Adaptation Strategies for Global Change, 24*(4), 507 to 520. https://doi.org/10.1007/s11027-017-9776-6
90) Carbon stocks, emissions, and aboveground productivity in restored secondary tropical peat swamp forests. (2018). *Mitigation and Adaptation Strategies for Global Change.* https://doi.org/10.1007/s11027-018-9793-0 (authors to be completed)
91) Bridhikitti, A. (2017). Soil and biomass carbon stocks in forest and agricultural lands in tropical climates. *Songklanakarin Journal of Science and Technology, 39*(6), 697 to 707. https://doi.org/10.14456/sjst-psu.2017.85
92) Cha-un, N., Chidthaisong, A., Yagi, K., Sudo, S., & Towprayoon, S. (2017). Greenhouse gas emissions, soil carbon sequestration and crop yields in a rain-fed rice field with crop rotation management. *Agriculture, Ecosystems and Environment, 237,* 109 to 120. https://doi.org/10.1016/j.agee.2016.12.025
93) Malik, A. D., Arief, M. C. W., Withaningsih, S., & Parikesit, P. (2024). Modeling regional aboveground carbon stock dynamics affected by land use and land cover changes. *Global Journal of Environmental Science and Management, 10*(1). https://doi.org/10.22034/gjesm.2024.01.16 (page range to be confirmed)
94) Malik, A. D., Nasrudin, A., Parikesit, & Withaningsih, S. (2023). Vegetation stands biomass and carbon stock estimation using NDVI - Landsat 8 imagery in mixed garden of Rancakalong, Sumedang, Indonesia. *IOP Conference Series: Earth and Environmental Science, 1211,* 012015. https://doi.org/10.1088/1755-1315/1211/1/012015
95) Malik, A. D., Dewa, K. Y. Z. Z., Parikesit, P., Withaningsih, S., & Wingit, R. (2020). Potentials of carbon stored in plant biomass at little farmers grassland Cisarua, West Bandung Regency. *Biosaintifika, 12*(1), 111 to 118. https://journal.unnes.ac.id/nju/biosaintifika/article/download/23111/10283 (grassland values not retrieved)
