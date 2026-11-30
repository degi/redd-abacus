---
layout: page
title: Mineral Soil GHG Flux Factors
permalink: /ref/mineral-soil-ghg-flux-factors/
---

# Mineral Soil GHG Flux Factors

Nov 20, 2026

Reference table of greenhouse gas flux factors for mineral (non-peat) soils by land cover and region, a supplement for the REDD-Abacus emission calculator. Values come from the IPCC 2019 Refinement and field syntheses, with conversions to Mg CO₂-eq ha⁻¹ yr⁻¹ where stated.

## Contents

1. [Soil carbon](#soil-carbon)
2. [Nitrous oxide from nitrogen inputs](#nitrous-oxide-from-nitrogen-inputs)
3. [Methane from flooded rice](#methane-from-flooded-rice)
4. [Field and synthesis studies](#field-and-synthesis-studies)
5. [Notes and assumptions](#notes-and-assumptions)
6. [Sources](#sources)

## Soil carbon

Carbon lost from the top 30 cm after native cover becomes cropland, from IPCC 2019 Refinement reference stocks (Table 2.3) and stock change factors (Table 5.5). Mg CO₂ ha⁻¹ yr⁻¹ is the 20-year mean (our conversion, see notes); positive means emission.

| Climate zone | Reference stock (t C ha⁻¹) | FLU, long-term cultivated | Mg CO₂ ha⁻¹ yr⁻¹ |
| --- | --- | --- | --- |
| Cool temperate moist | 81 | 0.70 | 4.5 |
| Cool temperate dry | 43 | 0.77 | 1.8 |
| Warm temperate moist | 64 | 0.69 | 3.6 |
| Warm temperate dry | 24 | 0.76 | 1.1 |
| Tropical wet | 60 | 0.83 | 1.9 |
| Tropical moist | 40 | 0.83 | 1.2 |
| Tropical dry | 21 | 0.92 | 0.3 |
| Tropical moist, paddy rice | 40 | 1.35 | −2.6 (net gain) |

IPCC stock change factors (Table 5.5), multiplied with the reference stock over 20 years:

| Factor | Class | Value (uncertainty) |
| --- | --- | --- |
| Land use, long-term cultivated | Cool temperate and boreal, dry / moist | 0.77 (±14%) / 0.70 (±12%) |
| Land use, long-term cultivated | Warm temperate, dry / moist | 0.76 (±12%) / 0.69 (±16%) |
| Land use, long-term cultivated | Tropical, dry / moist or wet | 0.92 (±13%) / 0.83 (±11%) |
| Land use, paddy rice | All zones | 1.35 (±4%) |
| Land use, perennial or tree crops | Temperate and boreal / tropical | 0.72 (±22%) / 1.01 (±25%) |
| Tillage (FMG), no-till | Cool temperate moist / tropical moist or wet | 1.09 (±4%) / 1.10 (±5%) |
| Tillage (FMG), reduced | Cool temperate dry / tropical moist or wet | 0.98 (±5%) / 1.04 (±7%) |
| Input (FI), high with manure | Dry / moist or wet | 1.37 (±12%) / 1.44 (±13%) |
| Input (FI), high without manure | Dry / moist or wet | 1.04 (±13%) / 1.11 (±10%) |
| Input (FI), low | Temperate and boreal, dry | 0.95 (±13%) |

Perennial crop biomass (Table 5.3); growth removes CO₂:

| Crop | Maximum stock (t C ha⁻¹) | Growth (t C ha⁻¹ yr⁻¹) | Removal (Mg CO₂ ha⁻¹ yr⁻¹) |
| --- | --- | --- | --- |
| Oil palm | 60.0 (±41%) | 2.4 (±41%) | 8.8 |
| Rubber | 80.2 (±15%) | 3.0 (±13%) | 11.0 |
| Short rotation coppice | 12.69 (±40%) | 3.2 (±40%) | 11.7 |
| Tea | 20.7 (±50%) | 0.7 (±25%) | 2.6 |

Temperate land-use change, Poeplau et al. (2011) response functions:

| Transition | SOC change | Time to new equilibrium |
| --- | --- | --- |
| Forest to cropland | −32 ± 20% | 23 years |
| Grassland to cropland | −36 ± 5% | 17 years |
| Cropland to grassland | +128 ± 23% | not reached in 120 years |
| Cropland to forest | +116 ± 54% | not reached in 120 years |
| Grassland to forest | no sink; about 75% of observations show losses | not stated |

## Nitrous oxide from nitrogen inputs

Direct N₂O from nitrogen applied to soil, IPCC 2019 Refinement Table 11.1. The last column assumes 100 kg N ha⁻¹ yr⁻¹, which is illustrative, not an IPCC default.

| Nitrogen input | EF1 (kg N₂O-N per kg N), 95% range | kg CO₂-eq per kg N | Mg CO₂-eq ha⁻¹ yr⁻¹ at 100 kg N |
| --- | --- | --- | --- |
| All inputs (aggregated) | 0.010 (0.002 to 0.018) | 4.2 | 0.42 |
| Synthetic fertiliser, wet climates | 0.016 (0.013 to 0.019) | 6.7 | 0.67 |
| Organic fertiliser, wet climates | 0.006 (0.001 to 0.011) | 2.5 | 0.25 |
| All inputs, dry climates | 0.005 (0.000 to 0.011) | 2.1 | 0.21 |
| Flooded rice | 0.004 (0.000 to 0.029) | 1.7 | 0.17 |

The wet and dry climate values match Hergoualc'h et al. (2021), who compiled 848 field observations and report 0.014 (0.011 to 0.017) for all inputs in wet climates. The 2006 default was 0.01 (0.003 to 0.03). Annual crops average 0.014 against 0.009 for perennial systems, and fine-textured soils 0.023 against 0.010 for medium and coarse soils.

Indirect N₂O and animal deposition (Tables 11.1 and 11.3):

| Factor | Value (95% range) |
| --- | --- |
| EF3, urine and dung of cattle, poultry and pigs | 0.004 (0.000 to 0.014) |
| EF3, urine and dung of sheep and other animals | 0.003 (0.000 to 0.010) |
| EF4, volatilisation and redeposition | 0.010 (0.002 to 0.018) |
| EF5, leaching and runoff | 0.011 (0.000 to 0.020) |
| FracGASF, synthetic fertiliser | 0.11 (0.02 to 0.33); urea 0.15 |
| FracLEACH-(H), wet climates | 0.24 (0.01 to 0.73) |

Indirect N₂O adds roughly 1.6 kg CO₂-eq per kg N where leaching occurs (our arithmetic with the aggregated EF4 and EF5); the leaching term is zero by default in dry climates.

## Methane from flooded rice

IPCC 2019 Refinement Tables 5.11 to 5.14. Emission = baseline × water-regime factor × pre-season factor × organic amendment term × days of cultivation. Mg CO₂-eq values assume a 100-day season, continuous flooding and no amendments.

| Region | Baseline EFc (kg CH₄ ha⁻¹ day⁻¹), range | Mg CO₂-eq ha⁻¹ per crop |
| --- | --- | --- |
| Africa and world | 1.19 (0.80 to 1.76) | 3.3 |
| Southeast Asia | 1.22 (0.83 to 1.81) | 3.4 |
| East Asia | 1.32 (0.89 to 1.96) | 3.7 |
| South Asia | 0.85 (0.58 to 1.26) | 2.4 |
| Europe | 1.56 (1.06 to 2.31) | 4.4 |
| North America | 0.65 (0.44 to 0.96) | 1.8 |
| South America | 1.27 (0.86 to 1.88) | 3.6 |

Water regime during cultivation (SFw), with the world baseline:

| Water regime | SFw (range) | Mg CO₂-eq ha⁻¹ per crop |
| --- | --- | --- |
| Continuously flooded | 1.00 (0.73 to 1.27) | 3.3 |
| Single drainage | 0.71 (0.53 to 0.94) | 2.4 |
| Multiple drainage | 0.55 (0.41 to 0.72) | 1.8 |
| Rainfed, regular | 0.54 (0.39 to 0.74) | 1.8 |
| Rainfed, drought prone | 0.16 (0.11 to 0.24) | 0.5 |
| Deep water | 0.06 (0.03 to 0.12) | 0.2 |

Water regime before the season (SFp) and organic amendments (CFOA):

| Factor | Class | Value (range) |
| --- | --- | --- |
| Pre-season water (SFp) | Flooded over 30 days | 2.41 (2.13 to 2.73) |
| Pre-season water (SFp) | Non-flooded over 180 days | 0.89 (0.80 to 0.99) |
| Pre-season water (SFp) | Non-flooded over 365 days | 0.59 (0.41 to 0.84) |
| Organic amendment (CFOA) | Straw within 30 days of planting | 1.00 (0.85 to 1.17) |
| Organic amendment (CFOA) | Straw over 30 days before | 0.19 (0.11 to 0.28) |
| Organic amendment (CFOA) | Compost | 0.17 (0.09 to 0.29) |
| Organic amendment (CFOA) | Farm yard manure | 0.21 (0.15 to 0.28) |
| Organic amendment (CFOA) | Green manure | 0.45 (0.36 to 0.57) |

## Field and synthesis studies

| Study | Scope | Key values |
| --- | --- | --- |
| Poeplau et al. 2011, *Global Change Biology* | 95 studies, 322 temperate sites | Carbon response functions (see soil carbon); subsoil adds about 25 ± 5% of the change |
| Sanderman et al. 2017, *PNAS* | Global SOC model with land-use history | About 133 Pg C lost from the top 2 m since agriculture began, about 8% of global stocks |
| Stehfest & Bouwman 2006, *Nutrient Cycling in Agroecosystems* | 1,125 N₂O measurements from fields; 207 from natural vegetation | Global 3.3 Tg N₂O-N yr⁻¹ from fertilised cropland and 0.8 from grassland; no per-kg-N factor on the page consulted |
| Hergoualc'h et al. 2021, *Global Change Biology* | 848 EF1 observations, 76% from wet climates, none from flooded rice | Basis of the 2019 EF1 values; national emissions 15 to 46% lower in dry-climate countries and 7 to 37% higher in wet, high-N countries than with the 2006 factor |

## Notes and assumptions

- **Conversions are our own.** Values in Mg CO₂-eq are the arithmetic from the IPCC factors, not published numbers. Carbon to CO₂ uses × 44/12 and N₂O-N to N₂O uses × 44/28.
- **Gas weights.** 100-year values of 28 for CH₄ and 265 for N₂O (IPCC AR5);  did not verify them against the Refinement text.
- **Soil carbon.** High-activity clay soils, full tillage and medium input (FMG = FI = 1), top 30 cm, 20-year mean. Reference stocks carry ±5% to ±90% uncertainty and FLU ±11% to ±16%. Loss stops once a new equilibrium is reached.
- **Rice.** 100-day season, no pre-season effect and no amendments. Multiply by crops per year for an annual figure. Table 5.13 values for short non-flooded pre-seasons were unclear in the text and are omitted.
- **Gap.**  no verified default for the upland mineral-soil CH₄ sink.

## Sources

- IPCC (2019). 2019 Refinement to the 2006 IPCC Guidelines for National Greenhouse Gas Inventories, Volume 4, Chapter 5: Cropland. [IPCC-NGGIP PDF](https://www.ipcc-nggip.iges.or.jp/public/2019rf/pdf/4_Volume4/19R_V4_Ch05_Cropland.pdf)
- IPCC (2019). 2019 Refinement, Volume 4, Chapter 11: N₂O emissions from managed soils, and CO₂ emissions from lime and urea application. [IPCC-NGGIP PDF](https://www.Ipcc-nggip.Iges.Or.Jp/public/2019rf/pdf/4_Volume4/19R_V4_Ch11_Soils_N2O_CO2.pdf)
- Poeplau, C., Don, A., Vesterdal, L., Leifeld, J., van Wesemael, B., Schumacher, J. & Gensior, A. (2011). Temporal dynamics of soil organic carbon after land-use change in the temperate zone: carbon response functions as a model approach. Global Change Biology 17(7), 2415–2427. doi:10.1111/j.1365-2486.2011.02408.x
- Sanderman, J. et al. (2017). Soil carbon debt of 12,000 years of human land use. PNAS. doi:10.1073/pnas.1706103114. [Carbon Brief summary](https://www.carbonbrief.org/?p=27408)
- Stehfest, E. & Bouwman, L. (2006). N₂O and NO emission from agricultural fields and soils under natural vegetation: summarizing available measurement data and modeling of global annual emissions. Nutrient Cycling in Agroecosystems 74(3), 207–228. doi:10.1007/s10705-006-9000-7. [PBL page](https://www.pbl.nl/en/publications/n2o-and-no-emission-from-agricultural-fields-and-soils-under-natural-vegetation)

* IPCC (2019). 2019 Refinement, Volume 4, Chapter 2: Generic methodologies applicable to multiple land-use categories (Table 2.3, reference soil organic carbon stocks). [IPCC-NGGIP PDF](https://www.ipcc-nggip.iges.or.jp/public/2019rf/pdf/4_Volume4/19R_V4_Ch02_Generic%20Methods.pdf)

- Hergoualc'h, K., Mueller, N., Bernoux, M., Kasimir, Å., van der Weerden, T.J. & Ogle, S.M. (2021). Improved accuracy and reduced uncertainty in greenhouse gas inventories by refining the IPCC emission factor for direct N₂O emissions from nitrogen inputs to managed soils. Global Change Biology 27, 6536–6550. doi:10.1111/gcb.15884
