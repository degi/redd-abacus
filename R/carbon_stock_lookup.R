carbon_stock_reference_values <- data.frame(
  key = c(
    rep("Natural forest", 9),
    rep("Secondary forest", 2),
    rep("Swamp forest", 4),
    rep("Mangrove", 4),
    rep("Plantation forest", 8),
    rep("Eucalyptus plantation", 3),
    rep("Tree crops and agroforestry", 20),
    rep("Annual cropland", 5),
    "Paddy or rice field",
    rep("Grassland or pasture", 9),
    rep("Shrubland or bushland", 9),
    rep("Savanna or woodland", 16),
    rep("Wetland (non-forest)", 2),
    rep("Built-up or settlement", 4),
    rep("Bare ground or rock", 3),
    "Open water",
    "Mining"
  ),
  value = c(
    176.58, 87.78, 143.33, 63.74, 140.2, 77.5, 133.7, 139.9, 25.53,
    123.75, 30.63,
    142.66, 117.32, 159, 43,
    145.52, 61.85, 84.58, 67.2,
    100.4, 27.29, 24.8, 53.97, 61.68, 31.5, 44.8, 193.87,
    53.97, 31.5, 44.8,
    77.56, 63.74, 12.6, 5.4, 30, 22.6, 14.4, 13.2, 5,
    60.95, 48.43, 87.67, 54.69,
    16.26, 28.56, 29.37, 22.41,
    11, 57, 19,
    16.89, 5, 3.1, 3, 4.7,
    12.36,
    5.02, 8.05, 4.35, 7.58, 4.09, 0.4, 7, 4.7, 2.3,
    74.64, 23.91, 7.9, 22.8, 11.2, 14.4, 14, 11.6, 2,
    5.02, 47.1, 77.8, 30.1, 14.41, 36.26, 42.77, 40.61,
    56.29, 75.42, 13.63, 46.3, 28.8, 32, 14, 2,
    3.4, 6.1,
    2.8, 0, 0, 0,
    2.97, 2.5, 6,
    0,
    0
  ),
  source = c(
    "Indonesia FRL 2022", "Thailand FRL 2021", "Vietnam FRL 2020",
    "Philippines FRL 2022", "Peru FRL 2016", "Tanzania NAFORMA",
    "Cameroon inventory", "DRC carbon map", "Kenya forest reference level",
    "Indonesia FRL 2022", "Vietnam FRL 2020",
    "Indonesia FRL 2022", "Indonesia FRL 2022", "DRC carbon map",
    "DRC carbon map",
    "Indonesia FRL 2022", "Indonesia FRL 2022", "Thailand mangrove survey",
    "Tanzania NAFORMA",
    "Indonesia FRL 2022", "Vietnam FRL 2020", "Tanzania NAFORMA",
    "Brazil plantation inventory", "Brazil plantation inventory",
    "Congo plantation study", "Congo plantation study",
    "Kenya forest reference level",
    "Brazil plantation inventory", "Congo plantation study", "Congo plantation study",
    "Indonesia FRL 2022", "Indonesia FRL 2022",
    "IPCC crop defaults", "IPCC crop defaults", "IPCC crop defaults",
    "Tanzania NAFORMA", "Tanzania NAFORMA", "Tanzania NAFORMA",
    "Tanzania NAFORMA",
    "Vallejos-Torres et al. (2024), Peru",
    "Vallejos-Torres et al. (2024), Peru",
    "Vallejos-Torres et al. (2024), Peru",
    "Vallejos-Torres et al. (2024), Peru",
    "Vallejos-Torres et al. (2024), Peru",
    "Vallejos-Torres et al. (2024), Peru",
    "Vallejos-Torres et al. (2024), Peru",
    "Vallejos-Torres et al. (2024), Peru",
    "Abou Rajab et al. (2016), Kulawi",
    "Abou Rajab et al. (2016), Kulawi",
    "Sulawesi shaded cacao agroforest case study",
    "Indonesia FRL 2022", "IPCC crop defaults", "Tanzania NAFORMA",
    "Tanzania NAFORMA", "Philippines FRL 2022",
    "Indonesia FRL 2022",
    "Indonesia FRL 2022", "IPCC crop defaults", "IPCC crop defaults",
    "Philippines FRL 2022", "Kenya forest reference level",
    "Tanzania NAFORMA", "Tanzania NAFORMA", "Tanzania NAFORMA",
    "Tanzania NAFORMA",
    "Indonesia FRL 2022", "Indonesia FRL 2022",
    "Tanzania NAFORMA", "Tanzania NAFORMA", "Tanzania NAFORMA",
    "Tanzania NAFORMA", "Tanzania NAFORMA", "Tanzania NAFORMA",
    "DRC carbon map",
    "Indonesia FRL 2022", "Brazil Amazonia", "Brazil Amazonia",
    "Brazil Amazonia", "Brazil Amazonia", "Brazil Cerrado",
    "Brazil Cerrado", "Brazil Cerrado", "Brazil Cerrado",
    "Brazil Cerrado", "Brazil Cerrado", "Tanzania NAFORMA",
    "Tanzania NAFORMA", "DRC carbon map", "DRC carbon map",
    "DRC carbon map",
    "Tanzania NAFORMA", "Tanzania NAFORMA",
    "Indonesia FRL 2022", "Philippines FRL 2022", "Cameroon inventory",
    "Kenya forest reference level",
    "Indonesia FRL 2022", "Tanzania NAFORMA", "Tanzania NAFORMA",
    "Indonesia FRL 2022",
    "Indonesia FRL 2022"
  ),
  stringsAsFactors = FALSE
)

carbon_stock_reference_values$basis <- "AGB+BGB reference value"
carbon_stock_reference_values$note <- ""
carbon_stock_reference_values$basis[
  carbon_stock_reference_values$source == "Brazil Amazonia"
] <- "AGB+BGB reference value; includes small litter share"
carbon_stock_reference_values$note[
  carbon_stock_reference_values$source == "Vallejos-Torres et al. (2024), Peru"
] <- "Individual subplot standing stock from one plot and one measurement period; included in generic and system-specific medians, not time-averaged."
carbon_stock_reference_values$note[
  carbon_stock_reference_values$source == "Abou Rajab et al. (2016), Kulawi"
] <- "Reported AGB+BGB system means; three stands per system were sampled, but plot-level values were not available here."
carbon_stock_reference_values$note[
  carbon_stock_reference_values$source == "Sulawesi shaded cacao agroforest case study"
] <- "Reported AGB+BGB value including roots; single case study."

carbon_stock_reference_values <- rbind(
  carbon_stock_reference_values,
  data.frame(
    key = c(
      "Natural forest",
      rep("Oil palm plantation", 3)
    ),
    value = c(112.5, 42.07 * 1.325, 37.76 * 1.325, 40.03 * 1.325),
    source = c(
      "Harja et al. (2011) inventory",
      rep("Khasanah et al. (2015)", 3)
    ),
    basis = c(
      rep("AGB-only value converted to AGB+BGB using BGB = 0.25 × AGB", 1),
      rep("AGB-only value converted using BGB = 0.325 × AGB (Indonesian FRL estate-crop ratio)", 3)
    ),
    note = c(
      "Midpoint of the reported 80–100 Mg C ha⁻¹ AGB range, converted using the lookup BGB fallback.",
      rep("Time-averaged AGB converted using the FRL estate-crop ratio; each system observation contributes once.", 3)
    ),
    stringsAsFactors = FALSE
  )
)

carbon_stock_observation_rows <- function(key, values, source, basis, note = "") {
  data.frame(
    key = rep(key, length(values)),
    value = as.numeric(values),
    source = rep(source, length.out = length(values)),
    basis = rep(basis, length(values)),
    note = rep(note, length(values)),
    stringsAsFactors = FALSE
  )
}

carbon_stock_additional_values <- do.call(rbind, list(
  carbon_stock_observation_rows(
    "Natural forest", 36.92, "Thailand FRL 2021",
    "AGB+BGB reference value",
    "Deciduous forest type; separate national inventory stratum."
  ),
  carbon_stock_observation_rows(
    "Natural forest",
    c(69.94, 31.95, 38.08, 23.44, 50.85, 111.70, 91.45, 39.50),
    "Vietnam FRL 2020",
    "AGB+BGB reference value",
    "Separate natural-forest types from the national inventory; regrowth is classified as secondary forest."
  ),
  carbon_stock_observation_rows(
    "Natural forest", c(114.78, 61.10, 84.37), "Philippines FRL 2022",
    "AGB+BGB reference value",
    "Individual climate-type strata; the fourth stratum is already included in the base values."
  ),
  carbon_stock_observation_rows(
    "Natural forest", c(102.3, 118.3), "Peru FRL 2016",
    "AGB+BGB reference value",
    "Separate Amazon forest eco-zones; flooded hydromorphic forest is classified as swamp forest."
  ),
  carbon_stock_observation_rows(
    "Natural forest", 54.6, "Tanzania NAFORMA",
    "AGB+BGB reference value",
    "Lowland forest stratum; montane forest is already included in the base values."
  ),
  carbon_stock_observation_rows(
    "Natural forest", c(157.62, 37.62, 11.79, 20.77, 8.58),
    "Kenya forest reference level",
    "AGB+BGB reference value",
    "Separate montane and dryland forest canopy strata; coastal/mangrove strata are classified as mangrove."
  ),
  carbon_stock_observation_rows(
    "Natural forest", 181, "DRC carbon map",
    "AGB+BGB reference value",
    "Humid terra-firme forest type, in addition to the mapped forest mean."
  ),
  carbon_stock_observation_rows(
    "Natural forest", c(140.09, 116.27, 105.64, 98.16, 94.48),
    "Brazil Amazonia",
    "AGB+BGB reference value; includes small litter share",
    "Separate forest types from the Amazonia reference-level submission; range-only classes were not added."
  ),
  carbon_stock_observation_rows(
    "Natural forest",
    c(47.95, 76.67, 98.36, 68.27, 88.68, 77.69, 151.18, 51.01, 104.63, 147.53, 78.21),
    "Brazil Cerrado",
    "AGB+BGB reference value",
    "Separate forest-type/state-block observations; savanna types remain in the savanna class."
  ),
  carbon_stock_observation_rows(
    "Mangrove", c(53.37, 29.75, 13.54), "Kenya forest reference level",
    "AGB+BGB reference value",
    "Coastal/mangrove canopy strata; the source combines coastal and mangrove areas and does not split them."
  ),
  carbon_stock_observation_rows(
    "Secondary forest", 212.19 * 1.25, "Central Kalimantan REDD study",
    "AGB-only value converted to AGB+BGB using BGB = 0.25 × AGB",
    "Single-age above-ground stock; converted using the lookup fallback and not time-averaged."
  ),
  carbon_stock_observation_rows(
    "Secondary forest", 63 * 1.25, "Ferraz et al. (2018), degraded forest",
    "AGB-only value converted to AGB+BGB using BGB = 0.25 × AGB",
    "Approximate above-ground carbon for severely degraded forest; converted using the lookup fallback."
  ),
  carbon_stock_observation_rows(
    "Secondary forest", mean(c(84.58, 164.49)) * 1.25,
    "Carbon Balance and Management (2015), Riau regrowth",
    "AGB-only range midpoint converted to AGB+BGB using BGB = 0.25 × AGB",
    "Midpoint of a reported above-ground range, not a measured mean; converted using the lookup fallback."
  ),
  carbon_stock_observation_rows(
    "Secondary forest", 64 * 1.25, "Mansur and Brearley (2023)",
    "AGB-only value converted to AGB+BGB using BGB = 0.25 × AGB",
    "Approximate above-ground carbon; converted using the lookup fallback."
  ),
  carbon_stock_observation_rows(
    "Secondary forest", 56.6 * 1.25, "Bridhikitti (2017), degraded rainforest",
    "AGB-only value converted to AGB+BGB using BGB = 0.25 × AGB",
    "Abstract-only above-ground value; converted using the lookup fallback."
  ),
  carbon_stock_observation_rows(
    "Swamp forest", 85.4, "Peru FRL 2016",
    "AGB+BGB reference value",
    "Hydromorphic flooded-forest eco-zone."
  ),
  carbon_stock_observation_rows(
    "Swamp forest", 135.30 * 1.25, "Central Kalimantan REDD study",
    "AGB-only value converted to AGB+BGB using BGB = 0.25 × AGB",
    "Single-age secondary peat-swamp stock; converted using the lookup fallback."
  ),
  carbon_stock_observation_rows(
    "Swamp forest", c(122, 96) * 1.25, "Ketapang peat dome study",
    "AGB-only values converted to AGB+BGB using BGB = 0.25 × AGB",
    "Separate peat-swamp and logged peat-swamp stocks; peat soil is excluded."
  ),
  carbon_stock_observation_rows(
    "Swamp forest", 92.73 * 1.25,     "Harja et al. (2011) inventory",
    "AGB-only value converted to AGB+BGB using BGB = 0.25 × AGB",
    "Highest reported eco-region above-ground value; converted using the lookup fallback."
  ),
  carbon_stock_observation_rows(
    "Eucalyptus plantation", c(0.61, 5.2, 19.43, 28.73) * 1.25,
    "Latifah and Sulistiyono (2013)",
    "AGB-only values converted to AGB+BGB using BGB = 0.25 × AGB",
    "Four above-ground stand-age values; ages and rotation details were not retrieved, so these are standing observations rather than time-averaged stocks."
  ),
  carbon_stock_observation_rows(
    "Eucalyptus plantation", c(12.7, 18.8) * 1.25, "Wirabuana et al.",
    "AGB-only values converted to AGB+BGB using BGB = 0.25 × AGB",
    "Two above-ground treatment values; age and rotation details were not retrieved."
  ),
  carbon_stock_observation_rows(
    "Oil palm plantation", 73.76 * 1.25, "Central Kalimantan REDD study",
    "AGB-only value converted to AGB+BGB using BGB = 0.25 × AGB",
    "Single-age above-ground stock; converted using the lookup fallback."
  ),
  carbon_stock_observation_rows(
    "Oil palm plantation", 7 * 1.25, "Ketapang peat dome study",
    "AGB-only value converted to AGB+BGB using BGB = 0.25 × AGB",
    "Above-ground stock on peat soil; peat soil is excluded and the stock is not time-averaged."
  ),
  carbon_stock_observation_rows(
    "Tree crops and agroforestry", 104.95 * 1.20, "Malik et al. (2023), Rancakalong",
    "AGB-only value converted to AGB+BGB using BGB = 0.20 × AGB",
    "Mapped mixed-garden mean; BGB ratio is the Indonesian FRL agroforestry placeholder."
  ),
  carbon_stock_observation_rows(
    "Tree crops and agroforestry", 82.46 * 1.20, "Biodiversitas Karanganyar study",
    "AGB-only value converted to AGB+BGB using BGB = 0.20 × AGB",
    "Standing agroforestry value; BGB ratio is the Indonesian FRL agroforestry placeholder."
  ),
  carbon_stock_observation_rows(
    "Tree crops and agroforestry", 35.3 * 1.20, "Roshetko et al. (2002), Lampung homegarden",
    "AGB-only value converted to AGB+BGB using BGB = 0.20 × AGB",
    "Standing stock from the abstract; BGB ratio is the Indonesian FRL agroforestry placeholder and the source's carbon/biomass units need confirmation."
  ),
  carbon_stock_observation_rows(
    "Paddy or rice field", mean(c(0.8, 1.3)) * 1.25,
    "Bridhikitti (2017), irrigated rice",
    "AGB-only range midpoint converted to AGB+BGB using BGB = 0.25 × AGB",
    "Abstract-only above-ground range; midpoint is used once, not as two observations, and converted using the lookup fallback."
  ),
  carbon_stock_observation_rows(
    "Paddy or rice field", 6, "Cha-un et al. (2017), rain-fed rice",
    "Derived AGB+BGB range midpoint",
    "Midpoint of a derived 4–8 Mg C ha⁻¹ harvest range from one site; a one-season peak, not time-averaged."
  ),
  carbon_stock_observation_rows(
    "Grassland or pasture", 2.2 * 1.25, "Roshetko et al. (2002), Imperata-cassava",
    "AGB-only value converted to AGB+BGB using BGB = 0.25 × AGB",
    "Time-averaged above-ground value; converted using the lookup fallback."
  ),
  carbon_stock_observation_rows(
    "Grassland or pasture", 11.17, "Thokchom and Yadava (2016)",
    "Above- and below-ground vegetation carbon",
    "Imperata grassland value."
  ),
  carbon_stock_observation_rows(
    "Shrubland or bushland", 14.8, "Philippines FRL 2022",
    "Derived AGB+BGB reference value",
    "Brush-and-shrub stratum from the national reference-level submission."
  ),
  carbon_stock_observation_rows(
    "Shrubland or bushland", 12 * 1.25, "Ketapang peat dome study",
    "AGB-only value converted to AGB+BGB using BGB = 0.25 × AGB",
    "Wet shrub above-ground carbon; peat soil is excluded."
  ),
  carbon_stock_observation_rows(
    "Wetland (non-forest)", 0, "Indonesia FRL 2022",
    "National reference-level open-swamp value",
    "Open swamp is reported as zero biomass; this is a class value, not a field measurement."
  ),
  carbon_stock_observation_rows(
    "Wetland (non-forest)", 0, "Kenya forest reference level",
    "National reference-level wetland/other-land value",
    "Zero after conversion in the national reference level; not an in-situ wetland plot measurement."
  ),
  carbon_stock_observation_rows(
    "Wetland (non-forest)", 0, "Vietnam FRL 2020",
    "National reference-level non-forest value",
    "Zero after deforestation in the national reference level; not an in-situ wetland plot measurement."
  ),
  carbon_stock_observation_rows(
    "Bare ground or rock", 0, "Philippines FRL 2022",
    "National reference-level open/barren-land value",
    "Zero biomass value for open or barren land."
  ),
  carbon_stock_observation_rows(
    "Bare ground or rock", 0, "Kenya forest reference level",
    "National reference-level other-land value",
    "Zero after conversion; used as a broad bare-land proxy, not a measured bare-ground plot."
  ),
  carbon_stock_observation_rows(
    "Bare ground or rock", 0, "Vietnam FRL 2020",
    "National reference-level non-forest value",
    "Zero after deforestation; used as a broad bare-land proxy, not a measured bare-ground plot."
  ),
  carbon_stock_observation_rows(
    "Open water", 0, "Kenya forest reference level",
    "National reference-level wetland/other-land value",
    "Zero after conversion; not an in-situ open-water biomass measurement."
  ),
  carbon_stock_observation_rows(
    "Open water", 0, "Vietnam FRL 2020",
    "National reference-level non-forest value",
    "Zero after deforestation; not an in-situ open-water biomass measurement."
  ),
  carbon_stock_observation_rows(
    "Mining", 0, "Kenya forest reference level",
    "National reference-level other-land value",
    "Broad zero-value proxy; the source does not isolate mined land."
  ),
  carbon_stock_observation_rows(
    "Mining", 0, "Vietnam FRL 2020",
    "National reference-level non-forest value",
    "Broad zero-value proxy; the source does not isolate mined land."
  )
))
carbon_stock_reference_values <- rbind(carbon_stock_reference_values, carbon_stock_additional_values)

reclassify_carbon_stock_observations <- function(
  rows, source, target, note, values = NULL, from_key = "Natural forest"
) {
  selected <- rows$key == from_key & rows$source == source
  if (!is.null(values)) {
    selected <- selected & rows$value %in% values
  }
  rows$key[selected] <- target
  rows$note[selected] <- paste(rows$note[selected], note)
  rows
}

carbon_stock_reference_values <- reclassify_carbon_stock_observations(
  carbon_stock_reference_values, "Brazil Cerrado", "Savanna or woodland",
  "Cerrado forest physiognomies are grouped with woodland values, not closed tropical forest."
)
carbon_stock_reference_values <- reclassify_carbon_stock_observations(
  carbon_stock_reference_values, "Thailand FRL 2021", "Savanna or woodland",
  "Deciduous forest is kept with the dry/open woodland proxy for the closed-forest default.",
  values = 36.92
)
carbon_stock_reference_values <- reclassify_carbon_stock_observations(
  carbon_stock_reference_values, "Vietnam FRL 2020", "Secondary forest",
  "Medium/poor-volume and bamboo forest strata are grouped with the lower-stock forest proxy; the source does not classify all of them as secondary by age.",
  values = c(69.94, 31.95, 23.44, 50.85)
)
carbon_stock_reference_values <- reclassify_carbon_stock_observations(
  carbon_stock_reference_values, "Vietnam FRL 2020", "Savanna or woodland",
  "Deciduous forest is kept with the dry/open woodland proxy for the closed-forest default.",
  values = 38.08
)
carbon_stock_reference_values <- reclassify_carbon_stock_observations(
  carbon_stock_reference_values, "Kenya forest reference level", "Secondary forest",
  "Moderate-canopy montane forest is grouped with the lower-stock forest proxy; the source does not identify it as a secondary age class.",
  values = 37.62
)
carbon_stock_reference_values <- reclassify_carbon_stock_observations(
  carbon_stock_reference_values, "Kenya forest reference level", "Savanna or woodland",
  "Open montane and dryland forest strata are grouped with open woodland, not closed tropical forest.",
  values = c(25.53, 11.79, 20.77, 8.58)
)
carbon_stock_reference_values <- reclassify_carbon_stock_observations(
  carbon_stock_reference_values, "Indonesia FRL 2022", "Agroforestry",
  "National mixed dryland agriculture/agroforestry aggregate.",
  values = 77.56, from_key = "Tree crops and agroforestry"
)
carbon_stock_reference_values <- reclassify_carbon_stock_observations(
  carbon_stock_reference_values, "Indonesia FRL 2022", "Perennial tree crops",
  "National estate-crop aggregate; not a specific tree-crop system.",
  values = 63.74, from_key = "Tree crops and agroforestry"
)
carbon_stock_reference_values <- reclassify_carbon_stock_observations(
  carbon_stock_reference_values, "IPCC crop defaults", "Perennial tree crops",
  "Generic perennial woody-crop defaults, not agroforestry-specific.",
  values = c(12.6, 5.4, 30), from_key = "Tree crops and agroforestry"
)
carbon_stock_reference_values <- reclassify_carbon_stock_observations(
  carbon_stock_reference_values, "Tanzania NAFORMA", "Agroforestry",
  "Wooded-crop and mixed-tree-cropping strata grouped as broad agroforestry proxies.",
  values = c(22.6, 14.4, 13.2, 5), from_key = "Tree crops and agroforestry"
)
carbon_stock_reference_values <- reclassify_carbon_stock_observations(
  carbon_stock_reference_values, "Vallejos-Torres et al. (2024), Peru", "Shade coffee agroforestry",
  "Four subplots from one shade-coffee plot; nested observations, not independent sites.",
  values = c(60.95, 48.43, 87.67, 54.69), from_key = "Tree crops and agroforestry"
)
carbon_stock_reference_values <- reclassify_carbon_stock_observations(
  carbon_stock_reference_values, "Vallejos-Torres et al. (2024), Peru", "Coffee polyculture",
  "Four subplots from one polyculture plot; nested observations, not independent sites.",
  values = c(16.26, 28.56, 29.37, 22.41), from_key = "Tree crops and agroforestry"
)
carbon_stock_reference_values <- reclassify_carbon_stock_observations(
  carbon_stock_reference_values, "Abou Rajab et al. (2016), Kulawi", "Cacao agroforestry",
  "One system mean per shade treatment; plot-level observations were not available.",
  from_key = "Tree crops and agroforestry"
)
carbon_stock_reference_values <- reclassify_carbon_stock_observations(
  carbon_stock_reference_values, "Sulawesi shaded cacao agroforest case study", "Cacao agroforestry",
  "Single shaded-cacao case study.",
  from_key = "Tree crops and agroforestry"
)
carbon_stock_reference_values <- reclassify_carbon_stock_observations(
  carbon_stock_reference_values, "Malik et al. (2023), Rancakalong", "Homegarden and mixed garden agroforestry",
  "Mapped mixed-garden mean; BGB uses the Indonesian FRL agroforestry placeholder.",
  from_key = "Tree crops and agroforestry"
)
carbon_stock_reference_values <- reclassify_carbon_stock_observations(
  carbon_stock_reference_values, "Biodiversitas Karanganyar study", "Homegarden and mixed garden agroforestry",
  "Standing agroforestry value; BGB uses the Indonesian FRL agroforestry placeholder.",
  from_key = "Tree crops and agroforestry"
)
carbon_stock_reference_values <- reclassify_carbon_stock_observations(
  carbon_stock_reference_values, "Roshetko et al. (2002), Lampung homegarden", "Homegarden and mixed garden agroforestry",
  "Standing homegarden value; the source's carbon/biomass units need confirmation.",
  from_key = "Tree crops and agroforestry"
)

agroforestry_subclass_keys <- c(
  "Shade coffee agroforestry",
  "Coffee polyculture",
  "Cacao agroforestry",
  "Homegarden and mixed garden agroforestry"
)
agroforestry_observations <- carbon_stock_reference_values[
  carbon_stock_reference_values$key %in% agroforestry_subclass_keys,
  ,
  drop = FALSE
]
agroforestry_observations$key <- "Agroforestry"
agroforestry_observations$note <- paste(
  agroforestry_observations$note,
  "Included in the generic agroforestry median; use system-specific groups when the label is known."
)
carbon_stock_reference_values <- rbind(carbon_stock_reference_values, agroforestry_observations)

carbon_stock_savanna_subgroup <- function(
  key, source, note_pattern = NULL, exclude_note_pattern = NULL
) {
  selected <- carbon_stock_reference_values$key == "Savanna or woodland" &
    carbon_stock_reference_values$source %in% source
  if (!is.null(note_pattern)) {
    selected <- selected & grepl(note_pattern, carbon_stock_reference_values$note)
  }
  if (!is.null(exclude_note_pattern)) {
    selected <- selected & !grepl(exclude_note_pattern, carbon_stock_reference_values$note)
  }
  subgroup_rows <- carbon_stock_reference_values[selected, , drop = FALSE]
  subgroup_rows$key <- key
  subgroup_rows$note <- paste(
    subgroup_rows$note,
    paste("Included in the", key, "subgroup; regional proxy, not a local coefficient.")
  )
  subgroup_rows
}

carbon_stock_savanna_subgroups <- do.call(rbind, list(
  carbon_stock_savanna_subgroup(
    "Amazonian savanna", "Brazil Amazonia"
  ),
  carbon_stock_savanna_subgroup(
    "Cerrado savanna", "Brazil Cerrado",
    exclude_note_pattern = "Cerrado forest physiognomies"
  ),
  carbon_stock_savanna_subgroup(
    "Cerrado woodland", "Brazil Cerrado",
    note_pattern = "Cerrado forest physiognomies"
  ),
  carbon_stock_savanna_subgroup(
    "African savanna and woodland", c("Tanzania NAFORMA", "DRC carbon map")
  ),
  carbon_stock_savanna_subgroup(
    "Open woodland and dry forest",
    c("Thailand FRL 2021", "Vietnam FRL 2020", "Kenya forest reference level")
  )
))
carbon_stock_reference_values <- rbind(
  carbon_stock_reference_values,
  carbon_stock_savanna_subgroups
)

carbon_stock_shrubland_subgroups <- carbon_stock_reference_values[
  carbon_stock_reference_values$key == "Shrubland or bushland" &
    (
      (carbon_stock_reference_values$source == "Indonesia FRL 2022" &
        carbon_stock_reference_values$value %in% c(74.64, 23.91)) |
      (carbon_stock_reference_values$source == "Ketapang peat dome study" &
        carbon_stock_reference_values$value == 15)
    ),
  ,
  drop = FALSE
]
carbon_stock_shrubland_subgroups$key <- ifelse(
  carbon_stock_shrubland_subgroups$value == 74.64,
  "Dry shrubland",
  "Wet shrubland"
)
carbon_stock_shrubland_subgroups$note <- paste(
  carbon_stock_shrubland_subgroups$note,
  "Source-defined dry/wet shrubland subgroup; regional proxy, not a local coefficient."
)
carbon_stock_reference_values <- rbind(
  carbon_stock_reference_values,
  carbon_stock_shrubland_subgroups
)

carbon_stock_category_members <- list(
  Agriculture = c(
    "Agroforestry",
    "Perennial tree crops",
    "Oil palm plantation",
    "Annual cropland",
    "Paddy or rice field"
  )
)

carbon_stock_category_values <- lapply(names(carbon_stock_category_members), function(category) {
  member_rows <- carbon_stock_reference_values[
    carbon_stock_reference_values$key %in% carbon_stock_category_members[[category]],
    ,
    drop = FALSE
  ]
  member_rows$key <- category
  member_rows$basis <- paste(
    "Median of component classes:",
    paste(carbon_stock_category_members[[category]], collapse = ", ")
  )
  member_rows$note <- paste("General category median derived from", category, "component classes.")
  member_rows
})
carbon_stock_reference_values <- do.call(rbind, c(
  list(carbon_stock_reference_values),
  carbon_stock_category_values
))

carbon_stock_general_lookup <- do.call(
  rbind,
  lapply(split(carbon_stock_reference_values, carbon_stock_reference_values$key), function(rows) {
    note_fragments <- character()
    if (any(grepl("AGB-only", rows$basis, fixed = TRUE))) {
      note_fragments <- c(note_fragments, "Includes AGB-only values converted with the stated BGB fallback.")
    }
    if (any(grepl("midpoint", rows$note, ignore.case = TRUE))) {
      note_fragments <- c(note_fragments, "Reported ranges contribute one midpoint, not separate endpoints.")
    }
    if (any(grepl("broad.*proxy|other-land|after conversion|not an in-situ", rows$note, ignore.case = TRUE))) {
      note_fragments <- c(note_fragments, "Includes broad national land-category proxies, not only direct class measurements.")
    }
    if (any(grepl("litter", rows$basis, ignore.case = TRUE))) {
      note_fragments <- c(note_fragments, "Some source values include a small litter share.")
    }
    if (any(grepl("single-age|standing|not time-averaged|age and rotation", rows$note, ignore.case = TRUE))) {
      note_fragments <- c(note_fragments, "Some observations are standing stocks, not rotation-average values.")
    }
    if (rows$key[[1]] %in% c(
      "Agroforestry", "Shade coffee agroforestry", "Coffee polyculture",
      "Cacao agroforestry", "Homegarden and mixed garden agroforestry"
    )) {
      note_fragments <- c(note_fragments, "Some values are nested subplots or one-site system means; not independent sites.")
    }
    if (identical(rows$key[[1]], "Natural forest")) {
      note_fragments <- c(note_fragments, "Grouped to closed/high-volume tropical forest; open/dry and Cerrado strata are grouped separately, while specialized tropical forest types remain.")
    }
    if (identical(rows$key[[1]], "Secondary forest")) {
      note_fragments <- c(note_fragments, "Includes some lower-stock inventory strata used as proxies; not every source labels them secondary forest.")
    }
    if (identical(rows$key[[1]], "Savanna or woodland")) {
      note_fragments <- c(note_fragments, "Broad umbrella spanning distinct savanna, woodland, and dry-forest types; use the regional/physiognomic subgroups when known.")
    }
    if (identical(rows$key[[1]], "Shrubland or bushland")) {
      note_fragments <- c(note_fragments, "Broad umbrella spanning dry shrubland, wet shrubland, and bushland; use the source-defined dry/wet groups when known.")
    }
    if (rows$key[[1]] %in% c(
      "Amazonian savanna", "Cerrado savanna", "Cerrado woodland",
      "African savanna and woodland", "Open woodland and dry forest"
    )) {
      note_fragments <- c(note_fragments, "Regional subgroup supported by limited source coverage; not a locally calibrated estimate.")
    }
    if (rows$key[[1]] %in% c("Dry shrubland", "Wet shrubland")) {
      note_fragments <- c(note_fragments, "Source-defined subgroup with limited regional coverage; not a locally calibrated estimate.")
    }
    if (identical(rows$key[[1]], "Agriculture")) {
      note_fragments <- c(note_fragments, "Broad umbrella across distinct crop and agroforestry systems; use the specific crop/system groups when known.")
    }
    if (rows$key[[1]] %in% names(carbon_stock_category_members)) {
      note_fragments <- c(note_fragments, "Pooled from component classes; inherits their source and basis limitations.")
    }

    data.frame(
      key = rows$key[[1]],
      default = stats::median(rows$value),
      minimum = min(rows$value),
      maximum = max(rows$value),
      references = length(unique(rows$source)),
      values_used = length(rows$value),
      sources = paste(unique(rows$source), collapse = ", "),
      basis = "Median of included living-biomass observations (AGB+BGB)",
      note = paste(note_fragments, collapse = " "),
      stringsAsFactors = FALSE
    )
  })
)
rownames(carbon_stock_general_lookup) <- NULL

carbon_stock_general_aliases <- list(
  "Natural forest" = c("forest", "natural forest", "primary forest", "mature forest", "tropical forest", "evergreen forest", "forest land"),
  "Secondary forest" = c("secondary forest", "regrowth forest", "secondary dryland forest"),
  "Swamp forest" = c("swamp forest", "peat swamp forest", "primary swamp forest", "secondary swamp forest"),
  "Mangrove" = c("mangrove", "mangrove forest"),
  "Plantation forest" = c("plantation forest", "forest plantation", "tree plantation"),
  "Eucalyptus plantation" = c("eucalyptus", "eucalyptus plantation"),
  "Agroforestry" = c(
    "agroforestry", "agroforest", "agroforestry system",
    "mixed tree cropping", "mixed plantation", "mixed tree plantation",
    "rubber agroforest"
  ),
  "Shade coffee agroforestry" = c(
    "shade coffee", "coffee agroforestry", "coffee agroforest", "shaded coffee"
  ),
  "Coffee polyculture" = c("coffee polyculture", "polyculture coffee"),
  "Cacao agroforestry" = c(
    "cacao agroforestry", "cocoa agroforestry", "shaded cacao", "cacao with shade"
  ),
  "Homegarden and mixed garden agroforestry" = c(
    "homegarden", "home garden", "mixed garden", "mixed tree garden",
    "homegarden agroforestry", "multistrata homegarden"
  ),
  "Perennial tree crops" = c(
    "tree crop", "tree crops", "perennial crop", "perennial crops",
    "estate crop", "perennial woody crop"
  ),
  "Agriculture" = c("agricultural land", "agricultural area"),
  "Oil palm plantation" = c("oil palm", "oil palm plantation"),
  "Annual cropland" = c("annual crop", "annual crops", "cropland", "crop field"),
  "Paddy or rice field" = c("paddy", "paddy field", "rice paddy", "rice field", "rice"),
  "Grassland or pasture" = c("grassland", "grass", "pasture", "grazing land"),
  "Dry shrubland" = c("dry shrubland", "dry scrubland", "dry scrub"),
  "Wet shrubland" = c("wet shrubland", "wet scrubland", "wet shrub"),
  "Shrubland or bushland" = c("shrubland", "shrub", "bushland", "brushland"),
  "Amazonian savanna" = c("amazonian savanna", "amazon savanna", "amazonian wooded savanna"),
  "Cerrado savanna" = c("cerrado savanna", "cerrado wooded savanna", "cerrado savanna formation"),
  "Cerrado woodland" = c("cerrado woodland", "cerrado forest physiognomy", "cerrado forest physiognomies"),
  "African savanna and woodland" = c(
    "african savanna", "african woodland", "miombo woodland",
    "tree grass savanna", "shrub savanna", "tanzanian woodland"
  ),
  "Open woodland and dry forest" = c(
    "open woodland", "dry forest", "dry deciduous forest",
    "open montane forest", "dryland forest"
  ),
  "Savanna or woodland" = c("savanna", "woodland", "savanna woodland"),
  "Wetland (non-forest)" = c("non forest wetland", "inland wetland"),
  "Built-up or settlement" = c("urban", "urban area", "built up", "built up area", "settlement", "settlements"),
  "Bare ground or rock" = c("bare ground", "bare soil", "rocky surface", "rock outcrop", "non vegetated area", "nonvegetated area"),
  "Open water" = c("open water", "water body", "river lake ocean", "river", "lake", "ocean"),
  "Mining" = c("mining", "mine", "mined land")
)

normalize_carbon_stock_label <- function(label) {
  if (length(label) != 1L || is.na(label)) {
    return("")
  }

  label <- iconv(as.character(label), from = "", to = "ASCII//TRANSLIT")
  if (is.na(label)) {
    return("")
  }

  label <- tolower(gsub("&", " and ", label, fixed = TRUE))
  label <- gsub("[^a-z0-9]+", " ", label)
  trimws(gsub("\\s+", " ", label))
}

carbon_stock_label_similarity <- function(left, right) {
  left_tokens <- unique(strsplit(left, " ", fixed = TRUE)[[1]])
  right_tokens <- unique(strsplit(right, " ", fixed = TRUE)[[1]])
  token_score <- 2 * length(intersect(left_tokens, right_tokens)) /
    (length(left_tokens) + length(right_tokens))
  edit_score <- 1 - as.numeric(utils::adist(left, right)) /
    max(nchar(left), nchar(right))
  max(token_score, edit_score)
}

carbon_stock_default_candidates <- function(label, minimum_score = 0.45) {
  normalized_label <- normalize_carbon_stock_label(label)
  if (!nzchar(normalized_label)) {
    return(data.frame())
  }

  scores <- vapply(names(carbon_stock_general_aliases), function(key) {
    candidates <- unique(c(key, carbon_stock_general_aliases[[key]]))
    candidates <- vapply(candidates, normalize_carbon_stock_label, character(1))
    max(vapply(candidates, function(candidate) {
      carbon_stock_label_similarity(normalized_label, candidate)
    }, numeric(1)))
  }, numeric(1))
  scores <- sort(scores, decreasing = TRUE)
  scores <- scores[scores >= minimum_score]
  if (length(scores) == 0L) {
    return(data.frame())
  }

  lookup_index <- match(names(scores), carbon_stock_general_lookup$key)
  data.frame(
    key = names(scores),
    score = unname(scores),
    default = carbon_stock_general_lookup$default[lookup_index],
    minimum = carbon_stock_general_lookup$minimum[lookup_index],
    maximum = carbon_stock_general_lookup$maximum[lookup_index],
    basis = carbon_stock_general_lookup$basis[lookup_index],
    sources = carbon_stock_general_lookup$sources[lookup_index],
    stringsAsFactors = FALSE
  )
}

match_carbon_stock_default <- function(label, threshold = 0.78, minimum_margin = 0.08) {
  normalized_label <- normalize_carbon_stock_label(label)
  if (!nzchar(normalized_label)) {
    return(list(status = "unmatched", key = NA_character_, score = 0))
  }

  normalized_aliases <- lapply(names(carbon_stock_general_aliases), function(key) {
    vapply(c(key, carbon_stock_general_aliases[[key]]), normalize_carbon_stock_label, character(1))
  })
  names(normalized_aliases) <- names(carbon_stock_general_aliases)
  exact_keys <- names(normalized_aliases)[vapply(
    normalized_aliases,
    function(aliases) normalized_label %in% aliases,
    logical(1)
  )]
  if (length(exact_keys) == 1L) {
    return(list(status = "matched", key = exact_keys, score = 1))
  }
  if (length(exact_keys) > 1L) {
    return(list(status = "ambiguous", key = NA_character_, score = 1))
  }
  if (grepl("(^| )non( |$)", normalized_label)) {
    return(list(status = "unmatched", key = NA_character_, score = 0))
  }
  if (grepl("(^| )forest( |$)", normalized_label) &&
      grepl("(^| )wetland( |$)", normalized_label)) {
    return(list(status = "ambiguous", key = NA_character_, score = 1))
  }

  scores <- vapply(names(carbon_stock_general_aliases), function(key) {
    candidates <- unique(c(key, carbon_stock_general_aliases[[key]]))
    candidates <- vapply(candidates, normalize_carbon_stock_label, character(1))
    max(vapply(candidates, function(candidate) {
      carbon_stock_label_similarity(normalized_label, candidate)
    }, numeric(1)))
  }, numeric(1))

  ranked <- sort(scores, decreasing = TRUE)
  best_key <- names(ranked)[[1]]
  best_score <- unname(ranked[[1]])
  if (best_score < threshold) {
    return(list(status = "unmatched", key = NA_character_, score = best_score))
  }

  if (length(ranked) > 1L && best_score - unname(ranked[[2]]) < minimum_margin) {
    return(list(status = "ambiguous", key = NA_character_, score = best_score))
  }

  list(status = "matched", key = best_key, score = best_score)
}

apply_carbon_stock_defaults <- function(carbon_stocks, land_cover) {
  if (!is.data.frame(carbon_stocks) || !all(c("lc_id", "c") %in% names(carbon_stocks))) {
    stop("Carbon stocks must contain lc_id and c columns.", call. = FALSE)
  }
  if (!is.data.frame(land_cover) || !all(c("lc_id", "label") %in% names(land_cover))) {
    stop("Land cover must contain lc_id and label columns.", call. = FALSE)
  }

  values <- suppressWarnings(as.numeric(carbon_stocks$c))
  needs_default <- is.na(values) | !is.finite(values) | values == 0
  land_cover_index <- match(as.character(carbon_stocks$lc_id), as.character(land_cover$lc_id))
  labels <- as.character(land_cover$label[land_cover_index])
  matches <- lapply(labels, match_carbon_stock_default)
  statuses <- vapply(matches, function(result) result$status, character(1))
  keys <- vapply(matches, function(result) {
    if (identical(result$status, "matched")) result$key else NA_character_
  }, character(1))
  lookup_index <- match(keys, carbon_stock_general_lookup$key)
  apply_rows <- needs_default & !is.na(lookup_index)

  values[apply_rows] <- carbon_stock_general_lookup$default[lookup_index[apply_rows]]
  updated <- carbon_stocks[c("lc_id", "c")]
  updated$c <- values

  list(
    carbon_stocks = updated,
    applied = sum(apply_rows),
    ambiguous = sum(needs_default & statuses == "ambiguous"),
    unmatched = sum(needs_default & statuses == "unmatched"),
    applied_details = data.frame(
      label = labels[apply_rows],
      lookup_class = keys[apply_rows],
      default = carbon_stock_general_lookup$default[lookup_index[apply_rows]],
      stringsAsFactors = FALSE
    ),
    suggestions = lapply(which(needs_default & is.na(lookup_index)), function(i) {
      candidates <- carbon_stock_default_candidates(labels[[i]])
      if (nrow(candidates) == 0L) {
        return(NULL)
      }

      suggestion <- candidates[1, , drop = FALSE]
      data.frame(
        row = i,
        lc_id = carbon_stocks$lc_id[[i]],
        label = labels[[i]],
        status = statuses[[i]],
        lookup_class = suggestion$key[[1]],
        score = suggestion$score[[1]],
        default = suggestion$default[[1]],
        minimum = suggestion$minimum[[1]],
        maximum = suggestion$maximum[[1]],
        basis = suggestion$basis[[1]],
        sources = suggestion$sources[[1]],
        stringsAsFactors = FALSE
      )
    })
  )
}

apply_selected_carbon_stock_guesses <- function(carbon_stocks, suggestions, selected) {
  if (!is.data.frame(carbon_stocks) || !all(c("lc_id", "c") %in% names(carbon_stocks))) {
    stop("Carbon stocks must contain lc_id and c columns.", call. = FALSE)
  }
  if (!is.data.frame(suggestions) || !all(c("lc_id", "label", "lookup_class", "default") %in% names(suggestions))) {
    stop("Suggestions must contain lc_id, label, lookup_class, and default columns.", call. = FALSE)
  }
  if (length(selected) != nrow(suggestions) || anyNA(selected)) {
    stop("A selection value is required for every suggestion.", call. = FALSE)
  }

  selected <- as.logical(selected)
  chosen <- suggestions[selected, , drop = FALSE]
  values <- suppressWarnings(as.numeric(carbon_stocks$c))
  fillable <- is.na(values) | !is.finite(values) | values == 0
  rows <- match(as.character(chosen$lc_id), as.character(carbon_stocks$lc_id))
  valid <- !is.na(rows)
  valid[valid] <- fillable[rows[valid]]
  values[rows[valid]] <- chosen$default[valid]

  updated <- carbon_stocks[c("lc_id", "c")]
  updated$c <- values
  list(
    carbon_stocks = updated,
    applied_details = data.frame(
      label = chosen$label[valid],
      lookup_class = chosen$lookup_class[valid],
      default = chosen$default[valid],
      stringsAsFactors = FALSE
    ),
    not_applied = nrow(chosen) - sum(valid)
  )
}
