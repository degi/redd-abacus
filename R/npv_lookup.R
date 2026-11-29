npv_reference_values <- data.frame(
  key = c(
    "Natural forest", "Natural forest", "Natural forest",
    "Secondary forest", "Secondary forest", "Secondary forest",
    "Oil palm", "Oil palm", "Oil palm", "Oil palm", "Oil palm",
    rep("Annual cropland", 10),
    "Paddy or rice field", "Paddy or rice field", "Paddy or rice field",
    rep("Perennial tree crops", 4),
    "Homegarden", "Homegarden",
    rep("Agroforestry", 9),
    "Social forestry", "Social forestry", "Social forestry",
    rep("Pasture or grassland", 4),
    "Timber plantation", "Timber plantation", "Timber plantation"
  ),
  value = c(
    0, 31, 5100,
    300, 500, mean(c(1337, 2693)),
    7973, 9581, mean(c(3835, 9630)), mean(c(-3959, -2198)), 245,
    1958, 1793, 1749, 1599, 1047, 1529, mean(c(884, 14380)),
    mean(c(3207, 13324)), 302, 409,
    3385, 1917.1, 8012.3,
    1897, 1522, 265, 1787,
    649, 3537.36,
    2231, 300, 120, 1528, 1293, 2774, 9190, 1733, 7394,
    4854, 18872, 33046.36,
    13, 25, 618, 336,
    11932, 50424, 20654.70
  ),
  source = c(
    "Wulan et al. (2012)", "White and Minang (2011)", "Yaron (1998)",
    "White and Minang (2011)", "White and Minang (2011)",
    "Muñiz-Miret et al. (1996)",
    "Wulan et al. (2012)", "Tata et al. (2012)", "Butler et al. (2009)",
    "Yaron (1998)", "White and Minang (2011)",
    rep("Lan et al. (2016)", 4),
    rep("Predo and Francisco (2008)", 2),
    "Araya and Hofstad (2016)", "Araya and Hofstad (2016)",
    "White and Minang (2011)", "White and Minang (2011)",
    "Wulan et al. (2012)",
    "Alam et al. (2022)", "Alam et al. (2022)",
    "Wulan et al. (2012)", "Wulan et al. (2012)",
    "Wulan et al. (2012)", "Sutawijaya et al. (2025)",
    "Tata et al. (2012)",
    "Minale et al. (2020)",
    "Tata et al. (2012)", "White and Minang (2011)",
    "White and Minang (2011)", "Lan et al. (2016)",
    "Lan et al. (2016)", rep("Predo and Francisco (2008)", 6),
    "Pamungkas et al. (2026)",
    "Predo and Francisco (2008)", "Predo and Francisco (2008)",
    "White and Minang (2011)", "White and Minang (2011)",
    "Predo and Francisco (2008)", "Predo and Francisco (2008)",
    "Ribeiro et al. (2018)"
  ),
  note = c(
    "Natural forest assumed to have zero private NPV in the source; 12.56%, 25 years, 2012.",
    "Illustrative Peru example; 5%, 30 years; cost basis and price year not stated.",
    "Midpoint of £1,715–4,440 converted to US$; social NPV, 10%, 32 years, 1998.",
    "Logged forest example; 5%, 30 years; cost basis and price year not stated.",
    "Heavily logged forest example; 5%, 30 years; cost basis and price year not stated.",
    "Midpoint of US$1,337–2,693 ha⁻¹ for managed açaí secondary forests across distances from market; 15%; horizon and price year not stated.",
    "Private NPV; 12.56%, 25 years, March 2012.",
    "Private NPV; 6.5%, 25-year scenario, 2010.",
    "Midpoint of US$3,835–9,630; conversion scenario, publication-year prices unspecified and cost basis unconfirmed.",
    "Midpoint of −£2,389 to −£1,326 converted to US$; social NPV, 10%, 32 years, 1998.",
    "Illustrative Peru example; 5%, 30 years; cost basis and price year not stated.",
    "Private NPV; 6.5%, 7 years, 2013 survey data.",
    "Private NPV; 9%, 7 years, 2013 survey data.",
    "Private NPV; 6.5%, 7 years, 2013 survey data.",
    "Private NPV; 9%, 7 years, 2013 survey data.",
    "25%, 20 years, 2007 prices; cost basis not confirmed.",
    "10%, 20 years, 2007 prices; cost basis not confirmed.",
    "Midpoint of the reported lowland cropland interquartile range; 5.3% real; horizon implied perpetual; private cost.",
    "Midpoint of the reported highland cropland interquartile range; 5.3% real; horizon implied perpetual; private cost.",
    "Eight-year fallow example; 5%, 30 years; cost basis and price year not stated.",
    "Three-year fallow example; 5%, 30 years; cost basis and price year not stated.",
    "Private NPV; 12.56%, 25 years, March 2012.",
    "Conventional rice farm growing boro and aman; financial NPV, 9%, 5 years, survey-time prices not stated.",
    "Integrated rice-prawn-vegetable farm; financial NPV, 9%, 5 years, survey-time prices not stated.",
    "Private NPV; 12.56%, 25 years, March 2012.",
    "Private NPV; 12.56%, 25 years, March 2012.",
    "Private NPV; 12.56%, 25 years, March 2012.",
    "15%, 25 years; publication-year prices, price year not stated; private farm-level NPV.",
    "Private NPV; discount rate and horizon not stated, 2010.",
    "Multistory homegarden agroforestry; NPV reported as US$ 3,537.36 ha⁻¹. Discount rate, horizon, and price year not stated.",
    "Cocoa agroforestry; private NPV; discount rate and horizon not stated, 2010.",
    "Agroforest 1; 5%, 30 years; cost basis and price year not stated.",
    "Agroforest 2; 5%, 30 years; cost basis and price year not stated.",
    "Acacia interplanted with cassava; 6.5%, 7 years, 2013 survey data.",
    "Acacia interplanted with cassava; 9%, 7 years, 2013 survey data.",
    "Maize alley cropping with timber hedgerows; 25%, 20 years, 2007 prices.",
    "Maize alley cropping with timber hedgerows; 10%, 20 years, 2007 prices.",
    "Timber with pasture; 25%, 20 years, 2007 prices.",
    "Timber with pasture; 10%, 20 years, 2007 prices.",
    "Social forestry; 25%, 20 years, 2007 prices; system type is broad.",
    "Social forestry; 10%, 20 years, 2007 prices; system type is broad.",
    "Social-forestry agroforestry net present benefit; 12%, 21 years; IDR converted at 2026-11-04 exchange rate; price year not stated.",
    "Pasture; 25%, 20 years, 2007 prices; cost basis not confirmed.",
    "Pasture; 10%, 20 years, 2007 prices; cost basis not confirmed.",
    "Improved pasture example; 5%, 30 years; cost basis and price year not stated.",
    "Low-productivity pasture example; 5%, 30 years; cost basis and price year not stated.",
    "Timber plantation; 25%, 20 years, 2007 prices; cost basis not confirmed.",
    "Timber plantation; 10%, 20 years, 2007 prices; cost basis not confirmed.",
    "Midpoint of R$25,053–125,780 ha⁻¹ across management regimes; converted at the 2018 annual-average exchange rate. NPV period 20 years; discount rate varied; price year not stated."
  ),
  stringsAsFactors = FALSE
)

npv_agroforestry_values <- npv_reference_values[
  npv_reference_values$key == "Homegarden",
  ,
  drop = FALSE
]
npv_agroforestry_values$key <- "Agroforestry"
npv_agroforestry_values$note <- paste(
  npv_agroforestry_values$note,
  "Included in the broad agroforestry proxy."
)
npv_reference_values <- rbind(npv_reference_values, npv_agroforestry_values)

npv_agriculture_members <- c(
  "Annual cropland", "Paddy or rice field", "Perennial tree crops",
  "Oil palm", "Agroforestry"
)
npv_agriculture_values <- npv_reference_values[
  npv_reference_values$key %in% npv_agriculture_members,
  ,
  drop = FALSE
]
npv_agriculture_values$key <- "Agriculture"
npv_agriculture_values$note <- paste(
  npv_agriculture_values$note,
  "Included in the broad agriculture proxy."
)
npv_reference_values <- rbind(npv_reference_values, npv_agriculture_values)

npv_general_lookup <- do.call(
  rbind,
  lapply(split(npv_reference_values, npv_reference_values$key), function(rows) {
    data.frame(
      key = rows$key[[1]],
      default = stats::median(rows$value),
      minimum = min(rows$value),
      maximum = max(rows$value),
      references = length(unique(rows$source)),
      values_used = nrow(rows),
      sources = paste(unique(rows$source), collapse = ", "),
      source_details = paste(
        unique(paste0(
          rows$source,
          " (US$ ",
          formatC(rows$value, format = "f", digits = 2),
          " ha⁻¹): ",
          rows$note
        )),
        collapse = "; "
      ),
      basis = "Median of published per-hectare NPV values, in US$ ha⁻¹",
      note = paste(
        if (length(unique(rows$source)) < 3L) {
          "Limited evidence: fewer than three distinct references."
        } else "",
        "Broad global proxy; values span different rates, horizons, price years, and private/social bases.",
        "Not inflation-adjusted. Range-only observations contribute one midpoint.",
        "Published scenarios/sensitivity rates count as separate values, not independent studies.",
        if (identical(rows$key[[1]], "Agriculture")) {
          "Derived from annual cropland, paddy, perennial crops, oil palm, and agroforestry."
        } else if (identical(rows$key[[1]], "Oil palm")) {
          "Includes conversion-scenario values as well as farm/system NPV; signs and accounting bases differ."
        } else if (identical(rows$key[[1]], "Natural forest")) {
          "Includes an assumed-zero private value, an illustrative Peru example, and a social-cost estimate."
        } else ""
      ),
      stringsAsFactors = FALSE
    )
  })
)
rownames(npv_general_lookup) <- NULL

npv_general_aliases <- list(
  "Natural forest" = c("natural forest", "primary forest", "intact forest", "forest"),
  "Secondary forest" = c("secondary forest", "logged forest", "degraded forest"),
  "Oil palm" = c("oil palm", "palm oil plantation", "oil palm plantation"),
  "Annual cropland" = c(
    "annual cropland", "annual crop", "annual crops", "cropland",
    "maize", "corn", "cassava", "shifting cultivation"
  ),
  "Paddy or rice field" = c("paddy", "paddy field", "rice", "rice field", "rice paddy", "wet rice"),
  "Perennial tree crops" = c(
    "perennial tree crops", "clove", "clove plantation", "cacao", "cocoa", "coconut", "sago"
  ),
  "Homegarden" = c(
    "homegarden", "home garden", "mixed garden",
    "homegarden and mixed garden agroforestry"
  ),
  "Agroforestry" = c(
    "agroforestry", "agroforest", "cocoa agroforestry", "cacao agroforestry",
    "agroforest 1", "agroforest 2",
    "acacia cassava", "maize alley cropping", "timber with pasture",
    "silvopastoral", "mixed plantation", "mixed tree plantation",
    "mixed tree cropping"
  ),
  "Pasture or grassland" = c(
    "pasture", "pastureland", "grassland", "improved pasture", "grazing land"
  ),
  "Timber plantation" = c("timber plantation", "forest plantation", "tree plantation"),
  "Social forestry" = c("social forestry"),
  "Agriculture" = c("agriculture", "agricultural land", "agricultural area")
)

match_npv_default <- function(label, threshold = 0.78, minimum_margin = 0.08) {
  normalized_label <- normalize_carbon_stock_label(label)
  if (!nzchar(normalized_label)) {
    return(list(status = "unmatched", key = NA_character_, score = 0))
  }

  normalized_aliases <- lapply(names(npv_general_aliases), function(key) {
    vapply(c(key, npv_general_aliases[[key]]), normalize_carbon_stock_label, character(1))
  })
  names(normalized_aliases) <- names(npv_general_aliases)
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

  scores <- vapply(names(npv_general_aliases), function(key) {
    candidates <- unique(c(key, npv_general_aliases[[key]]))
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

npv_default_candidates <- function(label, minimum_score = 0.45) {
  normalized_label <- normalize_carbon_stock_label(label)
  if (!nzchar(normalized_label)) return(data.frame())

  scores <- vapply(names(npv_general_aliases), function(key) {
    candidates <- unique(c(key, npv_general_aliases[[key]]))
    candidates <- vapply(candidates, normalize_carbon_stock_label, character(1))
    max(vapply(candidates, function(candidate) {
      carbon_stock_label_similarity(normalized_label, candidate)
    }, numeric(1)))
  }, numeric(1))
  scores <- sort(scores, decreasing = TRUE)
  scores <- scores[scores >= minimum_score]
  if (length(scores) == 0L) return(data.frame())

  index <- match(names(scores), npv_general_lookup$key)
  data.frame(
    key = names(scores),
    score = unname(scores),
    default = npv_general_lookup$default[index],
    minimum = npv_general_lookup$minimum[index],
    maximum = npv_general_lookup$maximum[index],
    basis = npv_general_lookup$basis[index],
    sources = npv_general_lookup$sources[index],
    stringsAsFactors = FALSE
  )
}

apply_npv_defaults <- function(npv_values, land_cover) {
  if (!is.data.frame(npv_values) || !all(c("lc_id", "npv") %in% names(npv_values))) {
    stop("NPV values must contain lc_id and npv columns.", call. = FALSE)
  }
  if (!is.data.frame(land_cover) || !all(c("lc_id", "label") %in% names(land_cover))) {
    stop("Land cover must contain lc_id and label columns.", call. = FALSE)
  }

  values <- suppressWarnings(as.numeric(npv_values$npv))
  needs_default <- is.na(values) | !is.finite(values) | values == 0
  land_cover_index <- match(as.character(npv_values$lc_id), as.character(land_cover$lc_id))
  labels <- as.character(land_cover$label[land_cover_index])
  matches <- lapply(labels, match_npv_default)
  statuses <- vapply(matches, function(result) result$status, character(1))
  keys <- vapply(matches, function(result) {
    if (identical(result$status, "matched")) result$key else NA_character_
  }, character(1))
  lookup_index <- match(keys, npv_general_lookup$key)
  apply_rows <- needs_default & !is.na(lookup_index)
  values[apply_rows] <- npv_general_lookup$default[lookup_index[apply_rows]]

  list(
    npv_values = data.frame(lc_id = npv_values$lc_id, npv = values),
    applied = sum(apply_rows),
    ambiguous = sum(needs_default & statuses == "ambiguous"),
    unmatched = sum(needs_default & statuses == "unmatched"),
    applied_details = data.frame(
      label = labels[apply_rows],
      lookup_class = keys[apply_rows],
      default = npv_general_lookup$default[lookup_index[apply_rows]],
      stringsAsFactors = FALSE
    ),
    suggestions = lapply(which(needs_default & is.na(lookup_index)), function(i) {
      candidates <- npv_default_candidates(labels[[i]])
      if (nrow(candidates) == 0L) return(NULL)
      suggestion <- candidates[1, , drop = FALSE]
      data.frame(
        row = i,
        lc_id = npv_values$lc_id[[i]],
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

apply_selected_npv_guesses <- function(npv_values, suggestions, selected) {
  if (length(selected) != nrow(suggestions)) {
    stop("Selected NPV guesses must match the suggestion rows.", call. = FALSE)
  }
  values <- suppressWarnings(as.numeric(npv_values$npv))
  rows <- which(selected)
  applied_rows <- integer()
  for (i in rows) {
    row_index <- suggestions$row[[i]]
    current <- values[[row_index]]
    if (is.na(current) || !is.finite(current) || current == 0) {
      values[[row_index]] <- suggestions$default[[i]]
      applied_rows <- c(applied_rows, i)
    }
  }
  list(
    npv_values = data.frame(lc_id = npv_values$lc_id, npv = values),
    applied_details = if (length(applied_rows) > 0) {
      data.frame(
        label = suggestions$label[applied_rows],
        lookup_class = suggestions$lookup_class[applied_rows],
        default = suggestions$default[applied_rows],
        stringsAsFactors = FALSE
      )
    } else data.frame(),
    not_applied = length(rows) - length(applied_rows)
  )
}
