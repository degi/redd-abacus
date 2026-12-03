blend_hex_colors <- function(hex_vec) {
  hex_vec <- hex_vec[!is.na(hex_vec) & nzchar(hex_vec)]
  if (length(hex_vec) == 0) return("#808080")
  if (length(hex_vec) == 1) return(hex_vec[1])
  rgb_mat <- tryCatch(grDevices::col2rgb(hex_vec), error = function(e) NULL)
  if (is.null(rgb_mat) || ncol(rgb_mat) == 0) return(hex_vec[1])
  avg <- rowMeans(rgb_mat)
  grDevices::rgb(avg[1], avg[2], avg[3], maxColorValue = 255)
}
## Helpers that turn redd-abacus map/table state into the abacus() object
## expected by abacuslib's scenario_editor and lc_area_chart widgets.

as_iso_date <- function(d, default_year = 2000) {
  if (is.null(d) || length(d) == 0 || is.na(d[[1]])) {
    return(as.Date(paste0(default_year, "-07-01")))
  }
  val <- d[[1]]
  if (inherits(val, "Date")) return(val)
  if (is.numeric(val)) return(as.Date(paste0(as.integer(val), "-07-01")))
  str <- as.character(val)
  if (grepl("^[0-9]{4}$", str)) return(as.Date(paste0(str, "-07-01")))
  res <- tryCatch(as.Date(str, "%d-%b-%Y"), error = function(e) NA)
  if (!is.na(res)) return(res)
  res <- tryCatch(as.Date(str), error = function(e) NA)
  if (!is.na(res)) return(res)
  as.Date(paste0(default_year, "-07-01"))
}

unwrap_abacus_project <- function(data, project_id = 1L) {
  if (is.null(data)) return(NULL)
  ver <- data$version
  if (is.null(ver)) ver <- attr(data, "version")
  if (!is.null(ver) && as.integer(ver)[[1]] == 1L && !is.null(data$project_list)) {
    pid <- suppressWarnings(as.integer(project_id))
    if (is.na(pid) || pid < 1L || pid > length(data$project_list)) pid <- 1L
    p <- data$project_list[[pid]]
    if (is.null(p)) return(data)
    p$version <- 1
    return(p)
  }
  data
}

## Compose multiple zonation maps into a composite zone table and assign composite zone_ids
build_composite_zone_data <- function(lc_ch, zone_map_ids, zone_legends = list()) {
  if (is.null(lc_ch) || !is.data.frame(lc_ch) || nrow(lc_ch) == 0) {
    empty_zone <- data.frame(zone_id = 0L, label = "All zones", description = "", stringsAsFactors = FALSE)
    return(list(zone_df = empty_zone, lc_ch = lc_ch))
  }
  if (is.null(zone_map_ids) || length(zone_map_ids) == 0) {
    ch <- lc_ch
    ch$zone_id <- 0L
    empty_zone <- data.frame(zone_id = 0L, label = "All zones", description = "", stringsAsFactors = FALSE)
    return(list(zone_df = empty_zone, lc_ch = ch))
  }
  if (length(zone_map_ids) == 1L) {
    zid <- zone_map_ids[[1]]
    ch <- lc_ch
    col <- paste0("zone_", zid)
    if (!(col %in% names(ch))) {
      cols <- grep("^zone_", names(ch), value = TRUE)
      col <- if (length(cols) > 0) cols[[1]] else NULL
    }
    raw_z <- if (!is.null(col) && col %in% names(ch)) ch[[col]] else 0L
    raw_z <- suppressWarnings(as.integer(raw_z))
    raw_z[is.na(raw_z)] <- 0L
    ch$zone_id <- raw_z
    leg <- if (!is.null(zone_legends)) zone_legends[[zid]] else NULL
    if (!is.null(leg) && is.data.frame(leg) && nrow(leg) > 0 && "zone_id" %in% names(leg)) {
      zone_df <- leg
    } else {
      u_ids <- sort(unique(ch$zone_id))
      zone_df <- data.frame(
        zone_id = u_ids,
        label = ifelse(u_ids == 0L, "All zones", paste("Zone", u_ids)),
        description = "",
        stringsAsFactors = FALSE
      )
    }
    return(list(zone_df = zone_df, lc_ch = ch))
  }
  ch <- lc_ch
  zcols <- paste0("zone_", zone_map_ids)
  zcols <- zcols[zcols %in% names(ch)]
  if (length(zcols) == 0) zcols <- grep("^zone_", names(ch), value = TRUE)
  if (length(zcols) <= 1) {
    return(build_composite_zone_data(lc_ch, if (length(zcols) == 1) sub("^zone_", "", zcols) else character(0), zone_legends))
  }
  for (zc in zcols) ch[[zc]] <- suppressWarnings(as.integer(ch[[zc]]))
  combo_df <- unique(ch[, zcols, drop = FALSE])
  has_valid <- rowSums(!is.na(combo_df) & combo_df != 0L) > 0
  combo_df <- combo_df[has_valid, , drop = FALSE]
  if (nrow(combo_df) == 0) {
    ch$zone_id <- 0L
    empty_zone <- data.frame(zone_id = 0L, label = "All zones", description = "", stringsAsFactors = FALSE)
    return(list(zone_df = empty_zone, lc_ch = ch))
  }
  ord_args <- lapply(zcols, function(col) combo_df[[col]])
  combo_df <- combo_df[do.call(order, ord_args), , drop = FALSE]
  rownames(combo_df) <- NULL
  labels <- character(nrow(combo_df))
  colors <- character(nrow(combo_df))
  for (i in seq_len(nrow(combo_df))) {
    parts <- character(0)
    col_parts <- character(0)
    for (zc in zcols) {
      mid <- sub("^zone_", "", zc)
      val <- combo_df[i, zc]
      mleg <- if (!is.null(zone_legends)) zone_legends[[mid]] else NULL
      plabel <- NULL
      pcolor <- NULL
      if (!is.null(mleg) && is.data.frame(mleg) && "zone_id" %in% names(mleg)) {
        midx <- which(mleg$zone_id == val)
        if (length(midx) > 0) {
          if ("label" %in% names(mleg)) plabel <- as.character(mleg$label[midx[1]])
          if ("color" %in% names(mleg)) pcolor <- as.character(mleg$color[midx[1]])
        }
      }
      if (is.null(plabel) || !nzchar(plabel)) plabel <- if (is.na(val) || val == 0L) "Other" else paste0("Zone ", val)
      parts <- c(parts, plabel)
      if (!is.null(pcolor) && !is.na(pcolor) && nzchar(pcolor)) {
        col_parts <- c(col_parts, pcolor)
      }
    }
    labels[i] <- paste(parts, collapse = " - ")
    # Combine colors from the applied zonation maps
    colors[i] <- if (length(col_parts) > 0) blend_hex_colors(col_parts) else NA_character_
  }
  combo_df$composite_id <- seq_len(nrow(combo_df))
  combo_df$composite_label <- labels
  combo_df$composite_color <- colors

  missing_c <- is.na(colors) | !nzchar(colors)
  if (any(missing_c)) {
    fallback_pal <- grDevices::hcl.colors(sum(missing_c), "Viridis")
    colors[missing_c] <- fallback_pal
    combo_df$composite_color[missing_c] <- fallback_pal
  }

  key_ch <- do.call(paste, c(lapply(zcols, function(col) ch[[col]]), sep = "\001"))
  key_combo <- do.call(paste, c(lapply(zcols, function(col) combo_df[[col]]), sep = "\001"))
  m_idx <- match(key_ch, key_combo)
  ch$zone_id <- ifelse(is.na(m_idx), 0L, combo_df$composite_id[m_idx])
  zone_df <- data.frame(
    zone_id = combo_df$composite_id,
    label = combo_df$composite_label,
    description = "",
    color = colors,
    stringsAsFactors = FALSE
  )
    list(zone_df = zone_df, lc_ch = ch)
}

## Collapse the changes table into the zone_id / scenario_id / iteration_id layout
normalize_landcover_change <- function(lc_ch) {
  if (is.null(lc_ch) || !is.data.frame(lc_ch) || nrow(lc_ch) == 0) {
    return(NULL)
  }
  ch <- lc_ch
  if (!("zone_id" %in% names(ch))) {
    zone_cols <- grep("^zone_", names(ch), value = TRUE)
    if (length(zone_cols) == 1L) {
      ch$zone_id <- ch[[zone_cols[[1]]]]
    } else if (length(zone_cols) > 1L) {
      comp <- build_composite_zone_data(ch, sub("^zone_", "", zone_cols), NULL)
      ch <- comp$lc_ch
    } else {
      ch$zone_id <- 0L
    }
  }
  ch$zone_id <- suppressWarnings(as.integer(ch$zone_id))
  ch$zone_id[is.na(ch$zone_id)] <- 0L
  if (!("scenario_id" %in% names(ch))) ch$scenario_id <- 0L
  if (!("iteration_id" %in% names(ch))) ch$iteration_id <- 0L
  ch$scenario_id <- suppressWarnings(as.integer(ch$scenario_id))
  ch$iteration_id <- suppressWarnings(as.integer(ch$iteration_id))
  ch$scenario_id[is.na(ch$scenario_id)] <- 0L
  ch$iteration_id[is.na(ch$iteration_id)] <- 0L
  ch$lc1_id <- suppressWarnings(as.integer(ch$lc1_id))
  ch$lc2_id <- suppressWarnings(as.integer(ch$lc2_id))
  ch$area <- suppressWarnings(as.numeric(ch$area))
  ch <- ch[!is.na(ch$lc1_id) & !is.na(ch$lc2_id) & !is.na(ch$area) & ch$area > 0, , drop = FALSE]
  if (nrow(ch) == 0) return(NULL)
  ch[, c("zone_id", "lc1_id", "lc2_id", "area", "scenario_id", "iteration_id"), drop = FALSE]
}

normalize_zone_table <- function(zone_df, zone_ids) {
  zone_ids <- sort(unique(as.integer(zone_ids)))
  if (length(zone_ids) == 0) zone_ids <- 0L
  zn <- zone_df
  if (!is.null(zn) && is.data.frame(zn) && nrow(zn) > 0 && "zone_id" %in% names(zn)) {
    zn$zone_id <- suppressWarnings(as.integer(zn$zone_id))
    if (!("label" %in% names(zn))) zn$label <- paste("Zone", zn$zone_id)
    if (!("description" %in% names(zn))) zn$description <- ""
    missing <- setdiff(zone_ids, zn$zone_id)
    if (length(missing) > 0) {
      extra <- data.frame(
        zone_id = missing,
        label = ifelse(missing == 0L, "All zones", paste("Zone", missing)),
        description = "",
        stringsAsFactors = FALSE
      )
      keep <- intersect(names(zn), names(extra))
      extra <- extra[, keep, drop = FALSE]
      for (nm in setdiff(names(zn), names(extra))) {
        extra[[nm]] <- if (nm == "color") "#888888" else NA
      }
      extra <- extra[, names(zn), drop = FALSE]
      zn <- rbind(zn, extra)
    }
    zn <- zn[zn$zone_id %in% zone_ids, , drop = FALSE]
    if (nrow(zn) > 0) return(zn)
  }
  data.frame(
    zone_id = zone_ids,
    label = ifelse(zone_ids == 0L, "All zones", paste("Zone", zone_ids)),
    description = "",
    stringsAsFactors = FALSE
  )
}

normalize_carbonstock <- function(carbonstock, landcover) {
  cs <- carbonstock
  if (is.null(cs) || !is.data.frame(cs) || nrow(cs) == 0) {
    cs <- data.frame(lc_id = landcover$lc_id, c = 0, stringsAsFactors = FALSE)
  }
  if (!("lc_id" %in% names(cs))) cs$lc_id <- landcover$lc_id[seq_len(nrow(cs))]
  if (!("c" %in% names(cs))) cs$c <- 0
  cs$c <- suppressWarnings(as.numeric(cs$c))
  cs$c[is.na(cs$c)] <- 0
  cs$lc_id <- suppressWarnings(as.integer(cs$lc_id))
  cs$scenario_id <- 0L
  cs$iteration_id <- 0L
  if (!("zone_id" %in% names(cs))) cs$zone_id <- 0L
  cs$zone_id <- suppressWarnings(as.integer(cs$zone_id))
  cs$zone_id[is.na(cs$zone_id)] <- 0L
  cs
}

normalize_landcover <- function(landcover, lc_ch = NULL) {
  lc <- landcover
  if (is.null(lc) || !is.data.frame(lc) || nrow(lc) == 0 || !("lc_id" %in% names(lc))) {
    if (!is.null(lc_ch) && is.data.frame(lc_ch)) {
      all_lc <- sort(unique(c(lc_ch$lc1_id, lc_ch$lc2_id)))
      all_lc <- all_lc[!is.na(all_lc) & all_lc > 0]
      if (length(all_lc) > 0) {
        lc <- data.frame(
          lc_id = all_lc,
          label = paste0("Landcover_", all_lc),
          description = "",
          color = "#808080",
          stringsAsFactors = FALSE
        )
      }
    }
  }
  if (is.null(lc) || !is.data.frame(lc) || nrow(lc) == 0) return(NULL)
  lc$lc_id <- suppressWarnings(as.integer(lc$lc_id))
  if (!("label" %in% names(lc))) lc$label <- paste0("Landcover_", lc$lc_id)
  lc$label[is.na(lc$label) | !nzchar(as.character(lc$label))] <- paste0("Landcover_", lc$lc_id[is.na(lc$label) | !nzchar(as.character(lc$label))])
  if (!("description" %in% names(lc))) lc$description <- ""
  if (!("color" %in% names(lc))) lc$color <- "#808080"
  lc
}

#' Update land cover colors and labels in a landcover data frame using a reference landcover table
update_landcover_colors <- function(lc_df, new_lc_df) {
  if (is.null(lc_df)) return(new_lc_df)
  if (is.null(new_lc_df)) return(lc_df)
  if (!is.data.frame(lc_df) && is.list(lc_df) && length(lc_df) > 0) {
    lc_df <- tryCatch(as.data.frame(lc_df, stringsAsFactors = FALSE), error = function(e) lc_df)
  }
  if (!is.data.frame(new_lc_df) && is.list(new_lc_df) && length(new_lc_df) > 0) {
    new_lc_df <- tryCatch(as.data.frame(new_lc_df, stringsAsFactors = FALSE), error = function(e) new_lc_df)
  }
  if (!is.data.frame(lc_df) || nrow(lc_df) == 0) return(new_lc_df)
  if (!is.data.frame(new_lc_df) || nrow(new_lc_df) == 0) return(lc_df)
  if (!("color" %in% names(lc_df))) lc_df$color <- "#808080"
  m <- match(as.character(lc_df$lc_id), as.character(new_lc_df$lc_id))
  valid <- !is.na(m)
  if (any(valid)) {
    if ("color" %in% names(new_lc_df)) {
      lc_df$color[valid] <- as.character(new_lc_df$color[m[valid]])
    }
    if ("label" %in% names(new_lc_df)) {
      new_lbls <- as.character(new_lc_df$label[m[valid]])
      has_lbl <- !is.na(new_lbls) & nzchar(trimws(new_lbls))
      if (any(has_lbl)) {
        if (!("label" %in% names(lc_df))) lc_df$label <- paste0("Landcover_", lc_df$lc_id)
        valid_idx <- which(valid)[has_lbl]
        lc_df$label[valid_idx] <- new_lbls[has_lbl]
      }
    }
    if ("description" %in% names(new_lc_df)) {
      if (!("description" %in% names(lc_df))) lc_df$description <- ""
      lc_df$description[valid] <- as.character(new_lc_df$description[m[valid]])
    }
  }
  lc_df
}

#' Build an abacuslib-ready project from the app's current tables.
prepare_projection_abacus <- function(landcover,
                                      landcover_change,
                                      zone = NULL,
                                      carbonstock = NULL,
                                      date1 = NULL,
                                      date2 = NULL,
                                      n_iteration = 4L,
                                      other_emission_factor = NULL) {
  ch <- normalize_landcover_change(landcover_change)
  if (is.null(ch)) return(NULL)
  lc <- normalize_landcover(landcover, ch)
  if (is.null(lc)) return(NULL)
  zn <- normalize_zone_table(zone, ch$zone_id)
  cs <- normalize_carbonstock(carbonstock, lc)
  ot <- other_emission_factor
  if (!is.null(ot) && is.data.frame(ot) && nrow(ot) == 0) ot <- NULL
  d1 <- as_iso_date(date1, 2000)
  d2 <- as_iso_date(date2, 2010)
  n_it <- suppressWarnings(as.integer(n_iteration))
  if (is.na(n_it) || n_it < 1L) n_it <- 4L

  if (exists("abacus", mode = "function")) {
    ab_fn <- get("abacus", mode = "function")
    return(ab_fn(
      date1 = d1,
      date2 = d2,
      landcover = lc,
      landcover_change = ch,
      zone = zn,
      carbonstock = cs,
      n_iteration = n_it,
      other_emission_factor = ot
    ))
  }
  if (requireNamespace("abacuslib", quietly = TRUE)) {
    return(abacuslib::abacus(
      date1 = d1,
      date2 = d2,
      landcover = lc,
      landcover_change = ch,
      zone = zn,
      carbonstock = cs,
      n_iteration = n_it,
      other_emission_factor = ot
    ))
  }

  structure(
    list(
      project = list(
        title = NULL,
        description = NULL,
        date1 = d1,
        date2 = d2,
        n_iteration = n_it
      ),
      landcover = lc,
      landcover_change = ch,
      zone = zn,
      carbonstock = cs,
      other_emission_factor = ot,
      scenario = NULL,
      costbenefit = NULL,
      version = 2
    ),
    class = "abacus"
  )
}





#' Convert lc_trend_data to an abacus data object for lc_area_chart
#'
#' When supplied with actual observed areas from uploaded maps, this builds
#' an abacus object carrying `observed_areas` (with actual map years and areas).
#' The widget displays this observed data as it is without interpolation or
#' forward projection, showing only the years of available data on the axis.
#'
#' @param trend_df    data.frame from v$lc_trend_data (columns: id, area, year, label, map_id)
#' @param lc_list_df  data.frame from v$lc_list_df   (columns: lc_id, label, color, description)
#' @param lc_changes  optional data.frame of land cover changes (e.g. from v$lc_changes_df)
#' @param n_iteration integer projection iterations (optional)
#' @return abacus object (with `observed_areas` and `available_years`) or NULL
trend_to_abacus <- function(trend_df, lc_list_df = NULL, lc_changes = NULL, n_iteration = NULL) {
  if (is.null(trend_df) || !is.data.frame(trend_df) || nrow(trend_df) == 0) return(NULL)

  years <- sort(unique(trend_df$year))
  if (length(years) < 2) return(NULL)

  # ---- landcover table ----
  lc_ids <- sort(unique(trend_df$id))
  if (!is.null(lc_list_df) && is.data.frame(lc_list_df) && nrow(lc_list_df) > 0) {
    lc <- lc_list_df[lc_list_df$lc_id %in% lc_ids, , drop = FALSE]
    missing_ids <- setdiff(lc_ids, lc$lc_id)
    if (length(missing_ids) > 0) {
      extra <- data.frame(
        lc_id       = missing_ids,
        label       = paste0("LC_", missing_ids),
        description = "",
        color       = "#808080",
        stringsAsFactors = FALSE
      )
      shared_cols <- intersect(names(lc), names(extra))
      lc <- rbind(lc[, shared_cols, drop = FALSE], extra[, shared_cols, drop = FALSE])
    }
  } else {
    lc <- data.frame(
      lc_id       = lc_ids,
      label       = paste0("LC_", lc_ids),
      description = "",
      color       = "#808080",
      stringsAsFactors = FALSE
    )
  }

  # ---- landcover_change (identity transitions at year 1 for structure validity) ----
  yr0_df <- trend_df[trend_df$year == years[1], , drop = FALSE]
  lc_ch <- data.frame(
    zone_id      = 0L,
    lc1_id       = as.integer(yr0_df$id),
    lc2_id       = as.integer(yr0_df$id),
    area         = as.numeric(yr0_df$area),
    scenario_id  = 0L,
    iteration_id = 0L,
    stringsAsFactors = FALSE
  )
  lc_ch <- lc_ch[is.finite(lc_ch$area) & lc_ch$area > 0, , drop = FALSE]

  # ---- observed_areas: exact observed data across all uploaded map years ----
  obs_rows <- do.call(rbind, lapply(seq_along(years), function(i) {
    yr <- years[i]
    yr_df <- trend_df[trend_df$year == yr, , drop = FALSE]
    data.frame(
      iteration = as.integer(yr),
      year      = as.integer(yr),
      zone_id   = 0L,
      lc1_id    = as.integer(yr_df$id),
      area      = as.numeric(yr_df$area),
      stringsAsFactors = FALSE
    )
  }))
  obs_rows <- obs_rows[is.finite(obs_rows$area) & obs_rows$area >= 0, , drop = FALSE]

  # ---- zone ----
  zone <- data.frame(
    zone_id     = 0L,
    label       = "All zones",
    description = "",
    stringsAsFactors = FALSE
  )

  d1 <- as.Date(paste0(years[1], "-07-01"))
  d2 <- as.Date(paste0(years[2], "-07-01"))

  ab <- prepare_projection_abacus(
    landcover        = lc,
    landcover_change = lc_ch,
    zone             = zone,
    carbonstock      = NULL,
    date1            = d1,
    date2            = d2,
    n_iteration      = as.integer(length(years) - 1L),
    other_emission_factor = NULL
  )

  if (!is.null(ab)) {
    ab$observed_areas <- obs_rows
    ab$available_years <- as.integer(years)
  }
  ab
}

#' Normalize scenario TPM data frame columns
#'
#' @param sc_tpm Optional scenario TPM data.frame or list of records.
#' @return Cleaned data.frame or NULL.
normalize_scenario_tpm_df <- function(sc_tpm) {
  if (is.null(sc_tpm) || length(sc_tpm) == 0) return(NULL)
  if (!is.data.frame(sc_tpm)) {
    sc_tpm <- tryCatch(do.call(rbind, lapply(sc_tpm, as.data.frame, stringsAsFactors = FALSE)), error = function(e) NULL)
  }
  if (is.null(sc_tpm) || !is.data.frame(sc_tpm) || nrow(sc_tpm) == 0) return(NULL)
  if (!all(c("lc1_id", "lc2_id", "r") %in% names(sc_tpm))) return(NULL)

  df <- sc_tpm
  if (!("zone_id" %in% names(df))) df$zone_id <- 0L
  if (!("iteration" %in% names(df))) df$iteration <- 0L
  df$zone_id <- suppressWarnings(as.integer(df$zone_id))
  df$zone_id[is.na(df$zone_id)] <- 0L
  df$lc1_id <- suppressWarnings(as.integer(df$lc1_id))
  df$lc2_id <- suppressWarnings(as.integer(df$lc2_id))
  df$r <- suppressWarnings(as.numeric(df$r))
  df$iteration <- suppressWarnings(as.integer(df$iteration))
  df$iteration[is.na(df$iteration)] <- 0L
  df <- df[!is.na(df$lc1_id) & !is.na(df$lc2_id) & is.finite(df$r), , drop = FALSE]
  if (nrow(df) == 0) NULL else df
}

#' Expand baseline TPM and area tables to support all scenario transitions
#'
#' Mirrors `ensure_baseline_supports_scenario()` in `abacus.js`: adds zero-rate
#' transitions for new `(zone_id, lc1_id, lc2_id)` pairs, persistent self-transitions
#' (`r = 1`) for new destination land covers, and zero-area rows for new categories.
#'
#' @param base_tpm Baseline TPM data.frame (zone_id, lc1_id, lc2_id, r).
#' @param lc_area Initial land cover area data.frame (zone_id, lc1_id, area).
#' @param sc_tpm_df Normalized scenario TPM data.frame.
#' @return List with updated `base_tpm` and `lc_area`.
ensure_baseline_supports_scenario_r <- function(base_tpm, lc_area, sc_tpm_df) {
  if (is.null(sc_tpm_df) || nrow(sc_tpm_df) == 0) {
    return(list(base_tpm = base_tpm, lc_area = lc_area))
  }
  base_zones <- unique(base_tpm$zone_id)
  expand_zero <- length(base_zones) > 0 && !(0L %in% base_zones)

  expanded <- lapply(seq_len(nrow(sc_tpm_df)), function(idx) {
    zid_sc <- sc_tpm_df$zone_id[idx]
    tz <- if (zid_sc == 0L && expand_zero) base_zones else zid_sc
    data.frame(
      zone_id = tz,
      lc1_id = sc_tpm_df$lc1_id[idx],
      lc2_id = sc_tpm_df$lc2_id[idx],
      stringsAsFactors = FALSE
    )
  })
  pairs <- unique(do.call(rbind, expanded))

  orig_out_keys <- paste(base_tpm$zone_id, base_tpm$lc1_id, sep = "_")
  tpm_keys <- paste(base_tpm$zone_id, base_tpm$lc1_id, base_tpm$lc2_id, sep = "_")
  pair_keys <- paste(pairs$zone_id, pairs$lc1_id, pairs$lc2_id, sep = "_")
  miss_tpm <- !(pair_keys %in% tpm_keys)
  if (any(miss_tpm)) {
    add_tpm <- pairs[miss_tpm, , drop = FALSE]
    add_tpm$r <- 0
    base_tpm <- rbind(base_tpm, add_tpm[, c("zone_id", "lc1_id", "lc2_id", "r"), drop = FALSE])
  }

  tpm_keys_after <- paste(base_tpm$zone_id, base_tpm$lc1_id, base_tpm$lc2_id, sep = "_")
  dest_pairs <- unique(pairs[, c("zone_id", "lc2_id"), drop = FALSE])
  dest_keys <- paste(dest_pairs$zone_id, dest_pairs$lc2_id, sep = "_")
  self_keys <- paste(dest_pairs$zone_id, dest_pairs$lc2_id, dest_pairs$lc2_id, sep = "_")
  miss_dest_out <- !(dest_keys %in% orig_out_keys) & !(self_keys %in% tpm_keys_after)
  if (any(miss_dest_out)) {
    add_self <- data.frame(
      zone_id = dest_pairs$zone_id[miss_dest_out],
      lc1_id = dest_pairs$lc2_id[miss_dest_out],
      lc2_id = dest_pairs$lc2_id[miss_dest_out],
      r = 1,
      stringsAsFactors = FALSE
    )
    base_tpm <- rbind(base_tpm, add_self)
  }

  area_keys <- paste(lc_area$zone_id, lc_area$lc1_id, sep = "_")
  cand_area <- unique(rbind(
    data.frame(zone_id = pairs$zone_id, lc1_id = pairs$lc1_id, stringsAsFactors = FALSE),
    data.frame(zone_id = pairs$zone_id, lc1_id = pairs$lc2_id, stringsAsFactors = FALSE)
  ))
  cand_keys <- paste(cand_area$zone_id, cand_area$lc1_id, sep = "_")
  miss_area <- !(cand_keys %in% area_keys)
  if (any(miss_area)) {
    add_area <- cand_area[miss_area, , drop = FALSE]
    add_area$area <- 0
    lc_area <- rbind(lc_area, add_area[, c("zone_id", "lc1_id", "area"), drop = FALSE])
  }

  list(base_tpm = base_tpm, lc_area = lc_area)
}

#' Compute GHG flux emissions for projected transitions
#'
#' Aggregates emission factors across active sources per `(zone_id, lc_id)`
#' before zone fallback, matching `get_carbon_emission()` in `abacus.js`.
#'
#' @param all_transitions Data.frame of projected transitions (`zone_id`, `lc1_id`, `lc2_id`, `trans_area`).
#' @param abacus_data Abacus project list containing `other_emission_factor` and `project` dates.
#' @return Numeric vector of GHG flux emissions (`emission_other`).
compute_other_emission_r <- function(all_transitions, abacus_data) {
  n_rows <- nrow(all_transitions)
  if (n_rows == 0) return(numeric(0))
  ot_df <- abacus_data$other_emission_factor
  if (is.null(ot_df) || !is.data.frame(ot_df) || nrow(ot_df) == 0) {
    return(rep(0, n_rows))
  }

  d1 <- as_iso_date(if (!is.null(abacus_data$project)) abacus_data$project$date1 else NULL, 2000)
  d2 <- as_iso_date(if (!is.null(abacus_data$project)) abacus_data$project$date2 else NULL, 2010)
  weeks <- round(as.numeric(difftime(d2, d1, units = "days")) / 7)
  p_yr <- round(weeks / 52.25)
  if (is.na(p_yr) || p_yr <= 0) p_yr <- 1

  ot_clean <- ot_df
  if (!("zone_id" %in% names(ot_clean))) ot_clean$zone_id <- 0L
  ot_clean$zone_id <- suppressWarnings(as.integer(ot_clean$zone_id))
  ot_clean$zone_id[is.na(ot_clean$zone_id)] <- 0L
  ot_clean$lc_id <- suppressWarnings(as.integer(ot_clean$lc_id))
  ot_clean$efactor <- suppressWarnings(as.numeric(ot_clean$efactor))
  ot_clean <- ot_clean[!is.na(ot_clean$lc_id) & is.finite(ot_clean$efactor), , drop = FALSE]
  if (nrow(ot_clean) == 0) return(rep(0, n_rows))

  # Sum emission factors across all active sources for the same (zone_id, lc_id)
  ot_agg <- stats::aggregate(efactor ~ zone_id + lc_id, data = ot_clean, FUN = sum)
  ot_global <- ot_agg[ot_agg$zone_id == 0L, , drop = FALSE]
  k_ref <- paste(ot_agg$zone_id, ot_agg$lc_id, sep = "_")

  get_ef <- function(zids, lcids) {
    k_target <- paste(zids, lcids, sep = "_")
    m <- match(k_target, k_ref)
    ef <- ot_agg$efactor[m]
    na_idx <- which(is.na(ef))
    if (length(na_idx) > 0 && nrow(ot_global) > 0) {
      m0 <- match(lcids[na_idx], ot_global$lc_id)
      ef[na_idx] <- ot_global$efactor[m0]
    }
    ef[is.na(ef)] <- 0
    ef * p_yr
  }

  ef1 <- get_ef(all_transitions$zone_id, all_transitions$lc1_id)
  ef2 <- get_ef(all_transitions$zone_id, all_transitions$lc2_id)
  ((ef1 + ef2) * all_transitions$trans_area) / 2
}

#' Calculate REDD-Abacus baseline or scenario emissions directly in R
#'
#' Replicates the abacus.js projection and emission engine in R so that
#' projections and emissions can be computed independently for any scenario
#' without requiring the client-side htmlwidget to render.
#'
#' @param abacus_data An abacus object or list containing landcover_change,
#'   carbonstock, other_emission_factor, project (date1, date2, n_iteration).
#' @param scenario_tpm Optional data.frame of scenario TPM modifications
#'   (columns: zone_id, lc1_id, lc2_id, r, iteration).
#' @param n_iteration Optional integer number of projection iterations.
#' @return A list with `iteration_emission` and `lc_emission`.
calculate_abacus_emission <- function(abacus_data, scenario_tpm = NULL, n_iteration = NULL) {
  if (is.null(abacus_data)) return(NULL)
  ch <- abacus_data$landcover_change
  if (is.null(ch) || nrow(ch) == 0) return(NULL)

  base_data <- ch[ch$scenario_id == 0 & ch$iteration_id == 0 & !is.na(ch$area) & ch$area > 0, , drop = FALSE]
  if (nrow(base_data) == 0) return(NULL)

  lc_area <- stats::aggregate(area ~ zone_id + lc1_id, data = base_data, FUN = sum)

  base_tpm <- merge(base_data[, c("zone_id", "lc1_id", "lc2_id", "area")],
                    lc_area, by = c("zone_id", "lc1_id"), suffixes = c("", "_total"))
  base_tpm$r <- ifelse(base_tpm$area_total > 0, base_tpm$area / base_tpm$area_total, 0)
  base_tpm <- base_tpm[, c("zone_id", "lc1_id", "lc2_id", "r")]

  unique_zones <- unique(base_tpm$zone_id)
  extra_tpm <- list()
  extra_area <- list()
  for (zid in unique_zones) {
    z_tpm <- base_tpm[base_tpm$zone_id == zid, , drop = FALSE]
    u_lc1 <- unique(z_tpm$lc1_id)
    u_lc2 <- unique(z_tpm$lc2_id)
    diff_lc <- setdiff(u_lc2, u_lc1)
    if (length(diff_lc) > 0) {
      extra_tpm[[length(extra_tpm) + 1]] <- data.frame(
        zone_id = zid, lc1_id = diff_lc, lc2_id = diff_lc, r = 1, stringsAsFactors = FALSE
      )
      extra_area[[length(extra_area) + 1]] <- data.frame(
        zone_id = zid, lc1_id = diff_lc, area = 0, stringsAsFactors = FALSE
      )
    }
  }
  if (length(extra_tpm) > 0) {
    base_tpm <- rbind(base_tpm, do.call(rbind, extra_tpm))
    lc_area <- rbind(lc_area, do.call(rbind, extra_area))
  }

  n <- if (!is.null(n_iteration)) suppressWarnings(as.integer(n_iteration[1])) else NA_integer_
  if (is.na(n) || n < 1L) {
    n <- if (!is.null(abacus_data$project$n_iteration))
      suppressWarnings(as.integer(abacus_data$project$n_iteration[[1]]))
    else NA_integer_
    if (is.na(n) || n < 1L) n <- 4L
  }

  sc_tpm_df <- normalize_scenario_tpm_df(scenario_tpm)
  if (!is.null(sc_tpm_df) && nrow(sc_tpm_df) > 0) {
    supported <- ensure_baseline_supports_scenario_r(base_tpm, lc_area, sc_tpm_df)
    base_tpm <- supported$base_tpm
    lc_area <- supported$lc_area
  }

  current_area <- lc_area
  transitions_list <- list()

  # Pre-compute key presence in scenario TPM so zone 0 fallback matches abacus.js get_sc_r()
  sc_exact_keys <- if (!is.null(sc_tpm_df) && nrow(sc_tpm_df) > 0) {
    paste(sc_tpm_df$zone_id, sc_tpm_df$lc1_id, sc_tpm_df$lc2_id, sep = "_")
  } else character(0)

  for (i in 0:n) {
    step_df <- merge(base_tpm, current_area, by = c("zone_id", "lc1_id"), all.x = TRUE)
    step_df$area[is.na(step_df$area)] <- 0

    if (!is.null(sc_tpm_df) && nrow(sc_tpm_df) > 0) {
      step_exact_keys <- paste(step_df$zone_id, step_df$lc1_id, step_df$lc2_id, sep = "_")
      step_zero_keys <- paste(0L, step_df$lc1_id, step_df$lc2_id, sep = "_")
      has_exact_any <- step_exact_keys %in% sc_exact_keys

      sc_sub_idx <- which(sc_tpm_df$iteration <= i)
      if (length(sc_sub_idx) > 0) {
        sc_sub <- sc_tpm_df[sc_sub_idx, , drop = FALSE]
        sc_sub <- sc_sub[order(sc_sub$iteration, decreasing = TRUE), , drop = FALSE]
        sc_sub_keys <- paste(sc_sub$zone_id, sc_sub$lc1_id, sc_sub$lc2_id, sep = "_")

        target_keys <- ifelse(has_exact_any, step_exact_keys, step_zero_keys)
        match_idx <- match(target_keys, sc_sub_keys)
        has_match <- !is.na(match_idx)
        if (any(has_match)) {
          step_df$r[has_match] <- sc_sub$r[match_idx[has_match]]
        }
      }
    }

    step_df$trans_area <- step_df$area * step_df$r
    step_df$iteration <- i
    transitions_list[[i + 1]] <- step_df

    next_area <- stats::aggregate(trans_area ~ zone_id + lc2_id, data = step_df, FUN = sum)
    names(next_area)[names(next_area) == "lc2_id"] <- "lc1_id"
    names(next_area)[names(next_area) == "trans_area"] <- "area"
    current_area <- next_area
  }

  all_transitions <- do.call(rbind, transitions_list)

  cstock_df <- abacus_data$carbonstock
  if ((is.null(cstock_df) || !is.data.frame(cstock_df) || nrow(cstock_df) == 0) &&
      !is.null(abacus_data$landcover) && is.data.frame(abacus_data$landcover) &&
      "c" %in% names(abacus_data$landcover)) {
    cstock_df <- abacus_data$landcover
  }

  c_iter_map <- numeric(0)
  c_zone_map <- numeric(0)
  c_global_map <- numeric(0)
  if (!is.null(cstock_df) && is.data.frame(cstock_df) && nrow(cstock_df) > 0) {
    if ("scenario_id" %in% names(cstock_df)) {
      cstock_df <- cstock_df[cstock_df$scenario_id == 0 | is.na(cstock_df$scenario_id), , drop = FALSE]
    }
    if (nrow(cstock_df) > 0) {
      if (!("zone_id" %in% names(cstock_df))) cstock_df$zone_id <- 0L
      if (!("iteration_id" %in% names(cstock_df))) cstock_df$iteration_id <- 0L
      cstock_df$zone_id <- suppressWarnings(as.integer(cstock_df$zone_id))
      cstock_df$zone_id[is.na(cstock_df$zone_id)] <- 0L
      cstock_df$iteration_id <- suppressWarnings(as.integer(cstock_df$iteration_id))
      cstock_df$iteration_id[is.na(cstock_df$iteration_id)] <- 0L
      cstock_df$lc_id <- suppressWarnings(as.integer(cstock_df$lc_id))
      cstock_df$c <- suppressWarnings(as.numeric(cstock_df$c))
      cstock_df <- cstock_df[!is.na(cstock_df$lc_id) & is.finite(cstock_df$c), , drop = FALSE]

      if (nrow(cstock_df) > 0) {
        c_iter_map <- stats::setNames(
          cstock_df$c,
          paste(cstock_df$lc_id, cstock_df$zone_id, cstock_df$iteration_id, sep = "_")
        )
        c_z0 <- cstock_df[cstock_df$iteration_id == 0L, , drop = FALSE]
        if (nrow(c_z0) > 0) {
          c_zone_map <- stats::setNames(c_z0$c, paste(c_z0$lc_id, c_z0$zone_id, sep = "_"))
        }
        c_glob <- cstock_df[cstock_df$zone_id == 0L & cstock_df$iteration_id == 0L, , drop = FALSE]
        if (nrow(c_glob) == 0) c_glob <- cstock_df
        c_global_map <- stats::setNames(c_glob$c, as.character(c_glob$lc_id))
      }
    }
  }

  get_c_val <- function(zids, lc_ids, iters) {
    n_v <- length(lc_ids)
    vals <- rep(NA_real_, n_v)
    if (length(c_iter_map) > 0) {
      vals <- unname(c_iter_map[paste(lc_ids, zids, iters, sep = "_")])
    }
    na_idx <- which(is.na(vals))
    if (length(na_idx) > 0 && length(c_zone_map) > 0) {
      vals[na_idx] <- unname(c_zone_map[paste(lc_ids[na_idx], zids[na_idx], sep = "_")])
    }
    na_idx <- which(is.na(vals))
    if (length(na_idx) > 0 && length(c_global_map) > 0) {
      vals[na_idx] <- unname(c_global_map[as.character(lc_ids[na_idx])])
    }
    vals[is.na(vals)] <- 0
    vals
  }

  c1 <- get_c_val(all_transitions$zone_id, all_transitions$lc1_id, all_transitions$iteration)
  c2 <- get_c_val(all_transitions$zone_id, all_transitions$lc2_id, all_transitions$iteration)
  c_emission <- ((c1 - c2) * all_transitions$trans_area * 44) / 12
  other_emission <- compute_other_emission_r(all_transitions, abacus_data)

  # Store carbon and GHG flux emissions separately to match abacus.js lc_emission schema
  all_transitions$emission <- c_emission
  all_transitions$emission_other <- other_emission
  all_transitions$.tot_em <- c_emission + other_emission

  iter_emission <- stats::aggregate(.tot_em ~ iteration, data = all_transitions, FUN = sum)
  names(iter_emission)[names(iter_emission) == ".tot_em"] <- "emission"
  iter_emission <- iter_emission[order(iter_emission$iteration), , drop = FALSE]
  all_transitions$.tot_em <- NULL

  list(
    iteration_emission = iter_emission,
    lc_emission = all_transitions
  )
}

#' Extract iteration-level emissions filtered by emission type
#'
#' @param emission_obj An emission object (containing `lc_emission` and/or `iteration_emission`).
#' @param mode Character, one of `"net"`, `"positive"`, or `"negative"`.
#'   - `"net"`: Net emissions (sum of all carbon fluxes / removals).
#'   - `"positive"`: Positive emissions only (gross emissions from deforestation/degradation, emission > 0).
#'   - `"negative"`: Negative emissions only (carbon sequestration / removals, emission < 0).
#' @return A data.frame with columns `iteration` and `emission`.
extract_iteration_emission <- function(emission_obj, mode = "net") {
  if (is.null(emission_obj)) return(NULL)
  if (is.null(mode) || !nzchar(mode)) mode <- "net"
  if (!(mode %in% c("net", "positive", "negative"))) mode <- "net"

  # Look for lc_emission at top-level or inside emission_obj$emission
  lc_e <- if (!is.null(emission_obj$lc_emission)) {
    emission_obj$lc_emission
  } else if (!is.null(emission_obj$emission$lc_emission)) {
    emission_obj$emission$lc_emission
  } else {
    NULL
  }

  if (!is.null(lc_e) && is.data.frame(lc_e) && nrow(lc_e) > 0 && "iteration" %in% names(lc_e)) {
    e_val <- if ("emission" %in% names(lc_e)) lc_e$emission else 0
    e_other <- if ("emission_other" %in% names(lc_e)) ifelse(is.na(lc_e$emission_other), 0, lc_e$emission_other) else 0
    tot_e <- e_val + e_other

    all_iters <- sort(unique(as.integer(lc_e$iteration)))
    if (mode == "positive") {
      keep <- tot_e > 0
    } else if (mode == "negative") {
      keep <- tot_e < 0
    } else {
      keep <- rep(TRUE, length(tot_e))
    }

    sub_df <- data.frame(iteration = as.integer(lc_e$iteration[keep]), emission = tot_e[keep])
    if (nrow(sub_df) > 0) {
      agg <- stats::aggregate(emission ~ iteration, data = sub_df, FUN = sum)
    } else {
      agg <- data.frame(iteration = integer(0), emission = numeric(0))
    }

    res <- merge(data.frame(iteration = all_iters), agg, by = "iteration", all.x = TRUE)
    res$emission[is.na(res$emission)] <- 0
    return(res[order(res$iteration), , drop = FALSE])
  }

  # Fallback to iteration_emission if lc_emission is unavailable
  iter_e <- if (!is.null(emission_obj$iteration_emission)) {
    emission_obj$iteration_emission
  } else if (!is.null(emission_obj$emission$iteration_emission)) {
    emission_obj$emission$iteration_emission
  } else {
    NULL
  }
  if (!is.null(iter_e) && is.data.frame(iter_e) && "iteration" %in% names(iter_e) && "emission" %in% names(iter_e)) {
    return(iter_e[order(iter_e$iteration), c("iteration", "emission"), drop = FALSE])
  }
  NULL
}
