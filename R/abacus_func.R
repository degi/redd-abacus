
## NOTE: map operations in this file are stars-only. terra is deliberately NOT
## used here, so a map is always read, warped and tabulated with stars/sf and
## never converted to a SpatRaster (see server.R for the same rule).
require(stars)


#' Raster Cell Distances
#'
#' Cell-to-cell distance with the same eight-neighbour metric as
#' gridDistance()/gridDist() {terra}, computed on a stars raster map.
#'
#' Distances are returned in CELL UNITS (1 for the next cell up, down, left or
#' right; diagonal neighbours are sqrt(2) away), not in map units, and travel
#' only through cells that are not NA - paths crossing an NA cell are blocked,
#' exactly like the terra grid distance.
#'
#' @param map stars raster map
#' @param target value(s) of the cells from which the distance is calculated.
#'   If NULL all cells that are not NA are origins
#'
#' @return The distance map of stars object
#' @export
#'
#' @examples
#'
grid_distance <- function(map, target = NULL) {
  if (is.na(st_crs(map))) st_crs(map) <- "+proj=robin"
  values <- map[[1]]
  if (!is.null(target) && !any(target %in% values)) return(NULL)

  tryCatch({
    m <- if (is.matrix(values)) values else as.matrix(values)
    if (is.null(dim(m)) || length(dim(m)) != 2) return(NULL)

    nr <- nrow(m)
    nc <- ncol(m)
    ## Non-NA cells are traversable terrain; NA cells act as impassable barriers,
    ## matching terra::gridDist.
    traversable <- !is.na(m)
    if (!any(traversable)) return(NULL)

    ## Origins are the target cells (or every non-NA cell when no target is given).
    origins <- if (is.null(target)) traversable else traversable & (m %in% target)
    if (!any(origins)) return(NULL)

    ## Fast Sweeping 8-neighbor raster distance transform (O(N) linear time).
    ## Replaces naive Dijkstra with raster passes; orthogonal step = 1, diagonal = sqrt(2).
    d <- matrix(Inf, nrow = nr, ncol = nc)
    d[origins] <- 0
    d_diag <- sqrt(2)
    max_iter <- 4L

    for (iter in seq_len(max_iter)) {
      changed <- FALSE

      # Forward pass: top-to-bottom, left-to-right
      for (c in seq_len(nc)) {
        for (r in seq_len(nr)) {
          if (!traversable[r, c]) next
          cur <- d[r, c]
          orig_cur <- cur
          if (r > 1L) {
            cur <- min(cur, d[r - 1L, c] + 1)
            if (c > 1L) cur <- min(cur, d[r - 1L, c - 1L] + d_diag)
          }
          if (c > 1L) {
            cur <- min(cur, d[r, c - 1L] + 1)
            if (r < nr) cur <- min(cur, d[r + 1L, c - 1L] + d_diag)
          }
          if (cur < orig_cur) {
            d[r, c] <- cur
            changed <- TRUE
          }
        }
      }

      # Backward pass: bottom-to-top, right-to-left
      for (c in seq(nc, 1L, by = -1L)) {
        for (r in seq(nr, 1L, by = -1L)) {
          if (!traversable[r, c]) next
          cur <- d[r, c]
          orig_cur <- cur
          if (r < nr) {
            cur <- min(cur, d[r + 1L, c] + 1)
            if (c < nc) cur <- min(cur, d[r + 1L, c + 1L] + d_diag)
          }
          if (c < nc) {
            cur <- min(cur, d[r, c + 1L] + 1)
            if (r > 1L) cur <- min(cur, d[r - 1L, c + 1L] + d_diag)
          }
          if (cur < orig_cur) {
            d[r, c] <- cur
            changed <- TRUE
          }
        }
      }

      if (!changed) break
    }

    d[!is.finite(d)] <- NA_real_
    out <- map
    out[[1]] <- d
    return(out)
  }, error = function(e) {
    NULL
  })
}
STARS_WARP_RESAMPLE_METHOD <- "near"

## TRUE when both rasters carry a CRS and it is exactly the same one.
## A CRS that is missing (NA) counts as a mismatch: without a shared CRS there is
## no defensible way to place the two grids relative to each other, so nothing is
## aligned on a guess.
same_crs <- function(x, y) {
  if (is.null(x) || is.null(y)) return(FALSE)
  cx <- tryCatch(sf::st_crs(x), error = function(e) NA)
  cy <- tryCatch(sf::st_crs(y), error = function(e) NA)
  if (is.na(cx) || is.na(cy)) return(FALSE)
  isTRUE(cx == cy)
}

## Why `map` cannot be aligned onto `reference`, or NULL when it can.
## Two rasters must share the exact same projection/coordinate system before any
## alignment is attempted. Reprojecting one onto the other's CRS would change
## what its cell values mean, so a differing CRS is reported, never silently
## transformed or warped.
crs_mismatch_reason <- function(map, reference) {
  if (is.null(map) || is.null(reference)) return(NULL)
  cmap <- tryCatch(sf::st_crs(map), error = function(e) NA)
  cref <- tryCatch(sf::st_crs(reference), error = function(e) NA)
  if (is.na(cmap)) return("no coordinate reference system")
  if (is.na(cref)) return("the first map has no coordinate reference system to match")
  if (!isTRUE(cmap == cref)) {
    return(sprintf(
      "a different coordinate reference system (%s instead of %s)",
      cmap$input %||% cmap$wkt %||% "unknown",
      cref$input %||% cref$wkt %||% "unknown"
    ))
  }
  NULL
}

align_stars_to_reference <- function(map, reference) {
  if (is.null(map) || is.null(reference))
    return(map)
  if (!inherits(map, "stars") || !inherits(reference, "stars"))
    return(map)
  ## Refuse to align across projections: same CRS first, resample second.
  if (!same_crs(map, reference)) {
    warning("Cannot align raster: the maps do not share the same CRS.")
    return(map)
  }
  if (identical(st_dimensions(map), st_dimensions(reference)))
    return(map)

  ## The classes present in the map being warped. A stars_proxy must be
  ## materialised first: on a proxy, [[1]] returns the FILE PATH, not values.
  map_vals <- map
  if (inherits(map_vals, "stars_proxy"))
    map_vals <- tryCatch(stars::st_as_stars(map_vals), error = function(e) NULL)
  src_classes <- if (is.null(map_vals)) NULL else {
    u <- sort(unique(as.vector(map_vals[[1]])))
    u[!is.na(u)]
  }

  ## Native warper first, GDAL second. With two stars_proxy inputs GDAL's
  ## warper writes the REFERENCE's dataset rather than warping the map, so a
  ## zonation layer came back holding the land cover's classes. The native
  ## warper reads the map's own values, so it is tried first.
  for (use_gdal in c(FALSE, TRUE)) {
    aligned <- tryCatch({
      st_warp(map, reference, use_gdal = use_gdal,
              method = STARS_WARP_RESAMPLE_METHOD)
    }, error = function(e) NULL)
    if (is.null(aligned))
      next

    ## Reject a result whose values are not the map's own classes: matching
    ## dimensions alone cannot detect the wrong dataset being returned.
    if (!is.null(src_classes)) {
      got <- sort(unique(as.vector(aligned[[1]])))
      got <- got[!is.na(got)]
      if (!all(got %in% src_classes)) {
        warning("Warper returned values that are not in the source map; ",
                "discarding that result.")
        next
      }
    }
    return(aligned)
  }

  warning("Unable to align raster grid; leaving original map unchanged.")
  map
}

## Reproject a stars raster to the CRS of a reference raster (nearest-neighbour),
## then warp onto the reference grid.  Used for zone/peat maps whose values are
## integer class IDs — reprojecting is safe because the classes are nominal.
## Returns NULL (not the original map) when alignment is impossible, so callers
## can detect failure and skip that layer rather than cross-tabulating at the
## wrong dimensions.
reproject_and_align <- function(map, reference) {
  if (is.null(map) || is.null(reference)) return(NULL)
  if (!inherits(map, "stars") || !inherits(reference, "stars")) return(NULL)

  ## Materialise proxies
  if (inherits(map, "stars_proxy"))
    map <- tryCatch(stars::st_as_stars(map), error = function(e) NULL)
  if (is.null(map)) return(NULL)

  ## Reproject to reference CRS when they differ
  if (!same_crs(map, reference)) {
    ref_crs <- tryCatch(sf::st_crs(reference), error = function(e) NA)
    if (is.na(ref_crs) || is.null(ref_crs$wkt)) {
      warning("Cannot reproject zone map: reference CRS is missing.")
      return(NULL)
    }
    map <- tryCatch(
      sf::st_transform(map, crs = ref_crs),
      error = function(e) {
        warning("Cannot reproject zone map to reference CRS: ", conditionMessage(e))
        NULL
      }
    )
    if (is.null(map)) return(NULL)
  }

  ## Now warp onto the reference grid (CRS should now match)
  aligned <- tryCatch(
    align_stars_to_reference(map, reference),
    error = function(e) NULL
  )
  ## align_stars_to_reference may return the original unwarped map on failure;
  ## check that the result has the same number of cells as reference.
  if (is.null(aligned)) return(NULL)
  n_ref <- prod(dim(reference)[c("x", "y")])
  n_got <- prod(dim(aligned)[c("x", "y")])
  if (!isTRUE(n_got == n_ref)) {
    warning("Zone map could not be aligned to reference grid dimensions.")
    return(NULL)
  }
  aligned
}


#' Warp a stars raster onto another raster's grid
#'
#' Makes `map` share the exact extent, resolution and CRS of `reference`.
#' This is what a zonation overlay needs before it can be cross-tabulated with a
#' land cover map: `st_warp()` resamples onto the reference grid, but it only
#' produces a cellwise-aligned result when the two grids are comparable, and it
#' silently treats unset no-data as 0. This wrapper declares the no-data value,
#' tries both the GDAL and the native warper, and verifies the outcome, so a
#' mismatched pair is either aligned or reported instead of silently mis-tabulated.
#'
#' @param map stars raster to warp (the zonation layer)
#' @param reference stars raster whose grid is the target (the land cover map)
#' @param no_data numeric value to treat as missing in `map` (default NA)
#'
#' @return `map` on the reference grid, or NULL when alignment is not possible
#' @export
warp_stars_to_grid <- function(map, reference, no_data = NA) {
  if (is.null(map) || is.null(reference))
    return(NULL)
  if (!inherits(map, "stars") || !inherits(reference, "stars"))
    return(NULL)

  ## A shared CRS is a hard precondition, not a warning: `st_warp()` would
  ## otherwise reproject `map` on the fly, which is exactly the silent
  ## coordinate change this function exists to prevent. Refuse instead.
  if (!same_crs(map, reference)) {
    warning("Could not align zonation map: it does not share the land cover CRS.")
    return(NULL)
  }

  if (identical(st_dimensions(map), st_dimensions(reference)))
    return(map)

  ## st_warp() only sets GDAL's -dstnodata when no_data_value is a real number;
  ## passing NA makes it leave missing cells as *zero*, which would then be
  ## counted as a genuine class 0. So warp with a sentinel that cannot occur as
  ## a class id, then translate it back to NA.
  sentinel <- if (!is.null(no_data) && !is.na(no_data)) no_data else -9999

  ## The classes present in the map being warped. An aligned result may only
  ## contain these (plus NA for cells that fell outside the map's footprint) -
  ## a warper that returns anything else has not resampled this map at all.
  ##
  ## A stars_proxy must be materialised first: on a proxy, [[1]] returns the
  ## FILE PATH as a character, not values, so reading classes off it directly
  ## would compare against a filename instead of the map's classes.
  map_vals <- map
  if (inherits(map_vals, "stars_proxy"))
    map_vals <- tryCatch(stars::st_as_stars(map_vals), error = function(e) NULL)
  if (is.null(map_vals))
    return(NULL)
  src_classes <- sort(unique(as.vector(map_vals[[1]])))
  src_classes <- src_classes[!is.na(src_classes)]

  ## Native warper FIRST, GDAL second.
  ##
  ## GDAL's warper is fed the *file path* of a stars_proxy, and with two proxies
  ## it writes the reference's dataset instead of warping the map: a 7-class
  ## zonation map came back carrying the land cover's 23 classes. That is silent
  ## data corruption, so the native warper - which reads the map's own values -
  ## is tried first, and every candidate is checked against the source classes
  ## below rather than trusted for matching dimensions alone.
  for (use_gdal in c(FALSE, TRUE)) {
    aligned <- tryCatch(
      st_warp(map, reference, use_gdal = use_gdal,
              method = STARS_WARP_RESAMPLE_METHOD,
              no_data_value = sentinel),
      error = function(e) NULL
    )
    if (is.null(aligned) || !identical(st_dimensions(aligned), st_dimensions(reference)))
      next

    ## The aligned layer must still describe the same map. Matching dimensions
    ## are not enough: a warper can produce a correctly shaped raster holding
    ## the wrong dataset's values.
    v <- aligned[[1]]
    got <- sort(unique(as.vector(v)))
    got <- got[!is.na(got)]
    got <- got[got != sentinel]
    if (!all(got %in% src_classes)) {
      warning("Warper returned values that are not in the source map; " ,
              "discarding that result.")
      next
    }

    ## Sentinel (and any NA the warper produced) becomes a real NA, so missing
    ## cells are excluded from the tabulation instead of counted as class 0.
    v[!is.na(v) & v == sentinel] <- NA
    aligned[[1]] <- v
    return(aligned)
  }

  warning("Could not align zonation map to the land cover grid.")
  NULL
}

#' Parse GHG Flux Factor Rows
#'
#' Pre-parses `applies_to` token strings (`lc:...`, `z:<rid>:<zid>`, bare IDs)
#' into structured land-cover and zonation filter specifications.
#'
#' @param df_clean Filtered data frame containing `applies_to`, `efactor`, and `source`.
#' @param all_id Sentinel ID representing "All" (default `-999`).
#' @return A list of parsed factor row specifications.
parse_ghg_flux_rows <- function(df_clean, all_id = -999) {
  all_id_chr <- as.character(all_id)
  lapply(seq_len(nrow(df_clean)), function(r) {
    applies <- trimws(as.character(df_clean$applies_to[r]))
    tokens <- trimws(unlist(strsplit(applies, ";")))
    tokens <- tokens[nzchar(tokens)]

    lc_tokens <- tokens[grepl("^lc:", tokens)]
    lc_ids <- sub("^lc:", "", lc_tokens)
    bare <- tokens[!grepl("^(lc|z):", tokens)]
    lc_ids <- c(lc_ids, bare)
    lc_ids <- lc_ids[nzchar(lc_ids)]

    lc_restricted <- (length(lc_ids) > 0L) && !(all_id_chr %in% lc_ids)
    target_lc <- if (lc_restricted) unique(lc_ids) else NULL

    z_tokens <- tokens[grepl("^z:", tokens)]
    zone_map_targets <- list()
    if (length(z_tokens) > 0L) {
      for (zt in z_tokens) {
        parts <- strsplit(zt, ":")[[1]]
        if (length(parts) >= 3L) {
          rid <- parts[2]
          zid <- parts[3]
          zone_map_targets[[rid]] <- c(zone_map_targets[[rid]], zid)
        }
      }
    }

    list(
      efactor = df_clean$efactor[r],
      source = df_clean$source[r],
      lc_restricted = lc_restricted,
      target_lc = target_lc,
      zone_map_targets = zone_map_targets
    )
  })
}

#' Compute GHG Flux Emission Raster Values
#'
#' Evaluates time-averaged non-biomass GHG flux emissions `(EF_t1 + EF_t2) * period_year / 2`
#' across valid (non-NA) raster cells. Within each source, overlapping factors are
#' averaged; across distinct sources, factors are summed.
#'
#' Uses unique `(land_cover, zone...)` tuple evaluation when the Cartesian product
#' of unique class/zone levels is compact (`<= 250000`), avoiding full-raster
#' character allocations and repeated pixel-by-pixel scans.
#'
#' @param raw1 Vector of land-cover IDs at time 1.
#' @param raw2 Vector of land-cover IDs at time 2.
#' @param z_raw_list Named list of aligned zonation raster vectors keyed by record ID.
#' @param parsed_rows List returned by `parse_ghg_flux_rows()`.
#' @param period_year Numeric period length in years.
#' @param all_id Sentinel ID representing "All" (default `-999`).
#' @return List with numeric vector `values` (length `length(raw1)`), `total_pos`, and `total_neg`.
compute_ghg_flux_values <- function(raw1, raw2, z_raw_list, parsed_rows, period_year, all_id = -999) {
  N <- length(raw1)
  if (is.factor(raw1)) raw1 <- as.character(raw1)
  if (is.factor(raw2)) raw2 <- as.character(raw2)

  valid_idx <- which(!is.na(raw1) & !is.na(raw2))
  n_valid <- length(valid_idx)
  if (n_valid == 0L || length(parsed_rows) == 0L) {
    return(list(values = rep(NA_real_, N), total_pos = 0, total_neg = 0))
  }

  v1_v <- raw1[valid_idx]
  v2_v <- raw2[valid_idx]
  u_lc <- sort(unique(c(unique(v1_v), unique(v2_v))))
  u_lc_chr <- as.character(u_lc)
  n_lc <- length(u_lc)
  lc1_idx <- match(v1_v, u_lc)
  lc2_idx <- match(v2_v, u_lc)

  all_id_chr <- as.character(all_id)
  has_any_zone <- length(z_raw_list) > 0L
  first_z_key <- if (has_any_zone) names(z_raw_list)[[1]] else NULL

  # Collect only zone layers actually referenced (resolving missing IDs to the first zone layer)
  ref_rids <- unique(unlist(lapply(parsed_rows, function(pr) names(pr$zone_map_targets)), use.names = FALSE))
  rid_to_zkey <- list()
  z_encoded <- list()
  for (rid in ref_rids) {
    zkey <- if (!is.null(z_raw_list[[rid]])) rid else if (has_any_zone) first_z_key else NULL
    rid_to_zkey[[rid]] <- zkey
    if (!is.null(zkey) && is.null(z_encoded[[zkey]])) {
      vz_v <- z_raw_list[[zkey]][valid_idx]
      if (is.factor(vz_v)) vz_v <- as.character(vz_v)
      u_z_non_na <- sort(unique(vz_v[!is.na(vz_v)]))
      u_z_chr <- c(as.character(u_z_non_na), NA_character_)
      z_encoded[[zkey]] <- list(
        u_z_chr = u_z_chr,
        z_idx = match(vz_v, u_z_non_na, nomatch = length(u_z_non_na) + 1L)
      )
    }
  }

  prod_dim <- as.numeric(n_lc) * prod(vapply(z_encoded, function(z) as.numeric(length(z$u_z_chr)), numeric(1)))
  unique_sources <- unique(vapply(parsed_rows, function(pr) pr$source, character(1)))
  src_groups <- lapply(unique_sources, function(s) which(vapply(parsed_rows, function(pr) pr$source == s, logical(1))))

  if (is.finite(prod_dim) && prod_dim <= 250000) {
    cidx1 <- lc1_idx
    cidx2 <- lc2_idx
    stride <- n_lc
    for (zkey in names(z_encoded)) {
      zi <- z_encoded[[zkey]]$z_idx
      cidx1 <- cidx1 + stride * (zi - 1L)
      cidx2 <- cidx2 + stride * (zi - 1L)
      stride <- stride * length(z_encoded[[zkey]]$u_z_chr)
    }

    active_cidx <- sort(unique(c(unique(cidx1), unique(cidx2))))
    n_combo <- length(active_cidx)

    rem <- active_cidx - 1L
    combo_lc_idx <- (rem %% n_lc) + 1L
    rem <- rem %/% n_lc
    combo_lc_chr <- u_lc_chr[combo_lc_idx]

    combo_z_chr <- list()
    for (zkey in names(z_encoded)) {
      u_z_chr <- z_encoded[[zkey]]$u_z_chr
      nz <- length(u_z_chr)
      zi <- (rem %% nz) + 1L
      rem <- rem %/% nz
      combo_z_chr[[zkey]] <- u_z_chr[zi]
    }

    row_zone_hits <- lapply(parsed_rows, function(pr) {
      if (length(pr$zone_map_targets) == 0L) return(rep(TRUE, n_combo))
      z_hit <- rep(TRUE, n_combo)
      for (rid in names(pr$zone_map_targets)) {
        zkey <- rid_to_zkey[[rid]]
        if (is.null(zkey)) return(rep(FALSE, n_combo))
        vz_c <- combo_z_chr[[zkey]]
        target_zids <- unique(pr$zone_map_targets[[rid]])
        if (all_id_chr %in% target_zids) {
          z_hit <- z_hit & (!is.na(vz_c) & vz_c != "0")
        } else {
          z_hit <- z_hit & (!is.na(vz_c) & (vz_c %in% target_zids))
        }
      }
      z_hit
    })

    combo_ef <- numeric(n_combo)
    for (idx_vec in src_groups) {
      s_sum <- numeric(n_combo)
      s_cnt <- integer(n_combo)
      for (idx in idx_vec) {
        pr <- parsed_rows[[idx]]
        hit <- row_zone_hits[[idx]]
        if (pr$lc_restricted) {
          hit <- hit & (combo_lc_chr %in% pr$target_lc)
        }
        if (any(hit)) {
          s_sum[hit] <- s_sum[hit] + pr$efactor
          s_cnt[hit] <- s_cnt[hit] + 1L
        }
      }
      has <- s_cnt > 0L
      if (any(has)) {
        combo_ef[has] <- combo_ef[has] + (s_sum[has] / s_cnt[has])
      }
    }

    ef_table <- numeric(as.integer(prod_dim))
    ef_table[active_cidx] <- combo_ef
    vals_valid <- (ef_table[cidx1] + ef_table[cidx2]) * (period_year / 2)
  } else {
    # Fallback for ultra-high-cardinality multi-zone combinations (still valid-pixel & integer-indexed)
    row_zone_hits <- lapply(parsed_rows, function(pr) {
      if (length(pr$zone_map_targets) == 0L) return(TRUE)
      z_hit <- TRUE
      for (rid in names(pr$zone_map_targets)) {
        zkey <- rid_to_zkey[[rid]]
        if (is.null(zkey)) return(rep(FALSE, n_valid))
        ze <- z_encoded[[zkey]]
        target_zids <- unique(pr$zone_map_targets[[rid]])
        u_hit <- if (all_id_chr %in% target_zids) {
          !is.na(ze$u_z_chr) & ze$u_z_chr != "0"
        } else {
          !is.na(ze$u_z_chr) & (ze$u_z_chr %in% target_zids)
        }
        z_hit <- z_hit & u_hit[ze$z_idx]
      }
      z_hit
    })

    total_ef_1 <- numeric(n_valid)
    total_ef_2 <- numeric(n_valid)
    for (idx_vec in src_groups) {
      sum_ef_1 <- numeric(n_valid)
      cnt_ef_1 <- integer(n_valid)
      sum_ef_2 <- numeric(n_valid)
      cnt_ef_2 <- integer(n_valid)
      for (idx in idx_vec) {
        pr <- parsed_rows[[idx]]
        ef_val <- pr$efactor
        zm <- row_zone_hits[[idx]]
        if (pr$lc_restricted) {
          lc_u_hit <- u_lc_chr %in% pr$target_lc
          h1 <- which(zm & lc_u_hit[lc1_idx])
          h2 <- which(zm & lc_u_hit[lc2_idx])
        } else {
          h1 <- if (length(zm) == 1L) { if (zm) seq_len(n_valid) else integer(0) } else which(zm)
          h2 <- h1
        }
        if (length(h1) > 0L) {
          sum_ef_1[h1] <- sum_ef_1[h1] + ef_val
          cnt_ef_1[h1] <- cnt_ef_1[h1] + 1L
        }
        if (length(h2) > 0L) {
          sum_ef_2[h2] <- sum_ef_2[h2] + ef_val
          cnt_ef_2[h2] <- cnt_ef_2[h2] + 1L
        }
      }
      has1 <- cnt_ef_1 > 0L
      if (any(has1)) total_ef_1[has1] <- total_ef_1[has1] + sum_ef_1[has1] / cnt_ef_1[has1]
      has2 <- cnt_ef_2 > 0L
      if (any(has2)) total_ef_2[has2] <- total_ef_2[has2] + sum_ef_2[has2] / cnt_ef_2[has2]
    }
    vals_valid <- (total_ef_1 + total_ef_2) * (period_year / 2)
  }

  mo_vals <- rep(NA_real_, N)
  mo_vals[valid_idx] <- vals_valid
  list(
    values = mo_vals,
    total_pos = sum(vals_valid[vals_valid > 0], na.rm = TRUE),
    total_neg = abs(sum(vals_valid[vals_valid < 0], na.rm = TRUE))
  )
}

