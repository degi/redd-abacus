### REQUIRED LIBRARY ######################

options(repos = c(CRAN = "https://cloud.r-project.org"))
options(shiny.maxRequestSize = 200*1024^2)  # 200 MB max upload size

raster_runtime_config <- local({
  profile <- tolower(trimws(Sys.getenv("REDD_ABACUS_MEMORY_PROFILE", "auto")))
  if (!profile %in% c("auto", "server", "local")) {
    warning("Invalid REDD_ABACUS_MEMORY_PROFILE; using automatic profile selection.")
    profile <- "auto"
  }
  if (profile == "auto") profile <- if (interactive()) "local" else "server"

  settings <- if (profile == "local") {
    list(
      eager_cells = 2000000L,
      chunk_cells = 1000000L,
      frequency_chunk_cells = 2000000L,
      preview_max_dim = 500L,
      fullscreen_preview_max_dim = 1200L,
      npv_preview_max_dim = 800L,
      zone_polygonize_max_cells = 4000000L,
      zone_polygonize_target_cells = 2000000L
    )
  } else {
    list(
      eager_cells = 250000L,
      chunk_cells = 250000L,
      frequency_chunk_cells = 500000L,
      preview_max_dim = 250L,
      fullscreen_preview_max_dim = 1000L,
      npv_preview_max_dim = 600L,
      zone_polygonize_max_cells = 2000000L,
      zone_polygonize_target_cells = 1000000L
    )
  }

  settings$profile <- profile
  settings$diagnostics <- tolower(Sys.getenv("REDD_ABACUS_RASTER_DIAGNOSTICS", "false")) %in%
    c("1", "true", "yes")
  settings
})

raster_log <- function(...) {
  if (isTRUE(raster_runtime_config$diagnostics)) message(...)
}

#' Resolve Application Working Directory
#' 
#' Determines and validates the root directory of the REDD Abacus application
#' whether run from RStudio, command line, or sourced scripts.
#' 
#' @return Character path of the working directory.
resolve_app_dir <- function() {
  current <- getwd()

  if (file.exists(file.path(current, "ui.R")) && file.exists(file.path(current, "server.R"))) {
    return(current)
  }

  parent_guess <- normalizePath(file.path(current, ".."), winslash = "/")
  if (file.exists(file.path(parent_guess, "ui.R")) && file.exists(file.path(parent_guess, "server.R"))) {
    return(parent_guess)
  }

  if (!is.null(sys.frames()[[1]]$ofile)) {
    return(normalizePath(dirname(sys.frames()[[1]]$ofile), winslash = "/"))
  }

  current
}

app_dir <- resolve_app_dir()
if (file.exists(file.path(app_dir, "ui.R")) && file.exists(file.path(app_dir, "server.R"))) {
  setwd(app_dir)
}

ensure_cran_packages <- function(packages) {
  for (package in packages) {
    if (!requireNamespace(package, quietly = TRUE)) {
      if (!interactive()) {
        stop(
          "Required package '", package,
          "' is missing. Install application dependencies before starting the server.",
          call. = FALSE
        )
      }
      install.packages(package)
    }
  }
}

required_cran_packages <- c(
  "shiny", "shinyWidgets", "bslib", "htmltools", "markdown", "reactable",
  "plotly", "leaflet", "stars", "sf", "excelR", "RColorBrewer", "jsonlite",
  "httr", "reshape2", "yaml", "paletteer"
)
ensure_cran_packages(required_cran_packages)

# Keep these calls explicit so deployment dependency scanners include the packages.
suppressPackageStartupMessages({
  library(shiny)
  library(shinyWidgets)
  library(bslib)
  library(htmltools)
  library(markdown)
  library(reactable)
  library(plotly)
  library(leaflet)
  ## Map operations are stars/sf only; terra is deliberately not loaded.
  library(stars)
  library(sf)
  library(excelR)
  library(RColorBrewer)
  library(jsonlite)
  library(httr)
  library(reshape2)
  library(yaml)
  library(paletteer)
})

if (!exists("accordion", mode = "function")) {
  accordion_panel <- function(title, ...) {
    tags$details(
      tags$summary(title),
      ..., class = "accordion-item"
    )
  }

  accordion <- function(..., open = TRUE) {
    panels <- list(...)
    if (length(panels) > 0 && isTRUE(open)) {
      panels[[1]] <- htmltools::tagAppendAttributes(panels[[1]], open = NA)
    }
    tags$div(class = "accordion", panels)
  }
}

if (!exists("nav_panel", mode = "function")) {
  nav_panel <- function(title, ..., value = title, icon = NULL) {
    bslib::nav(title, ..., value = value, icon = icon)
  }
}

if (!exists("navset_tab", mode = "function")) {
  navset_tab <- function(..., id = NULL, selected = NULL) {
    bslib::navs_tab(..., id = id, selected = selected)
  }
}

if (!exists("navset_underline", mode = "function")) {
  navset_underline <- function(..., id = NULL, selected = NULL) {
    bslib::navs_tab(..., id = id, selected = selected)
  }
}

if (!exists("toolbar_input_select", mode = "function")) {
  toolbar_input_select <- function(id, label = NULL, choices = NULL, selected = NULL, width = NULL, ...) {
    shiny::selectInput(id, label = label, choices = choices, selected = selected, width = width, ...)
  }
}

if (!exists("update_toolbar_input_select", mode = "function")) {
  update_toolbar_input_select <- function(id, choices = NULL, selected = NULL, session = shiny::getDefaultReactiveDomain()) {
    tryCatch({
      shiny::updateSelectInput(session, id, choices = choices, selected = selected)
    }, error = function(e) NULL)
  }
}

#' Create Toolbar Input Button
#' 
#' Constructs an action button styled specifically for bslib card toolbars and headers,
#' with responsive label/icon display and optional hover tooltip.
#' 
#' @param id Shiny input ID.
#' @param label Display label for button and tooltip.
#' @param icon Optional font-awesome or bootstrap icon element.
#' @param show_label Logical indicating whether text label should be visible.
#' @param tooltip Logical or text tooltip to display on hover.
#' @param ... Additional HTML attributes.
#' @param disabled Logical indicating whether button starts disabled.
#' @param border Logical indicating whether button has a border.
#' @return A Shiny actionButton tag object.
toolbar_input_button <- function(
  id,
  label,
  icon = NULL,
  show_label = is.null(icon),
  tooltip = !show_label,
  ...,
  disabled = FALSE,
  border = FALSE
) {
  btn_type <- if (is.null(icon)) {
    if (!show_label) {
      rlang::abort("If `show_label` is FALSE, `icon` must be provided.")
    }
    "label"
  } else {
    if (show_label) "both" else "icon"
  }

  label_id <- paste0("btn-label-", as.integer(stats::runif(1, 1000, 10000)))
  label_elem <- tags$span(
    id = label_id,
    class = "bslib-toolbar-label",
    hidden = if (!show_label) NA else NULL,
    label
  )

  icon_elem <- if (!is.null(icon)) {
    tags$span(
      class = "bslib-toolbar-icon",
      `aria-hidden` = "true",
      style = "pointer-events: none;",
      icon
    )
  } else NULL

  button <- shiny::actionButton(
    inputId = id,
    label = htmltools::tagList(icon_elem, label_elem),
    icon = NULL,
    disabled = disabled,
    class = paste(
      "bslib-toolbar-input-button btn-sm",
      if (!border) "border-0" else "border-1"
    ),
    `data-type` = btn_type,
    `aria-labelledby` = label_id,
    ...
  )

  if (isTRUE(tooltip)) {
    tooltip <- label
  }
  if (isFALSE(tooltip)) {
    tooltip <- NULL
  }
  if (!is.null(tooltip) && nzchar(as.character(tooltip))) {
    if (exists("tooltip", where = asNamespace("bslib"), mode = "function")) {
      button <- bslib::tooltip(button, tooltip, id = sprintf("%s_tooltip", id), placement = "bottom")
    }
  }

  button
}

#' Format period years with length in parentheses
#' e.g. 2000, 2010 -> "2000 – 2010 (10 yrs)"
#' or "2000-2010" -> "2000 – 2010 (10 yrs)"
format_period_with_length <- function(y1, y2, period_yrs = NULL, sep = " \u2013 ") {
  y1_clean <- if (!is.null(y1) && !is.na(y1)) trimws(as.character(y1)) else ""
  y2_clean <- if (!is.null(y2) && !is.na(y2)) trimws(as.character(y2)) else ""

  y1_num <- suppressWarnings(as.numeric(y1_clean))
  y2_num <- suppressWarnings(as.numeric(y2_clean))

  if (is.null(period_yrs) || is.na(period_yrs) || period_yrs <= 0) {
    if (!is.na(y1_num) && !is.na(y2_num)) {
      period_yrs <- abs(y2_num - y1_num)
    }
  }

  has_years <- nzchar(y1_clean) && nzchar(y2_clean) && !is.na(y1_num) && !is.na(y2_num)
  has_len   <- !is.null(period_yrs) && !is.na(period_yrs) && period_yrs > 0

  if (has_years && has_len) {
    paste0(y1_clean, sep, y2_clean, " (", round(period_yrs, 1), " yrs)")
  } else if (has_years) {
    paste0(y1_clean, sep, y2_clean)
  } else if (has_len) {
    paste0(round(period_yrs, 1), " years")
  } else {
    "N/A"
  }
}

#' Format Period String with Length
#' 
#' Parses an existing period string (e.g. "2000-2010") and appends the calculated length in years.
#' 
#' @param p_str Character period string.
#' @param period_yrs Optional explicit numeric length in years.
#' @return Formatted character string, e.g. "2000 – 2010 (10 yrs)".
format_period_str_with_length <- function(p_str, period_yrs = NULL) {
  if (is.null(p_str) || is.na(p_str)) return("N/A")
  p_str <- trimws(as.character(p_str))
  if (!nzchar(p_str) || identical(p_str, "N/A")) return("N/A")

  # If already contains "(... yrs)" or "(... years)", return as-is
  if (grepl("\\(\\s*\\d+(\\.\\d+)?\\s*(yrs?|years?)\\s*\\)", p_str, ignore.case = TRUE)) {
    return(p_str)
  }

  # Match two 4-digit years with separator: e.g. "2000 - 2010", "2000–2010", "2000 → 2010", "2000 to 2010"
  m <- regmatches(p_str, regexec("^(\\d{4})\\s*[-–—→/to]+\\s*(\\d{4})$", p_str))[[1]]
  if (length(m) == 3) {
    y1 <- as.numeric(m[2])
    y2 <- as.numeric(m[3])
    diff_y <- if (!is.null(period_yrs) && !is.na(period_yrs) && period_yrs > 0) period_yrs else abs(y2 - y1)
    if (diff_y > 0) {
      return(paste0(m[2], " \u2013 ", m[3], " (", round(diff_y, 1), " yrs)"))
    } else {
      return(paste0(m[2], " \u2013 ", m[3]))
    }
  }

  if (!is.null(period_yrs) && !is.na(period_yrs) && period_yrs > 0) {
    return(paste0(p_str, " (", round(period_yrs, 1), " yrs)"))
  }

  p_str
}

# Prefer local abacuslib widget if available
local_abacuslib_dir <- "d:/google_drive/ecomodels/code/R/widget/abacuslib"
abacuslib_loaded <- FALSE

if (dir.exists(local_abacuslib_dir)) {
  # Clean up any previously sourced conflicts in .GlobalEnv before loading package
  conflict_fns <- c("abacost_curve", "abacost_curveOutput", "abacostCurve",
                    "abacostCurveOutput", "renderAbacost_curve", "renderAbacostCurve")
  rm(list = intersect(conflict_fns, ls(envir = .GlobalEnv)), envir = .GlobalEnv)

  tryCatch({
    if (requireNamespace("pkgload", quietly = TRUE)) {
      pkgload::load_all(local_abacuslib_dir, export_all = TRUE)
      abacuslib_loaded <- "package:abacuslib" %in% search() || isNamespaceLoaded("abacuslib")
    } else if (requireNamespace("devtools", quietly = TRUE)) {
      devtools::load_all(local_abacuslib_dir, export_all = TRUE)
      abacuslib_loaded <- "package:abacuslib" %in% search() || isNamespaceLoaded("abacuslib")
    }
  }, error = function(e) {
    message("pkgload/devtools load_all failed for abacuslib: ", conditionMessage(e))
  })
}

if (!abacuslib_loaded) {
  if (!requireNamespace("abacuslib", quietly = TRUE)) {
    if (!interactive()) {
      stop(
        "Required package 'abacuslib' is missing. Install degi/abacuslib before starting the server.",
        call. = FALSE
      )
    }
    if (dir.exists(local_abacuslib_dir) && requireNamespace("remotes", quietly = TRUE)) {
      tryCatch(remotes::install_local(local_abacuslib_dir, upgrade = "never", force = TRUE), error = function(e) NULL)
    }
    if (!requireNamespace("abacuslib", quietly = TRUE)) {
      # Try pak first with non-interactive flag
      tryCatch({
        if (!requireNamespace("pak", quietly = TRUE)) {
          install.packages("pak", repos = "https://cloud.r-project.org")
        }
        if (requireNamespace("pak", quietly = TRUE)) {
          pak::pkg_install("degi/abacuslib", ask = FALSE)
        }
      }, error = function(e) {
        message("Automatic installation of abacuslib via pak failed: ", conditionMessage(e))
      })
    }
    if (!requireNamespace("abacuslib", quietly = TRUE)) {
      # Fallback to remotes::install_github
      tryCatch({
        if (!requireNamespace("remotes", quietly = TRUE)) {
          install.packages("remotes", repos = "https://cloud.r-project.org")
        }
        if (requireNamespace("remotes", quietly = TRUE)) {
          remotes::install_github("degi/abacuslib", upgrade = "never")
        }
      }, error = function(e) {
        message("Automatic installation of abacuslib via remotes failed: ", conditionMessage(e))
      })
    }
  }

  if (requireNamespace("abacuslib", quietly = TRUE)) {
    if (!"package:abacuslib" %in% search()) {
      tryCatch(library(abacuslib), error = function(e) {
        warning("Failed to load installed abacuslib: ", conditionMessage(e))
      })
    }
    abacuslib_loaded <- "package:abacuslib" %in% search() || isNamespaceLoaded("abacuslib")
  }
}

if (abacuslib_loaded || requireNamespace("abacuslib", quietly = TRUE)) {
  if (!exists("abacostCurve", mode = "function")) {
    local_abacost <- file.path(local_abacuslib_dir, "R", "abacost_curve.R")
    if (file.exists(local_abacost)) {
      tryCatch(source(local_abacost), error = function(e) NULL)
    }
  }
  if (!exists("abacuslib", mode = "function") && exists("scenario_editor", mode = "function")) {
    abacuslib <- scenario_editor
  }
  if (!exists("abacuslibOutput", mode = "function") && exists("scenario_editor_output", mode = "function")) {
    abacuslibOutput <- scenario_editor_output
  }
  if (!exists("renderAbacuslib", mode = "function") && exists("render_scenario_editor", mode = "function")) {
    renderAbacuslib <- render_scenario_editor
  }
}

# Robust fallback dummy definitions: ensures the Shiny app loads cleanly without
# crashing even if 'abacuslib' is missing, not installed, or failed to compile
if (!exists("scenario_editor_output", mode = "function")) {
  scenario_editor_output <- function(outputId, width = "100%", height = "560px") {
    shiny::div(
      class = "alert alert-warning m-3 p-3 border shadow-sm",
      style = "border-radius: 8px;",
      shiny::tags$h5(class = "alert-heading fw-bold mb-2", shiny::icon("triangle-exclamation"), " 'abacuslib' Package Required"),
      shiny::tags$p("The interactive scenario editor widget requires the ", shiny::tags$code("abacuslib"), " package from GitHub."),
      shiny::tags$p("To enable this interactive widget, run the following in your R console:"),
      shiny::tags$pre(class = "bg-light p-2 rounded border small", "pak::pak(\"degi/abacuslib\")\n# or:\nremotes::install_github(\"degi/abacuslib\")")
    )
  }
}
if (!exists("abacuslibOutput", mode = "function")) {
  abacuslibOutput <- scenario_editor_output
}
if (!exists("render_scenario_editor", mode = "function")) {
  render_scenario_editor <- function(expr, env = parent.frame(), quoted = FALSE) {
    shiny::renderUI({ NULL })
  }
}
if (!exists("renderAbacuslib", mode = "function")) {
  renderAbacuslib <- render_scenario_editor
}
if (!exists("scenario_editor", mode = "function")) {
  scenario_editor <- function(...) NULL
}
if (!exists("abacuslib", mode = "function")) {
  abacuslib <- scenario_editor
}
if (!exists("abacostCurveOutput", mode = "function")) {
  abacostCurveOutput <- function(outputId, width = "100%", height = "560px") {
    shiny::div(
      class = "alert alert-warning m-3 p-3 border shadow-sm",
      style = "border-radius: 8px;",
      shiny::tags$h5(class = "alert-heading fw-bold mb-2", shiny::icon("triangle-exclamation"), " 'abacuslib' Package Required"),
      shiny::tags$p("The Abatement Cost Curve widget requires the ", shiny::tags$code("abacuslib"), " package from GitHub."),
      shiny::tags$p("To enable this interactive widget, run the following in your R console:"),
      shiny::tags$pre(class = "bg-light p-2 rounded border small", "pak::pak(\"degi/abacuslib\")\n# or:\nremotes::install_github(\"degi/abacuslib\")")
    )
  }
}
if (!exists("abacost_curveOutput", mode = "function")) {
  abacost_curveOutput <- abacostCurveOutput
}
if (!exists("renderAbacostCurve", mode = "function")) {
  renderAbacostCurve <- function(expr, env = parent.frame(), quoted = FALSE) {
    shiny::renderUI({ NULL })
  }
}
if (!exists("renderAbacost_curve", mode = "function")) {
  renderAbacost_curve <- renderAbacostCurve
}
if (!exists("abacost_curve", mode = "function")) {
  abacost_curve <- function(...) NULL
}
if (!exists("abacostCurve", mode = "function")) {
  abacostCurve <- abacost_curve
}

# Source abacus projection helpers
if (file.exists("R/abacus_projection.R")) {
  source("R/abacus_projection.R")
}

if (file.exists("R/google_drive.R")) {
  source("R/google_drive.R")
}

if (file.exists("R/carbon_stock_lookup.R")) {
  source("R/carbon_stock_lookup.R")
}

if (file.exists("R/npv_lookup.R")) {
  source("R/npv_lookup.R")
}

# Source abacus module documentation views
if (file.exists("R/abacus_info_docs.R")) {
  source("R/abacus_info_docs.R")
}

if (!exists("popover", mode = "function")) {
  popover <- function(obj, ..., title = NULL, content = NULL, id = NULL,
                      placement = "right", trigger = "click") {
    args <- list(...)

    if (is.null(content) && length(args) > 0) {
      if (identical(names(args), "content")) {
        content <- args[["content"]]
      } else {
        content <- htmltools::tagList(args)
      }
    }

    if (is.null(id) && !is.null(obj$attribs$id)) {
      id <- obj$attribs$id
    }
    if (is.null(id)) {
      id <- paste0("popover_", as.integer(runif(1) * 1e8))
    }
    if (is.null(content)) {
      content <- ""
    }

    obj <- htmltools::tagAppendAttributes(
      obj,
      id = id,
      title = title,
      `data-toggle` = "popover",
      `data-trigger` = trigger,
      `data-placement` = placement,
      `data-content` = as.character(content),
      `data-html` = "true"
    )

    htmltools::tagList(
      obj,
      htmltools::singleton(htmltools::tags$script(HTML("
        Shiny.addCustomMessageHandler('togglePopover', function(message) {
          var element = $('#' + message.id);
          if (element.length) element.popover(message.action);
        });
      "))),
      htmltools::tags$script(HTML(sprintf("$(function() { if ($('#%s').length) { $('#%s').popover({ html: true, trigger: '%s', placement: '%s' }); } });", id, id, trigger, placement)))
    )
  }
}

if (!exists("toggle_popover", mode = "function")) {
  toggle_popover <- function(id, show = FALSE) {
    action <- if (isTRUE(show)) "show" else "hide"
    session <- shiny::getDefaultReactiveDomain()
    if (!is.null(session)) {
      session$sendCustomMessage("togglePopover", list(id = id, action = action))
    } else {
      message(sprintf("toggle_popover(%s, %s) requires an active Shiny session.", id, action))
    }
  }
}

#' Create Drag and Drop File Input
#' 
#' Constructs a styled drag-and-drop zone widget for uploading raster and shapefile datasets.
#' 
#' @param input_id Shiny file input ID.
#' @param accept File extensions / MIME types accepted.
#' @param helper_text Instruction text displayed inside the dropzone.
#' @return A Shiny tagList containing HTML markup, styles, and event listeners.
drag_drop_file_input <- function(input_id, accept = NULL, helper_text = "Drag and drop a file here") {
  accept_value <- if (is.null(accept)) "" else paste(accept, collapse = ",")
  tagList(
    tags$style(HTML(".drag-drop-upload { border: 2px dashed #cbd5e1; border-radius: 8px; padding: 16px; background: #f8fafc; text-align: center; cursor: pointer; min-height: 300px; height: 300px; display: flex; align-items: center; justify-content: center; flex-direction: column; gap: 0.5rem; transition: all 0.2s ease; width: 100%; box-sizing: border-box; } .drag-drop-upload.drag-drop-over, .drag-drop-upload:hover { border-color: #BE191E; background: #fdf6f6; box-shadow: inset 0 0 0 1px rgba(190, 25, 30, 0.25); } .drag-drop-upload .drag-drop-icon { font-size: 2rem; color: #540b0e; transition: transform 0.2s ease; } .drag-drop-upload:hover .drag-drop-icon { transform: translateY(-2px); } .drag-drop-upload .drag-drop-title { font-weight: 600; color: #1e293b; font-size: 0.95rem; } .drag-drop-upload .drag-drop-hint { font-size: 0.82rem; color: #64748b; } .card-upload-dropzone-wrap { width: 100%; min-height: 300px; height: 300px; padding: 0; } .card-upload-dropzone-wrap .drag-drop-upload { margin: 0; } .map-upload-layout { width: 100%; } .map-upload-layout > * { min-height: 300px; }")),
    tags$div(
      class = "drag-drop-upload",
      id = paste0(input_id, "_dropzone"),
      onclick = sprintf("document.getElementById('%s').click();", input_id),
      tags$div(class = "drag-drop-icon", icon("cloud-arrow-up")),
      tags$div(class = "drag-drop-title", helper_text),
      tags$div(class = "drag-drop-hint", "or choose a file"),
      tags$div(style = "display:none;",
        fileInput(input_id, NULL, accept = accept_value, placeholder = "Upload file")
      )
    ),
    tags$script(HTML(paste0("(function() { const dropzone = document.getElementById('", input_id, "_dropzone'); const input = document.getElementById('", input_id, "'); if (!dropzone || !input) return; const activate = function(event) { event.preventDefault(); event.stopPropagation(); dropzone.classList.add('drag-drop-over'); }; const deactivate = function(event) { event.preventDefault(); event.stopPropagation(); dropzone.classList.remove('drag-drop-over'); }; const handleDrop = function(event) { event.preventDefault(); event.stopPropagation(); deactivate(event); const files = event.dataTransfer && event.dataTransfer.files ? event.dataTransfer.files : null; if (!files || !files.length) return; const dt = new DataTransfer(); Array.from(files).forEach(function(file) { dt.items.add(file); }); input.files = dt.files; input.dispatchEvent(new Event('change', { bubbles: true })); }; ['dragenter', 'dragover'].forEach(function(evt) { dropzone.addEventListener(evt, activate); }); ['dragleave', 'drop'].forEach(function(evt) { dropzone.addEventListener(evt, deactivate); }); dropzone.addEventListener('drop', handleDrop); })();")))
  )
}

#' Guess Acquisition Year from Filename
#' 
#' Extracts a 4-digit calendar year (1800-current) from a filename string.
#' 
#' @param filename File name or path string.
#' @param current_year Integer maximum allowable year.
#' @return Integer calendar year, or current_year if none detected.
guess_acquisition_year <- function(filename, current_year = as.integer(format(Sys.Date(), "%Y"))) {
  matches <- regmatches(
    filename,
    gregexpr("(?<![0-9])[0-9]{4}(?![0-9])", filename, perl = TRUE)
  )[[1]]
  years <- as.integer(matches)
  years <- years[!is.na(years) & years >= 1800 & years <= current_year]
  if (length(years) == 0)
    return(current_year)
  tail(years, 1)
}

abacus_palettes <- c("#335c67","#66827a","#99a88c","#fff3b0","#f0c977","#e09f3e","#bf6535","#9e2a2b","#791b1d","#540b0e")
logo_color <- "#ED2839"

legend_set_choices <- c(
  "REDD Abacus" = "abacus",
  "Green-Yellow-Red" = "gyr",
  "Default" = "default",
  "Set 1" = "Set1",
  "Set 2" = "Set2",
  "Set 3" = "Set3",
  "Dark 2" = "Dark2",
  "Paired" = "Paired",
  "Tableau 10" = "Tableau10",
  "Pastel" = "Pastel",
  "Viridis" = "Viridis",
  "Spectral" = "Spectral"
)

#' Retrieve Color Palette for Land Cover Legend
#' 
#' Generates an n-color interpolated palette for a named palette set.
#' Supports "abacus" (official REDD Abacus palette), Brewer sets, Viridis, Tableau10, and custom scales.
#' 
#' @param set_name Character name of the color palette set.
#' @param n Integer number of distinct colors to generate.
#' @return Character vector of hexadecimal color strings.
get_legend_set_colors <- function(set_name = "default", n = 10) {
  n <- max(1, as.integer(n))
  colors <- switch(set_name,
    "abacus" = suppressWarnings(colorRampPalette(abacus_palettes)(n)),
    "Set1" = suppressWarnings(colorRampPalette(brewer.pal(min(9, max(3, n)), "Set1"))(n)),
    "Set2" = suppressWarnings(colorRampPalette(brewer.pal(min(8, max(3, n)), "Set2"))(n)),
    "Set3" = suppressWarnings(colorRampPalette(brewer.pal(min(12, max(3, n)), "Set3"))(n)),
    "Dark2" = suppressWarnings(colorRampPalette(brewer.pal(min(8, max(3, n)), "Dark2"))(n)),
    "Paired" = suppressWarnings(colorRampPalette(brewer.pal(min(12, max(3, n)), "Paired"))(n)),
    "Tableau10" = suppressWarnings(colorRampPalette(as.character(paletteer_d("ggthemes::Tableau_10")))(n)),
    "Pastel" = suppressWarnings(colorRampPalette(brewer.pal(min(9, max(3, n)), "Pastel1"))(n)),
    "Viridis" = hcl.colors(n, "Viridis"),
    "Spectral" = suppressWarnings(colorRampPalette(brewer.pal(min(11, max(3, n)), "Spectral"))(n)),
    "gyr" = suppressWarnings(colorRampPalette(c("#004225", "#FFD700", "#E60026", "#663399"))(n)),
    suppressWarnings(colorRampPalette(c(
      as.character(paletteer_d("ggthemes::calc")),
      as.character(paletteer_d("ggsci::default_uchicago")),
      as.character(paletteer_d("ggthemes::Classic_10")),
      as.character(paletteer_d("RColorBrewer::Set1"))
    ))(n))
  )
  substr(colors, 1, 7)
}

#' Create Spatial Boundary for Study Area
#' 
#' Computes a unified polygon boundary from vector (sf) or raster (stars) data
#' and transforms coordinates to WGS84 (EPSG:4326) for leaflet mapping and GeoJSON export.
#' 
#' @param map A stars raster object or stars_proxy.
#' @param sf_data Optional sf vector object.
#' @param name Character name for the boundary feature.
#' @param type Character type description (e.g. "Land Cover", "Zonation").
#' @param year Optional acquisition year.
#' @return An sf polygon data frame in EPSG:4326, or NULL on failure.
create_map_boundary <- function(map, sf_data = NULL, name = "Study Area", type = "", year = "") {
  # --- Case 1: sf vector data ---
  if (!is.null(sf_data) && inherits(sf_data, "sf") && nrow(sf_data) > 0) {
    return(tryCatch({
      u <- sf::st_make_valid(suppressWarnings(sf::st_union(sf_data)))
      res <- sf::st_sf(
        name = name,
        type = type,
        year = as.character(year),
        geometry = sf::st_geometry(u)
      )
      sf::st_make_valid(sf::st_transform(res, 4326))
    }, error = function(e) NULL))
  }

  if (is.null(map)) return(NULL)

  crs_m <- tryCatch(sf::st_crs(map), error = function(e) NA)
  if (is.na(crs_m)) return(NULL)

  # --- Case 2: stars raster (memory or proxy) ---
  # Extract the boundary polygon surrounding all non-NA cells. Zero is a
  # legitimate cell value, so it must be included in the boundary.
  tryCatch({
    dims <- dim(map)
    nx <- dims[1]
    ny <- dims[2]
    max_dim <- max(nx, ny)
    preview_max_dim <- raster_runtime_config$preview_max_dim
    ds <- if (max_dim > preview_max_dim) as.integer(ceiling(max_dim / preview_max_dim)) else 0L

    s <- if (inherits(map, "stars_proxy")) {
      suppressMessages(stars::st_as_stars(map, downsample = max(ds, 1L)))
    } else if (ds > 1L) {
      suppressMessages(stars::st_downsample(map, ds))
    } else {
      map
    }

    if (length(dim(s)) > 2) {
      s <- stars::adrop(s)
      if (length(dim(s)) > 2) s <- s[,,,1]
    }

    s <- s[1]
    vals <- s[[1]]
    mask <- !is.na(vals)
    if (!any(mask)) return(NULL)

    s[[1]] <- as.integer(mask)

    vec <- suppressWarnings(sf::st_as_sf(s, as_points = FALSE, merge = TRUE))
    if (is.null(vec) || nrow(vec) == 0) return(NULL)

    val_col <- names(vec)[1]
    valid_poly <- vec[vec[[val_col]] == 1L, ]
    if (nrow(valid_poly) == 0) return(NULL)

    boundary <- sf::st_make_valid(suppressWarnings(sf::st_union(valid_poly)))
    res <- sf::st_sf(
      name = name,
      type = type,
      year = as.character(year),
      geometry = sf::st_geometry(boundary),
      crs = crs_m
    )
    sf::st_make_valid(sf::st_transform(res, 4326))
  }, error = function(e) {
    message("create_map_boundary error: ", conditionMessage(e))
    NULL
  })
}

#' Reverse Geocode Coordinates via Nominatim
#' 
#' Queries OpenStreetMap Nominatim API for administrative district, province,
#' and country details at a given latitude and longitude.
#' 
#' @param lat Numeric latitude.
#' @param lon Numeric longitude.
#' @return A list with country, province, district, and display_name, or NULL on failure.
lookup_geographic_location <- function(lat, lon) {
  if (is.null(lat) || is.null(lon) || is.na(lat) || is.na(lon)) return(NULL)

  url <- sprintf(
    "https://nominatim.openstreetmap.org/reverse?format=jsonv2&lat=%.5f&lon=%.5f&zoom=10&accept-language=en",
    lat, lon
  )

  tryCatch({
    h <- curl::new_handle()
    curl::handle_setheaders(h, "User-Agent" = "REDD-Abacus/1.0 (shiny-ecomodels)")
    curl::handle_setopt(h, timeout = 3, connecttimeout = 2)
    resp <- curl::curl_fetch_memory(url, handle = h)
    if (resp$status_code != 200) return(NULL)

    dat <- jsonlite::fromJSON(rawToChar(resp$content))
    addr <- dat$address
    if (is.null(addr)) return(NULL)

    country <- if (!is.null(addr$country)) addr$country else NULL
    state <- if (!is.null(addr$state)) {
      addr$state
    } else if (!is.null(addr$province)) {
      addr$province
    } else if (!is.null(addr$region)) {
      addr$region
    } else NULL

    district <- if (!is.null(addr$county)) {
      addr$county
    } else if (!is.null(addr$state_district)) {
      addr$state_district
    } else if (!is.null(addr$city)) {
      addr$city
    } else if (!is.null(addr$municipality)) {
      addr$municipality
    } else NULL

    list(
      country = country,
      province = state,
      district = district,
      display_name = dat$display_name
    )
  }, error = function(e) {
    NULL
  })
}

#' Create Card Header Download Button
#' 
#' Generates a compact icon download link designed for card headers.
#' 
#' @param output_id Shiny downloadHandler output ID.
#' @param label Optional text label next to icon.
#' @param title Tooltip title.
#' @param class CSS classes.
#' @return An HTML link tag.
card_download_button <- function(output_id, label = NULL, title = "Download", class = "card-toolbar-btn") {
  tags$a(
    id = output_id,
    class = paste("shiny-download-link", class),
    href = "",
    target = "_blank",
    download = NA,
    title = title,
    `aria-label` = title,
    icon("download"),
    if (!is.null(label) && nzchar(label)) span(style = "margin-left: 4px;", label) else NULL
  )
}

#' Create Chart Export & Download Toolbar
#' 
#' Generates a toolbar popover menu with options to export a chart as PNG, SVG, HTML widget, or CSV data.
#' 
#' @param button_id ID of the toolbar trigger button.
#' @param chart_container_selector CSS selector of the chart DOM container.
#' @param base_filename Default filename (without extension).
#' @param html_download_id Shiny download output ID for HTML format.
#' @param csv_download_id Shiny download output ID for CSV data.
#' @param title Popover title.
#' @return A toolbar UI element.
chart_download_toolbar <- function(button_id, chart_container_selector, base_filename, html_download_id, csv_download_id, title = "Download Chart") {
  toolbar(
    popover(
      trigger = toolbar_input_button(
        id      = button_id,
        label   = "Download",
        icon    = shiny::icon("download"),
        tooltip = FALSE
      ),
      title = title,
      tags$div(
        class = "d-flex flex-column gap-2",
        style = "min-width: 175px;",
        tags$button(
          type = "button",
          class = "btn btn-sm btn-primary w-100 text-start d-flex align-items-center gap-2",
          onclick = sprintf("downloadChartAsPng('%s', '%s.png');", chart_container_selector, base_filename),
          icon("image"), span("Download PNG")
        ),
        tags$button(
          type = "button",
          class = "btn btn-sm btn-outline-secondary w-100 text-start d-flex align-items-center gap-2",
          onclick = sprintf("downloadChartAsSvg('%s', '%s.svg');", chart_container_selector, base_filename),
          icon("file-code"), span("Download SVG")
        ),
        tags$a(
          id = html_download_id,
          class = "btn btn-sm btn-outline-primary w-100 text-start d-flex align-items-center gap-2 shiny-download-link",
          href = "",
          target = "_blank",
          download = NA,
          icon("file-lines"), span("Download HTML")
        ),
        tags$a(
          id = csv_download_id,
          class = "btn btn-sm btn-secondary w-100 text-start d-flex align-items-center gap-2 shiny-download-link",
          href = "",
          target = "_blank",
          download = NA,
          icon("table"), span("Download CSV")
        )
      ),
      id = paste0(button_id, "_pop"),
      placement = "bottom"
    ),
    align = "right"
  )
}

#' Build Uploaded Map Card UI
#' 
#' Constructs a modular card for an uploaded raster map (Land Cover or Zonation).
#' For zonation maps, includes a collapsible sidebar containing the editable zone legend table.
#' 
#' @param map_type Display label for map type/year.
#' @param file_name Original file name of the map.
#' @param output_id Shiny plot output ID.
#' @param card_id Optional DOM ID for the card.
#' @param full_screen Logical whether card can expand to full screen.
#' @param extra_ui Additional UI content (e.g. zone legend table).
#' @param menu_ui Optional popover menu UI.
#' @param delete_ui Optional delete action button.
#' @param download_ui Optional download link button.
#' @param edit_ui Optional edit modal action button.
#' @return A Shiny card UI component wrapped in a grid item div.
uploaded_map_card <- function(map_type, file_name, output_id, card_id = NULL, full_screen = FALSE, extra_ui = NULL, menu_ui = NULL, delete_ui = NULL, download_ui = NULL, edit_ui = NULL) {
  header_theme <- if (startsWith(map_type, "Zone ")) "bg_zone_theme" else "bg_lc_theme"
  is_zone <- !is.null(extra_ui)
  map_out <- plotOutput(output_id, width = "100%", height = "100%")
  ## Zonation cards use layout_sidebar() INSIDE a single card_body():
  ##   main    = the map
  ##   sidebar = the zone legend
  ## This replaces the old navset_card_tab() that split map and legend over two
  ## tabs, so both are visible at once and the map keeps the card's height.
  ##
  ## Note: bslib 0.11's card() has no `sidebar` parameter (only full_screen,
  ## height, max_height, min_height, fill, class, wrapper, id). Passing one is
  ## silently swallowed by `...`, rendered as a bogus `sidebar="..."` HTML
  ## attribute, and the legend disappears from the card.
  ## The map is given an explicit 245px height (card 300px minus the header)
  ## because a plotOutput/fill chain sized this way collapses to a sliver.
  body <- if (is_zone) {
    card_body(
      class = "p-0 m-0 map-card-body",
      padding = 0,
      gap = 0,
      fill = TRUE,
      fillable = TRUE,
      layout_sidebar(
        class = "p-0 m-0",
        fillable = TRUE,
        fill = TRUE,
        border = FALSE,
        border_radius = FALSE,
        gap = 0,
        padding = 0,
        sidebar = sidebar(
          id = paste0("zone_sidebar_", sub("_card$", "", card_id)),
          ## One grid column (~309px), so the legend is narrow; because it starts
          ## CLOSED the map gets the full card width until the user opens it.
          width = 210,
          padding = 4,
          gap = 4,
          class = "map-zone-sidebar",
          ## Collapsible and CLOSED by default, like any collapsible sidebar: the
          ## card keeps the same footprint as a land cover card and the legend
          ## is one click away. (open = "always" removes the toggle entirely.)
          ## No `title=`: it renders an extra title row under the chevron and
          ## pushed the legend past the card bottom.
          open = "closed",
          div(class = "map-zone-sidebar-table", extra_ui)
        ),
        div(
          class = "map-zone-map-plot",
          ## Fill whatever height the sidebar/main area has rather than a fixed
          ## 245px, which cropped the raster at the bottom of the card.
          style = "align-self: stretch; height: 100%;",
          plotOutput(output_id, width = "100%", height = "100%")
        )
      )
    )
  } else {
    card_body(class = "p-0 m-0 map-card-body", fill = TRUE, map_out)
  }

  title_ui <- if (!is.null(card_id)) {
    rec_id <- sub("^uploaded_", "", sub("_card$", "", card_id))
    tags$span(id = paste0("map_card_title_", rec_id), class = "shiny-html-output", map_type)
  } else {
    map_type
  }
  header_left <- span(icon("layer-group"), " ", title_ui)
  ## Header actions: the edit button, download button, zone options menu, and
  ## remove button.
  header_actions <- if (!is.null(menu_ui) || !is.null(delete_ui) || !is.null(download_ui) || !is.null(edit_ui)) {
    tags$div(
      class = "d-flex align-items-center gap-1",
      if (!is.null(edit_ui)) edit_ui else NULL,
      if (!is.null(download_ui)) download_ui else NULL,
      if (!is.null(menu_ui)) tags$div(class = "map-card-menu", menu_ui) else NULL,
      if (!is.null(delete_ui)) delete_ui else NULL
    )
  } else {
    NULL
  }
  header_content <- if (!is.null(header_actions)) {
    tags$div(
      class = "d-flex justify-content-between align-items-center w-100",
      header_left,
      header_actions
    )
  } else {
    header_left
  }

  tags$div(
    id = if (!is.null(card_id)) paste0("wrap_", card_id) else NULL,
    ## Fill the grid cell: the card sits in a 3-column grid, so a 560px cap only
    ## wasted space and squeezed the map next to the zone sidebar.
    style = "width: 100%;",
    ## Same footprint as a land cover card: one grid column. The legend
    ## sidebar starts closed so the map still gets the full card width.
    class = "map-card-wrap",
    title = file_name,
    ## A plain height (no fill/fillable) keeps this a regular card rather than
    ## bslib's `card-compact` variant, which caps the card at 350px wide.
    card(
      class = "map-card",
      style = "height: 300px;",
      card_header(header_content, class = header_theme),
      id = card_id,
      full_screen = full_screen,
      body
    )
  )
}


### TABLE DEFINITION #################################
table_file_df <- data.frame(
  var = c(
    "lc_list_df",
    "cstock_list",
    "npv_list",
    "zone_list_df",
    "other_emission_df"
  ),
  file = c(
    "landcover.csv",
    "carbonstock.csv",
    "npv.csv",
    "zonation.csv",
    "other_emission.csv"
  ),
  label = c(
    "Land cover legend",
    "Carbon stock data",
    "Net Present Value (NPV) data",
    "Zonation legend",
    "Other emission data"
  )
)

scenario_file_df <- data.frame(
  var = c(
    "tpm",
    "baseline_tpm",
    "baseline_area",
    "landcover",
    "new_lc_id"
  ),
  file = c(
    "scenario_modif",
    "scenario_tpm",
    "scenario_area",
    "scenario_lc",
    "scenario_newlc"
  ),
  label = c(
    "Scenario modified projection rate",
    "Default projection rate",
    "Default land cover area",
    "Land cover list",
    "Added land cover"
  )
)

map_file_df <- data.frame(
  var = c("map1_stars", "map2_stars", "mapz_stars"),
  file = c("map1.tif", "map2.tif", "map_zone.tif"),
  label = c("Time series map #1", "Time series map #2", "Zonation map")
)

output_map_file_df <- data.frame(
  var = c("mapc_stars", "map_ghg_stars", "map_all_stars"),
  file = c(
    "map_c_emission.tif",
    "map_other_emission.tif",
    "map_all_emission.tif"
  ),
  label = c(
    "Map of carbon emission factor",
    "Map of additional emission factor",
    "Map of all combined emission factor"
  )
)


### abacuslib handler

#' Convert Client JSON Input to Data Frame
#' 
#' Shiny input handler callback that parses incoming JSON strings from widgets into R data frames.
#' 
#' @param x JSON string received from client.
#' @param session Active Shiny session.
#' @param inputname Name of the Shiny input.
#' @return Parsed data frame or list.
jslist_to_df <- function(x, session, inputname) {
  fromJSON(x)
}
try(removeInputHandler("js_to_df"), silent = TRUE)
registerInputHandler("js_to_df", jslist_to_df)

#' Convert Factor Raster to Numeric Matrix
#' 
#' Converts categorical factor levels in a single-attribute stars raster to numeric values.
#' 
#' @param map Single-attribute stars raster object.
#' @return Stars raster with numeric cell values.
map_factor_to_numeric <- function(map) {
  dims <- dim(map[[1]])
  vals <- suppressWarnings(as.numeric(as.character(map[[1]])))
  dim(vals) <- dims
  map[[1]] <- vals
  map
}

#' Calculate Single Pixel Area in Hectares
#' 
#' Computes the surface area of a single grid cell in hectares from raster dimension deltas.
#' Handles both projected CRS (meters) and geographic CRS (degrees / WGS84).
#' 
#' @param m A stars raster object.
#' @return Numeric pixel area in hectares (ha), or NA_real_ if invalid.
pixel_ha <- function(m) {
  if (is.null(m) || !inherits(m, "stars")) return(NA_real_)
  dims <- tryCatch(stars::st_dimensions(m), error = function(e) NULL)
  if (is.null(dims)) dims <- attr(m, "dimensions")
  if (is.null(dims) || is.null(dims[["x"]]) || is.null(dims[["y"]])) return(NA_real_)
  dx <- abs(dims[["x"]]$delta)
  dy <- abs(dims[["y"]]$delta)
  if (is.na(dx) || is.na(dy) || dx <= 0 || dy <= 0) return(NA_real_)

  crs_obj <- tryCatch(sf::st_crs(m), error = function(e) NA)
  refsys <- if (is.null(dims[["x"]]$refsys)) crs_obj else dims[["x"]]$refsys

  is_ll <- FALSE
  if (!is.na(crs_obj)) {
    is_ll <- tryCatch(sf::st_is_longlat(crs_obj), error = function(e) FALSE)
  }
  if (!is_ll && !is.null(refsys)) {
    ref_txt <- paste(refsys$input, refsys$wkt, collapse = " ")
    is_ll <- grepl("degree|longlat|latlong|4326|wgs ?84", ref_txt, ignore.case = TRUE)
  }

  if (is_ll) {
    # Geographic CRS (degrees): approximate cell dimensions in meters using mean latitude
    # 1 deg lat ~ 111,320 m; 1 deg lon ~ 111,320 m * cos(lat)
    y_off <- dims[["y"]]$offset
    y_delta <- dims[["y"]]$delta
    y_to <- dims[["y"]]$to
    mean_lat <- 0
    if (!is.null(y_off) && !is.null(y_delta) && !is.null(y_to) && !is.na(y_off)) {
      mean_lat <- as.numeric(y_off) + (as.numeric(y_to) * as.numeric(y_delta)) / 2
    }
    dx_m <- dx * 111320 * cos(as.numeric(mean_lat) * pi / 180)
    dy_m <- dy * 111320
    return((dx_m * dy_m) / 10000)
  }

  (dx * dy) / 10000   # Projected: m² → ha
}

#' Reclassify Raster Cell Values
#' 
#' Applies a transition or reclassification mapping matrix to replace raster cell IDs with new target values.
#' 
#' @param map Stars raster to reclassify.
#' @param fromto_df Data frame with 2 columns: source value (`from`) and target value (`to`).
#' @return Reclassified stars raster object.
reclassify_map <- function(map, fromto_df) {
  if (inherits(map, "stars_proxy")) {
    map <- stars::st_as_stars(map)
  }
  vals <- map[[1]]
  dims <- dim(vals)
  from <- suppressWarnings(as.numeric(fromto_df[[1]]))
  to   <- suppressWarnings(as.numeric(fromto_df[[2]]))
  to[is.na(to)] <- 0
  idx <- match(as.numeric(vals), from)
  out <- ifelse(is.na(vals), NA_real_, ifelse(is.na(idx), 0, to[idx]))
  dim(out) <- dims
  map[[1]] <- out
  map
}

#' Format CO2-equivalent HTML Unit Tag
#' 
#' Produces a typographic CO2e unit label with proper subscript "2".
#' 
#' @param prefix Optional string prefix (e.g. "(").
#' @param suffix Optional string suffix (e.g. ")").
#' @return An HTML tagList.
co2_unit <- function(prefix = "", suffix = "") {
  tags$html(
    paste0(prefix, "CO"),
    tags$sub(2, .noWS = c("after", "before")),
    paste0("e", suffix),
    .noWS = c("after", "before")
  )
}

#' Format per-Hectare HTML Unit Tag
#' 
#' Produces a typographic ha⁻¹ unit label with proper superscript "-1".
#' 
#' @param prefix Optional string prefix.
#' @param suffix Optional string suffix.
#' @return An HTML span tag.
per_ha_unit <- function(prefix = "", suffix = "") {
  span(
    paste0(prefix, "ha"),
    tags$sup(-1, .noWS = c("after", "before")),
    suffix,
    .noWS = c("after", "before")
  )
}

#' Default Coalescing Operator
#' 
#' Returns `a` if it is non-null, non-empty, and non-blank; otherwise returns `b`.
#' 
#' @param a Primary value.
#' @param b Fallback value.
#' @return Either `a` or `b`.
`%||%` <- function(a, b) {
  if (is.null(a) || length(a) == 0L) return(b)
  if (is.character(a)) {
    if (nzchar(a[1])) a else b
  } else {
    a
  }
}

#' Create ZIP Archive from Directory
#'
#' Compresses a directory into a ZIP archive using the fastest available utility
#' (zip::zip -> PowerShell Compress-Archive -> utils::zip fallback).
#' 
#' @param zipfile Destination path for the .zip archive.
#' @param source_dir Source directory whose contents will be archived.
#' @return Logical TRUE if zip creation succeeded with non-zero size, FALSE otherwise.
create_zip_file <- function(zipfile, source_dir) {
  zipfile <- normalizePath(zipfile, winslash = '/', mustWork = FALSE)
  source_dir <- normalizePath(source_dir, winslash = '/', mustWork = TRUE)
  if (file.exists(zipfile)) unlink(zipfile)

  files_to_zip <- list.files(source_dir, all.files = FALSE, recursive = TRUE)
  if (length(files_to_zip) == 0L) return(FALSE)

  # 1. Primary: Use 'zip' package (standard, fast C-based PKZIP archive, 100% Windows Explorer compatible)
  if (requireNamespace("zip", quietly = TRUE)) {
    res <- tryCatch({
      zip::zip(zipfile = zipfile, files = files_to_zip, root = source_dir)
      0L
    }, error = function(e) 1L)
    if (res == 0L && file.exists(zipfile) && file.size(zipfile) > 0) return(TRUE)
  }

  # 2. Fallback: PowerShell Compress-Archive (native Windows utility, fully Windows Explorer compatible)
  if (.Platform$OS.type == "windows") {
    ps_cmd <- sprintf(
      'powershell -NoProfile -Command "Compress-Archive -Path \'%s/*\' -DestinationPath \'%s\' -Force"',
      gsub('/', '\\\\', source_dir),
      gsub('/', '\\\\', zipfile)
    )
    res <- tryCatch(system(ps_cmd, ignore.stdout = TRUE, ignore.stderr = TRUE), error = function(e) 1L)
    if (res == 0L && file.exists(zipfile) && file.size(zipfile) > 0) return(TRUE)
  }

  # 3. Fallback: utils::zip
  old_wd <- getwd()
  setwd(source_dir)
  on.exit(setwd(old_wd), add = TRUE)
  res <- tryCatch(utils::zip(zipfile, files = files_to_zip), error = function(e) 1L)
  file.exists(zipfile) && file.size(zipfile) > 0
}

#' Format CO2-Equivalent Mass in Tonnes
#'
#' Automatically scales tonnes CO2e into t, kt, or Mt with thousand separators.
#'
#' @param val_ton Numeric value in tonnes CO2e.
#' @param null_val Fallback string when `val_ton` is NULL or non-finite.
#' @return Formatted string with unit (`t`, `kt`, or `Mt`).
fmt_co2_tons <- function(val_ton, null_val = "0 t") {
  if (is.null(val_ton) || length(val_ton) == 0L || !is.finite(as.numeric(val_ton)[1])) {
    return(null_val)
  }
  val_ton <- as.numeric(val_ton)[1]
  abs_val <- abs(val_ton)
  if (abs_val >= 1e6) {
    paste0(format(round(val_ton / 1e6, 2), big.mark = ","), " Mt")
  } else if (abs_val >= 1e3) {
    paste0(format(round(val_ton / 1e3, 2), big.mark = ","), " kt")
  } else {
    paste0(format(round(val_ton, 1), big.mark = ","), " t")
  }
}

#' Format Scalar Numeric Value
#'
#' @param x Numeric scalar.
#' @param digits Integer decimal places.
#' @param na_val Fallback string when missing or non-scalar.
#' @return Formatted character string.
fmt_num_str <- function(x, digits = 0, na_val = "N/A") {
  if (is.null(x) || length(x) != 1L || is.na(x)) return(na_val)
  format(round(as.numeric(x), digits), big.mark = ",", scientific = FALSE)
}

#' Split Formatted CO2 Value and Unit
#'
#' @param val_ton Numeric value in tonnes CO2e.
#' @param null_val Fallback string when `val_ton` is NULL or non-finite.
#' @return List with `value` and `unit`.
split_co2_unit <- function(val_ton, null_val = "0 t") {
  txt <- fmt_co2_tons(val_ton, null_val = null_val)
  m <- regmatches(txt, regexec("^(.*?)\\s+(Mt|kt|t)$", txt))[[1]]
  if (length(m) == 3L) {
    list(value = m[2], unit = m[3])
  } else {
    list(value = txt, unit = NULL)
  }
}

#' Build Framed Detail Box for Summary Cards
#'
#' @param ... UI elements inside the box.
#' @param bg Optional CSS background/border tint color.
#' @return A Shiny div tag.
detail_box <- function(..., bg = NULL) {
  tags$div(
    class = "d-flex flex-column flex-fill align-items-stretch",
    style = "min-width: 0;",
    tags$div(
      class = "border rounded px-2 py-1 h-100 d-flex flex-column justify-content-center",
      style = paste0(
        "min-height: 0;",
        if (!is.null(bg)) paste0(" background-color: ", bg, "; border-color: ", bg, " !important;")
      ),
      ...
    )
  )
}

#' Build Labelled Metric Block for Emission Cards
#'
#' @param icon_name FontAwesome icon name.
#' @param label Metric label text.
#' @param value Formatted numeric string.
#' @param unit Optional unit suffix.
#' @param icon_class CSS class for the icon.
#' @param value_size CSS font-size for the value.
#' @return A Shiny div tag.
emission_info_block <- function(icon_name, label, value, unit = NULL,
                                icon_class = "info_icon_red",
                                value_size = "inherit") {
  if (!nzchar(icon_class) || identical(icon_class, "text-secondary")) {
    icon_class <- "info_icon_red"
  }
  tags$div(
    class = "d-flex flex-column align-items-start text-start",
    style = "min-width: 0;",
    tags$span(
      class = "text-muted fw-normal",
      style = "white-space: nowrap; font-size: 0.72rem; line-height: 1.2; margin-bottom: 0.25rem;",
      icon(icon_name, class = paste("me-1", icon_class)),
      label
    ),
    tags$span(
      class = "fw-semibold",
      style = paste0(
        "display: inline-flex; flex-wrap: wrap; justify-content: flex-start; ",
        "column-gap: 0.25em; align-items: baseline; min-width: 0; line-height: 1.3; font-size: ",
        value_size, ";"
      ),
      tags$span(style = "white-space: nowrap;", value),
      if (!is.null(unit)) {
        tags$span(class = "fw-normal opacity-75", style = "white-space: nowrap; font-size: 0.78em;", unit)
      }
    )
  )
}

#' Build Emission Summary Card UI
#'
#' Shared UI builder for Carbon, GHG Flux, and Combined emission summary panels.
#'
#' @param title Banner title (e.g., "Net Carbon Emission").
#' @param net_val Net emission in tonnes CO2e.
#' @param gross_val Gross positive emission in tonnes CO2e.
#' @param seq_val Gross sequestration magnitude in tonnes CO2e.
#' @param period_str Formatted period string.
#' @param period_yrs Numeric period length in years.
#' @param total_ha Numeric total analyzed area in hectares.
#' @param subtitle_text Optional subtitle below hero figure (defaults to formatted tonnes).
#' @param middle_ui Optional UI row inserted between hero banner and gross/sequestration cards.
#' @return A Shiny div tag.
build_emission_summary_ui <- function(title, net_val, gross_val, seq_val,
                                      period_str, period_yrs, total_ha,
                                      subtitle_text = NULL,
                                      middle_ui = NULL) {
  if (isTRUE(net_val > 0)) {
    status_label  <- "Net Source"
    status_badge  <- "bg-danger"
    banner_border <- "border-danger"
    banner_bg     <- "bg-danger-subtle text-danger-emphasis"
  } else if (isTRUE(net_val < 0)) {
    status_label  <- "Net Sink"
    status_badge  <- "bg-success"
    banner_border <- "border-success"
    banner_bg     <- "bg-success-subtle text-success-emphasis"
  } else {
    status_label  <- "Neutral"
    status_badge  <- "bg-secondary"
    banner_border <- "border-secondary"
    banner_bg     <- "bg-light"
  }

  annual_net_str <- if (!is.na(period_yrs) && period_yrs > 0) {
    paste0(fmt_co2_tons(net_val / period_yrs), " CO\u2082e yr\u207b\u00b9")
  } else "N/A"
  area_str <- if (!is.na(total_ha) && total_ha > 0) paste0(fmt_num_str(total_ha), " ha") else "N/A"
  intensity_str <- if (!is.na(total_ha) && total_ha > 0 && !is.na(period_yrs) && period_yrs > 0) {
    paste0(fmt_num_str(net_val / (total_ha * period_yrs), 2), " t CO\u2082e ha\u207b\u00b9 yr\u207b\u00b9")
  } else "N/A"

  if (is.null(subtitle_text)) {
    subtitle_text <- paste0("(", fmt_num_str(net_val), " t CO\u2082e)")
  }

  tags$div(
    class = "d-flex flex-column gap-2",
    style = "font-size: 0.85rem;",
    tags$div(
      class = paste("p-3 rounded border", banner_border, banner_bg),
      tags$div(
        class = "d-flex justify-content-between align-items-center mb-1",
        tags$span(class = "fw-bold text-uppercase small", style = "letter-spacing: 0.5px;", title),
        tags$span(class = paste("badge", status_badge), status_label)
      ),
      tags$div(
        class = "d-flex align-items-baseline gap-2",
        tags$span(style = "font-size: 1.5rem; font-weight: 700;", fmt_co2_tons(net_val)),
        tags$span(class = "fw-semibold", "CO\u2082e")
      ),
      tags$div(class = "small text-muted", subtitle_text)
    ),
    middle_ui,
    fluidRow(
      column(
        6,
        tags$div(
          class = "p-2 rounded border bg-light text-start",
          tags$div(class = "small text-muted mb-1", icon("fire", class = "text-danger me-1"), "Gross Emission"),
          tags$div(class = "fw-bold text-danger", style = "font-size: 1.05rem;", fmt_co2_tons(gross_val)),
          tags$div(class = "text-muted", style = "font-size: 0.72rem;", paste0(fmt_num_str(gross_val), " t"))
        )
      ),
      column(
        6,
        tags$div(
          class = "p-2 rounded border bg-light text-start",
          tags$div(class = "small text-muted mb-1", icon("seedling", class = "text-success me-1"), "Sequestration"),
          tags$div(class = "fw-bold text-success", style = "font-size: 1.05rem;", fmt_co2_tons(seq_val)),
          tags$div(class = "text-muted", style = "font-size: 0.72rem;", paste0(fmt_num_str(seq_val), " t"))
        )
      )
    ),
    tags$div(
      class = "border rounded p-2 bg-light",
      tags$table(
        class = "table table-sm table-borderless mb-0",
        style = "font-size: 0.8rem;",
        tags$tbody(
          tags$tr(
            tags$td(class = "text-muted py-1", icon("calendar", class = "me-1 text-secondary"), "Period:"),
            tags$td(class = "text-end fw-semibold py-1", period_str)
          ),
          tags$tr(
            tags$td(class = "text-muted py-1", icon("gauge-high", class = "me-1 text-secondary"), "Annual Net:"),
            tags$td(class = "text-end fw-semibold py-1", annual_net_str)
          ),
          tags$tr(
            tags$td(class = "text-muted py-1", icon("ruler-combined", class = "me-1 text-secondary"), "Total Area:"),
            tags$td(class = "text-end fw-semibold py-1", area_str)
          ),
          tags$tr(
            tags$td(class = "text-muted py-1", icon("chart-line", class = "me-1 text-secondary"), "Mean Intensity:"),
            tags$td(class = "text-end fw-semibold py-1", intensity_str)
          )
        )
      )
    )
  )
}
