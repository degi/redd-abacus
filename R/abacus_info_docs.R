### ==========================================================================
### REDD-Abacus SP — Module Documentation & Information Views
### ==========================================================================
### Comprehensive methodological guides, formulas, and references for each
### main tab page: Land Cover, Emission, Projection, and Economic Trade-Off.
### Sourced from REDD-Abacus SP User Manual (Harja et al. 2011) & ICRAF docs.
### ==========================================================================

customIncludeMarkdown <- function(path, table_class = "table table-striped table-bordered table-hover") {
  md_lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
  has_jekyll_img <- any(grepl("\\{\\{\\s*['\"]/images/[^'\"]+['\"]\\s*\\|\\s*relative_url\\s*\\}\\}", md_lines))
  has_rel_img <- any(grepl("(?:\\.\\.?/)+images/", md_lines, perl = TRUE))

  render_path <- path
  if (has_jekyll_img || has_rel_img) {
    tmp_md <- tempfile(fileext = ".md")
    on.exit(unlink(tmp_md), add = TRUE)
    # Use absolute filesystem paths so image embedding is independent of the temp Markdown file's location.
    img_root <- normalizePath(
      if (dir.exists("www/images")) "www/images" else "docs/images",
      winslash = "/",
      mustWork = TRUE
    )
    md_lines <- gsub(
      "\\{\\{\\s*['\"]/images/([^'\"]+)['\"]\\s*\\|\\s*relative_url\\s*\\}\\}",
      paste0(img_root, "/\\1"),
      md_lines,
      perl = TRUE
    )
    md_lines <- gsub(
      "(?:\\.\\.?/)+images/([^)\\s\"']+)",
      paste0(img_root, "/\\1"),
      md_lines,
      perl = TRUE
    )
    writeLines(md_lines, tmp_md, useBytes = TRUE)
    render_path <- tmp_md
  }

  if (!requireNamespace("markdown", quietly = TRUE)) {
    stop("The R package 'markdown' is required to render the in-app documentation.", call. = FALSE)
  }
  html_out <- as.character(includeMarkdown(render_path))
  # Inject Bootstrap classes into all <table> tags
  html_out <- gsub("<table>", sprintf('<table class="%s">', table_class), html_out, fixed = TRUE)
  html_out <- gsub("<img ", '<img class="img-fluid rounded border my-2" ', html_out, fixed = TRUE)
  HTML(html_out)
}

#' Helper to generate a standardized documentation section header
doc_download_controls <- function(key, class = NULL) {
  tags$div(
    class = paste(
      "doc-download-controls d-flex align-items-center gap-2",
      if (!is.null(class)) class
    ),
    downloadButton(
      paste0("download_docs_", key, "_md"),
      "Markdown",
      class = "btn-sm btn-outline-secondary"
    ),
    downloadButton(
      paste0("download_docs_", key, "_pdf"),
      "PDF",
      class = "btn-sm btn-outline-secondary"
    )
  )
}

doc_header <- function(title, subtitle, icon_name, badge_text = "Methodology & Reference", download_key = NULL) {
  title_content <- tags$div(
    tags$h4(
      class = "fw-bold mb-1 d-flex align-items-center gap-2",
      style = "color: #540b0e;",
      icon(icon_name, class = "text-secondary"),
      title
    ),
    tags$div(class = "text-muted", style = "font-size: 0.9rem;", subtitle)
  )
  badge <- tags$span(
    class = "badge bg-danger-subtle text-danger-emphasis border border-danger-subtle px-2 py-1 align-self-center",
    style = "font-size: 0.75rem; letter-spacing: 0.5px;",
    badge_text
  )

  if (is.null(download_key)) {
    return(tags$div(
      class = "d-flex justify-content-between align-items-start flex-wrap gap-2 pb-3 mb-4 border-bottom",
      title_content,
      badge
    ))
  }

  bslib::card_header(
    title_content,
    bslib::toolbar(
      doc_download_controls(download_key),
      badge,
      align = "right",
      gap = "0.5rem"
    ),
    class = "d-flex justify-content-between align-items-center flex-wrap gap-2"
  )
}

doc_page_card <- function(page, key, additional_tabs = list()) {
  page$attribs$style <- "min-height: 0; overflow-y: auto;"
  tabs <- do.call(
    bslib::navset_card_tab,
    c(
      list(
        id = paste0(key, "_info_subtabs"),
        nav_panel("Overview", page)
      ),
      additional_tabs,
      list(height = "calc(100vh - 180px)")
    )
  )

  tabs$children[[1]] <- htmltools::tagAppendAttributes(
    htmltools::tagAppendChild(
      tabs$children[[1]],
      bslib::toolbar(doc_download_controls(key), align = "right")
    ),
    class = "d-flex align-items-center justify-content-between flex-wrap"
  )

  htmltools::tagAppendAttributes(tabs, class = "doc-page-card")
}

#' Helper to generate a styled sub-tab documentation card
doc_subtab_card <- function(title, icon_name, description, details_list = NULL, badge = NULL) {
  tags$div(
    class = "card shadow-sm border mb-4",
    style = "border-radius: 8px; overflow: hidden;",
    tags$div(
      class = "card-header bg-light d-flex align-items-center justify-content-between py-2 px-3",
      tags$div(
        class = "fw-semibold d-flex align-items-center gap-2",
        style = "font-size: 0.95rem; color: #540b0e;",
        icon(icon_name, class = "text-primary opacity-75"),
        title
      ),
      if (!is.null(badge)) tags$span(class = "badge bg-secondary-subtle text-secondary-emphasis border", style = "font-size: 0.7rem;", badge)
    ),
    tags$div(
      class = "card-body p-3",
      style = "font-size: 0.88rem; line-height: 1.55;",
      tags$p(class = "mb-2", description),
      if (!is.null(details_list) && length(details_list) > 0) {
        tags$ul(
          class = "mb-0 ps-3",
          style = "font-size: 0.85rem;",
          lapply(details_list, function(item) {
            tags$li(class = "mb-1", item)
          })
        )
      }
    )
  )
}


#' Helper to generate a styled formula box with variable definitions
doc_formula_card <- function(title, formula_html, explanation = NULL, var_table = NULL) {
  tags$div(
    class = "card border mb-4",
    style = "border-radius: 8px; background-color: #fafbfc;",
    tags$div(
      class = "card-header bg-white border-bottom py-2 px-3 d-flex align-items-center gap-2",
      icon("square-root-variable", class = "text-info"),
      tags$span(class = "fw-semibold", style = "font-size: 0.9rem;", title)
    ),
    tags$div(
      class = "card-body p-3",
      tags$div(
        class = "p-3 my-2 text-center rounded border bg-white shadow-sm",
        style = "font-family: 'Cambria Math', 'STIX Two Math', 'Times New Roman', serif; font-size: 1.15rem; letter-spacing: 0.5px; color: #1a1a1a;",
        formula_html
      ),
      if (!is.null(explanation)) tags$p(class = "text-muted small mt-2 mb-2", explanation),
      if (!is.null(var_table) && nrow(var_table) > 0) {
        tags$div(
          class = "table-responsive mt-2",
          tags$table(
            class = "table table-sm table-borderless mb-0",
            style = "font-size: 0.82rem;",
            tags$tbody(
              apply(var_table, 1, function(row) {
                tags$tr(
                  tags$td(class = "fw-semibold py-1 pe-2 text-nowrap", style = "width: 15%; font-family: monospace; color: #540b0e;", row[1]),
                  tags$td(class = "py-1 text-muted", row[2])
                )
              })
            )
          )
        )
      }
    )
  )
}

#' Helper to render reference citations
doc_references_card <- function(refs) {
  tags$div(
    class = "card border shadow-sm mb-4",
    style = "border-radius: 8px; background-color: #fff;",
    tags$div(
      class = "card-header bg-light py-2 px-3 d-flex align-items-center gap-2",
      icon("book", class = "text-secondary"),
      tags$span(class = "fw-semibold", style = "font-size: 0.9rem;", "Key References & Citations")
    ),
    tags$div(
      class = "card-body p-3",
      tags$ol(
        class = "mb-0 ps-3",
        style = "font-size: 0.82rem; line-height: 1.5; color: #495057;",
        lapply(refs, function(r) tags$li(class = "mb-2", r))
      )
    )
  )
}


### ==========================================================================
### 1. LAND COVER MODULE DOCUMENTATION
### ==========================================================================

landcover_info_content <- tags$div(
  class = "container-fluid py-3 px-3",
  style = "max-height: calc(100vh - 180px); overflow-y: auto;",
  
  doc_header(
    title = "Land Cover Module Documentation",
    subtitle = "Analysis of Land Use and Cover Trajectory (ALUCT) & Spatial Transition Dynamics",
    icon_name = "earth-asia",
    badge_text = "Spatial Baseline & Transitions"
  ),
  
  tags$div(
    class = "alert alert-light border shadow-sm mb-4 p-3",
    style = "border-left: 4px solid #540b0e !important; font-size: 0.9rem;",
    tags$strong("Module Overview: "),
    "The Land Cover module establishes the geographic, categorical, and temporal foundation for REDD-Abacus. ",
    "It implements the ", tags$strong("ALUCT (Analysis of Land Use and Cover Trajectory)"), " approach developed by ",
    "the World Agroforestry Centre (ICRAF) to ingest multi-temporal spatial datasets, validate spatial consistency, ",
    "compute land cover transition matrices across zonation strata, and calculate historical landscape area trends."
  ),
  
  tags$h5(class = "fw-bold text-dark mt-4 mb-3 d-flex align-items-center gap-2", icon("layer-group", class = "text-secondary"), "Sub-Tabs Description & Workflows"),
  
  doc_subtab_card(
    title = "1. Land Cover Maps",
    icon_name = "map",
    description = "Manages raster and vector spatial data layers representing multi-temporal land cover distributions and spatial planning zonations.",
    details_list = list(
      tagList(tags$strong("Supported Data Formats: "), "GeoTIFF rasters (.tif, .tiff) and ESRI Shapefiles (.shp, or .zip containing .shp, .shx, .dbf, .prj). Rasterization is handled automatically via high-performance spatial stars pipelines."),
      tagList(tags$strong("Grid Consistency: "), "All land cover rasters in a project must share identical spatial bounds, pixel resolution, coordinate reference system (CRS), and pixel grid alignment."),
      tagList(tags$strong("Categorical Legend: "), "Each land cover type has an integer class ID, label, color code, and description. Re-labeling or color changes update all maps reactively."),
      tagList(tags$strong("Spatial Zonation Maps: "), "Vector or raster planning boundaries (e.g., administrative districts, forest concession blocks, conservation zones, peat soil strata) can be overlaid on the land cover maps. This allows transition and emission analysis to be conducted independently per zone.")
    ),
    badge = "Input & Mapping"
  ),
  
  doc_subtab_card(
    title = "2. Land Cover Changes",
    icon_name = "code-compare",
    description = "Cross-tabulates land cover distributions between two time periods to quantify active landscape conversions and historical area dynamics.",
    details_list = list(
      tagList(tags$strong("Transition Matrix: "), "A two-way contingency matrix where rows represent initial land cover at time t1 and columns represent subsequent land cover at time t2. The diagonal cells (i = j) reflect persistence (land that did not change), while off-diagonal cells (i ≠ j) quantify active deforestation, agricultural expansion, or reforestation."),
      tagList(tags$strong("Land Cover Area Trend: "), "A continuous multi-year area visualization tracking total hectares of each land cover category over all uploaded historical map years."),
      tagList(tags$strong("Single-Map Area View: "), "Selecting a single map instead of a pair allows inspecting static area distributions across zones without transition overlay."),
      tagList(tags$strong("Zonation Filters: "), "The transition matrix can be filtered to a single zone or multi-select combined zones to inspect zone-specific drivers of land change.")
    ),
    badge = "Matrix & Trajectories"
  ),
  
  tags$h5(class = "fw-bold text-dark mt-4 mb-3 d-flex align-items-center gap-2", icon("database", class = "text-secondary"), "Free & Open Spatial Data Sources"),
  
  doc_subtab_card(
    title = "Global Peatland Map (GPM 2022) — Peat Soil Zonation",
    icon_name = "layer-group",
    description = tagList(
      "The bundled peatland distribution dataset in REDD-Abacus is taken from the ",
      tags$a(href = "https://globalpeatlands.org/", target = "_blank", class = "fw-bold text-decoration-none", "Global Peatlands Initiative (GPI)"),
      ", coordinated by the United Nations Environment Programme (UNEP) and Greifswald Mire Centre. All resources from this initiative are open and freely available for research, conservation, and policy planning."
    ),
    details_list = list(
      tagList(tags$strong("Dataset & Coverage: "), "Global Peatland Map 2022 (GLOpeat GPA22WGS), providing global coverage at 1×1 km (~30 arc-second) resolution in WGS 84 coordinate system."),
      tagList(tags$strong("Classification Scheme: "), "Identifies organic peat soils across landscapes: Class 1 = ", tags$span(style = "color:#8B4513; font-weight:600;", "Peat"), " (Peat dominated), Class 2 = ", tags$span(style = "color:#D2B48C; font-weight:600;", "Peat mixture"), " (Peat in soil mosaic), and Class 3 = ", tags$span(style = "color:#A8C090; font-weight:600;", "Mineral soil"), " (all non-peat areas within the study area)."),
      tagList(tags$strong("Application in REDD-Abacus: "), "Importing the peat layer as a zonation map automatically crops and warps the global dataset to the exact boundary of your uploaded land cover map. This enables stratified GHG accounting: land conversions on drained organic soils trigger substantial continuous oxidation emissions (CO₂, N₂O), while mineral soils follow biomass stock differences."),
      tagList(tags$strong("One-Click Import: "), "Available directly in the Options menu (gear icon in the top navbar) once a base land cover map is uploaded.")
    ),
    badge = "Free & Open Resource"
  ),
  
  doc_subtab_card(
    title = "Multi-Temporal Land Cover Data — MapBiomas Project",
    icon_name = "earth-americas",
    description = tagList(
      "The example multi-temporal land cover datasets provided with REDD-Abacus (such as the Tanjung Jabung Barat, Jambi series 1990–2024) are taken from the ",
      tags$a(href = "https://mapbiomas.org/", target = "_blank", class = "fw-bold text-decoration-none", "MapBiomas Project"),
      ". MapBiomas produces annual, high-resolution historical land use and land cover maps that are completely free and open to the public."
    ),
    details_list = list(
      tagList(tags$strong("Methodology & Resolution: "), "Annual wall-to-wall 30 m pixel resolution classifications produced by processing historical Landsat satellite imagery collections with machine learning algorithms on Google Earth Engine."),
      tagList(tags$strong("Standardized Categories: "), "Consistent hierarchical classes separating natural forest formations (primary forest, secondary forest, mangrove, peat swamp forest) from agricultural expansion (oil palm, rubber, timber plantations, mosaics, and cropland)."),
      tagList(tags$strong("Transition Dynamics: "), "MapBiomas multi-decadal time-series allow REDD-Abacus to reconstruct historical Analysis of Land Use and Cover Trajectory (ALUCT) transition matrices, calculate empirical conversion probabilities, and project Business-As-Usual baseline trajectories."),
      tagList(tags$strong("Open Data License: "), "All MapBiomas datasets and methodologies are publicly accessible under Creative Commons (CC-BY-SA) licenses to foster transparent, community-driven landscape and climate governance.")
    ),
    badge = "Free & Open Resource"
  ),
  
  tags$h5(class = "fw-bold text-dark mt-4 mb-3 d-flex align-items-center gap-2", icon("calculator", class = "text-secondary"), "Mathematical Formulation"),
  
  doc_formula_card(
    title = "Transition Probability Matrix (Markovian Rate)",
    formula_html = tags$div(
      tags$div("P", tags$sub("i,j"), " = ", tags$span(style = "border-bottom: 1px solid black; padding-bottom: 2px;", "A", tags$sub("i,j")), " / ", tags$span("∑", tags$sub("k"), " A", tags$sub("i,k")), " = ", tags$span(style = "border-bottom: 1px solid black; padding-bottom: 2px;", "A", tags$sub("i,j")), " / ", "A", tags$sub("i"), "(t", tags$sub("1"), ")"),
      tags$div(style = "font-size: 0.9rem; margin-top: 6px; color: #555;", "subject to:  ∑", tags$sub("j"), " P", tags$sub("i,j"), " = 1.0  for all rows i")
    ),
    explanation = "The transition probability P(i,j) represents the fraction of land cover class i at time t1 that converts to land cover class j at time t2.",
    var_table = data.frame(
      Var = c("A_i,j", "A_i(t1)", "P_i,j", "r_i,j"),
      Desc = c(
        "Observed area (ha) that transitioned from class i to class j between t1 and t2",
        "Total area of class i at initial time t1 (row sum of all transitions from i)",
        "Empirical transition probability from class i to class j over the multi-year period",
        "Annualized transition rate: r_i,j = 1 - (1 - P_i,j)^(1/T), where T = t2 - t1 in years"
      ),
      stringsAsFactors = FALSE
    )
  ),
  
  doc_references_card(list(
    "Harja D, Dewi S, van Noordwijk M, Ekadinata A, Rahmanulloh A. (2011). REDD Abacus SP - User Manual and Software. World Agroforestry Centre (ICRAF), Southeast Asia Regional Office, Bogor, Indonesia. 89p.",
    "Ekadinata A, Rahmanulloh A, Pambudhi F, Ibrahim I, van Noordwijk M, Sofiyuddin M, Sardjono MA, Rahayu S, Dewi S, Budidarsono S, Said Z. (2010). Carbon Emissions from Land Use, Land Use Change and Forestry (LULUCF) in Berau District, East Kalimantan, Indonesia. ICRAF.",
    "Widayati A, Ekadinata A, Johana F, Said Z. (2010). Consequences of land use change for carbon emissions. In: Tata HL, van Noordwijk M (eds). Human livelihoods, ecosystem services and the habitat of the Sumatra orangutan. ICRAF Southeast Asia.",
    "World Agroforestry Centre. (2009). Analysis of Land Use and Cover Trajectory (ALUCT). Bogor, Indonesia.",
    "Global Peatlands Initiative, UNEP, Greifswald Mire Centre. (2022). Global Peatland Map 2022 (GPM2022), version 2.0. United Nations Environment Programme & Greifswald Mire Centre. Sourced from: https://globalpeatlands.org/",
    "MapBiomas Project. (2024). MapBiomas: Collection of Annual Land Cover and Land Use Maps. Network MapBiomas. Sourced from: https://mapbiomas.org/"
  ))
)

landcover_info_ui <- doc_page_card(landcover_info_content, key = "landcover")
landcover_info_export_ui <- landcover_info_content


### ==========================================================================
### 2. EMISSION MODULE DOCUMENTATION
### ==========================================================================

carbon_stock_lookup_overview <- function() {
  lookup <- carbon_stock_general_lookup
  preferred_order <- c(
    "Natural forest", "Secondary forest", "Swamp forest", "Mangrove",
    "Plantation forest", "Eucalyptus plantation", "Oil palm plantation",
    "Agroforestry", "Shade coffee agroforestry", "Coffee polyculture",
    "Cacao agroforestry", "Homegarden and mixed garden agroforestry",
    "Annual cropland", "Paddy or rice field", "Perennial tree crops",
    "Agriculture", "Grassland or pasture", "Dry shrubland", "Wet shrubland",
    "Shrubland or bushland",
    "Amazonian savanna", "Cerrado savanna", "Cerrado woodland",
    "African savanna and woodland", "Open woodland and dry forest",
    "Savanna or woodland", "Wetland (non-forest)",
    "Built-up or settlement", "Bare ground or rock", "Open water", "Mining"
  )
  lookup <- lookup[match(preferred_order[preferred_order %in% lookup$key], lookup$key), , drop = FALSE]
  table_rows <- lapply(seq_len(nrow(lookup)), function(i) {
    tags$tr(
      tags$th(scope = "row", lookup$key[[i]]),
      tags$td(formatC(lookup$default[[i]], format = "f", digits = 2)),
      tags$td(paste0(
        formatC(lookup$minimum[[i]], format = "f", digits = 2),
        "–",
        formatC(lookup$maximum[[i]], format = "f", digits = 2)
      )),
      tags$td(lookup$references[[i]]),
      tags$td(lookup$values_used[[i]]),
      tags$td(
        tags$span(lookup$basis[[i]]),
        if (nzchar(lookup$note[[i]])) tags$div(class = "small text-muted mt-1", lookup$note[[i]]),
        tags$details(
          class = "small mt-1",
          tags$summary("Reference sources"),
          tags$div(class = "text-muted mt-1", lookup$sources[[i]])
        )
      )
    )
  })

  tags$section(
    id = "carbon-stock-lookup",
    class = "mb-4",
    tags$h5(
      class = "fw-bold text-dark mt-4 mb-2 d-flex align-items-center gap-2",
      icon("table", class = "text-secondary"),
      "General Carbon-Stock Lookup (AGB + BGB)"
    ),
    tags$div(
      class = "alert alert-warning small py-2 mb-2",
      tags$strong("Disclaimer: "),
      "These defaults are estimates based on global values, not locally measured stocks. Carbon stocks are sensitive to local conditions; prioritize reliable local measurements or locally applicable references whenever available. Review the original published values and methods before use."
    ),
    tags$p(
      class = "small text-muted mb-2",
      "Cross-region median proxies from the Carbon Stock Reference. Values are t C ha⁻¹; the listed range is the spread of included values, not a confidence interval. Each documented observation contributes separately; individual plot or class-stratum values are used when available, otherwise a source's published system mean counts once. Agriculture is a broad fallback: use annual cropland, paddy, perennial tree crops, oil palm, or agroforestry when the legend identifies the system. Agroforestry has additional groups for shade coffee, coffee polyculture, cacao, and homegarden/mixed garden. Dry and wet shrubland have source-defined groups. Savanna/woodland is subdivided by region and physiognomy where evidence allows; those regional groups have limited source coverage. There is no single Non-forest natural default because it combines distinct grassland, shrubland, and savanna types. Coffee subplot values are nested within one plot per system and are not independent sites. AGB-only estimates are converted with a stated BGB fallback and flagged; range midpoints are used once, not as separate observations. Some zero values for mining, bare ground, open water, and wetlands are broad national land-category proxies rather than direct measurements. Hover over the method cell for source names and caveats."
    ),
    tags$div(
      class = "table-responsive border rounded",
      tags$table(
        class = "table table-sm table-striped table-bordered align-middle mb-0",
        style = "font-size: 0.8rem;",
        tags$thead(tags$tr(
          tags$th("Lookup class"),
          tags$th("Median default (t C ha⁻¹)"),
          tags$th("Reference range"),
          tags$th("Source references"),
          tags$th("Values used"),
          tags$th("Basis / notes")
        )),
        tags$tbody(table_rows)
      )
    ),
    tags$p(
      class = "small text-muted mt-2 mb-0",
      "When a source reports only aboveground carbon, the lookup estimates AGB+BGB as AGB × 1.25 (BGB assumed 25% of AGB), clearly marked in the table. This is a rough fallback, not a universal ratio: the ",
      tags$a(
        href = "https://www.ipcc-nggip.iges.or.jp/public/2006gl/vol4.html",
        target = "_blank",
        "IPCC Guidelines"
      ),
      " and ",
      tags$a(
        href = "https://doi.org/10.1111/j.1365-2486.2005.001043.x",
        target = "_blank",
        "Mokany et al. (2006)"
      ),
      " support using vegetation-specific root-to-shoot ratios when available. Do not add BGB again to references that already report AGB+BGB."
    )
  )
}

emission_info_overview <- tags$div(
  class = "container-fluid py-3 px-3",

  doc_header(
    title = "Emission Module Documentation",
    subtitle = "Carbon Stock Accounting, Stoichiometric Conversion & GHG Fluxes",
    icon_name = "industry",
    badge_text = "Carbon Accounting & Balance"
  ),
  
  tags$div(
    class = "alert alert-light border shadow-sm mb-4 p-3",
    style = "border-left: 4px solid #540b0e !important; font-size: 0.9rem;",
    tags$strong("Module Overview: "),
    "The Emission module quantifies net greenhouse gas emissions resulting from land use and cover changes. ",
    "It implements the ", tags$strong("time-averaged carbon stock difference method"), " (IPCC Tier 2/3 approach) for biomass changes, ",
    "alongside continuous annual non-biomass GHG fluxes (peat decomposition, drainage, oxidation, and non-CO₂ gases). ",
    "All emissions and removals are converted into carbon dioxide equivalent (t CO₂e) and mapped spatially across the landscape."
  ),

  carbon_stock_lookup_overview(),
  
  tags$h5(class = "fw-bold text-dark mt-4 mb-3 d-flex align-items-center gap-2", icon("layer-group", class = "text-secondary"), "Sub-Tabs Description & Workflows"),
  
  doc_subtab_card(
    title = "1. Carbon stock change emissions",
    icon_name = "coins",
    description = "Calculates emissions and sequestration from living biomass changes based on the carbon density of each land cover class.",
    details_list = list(
      tagList(tags$strong("Time-Averaged Carbon Stock Table: "), "The editable table on the left assigns each land cover class a representative living-biomass carbon stock (C, t C ha⁻¹), normally AGB+BGB. Soil, peat, deadwood, and litter are excluded. The general lookup below uses published AGB+BGB values where available; where an included reference reports AGB only, it estimates BGB as 25% of AGB and marks that estimate. These cross-region defaults are user-configurable and can be imported from CSV."),
      tagList(tags$strong("How the emission is calculated from the table: "),
        "For every pixel in the landscape, the app looks up the carbon stock of the land cover at time t1 (C_i) and at time t2 (C_j) using the C-stock table. ",
        "The pixel-level emission intensity is: (C_i − C_j) × 44/12 (t CO₂e ha⁻¹). ",
        "When C_i > C_j the pixel is a source (positive emission); when C_i < C_j it is a sink (negative, sequestration). ",
        "Total landscape emission and sequestration are then aggregated by multiplying each pixel's intensity by its area."),
      tagList(tags$strong("How the emission intensity map is generated: "),
        "Both land cover maps (Before and After) are loaded into memory and spatially aligned. ",
        "The app reclassifies each map using the C-stock table — replacing every land cover ID with its carbon stock value. ",
        "The Before carbon-stock raster is subtracted from the After raster, then multiplied by 44/12. ",
        "The resulting raster (mapc) stores the per-pixel emission intensity (t CO₂e ha⁻¹); positive values are red (emission hotspots), negative values are green (carbon sinks)."),
      tagList(tags$strong("Gross Emission vs. Sequestration: "), "Positive pixels are summed to get total gross emission; negative pixels yield total gross sequestration. Net emission = gross emission − sequestration."),
      tagList(tags$strong("Stoichiometric Conversion: "), "Elemental carbon (C) is converted to carbon dioxide equivalent (CO₂e) using the molecular weight ratio 44/12 ≈ 3.667.")
    ),
    badge = "Biomass Stock Difference"
  ),
  
  doc_subtab_card(
    title = "2. GHG flux emissions",
    icon_name = "wind",
    description = "Accounts for continuous, recurring non-biomass emissions that occur annually throughout the period (e.g. peatland oxidation, fertilizer N₂O, and wetland CH₄).",
    details_list = list(
      tagList(tags$strong("Flux Factor Table: "),
        "The editable table assigns an annual emission factor (efactor, t CO₂e ha⁻¹ yr⁻¹) to specific land cover classes or zones. ",
        "Each row specifies: ", tags$em("source"), " (a named emission source, e.g. 'Peat_CO2'), ",
        tags$em("applies_to"), " (a semicolon-separated list of target land cover IDs, optionally zone-restricted with 'z:mapID:zoneID' tokens), and ",
        tags$em("efactor"), " (the annual rate). ",
        "Multiple sources are additive; multiple rows within the same source that apply to overlapping land covers are averaged."),
      tagList(tags$strong("How flux emission is calculated from the table: "),
        "For each pixel, the app evaluates which factor rows apply at time t1 and at time t2 separately (based on land cover ID and zone membership). ",
        "Within each source, overlapping factor rows are averaged at the pixel level; across sources, the per-source averages are summed. ",
        "The pixel flux intensity at t1 and t2 is then time-averaged: F_pixel = (EF_t1 + EF_t2) / 2 (t CO₂e ha⁻¹ yr⁻¹). ",
        "Cumulative flux emission per pixel = F_pixel × T, where T = t2 − t1 in years."),
      tagList(tags$strong("How the emission intensity map is generated: "),
        "Two intermediate rasters are built — one for emission factors evaluated at t1 (using the Before map) and one at t2 (using the After map). ",
        "These are averaged: map_ghg = (raster_t1 + raster_t2) / 2 × T. ",
        "The resulting map shows cumulative per-pixel GHG flux intensity (t CO₂e ha⁻¹) over the full period."),
      tagList(tags$strong("Zonation-restricted factors: "),
        "If a factor row is tagged with a zone (e.g. 'z:peat_map:3'), it only applies to pixels that fall within that specific zone in the specified zonation map. ",
        "This allows, for example, peat oxidation factors to be restricted to peat-soil strata only."),
      tagList(tags$strong("Peatland Drainage & Oxidation: "), "Drained peat soils undergo continuous aerobic heterotrophic decomposition, releasing large quantities of CO₂ each year independent of aboveground vegetation changes. These are best modelled as recurring annual flux factors applied to peat-zone pixels.")
    ),
    badge = "Peat & Soil Fluxes"
  ),
  
  doc_subtab_card(
    title = "3. Emissions summary",
    icon_name = "chart-simple",
    description = "Integrates carbon stock changes and GHG fluxes into combined landscape emissions and provides spatial and tabular summaries.",
    details_list = list(
      tagList(tags$strong("Total Combined Emissions: "), "The combined emission intensity map (map_all) is computed by adding the carbon stock change raster (mapc) and the GHG flux raster (map_ghg) pixel by pixel. If only one source is available, the other is treated as zero. Total = E_carbon + E_flux."),
      tagList(tags$strong("Landscape Emission Intensity Map: "), "Displays net combined emissions per hectare (t CO₂e ha⁻¹) across the landscape. Each pixel reflects both the biomass carbon stock change and the cumulative recurring flux contribution over the full analysis period."),
      tagList(tags$strong("Emission Partition (Summary box): "), "The info box breaks down gross emission, sequestration and net for each component (Carbon stock change and GHG flux) so users can see how much each source contributes to the landscape total."),
      tagList(tags$strong("Waterfall & Summary Tables: "), "Presents emissions categorized by major land transition groups, allowing rapid identification of the largest emission hotspots in the region.")
    ),
    badge = "Combined Landscape Totals"
  ),
  
  tags$h5(class = "fw-bold text-dark mt-4 mb-3 d-flex align-items-center gap-2", icon("calculator", class = "text-secondary"), "Mathematical Formulation"),
  
  doc_formula_card(
    title = "Carbon Emission Intensity Map (pixel-level)",
    formula_html = tags$div(
      tags$div(
        tags$span(style = "font-weight: bold;", "I"),
        tags$sub("C, pixel"),
        " = (C", tags$sub("i"), " − C", tags$sub("j"), ") × ",
        tags$span(style = "font-weight: bold;", "44/12"),
        "  (t CO", tags$sub("2"), "e ha⁻¹)"
      ),
      tags$div(
        tags$span(style = "font-weight: bold;", "E"),
        tags$sub("C, total"),
        " = Σ I", tags$sub("C, pixel"), " × A", tags$sub("pixel"),
        "  (t CO", tags$sub("2"), "e)",
        style = "margin-top: 4px;"
      ),
      tags$div(style = "font-size: 0.9rem; margin-top: 6px; color: #555;",
        "Implemented as: me = (m1c − m2c) × 44/12, where m1c and m2c are land cover rasters reclassified by the C-stock table."
      )
    ),
    explanation = "Each pixel's emission is the difference between its Before (C_i) and After (C_j) carbon stock, converted to CO₂e. Positive = source; negative = sink.",
    var_table = data.frame(
      Var = c("C_i", "C_j", "44/12", "A_pixel", "I_C, pixel", "E_C, total"),
      Desc = c(
        "Carbon stock of land cover class at time t1 (Before), t C ha⁻¹",
        "Carbon stock of land cover class at time t2 (After), t C ha⁻¹",
        "Molecular weight ratio of CO₂ to C: 3.6667",
        "Pixel area in hectares",
        "Per-pixel carbon emission intensity (t CO₂e ha⁻¹)",
        "Total landscape carbon emission — sum of positive pixels × area (t CO₂e)"
      ),
      stringsAsFactors = FALSE
    )
  ),
  
  doc_formula_card(
    title = "GHG Flux Emission Intensity Map (pixel-level)",
    formula_html = tags$div(
      tags$div(
        tags$span(style = "font-weight: bold;", "EF"),
        tags$sub("pixel, t"),
        " = Σ", tags$sub("src"), " avg", tags$sub("src"), "(efactor, pixel, t)",
        "  (t CO", tags$sub("2"), "e ha⁻¹ yr⁻¹)"
      ),
      tags$div(
        tags$span(style = "font-weight: bold;", "I"),
        tags$sub("flux, pixel"),
        " = (EF", tags$sub("pixel, t1"), " + EF", tags$sub("pixel, t2"), ") / 2  ×  T",
        "  (t CO", tags$sub("2"), "e ha⁻¹)",
        style = "margin-top: 4px;"
      ),
      tags$div(style = "font-size: 0.9rem; margin-top: 6px; color: #555;",
        "Implemented as: map_ghg = (raster_t1 + raster_t2) × T / 2, where each raster applies factors conditionally on land cover ID and zone membership."
      )
    ),
    explanation = paste0(
      "For each pixel and each emission source, the annual factor is averaged across overlapping factor rows within that source (intra-source average), ",
      "then summed across sources (inter-source sum). This is done separately at t1 and t2, then time-averaged and multiplied by the period length T."
    ),
    var_table = data.frame(
      Var = c("efactor", "avg_src(·, t)", "EF_pixel, t", "T", "I_flux, pixel"),
      Desc = c(
        "Annual flux emission factor from the factor table (t CO₂e ha⁻¹ yr⁻¹), applied only to matching land cover IDs and zone strata",
        "Within-source average of all factor rows whose land cover and zone conditions match the pixel at time t",
        "Total annual flux emission factor at a pixel at time t: sum of per-source averages across all active sources",
        "Duration of the analysis period in years (T = Year_t2 − Year_t1)",
        "Cumulative per-pixel GHG flux emission intensity over the full period (t CO₂e ha⁻¹)"
      ),
      stringsAsFactors = FALSE
    )
  ),
  
  doc_formula_card(
    title = "Total Combined Emissions (Biomass + GHG Fluxes)",
    formula_html = tags$div(
      tags$div(
        tags$span(style = "font-weight: bold;", "I"),
        tags$sub("total, pixel"),
        " = I", tags$sub("C, pixel"), " + I", tags$sub("flux, pixel"),
        "  (t CO", tags$sub("2"), "e ha⁻¹)"
      ),
      tags$div(
        tags$span(style = "font-weight: bold;", "E"),
        tags$sub("total"),
        " = Σ", tags$sub("pixel"), " I", tags$sub("total, pixel"), " × A", tags$sub("pixel"),
        "  (t CO", tags$sub("2"), "e)",
        style = "margin-top: 4px;"
      ),
      tags$div(style = "font-size: 0.9rem; margin-top: 6px; color: #555;",
        "Implemented as: map_all = mapc + map_ghg (pixel-by-pixel raster addition)."
      )
    ),
    explanation = "The combined intensity map is the direct pixel-wise sum of the carbon-stock-change raster and the GHG-flux raster. Total landscape emission integrates both components.",
    var_table = data.frame(
      Var = c("I_C, pixel", "I_flux, pixel", "I_total, pixel", "E_total"),
      Desc = c(
        "Per-pixel carbon stock change emission intensity (t CO₂e ha⁻¹)",
        "Per-pixel cumulative GHG flux emission intensity (t CO₂e ha⁻¹)",
        "Combined per-pixel emission intensity summed over both components",
        "Total landscape net emission: sum of all pixels × pixel area (t CO₂e)"
      ),
      stringsAsFactors = FALSE
    )
  ),
  
  doc_references_card(list(
    "IPCC. (2006). 2006 IPCC Guidelines for National Greenhouse Gas Inventories: Volume 4 Agriculture, Forestry and Other Land Use (AFOLU). Eggleston HS, Buendia L, Miwa K, Ngara T, Tanabe K (eds). IGES, Japan.",
    "Mokany K, Raison RJ, Prokushkin AS. (2006). Critical analysis of root:shoot ratios in terrestrial biomes. Global Change Biology, 12(1), 84–96. https://doi.org/10.1111/j.1365-2486.2005.001043.x",
    "Hergoualc’h K, Verchot LV. (2014). Greenhouse gas emission factors for land use and land-use change in Southeast Asian peatlands. Mitigation and Adaptation Strategies for Global Change, 19(6), 789–807. https://doi.org/10.1007/s11027-013-9511-x",
    "Hairiah K, Dewi S, Agus F, van Noordwijk M, Rahayu S, Velarde SJ. (2010). Measuring Carbon Stocks Across Land Use Systems: A Manual. World Agroforestry Centre (ICRAF), SE Asia Regional Office, Brawijaya University, and ICALRRD. Bogor, Indonesia.",
    "Page SE, Siegert F, Rieley JO, Boehm HV, Jayak A, Limin S. (2002). The amount of carbon released from peat and forest fires in Indonesia during 1997. Nature, 420: 61-65.",
    "Sitompul SM, Hairiah K, van Noordwijk M, Palm CA. (2001). Carbon stocks of tropical land use systems as part of the global C balance: effects of forest conversion and options for clean development activities. ASB Lecture Note 4A. ICRAF, Bogor."
  ))
)



emission_info_ui <- local({
  tabs <- navset_card_tab(
    id = "emission_info_subtabs",
    nav_panel("Overview", emission_info_overview),
    nav_panel("Carbon Stock Reference", customIncludeMarkdown("docs/ref/Carbon_Stock_Reference.md")),
    nav_panel("Peat GHG Flux Factors", customIncludeMarkdown("docs/ref/Peat_GHG_Flux_Factors.md")),
    nav_panel("Mineral Soil GHG Flux Factors", customIncludeMarkdown("docs/ref/Mineral_Soil_GHG_Flux_Factors.md"))
  )

  tabs$children[[1]] <- htmltools::tagAppendAttributes(
    htmltools::tagAppendChild(
      tabs$children[[1]],
      bslib::toolbar(doc_download_controls("emission"), align = "right")
    ),
    class = "d-flex align-items-center justify-content-between flex-wrap"
  )
  tabs
})

emission_info_export_ui <- tagList(
  emission_info_overview,
  tags$div(class = "doc-page-break"),
  customIncludeMarkdown("docs/ref/Carbon_Stock_Reference.md"),
  tags$div(class = "doc-page-break"),
  customIncludeMarkdown("docs/ref/Peat_GHG_Flux_Factors.md"),
  tags$div(class = "doc-page-break"),
  customIncludeMarkdown("docs/ref/Mineral_Soil_GHG_Flux_Factors.md")
)

write_documentation_download <- function(content, title, file, format = c("md", "pdf")) {
  format <- match.arg(format)

  required_packages <- c("xml2")
  if (identical(format, "md")) {
    required_packages <- c(required_packages, "rmarkdown")
  } else {
    required_packages <- c(required_packages, "chromote", "base64enc")
  }
  missing_packages <- required_packages[
    !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
  ]
  if (length(missing_packages) > 0) {
    stop(
      "Documentation export requires R package(s): ",
      paste(missing_packages, collapse = ", "),
      call. = FALSE
    )
  }

  if (identical(format, "md") && !rmarkdown::pandoc_available()) {
    stop("Markdown export requires Pandoc.", call. = FALSE)
  }

  export_dir <- tempfile("redd-abacus-doc-")
  if (!dir.create(export_dir)) {
    stop("Could not create a temporary documentation export directory.", call. = FALSE)
  }
  on.exit(unlink(export_dir, recursive = TRUE), add = TRUE)

  html_path <- file.path(export_dir, "documentation.html")
  document <- htmltools::tags$html(
    lang = "en",
    htmltools::tags$head(
      htmltools::tags$meta(charset = "utf-8"),
      htmltools::tags$title(title),
      htmltools::tags$style(htmltools::HTML("
        @page { size: A4; margin: 15mm 15mm 17mm; }
        * { box-sizing: border-box; }
        html { background: #fff; }
        body {
          margin: 0;
          color: #263238;
          background: #fff;
          font-family: Arial, Helvetica, sans-serif;
          font-size: 10pt;
          line-height: 1.5;
          -webkit-print-color-adjust: exact;
          print-color-adjust: exact;
        }
        .doc-export { width: 100%; }
        .doc-export .container-fluid {
          width: 100%;
          max-width: none;
          height: auto !important;
          max-height: none !important;
          overflow: visible !important;
          padding: 0 !important;
        }
        .doc-export h1, .doc-export h2, .doc-export h3,
        .doc-export h4, .doc-export h5, .doc-export h6 {
          color: #540b0e;
          font-family: Arial, Helvetica, sans-serif;
          font-weight: 700;
          line-height: 1.25;
          page-break-after: avoid;
          break-after: avoid;
        }
        .doc-export h1 {
          margin: 0 0 12pt;
          padding-bottom: 7pt;
          border-bottom: 2px solid #a34a50;
          font-size: 21pt;
        }
        .doc-export h2 {
          margin: 20pt 0 8pt;
          padding-bottom: 4pt;
          border-bottom: 1px solid #d9b8ba;
          font-size: 15pt;
        }
        .doc-export h3 { margin: 15pt 0 6pt; font-size: 12pt; }
        .doc-export h4 { margin: 12pt 0 5pt; font-size: 11pt; }
        .doc-export h5, .doc-export h6 { margin: 10pt 0 5pt; font-size: 10pt; }
        .doc-export p { margin: 0 0 8pt; }
        .doc-export ul, .doc-export ol { margin: 4pt 0 10pt; padding-left: 20pt; }
        .doc-export li { margin: 0 0 3pt; }
        .doc-export .text-muted { color: #59666f !important; }
        .doc-export .container-fluid > .card-header {
          display: block;
          margin-bottom: 12pt;
          padding: 0 0 9pt;
          border: 0;
          border-bottom: 2px solid #a34a50;
          background: #fff;
        }
        .doc-export .container-fluid > .border-bottom {
          margin-bottom: 12pt !important;
          padding-bottom: 9pt !important;
          border-bottom: 2px solid #a34a50 !important;
        }
        .doc-export .container-fluid > .border-bottom h4 {
          margin: 0 0 4pt;
          font-size: 19pt;
        }
        .doc-export .badge {
          display: inline-block;
          padding: 3pt 6pt;
          border: 1px solid #d9b8ba;
          border-radius: 3pt;
          color: #7d242b;
          background: #f9eeee;
          font-size: 8pt;
          font-weight: 600;
        }
        .doc-export .card {
          display: block;
          margin: 0 0 12pt;
          border: 1px solid #d5dbe3;
          border-radius: 5px;
          background: #fff;
          box-shadow: none !important;
          break-inside: avoid;
          page-break-inside: avoid;
        }
        .doc-export .card-header {
          padding: 6pt 8pt;
          border-bottom: 1px solid #d5dbe3;
          background: #f2f5f8;
          font-weight: 700;
        }
        .doc-export .card-body { padding: 8pt 9pt; }
        .doc-export .alert {
          margin: 0 0 12pt;
          padding: 8pt 10pt;
          border: 1px solid #d5dbe3;
          border-left: 3px solid #7d242b !important;
          border-radius: 4px;
          background: #f7f8fa;
          break-inside: avoid;
          page-break-inside: avoid;
        }
        .doc-export .table-responsive { width: 100%; overflow: visible !important; }
        .doc-export table {
          width: 100%;
          margin: 5pt 0 11pt;
          border-collapse: collapse;
          table-layout: auto;
          font-size: 8.5pt;
        }
        .doc-export th, .doc-export td {
          padding: 4pt 5pt;
          border: 1px solid #cbd5e1;
          text-align: left;
          vertical-align: top;
          overflow-wrap: anywhere;
        }
        .doc-export th { background: #edf1f5; font-weight: 700; }
        .doc-export tbody tr:nth-child(even) { background: #f8fafc; }
        .doc-export thead { display: table-header-group; }
        .doc-export tfoot { display: table-footer-group; }
        .doc-export tr { break-inside: avoid; page-break-inside: avoid; }
        .doc-export img { max-width: 100%; height: auto; }
        .doc-export a { color: #540b0e; overflow-wrap: anywhere; }
        .doc-export blockquote {
          margin: 8pt 0;
          padding: 4pt 10pt;
          border-left: 3px solid #a34a50;
          color: #46535c;
        }
        .doc-export code, .doc-export pre {
          font-family: Consolas, monospace;
          font-size: 8.5pt;
        }
        .doc-export pre {
          padding: 8pt;
          border: 1px solid #d5dbe3;
          background: #f7f8fa;
          white-space: pre-wrap;
          overflow-wrap: anywhere;
        }
        .doc-page-break {
          display: block;
          height: 0;
          break-before: page;
          page-break-before: always;
        }
        @media print {
          a { text-decoration: none; }
          .doc-export .card, .doc-export .alert { box-shadow: none !important; }
        }
      "))
    ),
    htmltools::tags$body(htmltools::tags$main(class = "doc-export", content))
  )

  htmltools::save_html(
    document,
    file = html_path,
    libdir = file.path(export_dir, "assets")
  )

  html_doc <- xml2::read_html(html_path)
  controls <- xml2::xml_find_all(
    html_doc,
    "//*[contains(concat(' ', normalize-space(@class), ' '), ' doc-download-controls ')]"
  )
  xml2::xml_remove(controls)

  img_nodes <- xml2::xml_find_all(html_doc, "//img[@src]")
  for (img_node in img_nodes) {
    src_val <- xml2::xml_attr(img_node, "src")
    if (!is.na(src_val) && grepl("^images/", src_val)) {
      src_file <- file.path("www", src_val)
      if (!file.exists(src_file)) {
        src_file <- file.path("docs", src_val)
      }
      if (file.exists(src_file)) {
        dest_file <- file.path(export_dir, src_val)
        dir.create(dirname(dest_file), recursive = TRUE, showWarnings = FALSE)
        file.copy(src_file, dest_file, overwrite = TRUE)
      }
    }
  }

  xml2::write_html(html_doc, file = html_path)

  if (identical(format, "md")) {
    rmarkdown::pandoc_convert(
      input = html_path,
      to = "gfm",
      output = file,
      options = "--wrap=none"
    )
  } else {
    browser <- chromote::ChromoteSession$new()
    on.exit(browser$close(), add = TRUE)
    html_url <- paste0(
      "file:///",
      normalizePath(html_path, winslash = "/", mustWork = TRUE)
    )
    browser$Page$navigate(url = html_url)
    browser$Runtime$evaluate(
      expression = paste0(
        "new Promise(resolve => {",
        "const ready = () => document.fonts.ready.then(() => ",
        "requestAnimationFrame(() => requestAnimationFrame(resolve)));",
        "if (document.readyState === 'complete') ready();",
        "else window.addEventListener('load', ready, { once: true });",
        "})"
      ),
      awaitPromise = TRUE,
      returnByValue = TRUE
    )
    pdf <- browser$Page$printToPDF(
      printBackground = TRUE,
      preferCSSPageSize = TRUE,
      displayHeaderFooter = FALSE
    )
    writeBin(base64enc::base64decode(pdf$data), file)
  }
}

### ==========================================================================
### 3. PROJECTION MODULE DOCUMENTATION
### ==========================================================================

projection_info_content <- tags$div(
  class = "container-fluid py-3 px-3",
  style = "max-height: calc(100vh - 180px); overflow-y: auto;",
  
  doc_header(
    title = "Projection Module Documentation",
    subtitle = "Forward-Looking Baseline Projections (FREL/BAU) & Intervention Scenarios",
    icon_name = "arrow-trend-up",
    badge_text = "Scenario Modeling & FREL"
  ),
  
  tags$div(
    class = "alert alert-light border shadow-sm mb-4 p-3",
    style = "border-left: 4px solid #540b0e !important; font-size: 0.9rem;",
    tags$strong("Module Overview: "),
    "The Projection module simulates future land use change and emission trajectories over multiple multi-year planning iterations. ",
    "It establishes a ", tags$strong("Business-As-Usual (BAU) reference baseline"), " (Forest Reference Emission Level / FREL) ",
    "using Markov chain transition probabilities, and models policy, spatial planning, or conservation interventions ",
    "to evaluate emissions avoidance potential, offset percentages, and multi-scenario trajectories."
  ),
  
  tags$h5(class = "fw-bold text-dark mt-4 mb-3 d-flex align-items-center gap-2", icon("layer-group", class = "text-secondary"), "Sub-Tabs Description & Workflows"),
  
  doc_subtab_card(
    title = "1. Intervention scenarios",
    icon_name = "arrows-split-up-and-left",
    description = "Defines and configures alternative management scenarios by modifying transition probabilities, zonation filters, and carbon stocks.",
    details_list = list(
      tagList(tags$strong("Markov Chain Projection: "), "Future land cover areas are simulated by iteratively multiplying the current land distribution vector by the transition probability matrix (TPM): L(t+1) = L(t) × P."),
      tagList(tags$strong("Baseline Scenario (Scenario 0): "), "Represents the unmodified historical transition matrix continuing into the future without intervention (the Reference Level)."),
      tagList(tags$strong("Scenario Interventions: "), "Users can alter specific transition probabilities in the spreadsheet (e.g. reducing conversion from natural forest to monoculture plantations, promoting agroforestry, or enforcing zero-deforestation moratoria)."),
      tagList(tags$strong("Automatic Normalization: "), "Whenever off-diagonal transition probabilities are altered, row elements are automatically normalized so the sum of row probabilities remains exactly 1.0."),
      tagList(tags$strong("Scenario Settings: "), "Scenarios support custom iteration period counts, custom zonation restrictions, and custom carbon stocks or flux emission sources.")
    ),
    badge = "Policy & Spatial Interventions"
  ),
  
  doc_subtab_card(
    title = "2. Projection summary",
    icon_name = "chart-simple",
    description = "Compares cumulative emissions over time across all created scenarios and computes relative mitigation performance.",
    details_list = list(
      tagList(tags$strong("Multi-Scenario Comparison Chart: "), "Displays interactive trajectory curves for all scenarios alongside their corresponding baseline traces, with shaded deviation areas between baseline and scenario lines."),
      tagList(tags$strong("Emission Type Switcher: "), "Allows toggling cumulative projections between: (1) Net emission (sum of all carbon fluxes and removals), (2) Positive emission (gross deforestation & degradation emissions only), and (3) Negative emission (carbon sequestration/removals only)."),
      tagList(tags$strong("Deviation Summary Cards: "), "Each scenario displays its total cumulative emission offset (Δ kt CO₂e) and percentage deviation relative to baseline, alongside full scenario parameter settings (zonation, iterations, flux sources).")
    ),
    badge = "Trajectories & Mitigation Summary"
  ),
  
  tags$h5(class = "fw-bold text-dark mt-4 mb-3 d-flex align-items-center gap-2", icon("calculator", class = "text-secondary"), "Mathematical Formulation"),
  
  doc_formula_card(
    title = "Markov Chain State Transition & Cumulative Projections",
    formula_html = tags$div(
      tags$div("L(t + 1) = L(t) × P", style = "margin-bottom: 6px;"),
      tags$div("E", tags$sub("cum"), "(N) = ∑", tags$sub("k=0"), tags$sup("N"), " E(k)  (kt CO", tags$sub("2"), "e)")
    ),
    explanation = "L(t) is a 1×m row vector of land cover areas across m classes. P is the m×m Transition Probability Matrix. Cumulative emissions are summed over all projection iteration periods k = 0 to N.",
    var_table = data.frame(
      Var = c("L(t)", "P", "E(k)", "E_cum(N)"),
      Desc = c(
        "Row vector of land cover areas (ha) at iteration step t",
        "Transition Probability Matrix (Markov matrix) defining conversion probabilities between classes",
        "Emissions generated during projection period k (from iteration k-1 to k)",
        "Cumulative emissions accumulated from the reference baseline period through iteration N"
      ),
      stringsAsFactors = FALSE
    )
  ),
  
  doc_formula_card(
    title = "Projected Emission Deviation (Offset Percentage)",
    formula_html = tags$div(
      tags$div("ΔE = E", tags$sub("scenario, cum"), " - E", tags$sub("baseline, cum"), "  (kt CO", tags$sub("2"), "e)"),
      tags$div(style = "font-size: 0.95rem; margin-top: 6px;", "Offset % = (ΔE / |E", tags$sub("baseline, cum"), "|) × 100%")
    ),
    explanation = "Dividing by the absolute value |E_baseline| guarantees that the percentage sign strictly matches the direction of emission change (negative offset % = emission reduction / sink increase).",
    var_table = data.frame(
      Var = c("ΔE", "Offset %", "Negative ΔE", "Positive ΔE"),
      Desc = c(
        "Emission deviation between scenario cumulative total and baseline cumulative total",
        "Percentage emission change relative to reference baseline magnitude",
        "Desirable: scenario has lower emissions or higher carbon sequestration than baseline (green banner)",
        "Undesirable: scenario has higher emissions or lower carbon sequestration than baseline (red banner)"
      ),
      stringsAsFactors = FALSE
    )
  ),
  
  doc_references_card(list(
    "Harja D, Dewi S, van Noordwijk M, Ekadinata A, Rahmanulloh A. (2011). REDD Abacus SP - User Manual and Software. Section 5: Simulation Scenario with ABACUS. World Agroforestry Centre (ICRAF), Bogor, Indonesia.",
    "van Noordwijk, M., Dewi S., Suyanto, Minang P., White D., Robiglio V., Hoang MH., Ekadinata A, Mulia R., Harja D. (2011). Abatement cost curves relating past greenhouse gas emissions to the economic gains they allowed. Project Report. ICRAF Southeast Asia.",
    "Pagiola S, Bosquet B. (2009). Estimating the Costs of REDD+ at the Country Level. Version 2.2, Forest Carbon Partnership Facility (FCPF), World Bank, Washington DC. 22p."
  ))
)

projection_info_ui <- doc_page_card(
  projection_info_content,
  key = "projection",
  additional_tabs = list(
    nav_panel(
      "Modifying Scenarios Guide",
      customIncludeMarkdown("docs/ref/Projection_Scenario_Modification.md")
    )
  )
)

projection_info_export_ui <- tagList(
  projection_info_content,
  tags$div(class = "doc-page-break"),
  customIncludeMarkdown("docs/ref/Projection_Scenario_Modification.md")
)


### ==========================================================================
### 4. ECONOMIC TRADE-OFF MODULE DOCUMENTATION
### ==========================================================================

npv_lookup_overview <- function() {
  preferred_order <- c(
    "Natural forest", "Secondary forest", "Oil palm",
    "Annual cropland", "Paddy or rice field", "Perennial tree crops",
    "Homegarden", "Agroforestry", "Pasture or grassland",
    "Social forestry", "Timber plantation", "Agriculture"
  )
  lookup <- npv_general_lookup[
    match(preferred_order[preferred_order %in% npv_general_lookup$key], npv_general_lookup$key),
    ,
    drop = FALSE
  ]
  table_rows <- lapply(seq_len(nrow(lookup)), function(i) {
    tags$tr(
      tags$th(scope = "row", lookup$key[[i]]),
      tags$td(formatC(lookup$default[[i]], format = "f", digits = 2)),
      tags$td(paste0(
        formatC(lookup$minimum[[i]], format = "f", digits = 2),
        "–",
        formatC(lookup$maximum[[i]], format = "f", digits = 2)
      )),
      tags$td(lookup$references[[i]]),
      tags$td(lookup$values_used[[i]]),
      tags$td(
        tags$span(lookup$basis[[i]]),
        tags$div(class = "small text-muted mt-1", lookup$note[[i]]),
        tags$details(
          class = "small mt-1",
          tags$summary("Source values and assumptions"),
          tags$div(class = "text-muted mt-1", lookup$source_details[[i]])
        )
      )
    )
  })

  tags$section(
    id = "npv-default-lookup",
    class = "mb-4",
    tags$h5(
      class = "fw-bold text-dark mt-4 mb-2 d-flex align-items-center gap-2",
      icon("table", class = "text-secondary"),
      "General NPV Lookup (US$ ha⁻¹)"
    ),
    tags$div(
      class = "alert alert-warning small py-2 mb-2",
      tags$strong("Disclaimer: "),
      "These defaults are broad global proxies, not locally calibrated NPV estimates. NPV depends strongly on local yields, prices, costs, discount rates, time horizons, and accounting basis; prioritize local data and locally applicable studies. Review the original published values and assumptions before use."
    ),
    tags$p(
      class = "small text-muted mb-2",
      "Broad global median proxies assembled from published per-hectare NPV values. Each separately reported value or scenario contributes once; range-only results contribute one midpoint. Sources differ in discount rate, time horizon, price year, and private/social accounting basis, and values are not adjusted for inflation. These values are illustrative defaults, not locally calibrated estimates. Prioritize local evidence and review the published sources before use."
    ),
    tags$div(
      class = "table-responsive border rounded",
      tags$table(
        class = "table table-sm table-striped table-bordered align-middle mb-0",
        style = "font-size: 0.8rem;",
        tags$thead(tags$tr(
          tags$th("Lookup class"),
          tags$th("Median default (US$ ha⁻¹)"),
          tags$th("Reference range"),
          tags$th("Source references"),
          tags$th("Values used"),
          tags$th("Basis / notes")
        )),
        tags$tbody(table_rows)
      )
    ),
    tags$p(
      class = "small text-muted mt-2 mb-0",
      "The broad Agriculture row pools distinct crop and agroforestry systems. A source's sensitivity scenarios are observations for this proxy, not independent studies; source counts show distinct references, not statistical independence. See ",
      tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('npv_view_reference_doc_link', Date.now(), {priority: 'event'}); return false;",
        "Land Use NPV References"
      ),
      " for published values, assumptions, and source links."
    )
  )
}

economic_info_content <- tags$div(
  class = "container-fluid py-3 px-3",
  style = "max-height: calc(100vh - 180px); overflow-y: auto;",
  
  doc_header(
    title = "Economic Trade-Off Module Documentation",
    subtitle = "Opportunity Cost Analysis & Bottom-Up Abatement Cost Curves",
    icon_name = "dollar-sign",
    badge_text = "Opportunity Costs & Carbon Pricing"
  ),
  
  tags$div(
    class = "alert alert-light border shadow-sm mb-4 p-3",
    style = "border-left: 4px solid #540b0e !important; font-size: 0.9rem;",
    tags$strong("Module Overview: "),
    "The Economic Trade-Off module assesses the financial feasibility of emissions reduction strategies by evaluating the ",
    tags$strong("Opportunity Cost of REDD+"), ". It quantifies the economic benefits foregone by choosing not to convert ",
    "high-carbon forest landscapes into agricultural or commercial uses. By ranking all land use transitions by their cost per ",
    "unit of emission reduction ($/t CO₂e), it constructs an ", tags$strong("Abatement Cost Curve (Opportunity Cost Curve)"), " ",
    "to identify cost-effective mitigation options and calculate required compensation incentives."
  ),

  npv_lookup_overview(),
  
  tags$h5(class = "fw-bold text-dark mt-4 mb-3 d-flex align-items-center gap-2", icon("layer-group", class = "text-secondary"), "Core Concepts & Workflows"),
  
  doc_subtab_card(
    title = "Net Present Value (NPV) & Profitability Analysis",
    icon_name = "hand-holding-dollar",
    description = "Measures the net discounted economic return of each land use system over its lifecycle, expressed on a per-hectare basis ($/ha).",
    details_list = list(
      tagList(tags$strong("Discounted Cash Flows: "), "Discounts future streams of revenues and establishment/operational costs back to present-day value using an annual discount rate r (typically 10-15% for private stance, 3-5% for social stance)."),
      tagList(tags$strong("Opportunity Cost of Land Conversion: "), "When land changes from class i to class j, the net economic gain is the difference in NPV plus any one-time land clearing/timber extraction benefits: ΔNPV = NPV_j - NPV_i + NPV_conversion."),
      tagList(tags$strong("Accounting Stances: "), "Private accounting reflects actual financial returns to landholders (market prices, subsidies, taxes). Social accounting adjusts for shadow prices, subsidies, and non-market environmental externalities."),
      tagList(tags$strong("Reactive Spreadsheet Editing: "), "NPV values can be adjusted directly in the editable table on the Abatement Cost Curve page to observe real-time shifts in the opportunity cost curve.")
    ),
    badge = "$ / ha Financial Return"
  ),
  
  doc_subtab_card(
    title = "Abatement Cost Curve (Opportunity Cost Curve)",
    icon_name = "chart-column",
    description = "Plots cumulative emission reductions on the horizontal axis against the opportunity cost per ton of CO₂e on the vertical axis, covering both biomass carbon stock changes and optional recurring GHG fluxes across land-cover transitions.",
    details_list = list(
      tagList(tags$strong("Bar Width: "), "Represents the total transition emissions generated by that specific land-cover change (t CO₂e or Mt CO₂e), combining biomass carbon stock change and any selected GHG flux sources (e.g., peat drainage/oxidation). Wider bars represent transitions responsible for larger emission volumes."),
      tagList(tags$strong("Bar Height: "), "Represents the opportunity cost per unit of emission avoided ($/t CO₂e): the ratio between the net economic gain (ΔNPV) and the combined emission intensity (biomass carbon stock change plus active GHG flux) of the transition."),
      tagList(tags$strong("GHG Flux Incorporation: "), "When one or more GHG flux sources are selected (in Historical or Projected mode), each transition bar incorporates a time-averaged annual flux rate F_avg = (F_i + F_j) / 2 multiplied by the period duration T (years), using zone-matched factors where zonation applies and summing across active sources. Hover tooltips and bar annotations display the contributing flux source(s) and split total emission into Carbon stock vs. flux source components."),
      tagList(tags$strong("Sorting Order: "), "Bars are sorted from lowest cost (left) to highest cost (right). Transitions on the far left represent the cheapest opportunities to reduce emissions."),
      tagList(tags$strong("Negative Opportunity Costs ('Win-Win'): "), "Transitions below the zero line (negative cost) represent economically inefficient practices where emissions can be avoided with net positive economic gains."),
      tagList(tags$strong("Carbon Price Threshold ($/t CO₂e): "), "A user-defined carbon price (e.g. $5 or $10/t CO₂e) creates a horizontal cutoff threshold. Any transition below the threshold is economically viable to avoid via carbon incentive payments; transitions above the threshold represent land uses too lucrative to compensate with carbon finance alone.")
    ),
    badge = "$ / t CO₂e Abatement Ranking"
  ),

  tags$div(
    class = "alert alert-warning border shadow-sm mb-4 p-3",
    style = "border-left: 4px solid #b45309 !important; font-size: 0.88rem;",
    tags$div(
      class = "fw-semibold mb-1 d-flex align-items-center gap-2",
      icon("triangle-exclamation", class = "text-warning"),
      "Note: Persistent Emissions Are Not Included on the Curve"
    ),
    tags$p(
      class = "mb-1",
      "The Abatement Cost Curve only plots ", tags$strong("land-cover change transitions (i ≠ j)"),
      ", because opportunity cost (ΔNPV) measures economic trade-offs from converting one land use to another. ",
      tags$strong("Persistent (unchanged) areas (i = j)"), " involve no conversion (zero biomass carbon stock change and ΔNPV = 0) and are therefore excluded from the curve bars."
    ),
    tags$p(
      class = "mb-0",
      "As a result, when continuous GHG fluxes exist on unchanged land (such as ongoing oxidation in persistent drained peatlands), ",
      tags$strong("the cumulative emissions displayed on the Abatement Cost Curve may be lower than total landscape emissions"),
      " reported in the Emission or Projection modules. When persistent fluxes are present, the Abatement Cost Summary info box reports ",
      tags$em("Persistent (unchanged)"), " and ", tags$em("Total <flux>"), " separately alongside the transition-based curve breakdown."
    )
  ),
  
  tags$h5(class = "fw-bold text-dark mt-4 mb-3 d-flex align-items-center gap-2", icon("calculator", class = "text-secondary"), "Mathematical Formulation"),
  
  doc_formula_card(
    title = "Net Present Value (NPV) Formula",
    formula_html = tags$div(
      tags$div("NPV = ∑", tags$sub("t=0"), tags$sup("n"), " [ (B", tags$sub("t"), " - C", tags$sub("t"), ") / (1 + r)", tags$sup("t"), " ]  ($ / ha)")
    ),
    explanation = "B(t) is gross revenue in year t, C(t) is total cost in year t, r is the real discount rate, and n is the analytical horizon (typically 25-30 years).",
    var_table = data.frame(
      Var = c("B_t", "C_t", "r", "n", "NPV"),
      Desc = c(
        "Gross revenue / benefit ($ ha⁻¹) received in year t from crop harvest, timber, or products",
        "Total establishment, labor, input, and maintenance costs ($ ha⁻¹) incurred in year t",
        "Annual discount rate (e.g. 0.10 for 10% private discount rate)",
        "Analytical lifecycle horizon in years (standardized across comparable land use systems)",
        "Discounted sum of net revenues ($ ha⁻¹) over the full production lifecycle"
      ),
      stringsAsFactors = FALSE
    )
  ),
  
  doc_formula_card(
    title = "Opportunity Cost of Emission Avoidance (Abatement Cost)",
    formula_html = tags$div(
      tags$div("Opportunity Cost", tags$sub("i,j"), " = ", tags$span(style = "border-bottom: 1px solid black; padding-bottom: 2px;", "ΔNPV", tags$sub("i,j")), " / ", tags$span("I", tags$sub("i,j")), "  ($ / t CO", tags$sub("2"), "e)"),
      tags$div(style = "font-size: 0.95rem; margin-top: 6px; color: #555;", 
        "Opportunity Cost", tags$sub("i,j"), " = ", 
        tags$span(style = "border-bottom: 1px solid black; padding-bottom: 2px;", "(NPV", tags$sub("j"), " - NPV", tags$sub("i"), " + NPV", tags$sub("conversion"), ")"), 
        " / ", 
        tags$span("[(C", tags$sub("i"), " - C", tags$sub("j"), ") × 44/12 + ", tags$span(style = "border-bottom: 1px solid #777; padding-bottom: 1px;", "(F", tags$sub("i"), " + F", tags$sub("j"), ")"), " / 2 × T]")
      )
    ),
    explanation = paste(
      "Calculates the compensation required per ton of CO₂e to make land users indifferent between converting forest land or preserving it under REDD+.",
      "Emission intensity combines biomass carbon stock changes and selected recurring non-biomass GHG fluxes (e.g. peat drainage, soil oxidation), with the cumulative transition flux computed as the average of the initial and final land-cover factors multiplied by period duration T (summed across selected sources and matched by zone when zonation is active).",
      "Note: This formulation applies strictly to land-cover transitions (i ≠ j); persistent land covers (i = j) are omitted from the curve even if they emit recurring GHG fluxes, so curve totals exclude persistent emissions."
    ),
    var_table = data.frame(
      Var = c("ΔNPV_i,j", "I_i,j", "C_i, C_j", "F_i, F_j", "T", "NPV_conversion", "Threshold Price (P*)"),
      Desc = c(
        "Net gain in profitability ($ ha⁻¹) from converting land cover i to land cover j",
        "Total emission intensity (t CO₂e ha⁻¹) combining carbon stock changes and GHG flux emissions",
        "Biomass carbon stock (t C ha⁻¹) of initial land cover i and final land cover j",
        "Annual GHG flux emission factor (t CO₂e ha⁻¹ yr⁻¹) of land cover i and land cover j (e.g. peat oxidation)",
        "Duration of the observation or projection period in years (T)",
        "One-time net benefit ($ ha⁻¹) obtained during initial land clearing (e.g. commercial timber sales)",
        "Carbon price ($/t CO₂e) above which transitions are considered unavoidable without higher incentives"
      ),
      stringsAsFactors = FALSE
    )
  ),
  
  doc_references_card(list(
    "Monke EA, Pearson SR. (1995). The Policy Analysis Matrix for Agricultural Development. Cornell University Press, Ithaca and London. 201p.",
    "White D, Minang P (eds). (2010). Estimating the opportunity costs of REDD+: A training manual. World Bank Institute (WBI), Washington DC, USA. 212p.",
    "Swallow BM, van Noordwijk M, Dewi S, Murdiyarso D, White D, Gockowski J, Hyman G, Budidarsono S, Robiglio V, Meadu V, Ekadinata A, Agus F, Hairiah K, Mbile P, Sonwa DJ, Weise S. (2007). Opportunities for Avoided Deforestation with Sustainable Benefits: An interim report of the ASB Partnership for the Tropical Forest Margins. ASB Working Paper 42. Nairobi, Kenya.",
    "van Noordwijk M, Dewi S, Suyanto, Minang P, White D, Robiglio V, Hoang MH, Ekadinata A, Mulia R, Harja D. (2011). Abatement cost curves relating past greenhouse gas emissions to the economic gains they allowed. Project Report. ICRAF Southeast Asia, Bogor, Indonesia.",
    "Stern N. (2007). The Economics of Climate Change: The Stern Review. Cambridge University Press, Cambridge, UK. 692p."
  ))
)

economic_info_ui <- doc_page_card(
  economic_info_content,
  key = "economic",
  additional_tabs = list(
    nav_panel(
      "Basic Opportunity Cost Methods",
      customIncludeMarkdown("docs/ref/Opportunity_Cost_Basic_Methods.md")
    ),
    nav_panel(
      "Land Use NPV References",
      customIncludeMarkdown("docs/ref/Land_Use_NPV_References.md")
    )
  )
)

economic_info_export_ui <- tagList(
  economic_info_content,
  tags$div(class = "doc-page-break"),
  customIncludeMarkdown("docs/ref/Opportunity_Cost_Basic_Methods.md"),
  tags$div(class = "doc-page-break"),
  customIncludeMarkdown("docs/ref/Land_Use_NPV_References.md")
)


### ==========================================================================
### REDD-Abacus 2 — Global Software "About" UI
### ==========================================================================

about_ui <- tags$div(
  class = "container py-4",
  style = "max-width: 1140px; margin: 0 auto;",
  
  # Hero Header
  tags$div(
    class = "p-4 mb-4 bg-white border rounded shadow-sm d-flex flex-wrap align-items-center justify-content-between gap-3",
    tags$div(
      class = "d-flex align-items-center gap-3",
      tags$img(
        src = "images/abacus_logo.svg",
        height = 64,
        alt = "REDD Abacus Logo"
      ),
      tags$div(
        tags$h2(
          class = "fw-bold mb-1",
          style = "color: #540b0e;",
          "REDD Abacus 2"
        ),
        tags$div(
          class = "text-muted",
          style = "font-size: 1.05rem;",
          "Reducing Emissions from Deforestation and Degradation — Abatement Cost and Scenario Planner"
        )
      )
    ),
    tags$div(
      class = "d-flex flex-wrap gap-2 align-items-center",
      tags$span(class = "badge bg-danger-subtle text-danger-emphasis border border-danger-subtle px-3 py-2", "v2.0 Web Edition"),
      tags$a(
        href = "https://github.com/degi/redd-abacus",
        target = "_blank",
        class = "btn btn-outline-dark btn-sm d-inline-flex align-items-center gap-1",
        icon("github"), " GitHub Repository"
      )
    )
  ),
  
  # Section: Overview & 4 Pillars
  tags$div(
    class = "card shadow-sm border mb-4",
    style = "border-radius: 8px; overflow: hidden;",
    tags$div(
      class = "card-header bg-light d-flex align-items-center gap-2 py-2 px-3 fw-semibold",
      style = "font-size: 1rem; color: #540b0e;",
      icon("circle-info", class = "text-primary opacity-75"),
      "About the Software"
    ),
    tags$div(
      class = "card-body p-4",
      style = "font-size: 0.95rem; line-height: 1.6;",
      tags$p(
        tags$strong("REDD Abacus 2"),
        " is an open-source, interactive decision-support application designed for landscape-level greenhouse gas (GHG) accounting, land use dynamic modeling, and economic opportunity cost analysis. It provides subnational planners, policy analysts, conservation practitioners, and environmental economists with empirical tools to simulate emissions reduction interventions and evaluate the cost-effectiveness of REDD+ strategies via ",
        tags$strong("Abatement Cost Curves ($ / t CO₂e)"),
        "."
      ),
      tags$div(
        class = "row g-3 mt-1",
        tags$div(
          class = "col-md-6 col-lg-3",
          tags$div(
            class = "p-3 border rounded bg-light h-100 d-flex flex-column",
            tags$div(class = "fw-bold text-primary mb-1 d-flex align-items-center gap-2", icon("earth-asia"), "1. Land Cover"),
            tags$div(class = "small text-muted flex-grow-1", "Raster/vector map ingestion, legend cross-walking, multi-temporal changes, and Markov transition matrix analysis.")
          )
        ),
        tags$div(
          class = "col-md-6 col-lg-3",
          tags$div(
            class = "p-3 border rounded bg-light h-100 d-flex flex-column",
            tags$div(class = "fw-bold text-success mb-1 d-flex align-items-center gap-2", icon("industry"), "2. Emissions"),
            tags$div(class = "small text-muted flex-grow-1", "Time-averaged carbon accounting, stoichiometric 44/12 CO₂ conversion, peat oxidation, and recurring soil GHG fluxes.")
          )
        ),
        tags$div(
          class = "col-md-6 col-lg-3",
          tags$div(
            class = "p-3 border rounded bg-light h-100 d-flex flex-column",
            tags$div(class = "fw-bold text-danger mb-1 d-flex align-items-center gap-2", icon("arrow-trend-up"), "3. Projections"),
            tags$div(class = "small text-muted flex-grow-1", "Dynamic forward simulation of policy intervention scenarios vs. baseline Business-As-Usual (BAU) with trajectory deviations.")
          )
        ),
        tags$div(
          class = "col-md-6 col-lg-3",
          tags$div(
            class = "p-3 border rounded bg-light h-100 d-flex flex-column",
            tags$div(class = "fw-bold text-warning-emphasis mb-1 d-flex align-items-center gap-2", icon("dollar-sign"), "4. Economics"),
            tags$div(class = "small text-muted flex-grow-1", "Discounted cash flow (NPV) profitability, opportunity costs per unit of avoidable emission, and empirical Abatement Cost Curves.")
          )
        )
      )
    )
  ),
  
  # Two Columns: Author & Citation
  tags$div(
    class = "row g-4 mb-4",
    
    # Left: Author Information & Acknowledgments
    tags$div(
      class = "col-lg-6",
      tags$div(
        class = "card shadow-sm border h-100",
        style = "border-radius: 8px; overflow: hidden;",
        tags$div(
          class = "card-header bg-light d-flex align-items-center gap-2 py-2 px-3 fw-semibold",
          style = "font-size: 1rem; color: #540b0e;",
          icon("user-gear", class = "text-primary opacity-75"),
          "Author & Development"
        ),
        tags$div(
          class = "card-body p-4",
          style = "font-size: 0.92rem; line-height: 1.6;",
          tags$div(
            class = "d-flex align-items-start gap-3 mb-3",
            tags$div(
              class = "bg-primary-subtle text-primary rounded-circle d-flex align-items-center justify-content-center flex-shrink-0",
              style = "width: 48px; height: 48px; font-size: 1.4rem;",
              icon("user")
            ),
            tags$div(
              tags$h5(class = "fw-bold mb-0", "Degi Harja Asmara"),
              tags$div(class = "text-muted small", "Software Architect, Modeler & Lead Developer"),
              tags$div(
                class = "mt-1",
                tags$a(
                  href = "mailto:degiharja@gmail.com",
                  class = "text-decoration-none me-3 small",
                  icon("envelope"), " degiharja@gmail.com"
                ),
                tags$a(
                  href = "https://github.com/degi",
                  target = "_blank",
                  class = "text-decoration-none small",
                  icon("github"), " github.com/degi"
                )
              )
            )
          ),
          tags$hr(),
          tags$h6(class = "fw-bold mb-2", style = "color: #540b0e;", "Origins & Historical Acknowledgments:"),
          tags$p(
            class = "small text-muted mb-0",
            "REDD Abacus 2 is the modern R/Shiny successor to ",
            tags$strong("REDD Abacus SP"),
            ", originally developed at the ",
            tags$strong("World Agroforestry Centre (ICRAF) Southeast Asia Regional Program"),
            " in collaboration with Sonya Dewi, Meine van Noordwijk, Andree Ekadinata, and Arief Rahmanulloh. Supported historically through the ALLREDDI (European Commission) and REALU (BMU / Norad) initiatives."
          )
        )
      )
    ),
    
    # Right: Suggested Citation & Repository
    tags$div(
      class = "col-lg-6",
      tags$div(
        class = "card shadow-sm border h-100",
        style = "border-radius: 8px; overflow: hidden;",
        tags$div(
          class = "card-header bg-light d-flex align-items-center justify-content-between py-2 px-3 fw-semibold",
          style = "font-size: 1rem; color: #540b0e;",
          tags$div(
            class = "d-flex align-items-center gap-2",
            icon("quote-left", class = "text-primary opacity-75"),
            "Suggested Citation"
          ),
          tags$span(class = "badge bg-light text-dark border", "APA Style")
        ),
        tags$div(
          class = "card-body p-4",
          style = "font-size: 0.92rem; line-height: 1.6;",
          tags$p(
            class = "mb-2",
            "To cite REDD Abacus 2 in publications, reports, or modeling studies, please use:"
          ),
          tags$div(
            class = "p-3 bg-light border rounded mb-3 font-monospace user-select-all",
            style = "font-size: 0.88rem; line-height: 1.5; color: #1e293b; background-color: #f8fafc;",
            "Asmara, D. H. REDD Abacus 2: A Tool for Modeling Land Use Opportunity Costs and Emissions Reduction Scenarios. Software available from https://github.com/degi/redd-abacus"
          ),
          tags$p(
            class = "small text-muted mb-2",
            tags$strong("Repository: "),
            tags$a(
              href = "https://github.com/degi/redd-abacus",
              target = "_blank",
              "https://github.com/degi/redd-abacus"
            )
          ),
          tags$p(
            class = "small text-muted mb-0",
            tags$strong("License: "),
            "Open Source & Public Domain for non-commercial research, spatial planning, and education. Proper attribution is appreciated in all derived works."
          )
        )
      )
    )
  )
)
