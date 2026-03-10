library(shiny)
library(leaflet)
library(shinyTree)
library(bslib)
library(shinycssloaders)

ui <- page_fluid(
  title = "BIAD mini shiny",
  theme = bs_theme(
    version = 5,
    bg = "#FAFAFA",
    fg = "#263238",
    primary = "#1976D2",
    secondary = "#1565C0",
    success = "#2E7D32",
    warning = "#EF6C00"
  ),
  tags$head(
    tags$style(HTML(
      "
      body {
        background:
          radial-gradient(circle at top, rgba(33, 150, 243, 0.12), transparent 28rem),
          linear-gradient(180deg, #f5f8fc 0%, #eef3f8 100%);
        color: #263238;
        font-family: Roboto, Arial, sans-serif;
      }
      .app-hero {
        position: relative;
        display: flex;
        align-items: center;
        gap: 1rem;
        flex-wrap: wrap;
        margin-bottom: 1.25rem;
        padding: 1.3rem 1.5rem;
        border-radius: 1.35rem;
        overflow: hidden;
        background-color: #1976d2;
        background-image:
          radial-gradient(ellipse at top, #2196f3, #1976d2),
          radial-gradient(ellipse at bottom, #1565c0, #1976d2);
        color: #ffffff;
        box-shadow: 0 22px 44px rgba(21, 101, 192, 0.22);
      }
      .app-hero::after {
        content: '';
        position: absolute;
        inset: 0;
        background:
          linear-gradient(135deg, rgba(255, 255, 255, 0.12), transparent 42%),
          repeating-linear-gradient(
            135deg,
            rgba(255, 255, 255, 0.06) 0,
            rgba(255, 255, 255, 0.06) 8px,
            transparent 8px,
            transparent 20px
          );
        pointer-events: none;
      }
      .app-hero__logo img {
        max-height: 56px;
        width: auto;
        filter: drop-shadow(0 10px 18px rgba(0, 0, 0, 0.18));
      }
      .app-hero__logo,
      .app-hero__body {
        position: relative;
        z-index: 1;
      }
      .app-hero__title {
        margin: 0;
        font-size: 1.8rem;
        font-weight: 700;
        letter-spacing: 0.01em;
      }
      .app-hero__copy {
        margin: 0.25rem 0 0;
        max-width: 48rem;
        color: rgba(255, 255, 255, 0.88);
        font-size: 0.98rem;
      }
      .app-hero__eyebrow {
        display: inline-flex;
        margin: 0 0 0.3rem;
        padding: 0.24rem 0.55rem;
        border-radius: 999px;
        background: rgba(255, 255, 255, 0.16);
        color: rgba(255, 255, 255, 0.92);
        font-size: 0.78rem;
        font-weight: 700;
        letter-spacing: 0.08em;
        text-transform: uppercase;
      }
      .bslib-card {
        border: 1px solid rgba(25, 118, 210, 0.08);
        border-radius: 1.2rem;
        box-shadow: 0 12px 30px rgba(21, 101, 192, 0.08);
        overflow: hidden;
      }
      .card-header {
        border-bottom: 1px solid rgba(25, 118, 210, 0.1);
        background: linear-gradient(180deg, rgba(25, 118, 210, 0.08), rgba(25, 118, 210, 0.02));
        color: #0d47a1;
        font-weight: 700;
      }
      .status-banner {
        border-radius: 1.1rem;
        padding: 0.9rem 1rem;
        margin-bottom: 1rem;
        font-weight: 600;
        border: 1px solid transparent;
        box-shadow: 0 10px 24px rgba(21, 101, 192, 0.08);
      }
      .status-banner--info {
        background: #e8f2fe;
        color: #0d47a1;
        border-color: rgba(25, 118, 210, 0.12);
      }
      .status-banner--success {
        background: #e8f7ee;
        color: #0b5c32;
        border-color: rgba(46, 125, 50, 0.12);
      }
      .status-banner--warning {
        background: #fff2e8;
        color: #a84300;
        border-color: rgba(239, 108, 0, 0.14);
      }
      .status-banner--error {
        background: #fde7e9;
        color: #8a1c2d;
        border-color: rgba(179, 38, 30, 0.14);
      }
      .search-card .nav-link {
        font-weight: 600;
        color: #607d8b;
      }
      .search-card .nav-link.active {
        color: #1565c0;
      }
      .top-layout,
      .workspace-layout {
        margin-bottom: 1rem;
      }
      .top-card,
      .results-card,
      .detail-panel {
        display: flex;
        flex-direction: column;
      }
      .search-card,
      .map-card {
        height: clamp(34rem, 72vh, 44rem);
      }
      .search-card .card-body,
      .map-card .card-body,
      .results-card .card-body,
      .detail-panel .card-body {
        display: flex;
        flex: 1 1 auto;
        flex-direction: column;
        min-height: 0;
      }
      .search-card .card-body {
        overflow: auto;
      }
      .results-card {
        min-height: 38rem;
      }
      .results-card .card-body {
        min-height: 35rem;
      }
      .results-table-wrap {
        flex: 1 1 auto;
        min-height: 0;
      }
      .results-card .dataTables_wrapper {
        height: 100%;
      }
      .results-card table.dataTable tbody tr.selected > * {
        box-shadow: inset 0 0 0 9999px rgba(25, 118, 210, 0.12);
        color: #102a43;
      }
      .results-card .dataTables_info {
        padding-top: 0.75rem;
        color: #607d8b;
        font-size: 0.9rem;
      }
      .help-copy,
      .result-summary,
      .result-help {
        color: #546e7a;
      }
      .help-copy,
      .result-summary {
        margin-bottom: 0.75rem;
      }
      .result-help {
        margin-top: 0.75rem;
        font-size: 0.92rem;
      }
      .details-stack {
        display: flex;
        flex-direction: column;
        gap: 1rem;
        height: 100%;
        min-height: 38rem;
      }
      .details-stack > .bslib-card {
        flex: 1 1 0;
      }
      .detail-panel {
        min-height: 11rem;
      }
      .detail-panel .shiny-spinner-output-container {
        min-height: 6rem;
      }
      .detail-panel .dataTables_wrapper {
        margin-bottom: 0;
      }
      .map-card > .card-header {
        background-color: #1976d2;
        background-image:
          radial-gradient(ellipse at top, #2196f3, #1976d2),
          radial-gradient(ellipse at bottom, #1565c0, #1976d2);
        color: #ffffff;
        border-bottom: none;
      }
      .map-summary {
        display: grid;
        grid-template-columns: repeat(auto-fit, minmax(130px, 1fr));
        gap: 0.75rem;
        margin-bottom: 0.9rem;
      }
      .map-summary__item {
        padding: 0.8rem 0.9rem;
        border-radius: 1rem;
        background: linear-gradient(180deg, #ffffff, #f4f8fc);
        border: 1px solid rgba(25, 118, 210, 0.1);
        box-shadow: inset 0 1px 0 rgba(255, 255, 255, 0.9);
      }
      .map-summary__item.is-accent {
        background:
          linear-gradient(180deg, rgba(33, 150, 243, 0.18), rgba(25, 118, 210, 0.08)),
          #ffffff;
        border-color: rgba(25, 118, 210, 0.18);
      }
      .map-summary__label {
        display: block;
        margin-bottom: 0.25rem;
        color: #607d8b;
        font-size: 0.76rem;
        font-weight: 700;
        letter-spacing: 0.05em;
        text-transform: uppercase;
      }
      .map-summary__value {
        display: block;
        color: #102a43;
        font-size: 1.1rem;
        font-weight: 700;
      }
      .map-summary__note {
        grid-column: 1 / -1;
        margin: 0;
        color: #607d8b;
        font-size: 0.9rem;
      }
      .map-canvas-wrap {
        flex: 1 1 auto;
        min-height: 0;
      }
      .map-canvas-wrap .shiny-spinner-output-container,
      .map-canvas-wrap .html-widget,
      .map-canvas-wrap .leaflet,
      .map-canvas-wrap .leaflet-container,
      #map {
        height: 100% !important;
        min-height: 0;
        border-radius: 1rem;
        box-shadow: inset 0 0 0 1px rgba(25, 118, 210, 0.08);
      }
      .btn-primary {
        border-color: #1565c0;
        background-color: #1976d2;
        background-image: linear-gradient(180deg, #2196f3, #1976d2);
        box-shadow: 0 10px 18px rgba(25, 118, 210, 0.2);
      }
      .btn-primary:hover,
      .btn-primary:focus {
        border-color: #0d47a1;
        background-image: linear-gradient(180deg, #1e88e5, #1565c0);
      }
      .form-control:focus,
      .form-select:focus,
      .selectize-input.focus {
        border-color: rgba(25, 118, 210, 0.55);
        box-shadow: 0 0 0 0.25rem rgba(25, 118, 210, 0.14);
      }
      .w-100 {
        width: 100%;
      }
      @media (max-width: 991.98px) {
        .app-hero {
          padding: 1.1rem 1.15rem;
        }
        .search-card,
        .map-card {
          height: auto;
        }
        .results-card {
          min-height: 28rem;
        }
        .results-card .card-body {
          min-height: 24rem;
        }
        .results-table-wrap {
          min-height: 18rem;
        }
        .details-stack {
          min-height: auto;
        }
        .map-canvas-wrap {
          min-height: 50vh;
        }
      }
      "
    ))
  ),
  div(
    class = "app-hero",
    div(
      class = "app-hero__logo",
      a(
        href = "https://biadwiki.org/",
        target = "_blank",
        rel = "noopener noreferrer",
        img(
          src = "https://biadwiki.org/biad.logo.png",
          alt = "BIAD logo"
        )
      )
    ),
    div(
      class = "app-hero__body",
      tags$span(class = "app-hero__eyebrow", "BIAD"),
      tags$p(class = "app-hero__title", "BIAD mini shiny"),
      tags$p(
        class = "app-hero__copy",
        "Search the BIAD database, inspect related records, and browse matching sites on the map."
      )
    )
  ),
  uiOutput("status_banner"),
  layout_columns(
    class = "top-layout",
    col_widths = breakpoints(md = c(12, 12), lg = c(4, 8)),
    gap = "1rem",
    fill = FALSE,
    fillable = FALSE,
    card(
      class = "search-card top-card",
      card_header("Search"),
      navset_card_underline(
        id = "tabpan",
        nav_panel(
          title = "Keyword Search",
          selectizeInput(
            "table",
            "Table",
            choices = tables,
            options = list(placeholder = "Select a table")
          ),
          uiOutput("fields_ui"),
          textInput(
            "location",
            "Text to match",
            value = "",
            placeholder = "Example: Bell Beaker or Hungary"
          ),
          tags$p(
            class = "help-copy",
            "Searches for partial matches in the selected field."
          ),
          actionButton(
            "find_matches",
            "Search",
            class = "btn-primary w-100"
          )
        ),
        nav_panel(
          title = "Distance Search",
          textInput(
            "name",
            "Place name",
            value = "",
            placeholder = "Example: Budapest, Hungary"
          ),
          tags$p(
            class = "help-copy",
            "Use a place name or enter latitude and longitude."
          ),
          layout_column_wrap(
            width = 1 / 2,
            numericInput("latitude", "Latitude", value = NULL, step = 0.0001),
            numericInput("longitude", "Longitude", value = NULL, step = 0.0001)
          ),
          sliderInput(
            "distance",
            "Distance in km",
            min = 1,
            max = 100,
            value = 10,
            step = 1
          ),
          actionButton(
            "find_matches_dis",
            "Search Nearby",
            class = "btn-primary w-100"
          )
        )
      )
    ),
    card(
      class = "map-card top-card",
      full_screen = TRUE,
      card_header("Map"),
      uiOutput("map_summary"),
      div(
        class = "map-canvas-wrap",
        withSpinner(
          leafletOutput("map", height = "100%"),
          type = 4,
          color = "#1976D2"
        )
      )
    )
  ),
  layout_columns(
    class = "workspace-layout",
    col_widths = breakpoints(md = c(12, 12), lg = c(4, 8)),
    gap = "1rem",
    fill = FALSE,
    fillable = FALSE,
    card(
      class = "results-card",
      full_screen = TRUE,
      card_header("Results"),
      uiOutput("result_summary"),
      div(
        class = "results-table-wrap",
        withSpinner(
          DT::DTOutput("result_table"),
          type = 4,
          color = "#1976D2",
          proxy.height = "400px"
        )
      ),
      uiOutput("result_help")
    ),
    div(
      class = "details-stack",
      card(
        class = "detail-panel tree-panel",
        full_screen = TRUE,
        card_header("Related Records"),
        withSpinner(
          shinyTree("siteTree"),
          type = 4,
          color = "#1976D2",
          proxy.height = "90px"
        )
      ),
      card(
        class = "detail-panel table-panel",
        full_screen = TRUE,
        card_header("Selected Data"),
        withSpinner(
          DT::DTOutput("selTxt"),
          type = 4,
          color = "#1976D2",
          proxy.height = "90px"
        )
      )
    )
  )
)
