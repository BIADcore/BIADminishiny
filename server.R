get_elements <- function(x, element) {
  newlist <- list()
  for (elt in names(x)) {
    if (elt == element) {
      newlist <- append(newlist, x[[elt]])
    } else if (is.list(x[[elt]])) {
      newlist <- append(newlist, get_elements(x[[elt]], element))
    }
  }
  newlist
}

extractData <- function(tree, selected) {
  if (is.null(tree) || is.null(selected)) {
    return(NULL)
  }

  selections <- get_selected(tree)
  if (length(selections) == 0) {
    return(NULL)
  }

  extracted <- lapply(selections, function(node) {
    if (!identical(as.character(node), "data")) {
      return(NULL)
    }

    ancestry <- attr(node, "ancestry")
    data <- selected
    if (length(ancestry) > 0) {
      for (ancestor in ancestry) {
        data <- data[[ancestor]]
      }
    }

    data[["data"]] %||% NULL
  })

  extracted <- Filter(Negate(is.null), extracted)
  if (length(extracted) > 0) extracted[[1]] else NULL
}

defaultMap <- function() {
  leaflet() |>
    addProviderTiles(leaflet::providers$CartoDB.Positron) |>
    setView(lng = 10, lat = 50, zoom = 4)
}

map_group_sites <- "site_results"
map_group_search_origin <- "search_origin"
map_group_search_radius <- "search_radius"

buildSitePopup <- function(df) {
  note_line <- ifelse(
    nzchar(df$notes),
    paste0("<br>", htmltools::htmlEscape(df$notes)),
    ""
  )
  update_line <- ifelse(
    nzchar(df$time_last_update),
    paste0("<br>Last update: ", htmltools::htmlEscape(df$time_last_update)),
    ""
  )

  paste0(
    "<strong>", htmltools::htmlEscape(df$SiteID), "</strong>",
    "<br>", htmltools::htmlEscape(df$SiteName),
    note_line,
    update_line
  )
}

updateSitesOnMap <- function(df, key = NULL, search_center = NULL, radius_m = NULL) {
  site_frame <- normalize_site_data(df)
  if (nrow(site_frame) > 0) {
    site_frame <- site_frame[!duplicated(site_frame$SiteID), , drop = FALSE]
  }

  highlight_key <- as.character(key %||% "")

  proxy <- leafletProxy("map", data = site_frame) |>
    clearMarkers() |>
    clearShapes() |>
    clearGroup(map_group_sites) |>
    clearGroup(map_group_search_origin) |>
    clearGroup(map_group_search_radius)

  if (!is.null(search_center)) {
    proxy <- proxy |>
      addCircleMarkers(
        lng = as.numeric(search_center["Longitude"]),
        lat = as.numeric(search_center["Latitude"]),
        layerId = "search_origin",
        group = map_group_search_origin,
        radius = 7,
        color = "#2E7D32",
        stroke = TRUE,
        fillOpacity = 1,
        popup = "Search origin"
      )

    if (!is.null(radius_m) && is.finite(radius_m)) {
      proxy <- proxy |>
        addCircles(
          layerId = "search_zone",
          group = map_group_search_radius,
          lng = as.numeric(search_center["Longitude"]),
          lat = as.numeric(search_center["Latitude"]),
          radius = radius_m,
          weight = 1,
          color = "#B3261E",
          fill = FALSE
        )
    }
  }

  if (nrow(site_frame) > 0) {
    colors <- if (nzchar(highlight_key)) {
      ifelse(site_frame$SiteID == highlight_key, "#B3261E", "#0F5B78")
    } else {
      rep("#0F5B78", nrow(site_frame))
    }
    radii <- if (nzchar(highlight_key)) {
      ifelse(site_frame$SiteID == highlight_key, 8, 6)
    } else {
      rep(6, nrow(site_frame))
    }

    proxy <- proxy |>
      addCircleMarkers(
        layerId = site_frame$SiteID,
        group = map_group_sites,
        lng = site_frame$Longitude,
        lat = site_frame$Latitude,
        label = site_frame$SiteName,
        popup = buildSitePopup(site_frame),
        color = colors,
        radius = radii,
        stroke = FALSE,
        fillOpacity = 0.85,
        clusterOptions = leaflet::markerClusterOptions()
      )
  }

  if (nrow(site_frame) == 0) {
    if (!is.null(search_center)) {
      proxy |>
        setView(
          lng = as.numeric(search_center["Longitude"]),
          lat = as.numeric(search_center["Latitude"]),
          zoom = 8
        )
    } else {
      proxy |> setView(lng = 10, lat = 50, zoom = 4)
    }
  } else {
    lon_range <- range(site_frame$Longitude)
    lat_range <- range(site_frame$Latitude)

    if (
      nrow(site_frame) == 1 ||
      diff(lon_range) == 0 ||
      diff(lat_range) == 0
    ) {
      proxy |>
        setView(
          lng = site_frame$Longitude[1],
          lat = site_frame$Latitude[1],
          zoom = 8
        )
    } else {
      proxy |>
        fitBounds(
          lng1 = lon_range[1],
          lng2 = lon_range[2],
          lat1 = lat_range[1],
          lat2 = lat_range[2]
        )
    }
  }
}

resetMap <- function() {
  leafletProxy("map") |>
    clearMarkers() |>
    clearShapes() |>
    clearGroup(map_group_sites) |>
    clearGroup(map_group_search_origin) |>
    clearGroup(map_group_search_radius) |>
    setView(lng = 10, lat = 50, zoom = 4)
}

pluralize <- function(n, singular, plural = paste0(singular, "s")) {
  if (length(n) == 1 && !is.na(n) && as.integer(n) == 1L) singular else plural
}

makeResultChoices <- function(df, key_col) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0 || !key_col %in% names(df)) {
    return(character(0))
  }

  keys <- replace_na_string(df[[key_col]])
  labels <- keys

  candidate_cols <- setdiff(
    c("SiteName", "Name", "Label", "LabID", "Country", "Culture1", "Type"),
    key_col
  )
  candidate_cols <- candidate_cols[candidate_cols %in% names(df)]
  if (length(candidate_cols) > 0) {
    detail <- trimws(replace_na_string(df[[candidate_cols[1]]]))
    has_detail <- nzchar(detail)
    labels[has_detail] <- paste0(keys[has_detail], " - ", detail[has_detail])
  }

  if ("DistanceKm" %in% names(df)) {
    labels <- paste0(labels, " (", format(df$DistanceKm, trim = TRUE), " km)")
  }

  stats::setNames(keys, labels)
}

buildResultTable <- function(df, key_col) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0 || !key_col %in% names(df)) {
    return(data.frame())
  }

  result_table <- data.frame(
    Key = replace_na_string(df[[key_col]]),
    stringsAsFactors = FALSE
  )

  candidate_cols <- c(
    "SiteName",
    "Name",
    "Country",
    "Culture1",
    "Type",
    "LabID",
    "DistanceKm"
  )
  candidate_cols <- candidate_cols[candidate_cols %in% names(df) & candidate_cols != key_col]

  for (col in head(candidate_cols, 3)) {
    pretty_name <- switch(
      col,
      SiteName = "Name",
      Culture1 = "Culture",
      DistanceKm = "Distance (km)",
      col
    )

    values <- if (identical(col, "DistanceKm")) {
      format(round(as.numeric(df[[col]]), 2), trim = TRUE, scientific = FALSE)
    } else {
      replace_na_string(df[[col]])
    }

    result_table[[pretty_name]] <- values
  }

  result_table
}

summarizeSearch <- function(count, shown, item_name, context = NULL) {
  message <- sprintf("%s %s matched", count, pluralize(count, item_name))
  if (!is.null(context) && nzchar(context)) {
    message <- paste(message, context)
  }
  message <- paste0(message, ".")

  if (count > shown) {
    message <- paste(message, sprintf("Showing the first %s.", shown))
  }

  message
}

withBusyNotification <- function(message, expr) {
  id <- showNotification(
    message,
    duration = NULL,
    closeButton = FALSE,
    type = "message"
  )
  on.exit(removeNotification(id), add = TRUE)
  force(expr)
}

formatSummaryValue <- function(x, digits = NULL, suffix = NULL) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) {
    return("N/A")
  }

  value <- x[[1]]
  if (is.numeric(value)) {
    if (!is.null(digits)) {
      value <- round(value, digits)
    }
    value <- format(value, big.mark = ",", scientific = FALSE, trim = TRUE)
  } else {
    value <- as.character(value)
    if (!nzchar(value)) {
      return("N/A")
    }
  }

  paste0(value, suffix %||% "")
}

mapSummaryItem <- function(label, value, accent = FALSE) {
  div(
    class = paste("map-summary__item", if (accent) "is-accent"),
    tags$span(class = "map-summary__label", label),
    tags$strong(class = "map-summary__value", value)
  )
}

emptyMapSummary <- function(note = "Run a search to populate the map summary.") {
  list(
    mode = "Waiting",
    table = "N/A",
    matched = NA_integer_,
    shown = NA_integer_,
    total = NA_integer_,
    mapped = NA_integer_,
    radius_km = NULL,
    note = note
  )
}

shinyServer(function(input, output, session) {
  search_limit <- 30L
  distance_limit <- 25L
  table_total_cache <- new.env(parent = emptyenv())

  status_message <- reactiveVal(
    if (length(startup_messages) > 0) {
      paste(unique(startup_messages), collapse = " ")
    } else {
      "Ready. Choose a search mode and run a search."
    }
  )
  status_type <- reactiveVal(if (length(startup_messages) > 0) "warning" else "info")
  result_summary_text <- reactiveVal("Run a search to load matching records.")
  result_help_text <- reactiveVal("After results load, select an item to inspect its related data.")
  current_search_table <- reactiveVal("Sites")
  current_primary_key <- reactiveVal("SiteID")
  current_search_center <- reactiveVal(NULL)
  current_radius <- reactiveVal(NULL)
  resultData <- reactiveVal(NULL)
  displaySiteData <- reactiveVal(normalize_site_data(NULL))
  selected_relatives <- reactiveVal(NULL)
  selected_table_data <- reactiveVal(NULL)
  loaded_table <- reactiveVal(NULL)
  loaded_key <- reactiveVal(NULL)
  map_summary_state <- reactiveVal(emptyMapSummary())

  set_status <- function(message, type = "info") {
    status_message(message)
    status_type(type)
  }

  set_result_panel <- function(summary, help) {
    result_summary_text(summary)
    result_help_text(help)
  }

  set_map_summary <- function(reset = FALSE, ...) {
    current <- if (reset) emptyMapSummary() else map_summary_state()
    updates <- list(...)
    if (length(updates) > 0) {
      for (nm in names(updates)) {
        current[[nm]] <- updates[[nm]]
      }
    }
    map_summary_state(current)
  }

  select_result_row <- function(index = NULL) {
    session$onFlushed(function() {
      DT::selectRows(DT::dataTableProxy("result_table"), index)
    }, once = TRUE)
  }

  clear_selection <- function(reset_map = TRUE, reset_summary = TRUE) {
    resultData(NULL)
    displaySiteData(normalize_site_data(NULL))
    selected_relatives(NULL)
    selected_table_data(NULL)
    loaded_table(NULL)
    loaded_key(NULL)
    select_result_row(NULL)
    if (reset_map) {
      resetMap()
    }
    if (reset_summary) {
      set_map_summary(reset = TRUE)
    }
  }

  ensure_connection <- function() {
    conn <<- safe_app_call(check.conn(conn), default = NULL, label = "Database connection")
    conn
  }

  get_available_fields <- function(table_name) {
    if (is.null(table_name) || !nzchar(table_name)) {
      return(character(0))
    }

    if (identical(table_name, "Sites") && nrow(allsites) > 0) {
      fields <- names(allsites)
    } else {
      connection <- ensure_connection()
      fields <- if (is.null(connection)) character(0) else get_field_list(connection, table_name)
    }

    if (identical(table_name, "Sites") && "SiteName" %in% fields) {
      fields <- c("SiteName", fields[fields != "SiteName"])
    }

    fields
  }

  resolve_primary_key <- function(table_name, result, connection = NULL) {
    primary_key <- safe_app_call(
      get.primary.column.from.table(table.name = table_name, conn = connection),
      default = NA_character_,
      label = sprintf("Primary key lookup for %s", table_name)
    )

    if (is.na(primary_key) || !primary_key %in% names(result)) {
      primary_key <- names(result)[1]
    }

    primary_key
  }

  get_table_total <- function(table_name, connection = NULL) {
    if (is.null(table_name) || !nzchar(table_name)) {
      return(NA_integer_)
    }

    if (exists(table_name, envir = table_total_cache, inherits = FALSE)) {
      return(get(table_name, envir = table_total_cache, inherits = FALSE))
    }

    if (is.null(connection)) {
      connection <- ensure_connection()
    }

    if (is.null(connection)) {
      if (identical(table_name, "Sites") && nrow(allsites) > 0) {
        return(as.integer(nrow(allsites)))
      }
      return(NA_integer_)
    }

    table_sql <- sanitize_identifier(table_name)
    total_df <- safe_app_call(
      query.database(
        paste0("SELECT COUNT(*) AS total_count FROM ", table_sql),
        conn = connection
      ),
      default = NULL,
      label = sprintf("Total row count for %s", table_name)
    )

    if (is.null(total_df) || !"total_count" %in% names(total_df) || nrow(total_df) == 0) {
      if (identical(table_name, "Sites") && nrow(allsites) > 0) {
        return(as.integer(nrow(allsites)))
      }
      return(NA_integer_)
    }

    total <- as.integer(total_df$total_count[[1]])
    assign(table_name, total, envir = table_total_cache)
    total
  }

  search_sites_in_cache <- function(field_name, query_value, limit) {
    if (!field_name %in% names(allsites)) {
      return(list(count = 0L, data = normalize_site_data(NULL)))
    }

    haystack <- replace_na_string(allsites[[field_name]])
    matches <- grepl(query_value, haystack, ignore.case = TRUE, fixed = TRUE)
    result <- allsites[matches, , drop = FALSE]

    if (nrow(result) > 0) {
      sort_key <- replace_na_string(result[[field_name]])
      result <- result[order(sort_key, result$SiteID), , drop = FALSE]
    }

    list(
      count = as.integer(sum(matches)),
      data = head(result, limit)
    )
  }

  load_record_details <- function(table_name, key, highlight_site_id = NULL, announce = TRUE) {
    key <- as.character(key %||% "")
    if (!nzchar(key)) {
      return(FALSE)
    }

    connection <- ensure_connection()
    if (is.null(connection)) {
      set_status(
        "Related records are unavailable until the database connection is restored.",
        "error"
      )
      showNotification(
        "Database connection unavailable. Matching sites can still be shown from cached data.",
        type = "error"
      )
      return(FALSE)
    }

    relatives <- withBusyNotification(
      sprintf("Loading details for %s...", key),
      safe_app_call(
        get.relatives(table.name = table_name, primary.value = key, conn = connection),
        default = NULL,
        label = sprintf("Loading related records for %s", key)
      )
    )

    if (is.null(relatives)) {
      set_status(sprintf("Could not load details for %s.", key), "error")
      showNotification("Could not load that record.", type = "error")
      return(FALSE)
    }

    selected_relatives(relatives)
    root_name <- names(relatives)[1]
    selected_table_data(relatives[[root_name]][["data"]] %||% NULL)

    if (!identical(table_name, "Sites")) {
      site_branches <- get_elements(relatives, "Sites")
      site_frames <- Filter(
        function(item) is.data.frame(item) && nrow(item) > 0,
        lapply(site_branches, function(item) item[["data"]] %||% NULL)
      )

      if (length(site_frames) > 0) {
        map_frame <- do.call(rbind, lapply(site_frames, normalize_site_data))
        map_frame <- normalize_site_data(unique(map_frame))
      } else {
        map_frame <- normalize_site_data(NULL)
      }

      displaySiteData(map_frame)
    } else if (nrow(displaySiteData()) == 0) {
      displaySiteData(normalize_site_data(relatives[[root_name]][["data"]] %||% NULL))
    }

    highlight <- as.character(highlight_site_id %||% "")
    if (!nzchar(highlight)) {
      if (identical(table_name, "Sites")) {
        highlight <- key
      } else if (nrow(displaySiteData()) == 1) {
        highlight <- displaySiteData()$SiteID[1]
      }
    }

    updateSitesOnMap(
      displaySiteData(),
      key = if (nzchar(highlight)) highlight else NULL,
      search_center = current_search_center(),
      radius_m = current_radius()
    )

    if (!identical(table_name, "Sites") && nrow(displaySiteData()) == 0) {
      if (announce) {
        set_status(
          sprintf("Loaded %s, but no linked sites were available for mapping.", key),
          "warning"
        )
      }
    } else {
      if (announce) {
        set_status(sprintf("Loaded %s and its related records.", key), "success")
      }
    }

    set_map_summary(mapped = nrow(displaySiteData()))
    loaded_table(table_name)
    loaded_key(key)
    TRUE
  }

  perform_distance_search <- function(user_coords) {
    clear_selection(reset_map = TRUE, reset_summary = TRUE)
    current_search_table("Sites")
    current_primary_key("SiteID")
    current_search_center(user_coords)
    current_radius(input$distance * 1000)
    set_result_panel(
      "Searching nearby sites...",
      "Previous search results were cleared before running the new search."
    )
    set_map_summary(
      reset = TRUE,
      mode = "Distance Search",
      table = "Sites",
      radius_km = input$distance,
      note = "Searching for sites around the selected location."
    )

    if (nrow(allsites) == 0 || nrow(coords) == 0) {
      set_result_panel(
        "No site cache is available for distance searches.",
        "Reload the app after the site cache or database connection is restored."
      )
      set_status("Distance search is unavailable because no site coordinates are loaded.", "error")
      set_map_summary(
        matched = 0L,
        shown = 0L,
        total = 0L,
        mapped = 0L,
        note = "No site cache is available in this session."
      )
      resetMap()
      return()
    }

    search_result <- withBusyNotification(
      "Searching nearby sites...",
      {
        distances <- as.vector(
          geosphere::distm(
            x = coords,
            y = matrix(
              c(user_coords["Longitude"], user_coords["Latitude"]),
              ncol = 2
            ),
            fun = geosphere::distHaversine
          )
        )

        within_radius <- which(distances <= input$distance * 1000)
        if (length(within_radius) == 0) {
          return(list(
            count = 0L,
            data = allsites[0, , drop = FALSE]
          ))
        }

        result <- allsites[within_radius, , drop = FALSE]
        result$DistanceKm <- round(distances[within_radius] / 1000, 2)
        result <- result[order(result$DistanceKm, result$SiteName, result$SiteID), , drop = FALSE]

        list(
          count = nrow(result),
          data = head(result, distance_limit)
        )
      }
    )

    if (search_result$count == 0 || nrow(search_result$data) == 0) {
      total_sites <- get_table_total("Sites", if (!is.null(conn)) conn else NULL)
      set_result_panel(
        sprintf("No sites matched within %s km.", input$distance),
        "Try a larger radius or another location."
      )
      set_status(sprintf("No sites were found within %s km.", input$distance), "warning")
      set_map_summary(
        matched = 0L,
        shown = 0L,
        total = total_sites,
        mapped = 0L,
        note = "No sites matched the current radius."
      )
      selected_relatives(NULL)
      selected_table_data(NULL)
      updateSitesOnMap(
        normalize_site_data(NULL),
        search_center = user_coords,
        radius_m = current_radius()
      )
      return()
    }

    connection_ready <- !is.null(ensure_connection())
    result <- search_result$data
    total_sites <- get_table_total("Sites", if (connection_ready) conn else NULL)
    resultData(result)
    displaySiteData(normalize_site_data(result))

    set_result_panel(
      summarizeSearch(
        search_result$count,
        nrow(result),
        "site",
        paste("within", input$distance, "km")
      ),
      if (connection_ready) {
        "The nearest site is selected automatically. Click another row in Results to switch sites."
      } else {
        "Matching sites are shown from cached data. Reconnect to open related records."
      }
    )
    set_status(
      sprintf(
        "Found %s %s within %s km.",
        search_result$count,
        pluralize(search_result$count, "site"),
        input$distance
      ),
      "success"
    )
    set_map_summary(
      reset = TRUE,
      mode = "Distance Search",
      table = "Sites",
      matched = search_result$count,
      shown = nrow(result),
      total = total_sites,
      mapped = nrow(displaySiteData()),
      radius_km = input$distance,
      note = if (connection_ready) {
        "The nearest site is selected automatically."
      } else {
        "Using cached site data because the database connection is unavailable."
      }
    )

    if (connection_ready) {
      select_result_row(1L)
      load_record_details(
        "Sites",
        as.character(result$SiteID[1]),
        highlight_site_id = as.character(result$SiteID[1]),
        announce = FALSE
      )
    } else {
      updateSitesOnMap(
        displaySiteData(),
        key = NULL,
        search_center = user_coords,
        radius_m = current_radius()
      )
    }
  }

  output$status_banner <- renderUI({
    div(
      class = paste("status-banner", paste0("status-banner--", status_type())),
      status_message()
    )
  })

  output$result_summary <- renderUI({
    tags$p(class = "result-summary", result_summary_text())
  })

  output$result_help <- renderUI({
    tags$p(class = "result-help", result_help_text())
  })

  output$result_table <- DT::renderDT({
    result <- resultData()
    validate(need(!is.null(result) && nrow(result) > 0, "Run a search to load matches."))

    DT::datatable(
      buildResultTable(result, current_primary_key()),
      rownames = FALSE,
      selection = list(mode = "single", selected = NULL, target = "row"),
      options = list(
        dom = "tip",
        pageLength = min(16L, max(8L, nrow(result))),
        lengthChange = FALSE,
        searching = FALSE,
        ordering = FALSE,
        deferRender = TRUE,
        autoWidth = TRUE,
        scrollX = TRUE
      )
    )
  })

  output$map_summary <- renderUI({
    summary <- map_summary_state()
    tiles <- list(
      mapSummaryItem("Mode", formatSummaryValue(summary$mode)),
      mapSummaryItem("Table", formatSummaryValue(summary$table)),
      mapSummaryItem("Matches", formatSummaryValue(summary$matched), accent = TRUE),
      mapSummaryItem("Loaded", formatSummaryValue(summary$shown)),
      mapSummaryItem("Table Total", formatSummaryValue(summary$total)),
      mapSummaryItem("Mapped Sites", formatSummaryValue(summary$mapped))
    )

    if (!is.null(summary$radius_km)) {
      tiles <- c(
        tiles,
        list(mapSummaryItem("Radius", formatSummaryValue(summary$radius_km, digits = 0, suffix = " km")))
      )
    }

    div(
      class = "map-summary",
      tiles,
      if (!is.null(summary$note) && nzchar(summary$note)) {
        tags$p(class = "map-summary__note", summary$note)
      }
    )
  })

  output$map <- renderLeaflet(defaultMap())

  output$fields_ui <- renderUI({
    selected_table <- input$table %||% ""
    fields <- get_available_fields(selected_table)

    if (length(fields) == 0) {
      return(tagList(
        selectizeInput(
          "field",
          "Field",
          choices = character(0),
          options = list(placeholder = "No fields available")
        ),
        tags$p(
          class = "help-copy",
          "This table is unavailable until the database connection is restored."
        )
      ))
    }

    selectizeInput(
      "field",
      "Field",
      choices = fields,
      selected = fields[1]
    )
  })

  output$siteTree <- renderTree({
    relatives <- selected_relatives()
    if (is.null(relatives)) {
      return(NULL)
    }

    treeToJSON(FromListSimple(relatives), pretty = TRUE)
  })

  output$selTxt <- DT::renderDT({
    data <- selected_table_data()
    validate(need(!is.null(data), "Select a result or a data node to inspect its values."))

    DT::datatable(
      data,
      rownames = FALSE,
      options = list(
        pageLength = min(6L, max(3L, nrow(data))),
        lengthChange = FALSE,
        searching = FALSE,
        scrollX = TRUE,
        deferRender = TRUE
      )
    )
  })

  observe({
    available_tables <- tables
    if (length(available_tables) == 0) {
      connection <- ensure_connection()
      available_tables <- get_table_list(connection)
      if ("Sites" %in% available_tables) {
        available_tables <- c("Sites", available_tables[available_tables != "Sites"])
      }
    }

    selected_table <- if (length(available_tables) > 0) available_tables[1] else character(0)
    updateSelectizeInput(
      session,
      "table",
      choices = available_tables,
      selected = selected_table,
      server = TRUE
    )
  })

  observeEvent(input$tabpan, {
    clear_selection(reset_map = TRUE)
    current_search_center(NULL)
    current_radius(NULL)
    set_result_panel(
      "Run a search to load matching records.",
      "After results load, select an item to inspect its related data."
    )
    if (identical(input$tabpan, "Distance Search")) {
      set_status(
        "Ready for a distance search. Enter a place name or coordinates.",
        "info"
      )
      set_map_summary(
        reset = TRUE,
        mode = "Distance Search",
        table = "Sites",
        note = "Enter a place name or coordinates to see site totals and matches."
      )
    } else {
      set_status(
        "Ready for a keyword search. Choose a table, field, and search term.",
        "info"
      )
      set_map_summary(
        reset = TRUE,
        mode = "Keyword Search",
        table = input$table %||% "N/A",
        note = "Run a keyword search to populate the map summary."
      )
    }
  }, ignoreInit = TRUE)

  observeEvent(input$find_matches, {
    query_value <- trimws(input$location %||% "")
    selected_table <- input$table %||% ""
    selected_field <- input$field %||% ""

    if (!nzchar(selected_table) || !nzchar(selected_field)) {
      set_result_panel(
        "Choose a table and field before searching.",
        "Then enter at least 2 characters to run the search."
      )
      set_map_summary(
        reset = TRUE,
        mode = "Keyword Search",
        table = selected_table %||% "N/A",
        note = "Choose a table and field before running a keyword search."
      )
      set_status("Choose a table and field before searching.", "warning")
      showNotification("Choose a table and field before searching.", type = "warning")
      return()
    }

    if (nchar(query_value) < 2) {
      set_result_panel(
        "Enter at least 2 characters to start a keyword search.",
        "Short searches are blocked to keep the app responsive."
      )
      set_map_summary(
        reset = TRUE,
        mode = "Keyword Search",
        table = selected_table,
        note = "Enter at least 2 characters to start the search summary."
      )
      set_status("Enter at least 2 characters to keep the search focused.", "warning")
      showNotification("Enter at least 2 characters to search.", type = "warning")
      return()
    }

    clear_selection(reset_map = TRUE, reset_summary = TRUE)
    current_search_center(NULL)
    current_radius(NULL)
    current_search_table(selected_table)
    set_result_panel(
      "Searching records...",
      "Previous search results were cleared before running the new search."
    )
    set_map_summary(
      reset = TRUE,
      mode = "Keyword Search",
      table = selected_table,
      note = sprintf("Searching %s for matches in %s.", selected_table, selected_field)
    )

    search_payload <- withBusyNotification(
      "Searching the database...",
      {
        connection <- ensure_connection()

        if (identical(selected_table, "Sites") && is.null(connection)) {
          cache_result <- search_sites_in_cache(selected_field, query_value, search_limit)
          return(list(
            count = cache_result$count,
            data = cache_result$data,
            total_table = as.integer(nrow(allsites)),
            primary_key = "SiteID",
            can_load_details = FALSE,
            from_cache = TRUE
          ))
        }

        if (is.null(connection)) {
          return(list(
            error = "The database connection is unavailable. Only cached site searches can be used right now."
          ))
        }

        available_fields <- get_available_fields(selected_table)
        if (!selected_field %in% available_fields) {
          return(list(
            error = "The selected field is unavailable. Refresh the table selection and try again."
          ))
        }

        like_value <- DBI::dbQuoteString(
          DBI::ANSI(),
          paste0("%", escape_like_value(query_value), "%")
        )
        table_sql <- sanitize_identifier(selected_table)
        field_sql <- sanitize_identifier(selected_field)

        count_sql <- paste0(
          "SELECT COUNT(*) AS match_count FROM ",
          table_sql,
          " WHERE ",
          field_sql,
          " LIKE ",
          like_value,
          " ESCAPE '\\\\'"
        )
        result_sql <- paste0(
          "SELECT * FROM ",
          table_sql,
          " WHERE ",
          field_sql,
          " LIKE ",
          like_value,
          " ESCAPE '\\\\'",
          " ORDER BY ",
          field_sql,
          " LIMIT ",
          search_limit
        )

        count_df <- safe_app_call(
          query.database(count_sql, conn = connection),
          default = NULL,
          label = sprintf("Count query for %s", selected_table)
        )
        result_df <- safe_app_call(
          query.database(result_sql, conn = connection),
          default = NULL,
          label = sprintf("Search query for %s", selected_table)
        )

        count <- if (
          !is.null(count_df) &&
          "match_count" %in% names(count_df) &&
          nrow(count_df) > 0
        ) {
          as.integer(count_df$match_count[[1]])
        } else {
          0L
        }
        if (count == 0L && !is.null(result_df) && is.data.frame(result_df)) {
          count <- nrow(result_df)
        }

        list(
          count = count,
          data = result_df,
          total_table = get_table_total(selected_table, connection),
          primary_key = NULL,
          can_load_details = TRUE,
          from_cache = FALSE,
          connection = connection
        )
      }
    )

    if (!is.null(search_payload$error)) {
      set_result_panel(
        "The search could not be completed.",
        search_payload$error
      )
      set_map_summary(
        mode = "Keyword Search",
        table = selected_table,
        matched = 0L,
        shown = 0L,
        total = get_table_total(selected_table, NULL),
        mapped = 0L,
        note = search_payload$error
      )
      set_status(search_payload$error, "error")
      showNotification(search_payload$error, type = "error")
      return()
    }

    result <- search_payload$data
    if (is.null(result) || !is.data.frame(result) || nrow(result) == 0) {
      set_result_panel(
        sprintf("No matches were found for \"%s\" in %s.", query_value, selected_table),
        "Try a different field or a more specific search."
      )
      set_map_summary(
        reset = TRUE,
        mode = "Keyword Search",
        table = selected_table,
        matched = 0L,
        shown = 0L,
        total = search_payload$total_table %||% get_table_total(selected_table, NULL),
        mapped = 0L,
        note = sprintf("%s contains \"%s\".", selected_field, query_value)
      )
      selected_relatives(NULL)
      selected_table_data(NULL)
      resetMap()
      set_status(sprintf("No matches found for \"%s\".", query_value), "warning")
      return()
    }

    primary_key <- search_payload$primary_key %||%
      resolve_primary_key(
        selected_table,
        result,
        connection = search_payload$connection %||% NULL
      )

    current_primary_key(primary_key)
    resultData(result)
    mapped_sites <- if (identical(selected_table, "Sites")) {
      nrow(normalize_site_data(result))
    } else {
      0L
    }

    item_name <- if (identical(selected_table, "Sites")) "site" else "record"
    set_result_panel(
      summarizeSearch(
        search_payload$count,
        nrow(result),
        item_name,
        paste("in", selected_table)
      ),
      if (search_payload$can_load_details) {
        "The first result is selected automatically. Click another row to switch records."
      } else {
        "Matching sites are shown from cached data. Reconnect to open related records."
      }
    )
    set_map_summary(
      reset = TRUE,
      mode = "Keyword Search",
      table = selected_table,
      matched = search_payload$count,
      shown = nrow(result),
      total = search_payload$total_table,
      mapped = mapped_sites,
      note = sprintf("%s contains \"%s\".", selected_field, query_value)
    )

    if (identical(selected_table, "Sites")) {
      displaySiteData(normalize_site_data(result))
      if (!search_payload$can_load_details) {
        updateSitesOnMap(displaySiteData(), key = NULL)
      }
    }

    if (search_payload$can_load_details) {
      select_result_row(1L)
      load_record_details(
        selected_table,
        as.character(result[[primary_key]][1]),
        announce = FALSE
      )
    }

    if (search_payload$can_load_details) {
      set_status(
        sprintf(
          "Found %s %s in %s.",
          search_payload$count,
          pluralize(search_payload$count, item_name),
          selected_table
        ),
        "success"
      )
    } else {
      set_status(
        "Showing cached site matches. Reconnect to the database to inspect related records.",
        "warning"
      )
    }
  })

  observeEvent(input$find_matches_dis, {
    name_query <- trimws(input$name %||% "")
    latitude <- suppressWarnings(as.numeric(input$latitude))
    longitude <- suppressWarnings(as.numeric(input$longitude))
    missing_latitude <- length(latitude) == 0 || is.na(latitude)
    missing_longitude <- length(longitude) == 0 || is.na(longitude)

    if (!nzchar(name_query) && (missing_latitude || missing_longitude)) {
      set_result_panel(
        "Enter a place name or both latitude and longitude.",
        "Distance searches need one of those inputs before results can be loaded."
      )
      set_map_summary(
        reset = TRUE,
        mode = "Distance Search",
        table = "Sites",
        radius_km = input$distance,
        note = "Enter a place name or coordinates to start a distance search."
      )
      set_status(
        "Enter a place name or both latitude and longitude for a distance search.",
        "warning"
      )
      showNotification(
        "Enter a place name or both latitude and longitude.",
        type = "warning"
      )
      return()
    }

    if (nzchar(name_query)) {
      if (!gmaps_available) {
        set_result_panel(
          "Place-name lookup is unavailable.",
          "Enter latitude and longitude instead, or configure GMAP_API."
        )
        set_map_summary(
          reset = TRUE,
          mode = "Distance Search",
          table = "Sites",
          radius_km = input$distance,
          note = "Place-name lookup is unavailable in this session."
        )
        set_status(
          "Place-name lookup is unavailable. Enter latitude and longitude instead.",
          "error"
        )
        showNotification(
          "GMAP_API is missing, so place-name lookup is unavailable.",
          type = "error"
        )
        return()
      }

      focus <- withBusyNotification(
        "Finding that location...",
        safe_app_call(
          ggmap::geocode(name_query),
          default = NULL,
          label = sprintf("Geocoding %s", name_query)
        )
      )

      if (is.null(focus) || anyNA(focus[c("lon", "lat")])) {
        set_result_panel(
          sprintf("Could not find coordinates for \"%s\".", name_query),
          "Try a more specific place name or enter latitude and longitude manually."
        )
        set_map_summary(
          reset = TRUE,
          mode = "Distance Search",
          table = "Sites",
          radius_km = input$distance,
          note = sprintf("Could not find coordinates for \"%s\".", name_query)
        )
        set_status(sprintf("Could not find coordinates for \"%s\".", name_query), "error")
        showNotification("Could not find that location.", type = "error")
        return()
      }

      user_coords <- c(Longitude = as.numeric(focus$lon), Latitude = as.numeric(focus$lat))
    } else {
      user_coords <- c(Longitude = longitude, Latitude = latitude)
    }

    perform_distance_search(user_coords)
  })

  observeEvent(input$result_table_rows_selected, {
    selected_row <- input$result_table_rows_selected
    table_name <- current_search_table()
    result <- resultData()
    key_col <- current_primary_key()

    if (
      is.null(result) ||
      is.null(key_col) ||
      !key_col %in% names(result) ||
      length(selected_row) == 0 ||
      selected_row[[1]] > nrow(result)
    ) {
      return()
    }

    key <- as.character(result[[key_col]][selected_row[[1]]])
    if (identical(loaded_table(), table_name) && identical(loaded_key(), key)) {
      return()
    }

    load_record_details(table_name, key)
  }, ignoreInit = TRUE, ignoreNULL = TRUE)

  observeEvent(input$map_marker_click, {
    click <- input$map_marker_click
    site_key <- as.character(click$id %||% "")

    if (!nzchar(site_key)) {
      return()
    }

    load_record_details("Sites", site_key, highlight_site_id = site_key)

    if (
      identical(current_search_table(), "Sites") &&
      !is.null(resultData()) &&
      current_primary_key() %in% names(resultData()) &&
      site_key %in% as.character(resultData()[[current_primary_key()]])
    ) {
      row_index <- match(site_key, as.character(resultData()[[current_primary_key()]]))
      if (!is.na(row_index)) {
        select_result_row(row_index)
      }
    }
  })

  observeEvent(input$siteTree, {
    relatives <- selected_relatives()
    if (is.null(relatives)) {
      return()
    }

    extracted <- extractData(input$siteTree, relatives)
    if (!is.null(extracted)) {
      selected_table_data(extracted)
    }
  }, ignoreInit = TRUE)

  observeEvent(input$distance, {
    center <- current_search_center()
    if (is.null(center)) {
      return()
    }

    perform_distance_search(center)
  }, ignoreInit = TRUE)
})
