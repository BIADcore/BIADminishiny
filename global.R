library(shiny)
library(leaflet)
library(ggmap)
library(geosphere)
library(shinyTree)
library(data.tree)
library(DT)

library(BIADconnect)

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) y else x
}

startup_messages <- character()

replace_na_string <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x
}

safe_app_call <- function(expr, default = NULL, label = "Request") {
  tryCatch(
    expr,
    error = function(e) {
      warning(sprintf("%s failed: %s", label, conditionMessage(e)))
      default
    }
  )
}

sanitize_identifier <- function(x) {
  paste0("`", gsub("`", "``", x, fixed = TRUE), "`")
}

escape_like_value <- function(x) {
  gsub("([%_\\\\])", "\\\\\\1", x, perl = TRUE)
}

normalize_site_data <- function(df) {
  empty <- data.frame(
    SiteID = character(),
    SiteName = character(),
    Latitude = numeric(),
    Longitude = numeric(),
    notes = character(),
    time_last_update = character(),
    stringsAsFactors = FALSE
  )

  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
    return(empty)
  }

  required_cols <- c("SiteID", "SiteName", "Latitude", "Longitude")
  for (col in required_cols) {
    if (!col %in% names(df)) {
      df[[col]] <- NA
    }
  }

  if (!"notes" %in% names(df)) {
    df$notes <- ""
  }
  if (!"time_last_update" %in% names(df)) {
    df$time_last_update <- ""
  }

  df$SiteID <- replace_na_string(df$SiteID)
  df$SiteName <- replace_na_string(df$SiteName)
  df$notes <- replace_na_string(df$notes)
  df$time_last_update <- replace_na_string(df$time_last_update)
  df$Latitude <- suppressWarnings(as.numeric(df$Latitude))
  df$Longitude <- suppressWarnings(as.numeric(df$Longitude))

  keep <- !is.na(df$Latitude) & !is.na(df$Longitude)
  df <- df[keep, , drop = FALSE]

  if (nrow(df) == 0) {
    return(empty)
  }

  rownames(df) <- NULL
  df
}

safe_init_conn <- function() {
  safe_app_call(init.conn(), default = NULL, label = "Database initialisation")
}

try_register_google <- function() {
  api_key <- Sys.getenv("GMAP_API")
  if (!nzchar(api_key)) {
    startup_messages <<- c(
      startup_messages,
      "Location name lookup is unavailable because GMAP_API is not set."
    )
    return(FALSE)
  }

  safe_app_call(
    {
      ggmap::register_google(key = api_key)
      TRUE
    },
    default = {
      startup_messages <<- c(
        startup_messages,
        "Location name lookup could not be initialised."
      )
      FALSE
    },
    label = "Google Maps initialisation"
  )
}

get_table_list <- function(conn) {
  conn <- safe_app_call(check.conn(conn), default = NULL, label = "Database connection")
  if (is.null(conn)) {
    return(character(0))
  }

  tables <- safe_app_call(
    DBI::dbListTables(conn),
    default = character(0),
    label = "Table lookup"
  )

  tables[!grepl("z.*_.*", tables)]
}

get_field_list <- function(conn, table) {
  conn <- safe_app_call(check.conn(conn), default = NULL, label = "Database connection")
  if (is.null(conn)) {
    return(character(0))
  }

  safe_app_call(
    DBI::dbListFields(conn, table),
    default = character(0),
    label = sprintf("Field lookup for %s", table)
  )
}

load_site_cache <- function(conn) {
  site_data <- safe_app_call(
    readRDS("../data/sites_table.RDS"),
    default = NULL,
    label = "Cached site data"
  )

  if (is.null(site_data) && !is.null(conn)) {
    site_data <- safe_app_call(
      query.database("SELECT * FROM Sites;", conn = conn),
      default = NULL,
      label = "Site table query"
    )
  }

  normalize_site_data(site_data)
}

conn <<- safe_init_conn()
gmaps_available <- try_register_google()
allsites <- load_site_cache(conn)
coords <- if (nrow(allsites) > 0) {
  as.matrix(allsites[, c("Longitude", "Latitude"), drop = FALSE])
} else {
  matrix(numeric(), ncol = 2, dimnames = list(NULL, c("Longitude", "Latitude")))
}
tables <- get_table_list(conn)
if ("Sites" %in% tables) {
  tables <- c("Sites", tables[tables != "Sites"])
}
