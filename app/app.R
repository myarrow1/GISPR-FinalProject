#===========================================================
# Seattle-area night transit: King County Metro + Sound Transit
#
# Step 9: play button to animate the night, and transfer settings
# (buffer, walk time, walking speed). The map adds and removes only the
# routes and stops that change between frames, so animation stays smooth.
#
# Run from the project folder with: shiny::runApp("app")
# Data comes from app/data/, written by scripts/07_app_data.R.
#===========================================================
library(shiny)
library(leaflet)
library(sf)
library(dplyr)

#-----------------------------------------------------------
# Data
#-----------------------------------------------------------
data_dir <- "data"   # runApp() sets the working directory to the app folder

shapes            <- readRDS(file.path(data_dir, "shapes.rds"))
shape_activity    <- readRDS(file.path(data_dir, "shape_activity.rds"))
route_activity    <- readRDS(file.path(data_dir, "route_activity.rds"))
stops             <- readRDS(file.path(data_dir, "stops.rds"))
stop_routes       <- readRDS(file.path(data_dir, "stop_routes.rds"))
transfers         <- readRDS(file.path(data_dir, "transfers.rds"))          # list, one table per night
transfer_settings <- readRDS(file.path(data_dir, "transfer_settings.rds"))

night_choices <- c(
  "Weekday (Wed 9 – Thu 10 Dec)"   = "Weekday",
  "Friday (Fri 11 – Sat 12 Dec)"   = "Friday",
  "Saturday (Sat 12 – Sun 13 Dec)" = "Saturday",
  "Sunday (Sun 13 – Mon 14 Dec)"   = "Sunday"
)

# The night clock runs 18:00 to 06:00 in 5-minute frames (0 to 143).
# The slider uses times on a dummy date in UTC so it can show HH:MM.
frame_s    <- 300
night_t0   <- as.POSIXct("2000-01-01 18:00:00", tz = "UTC")
last_frame <- 143

# Milliseconds between frames when playing (144 frames: about 2.5 minutes per night)
play_interval_ms <- 1000

esri_canvas      <- "https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/"
esri_attribution <- "Tiles &copy; Esri &mdash; Esri, HERE, Garmin, &copy; OpenStreetMap contributors"

legend_items <- tibble::tribble(
  ~label,         ~color,
  "Metro bus",    "#FDB71A",
  "RapidRide",    "#FF4D6D",
  "ST Express",   "#7FB8FF",
  "1 Line",       "#28813F",
  "2 Line",       "#007CAD",
  "Streetcar",    "#F47836"
)

#-----------------------------------------------------------
# UI
#-----------------------------------------------------------
ui <- bootstrapPage(
  tags$head(tags$style(HTML("
    html, body { width: 100%; height: 100%; margin: 0; background: #0b0b0e; }
    #map { position: absolute; top: 0; bottom: 0; left: 0; right: 0; }
    .control-panel {
      background: rgba(20, 20, 26, 0.88); color: #e6e6e6; padding: 14px 16px;
      border-radius: 8px; width: 310px; font-family: system-ui, sans-serif; font-size: 13px;
      max-height: calc(100vh - 24px); overflow-y: auto;
    }
    .control-panel h4 { margin-top: 0; font-weight: 600; }
    .control-panel h5 { margin: 12px 0 4px; font-weight: 600; color: #FDB71A; }
    .control-panel .stats { margin-top: 8px; line-height: 1.6; }
    .control-panel .stats b { color: #ffffff; }
    .control-panel .note { color: #9a9aa5; font-size: 12px; }
    .control-panel .radio-inline { margin-right: 6px; }
    .control-panel .form-group { margin-bottom: 6px; }
    .irs--shiny .irs-bar, .irs--shiny .irs-single { background: #FDB71A; border-color: #FDB71A; color: #111; }
    .slider-animate-button { color: #FDB71A; font-size: 18px; }
    .leaflet-container { background: #0b0b0e; }
    .info.legend { background: rgba(20, 20, 26, 0.88); color: #e6e6e6; }
  "))),
  leafletOutput("map", width = "100%", height = "100%"),
  absolutePanel(
    class = "control-panel", top = 12, right = 12, draggable = TRUE,
    h4("Night transit: Metro + Sound Transit"),
    selectInput("night", "Night", choices = night_choices, selected = "Weekday"),
    sliderInput("time", "Time (press play to animate)",
                min = night_t0, max = night_t0 + last_frame * frame_s,
                value = night_t0, step = frame_s,
                timeFormat = "%H:%M", timezone = "+0000", width = "100%",
                animate = animationOptions(interval = play_interval_ms, loop = FALSE)),
    h5("Transfer settings"),
    radioButtons("buffer", "Transfer buffer", inline = TRUE,
                 choices = c("1 min" = 1, "3 min" = 3, "5 min" = 5), selected = 3),
    radioButtons("walk", "Longest walk", inline = TRUE,
                 choices = c("1 min" = 1, "3 min" = 3, "5 min" = 5), selected = 3),
    radioButtons("speed", "Walking speed", inline = TRUE,
                 choices = c("1 mph" = 1, "2 mph" = 2, "3 mph" = 3), selected = 2),
    div(class = "note", textOutput("setting_note")),
    div(class = "stats", htmlOutput("stats"))
  )
)

#-----------------------------------------------------------
# Server
#-----------------------------------------------------------
server <- function(input, output, session) {

  #---------------- Selected frame and setting ----------------
  frame <- reactive({
    f <- as.integer(difftime(input$time, night_t0, units = "secs")) %/% frame_s
    min(max(f, 0L), last_frame)
  })

  setting <- reactive({
    transfer_settings %>%
      filter(buffer_min == as.numeric(input$buffer),
             walk_min   == as.numeric(input$walk),
             speed_mph  == as.numeric(input$speed))
  })

  # The bit for this setting in each transfer's setting_mask
  setting_bit <- reactive(bitwShiftL(1L, setting()$setting_id - 1L))

  output$setting_note <- renderText({
    s <- setting()
    paste0("Stops up to ", round(s$max_dist_m), " m apart. A connection needs at least ",
           s$buffer_min, " min buffer + the walk",
           " (+2 min to or from a Link platform).")
  })

  #---------------- What is running ----------------
  active_routes <- reactive({
    route_activity %>% filter(night == input$night, frame == frame())
  })

  active_shapes <- reactive({
    ids <- shape_activity %>% filter(night == input$night, frame == frame()) %>% pull(shape_id)
    shapes %>% filter(shape_id %in% ids)
  })

  active_stops <- reactive({
    ids <- stop_routes %>%
      filter(night == input$night, route_id %in% active_routes()$route_id) %>%
      distinct(stop_id) %>%
      pull(stop_id)
    stops %>% filter(stop_id %in% ids)
  })

  # Transfers tonight under the selected setting (used for counts now, map symbols in step 11)
  night_transfers <- reactive({
    tr <- transfers[[input$night]]
    tr[bitwAnd(tr$setting_mask, setting_bit()) > 0L, ]
  })

  frame_transfers <- reactive({
    tr <- night_transfers()
    tr[tr$frame == frame(), ]
  })

  #---------------- Base map, drawn once ----------------
  # Separate panes keep rail above bus lines however layers are added and removed.
  # Esri Dark Gray Canvas needs no API key (CARTO's dark tiles show a watermark).
  output$map <- renderLeaflet({
    leaflet(options = leafletOptions(preferCanvas = TRUE, zoomControl = TRUE)) %>%
      addMapPane("bus_lines",  zIndex = 410) %>%
      addMapPane("rail_lines", zIndex = 420) %>%
      addMapPane("stop_dots",  zIndex = 430) %>%
      addMapPane("stations",   zIndex = 440) %>%
      addTiles(urlTemplate = paste0(esri_canvas, "World_Dark_Gray_Base/MapServer/tile/{z}/{y}/{x}"),
               attribution = esri_attribution) %>%
      addTiles(urlTemplate = paste0(esri_canvas, "World_Dark_Gray_Reference/MapServer/tile/{z}/{y}/{x}"),
               options = tileOptions(opacity = 0.6)) %>%
      setView(lng = -122.31, lat = 47.60, zoom = 11) %>%
      addLegend(position = "bottomright", colors = legend_items$color,
                labels = legend_items$label, opacity = 0.9, title = "Service") %>%
      groupOptions("stops", zoomLevels = 14:20)   # bus/streetcar stops only when zoomed in
  })

  #---------------- Update only what changed ----------------
  drawn <- reactiveValues(shapes = character(0), stops = character(0))

  observe({
    req(input$map_zoom)   # wait until the map exists
    sh <- active_shapes()
    st <- active_stops()

    isolate({
      proxy <- leafletProxy("map")

      # Route lines
      gone_shapes <- setdiff(drawn$shapes, sh$shape_id)
      new_shapes  <- sh %>% filter(!shape_id %in% drawn$shapes)
      if (length(gone_shapes) > 0) removeShape(proxy, layerId = gone_shapes)
      new_bus  <- new_shapes %>% filter(mode == "bus")
      new_rail <- new_shapes %>% filter(mode != "bus")
      if (nrow(new_bus) > 0) {
        addPolylines(proxy, data = new_bus, layerId = ~shape_id, group = "routes",
                     color = ~display_color, weight = ~weight, opacity = 0.75,
                     label = ~route_short_name, options = pathOptions(pane = "bus_lines"))
      }
      if (nrow(new_rail) > 0) {
        addPolylines(proxy, data = new_rail, layerId = ~shape_id, group = "routes",
                     color = ~display_color, weight = ~weight, opacity = 0.95,
                     label = ~route_short_name, options = pathOptions(pane = "rail_lines"))
      }
      drawn$shapes <- sh$shape_id

      # Stops (marker IDs are prefixed so they never clash with route IDs)
      gone_stops <- setdiff(drawn$stops, st$stop_id)
      new_stops  <- st %>% filter(!stop_id %in% drawn$stops)
      if (length(gone_stops) > 0) removeMarker(proxy, layerId = paste0("stop_", gone_stops))
      new_street <- new_stops %>% filter(mode != "link")
      new_link   <- new_stops %>% filter(mode == "link")
      if (nrow(new_street) > 0) {
        addCircleMarkers(proxy, data = new_street, layerId = ~paste0("stop_", stop_id),
                         group = "stops", radius = 2, stroke = FALSE,
                         fillColor = "#BBBBBB", fillOpacity = 0.7,
                         label = ~paste0(stop_name, " (", routes, ")"),
                         options = pathOptions(pane = "stop_dots"))
      }
      if (nrow(new_link) > 0) {
        addCircleMarkers(proxy, data = new_link, layerId = ~paste0("stop_", stop_id),
                         group = "stations", radius = 4, weight = 1.5,
                         color = "#FFFFFF", fillColor = "#0b0b0e", fillOpacity = 1,
                         label = ~paste0(station_name, " station"),
                         options = pathOptions(pane = "stations"))
      }
      drawn$stops <- st$stop_id
    })
  })

  #---------------- Counts ----------------
  output$stats <- renderUI({
    r <- active_routes()
    by_mode <- r %>%
      mutate(mode = case_when(route_type == 0 & startsWith(route_id, "2") ~ "Link lines",
                              route_type == 0 ~ "Streetcar lines",
                              TRUE ~ "Bus routes")) %>%
      count(mode)
    mode_lines <- paste0(by_mode$mode, ": <b>", by_mode$n, "</b>", collapse = "<br>")
    HTML(paste0(
      "Active routes: <b>", nrow(r), "</b><br>",
      "Trips running: <b>", sum(r$trips), "</b><br>",
      mode_lines, "<br>",
      "Feasible transfers this 5 min: <b>", format(nrow(frame_transfers()), big.mark = ","), "</b><br>",
      "Feasible transfers tonight: <b>", format(nrow(night_transfers()), big.mark = ","), "</b>"
    ))
  })
}

shinyApp(ui, server)
