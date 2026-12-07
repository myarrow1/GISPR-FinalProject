#===========================================================
# Seattle-area night transit: King County Metro + Sound Transit
# Step 8: one static frame (dark map, active routes and stops for a night and time).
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

shapes         <- readRDS(file.path(data_dir, "shapes.rds"))
shape_activity <- readRDS(file.path(data_dir, "shape_activity.rds"))
route_activity <- readRDS(file.path(data_dir, "route_activity.rds"))
stops          <- readRDS(file.path(data_dir, "stops.rds"))
stop_routes    <- readRDS(file.path(data_dir, "stop_routes.rds"))

night_choices <- c(
  "Weekday (Wed 9 – Thu 10 Dec)"  = "Weekday",
  "Friday (Fri 11 – Sat 12 Dec)"  = "Friday",
  "Saturday (Sat 12 – Sun 13 Dec)" = "Saturday",
  "Sunday (Sun 13 – Mon 14 Dec)"  = "Sunday"
)

# The night clock runs 18:00 to 06:00 in 5-minute frames (0 to 143).
# The slider uses times on a dummy date in UTC so it can show HH:MM.
frame_s    <- 300
night_t0   <- as.POSIXct("2000-01-01 18:00:00", tz = "UTC")
last_frame <- 143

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
      border-radius: 8px; width: 300px; font-family: system-ui, sans-serif; font-size: 13px;
    }
    .control-panel h4 { margin-top: 0; font-weight: 600; }
    .control-panel .stats { margin-top: 8px; line-height: 1.6; }
    .control-panel .stats b { color: #ffffff; }
    .irs--shiny .irs-bar, .irs--shiny .irs-single { background: #FDB71A; border-color: #FDB71A; color: #111; }
    .leaflet-container { background: #0b0b0e; }
    .info.legend { background: rgba(20, 20, 26, 0.88); color: #e6e6e6; }
  "))),
  leafletOutput("map", width = "100%", height = "100%"),
  absolutePanel(
    class = "control-panel", top = 12, right = 12, draggable = TRUE,
    h4("Night transit: Metro + Sound Transit"),
    selectInput("night", "Night", choices = night_choices, selected = "Weekday"),
    sliderInput("time", "Time",
                min = night_t0, max = night_t0 + last_frame * frame_s,
                value = night_t0 + 4 * 3600, step = frame_s,
                timeFormat = "%H:%M", timezone = "+0000", width = "100%"),
    div(class = "stats", htmlOutput("stats"))
  )
)

#-----------------------------------------------------------
# Server
#-----------------------------------------------------------
server <- function(input, output, session) {

  frame <- reactive({
    f <- as.integer(difftime(input$time, night_t0, units = "secs")) %/% frame_s
    min(max(f, 0L), last_frame)
  })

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

  # Base map, drawn once
  output$map <- renderLeaflet({
    # Esri Dark Gray Canvas: needs no API key (CARTO's dark tiles now show an
    # "API key required" watermark). Labels go in a separate, fainter layer.
    leaflet(options = leafletOptions(preferCanvas = TRUE, zoomControl = TRUE)) %>%
      addTiles(urlTemplate = paste0(esri_canvas, "World_Dark_Gray_Base/MapServer/tile/{z}/{y}/{x}"),
               attribution = esri_attribution) %>%
      addTiles(urlTemplate = paste0(esri_canvas, "World_Dark_Gray_Reference/MapServer/tile/{z}/{y}/{x}"),
               options = tileOptions(opacity = 0.6)) %>%
      setView(lng = -122.31, lat = 47.60, zoom = 11) %>%
      addLegend(position = "bottomright", colors = legend_items$color,
                labels = legend_items$label, opacity = 0.9, title = "Service") %>%
      groupOptions("stops", zoomLevels = 14:20)   # bus/streetcar stops only when zoomed in
  })

  # Routes and stops for the selected night and frame
  observe({
    req(input$map_zoom)   # wait until the map exists
    sh <- active_shapes()
    st <- active_stops()
    bus_lines  <- sh %>% filter(mode == "bus")
    rail_lines <- sh %>% filter(mode != "bus")

    proxy <- leafletProxy("map") %>%
      clearGroup("routes") %>%
      clearGroup("stops") %>%
      clearGroup("stations")

    if (nrow(bus_lines) > 0) {
      proxy <- proxy %>%
        addPolylines(data = bus_lines, group = "routes", color = ~display_color,
                     weight = ~weight, opacity = 0.75, label = ~route_short_name)
    }
    if (nrow(rail_lines) > 0) {
      proxy <- proxy %>%
        addPolylines(data = rail_lines, group = "routes", color = ~display_color,
                     weight = ~weight, opacity = 0.95, label = ~route_short_name)
    }

    street_stops <- st %>% filter(mode != "link")
    link_stops   <- st %>% filter(mode == "link")
    if (nrow(street_stops) > 0) {
      proxy <- proxy %>%
        addCircleMarkers(data = street_stops, group = "stops", radius = 2, stroke = FALSE,
                         fillColor = "#BBBBBB", fillOpacity = 0.7,
                         label = ~paste0(stop_name, " (", routes, ")"))
    }
    if (nrow(link_stops) > 0) {
      proxy %>%
        addCircleMarkers(data = link_stops, group = "stations", radius = 4, weight = 1.5,
                         color = "#FFFFFF", fillColor = "#0b0b0e", fillOpacity = 1,
                         label = ~paste0(station_name, " station"))
    }
  })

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
      mode_lines
    ))
  })
}

shinyApp(ui, server)
