#===========================================================
# Seattle-area night transit: King County Metro + Sound Transit
#
# Map of routes running and transfers possible, by night and 5-minute frame,
# 18:00 to 06:00. Play slowly or quickly through the night, change the transfer
# settings, and follow the cumulative count of feasible transfers.
#
# Run from the project folder with: shiny::runApp("app")
# Data comes from app/data/, written by scripts/07_app_data.R.
# Styles are in www/styles.css; transfer symbols, vehicles and highlighting in www/transfers.js.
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
hubs              <- readRDS(file.path(data_dir, "hubs.rds"))               # where transfer symbols go
vehicles          <- readRDS(file.path(data_dir, "vehicles.rds"))           # list, one table per night

# Shape -> route lookup, sent to the browser once so it can highlight a route's lines
shape_routes <- sf::st_drop_geometry(shapes)[, c("shape_id", "route_id")]

#-----------------------------------------------------------
# Settings
#-----------------------------------------------------------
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

# Milliseconds between frames when playing
play_slow_ms <- 1500   # whole night in about 3.5 minutes
play_fast_ms <- 450    # whole night in about 1 minute

flash_hubs <- 10   # the busiest hubs in a frame flash (their routes light up only on hover)

# Base map: Esri Dark Gray Canvas (no API key). Its tiles stop at zoom 16, so zoom 17-18
# enlarge the zoom-16 tiles. CARTO and Stadia dark maps reach zoom 20 but need an API key
# or account.
esri_canvas      <- "https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/"
esri_attribution <- "Tiles &copy; Esri &mdash; Esri, HERE, Garmin, &copy; OpenStreetMap contributors"
max_tile_zoom    <- 16
max_map_zoom     <- 18

# Legend: line colour and width for each service, plus the transfer symbol and a label toggle
legend_html <- HTML(paste0(
  '<div class="map-legend">',
  '<div class="title">Service</div>',
  paste0('<div class="row"><span class="swatch" style="background:', c("#FDB71A", "#E39A00", "#7FB8FF", "#28813F", "#007CAD", "#F47836"),
         ';height:', c(2, 4, 2, 5, 5, 4), 'px"></span>',
         c("Metro bus", "RapidRide", "ST Express", "1 Line", "2 Line", "Streetcar"), '</div>',
         collapse = ""),
  '<div class="row"><span class="hub-swatch"></span>Transfer hub</div>',
  '<div class="row"><span class="station-swatch"></span>Link station</div>',
  '<div class="row"><span class="vehicle-swatch"></span>Vehicle (last stop passed)</div>',
  '<label><input type="checkbox" id="tx-labels-toggle" checked>Show transfer labels</label>',
  '<label><input type="checkbox" id="tx-vehicles-toggle" checked>Show vehicles</label>',
  '</div>'
))

time_ticks <- c("18:00", "21:00", "00:00", "03:00", "06:00")

# Last-modified time of a file in www/, used to version its URL
asset_version <- function(file) {
  format(file.mtime(file.path("www", file)), "%Y%m%d%H%M%S")
}

#-----------------------------------------------------------
# UI
#-----------------------------------------------------------
ui <- bootstrapPage(
  tags$head(
    # The version query makes browsers fetch the files again after they change
    tags$link(rel = "stylesheet", href = paste0("styles.css?v=", asset_version("styles.css"))),
    tags$script(src = paste0("transfers.js?v=", asset_version("transfers.js")))
  ),
  leafletOutput("map", width = "100%", height = "100%"),
  absolutePanel(
    class = "control-panel", top = 12, right = 12, draggable = TRUE,
    h4("Night transit: Metro + Sound Transit"),
    selectInput("night", "Night", choices = night_choices, selected = "Weekday"),
    sliderInput("time", "Time",
                min = night_t0, max = night_t0 + last_frame * frame_s,
                value = night_t0, step = frame_s, ticks = FALSE,
                timeFormat = "%H:%M", timezone = "+0000", width = "100%"),
    div(class = "time-ticks", lapply(time_ticks, span)),
    div(class = "play-row",
        actionButton("play_slow", "▶ Slow"),
        actionButton("play_fast", "▶▶ Fast"),
        actionButton("pause", "❚❚ Pause")),
    h5("Transfer settings"),
    radioButtons("buffer", "Transfer buffer", inline = TRUE,
                 choices = c("1 min" = 1, "3 min" = 3, "5 min" = 5), selected = 3),
    radioButtons("walk", "Longest walk", inline = TRUE,
                 choices = c("1 min" = 1, "3 min" = 3, "5 min" = 5), selected = 3),
    radioButtons("speed", "Walking speed", inline = TRUE,
                 choices = c("1 mph" = 1, "2 mph" = 2, "3 mph" = 3), selected = 2),
    div(class = "note", textOutput("setting_note")),
    div(class = "stats", htmlOutput("stats")),
    div(class = "chart-title", htmlOutput("cumulative_title")),
    plotOutput("cumulative", height = "120px")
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

  #---------------- Playing: slow, fast, pause ----------------
  play_ms <- reactiveVal(0)   # 0 = paused

  start_playing <- function(ms) {
    if (frame() >= last_frame) {   # at the end: start the night again
      updateSliderInput(session, "time", value = night_t0,
                        timeFormat = "%H:%M", timezone = "+0000")
    }
    play_ms(ms)
  }
  observeEvent(input$play_slow, start_playing(play_slow_ms))
  observeEvent(input$play_fast, start_playing(play_fast_ms))
  observeEvent(input$pause, play_ms(0))

  observe({
    ms <- play_ms()
    req(ms > 0)
    invalidateLater(ms)
    isolate({
      f <- frame()
      if (f >= last_frame) {
        play_ms(0)
      } else {
        updateSliderInput(session, "time", value = night_t0 + (f + 1) * frame_s,
                          timeFormat = "%H:%M", timezone = "+0000")
      }
    })
  })

  # Show which play button is active
  observe({
    ms <- play_ms()
    session$sendCustomMessage("play_state", list(
      slow = ms == play_slow_ms, fast = ms == play_fast_ms
    ))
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

  # Transfers tonight under the selected setting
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
  output$map <- renderLeaflet({
    tile_opts <- tileOptions(maxNativeZoom = max_tile_zoom, maxZoom = max_map_zoom)
    leaflet(options = leafletOptions(preferCanvas = TRUE, zoomControl = TRUE,
                                     maxZoom = max_map_zoom)) %>%
      addMapPane("bus_lines",  zIndex = 410) %>%
      addMapPane("rail_lines", zIndex = 420) %>%
      addMapPane("stop_dots",  zIndex = 430) %>%
      addMapPane("stations",   zIndex = 440) %>%
      addTiles(urlTemplate = paste0(esri_canvas, "World_Dark_Gray_Base/MapServer/tile/{z}/{y}/{x}"),
               attribution = esri_attribution, options = tile_opts) %>%
      addTiles(urlTemplate = paste0(esri_canvas, "World_Dark_Gray_Reference/MapServer/tile/{z}/{y}/{x}"),
               options = tileOptions(maxNativeZoom = max_tile_zoom, maxZoom = max_map_zoom,
                                     opacity = 0.6)) %>%
      setView(lng = -122.31, lat = 47.60, zoom = 11) %>%
      addControl(legend_html, position = "bottomright") %>%
      groupOptions("stops", zoomLevels = 14:max_map_zoom) %>%   # bus/streetcar stops when zoomed in
      htmlwidgets::onRender("function(el, x, data) { initTransfers(this, el, data); }",
                            data = shape_routes)
  })

  #---------------- Update only the routes and stops that changed ----------------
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
                         group = "stations", radius = 3.5, weight = 1,
                         color = "#0b0b0e", fillColor = "#FFFFFF", fillOpacity = 1,
                         label = ~paste0(station_name, " station"),
                         options = pathOptions(pane = "stations"))
      }
      drawn$stops <- st$stop_id
    })
  })

  #---------------- Transfer hubs for this frame ----------------
  # One symbol per hub, sized by its number of transfers. The label lists the three
  # most common route pairs; the first pair's two routes get their own colours.
  frame_hubs <- reactive({
    tr <- frame_transfers()
    if (nrow(tr) == 0) return(NULL)
    tr %>%
      count(from_hub, from_route, to_route, from_name, to_name, name = "k") %>%
      arrange(from_hub, desc(k), from_name, to_name) %>%
      group_by(from_hub) %>%
      summarise(
        n          = sum(k),
        from_names = paste(head(from_name, 3), collapse = "|"),
        to_names   = paste(head(to_name, 3), collapse = "|"),
        more       = max(n() - 3L, 0L),
        r1 = from_route[1], r2 = to_route[1], n1 = from_name[1], n2 = to_name[1],
        others     = paste(setdiff(unique(c(head(from_route, 3), head(to_route, 3))),
                                   c(from_route[1], to_route[1])), collapse = ","),
        .groups    = "drop"
      ) %>%
      inner_join(hubs, by = c("from_hub" = "hub_id")) %>%
      arrange(desc(n)) %>%
      mutate(
        rank  = row_number(),
        top   = rank == 1,
        flash = rank <= flash_hubs,
        size  = round(pmin(30, 6 + 3 * sqrt(n)), 1),
        title = paste0(hub_name, ": ", n, if_else(n == 1, " transfer", " transfers"))
      )
  })

  # Send the hubs to the browser after the route lines are updated (lower priority)
  observe(priority = -1, {
    req(input$map_zoom)
    h <- frame_hubs()

    hub_rows <- if (is.null(h)) list() else
      purrr::transpose(as.list(h %>% select(lat, lng, size, title, flash, top, from_names,
                                            to_names, more, r1, r2, n1, n2, others)))
    session$sendCustomMessage("transfer_hubs", list(hubs = hub_rows))
  })

  # Vehicles: one dot per running trip at the last stop it passed in this frame
  observe(priority = -1, {
    req(input$map_zoom)
    v <- vehicles[[input$night]]
    v <- v[v$frame == frame(), ]
    session$sendCustomMessage("vehicles", list(lat = v$lat, lng = v$lng, color = v$color))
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

  #---------------- Cumulative transfers since 18:00 ----------------
  cumulative <- reactive({
    cumsum(tabulate(night_transfers()$frame + 1L, nbins = last_frame + 1L))
  })

  output$cumulative_title <- renderUI({
    HTML(paste0("Cumulative feasible transfers since 18:00: <b>",
                format(cumulative()[frame() + 1L], big.mark = ","), "</b>"))
  })

  output$cumulative <- renderPlot({
    cum <- cumulative()
    f   <- frame()
    x   <- 0:last_frame
    ymax <- max(cum, 1)
    par(mar = c(1.8, 3.4, 0.4, 0.6), bg = NA, fg = "#6a6a75", col.axis = "#9a9aa5",
        cex.axis = 0.75, mgp = c(2, 0.35, 0), tck = -0.03, las = 1)
    plot(x, cum, type = "n", xaxt = "n", yaxt = "n", xlab = "", ylab = "", bty = "n",
         ylim = c(0, ymax), xaxs = "i")
    abline(h = pretty(c(0, ymax), 3), col = "#2a2a33", lwd = 0.8)
    lines(x, cum, col = "#4a4a55", lwd = 1.5)                 # whole night
    lines(x[1:(f + 1)], cum[1:(f + 1)], col = "#00E5FF", lwd = 2.2)   # up to the selected time
    points(f, cum[f + 1], pch = 19, col = "#ffffff", cex = 0.8)
    axis(1, at = c(0, 36, 72, 108, 143), labels = time_ticks, lwd = 0, lwd.ticks = 1)
    yt <- pretty(c(0, ymax), 3)
    axis(2, at = yt, labels = ifelse(yt >= 1000, paste0(yt / 1000, "k"), yt), lwd = 0, lwd.ticks = 1)
  }, bg = "transparent")
}

shinyApp(ui, server)
