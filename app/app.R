#===========================================================
# Seattle-area night transit: King County Metro + Sound Transit
#
# Two tabs, driven by one control panel (night, time, play buttons, transfer settings):
#   Map: routes running and transfers possible, by night and 5-minute frame,
#        18:00 to 06:00, with the cumulative count of feasible transfers.
#   Travel times & transfers: average transit travel time from night activity areas
#        to destinations, and transfers between routes, for the same 5-minute frame.
#
# Run from the project folder with: shiny::runApp("app")
# Data comes from app/data/, written by scripts/07_app_data.R.
# Styles are in www/styles.css; transfer symbols, vehicles and highlighting in www/transfers.js;
# the two matrices and the tab switch in www/matrices.js.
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
travel_times      <- readRDS(file.path(data_dir, "travel_times.rds"))       # list, one table per night
tt_areas          <- readRDS(file.path(data_dir, "tt_areas.rds"))           # matrix row and column order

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

#---------------- Travel times & transfers tab ----------------
# Shown over the map when its tab is selected; the control panel stays on top of both.
# The matrices are HTML tables built and updated by www/matrices.js.
rx_top_routes   <- 25          # routes shown in the route-to-route matrix; the rest are "Other routes"
tt_scale_min    <- c(10, 120)  # travel-time colour scale, minutes (fixed for the whole night)

matrix_tab <- div(
  id = "matrix-tab", class = "matrix-tab",
  div(class = "matrix-header", htmlOutput("matrix_header")),

  div(class = "matrix-section",
      h3("Average transit trip time, minutes"),
      p(class = "matrix-note",
        "From 10 stops in each night activity area (rows) to 10 stops in each destination (columns), ",
        "on the trips that start in the 5-minute window, with at most one transfer: ",
        "the average of the fastest 10 of those trips (all of them when there are fewer). ",
        "Trip time runs from boarding the first vehicle to arriving, including the transfer; ",
        "it does not include waiting for the first vehicle. ",
        "Grey: no trip starts in the window."),
      div(id = "tt-legend", class = "matrix-legend"),
      div(id = "tt-matrix", class = "matrix-wrap")),

  div(class = "matrix-section",
      h3("Transfers between routes"),
      p(class = "matrix-note",
        "Feasible transfers from the arriving route (rows) to the departing route (columns), ",
        "with the transfer settings in the panel. The ", rx_top_routes,
        " routes with the most transfers tonight are shown; the rest are grouped as Other routes."),
      radioButtons("rx_mode", NULL, inline = TRUE,
                   choices = c("5 min window" = "window", "Cumulative from 6pm" = "cumulative")),
      div(id = "rx-legend", class = "matrix-legend"),
      div(id = "rx-matrix", class = "matrix-wrap")),

  div(id = "matrix-tooltip", class = "matrix-tooltip")
)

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
    tags$script(src = paste0("transfers.js?v=", asset_version("transfers.js"))),
    tags$script(src = paste0("matrices.js?v=", asset_version("matrices.js")))
  ),
  leafletOutput("map", width = "100%", height = "100%"),
  matrix_tab,
  div(class = "tab-switch",
      tags$button(class = "tab-btn active", `data-tab` = "map", "Map"),
      tags$button(class = "tab-btn", `data-tab` = "matrix", "Travel times & transfers")),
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
    div(id = "cum-chart", class = "cum-chart")
  )
)

#-----------------------------------------------------------
# Server
#-----------------------------------------------------------
server <- function(input, output, session) {

  #---------------- Selected frame and setting ----------------
  # The frame is kept on the server. Moving the slider sets it; while playing, each tick
  # moves it on and the slider follows. A tick moves on only once the slider shows the
  # last frame sent, so the server never gets ahead of what the browser can draw.
  frame <- reactiveVal(0L)
  slider_frame <- function() {
    f <- as.integer(difftime(input$time, night_t0, units = "secs")) %/% frame_s
    min(max(f, 0L), last_frame)
  }
  show_frame <- function(f) {
    updateSliderInput(session, "time", value = night_t0 + f * frame_s,
                      timeFormat = "%H:%M", timezone = "+0000")
  }

  setting <- reactive({
    transfer_settings %>%
      filter(buffer_min == as.numeric(input$buffer),
             walk_min   == as.numeric(input$walk),
             speed_mph  == as.numeric(input$speed))
  })

  # Which tab is showing (set by www/matrices.js). Each tab's updates run only while it
  # shows, and catch up when it is shown again.
  map_shown    <- reactive(is.null(input$active_tab) || input$active_tab == "map")
  matrix_shown <- reactive(identical(input$active_tab, "matrix"))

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

  # The slider sets the frame, except while playing, when it only echoes the ticks
  observeEvent(input$time, {
    if (play_ms() == 0) frame(slider_frame())
  })

  start_playing <- function(ms) {
    if (frame() >= last_frame) {   # at the end: start the night again
      frame(0L)
      show_frame(0L)
    }
    play_ms(ms)
  }
  observeEvent(input$play_slow, start_playing(play_slow_ms))
  observeEvent(input$play_fast, start_playing(play_fast_ms))
  observeEvent(input$pause, play_ms(0))

  # Each frame shows for at least ms, and until the browser has drawn it (the slider
  # echoes it back). Then the next frame goes out at once.
  last_tick <- 0
  observe({
    ms <- play_ms()
    req(ms > 0)
    input$time                              # re-check as soon as the browser shows a frame
    recheck_in <- isolate({
      f <- frame()
      since <- 1000 * (as.numeric(Sys.time()) - last_tick)
      if (f >= last_frame) {
        play_ms(0)
        NA
      } else if (slider_frame() != f) {     # still drawing (checked again on the echo)
        ms
      } else if (since < ms) {              # drawn early: hold the frame for the rest of ms
        ms - since
      } else {
        last_tick <<- as.numeric(Sys.time())
        frame(f + 1L)
        show_frame(f + 1L)
        ms
      }
    })
    if (!is.na(recheck_in)) invalidateLater(recheck_in)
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
    req(input$map_zoom, map_shown())   # wait until the map exists; skip while it is hidden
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
    req(input$map_zoom, map_shown())
    h <- frame_hubs()

    # Sent as columns: turning ~500 hubs into one JSON object each took ~0.9 s a frame
    hub_cols <- if (is.null(h)) list() else
      as.list(h %>% select(lat, lng, size, title, flash, top, from_names,
                           to_names, more, r1, r2, n1, n2, others))
    session$sendCustomMessage("transfer_hubs", list(hubs = hub_cols))
  })

  # Vehicles: one dot per running trip at the last stop it passed in this frame
  observe(priority = -1, {
    req(input$map_zoom, map_shown())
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

  # The chart is drawn in the browser (www/matrices.js): the night's curve is sent when
  # the night or setting changes, and only the current frame on each tick.
  observe({
    cum <- cumulative()
    yt <- pretty(c(0, max(cum, 1)), 3)
    session$sendCustomMessage("cum_data", list(
      values = cum, y_ticks = yt,
      y_labels = ifelse(yt >= 1000, paste0(yt / 1000, "k"), as.character(yt)),
      x_ticks = c(0, 36, 72, 108, 143), x_labels = time_ticks
    ))
  })
  observe({
    session$sendCustomMessage("cum_frame", list(frame = frame()))
  })

  #================ Travel times & transfers tab ================
  window_label <- reactive({
    clock <- function(f) format(night_t0 + f * frame_s, "%H:%M", tz = "UTC")
    paste0(clock(frame()), "–", clock(frame() + 1))
  })

  output$matrix_header <- renderUI({
    s <- setting()
    night_dates <- sub("^[^(]*", "", names(night_choices)[night_choices == input$night])   # "(Wed 9 – Thu 10 Dec)"
    HTML(paste0(
      "<div class='mh-title'>", input$night, " night ", night_dates, " &middot; ", window_label(), "</div>",
      "<div class='mh-settings'>Transfer settings: ", s$buffer_min, " min buffer &middot; ",
      s$walk_min, " min walk &middot; ", s$speed_mph, " mph (up to ", round(s$max_dist_m), " m)</div>"
    ))
  })
  # The tab starts hidden; keep the header up to date anyway
  outputOptions(output, "matrix_header", suspendWhenHidden = FALSE)

  #---------------- Travel-time matrix ----------------
  # Every cell of the matrix for this frame, row by row (origins) and column by column
  # (destinations); NA where an area is both (no trip) or there is no data.
  tt_grid <- expand.grid(dest_area = tt_areas$destinations, origin_area = tt_areas$origins,
                         stringsAsFactors = FALSE)
  observe({
    req(matrix_shown())
    tt <- travel_times[[input$night]]
    tt <- tt[tt$window == frame(), ]
    cells <- tt[match(paste(tt_grid$origin_area, tt_grid$dest_area),
                      paste(tt$origin_area, tt$dest_area)), ]
    session$sendCustomMessage("tt_frame", list(
      rows = tt_areas$origins, cols = tt_areas$destinations,
      trip = round(cells$mean_trip_min, 1), median = round(cells$median_trip_min, 1),
      with_transfer = round(cells$share_with_transfer, 3), starting = cells$trips_starting,
      used = cells$trips_used,
      scale = tt_scale_min
    ))
  })

  #---------------- Route-to-route transfer matrix ----------------
  # Route display order: Link, RapidRide, streetcar, then buses by number
  route_names <- route_activity %>% distinct(route_id, route_short_name, route_type)
  route_order <- function(ids) {
    r <- route_names[match(ids, route_names$route_id), ]
    group <- case_when(r$route_type == 0 & startsWith(r$route_id, "2") ~ 1,   # Link
                       grepl("^[A-Z] Line$", r$route_short_name)       ~ 2,   # RapidRide
                       r$route_type == 0                                ~ 3,   # streetcar
                       TRUE                                             ~ 4)
    num <- suppressWarnings(as.numeric(gsub("[^0-9].*$", "", r$route_short_name)))
    ids[order(group, num, r$route_short_name)]
  }

  # The routes shown tonight under this setting, and the transfer counts by frame
  rx_data <- reactive({
    tr <- night_transfers()
    # Transfers each route takes part in, arriving or departing
    busiest <- tibble(route_id = c(tr$from_route, tr$to_route)) %>%
      count(route_id, sort = TRUE)
    top <- route_order(head(busiest$route_id, rx_top_routes))
    labels <- c(route_names$route_short_name[match(top, route_names$route_id)], "Other routes")

    grp <- function(id) factor(ifelse(id %in% top, id, "other"), levels = c(top, "other"))
    frame_f <- factor(tr$frame, levels = 0:last_frame)
    from_g  <- grp(tr$from_route)
    to_g    <- grp(tr$to_route)
    as_array <- function(tab) array(as.integer(tab), dim = dim(tab))   # frame x from x to
    cumulate <- function(a) apply(a, c(2, 3), cumsum)                  # summed over frames

    counts <- as_array(table(frame_f, from_g, to_g))

    # Distinct transfer locations: the hubs where riders get off the arriving route.
    # In a window: hubs used in that window. Since 18:00: hubs used at least once so far,
    # i.e. each hub counted from the first frame it is used.
    hub_use <- unique(data.frame(frame = tr$frame, from_g, to_g, hub = tr$from_hub))
    locations <- as_array(table(factor(hub_use$frame, levels = 0:last_frame),
                                hub_use$from_g, hub_use$to_g))
    first_use <- aggregate(frame ~ from_g + to_g + hub, data = hub_use, FUN = min)
    new_locations <- as_array(table(factor(first_use$frame, levels = 0:last_frame),
                                    factor(first_use$from_g, levels = levels(from_g)),
                                    factor(first_use$to_g, levels = levels(to_g))))

    # Colour scale: the largest count between two named routes. "Other routes" groups many
    # routes, so its cells can be larger; they take the top colour.
    named <- seq_along(top)
    cumulative <- cumulate(counts)
    list(labels = labels,
         window = counts, cumulative = cumulative,
         locations_window = locations, locations_cumulative = cumulate(new_locations),
         max_window     = max(counts[, named, named], 1L),
         max_cumulative = max(cumulative[, named, named], 1L))
  })

  observe({
    req(matrix_shown())
    d <- rx_data()
    mode <- input$rx_mode
    f <- frame() + 1L
    session$sendCustomMessage("rx_frame", list(
      labels = d$labels,
      counts = as.vector(t(d[[mode]][f, , ])),       # row by row: from route, then to route
      locations = as.vector(t(d[[paste0("locations_", mode)]][f, , ])),
      max = if (mode == "window") d$max_window else d$max_cumulative,
      mode = mode
    ))
  })
}

shinyApp(ui, server)
