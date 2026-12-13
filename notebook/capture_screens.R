#===========================================================
# Screenshots of the dashboard's four tabs for the notebook (images/).
#
# Start the app first (e.g. shiny::runApp("app", port = 8765) in another R session),
# then run this script. It opens the app in headless Chrome, clicks each tab and
# saves a PNG per tab.
#===========================================================
library(chromote)
library(here)
i_am("notebook/capture_screens.R")

app_url <- "http://127.0.0.1:8765"
out_dir <- here("images")
dir.create(out_dir, showWarnings = FALSE)

b <- ChromoteSession$new(width = 1600, height = 900)
b$Page$navigate(app_url)
Sys.sleep(8)                                   # let Shiny and the map load

shot <- function(tab, file, setup_js = NULL, wait = 4) {
  b$Runtime$evaluate(sprintf("$('.tab-btn[data-tab=%s]').click()", tab))
  if (!is.null(setup_js)) b$Runtime$evaluate(setup_js)
  Sys.sleep(wait)
  b$screenshot(file.path(out_dir, file), delay = 0.5)
}

# Transit map at 23:00 (frame 60), zoomed on downtown Seattle
shot("map", "tab_map.png", setup_js = paste(
  "var s = $('#time').data('ionRangeSlider');",
  "s.update({from: s.options.min + 60 * 300000}); $('#time').trigger('change');"), wait = 6)
shot("matrix",   "tab_matrix.png")
shot("connect",  "tab_connect.png", wait = 6)
shot("conclude", "tab_conclusions.png")

b$close()
message("Saved screenshots to ", out_dir)
