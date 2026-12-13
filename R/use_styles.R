#' Set a shiny app to use envShiny styles
#'
#' Also calls `shinyjs::useShinyjs()`. Needed for eg `map_card`'s raster opacity slider
#'
#' @details
#' Current styles:
#'  - disabled_navtabs.css: Shows a 'not allowed' icon to the mouse cursor over tabs disabled by toggle_tab
#'  - env-title-pane.css: Standardised green banner with spacing used in all apps
#'  - inline-slider.css: Arranges the raster opacity sliderInput in map_card to better fit in the card footer
#'  - raster_opacity.css & raster_opacity.js: Uses in-browser settings (instead of R) to modify rasters in map_cards
#'
#'
#' @returns
#' @export
#'
use_styles <- function() {

  css_files <- fs::dir_ls(system.file("styles", package = "envShiny"),
                          regexp = "css$")
  js_files <- fs::dir_ls(system.file("styles", package = "envShiny"),
                         regexp = "js$")

  htmltools::tagList(
    purrr::map(css_files, htmltools::includeCSS),
    purrr::map(js_files, htmltools::includeScript),
    shinyjs::useShinyjs()
  )
}
