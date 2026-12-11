
#' Set theme and default colors for Billboard charts
#'
#' @param name Name of the theme, possible values are : `"billboard"`,
#'  `"insight"`, `"graph"`, `"datalab"`, `"modern"`, `"minimal"`, `"light"`.
#'  Theme `"minimal"` is inspired by `ggplot2::theme_minimal()`: no axis lines and ticks,
#'  light grey grid lines (displayed by default with this theme).
#'  Theme `"light"` is inspired by `ggplot2::theme_light()`: light grey panel border
#'  and axis ticks, light grey grid lines (displayed by default with this theme).
#' 
#' @note You can only use one theme and palette at a time (in Shiny applications or Markdown documents).
#'
#' @export
#' 
#' @name billboard-theme
#'
#' @examples
#' library("billboarder")
#' set_theme("insight")
#' 
#' data("prod_par_filiere")
#' billboarder() %>%
#'   bb_barchart(
#'     data = prod_par_filiere[, c("annee", "prod_hydraulique", "prod_eolien", "prod_solaire")]
#'   ) %>%
#'   bb_data(
#'     names = list(prod_hydraulique = "Hydraulic", prod_eolien = "Wind", prod_solaire = "Solar")
#'   ) %>% 
#'   bb_y_grid(show = TRUE) %>%
#'   bb_y_axis(tick = list(format = suffix("TWh")),
#'             label = list(text = "production (in terawatt-hours)", position = "outer-top")) %>% 
#'   bb_legend(position = "inset", inset = list(anchor = "top-right")) %>% 
#'   bb_labs(title = "Renewable energy production",
#'           caption = "Data source: RTE (https://opendata.rte-france.com)")
set_theme <- function(name = c("billboard", "insight", "graph", "datalab", "modern", "minimal", "light")) {
  name <- match.arg(arg = name)
  options("billboard.theme" = paste0(name, ".min.css"))
}

#' @param colors Vector of colors to use as default.
#' @export
#' @rdname billboard-theme
set_color_palette <- function(colors) {
  colors <- paste(colors, collapse = ";")
  options("billboard.palette" = colors)
}


#' Set locale for numbers formatted with d3.js
#'
#' Set the locale used by \code{d3.format()} and \code{d3.formatPrefix()} in
#' JavaScript functions used to format numbers (axis ticks, tooltip, labels, ...),
#' for example to use a comma as decimal mark and a space as thousands separator.
#'
#' @param locale Code of the locale, e.g. \code{"fr-FR"}, see \code{d3_locales()}
#'  for available locales, or \code{NULL} to use the default one (\code{"en-US"}).
#'
#' @note As with \code{\link{set_theme}}, the locale applies to all charts of a page
#'  (Shiny application or Markdown document), and must be set before charts are created.
#'  It's only used by \code{d3.format()} in your own JavaScript functions,
#'  default formatting of billboard.js is not affected.
#'
#' @return \code{set_d3_locale()} returns the previous value of the option invisibly,
#'  \code{d3_locales()} a character vector of available locales.
#' @export
#'
#' @examples
#' library("billboarder")
#' set_d3_locale("fr-FR")
#'
#' billboarder() %>%
#'   bb_barchart(data = data.frame(x = c("A", "B"), y = c(1234.5, 5678.9))) %>%
#'   bb_y_axis(tick = list(format = htmlwidgets::JS("d3.format(',.1f')")))
#'
#' # back to default locale
#' set_d3_locale(NULL)
#'
#' # available locales
#' d3_locales()
set_d3_locale <- function(locale = NULL) {
  if (!is.null(locale))
    locale <- match.arg(arg = locale, choices = d3_locales())
  invisible(options("billboard.d3.locale" = locale))
}

#' @rdname set_d3_locale
#' @export
d3_locales <- function() {
  path <- system.file("htmlwidgets/lib/d3-format/locale", package = "billboarder")
  sub(pattern = "\\.json$", replacement = "", x = list.files(path, pattern = "\\.json$"))
}
