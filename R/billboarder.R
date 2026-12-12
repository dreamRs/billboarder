#' Create a Billboard.js widget
#'
#' Create an interactive visualization with Javascript library Billboard.js.
#'
#' @param bb_opts A `list` in JSON format with chart parameters, see
#'   <https://naver.github.io/billboard.js/demo/>.
#' @param data A `data.frame`.
#' @param width A numeric input in pixels.
#' @param height A numeric input in pixels.
#' @param elementId Use an explicit element ID for the widget.
#'
#' @importFrom htmlwidgets createWidget sizingPolicy
#'
#' @export
#' 
#' @examples
#' # Bar chart
#' stars <- data.frame(
#'   package = c("billboarder", "ggiraph", "officer", "shinyWidgets", "visNetwork"),
#'   stars = c(67, 252, 160, 144, 224)
#' )
#'
#' billboarder() %>%
#'   bb_barchart(data = stars) %>%
#'   bb_y_grid(show = TRUE) %>%
#'   bb_labs(
#'     title = "GitHub stars",
#'     caption = "Example with billboarder"
#'   )
#'
#' # Scatter plot with grouping
#' billboarder(data = iris) %>%
#'   bb_scatterplot(
#'     mapping = bbaes(Sepal.Length, Sepal.Width, group = Species)
#'   ) %>%
#'   bb_point(r = 6) %>%
#'   bb_labs(
#'     title = "Iris dataset",
#'     subtitle = "Sepal length vs sepal width"
#'   ) %>%
#'   bb_x_axis(
#'     label = list(text = "Sepal length", position = "outer-center")
#'   ) %>%
#'   bb_y_axis(
#'     label = list(text = "Sepal width", position = "outer-middle")
#'   )
#'   
#'   
#' # Using raw Billboard.js options
#' billboarder(
#'   bb_opts = list(
#'     data = list(
#'       columns = list(
#'         c("data1", 30, 200, 100, 400, 150, 250),
#'         c("data2", 50, 20, 10, 40, 15, 25)
#'       ),
#'       type = "bar",
#'       colors = list(
#'         data1 = "#1f77b4",
#'         data2 = "#ff7f0e"
#'       )
#'     ),
#'     axis = list(
#'       x = list(
#'         type = "category",
#'         categories = c("Jan", "Feb", "Mar", "Apr", "May", "Jun")
#'       )
#'     ),
#'     grid = list(
#'       y = list(show = TRUE)
#'     )
#'   )
#' )
billboarder <- function(bb_opts = list(), data = NULL, width = NULL, height = NULL, elementId = NULL) {
  
  # disabling touch events for Rstudio
  # https://github.com/naver/billboard.js/issues/92
  if (is.null(bb_opts$interaction$inputType$touch))
    bb_opts$interaction$inputType$touch <- FALSE
  
  # themes "minimal" and "light": grid lines are displayed by default, as with ggplot2
  if (isTRUE(getOption("billboard.theme") %in% billboarder_themes())) {
    if (is.null(bb_opts$grid$x$show))
      bb_opts$grid$x$show <- TRUE
    if (is.null(bb_opts$grid$y$show))
      bb_opts$grid$y$show <- TRUE
  }

  bb_empty <- getOption(x = "bb.empty")
  if (is.function(bb_empty))
    bb_empty <- bb_empty()
  
  x <- list(
    bb_opts = bb_opts,
    bb_empty = bb_empty,
    data = data
  )
  
  # create widget
  createWidget(
    name = "billboarder",
    x = x,
    width = width,
    height = height,
    package = "billboarder",
    elementId = elementId,
    dependencies = widget_dependencies(),
    preRenderHook = billboarder_prerender,
    sizingPolicy = sizingPolicy(
      defaultWidth = "100%",
      defaultHeight = "100%",
      viewer.defaultHeight = "100%",
      viewer.defaultWidth = "100%",
      browser.defaultHeight = "100%",
      browser.defaultWidth = "100%",
      knitr.defaultHeight = "320px",
      knitr.figure = FALSE,
      browser.fill = TRUE,
      padding = 10
    )
  )
}

#' @importFrom htmltools tags
billboarder_html <- function(id, style, class, ...) {
  # the container must not have the class identifying the widget ("billboarder"), otherwise
  # it is found by htmlwidgets and Shiny as a second instance of the widget (without id);
  # "shiny-report-size" is only meaningful on the element with the output id
  widget_classes <- c("billboarder", "shiny-report-size")
  container_class <- setdiff(strsplit(class %||% "", split = " ")[[1]], c(widget_classes, ""))
  container_class <- paste(c("billboarder-container", container_class), collapse = " ")
  tags$div(
    style = style, class = container_class,
    style = "position: relative;",
    tags$a(
      id = paste0(id, "-export"),
      style = "position:absolute; top:0; right:0; display:none; z-index:50;"
    ),
    tags$div(id = id, class = class, style = style, ...)
  )
}

#' @importFrom htmltools htmlDependency
billboard_dependencies <- function() {
  theme <- getOption(
    x = "billboard.theme",
    default = "billboard.min.css"
  )
  if (theme %in% billboarder_themes()) {
    # themes defined in billboarder, on top of billboard.js default theme
    theme <- c("billboard/billboard.min.css", paste0("billboarder-", sub("\\.min\\.css$", "", theme), ".css"))
  } else {
    theme <- paste0("billboard/", theme)
  }
  palette <- getOption(x = "billboard.palette", default = NULL)
  if (!is.null(palette)) {
    palette <- sprintf("<style>.bb-color-pattern {background-image: url('%s') !important;}</style>", palette)
  }
  htmlDependency(
    name = "billboard",
    version = "4.1.5",
    src = c(file = "htmlwidgets/lib"),
    package = "billboarder",
    script = "billboard/billboard.pkgd.min.js",
    stylesheet = c(theme, "billboarder.css"),
    all_files = FALSE,
    head = palette
  )
}

# themes defined in billboarder (CSS in inst/htmlwidgets/lib/billboarder-<name>.css)
billboarder_themes <- function() {
  c("minimal.min.css", "light.min.css")
}

# all dependencies of billboarder() and bauge() widgets (d3-format is declared in YAML files)
widget_dependencies <- function() {
  dropNulls(list(
    billboard_dependencies(),
    d3_locale_dependency()
  ))
}

# Set locale used by d3.format(), see set_d3_locale(). It must be set before
# JavaScript functions are evaluated (e.g. JS("d3.format(',')")), so it's a
# script in <head>, after d3-format (declared in YAML, so loaded first).
d3_locale_dependency <- function() {
  locale <- getOption(x = "billboard.d3.locale", default = NULL)
  if (is.null(locale))
    return(NULL)
  file <- system.file(
    "htmlwidgets/lib/d3-format/locale", paste0(locale, ".json"),
    package = "billboarder"
  )
  if (!nzchar(file))
    stop("d3 locale '", locale, "' not found, see d3_locales() for available locales.", call. = FALSE)
  definition <- paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "")
  htmlDependency(
    name = "billboarder-d3-locale",
    version = "3.1.3",
    src = c(file = "htmlwidgets/lib/d3-format"),
    package = "billboarder",
    all_files = FALSE,
    head = sprintf(
      "<script>if (typeof d3 !== 'undefined' && d3.formatDefaultLocale) d3.formatDefaultLocale(%s);</script>",
      definition
    )
  )
}
