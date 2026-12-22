#' Shiny bindings for billboarder
#'
#' Output and render functions for using billboarder within Shiny
#' applications and interactive Rmd documents.
#'
#' @param outputId output variable to read from
#' @param width,height Must be a valid CSS unit (like \code{'100\%'},
#'   \code{'400px'}, \code{'auto'}) or a number, which will be coerced to a
#'   string and have \code{'px'} appended.
#' @param expr An expression that generates a billboarder
#' @param env The environment in which to evaluate \code{expr}.
#' @param quoted Is \code{expr} a quoted expression (with \code{quote()})? This
#'   is useful if you want to save an expression in a variable.
#' @param shinyId single-element character vector indicating the output ID of the
#'   chart to modify (if invoked from a Shiny module, the namespace will be added
#'   automatically)
#' @param data A \code{data.frame}.
#' @param session the Shiny session object to which the chart belongs; usually the
#'   default value will suffice
#'
#' @section Shiny inputs:
#' The following inputs are available in the server, where \code{<outputId>}
#' is the id of the chart:
#' \itemize{
#'  \item \code{input$<outputId>_click}: data point clicked, with \code{x}, \code{value},
#'   \code{id}, \code{index} and \code{category} (for category axis). Triggered at each click,
#'   even on the same point.
#'  \item \code{input$<outputId>_over}: data point hovered, same structure as above.
#'  \item \code{input$<outputId>_selected}: last data point selected
#'   (with \code{bb_data(selection = list(enabled = TRUE))}).
#'  \item \code{input$<outputId>_unselected}: last data point unselected.
#'  \item \code{input$<outputId>_zoom}: domain of the x-axis after zoom
#'   (with \code{bb_zoom(enabled = TRUE)}).
#' }
#' For time series, \code{x} values and the zoom domain are \code{Date} or \code{POSIXct}
#' (in the time zone of the data), as the variable used for the x-axis.
#'
#' @name billboarder-shiny
#' 
#' @seealso \code{\link{proxy_example}}
#'
#' @export
#' @importFrom htmlwidgets shinyWidgetOutput shinyRenderWidget
#' 
#' @examples 
#' if (interactive()) {
#'   library(shiny)
#'   
#'   ui <- fluidPage(
#'     tags$h2("Include billboard charts in Shiny"),
#'     fluidRow(
#'       column(
#'         width = 6,
#'         billboarderOutput("mybb1"),
#'         tags$p("Click on a bar to get the value:"),
#'         verbatimTextOutput("res_click")
#'       ),
#'       column(
#'         width = 6,
#'         billboarderOutput("mybb2")
#'       )
#'     )
#'   )
#'   
#'   server <- function(input, output, session) {
#'     
#'     output$mybb1 <- renderBillboarder({
#'       
#'       dat <- data.frame(
#'         label = paste("Label", 1:5),
#'         value = sample.int(100, 5)
#'       )
#'       
#'       billboarder() %>%
#'         bb_barchart(
#'           data = dat,
#'           mapping = bbaes(label, value),
#'           rotated = TRUE
#'         )
#'     })
#'     
#'     output$res_click <- renderPrint({
#'       input$mybb1_click
#'     })
#'     
#'     
#'     output$mybb2 <- renderBillboarder({
#'       
#'       data(AirPassengers)
#'       
#'       air_passengers <- data.frame(
#'         date = as.Date(paste(
#'           rep(1949:1960, each = 12),
#'           rep(1:12, times = 12),
#'           "01", sep = "-"
#'         )), 
#'         passengers = AirPassengers
#'       )
#'       
#'       billboarder() %>% 
#'         bb_linechart(
#'           data = air_passengers, 
#'           mapping = bbaes(date, passengers), type = "spline"
#'         ) %>% 
#'         bb_x_axis(tick = list(format = "%Y", fit = FALSE))
#'     })
#'     
#'   }
#'   
#'   shinyApp(ui, server)
#' }
billboarderOutput <- function(outputId, width = '100%', height = '400px'){
  htmlwidgets::shinyWidgetOutput(outputId, 'billboarder', width, height, package = 'billboarder')
}

#' @rdname billboarder-shiny
#' @export
renderBillboarder <- function(expr, env = parent.frame(), quoted = FALSE) {
  if (!quoted) { expr <- substitute(expr) } # force quoted
  htmlwidgets::shinyRenderWidget(expr, billboarderOutput, env, quoted = TRUE)
}


#' @rdname billboarder-shiny
#' @export
billboarderProxy <- function(shinyId, data = NULL, session = shiny::getDefaultReactiveDomain()) {
  
  if (is.null(session)) {
    stop("billboarderProxy must be called from the server function of a Shiny app")
  }
  
  if (!is.null(session$ns) && nzchar(session$ns(NULL)) && substring(shinyId, 1, nchar(session$ns(""))) != session$ns("")) {
    shinyId <- session$ns(shinyId)
  }
  
  structure(
    list(
      session = session,
      id = shinyId,
      x = structure(
        list(data = data)
      )
    ),
    class = "billboarder_Proxy"
  )
}




#' Call a proxy method
#'
#' @param proxy  A \code{billboardProxy} \code{htmlwidget} object.
#' @param name Proxy method.
#' @param ... Arguments passed to method.
#'
#' @return A \code{billboardProxy} \code{htmlwidget} object.
#' @noRd
.bb_proxy <- function(proxy, name, ...) {
  if (!"billboarder_Proxy" %in% class(proxy)) 
    stop("This function must be used with a billboarderProxy object")
  proxy$session$sendCustomMessage(
    type = sprintf("update-billboard-%s", name),
    message = list(id = proxy$id, data = convert_dates(list(...), what = "POSIXt"))
  )
  proxy
}
.bb_proxy2 <- function(proxy, name, l) {
  if (!"billboarder_Proxy" %in% class(proxy)) 
    stop("This function must be used with a billboarderProxy object")
  proxy$session$sendCustomMessage(
    type = sprintf("update-billboard-%s", name),
    message = list(id = proxy$id, data = convert_dates(l, what = "POSIXt"))
  )
  proxy
}



#' Load data to the chart with proxy
#'
#' @param proxy A \code{billboardProxy} \code{htmlwidget} object.
#' @param data A \code{data.frame} with updated data.
#' @param unload Ids (names) to data to unload, or \code{TRUE} to unload all data.
#'  If \code{NULL} (default), the value set with \code{\link{bb_unload}} is used, if any.
#' @param ... Arguments passed to method.
#'
#' @return A \code{billboardProxy} \code{htmlwidget} object.
#' @export
bb_load <- function(proxy, data = NULL, unload = NULL, ...) {
  if (is.null(unload))
    unload <- proxy$unload
  if (!is.null(data)) {
    if (nrow(data) == 1) {
      json <- lapply(X = as.list(data), FUN = list)
    } else {
      json <- as.list(data)
    }
  } else {
    json <- NULL
  }
  
  if (!is.null(unload)) {
    if (length(unload) == 1 && !is.logical(unload)) {
      unload <- list(unload)
    }
  }
  .bb_proxy2(proxy, "load", dropNulls(c(list(json = json, unload = unload), list(...))))
}



#' Unload data to the chart with proxy
#'
#' Mark data to be unloaded at the next update: use it before
#' \code{\link{bb_load}} or a chart helper (\code{\link{bb_barchart}},
#' \code{\link{bb_linechart}}, ...) used with a proxy.
#'
#' @param proxy A \code{billboardProxy} \code{htmlwidget} object.
#' @param ids Data ids to unload, if \code{NULL} all data are unloaded.
#'
#' @return A \code{billboardProxy} \code{htmlwidget} object.
#' @export
#'
#' @examples
#' \dontrun{
#' # in a Shiny server, replace all data with new ones:
#' billboarderProxy("mybb") %>%
#'   bb_unload() %>%
#'   bb_load(data = new_data)
#' }
bb_unload <- function(proxy, ids = NULL) {
  if (!is.null(ids)) {
    proxy$unload <- ids
  } else {
    proxy$unload <- TRUE
  }
  proxy
}



#' Highlights specified targets and fade out the others.
#'
#' @param proxy A \code{billboardProxy} \code{htmlwidget} object.
#' @param ids Data ids (names) to be highlighted, if \code{NULL} all datas will be highlighted.
#' 
#' @note \code{bb_defocus} is the opposite of \code{bb_focus}
#'
#' @return A \code{billboardProxy} \code{htmlwidget} object.
#' @export
#' 
#' @name bb_proxy_focus
#' 
#' @examples 
#' if (interactive()) {
#' library("shiny")
#' library("billboarder")
#' 
#' ui <- fluidPage(
#'   tags$h1("Proxy method to highlight data"),
#'   checkboxGroupInput(
#'     inputId = "focus", 
#'     label = "Focus", 
#'     choices = c("setosa", "versicolor", "virginica"), 
#'     inline = TRUE
#'   ),
#'   billboarderOutput(outputId = "bb")
#' )
#' 
#' server <- function(input, output, session) {
#'   
#'   output$bb <- renderBillboarder({
#'     billboarder() %>% 
#'       bb_scatterplot(
#'         data = iris, 
#'         x = "Sepal.Length", 
#'         y = "Sepal.Width", 
#'         group = "Species"
#'       ) %>% 
#'       bb_axis(x = list(tick = list(fit = FALSE))) %>% 
#'       bb_point(r = 8)
#'   })
#'   
#'   observeEvent(input$focus, {
#'     billboarderProxy("bb") %>% 
#'       bb_proxy_focus(input$focus)
#'   }, ignoreNULL = FALSE)
#' }
#' 
#' shinyApp(ui = ui, server = server)
#' }
bb_proxy_focus <- function(proxy, ids = NULL) {
  if (is.null(ids)) 
    ids <- character(0)
  .bb_proxy2(proxy, "focus", list(ids = ids))
}

#' @rdname bb_proxy_focus
#' @export
bb_proxy_defocus <- function(proxy, ids = NULL) {
  if (is.null(ids)) 
    ids <- character(0)
  .bb_proxy2(proxy, "defocus", list(ids = ids))
}






#' Update axis labels with proxy
#'
#' @param proxy A \code{billboardProxy} \code{htmlwidget} object.
#' @param x X axis label.
#' @param y Y axis label.
#'
#' @return A \code{billboardProxy} \code{htmlwidget} object.
#' @export
bb_proxy_axis_labels <- function(proxy, x = NULL, y = NULL) {
  .bb_proxy2(proxy, "axis_labels", dropNulls(list(x = x, y = y)))
}


#' Update x values with proxy
#'
#' @param proxy A \code{billboardProxy} \code{htmlwidget} object.
#' @param xs Named list of vector(s) used for x values, names are
#'  the ids of the data series to update, e.g.
#'  \code{list(serie1 = c(1, 2, 3), serie2 = c(2, 4, 6))}.
#'
#' @return A \code{billboardProxy} \code{htmlwidget} object.
#' @export
bb_proxy_xs <- function(proxy, xs) {
  if (!inherits(proxy, "billboarder_Proxy"))
    stop("This function must be used with a billboarderProxy object", call. = FALSE)
  xs <- dropNulls(as.list(xs))
  if (length(xs) < 1 || is.null(names(xs)) || any(!nzchar(names(xs))))
    stop("'xs' must be a named list of vector(s), names being the ids of the data series to update.", call. = FALSE)
  # as.list() on each vector: serialized as JSON arrays, even with length 1
  xs <- lapply(xs, as.list)
  .bb_proxy2(proxy, "xs", xs)
}




#' Update chart type with proxy
#'
#' Deprecated: this function has no effect since version 0.3.0
#' (billboard.js doesn't provide this feature). To change the type of
#' series, load the data again with \code{types}, e.g.
#' \code{bb_load(proxy, data = data, types = list(serie1 = "spline"))}.
#'
#' @param proxy A \code{billboardProxy} \code{htmlwidget} object.
#' @param type Specify the type to be transformed.
#' @param targetIds Specify targets to be transformed. If not given, all targets will be the candidate.
#'
#' @return The \code{billboardProxy} \code{htmlwidget} object, unchanged.
#' @export
bb_proxy_transform <- function(proxy, type, targetIds = NULL) {
  warning(
    "bb_proxy_transform: this function has been deprecated as of version 0.3.0 and has no effect, ",
    "use bb_load(proxy, data = data, types = list(...)) to change the type of series.",
    call. = FALSE
  )
  # return the proxy, so that a pipe continues to work
  invisible(proxy)
}


#' Update chart groups with proxy
#'
#' @param proxy A \code{billboardProxy} \code{htmlwidget} object.
#' @param ... Vector(s) with id of the series, e.g. the name of variables.
#'
#' @return A \code{billboardProxy} \code{htmlwidget} object.
#' @export
bb_proxy_groups <- function(proxy, ...) {
  .bb_proxy2(proxy, "groups", list(...))
}

#' Hide method with proxy
#'
#' @param proxy A \code{billboardProxy} \code{htmlwidget} object.
#' @param targetIdsValue Name of series to hide.
#' @param options Additional options.
#' 
#' @seealso \code{\link{bb_proxy_show}}
#'
#' @return A \code{billboardProxy} \code{htmlwidget} object.
#' @export
bb_proxy_hide <- function(proxy, targetIdsValue, options = NULL) {
  if (is.null(options))
    options <- list()
  .bb_proxy(proxy, "hide", targetIdsValue = targetIdsValue, options = options)
}

#' Show method with proxy
#'
#' @param proxy A \code{billboardProxy} \code{htmlwidget} object.
#' @param targetIdsValue Name of series to show.
#' @param options Additional options.
#' 
#' @seealso \code{\link{bb_proxy_hide}}
#'
#' @return A \code{billboardProxy} \code{htmlwidget} object.
#' @export
bb_proxy_show <- function(proxy, targetIdsValue, options = NULL) {
  if (is.null(options))
    options <- list()
  .bb_proxy(proxy, "show", targetIdsValue = targetIdsValue, options = options)
}



#' Show or hide legend with proxy
#'
#' @param proxy A \code{billboardProxy} \code{htmlwidget} object.
#' @param what \code{show} or \code{hide} the legend.
#' @param targetIds Series ids to show/hide, if \code{NULL} show/hide all legend.
#' 
#' @return A \code{billboardProxy} \code{htmlwidget} object.
#' @export
#' 
#' @examples 
#' if (interactive()) {
#'   library("shiny")
#' 
#'   data("prod_par_filiere")
#' 
#'   ui <- fluidPage(
#'     tags$h2("Show or hide legend with Proxy"),
#'     fluidRow(
#'       column(
#'         width = 3,
#'         checkboxInput(
#'           inputId = "show_legend",
#'           label = "Show legend",
#'           value = TRUE
#'         ),
#'         checkboxGroupInput(
#'           inputId = "item_show",
#'           label = "Item to show in legend",
#'           choices = c("Hydraulic" = "prod_hydraulique",
#'                       "Wind" = "prod_eolien",
#'                       "Solar" = "prod_solaire"),
#'           selected = c("prod_hydraulique", "prod_eolien", "prod_solaire")
#'         )
#'       ),
#'       column(
#'         width = 9,
#'         billboarderOutput(outputId = "mybb")
#'       )
#'     )
#'   )
#' 
#'   server <- function(input, output, session) {
#' 
#'     output$mybb <- renderBillboarder({
#'       billboarder() %>%
#'         bb_barchart(
#'           data = prod_par_filiere[, c(
#'             "annee", "prod_hydraulique", 
#'             "prod_eolien", "prod_solaire"
#'           )],
#'           stacked = TRUE
#'         ) %>%
#'         bb_data(
#'           names = list(prod_hydraulique = "Hydraulic",
#'                        prod_eolien = "Wind",
#'                        prod_solaire = "Solar"),
#'           labels = TRUE
#'         ) %>%
#'         bb_colors_manual(
#'           "prod_eolien" = "#41AB5D",
#'           "prod_hydraulique" = "#4292C6", 
#'           "prod_solaire" = "#FEB24C"
#'         ) %>%
#'         bb_y_grid(show = TRUE) %>%
#'         bb_y_axis(
#'           tick = list(format = suffix("TWh")),
#'           label = list(text = "production (in terawatt-hours)",
#'                        position = "outer-top")
#'         ) %>%
#'         bb_legend(position = "right") %>%
#'         bb_labs(
#'           title = "Renewable energy production",
#'           caption = "Data source: RTE (https://opendata.rte-france.com)"
#'         )
#'     })
#' 
#'     observe({
#'       if (input$show_legend) {
#'         billboarderProxy("mybb") %>% 
#'           bb_proxy_legend(what = "show")
#'       } else {
#'         billboarderProxy("mybb") %>% 
#'           bb_proxy_legend(what = "hide")
#'       }
#'     })
#' 
#'     observe({
#'       lapply(
#'         X = c("prod_hydraulique", "prod_eolien", "prod_solaire"),
#'         FUN = function(x) {
#'           if (x %in% input$item_show) {
#'             billboarderProxy("mybb") %>%
#'               bb_proxy_legend(what = "show", targetIds = x)
#'           } else {
#'             billboarderProxy("mybb") %>%
#'               bb_proxy_legend(what = "hide", targetIds = x)
#'           }
#'         }
#'       )
#'     })
#' 
#'   }
#' 
#'   shinyApp(ui = ui, server = server)
#' }
bb_proxy_legend <- function(proxy, what = c("show", "hide"), targetIds = NULL) {
  what <- match.arg(what)
  if (what == "show") {
    .bb_proxy(proxy, "legend-show", targetIds = targetIds)
  } else {
    .bb_proxy(proxy, "legend-hide", targetIds = targetIds)
  }
}




#' Show or hide tooltip with proxy
#'
#' @param proxy A \code{billboardProxy} \code{htmlwidget} object.
#' @param what \code{show} or \code{hide} the legend.
#' @param x x value on which the tooltip must appear.
#' @param index Index on the x-axis on which the tooltip must appear.
#' @param ... Additional arguments passed to method, for example, with
#'  an ungrouped tooltip (\code{bb_tooltip(grouped = FALSE)}), the data point to use:
#'  \code{data = list(x = 30, id = "serie1", value = 2)}.
#' 
#' @return A \code{billboardProxy} \code{htmlwidget} object.
#' @export
bb_proxy_tooltip <- function(proxy, what = c("show", "hide"), x = NULL, index = NULL, ...) {
  what <- match.arg(what)
  # arguments are sent as is to chart.tooltip.show(), not wrapped in 'data'
  # (which is interpreted by billboard.js as a data point: {x, id, value})
  data <- list(x = x, index = index, ...)
  data <- dropNulls(data)
  if (what == "show") {
    .bb_proxy2(proxy, "tooltip-show", data)
  } else {
    .bb_proxy(proxy, "tooltip-hide", data = list())
  }
}


#' Change names of the data with proxy
#'
#' @param proxy A \code{billboardProxy} \code{htmlwidget} object.
#' @param old Old names
#' @param new New names
#'
#' @return A \code{billboardProxy} \code{htmlwidget} object.
#' @export
#' 
#' @examples 
#' if (interactive()) {
#' 
#' library(shiny)
#' library(billboarder)
#' 
#' ui <- fluidPage(
#'   tags$h2("Update axis title & data name (tooltip & legend)"),
#'   billboarderOutput(outputId = "my_bb"),
#'   textInput(
#'     inputId = "new_name",
#'     label = "New name :",
#'     value = "this is a new name",
#'     width = "100%"
#'   ),
#'   actionButton(
#'     inputId = "update",
#'     label = "Update chart",
#'     width = "100%"
#'   )
#' )
#' 
#' server <- function(input, output, session) {
#'   
#'   output$my_bb <- renderBillboarder({
#'     dat <- sample(letters[1:5], 100, TRUE)
#'     billboarder() %>%
#'       bb_barchart(data = table(dat)) %>% 
#'       bb_y_axis(label = list(text = "Freq"))
#'   })
#'   
#'   observeEvent(input$update, {
#'     dat <- sample(letters[1:5], 100, TRUE)
#'     billboarderProxy(shinyId = "my_bb") %>% 
#'       bb_proxy_axis_labels(y = input$new_name) %>% 
#'       bb_proxy_data_names(old = "Freq", 
#'                           new = input$new_name) %>% 
#'       bb_barchart(data = table(dat))
#'   }, ignoreInit = TRUE)
#'   
#' }
#' 
#' shinyApp(ui, server)
#' 
#' }
bb_proxy_data_names <- function(proxy, old = NULL, new = NULL) {
  data_names <- as.list(new)
  names(data_names) <- old
  .bb_proxy(proxy, "data-names", names = data_names)
}



#' Change colors with proxy
#'
#' @param proxy A \code{billboardProxy} \code{htmlwidget} object.
#' @param names Names of series
#' @param colors New colors, in same order that \code{names}.
#'
#' @return A \code{billboardProxy} \code{htmlwidget} object.
#' @export
#'
#' @examples
#' if (interactive()) {
#' 
#' library(shiny)
#' library(billboarder)
#' 
#' ui <- fluidPage(
#'   tags$h2("Update colors"),
#'   fluidRow(
#'     column(
#'       width = 3,
#'       selectizeInput(
#'         inputId = "col_eol",
#'         label = "Color for 'prod_eolien':",
#'         choices = c("#66C2A5", "#FC8D62", 
#'                     "#8DA0CB", "#E78AC3",
#'                     "#A6D854", "#FFD92F", 
#'                     "#E5C494", "#B3B3B3")
#'       ),
#'       selectizeInput(
#'         inputId = "col_sol",
#'         label = "Color for 'prod_solaire':",
#'         choices = c("#66C2A5", "#FC8D62", 
#'                     "#8DA0CB", "#E78AC3",
#'                     "#A6D854", "#FFD92F", 
#'                     "#E5C494", "#B3B3B3")
#'       )
#'     ),
#'     column(
#'       width = 9,
#'       billboarderOutput(outputId = "my_bb")
#'     )
#'   )
#' )
#' 
#' server <- function(input, output, session) {
#' 
#'   output$my_bb <- renderBillboarder({
#'     data(prod_par_filiere)
#'     billboarder() %>%
#'       bb_barchart(
#'         data = prod_par_filiere[, c(1, 6, 8)]
#'       )
#'   })
#' 
#'   observe({
#'     billboarderProxy(shinyId = "my_bb") %>%
#'       bb_proxy_data_colors(
#'         names = c("prod_eolien", "prod_solaire"),
#'         colors = c(input$col_eol, input$col_sol)
#'       )
#'   })
#' 
#' }
#' 
#' shinyApp(ui, server)
#' 
#' }
bb_proxy_data_colors <- function(proxy, names = NULL, colors = NULL) {
  data_colors <- as.list(colors)
  names(data_colors) <- names
  .bb_proxy(proxy, "data-colors", colors = data_colors)
}





#' Update chart flow with proxy
#'
#' @param proxy A \code{billboardProxy} \code{htmlwidget} object.
#' @param ... Arguments passed to the flow API, see \url{https://naver.github.io/billboard.js/release/latest/doc/Chart.html#flow}.
#'
#' @return A \code{billboardProxy} \code{htmlwidget} object.
#' @export
#' 
#' @examples 
#' if (interactive()) {
#'   library(shiny)
#'   library(billboarder)
#'   
#'   ui <- fluidPage(
#'     tags$h3("Proxy flow"),
#'     actionButton(
#'       inputId = "next_data",
#'       label = "Add data",
#'       icon = icon("arrow-right")
#'     ),
#'     billboarderOutput(outputId = "chart1"),
#'     
#'     tags$h4("Real time chart"),
#'     billboarderOutput(outputId = "chart2")
#'   )
#'   
#'   server <- function(input, output, session) {
#'     
#'     
#'     time_data <- reactiveValues(df = data.frame(
#'       x = Sys.Date() + 1:20,
#'       y = round(rnorm(20) * 10)
#'     ))
#'     
#'     output$chart1 <- renderBillboarder({
#'       billboarder() %>% 
#'         bb_linechart(data = isolate(time_data$df))
#'     })
#'     
#'     observeEvent(input$next_data, {
#'       time_data$df$x <- time_data$df$x + 21
#'       time_data$df$y <- round(rnorm(20) * 10)
#'     })
#'     
#'     observe({
#'       billboarderProxy("chart1") %>% 
#'         bb_proxy_flow(json = as.list(time_data$df), duration = 1500)
#'     })
#'     
#'     
#'     
#'     output$chart2 <- renderBillboarder({
#'       df <- data.frame(
#'         x = Sys.time() - 1:20 * 2,
#'         y = round(rnorm(20) * 10)
#'       )
#'       billboarder() %>% 
#'         bb_linechart(data = df) %>% 
#'         bb_x_axis(tick = list(format = "%H:%M", fit = FALSE))
#'     })
#'     
#'     observe({
#'       invalidateLater(2000)
#'       billboarderProxy("chart2") %>% 
#'         bb_proxy_flow(json = list(
#'           x = list(format(Sys.time())),
#'           y = list(round(rnorm(1) * 10))
#'         ), data = list(x = "x"))
#'     })
#'     
#'   }
#'   
#'   shinyApp(ui, server)
#' }
bb_proxy_flow <- function(proxy, ...) {
  .bb_proxy2(proxy, "flow", list(...))
}



#' Update chart options with proxy
#'
#' Change any option of a chart already rendered in Shiny, with the
#' \code{config()} method of billboard.js.
#'
#' @param proxy A \code{billboardProxy} \code{htmlwidget} object.
#' @param ... Named options to update. Names are option paths, either
#'  written with dots (\code{"axis.y.max" = 100}) or as nested lists
#'  (\code{axis = list(y = list(max = 100))}), see
#'  \url{https://naver.github.io/billboard.js/release/latest/doc/Options.html}.
#'  Values can be JavaScript functions created with \code{\link[htmlwidgets]{JS}},
#'  \code{Date} or \code{POSIXct}.
#' @param redraw Redraw the chart after updating the options.
#'
#' @return A \code{billboardProxy} \code{htmlwidget} object.
#'
#' @note Not all options can be changed after the chart is created. Applied when the
#'  chart is redrawn: axis range (\code{axis.y.min}, \code{axis.y.max}, ...), axis labels,
#'  ticks (format, rotation, ...), data labels, colors, tooltip format.
#'  Not applied: options that add or remove elements, e.g. \code{grid.y.show},
#'  \code{point.show}, \code{legend.show}, \code{title.text}, \code{axis.y.show}
#'  or the chart type. For these, use the other proxy functions (e.g. \code{\link{bb_proxy_legend}})
#'  or render the chart again.
#'  An option that doesn't exist is ignored, with a warning in the browser console.
#'
#' @export
#'
#' @examples
#' if (interactive()) {
#'   library(shiny)
#'   library(billboarder)
#'
#'   ui <- fluidPage(
#'     sliderInput("max", "Y-axis max", min = 10, max = 50, value = 50),
#'     checkboxInput("labels", "Show data labels", value = FALSE),
#'     billboarderOutput("chart")
#'   )
#'
#'   server <- function(input, output, session) {
#'     output$chart <- renderBillboarder({
#'       billboarder() %>%
#'         bb_linechart(data = data.frame(x = 1:10, y = cumsum(1:10) / 2))
#'     })
#'     observeEvent(input$max, {
#'       billboarderProxy("chart") %>%
#'         bb_proxy_config(
#'           "axis.y.max" = input$max,
#'           axis = list(y = list(tick = list(format = htmlwidgets::JS("d => d + ' units'"))))
#'         )
#'     })
#'     observeEvent(input$labels, {
#'       billboarderProxy("chart") %>%
#'         bb_proxy_config(data = list(labels = input$labels))
#'     }, ignoreInit = TRUE)
#'   }
#'
#'   shinyApp(ui, server)
#' }
bb_proxy_config <- function(proxy, ..., redraw = TRUE) {
  options <- list(...)
  if (length(options) < 1)
    stop("bb_proxy_config: at least one option must be provided.", call. = FALSE)
  if (is.null(names(options)) || any(!nzchar(names(options))))
    stop("bb_proxy_config: all arguments in '...' must be named.", call. = FALSE)
  options <- convert_dates(options)
  .bb_proxy2(proxy, "config", list(
    options = options,
    evals = js_paths(options),
    redraw = isTRUE(redraw)
  ))
}

# Paths of JavaScript functions (JS()) in a list, evaluated in the browser
js_paths <- function(x, path = character(0)) {
  if (inherits(x, "JS_EVAL"))
    return(list(as.list(path)))
  if (!is.list(x))
    return(list())
  nms <- names(x)
  if (is.null(nms))
    nms <- rep("", length(x))
  res <- list()
  for (i in seq_along(x)) {
    key <- if (nzchar(nms[i])) nms[i] else as.character(i - 1)
    res <- c(res, js_paths(x[[i]], c(path, key)))
  }
  res
}


#' Zoom on a chart with proxy
#'
#' @param proxy A \code{billboardProxy} \code{htmlwidget} object.
#' @param domain A vector of length 2 with the range of the x-axis to display:
#'  \code{Date} or \code{POSIXct} for time series, numbers, or categories names
#'  (or index) for a category axis. Use \code{NULL} to reset the zoom.
#'
#' @return A \code{billboardProxy} \code{htmlwidget} object.
#'
#' @note The chart must have zoom enabled (\code{bb_zoom(enabled = TRUE)}) or
#'  a subchart (\code{bb_subchart(show = TRUE)}), in this case the selection
#'  of the subchart is moved. A domain outside the range of the data is ignored.
#'
#' @export
#'
#' @examples
#' if (interactive()) {
#'   library(shiny)
#'   library(billboarder)
#'
#'   dat <- data.frame(
#'     date = seq(as.Date("2024-01-01"), by = "day", length.out = 365),
#'     value = cumsum(rnorm(365))
#'   )
#'
#'   ui <- fluidPage(
#'     radioButtons(
#'       inputId = "period",
#'       label = "Period",
#'       choices = c("Year", "Q1", "Q2", "Q3", "Q4"),
#'       inline = TRUE
#'     ),
#'     billboarderOutput("chart")
#'   )
#'
#'   server <- function(input, output, session) {
#'     output$chart <- renderBillboarder({
#'       billboarder() %>%
#'         bb_linechart(data = dat) %>%
#'         bb_subchart(show = TRUE)
#'     })
#'     observeEvent(input$period, {
#'       start <- switch(
#'         input$period,
#'         Q1 = "2024-01-01", Q2 = "2024-04-01",
#'         Q3 = "2024-07-01", Q4 = "2024-10-01"
#'       )
#'       domain <- if (!is.null(start)) as.Date(start) + c(0, 90)
#'       billboarderProxy("chart") %>%
#'         bb_proxy_zoom(domain)
#'     }, ignoreInit = TRUE)
#'   }
#'
#'   shinyApp(ui, server)
#' }
bb_proxy_zoom <- function(proxy, domain = NULL) {
  if (!is.null(domain)) {
    if (length(domain) != 2)
      stop("bb_proxy_zoom: 'domain' must be of length 2 (or NULL to reset zoom).", call. = FALSE)
    if (inherits(domain, c("Date", "POSIXt"))) {
      domain <- clock_ms(domain)
    } else if (!is.numeric(domain) && !is.character(domain)) {
      stop("bb_proxy_zoom: 'domain' must be numeric, character, Date or POSIXct.", call. = FALSE)
    }
    domain <- as.list(domain)
  }
  .bb_proxy2(proxy, "zoom", list(domain = domain))
}
