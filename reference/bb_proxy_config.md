# Update chart options with proxy

Change any option of a chart already rendered in Shiny, with the
`config()` method of billboard.js.

## Usage

``` r
bb_proxy_config(proxy, ..., redraw = TRUE)
```

## Arguments

- proxy:

  A `billboardProxy` `htmlwidget` object.

- ...:

  Named options to update. Names are option paths, either written with
  dots (`"axis.y.max" = 100`) or as nested lists
  (`axis = list(y = list(max = 100))`), see
  <https://naver.github.io/billboard.js/release/latest/doc/Options.html>.
  Values can be JavaScript functions created with
  [`JS`](https://rdrr.io/pkg/htmlwidgets/man/JS.html), `Date` or
  `POSIXct`.

- redraw:

  Redraw the chart after updating the options.

## Value

A `billboardProxy` `htmlwidget` object.

## Note

Not all options can be changed after the chart is created. Applied when
the chart is redrawn: axis range (`axis.y.min`, `axis.y.max`, ...), axis
labels, ticks (format, rotation, ...), data labels, colors, tooltip
format. Not applied: options that add or remove elements, e.g.
`grid.y.show`, `point.show`, `legend.show`, `title.text`, `axis.y.show`
or the chart type. For these, use the other proxy functions (e.g.
[`bb_proxy_legend`](https://dreamrs.github.io/billboarder/reference/bb_proxy_legend.md))
or render the chart again. An option that doesn't exist is ignored, with
a warning in the browser console.

## Examples

``` r
if (interactive()) {
  library(shiny)
  library(billboarder)

  ui <- fluidPage(
    sliderInput("max", "Y-axis max", min = 10, max = 50, value = 50),
    checkboxInput("labels", "Show data labels", value = FALSE),
    billboarderOutput("chart")
  )

  server <- function(input, output, session) {
    output$chart <- renderBillboarder({
      billboarder() %>%
        bb_linechart(data = data.frame(x = 1:10, y = cumsum(1:10) / 2))
    })
    observeEvent(input$max, {
      billboarderProxy("chart") %>%
        bb_proxy_config(
          "axis.y.max" = input$max,
          axis = list(y = list(tick = list(format = htmlwidgets::JS("d => d + ' units'"))))
        )
    })
    observeEvent(input$labels, {
      billboarderProxy("chart") %>%
        bb_proxy_config(data = list(labels = input$labels))
    }, ignoreInit = TRUE)
  }

  shinyApp(ui, server)
}
```
