# Zoom on a chart with proxy

Zoom on a chart with proxy

## Usage

``` r
bb_proxy_zoom(proxy, domain = NULL)
```

## Arguments

- proxy:

  A `billboardProxy` `htmlwidget` object.

- domain:

  A vector of length 2 with the range of the x-axis to display: `Date`
  or `POSIXct` for time series, numbers, or categories names (or index)
  for a category axis. Use `NULL` to reset the zoom.

## Value

A `billboardProxy` `htmlwidget` object.

## Note

The chart must have zoom enabled (`bb_zoom(enabled = TRUE)`) or a
subchart (`bb_subchart(show = TRUE)`), in this case the selection of the
subchart is moved. A domain outside the range of the data is ignored.

## Examples

``` r
if (interactive()) {
  library(shiny)
  library(billboarder)

  dat <- data.frame(
    date = seq(as.Date("2024-01-01"), by = "day", length.out = 365),
    value = cumsum(rnorm(365))
  )

  ui <- fluidPage(
    radioButtons(
      inputId = "period",
      label = "Period",
      choices = c("Year", "Q1", "Q2", "Q3", "Q4"),
      inline = TRUE
    ),
    billboarderOutput("chart")
  )

  server <- function(input, output, session) {
    output$chart <- renderBillboarder({
      billboarder() %>%
        bb_linechart(data = dat) %>%
        bb_subchart(show = TRUE)
    })
    observeEvent(input$period, {
      start <- switch(
        input$period,
        Q1 = "2024-01-01", Q2 = "2024-04-01",
        Q3 = "2024-07-01", Q4 = "2024-10-01"
      )
      domain <- if (!is.null(start)) as.Date(start) + c(0, 90)
      billboarderProxy("chart") %>%
        bb_proxy_zoom(domain)
    }, ignoreInit = TRUE)
  }

  shinyApp(ui, server)
}
```
