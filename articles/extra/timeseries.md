# Time series

``` r

library(billboarder)
```

This vignette shows how to draw and customize time series with
{billboarder}. We’ll use two datasets included in the package, both from
the French electricity transmission system operator RTE:

- `equilibre_mensuel`: monthly electricity balance in France (in GWh)
  between 2007 and 2017, a `Date` variable and four series;
- `cdc_prod_filiere`: electricity production by source (in MW) every 30
  minutes during a day, a `POSIXct` variable.

``` r

data("equilibre_mensuel")
str(equilibre_mensuel)
#> 'data.frame':    126 obs. of  5 variables:
#>  $ date        : Date, format: "2007-01-01" "2007-02-01" ...
#>  $ solde       : num  4798 5102 5560 4610 5634 ...
#>  $ production  : num  53539 48240 50528 41106 41338 ...
#>  $ pompage     : num  759 669 567 682 711 449 499 424 506 782 ...
#>  $ consommation: num  47982 42469 44401 35814 34993 ...

data("cdc_prod_filiere")
str(cdc_prod_filiere[, 1:5])
#> 'data.frame':    48 obs. of  5 variables:
#>  $ date_heure      : POSIXct, format: "2017-06-11 22:00:00" "2017-06-11 22:30:00" ...
#>  $ prod_total      : int  49075 48514 47007 46851 46278 46558 45327 45803 45289 45281 ...
#>  $ prod_gaz        : int  1340 1182 1135 1135 985 947 945 948 946 947 ...
#>  $ prod_bioenergies: int  937 935 937 943 946 946 950 954 954 988 ...
#>  $ prod_hydraulique: int  8520 7343 6417 5877 5850 6143 5955 6042 5710 5532 ...
```

Time series are drawn with
[`bb_linechart()`](https://dreamrs.github.io/billboarder/reference/bb_linechart.md):
the first variable of the data is used for the x-axis, and if it’s a
`Date` or a `POSIXct`, the x-axis is automatically a time axis. Other
variables are drawn as series.

## Types of curves

### Lines, splines and steps

The type of curve is set with argument `type`, default is `"line"`:

``` r

billboarder(height = "300px") %>%
  bb_linechart(data = equilibre_mensuel[, c("date", "consommation", "production")]) %>%
  bb_x_axis(tick = list(format = "%Y", fit = FALSE))
```

([`bb_x_axis()`](https://dreamrs.github.io/billboarder/reference/bb_axis.md)
sets the format of dates on the x-axis, see [Dates on the
x-axis](#dates-on-the-x-axis).)

A `"spline"` smooths the curve:

``` r

billboarder(height = "300px") %>%
  bb_linechart(
    data = equilibre_mensuel[1:24, c("date", "consommation", "production")],
    type = "spline"
  ) %>%
  bb_x_axis(tick = list(format = "%b %Y", fit = FALSE))
```

A `"step"` curve is useful for values constant over a period. Where the
step occurs can be set with
[`bb_line()`](https://dreamrs.github.io/billboarder/reference/bb_line.md):
`"step"` (default, step in the middle), `"step-before"` or
`"step-after"`:

``` r

billboarder(height = "300px") %>%
  bb_linechart(
    data = equilibre_mensuel[1:24, c("date", "solde")],
    type = "step"
  ) %>%
  bb_line(step = list(type = "step-after")) %>%
  bb_x_axis(tick = list(format = "%b %Y", fit = FALSE))
```

### Areas

Each type of line has an area equivalent: `"area"`, `"area-spline"` and
`"area-step"`:

``` r

billboarder(height = "300px") %>%
  bb_linechart(
    data = equilibre_mensuel[, c("date", "production", "consommation")],
    type = "area"
  ) %>%
  bb_x_axis(tick = list(format = "%Y", fit = FALSE))
```

Areas can be stacked by grouping series with `bb_data(groups = ...)`,
here the production of electricity by source during a day:

``` r

billboarder(height = "350px") %>%
  bb_linechart(
    data = cdc_prod_filiere[, c("date_heure", "prod_nucleaire", "prod_hydraulique",
                                "prod_eolien", "prod_gaz", "prod_bioenergies")],
    type = "area-spline"
  ) %>%
  bb_data(
    groups = list(list("prod_nucleaire", "prod_hydraulique", "prod_eolien",
                       "prod_gaz", "prod_bioenergies"))
  ) %>%
  bb_x_axis(tick = list(format = "%H:%M", fit = FALSE))
```

### Ribbons

A ribbon (an area between a lower and an upper value around a series) is
drawn with types `"area-line-range"` or `"area-spline-range"`, using the
`ymin` and `ymax` aesthetics. Here the monthly consumption, with the
minimum and maximum of the previous, current and next months:

``` r

conso <- equilibre_mensuel[, c("date", "consommation")]
n <- nrow(conso)
around <- lapply(seq_len(n), function(i) conso$consommation[max(1, i - 1):min(n, i + 1)])
conso$min <- vapply(around, min, numeric(1))
conso$max <- vapply(around, max, numeric(1))
```

``` r

billboarder(data = conso[1:36, ], height = "300px") %>%
  bb_linechart(
    mapping = bbaes(x = date, y = consommation, ymin = min, ymax = max),
    type = "area-spline-range"
  ) %>%
  bb_x_axis(tick = list(format = "%b %Y", fit = FALSE))
```

### Combining types

Each series can have its own type with `bb_data(types = ...)`. Here the
monthly production as bars, and the balance (exports minus imports) as a
line on a second y-axis:

``` r

billboarder(height = "300px") %>%
  bb_linechart(data = equilibre_mensuel[1:36, c("date", "production", "solde")]) %>%
  bb_data(
    types = list(production = "bar", solde = "spline"),
    axes = list(solde = "y2")
  ) %>%
  bb_axis(y2 = list(show = TRUE)) %>%
  bb_x_axis(tick = list(format = "%b %Y", fit = FALSE, count = 6))
```

## Axes, grids and title

### Dates on the x-axis

The format of dates is set with `tick = list(format = ...)` in
[`bb_x_axis()`](https://dreamrs.github.io/billboarder/reference/bb_axis.md),
using the same specifications as
[`format()`](https://rdrr.io/r/base/format.html) in R (`%Y`, `%m`, `%d`,
`%b`, `%H`, `%M`, …). Use `fit = FALSE` so that ticks are not placed on
every data point but at regular intervals, and `count` to choose their
number:

``` r

billboarder(height = "300px") %>%
  bb_linechart(data = equilibre_mensuel[, c("date", "consommation")]) %>%
  bb_x_axis(tick = list(format = "%Y", fit = FALSE, count = 11))
```

For a date-time (`POSIXct`) variable, use hours and minutes in the
format. To avoid overlapping labels, they can be rotated, or only some
of them can be displayed with `culling`:

``` r

billboarder(height = "300px") %>%
  bb_linechart(data = cdc_prod_filiere[, c("date_heure", "prod_eolien", "prod_hydraulique")]) %>%
  bb_x_axis(
    tick = list(
      format = "%H:%M",
      rotate = -45,
      culling = list(max = 12)
    )
  )
```

The format can also be a JavaScript function, which receives a
JavaScript `Date`, for example to display the year in January and the
number of the month otherwise. Dates are displayed as in R whatever the
time zone of the browser: in JavaScript, they are in UTC, so use the
`getUTC*()` methods (`getUTCMonth()`, `getUTCHours()`, …):

``` r

billboarder(height = "300px") %>%
  bb_linechart(data = equilibre_mensuel[1:24, c("date", "consommation")]) %>%
  bb_x_axis(
    tick = list(
      fit = FALSE,
      count = 12,
      format = htmlwidgets::JS(
        "function(x) { return x.getUTCMonth() === 0 ? x.getUTCFullYear() : x.getUTCMonth() + 1; }"
      )
    )
  )
```

### Values on the y-axis

Use
[`suffix()`](https://dreamrs.github.io/billboarder/reference/suffix.md)
to add a unit after values, or
[`htmlwidgets::JS()`](https://rdrr.io/pkg/htmlwidgets/man/JS.html) with
`d3.format()` for more complex formats (here a thousands separator).
Limits of the axis are set with `min` and `max`, and `padding` removes
the space added by default:

``` r

billboarder(height = "300px") %>%
  bb_linechart(data = equilibre_mensuel[, c("date", "consommation")]) %>%
  bb_y_axis(
    min = 0,
    padding = list(bottom = 0),
    tick = list(format = htmlwidgets::JS("d3.format(',')"))
  ) %>%
  bb_x_axis(tick = list(format = "%Y", fit = FALSE))
```

`d3.format()` uses the English conventions by default, change them for
all charts with
[`set_d3_locale()`](https://dreamrs.github.io/billboarder/reference/set_d3_locale.md)
(for example `set_d3_locale("fr-FR")` to use a comma as decimal mark and
a space as thousands separator). The same format is applied to values in
the tooltip, set it in
[`bb_tooltip()`](https://dreamrs.github.io/billboarder/reference/bb_tooltip.md):

``` r

billboarder(height = "300px") %>%
  bb_linechart(data = equilibre_mensuel[, c("date", "consommation")]) %>%
  bb_y_axis(tick = list(format = suffix("GWh"))) %>%
  bb_tooltip(format = list(value = htmlwidgets::JS("function(value) { return d3.format(',')(value) + ' GWh'; }"))) %>%
  bb_x_axis(tick = list(format = "%Y", fit = FALSE))
```

### Grid lines

Grid lines are displayed with
[`bb_x_grid()`](https://dreamrs.github.io/billboarder/reference/bb_grid.md)
and
[`bb_y_grid()`](https://dreamrs.github.io/billboarder/reference/bb_grid.md)
(see also `set_theme("minimal")` or `set_theme("light")`, which display
them by default):

``` r

billboarder(height = "300px") %>%
  bb_linechart(data = equilibre_mensuel[, c("date", "consommation", "production")]) %>%
  bb_x_axis(tick = list(format = "%Y", fit = FALSE)) %>%
  bb_x_grid(show = TRUE) %>%
  bb_y_grid(show = TRUE)
```

### Title, axis labels and caption

[`bb_labs()`](https://dreamrs.github.io/billboarder/reference/bb_labs.md)
sets the title, the labels of the axes and a caption at once:

``` r

billboarder(height = "320px") %>%
  bb_linechart(data = equilibre_mensuel[, c("date", "consommation")]) %>%
  bb_x_axis(tick = list(format = "%Y", fit = FALSE)) %>%
  bb_labs(
    title = "Electricity consumption in France",
    y = "GWh",
    caption = "Data source: RTE (https://opendata.rte-france.com)"
  )
```

For more control on the position of the title, use
[`bb_title()`](https://dreamrs.github.io/billboarder/reference/bb_title.md),
and to place axis labels, use `label` in
[`bb_x_axis()`](https://dreamrs.github.io/billboarder/reference/bb_axis.md)
/
[`bb_y_axis()`](https://dreamrs.github.io/billboarder/reference/bb_axis.md),
e.g. `label = list(text = "GWh", position = "outer-top")`.

## Series

### Colors and names

Colors are set with
[`bb_colors_manual()`](https://dreamrs.github.io/billboarder/reference/bb_colors_manual.md)
and the names displayed in the legend and tooltip with
`bb_data(names = ...)`:

``` r

billboarder(height = "300px") %>%
  bb_linechart(data = equilibre_mensuel[, c("date", "consommation", "production")]) %>%
  bb_colors_manual(consommation = "#E41A1C", production = "#377EB8") %>%
  bb_data(names = list(consommation = "Consumption", production = "Production")) %>%
  bb_x_axis(tick = list(format = "%Y", fit = FALSE))
```

To change the default colors of all charts, use
[`set_color_palette()`](https://dreamrs.github.io/billboarder/reference/billboard-theme.md).

### Shape of the curves

Argument `type` of
[`bb_linechart()`](https://dreamrs.github.io/billboarder/reference/bb_linechart.md)
accepts one type per series:

``` r

billboarder(height = "300px") %>%
  bb_linechart(
    data = equilibre_mensuel[1:24, c("date", "consommation", "production")],
    type = c("spline", "step")
  ) %>%
  bb_x_axis(tick = list(format = "%Y-%m", fit = FALSE))
```

### Line type and width

Use `dasharray` to draw dashed lines (the length of dashes and gaps, in
pixels) and `width` to change their width, one value per series:

``` r

billboarder(height = "300px") %>%
  bb_linechart(
    data = equilibre_mensuel[, c("date", "consommation", "production")],
    dasharray = c("6 3", "none"),
    width = c(1, 3)
  ) %>%
  bb_x_axis(tick = list(format = "%Y", fit = FALSE))
```

Only a part of a series can be dashed with `bb_data(regions = ...)`, for
example to show that the last values are estimates:

``` r

billboarder(height = "300px") %>%
  bb_linechart(data = equilibre_mensuel[, c("date", "consommation")]) %>%
  bb_data(
    regions = list(
      consommation = list(
        list(start = "2016-01-01", style = list(dasharray = "6 3"))
      )
    )
  ) %>%
  bb_x_axis(tick = list(format = "%Y", fit = FALSE))
```

### Points and areas

Points are hidden by default, display them with `show_point = TRUE` and
set their size with
[`bb_point()`](https://dreamrs.github.io/billboarder/reference/bb_point.md).
The opacity of areas is set with `bb_colors_manual(opacity = ...)`, and
a gradient can be used instead of a plain color:

``` r

billboarder(height = "300px") %>%
  bb_linechart(
    data = equilibre_mensuel[1:24, c("date", "consommation")],
    show_point = TRUE
  ) %>%
  bb_point(r = 4) %>%
  bb_x_axis(tick = list(format = "%Y-%m", fit = FALSE))
```

``` r

billboarder(height = "300px") %>%
  bb_linechart(
    data = equilibre_mensuel[, c("date", "production")],
    type = "area-spline"
  ) %>%
  bb_area(linearGradient = TRUE) %>%
  bb_x_axis(tick = list(format = "%Y", fit = FALSE))
```

## Legend

### Position

The legend is placed at the bottom by default, use `position = "right"`
or `position = "inset"` to place it inside the chart (with `inset` to
set the corner and the number of rows). `usePoint = TRUE` displays the
shape of the points instead of squares:

``` r

billboarder(height = "300px") %>%
  bb_linechart(data = equilibre_mensuel[, c("date", "consommation", "production")]) %>%
  bb_legend(
    position = "inset",
    inset = list(anchor = "top-right", step = 1),
    usePoint = TRUE
  ) %>%
  bb_x_axis(tick = list(format = "%Y", fit = FALSE))
```

### Selecting and deselecting series

By default, clicking on a series in the legend hides it, clicking again
shows it. Series can be hidden when the chart is created with
`bb_data(hide = ...)`: they appear dimmed in the legend, and the user
can display them with a click:

``` r

billboarder(height = "300px") %>%
  bb_linechart(data = equilibre_mensuel[, c("date", "consommation", "production", "pompage", "solde")]) %>%
  bb_data(hide = c("pompage", "solde")) %>%
  bb_x_axis(tick = list(format = "%Y", fit = FALSE))
```

To remove a series from the legend (it can no longer be hidden by the
user), use `bb_legend(hide = "solde")`, and `bb_legend(show = FALSE)`
removes the whole legend.

The behavior of a click on a legend item can be changed with a
JavaScript function, for example to display only the clicked series (and
all series with a double click on it):

``` r

billboarder(height = "300px") %>%
  bb_linechart(data = equilibre_mensuel[, c("date", "consommation", "production", "pompage")]) %>%
  bb_legend(
    item = list(
      onclick = htmlwidgets::JS(
        "function(id) {
          var shown = this.data.shown().map(function(d) { return d.id; });
          if (shown.length === 1 && shown[0] === id) {
            this.show();
          } else {
            this.hide();
            this.show(id);
          }
        }"
      )
    )
  ) %>%
  bb_x_axis(tick = list(format = "%Y", fit = FALSE))
```

In Shiny, series can also be shown or hidden from the server with
[`bb_proxy_show()`](https://dreamrs.github.io/billboarder/reference/bb_proxy_show.md)
and
[`bb_proxy_hide()`](https://dreamrs.github.io/billboarder/reference/bb_proxy_hide.md).

## Zoom

### Mouse wheel

`bb_zoom(enabled = TRUE)` enables zoom with the mouse wheel (or touch
gestures), with `rescale = TRUE` the y-axis is rescaled on the visible
values:

``` r

billboarder(height = "300px") %>%
  bb_linechart(data = equilibre_mensuel[, c("date", "consommation", "production")]) %>%
  bb_zoom(enabled = TRUE, rescale = TRUE) %>%
  bb_x_axis(tick = list(format = "%Y-%m", fit = FALSE))
```

### Selection

With `type = "drag"`, the user selects with the mouse the period to zoom
on, a “Reset zoom” button allows to go back to the initial view:

``` r

billboarder(height = "300px") %>%
  bb_linechart(data = equilibre_mensuel[, c("date", "consommation", "production")]) %>%
  bb_zoom(enabled = TRUE, type = "drag", rescale = TRUE) %>%
  bb_x_axis(tick = list(format = "%Y-%m", fit = FALSE))
```

### Range selector

[`bb_subchart()`](https://dreamrs.github.io/billboarder/reference/bb_subchart.md)
adds a small chart under the main one, on which a period can be selected
(the range selector). The period initially selected is set with
`init = list(range = ...)`:

``` r

billboarder(height = "350px") %>%
  bb_linechart(data = equilibre_mensuel[, c("date", "consommation", "production")]) %>%
  bb_subchart(
    show = TRUE,
    size = list(height = 40),
    showHandle = TRUE,
    init = list(range = as.Date(c("2014-01-01", "2016-12-31")))
  ) %>%
  bb_x_axis(tick = list(format = "%Y-%m", fit = FALSE))
```

In Shiny, when zoom is enabled, the domain of the x-axis after a zoom is
available in `input$<outputId>_zoom` as `Date` or `POSIXct` (unless you
set your own `onzoom` callback).

## Synchronizing charts

### Linked tooltips

Tooltips of several charts can be linked: when hovering one chart, the
tooltip is displayed on all charts with the same name:

``` r

draw_source <- function(var, title) {
  billboarder(height = "200px") %>%
    bb_linechart(data = cdc_prod_filiere[, c("date_heure", var)]) %>%
    bb_x_axis(tick = list(format = "%H:%M", fit = FALSE)) %>%
    bb_legend(show = FALSE) %>%
    bb_y_axis(tick = list(format = suffix("MW"))) %>%
    bb_labs(title = title) %>%
    bb_tooltip(linked = list(name = "production"))
}

draw_source("prod_eolien", "Wind")
```

``` r

draw_source("prod_solaire", "Solar")
```

### Synchronized zoom

There’s no built-in option to synchronize zoom between charts, but it
can be done with JavaScript callbacks: when a chart is zoomed, other
charts of the same group are zoomed on the same period. Here a function
to apply to each chart of a group, charts must have an id (`elementId`):

``` r

bb_sync_zoom <- function(bb, group, ...) {
  ids <- jsonlite::toJSON(group)
  bb %>%
    bb_zoom(
      enabled = TRUE,
      ...,
      # when this chart is zoomed, zoom other charts of the group
      onzoom = htmlwidgets::JS(sprintf(
        "function(domain) {
          if (window.bbSyncingZoom) return; // avoid infinite loop
          window.bbSyncingZoom = true;
          var self = this;
          %s.forEach(function(id) {
            var widget = HTMLWidgets.find('#' + id);
            var chart = widget && widget.getChart();
            if (chart && chart !== self) {
              if (domain) chart.zoom(domain); else chart.unzoom();
            }
          });
          window.bbSyncingZoom = false;
        }", ids
      ))
    ) %>%
    bb_callbacks(
      # "Reset zoom" button doesn't trigger onzoom: unzoom other charts on click
      onafterinit = htmlwidgets::JS(sprintf(
        "function() {
          var self = this;
          this.$.chart.node().addEventListener('click', function(event) {
            if (!event.target.closest('.bb-zoom-reset')) return;
            %s.forEach(function(id) {
              var widget = HTMLWidgets.find('#' + id);
              var chart = widget && widget.getChart();
              if (chart && chart !== self) chart.unzoom();
            });
          });
        }", ids
      ))
    )
}
```

Zoom on one chart (select a period with the mouse), the other one is
zoomed on the same period:

``` r

billboarder(height = "220px", elementId = "zoom-conso") %>%
  bb_linechart(data = equilibre_mensuel[, c("date", "consommation")]) %>%
  bb_x_axis(tick = list(format = "%Y-%m", fit = FALSE)) %>%
  bb_sync_zoom(group = c("zoom-conso", "zoom-solde"), type = "drag")
```

``` r


billboarder(height = "220px", elementId = "zoom-solde") %>%
  bb_linechart(data = equilibre_mensuel[, c("date", "solde")]) %>%
  bb_colors_manual(solde = "#E41A1C") %>%
  bb_x_axis(tick = list(format = "%Y-%m", fit = FALSE)) %>%
  bb_sync_zoom(group = c("zoom-conso", "zoom-solde"), type = "drag")
```

### A range selector for several charts

The same principle allows a range selector to control several charts:
the callback `onbrush` of the subchart zooms the other charts:

``` r

billboarder(height = "220px", elementId = "brush-production") %>%
  bb_linechart(data = equilibre_mensuel[, c("date", "production")]) %>%
  bb_x_axis(tick = list(format = "%Y-%m", fit = FALSE)) %>%
  bb_zoom(enabled = TRUE)
```

``` r


billboarder(height = "280px") %>%
  bb_linechart(data = equilibre_mensuel[, c("date", "consommation")]) %>%
  bb_x_axis(tick = list(format = "%Y-%m", fit = FALSE)) %>%
  bb_subchart(
    show = TRUE,
    size = list(height = 40),
    onbrush = htmlwidgets::JS(
      "function(domain) {
        var widget = HTMLWidgets.find('#brush-production');
        var chart = widget && widget.getChart();
        if (chart) chart.zoom(domain);
      }"
    )
  )
```

## Performance and canvas mode

Each point of a chart is an element of the page (SVG), so charts with
many points take longer to draw. Some tips for large time series:

- **Aggregate the data before** drawing it when possible: a chart is
  rarely wider than 1500 pixels, so 100 000 points won’t all be visible.
  It’s the most efficient solution, the size of the HTML document is
  also reduced.
- Points are hidden by default in
  [`bb_linechart()`](https://dreamrs.github.io/billboarder/reference/bb_linechart.md)
  (`show_point = FALSE`), keep it that way.
- Disable animations with `bb_transition(duration = 0)`.
- Use the canvas mode with `bb_render(mode = "canvas")`: series are
  drawn in a single image instead of one element per point. Tooltip,
  legend and zoom still work.

``` r

n <- 10000
set.seed(42)
big <- data.frame(
  time = as.POSIXct("2024-01-01", tz = "UTC") + seq_len(n) * 60,
  sensor_a = round(cumsum(rnorm(n)), 2),
  sensor_b = round(cumsum(rnorm(n)), 2)
)

billboarder(height = "300px") %>%
  bb_linechart(data = big) %>%
  bb_render(mode = "canvas") %>%
  bb_transition(duration = 0) %>%
  bb_x_axis(tick = list(format = "%d/%m %H:%M", fit = FALSE, count = 6)) %>%
  bb_zoom(enabled = TRUE)
```

As an indication, here are the times to draw two series in a recent
browser (headless Chrome):

| Number of points (per series) |    SVG | Canvas |
|------------------------------:|-------:|-------:|
|                        10 000 | 0.26 s | 0.26 s |
|                       100 000 |  1.5 s |  1.4 s |
|                       500 000 |  7.9 s |  6.5 s |

The canvas mode helps above a few hundred thousand points, but most of
the time is spent processing the data: aggregating it remains the best
solution.

## Annotations

### Vertical and horizontal lines

Lines with a text are added with `lines` in
[`bb_x_grid()`](https://dreamrs.github.io/billboarder/reference/bb_grid.md)
(vertical lines, for events) and
[`bb_y_grid()`](https://dreamrs.github.io/billboarder/reference/bb_grid.md)
(horizontal lines, for thresholds):

``` r

billboarder(height = "300px") %>%
  bb_linechart(data = equilibre_mensuel[, c("date", "consommation")]) %>%
  bb_x_axis(tick = list(format = "%Y", fit = FALSE)) %>%
  bb_x_grid(
    lines = list(
      list(value = "2012-02-01", text = "Cold wave", position = "start")
    )
  ) %>%
  bb_y_grid(
    lines = list(
      list(value = 50000, text = "50 000 GWh", class = "threshold")
    )
  ) %>%
  bb_add_style(
    ".bb-ygrid-line.threshold line" = "stroke: #E41A1C; stroke-dasharray: 4 2;",
    ".bb-ygrid-line.threshold text" = "fill: #E41A1C;"
  )
```

### Periods

A period is highlighted with
[`bb_regions()`](https://dreamrs.github.io/billboarder/reference/bb_regions.md),
with a label and a class to change its style:

``` r

billboarder(height = "300px") %>%
  bb_linechart(data = equilibre_mensuel[, c("date", "solde")]) %>%
  bb_x_axis(tick = list(format = "%Y", fit = FALSE)) %>%
  bb_regions(
    list(
      start = "2016-09-01", end = "2017-03-01",
      class = "outages",
      label = list(text = "Outages", y = 15)
    )
  ) %>%
  bb_add_style(region = list(outages = "fill: #E41A1C;"))
```

### Labels on points

`bb_data(labels = ...)` displays values above points, a JavaScript
function allows to display a label only for some of them, here the
maximum of the series:

``` r

max_conso <- max(equilibre_mensuel$consommation)

billboarder(height = "300px") %>%
  bb_linechart(data = equilibre_mensuel[, c("date", "consommation")]) %>%
  bb_data(
    labels = list(
      format = list(
        consommation = htmlwidgets::JS(sprintf(
          "function(value) { return value === %s ? 'Max: ' + d3.format(',')(value) + ' GWh' : ''; }",
          max_conso
        ))
      )
    )
  ) %>%
  bb_x_axis(tick = list(format = "%Y", fit = FALSE))
```
