# Changelog

## billboarder 0.6.0.9000

- New function
  [`bb_proxy_config()`](https://dreamrs.github.io/billboarder/reference/bb_proxy_config.md)
  to update options of a chart in Shiny (e.g. axis range, ticks format,
  data labels).
- New function
  [`bb_proxy_zoom()`](https://dreamrs.github.io/billboarder/reference/bb_proxy_zoom.md)
  to zoom on a chart in Shiny (or reset zoom), works with zoom enabled
  or a subchart.
- Fix
  [`bb_regions()`](https://dreamrs.github.io/billboarder/reference/bb_regions.md)
  with a proxy: regions were not updated (the message was not received
  in JavaScript).

## billboarder 0.6.0

CRAN release: 2026-12-13

#### Breaking changes

- billboarder now requires R \>= 4.1.0.
- Dates and times are now handled in UTC: charts display dates as in R,
  whatever the time zone of the browser. In JavaScript functions
  receiving dates (e.g. to format ticks or tooltip), use UTC methods
  (`getUTCHours()`, `getUTCMonth()`, …).
- Shiny inputs: unselecting a point now updates
  `input$<outputId>_unselected` (previously `_selected`),
  `input$<outputId>_click` is triggered at each click, and for time
  series `x` values and zoom domain are now `Date` or `POSIXct`
  (previously character strings). Available inputs are documented in
  [`?billboarderOutput`](https://dreamrs.github.io/billboarder/reference/billboarder-shiny.md).
- [`bb_proxy_xs()`](https://dreamrs.github.io/billboarder/reference/bb_proxy_xs.md):
  `xs` must now be a named list.

#### New features

- Update of billboard.js to 4.1.5 and d3-format to 3.1.3.
- New function
  [`set_d3_locale()`](https://dreamrs.github.io/billboarder/reference/set_d3_locale.md)
  to set the locale used by `d3.format()`,
  e.g. `set_d3_locale("fr-FR")`.
- New themes `"minimal"` and `"light"`, inspired by ggplot2: use
  `set_theme("minimal")` or `set_theme("light")`.
- `Date` and `POSIXct` can be used in options,
  e.g. `bb_x_grid(lines = )`,
  [`bb_regions()`](https://dreamrs.github.io/billboarder/reference/bb_regions.md)
  or `bb_subchart(init = list(range = ))`, and large time series are
  faster to draw.
- Proxy updates sent before a chart is rendered (e.g. in a hidden tab)
  are now applied once the chart is rendered.
- [`bauge()`](https://dreamrs.github.io/billboarder/reference/bauge.md)
  now fits its container when resized, and all its options can be
  updated in Shiny.
- New article “Time series” on the website. Vignettes “Introduction”,
  “Mapping” and “Options” are now articles on the website
  (<https://dreamrs.github.io/billboarder/>).

#### Bug fixes

- Proxy: fixed
  [`bb_proxy_xs()`](https://dreamrs.github.io/billboarder/reference/bb_proxy_xs.md),
  [`bb_proxy_tooltip()`](https://dreamrs.github.io/billboarder/reference/bb_proxy_tooltip.md),
  [`bb_load()`](https://dreamrs.github.io/billboarder/reference/bb_load.md)
  with
  [`bb_unload()`](https://dreamrs.github.io/billboarder/reference/bb_unload.md),
  [`bb_categories()`](https://dreamrs.github.io/billboarder/reference/bb_categories.md)
  with a single category,
  [`bb_barchart()`](https://dreamrs.github.io/billboarder/reference/bb_barchart.md)
  with
  [`bb_unload()`](https://dreamrs.github.io/billboarder/reference/bb_unload.md),
  [`bb_histogram()`](https://dreamrs.github.io/billboarder/reference/bb_histogram.md),
  and series types in
  [`bb_linechart()`](https://dreamrs.github.io/billboarder/reference/bb_linechart.md)
  /
  [`bb_lollipop()`](https://dreamrs.github.io/billboarder/reference/bb_lollipop.md).
- [`bb_add_style()`](https://dreamrs.github.io/billboarder/reference/bb_add_style.md):
  styles of several regions or grid lines now only apply to their chart,
  and styles are removed with the chart.
- [`bb_scatterplot()`](https://dreamrs.github.io/billboarder/reference/bb_scatterplot.md):
  fixed bubble charts without group.
- [`bb_data()`](https://dreamrs.github.io/billboarder/reference/bb_data.md)
  used after
  [`bb_aes()`](https://dreamrs.github.io/billboarder/reference/billboard-aes.md)
  now references the right x variable.
- [`bb_bar_color_manual()`](https://dreamrs.github.io/billboarder/reference/bb_bar_color_manual.md):
  categories containing a quote now work.
- [`bb_export()`](https://dreamrs.github.io/billboarder/reference/bb_export.md):
  the PNG is generated when the link is clicked, and the default
  filename is valid on Windows.
- Empty charts: “No data” text is styled correctly, and option
  `bb.empty.text` is taken into account.
- [`bb_callbacks()`](https://dreamrs.github.io/billboarder/reference/bb_callbacks.md)
  now raises an error when used with a proxy.

## billboarder 0.5.2

CRAN release: 2026-09-23

- Update of the billboard.js library to 4.1.0 (see
  <https://github.com/naver/billboard.js/releases>).
- Since v4.0.0 of billboard.js a canvas mode is availlable to render
  charts with `bb_render(mode = "canvas")`.

## billboarder 0.5.1

CRAN release: 2026-01-29

- Update of the billboard.js library to 3.18.0 (see
  <https://github.com/naver/billboard.js/releases>).

## billboarder 0.5.0

CRAN release: 2024-09-09

- Update of the billboard.js library to 3.13.0 (see
  <https://github.com/naver/billboard.js/releases>).
- [`set_theme()`](https://dreamrs.github.io/billboarder/reference/billboard-theme.md)
  : new theme modern available.

## billboarder 0.4.1

CRAN release: 2023-09-29

- New function
  [`bb_treemapchart()`](https://dreamrs.github.io/billboarder/reference/bb_treemapchart.md)
  to draw treemap.
- Update of the billboard.js library to 3.9.4.
- Update of the billboard.js library to 3.7.4, see the [release
  notes](https://github.com/naver/billboard.js/releases)

## billboarder 0.4.0

CRAN release: 2023-01-08

- Update of the billboard.js library to 3.6.3, see the [release
  notes](https://github.com/naver/billboard.js/releases)
- Update of the billboard.js library to 3.5.1, see the [release
  notes](https://github.com/naver/billboard.js/releases)
- Update of the billboard.js library to 3.4.0, see the [release
  notes](https://github.com/naver/billboard.js/releases)
- Update of the billboard.js library to 3.2.0, see the [release
  notes](https://github.com/naver/billboard.js/releases)
- Update of the billboard.js library to 3.1.1, see the [release
  notes](https://github.com/naver/billboard.js/releases)
- Fixed bug with export outside shiny.
- Fixed a bug in
  [`bb_scatterplot()`](https://dreamrs.github.io/billboarder/reference/bb_scatterplot.md)
  when groups have length one.

## billboarder 0.3.1

CRAN release: 2021-03-27

- Update of the billboard.js library to 3.0.1, see the [release
  notes](https://github.com/naver/billboard.js/releases)

## billboarder 0.3.0

CRAN release: 2021-02-11

- Update of the billboard.js library to 2.2.2, see the [release
  notes](https://github.com/naver/billboard.js/releases)
- New theme available: datalab.
- New function
  [`set_color_palette()`](https://dreamrs.github.io/billboarder/reference/billboard-theme.md)
  to define default colors used in charts.
- It’s now possible to use
  [`aes()`](https://dreamrs.github.io/billboarder/reference/billboarder-exports.md)
  directly to define mapping of aesthetics.
- Deprecated
  [`bb_proxy_transform()`](https://dreamrs.github.io/billboarder/reference/bb_proxy_transform.md).

## billboarder 0.2.9

- Update of the billboard.js library to 1.12.8, see the [release
  notes](https://github.com/naver/billboard.js/releases).
- [`bb_labs()`](https://dreamrs.github.io/billboarder/reference/bb_labs.md)
  lower part of caption was cut and added argument `caption_href` to add
  a link.

## billboarder 0.2.8

CRAN release: 2020-01-09

- Update of the billboard.js library to 1.11.1, see the [release
  notes](https://github.com/naver/billboard.js/releases).
- [`bb_export()`](https://dreamrs.github.io/billboarder/reference/bb_export.md)
  : new function to export chart to PNG in Shiny applications with proxy
  or by adding a “download” button on the chart.
- [`bb_linechart()`](https://dreamrs.github.io/billboarder/reference/bb_linechart.md)
  have two new arguments: `dasharray` (use dash in lines) and `width` to
  control lines size.
- New vignette to describe lines options, use
  `vignette("lines-options", package = "billboarder")` to display it.

## billboarder 0.2.7

CRAN release: 2019-08-21

- Upgrade billboard library to 1.10.0, see the [release
  notes](https://github.com/naver/billboard.js/releases)
- Upgrade billboard library to 1.9.0, see the [release
  notes](https://github.com/naver/billboard.js/releases)

### Breaking changes

- Bubbles (when using `size` aesthetic in `bb_scatterplot`) are now
  computed in JavaScript, argument `range` is deprecated.

## billboarder 0.2.6

CRAN release: 2019-05-07

- Upgrade billboard library to 1.8.0 (color on over, linear gradient for
  area charts, multiline text labels, bar width), see the [release
  notes](https://github.com/naver/billboard.js/releases)
- New function *bauge* : a gauge that automatically updates itself in
  Shiny apps.

## billboarder 0.2.5

CRAN release: 2019-01-03

- Upgrade billboard library to 1.7.0 (new theme, multiple axes,
  normalized staking data), see the [release
  notes](https://github.com/naver/billboard.js/releases)

## billboarder 0.2.4

CRAN release: 2018-10-08

- Upgrade billboard library to 1.6.2
- New function `set_theme` to choose global theme for charts.

## billboarder 0.2.3

CRAN release: 2018-08-07

- Upgrade billboard library to 1.5.1
- Support for radar chart: `bb_radarchart`.
- Linked tooltip, see [this
  Gist](https://gist.github.com/pvictor/49fdb05d362acca8d6b94d69345a5046)
  for a demo.

## billboarder 0.2.2

CRAN release: 2018-05-29

- Upgrade billboard library to 1.4.1
- Support for `area-line-range` and `area-spline-range` in
  `bb_linechart`

## billboarder 0.2.1

CRAN release: 2018-01-28

- Upgrade billboard library to 1.2.0, and D3V4 to 4.12.2
- New proxy methods : `bb_proxy_data_colors` and `bb_proxy_data_names`.
- New aesthetic for scatterplots : `size`, to make bubble clouds.

## billboarder 0.1.0

CRAN release: 2017-10-20

- New charts type : lollipop, histogram and density plot.
- More methods for proxy and more examples, see `proxy_example` for more
  details.
- Upgrade to billboard.js 1.1.1.
- New functions `bbaes` and `bb_aes` to map data on chart, see the
  corresponding vignette.
