# Changelog

## billboarder 0.5.3 (dev)

- Update of the billboard.js library to 4.1.5 (see
  <https://github.com/naver/billboard.js/releases>).
- Fix
  [`bb_proxy_xs()`](https://dreamrs.github.io/billboarder/reference/bb_proxy_xs.md):
  x values were sent wrapped in an unnamed list, so the chart was never
  updated. `xs` must now be a named list (or named vector), an error is
  raised otherwise.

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
  note](https://netil.medium.com/billboard-js-3-7-release-new-treemap-type-support-de9c8e887de1)

## billboarder 0.4.0

CRAN release: 2023-01-08

- Update of the billboard.js library to 3.6.3, see the [release
  note](https://netil.medium.com/billboard-js-3-6-release-official-react-wrapper-new-enhancements-2dbf1ffc4d1c)
- Update of the billboard.js library to 3.5.1, see the [release
  note](https://netil.medium.com/billboard-js-3-5-release-new-boost-options-7c951e576076)
- Update of the billboard.js library to 3.4.0, see the [release
  note](https://netil.medium.com/billboard-js-3-4-release-new-polar-chart-83d604c8706c)
- Update of the billboard.js library to 3.2.0, see the [release
  note](https://netil.medium.com/billboard-js-3-2-release-sparkline-tableview-plugins-more-32217ddc869a)
- Update of the billboard.js library to 3.1.1, see the [release
  note](https://netil.medium.com/billboard-js-3-1-release-subchart-data-loading-enhancements-e98be5eebdcb)
- Fixed bug with export outside shiny.
- Fixed a bug in
  [`bb_scatterplot()`](https://dreamrs.github.io/billboarder/reference/bb_scatterplot.md)
  when groups have length one.

## billboarder 0.3.1

CRAN release: 2021-03-27

- Update of the billboard.js library to 3.0.1, see the [release
  note](https://netil.medium.com/billboard-js-3-0-release-d3-js-v6-support-new-candlestick-type-9bd74af6a753)

## billboarder 0.3.0

CRAN release: 2021-02-11

- Update of the billboard.js library to 2.2.2, see the [release
  note](https://netil.medium.com/billboard-js-2-2-0-release-gauge-enhancements-pie-outerradius-more-407118914fbc)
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
  note](https://netil.medium.com/billboard-js-692f4db55b0b).
- [`bb_labs()`](https://dreamrs.github.io/billboarder/reference/bb_labs.md)
  lower part of caption was cut and added argument `caption_href` to add
  a link.

## billboarder 0.2.8

CRAN release: 2020-01-09

- Update of the billboard.js library to 1.11.1, see the [release
  note](https://netil.medium.com/billboard-js-1-11-0-release-lazy-render-new-textoverlap-plugin-more-831e33efcbe5).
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
  note](https://netil.medium.com/billboard-js-1-10-release-bubble-dimension-axis-culling-more-132d343a46cc)
- Upgrade billboard library to 1.9.0, see the [release
  note](https://netil.medium.com/billboard-js-1-9-release-introducing-plugins-more-636ada3a7881)

### Breaking changes

- Bubbles (when using `size` aesthetic in `bb_scatterplot`) are now
  computed in JavaScript, argument `range` is deprecated.

## billboarder 0.2.6

CRAN release: 2019-05-07

- Upgrade billboard library to 1.8.0 (color on over, linear gradient for
  area charts, multiline text labels, bar width), see the [release
  note](https://netil.medium.com/billboard-js-1-8-0-released-today-3ed432f2d9d4)
- New function *bauge* : a gauge that automatically updates itself in
  Shiny apps.

## billboarder 0.2.5

CRAN release: 2019-01-03

- Upgrade billboard library to 1.7.0 (new theme, multiple axes,
  normalized staking data), see the [release
  note](https://netil.medium.com/billboard-js-1-7-0-release-4944a2eb59fe)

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
