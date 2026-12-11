# Show or hide tooltip with proxy

Show or hide tooltip with proxy

## Usage

``` r
bb_proxy_tooltip(proxy, what = c("show", "hide"), x = NULL, index = NULL, ...)
```

## Arguments

- proxy:

  A `billboardProxy` `htmlwidget` object.

- what:

  `show` or `hide` the legend.

- x:

  x value on which the tooltip must appear.

- index:

  Index on the x-axis on which the tooltip must appear.

- ...:

  Additional arguments passed to method, for example, with an ungrouped
  tooltip (`bb_tooltip(grouped = FALSE)`), the data point to use:
  `data = list(x = 30, id = "serie1", value = 2)`.

## Value

A `billboardProxy` `htmlwidget` object.
