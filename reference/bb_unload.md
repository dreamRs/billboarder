# Unload data to the chart with proxy

Mark data to be unloaded at the next update: use it before
[`bb_load`](https://dreamrs.github.io/billboarder/reference/bb_load.md)
or a chart helper
([`bb_barchart`](https://dreamrs.github.io/billboarder/reference/bb_barchart.md),
[`bb_linechart`](https://dreamrs.github.io/billboarder/reference/bb_linechart.md),
...) used with a proxy.

## Usage

``` r
bb_unload(proxy, ids = NULL)
```

## Arguments

- proxy:

  A `billboardProxy` `htmlwidget` object.

- ids:

  Data ids to unload, if `NULL` all data are unloaded.

## Value

A `billboardProxy` `htmlwidget` object.

## Examples

``` r
if (FALSE) { # \dontrun{
# in a Shiny server, replace all data with new ones:
billboarderProxy("mybb") %>%
  bb_unload() %>%
  bb_load(data = new_data)
} # }
```
