# Update chart type with proxy

Deprecated: this function has no effect since version 0.3.0
(billboard.js doesn't provide this feature). To change the type of
series, load the data again with `types`, e.g.
`bb_load(proxy, data = data, types = list(serie1 = "spline"))`.

## Usage

``` r
bb_proxy_transform(proxy, type, targetIds = NULL)
```

## Arguments

- proxy:

  A `billboardProxy` `htmlwidget` object.

- type:

  Specify the type to be transformed.

- targetIds:

  Specify targets to be transformed. If not given, all targets will be
  the candidate.

## Value

The `billboardProxy` `htmlwidget` object, unchanged.
