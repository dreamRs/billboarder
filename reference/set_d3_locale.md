# Set locale for numbers formatted with d3.js

Set the locale used by `d3.format()` and `d3.formatPrefix()` in
JavaScript functions used to format numbers (axis ticks, tooltip,
labels, ...), for example to use a comma as decimal mark and a space as
thousands separator.

## Usage

``` r
set_d3_locale(locale = NULL)

d3_locales()
```

## Arguments

- locale:

  Code of the locale, e.g. `"fr-FR"`, see `d3_locales()` for available
  locales, or `NULL` to use the default one (`"en-US"`).

## Value

`set_d3_locale()` returns the previous value of the option invisibly,
`d3_locales()` a character vector of available locales.

## Note

As with
[`set_theme`](https://dreamrs.github.io/billboarder/reference/billboard-theme.md),
the locale applies to all charts of a page (Shiny application or
Markdown document), and must be set before charts are created. It's only
used by `d3.format()` in your own JavaScript functions, default
formatting of billboard.js is not affected.

## Examples

``` r
library("billboarder")
set_d3_locale("fr-FR")

billboarder() %>%
  bb_barchart(data = data.frame(x = c("A", "B"), y = c(1234.5, 5678.9))) %>%
  bb_y_axis(tick = list(format = htmlwidgets::JS("d3.format(',.1f')")))

  
  

{"x":{"bb_opts":{"interaction":{"inputType":{"touch":false}},"data":{"x":"bb-x","json":{"bb-x":["A","B"],"y":[1234.5,5678.9]},"type":"bar"},"bar":[],"axis":{"x":{"type":"category"},"rotated":false,"y":{"tick":{"format":"d3.format(',.1f')"}}}},"data":null},"evals":["bb_opts.axis.y.tick.format"],"jsHooks":[]}
# back to default locale
set_d3_locale(NULL)

# available locales
d3_locales()
#>  [1] "ar-001" "ar-AE"  "ar-BH"  "ar-DJ"  "ar-DZ"  "ar-EG"  "ar-EH"  "ar-ER" 
#>  [9] "ar-IL"  "ar-IQ"  "ar-JO"  "ar-KM"  "ar-KW"  "ar-LB"  "ar-LY"  "ar-MA" 
#> [17] "ar-MR"  "ar-OM"  "ar-PS"  "ar-QA"  "ar-SA"  "ar-SD"  "ar-SO"  "ar-SS" 
#> [25] "ar-SY"  "ar-TD"  "ar-TN"  "ar-YE"  "ca-ES"  "cs-CZ"  "da-DK"  "de-CH" 
#> [33] "de-DE"  "en-CA"  "en-GB"  "en-IE"  "en-IN"  "en-US"  "es-BO"  "es-ES" 
#> [41] "es-MX"  "fi-FI"  "fr-CA"  "fr-FR"  "he-IL"  "hu-HU"  "it-IT"  "ja-JP" 
#> [49] "ko-KR"  "mk-MK"  "nl-NL"  "pl-PL"  "pt-BR"  "pt-PT"  "ru-RU"  "sl-SI" 
#> [57] "sv-SE"  "uk-UA"  "zh-CN" 
```
