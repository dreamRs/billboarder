# Export a Billboard to PNG

Export a Billboard to PNG

## Usage

``` r
bb_export(bb, filename = NULL, download_label = "Export (.png)", ...)
```

## Arguments

- bb:

  A \[billboarder()\] \`htmlwidget\` object or a \[billboarderProxy()\]
  \`htmlwidget\` object.

- filename:

  A string of the filename, excluding extension (will be \`".png"\`). If
  \`NULL\` (default), \`"export-\<date-time\>"\` is used, date and time
  of the export.

- download_label:

  Label to appear on the link to download PNG.

- ...:

  Additional arguments (not used).

## Value

A \`billboard\` \`htmlwidget\` object.

## Note

This function has two uses:

- **in Shiny:** you can export to PNG with an \`observeEvent()\` by
  using \[billboarderProxy()\].

- **in R Markdown and in Shiny:** add a button to download chart as PNG.

## Examples

``` r
# Add a button to download as PNG:

data("equilibre_mensuel")
billboarder() %>%
  bb_linechart(
    data = equilibre_mensuel,
    mapping = bbaes(date, solde),
    type = "spline"
  ) %>%
  bb_x_axis(
    tick = list(format = "%Y-%m", fit = FALSE)
  ) %>%
  bb_export(
    filename = "my-awesome-chart",
    download_label = "Click to download"
  )

  
  

{"x":{"bb_opts":{"interaction":{"inputType":{"touch":false}},"axis":{"x":{"type":"timeseries","tick":{"format":"%Y-%m","fit":false},"localtime":false}},"line":{"classes":["billboarder-line-solde"]},"data":{"x":"date","json":{"date":[1167609600000,1170288000000,1172707200000,1175385600000,1177977600000,1180656000000,1183248000000,1185926400000,1188604800000,1191196800000,1193875200000,1196467200000,1199145600000,1201824000000,1204329600000,1207008000000,1209600000000,1212278400000,1214870400000,1217548800000,1220227200000,1222819200000,1225497600000,1228089600000,1230768000000,1233446400000,1235865600000,1238544000000,1241136000000,1243814400000,1246406400000,1249084800000,1251763200000,1254355200000,1257033600000,1259625600000,1262304000000,1264982400000,1267401600000,1270080000000,1272672000000,1275350400000,1277942400000,1280620800000,1283299200000,1285891200000,1288569600000,1291161600000,1293840000000,1296518400000,1298937600000,1301616000000,1304208000000,1306886400000,1309478400000,1312156800000,1314835200000,1317427200000,1320105600000,1322697600000,1325376000000,1328054400000,1330560000000,1333238400000,1335830400000,1338508800000,1341100800000,1343779200000,1346457600000,1349049600000,1351728000000,1354320000000,1356998400000,1359676800000,1362096000000,1364774400000,1367366400000,1370044800000,1372636800000,1375315200000,1377993600000,1380585600000,1383264000000,1385856000000,1388534400000,1391212800000,1393632000000,1396310400000,1398902400000,1401580800000,1404172800000,1406851200000,1409529600000,1412121600000,1414800000000,1417392000000,1420070400000,1422748800000,1425168000000,1427846400000,1430438400000,1433116800000,1435708800000,1438387200000,1441065600000,1443657600000,1446336000000,1448928000000,1451606400000,1454284800000,1456790400000,1459468800000,1462060800000,1464739200000,1467331200000,1470009600000,1472688000000,1475280000000,1477958400000,1480550400000,1483228800000,1485907200000,1488326400000,1491004800000,1493596800000,1496275200000],"solde":[4798,5102,5560,4610,5634,6739,5756,7089,5283,3924,601,1649,4300,4302,3021,3764,5798,5160,4746,5510,3683,1448,3429,2839,2689,3364,4435,2739,4535,1931,1318,2051,1245,-438,1090,770,-398,1128,2134,2526,2130,5281,4591,5888,3598,553,2293,788,3726,3945,4623,5060,5327,6038,6133,5325,4242,3815,3841,4799,5485,-476,4997,3506,4531,3719,3250,3611,4105,3701,4423,4462,3521,2148,1805,3285,5885,5753,5550,6226,4877,4092,2585,2734,5842,4298,4535,3996,6454,6126,8120,7754,5315,4306,5788,4754,5130,3008,4330,4083,5981,6039,6262,6833,5141,4884,5925,6280,5078,4942,4242,3688,5283,6643,4259,3378,2711,759,629,32,-735,3536,6372,5351,5882,3456]},"types":{"solde":"spline"},"xLocaltime":false},"point":{"show":false},"export":{"filename":"my-awesome-chart","download_label":"Click to download"}},"data":null,"time":{"type":"Date","tz":"UTC"}},"evals":[],"jsHooks":[]}
# In Shiny, you can use proxy:

if (interactive()) {
  library(shiny)
  library(billboarder)

  ui <- fluidPage(
    fluidRow(
      column(
        width = 8, offset = 2,
        tags$h1("Export billboard as PNG via Proxy"),
        billboarderOutput(outputId = "mybb"),
        actionButton(
          inputId = "export",
          label = "Export",
          icon = icon("download")
        )
      )
    )
  )

  server <- function(input, output, session) {

    output$mybb <- renderBillboarder({
      data("prod_par_filiere")
      billboarder() %>%
        bb_barchart(
          data = prod_par_filiere[, c("annee", "prod_hydraulique")],
          color = "#102246"
        ) %>%
        bb_y_grid(show = TRUE)
    })

    observeEvent(input$export, {
      billboarderProxy(shinyId = "mybb") %>%
        bb_export(filename = "my-billboard-chart")
    })

  }

  shinyApp(ui, server)
}
```
