
context("billboarder-shiny")

test_that("billboarderProxy works", {
  
  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))
  
  proxy <- billboarderProxy("mybb", session = session)
  
  expect_is(proxy, "billboarder_Proxy")
  
})


test_that("billboarder-shiny works", {
  
  server <- renderBillboarder(billboarder())
  ui <- billboarderOutput(outputId = "bb")

  expect_is(ui, "shiny.tag.list")
  expect_true(length(htmltools::findDependencies(ui)) >= 2)
  expect_is(server, "function")
  
})



test_that("do not use with billboarder()", {
  
  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))
  
  expect_error(billboarder() %>% bb_proxy_axis_labels())
  expect_error(billboarder() %>% bb_proxy_xs("a"))
  
})





test_that("bb_load works", {
  
  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))
  
  dat <- data.frame(
    labels = c("A", "B", "C"), 
    values = c(1, 2, 3),
    groups = c("a", "a", "b")
  )
  
  proxy <- billboarderProxy("mybb", session = session) %>% 
    bb_load(data = dat)
  
  expect_is(proxy, "billboarder_Proxy")
  expect_identical(session$lastCustomMessage$type, "update-billboard-load")

})


test_that("bb_unload works", {
  
  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))

  
  proxy <- billboarderProxy("mybb", session = session) %>% 
    bb_unload()
  
  expect_is(proxy, "billboarder_Proxy")
  expect_true(proxy$unload)
  
  
  proxy <- billboarderProxy("mybb", session = session) %>% 
    bb_unload(ids = "A")
  
  expect_is(proxy, "billboarder_Proxy")
  expect_identical(proxy$unload, "A")

  # bb_load() uses ids set with bb_unload()
  dat <- data.frame(A = 1:3, B = 4:6)
  billboarderProxy("mybb", session = session) %>%
    bb_unload(ids = "A") %>%
    bb_load(data = dat)
  expect_identical(session$lastCustomMessage$type, "update-billboard-load")
  expect_identical(session$lastCustomMessage$message$data$unload, list("A"))

  billboarderProxy("mybb", session = session) %>%
    bb_unload() %>%
    bb_load(data = dat)
  expect_true(session$lastCustomMessage$message$data$unload)

  # explicit unload argument takes precedence
  billboarderProxy("mybb", session = session) %>%
    bb_unload() %>%
    bb_load(data = dat, unload = "B")
  expect_identical(session$lastCustomMessage$message$data$unload, list("B"))

  # no unload by default
  billboarderProxy("mybb", session = session) %>%
    bb_load(data = dat)
  expect_null(session$lastCustomMessage$message$data$unload)
})



test_that("bb_proxy_focus works", {
  
  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))
  
  proxy <- billboarderProxy("mybb", session = session) %>% 
    bb_proxy_focus()
  
  expect_is(proxy, "billboarder_Proxy")
  expect_identical(session$lastCustomMessage$type, "update-billboard-focus")
})



test_that("bb_proxy_defocus works", {
  
  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))
  
  proxy <- billboarderProxy("mybb", session = session) %>% 
    bb_proxy_defocus()
  
  expect_is(proxy, "billboarder_Proxy")
  expect_identical(session$lastCustomMessage$type, "update-billboard-defocus")
})



test_that("bb_proxy_axis_labels works", {
  
  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))
  
  proxy <- billboarderProxy("mybb", session = session) %>% 
    bb_proxy_axis_labels(x = "xlab", y = "ylab")
  
  expect_is(proxy, "billboarder_Proxy")
  expect_identical(session$lastCustomMessage$type, "update-billboard-axis_labels")
})



test_that("bb_proxy_xs works", {
  
  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))
  
  proxy <- billboarderProxy("mybb", session = session) %>% 
    bb_proxy_xs(xs = list(a = c(1, 2, 3), b = 4))
  
  expect_is(proxy, "billboarder_Proxy")
  expect_identical(session$lastCustomMessage$type, "update-billboard-xs")
  # data must be the named list itself (a JSON object), not wrapped in an unnamed list
  expect_identical(
    session$lastCustomMessage$message$data,
    list(a = list(1, 2, 3), b = list(4))
  )
  # length-1 vectors are serialized as arrays
  expect_identical(
    as.character(jsonlite::toJSON(session$lastCustomMessage$message$data, auto_unbox = TRUE)),
    '{"a":[1,2,3],"b":[4]}'
  )

  # named vector is accepted
  billboarderProxy("mybb", session = session) %>%
    bb_proxy_xs(xs = c(a = 1))
  expect_identical(session$lastCustomMessage$message$data, list(a = list(1)))

  # unnamed xs is an error
  expect_error(
    billboarderProxy("mybb", session = session) %>% bb_proxy_xs(xs = letters),
    "named list"
  )
})




test_that("bb_proxy_groups works", {
  
  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))
  
  proxy <- billboarderProxy("mybb", session = session) %>% 
    bb_proxy_groups("x")
  
  expect_is(proxy, "billboarder_Proxy")
  expect_identical(session$lastCustomMessage$type, "update-billboard-groups")
})



test_that("bb_proxy_hide works", {
  
  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))
  
  proxy <- billboarderProxy("mybb", session = session) %>% 
    bb_proxy_hide(targetIdsValue = "x")
  
  expect_is(proxy, "billboarder_Proxy")
  expect_identical(session$lastCustomMessage$type, "update-billboard-hide")
})


test_that("bb_proxy_show works", {
  
  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))
  
  proxy <- billboarderProxy("mybb", session = session) %>% 
    bb_proxy_show(targetIdsValue = "x")
  
  expect_is(proxy, "billboarder_Proxy")
  expect_identical(session$lastCustomMessage$type, "update-billboard-show")
})



test_that("bb_proxy_legend works", {
  
  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))
  
  proxy <- billboarderProxy("mybb", session = session) %>% 
    bb_proxy_legend(targetIds = "x")
  
  expect_is(proxy, "billboarder_Proxy")
  expect_identical(session$lastCustomMessage$type, "update-billboard-legend-show")
  
  proxy <- billboarderProxy("mybb", session = session) %>% 
    bb_proxy_legend(targetIds = "x", what = "hide")
  
  expect_is(proxy, "billboarder_Proxy")
  expect_identical(session$lastCustomMessage$type, "update-billboard-legend-hide")
})



test_that("bb_proxy_tooltip works", {
  
  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))
  
  proxy <- billboarderProxy("mybb", session = session) %>% 
    bb_proxy_tooltip(x = 5)
  
  expect_is(proxy, "billboarder_Proxy")
  expect_identical(session$lastCustomMessage$type, "update-billboard-tooltip-show")
  # x and index are not wrapped in 'data'
  expect_identical(session$lastCustomMessage$message$data, list(x = 5))

  billboarderProxy("mybb", session = session) %>%
    bb_proxy_tooltip(index = 2)
  expect_identical(session$lastCustomMessage$message$data, list(index = 2))

  billboarderProxy("mybb", session = session) %>%
    bb_proxy_tooltip(data = list(x = 30, id = "a", value = 2))
  expect_identical(
    session$lastCustomMessage$message$data,
    list(data = list(x = 30, id = "a", value = 2))
  )
  
  proxy <- billboarderProxy("mybb", session = session) %>% 
    bb_proxy_tooltip(x = 5, what = "hide")
  
  expect_is(proxy, "billboarder_Proxy")
  expect_identical(session$lastCustomMessage$type, "update-billboard-tooltip-hide")
})




test_that("bb_proxy_data_names works", {
  
  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))
  
  proxy <- billboarderProxy("mybb", session = session) %>% 
    bb_proxy_data_names(old = "x", new = "a")
  
  expect_is(proxy, "billboarder_Proxy")
  expect_identical(session$lastCustomMessage$type, "update-billboard-data-names")
})




test_that("bb_proxy_data_colors works", {
  
  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))
  
  proxy <- billboarderProxy("mybb", session = session) %>% 
    bb_proxy_data_colors(names = "x", colors = "firebrick")
  
  expect_is(proxy, "billboarder_Proxy")
  expect_identical(session$lastCustomMessage$type, "update-billboard-data-colors")
})



test_that("bb_proxy_flow works", {
  
  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))
  
  proxy <- billboarderProxy("mybb", session = session) %>% 
    bb_proxy_flow(json = list(
      x = list(format(Sys.time())),
      y = list(round(rnorm(1) * 10))
    ), data = list(x = "x"))
  
  expect_is(proxy, "billboarder_Proxy")
  expect_identical(session$lastCustomMessage$type, "update-billboard-flow")
})


test_that("bb_proxy_transform returns the proxy", {

  session <- as.environment(list(ns = identity, sendCustomMessage = function(type, message) NULL))
  proxy <- billboarderProxy("mybb", session = session)
  expect_warning(res <- bb_proxy_transform(proxy, type = "line"), "deprecated")
  expect_identical(res, proxy)
})


test_that("bb_regions works with proxy", {

  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))
  proxy <- billboarderProxy("mybb", session = session)

  bb_regions(proxy, list(start = 1, end = 3, class = "foo"))
  expect_identical(session$lastCustomMessage$type, "update-billboard-regions")
  expect_identical(
    session$lastCustomMessage$message,
    list(id = "mybb", data = list(list(start = 1, end = 3, class = "foo")))
  )

  # handler with the same name exists in JavaScript
  js <- readLines(system.file("htmlwidgets/billboarder.js", package = "billboarder"))
  expect_true(any(grepl('"update-billboard-regions"', js, fixed = TRUE)))
})


test_that("bb_proxy_config works", {

  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))
  proxy <- billboarderProxy("mybb", session = session)

  bb_proxy_config(
    proxy,
    "axis.y.max" = 10,
    axis = list(x = list(min = as.POSIXct("2024-06-01 06:00", tz = "Europe/Paris"))),
    tooltip = list(format = list(value = htmlwidgets::JS("v => v + '%'"))),
    redraw = FALSE
  )
  msg <- session$lastCustomMessage
  expect_identical(msg$type, "update-billboard-config")
  expect_identical(msg$message$data$options[["axis.y.max"]], 10)
  expect_identical(
    msg$message$data$options$axis$x$min,
    clock_ms(as.POSIXct("2024-06-01 06:00", tz = "UTC"))
  )
  expect_identical(msg$message$data$evals, list(list("tooltip", "format", "value")))
  expect_false(msg$message$data$redraw)

  expect_error(bb_proxy_config(proxy))
  expect_error(bb_proxy_config(proxy, 10))
  expect_error(bb_proxy_config(billboarder(), "axis.y.max" = 10))

  js <- readLines(system.file("htmlwidgets/billboarder.js", package = "billboarder"))
  expect_true(any(grepl('"update-billboard-config"', js, fixed = TRUE)))
})

test_that("js_paths works", {
  expect_identical(js_paths(list(a = 1, b = "x")), list())
  expect_identical(
    js_paths(list(a = htmlwidgets::JS("f"), b = list(list(c = htmlwidgets::JS("g"))))),
    list(list("a"), list("b", "0", "c"))
  )
})

test_that("bb_proxy_zoom works", {

  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))
  proxy <- billboarderProxy("mybb", session = session)

  bb_proxy_zoom(proxy, as.Date(c("2024-01-01", "2024-01-31")))
  msg <- session$lastCustomMessage
  expect_identical(msg$type, "update-billboard-zoom")
  expect_identical(msg$message$data$domain, as.list(clock_ms(as.Date(c("2024-01-01", "2024-01-31")))))

  bb_proxy_zoom(proxy, c("Mar", "Jun"))
  expect_identical(session$lastCustomMessage$message$data$domain, list("Mar", "Jun"))

  bb_proxy_zoom(proxy, c(2, 5))
  expect_identical(session$lastCustomMessage$message$data$domain, list(2, 5))

  bb_proxy_zoom(proxy)
  expect_null(session$lastCustomMessage$message$data$domain)

  expect_error(bb_proxy_zoom(proxy, 1:3))
  expect_error(bb_proxy_zoom(proxy, list(1, 2)))

  js <- readLines(system.file("htmlwidgets/billboarder.js", package = "billboarder"))
  expect_true(any(grepl('"update-billboard-zoom"', js, fixed = TRUE)))
})
