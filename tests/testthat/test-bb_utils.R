
context("bb_utils")

test_that("bb_utils works", {
  
  bb_utils <- c(
    "bb_area", "bb_axis", "bb_bar", "bb_bubble", "bb_color", 
    "bb_colors_manual", "bb_data", "bb_donut", "bb_export", "bb_gauge", 
    "bb_grid", "bb_interaction", "bb_legend", "bb_line", "bb_pie", 
    "bb_point", "bb_radar", "bb_regions", "bb_spline", "bb_subchart", 
    "bb_svg", "bb_title", "bb_tooltip", "bb_transition", "bb_x_axis", 
    "bb_x_grid", "bb_y_axis", "bb_y_grid", "bb_zoom"
  )
  
  for (bb_u in bb_utils) {
    fun <- match.fun(FUN = bb_u)
    bb <- billboarder() %>% 
      fun(arg1 = 1)
    expect_is(bb, "billboarder")
  }
  
})


test_that("bb_data works with mapping", {

  dat <- data.frame(annee = c("2019", "2020", "2021"), prod = c(1, 3, 2))

  bb <- billboarder(data = dat) %>%
    bb_aes(x = annee, y = prod) %>%
    bb_data(type = "bar")
  # x refers to the variable used for x in json
  expect_identical(bb$x$bb_opts$data$x, "annee")
  expect_named(bb$x$bb_opts$data$json, c("annee", "prod"))
  expect_identical(bb$x$bb_opts$data$type, "bar")

  # data passed in ... is not included in options sent to JavaScript
  bb <- billboarder() %>%
    bb_aes(x = annee, y = prod) %>%
    bb_data(data = dat, type = "bar")
  expect_null(bb$x$bb_opts$data$data)
  expect_identical(bb$x$bb_opts$data$x, "annee")

  # with proxy
  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))
  billboarderProxy("mybb", session = session) %>%
    bb_data(data = dat, x = "annee")
  expect_identical(session$lastCustomMessage$type, "update-billboard-data")
  expect_null(session$lastCustomMessage$message$data$data)
  expect_identical(session$lastCustomMessage$message$data$x, "annee")
  expect_named(session$lastCustomMessage$message$data$json, c("annee", "prod"))
})


test_that("bb_export works", {

  # default filename is set in JavaScript, at export time
  bb <- billboarder() %>% bb_export()
  expect_identical(bb$x$bb_opts$export, list(download_label = "Export (.png)"))

  bb <- billboarder() %>% bb_export(filename = "my-chart", download_label = "Download")
  expect_identical(bb$x$bb_opts$export, list(filename = "my-chart", download_label = "Download"))

  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))
  billboarderProxy("mybb", session = session) %>% bb_export(filename = "my-chart")
  expect_identical(session$lastCustomMessage$type, "update-billboard-export")
  expect_identical(session$lastCustomMessage$message$data, list(filename = "my-chart"))

  billboarderProxy("mybb", session = session) %>% bb_export()
  expect_length(session$lastCustomMessage$message$data, 0)
})
