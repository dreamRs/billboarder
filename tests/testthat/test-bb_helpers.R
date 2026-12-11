
context("bb_helpers")

test_that("bb_barchart works", {
  
  dat <- data.frame(
    labels = c("A", "B", "C"), 
    values = c(1, 2, 3),
    groups = c("a", "a", "b")
  )
  
  bb <- billboarder(data = dat) %>% 
    bb_barchart(mapping = bbaes(labels, values))
  
  expect_is(bb, "billboarder")
  expect_identical(bb$x$bb_opts$data$type, "bar")
  
  bb <- billboarder(data = dat) %>% 
    bb_barchart(mapping = bbaes(labels, values, fill = groups))
  
  expect_is(bb, "billboarder")
  expect_identical(bb$x$bb_opts$data$type, "bar")
  
})




test_that("bb_bar_color_manual works", {
  
  dat <- data.frame(
    labels = c("A", "B", "C"), 
    values = c(1, 2, 3),
    groups = c("a", "a", "b")
  )
  
  bb <- billboarder(data = dat) %>% 
    bb_barchart(mapping = bbaes(labels, values)) %>% 
    bb_bar_color_manual(values = list(
      A = "firebrick",
      B = "forestgreen",
      C = "steelblue"
    ))
  
  expect_is(bb, "billboarder")
  expect_is(bb$x$bb_opts$data$color, "JS_EVAL")

  # names with quotes are escaped (serialized as JSON)
  dat <- data.frame(labels = c("l'eau", "le \"gaz\""), values = c(1, 2))
  bb <- billboarder() %>%
    bb_barchart(data = dat) %>%
    bb_bar_color_manual(values = c("l'eau" = "steelblue", "le \"gaz\"" = "firebrick"))
  colorjs <- as.character(bb$x$bb_opts$data$color)
  expect_true(grepl('var colors = {"l\'eau":"steelblue","le \\"gaz\\"":"firebrick"};', colorjs, fixed = TRUE))
})



test_that("bb_categories works", {
  
  dat <- data.frame(
    labels = c("A", "B", "C"), 
    values = c(1, 2, 3),
    groups = c("a", "a", "b")
  )
  
  bb <- billboarder() %>% 
    bb_categories(categories = c("A", "B"))
  
  expect_is(bb, "billboarder")
  expect_identical(bb$x$bb_opts$axis$x$type, "category")
  expect_identical(bb$x$bb_opts$axis$x$categories, c("A", "B"))
  
})



test_that("bb_scatterplot works", {
  
  dat <- data.frame(
    x = 1:10,
    y = 1:10,
    z = 1:10,
    groups = rep(c("A", "B"), each = 5)
  )
  
  bb <- billboarder(data = dat) %>% 
    bb_scatterplot(mapping = bbaes(x, y))
  
  expect_is(bb, "billboarder")
  expect_identical(bb$x$bb_opts$data$type, "scatter")
  
  bb <- billboarder(data = dat) %>% 
    bb_scatterplot(mapping = bbaes(x, y, size = z))
  
  expect_is(bb, "billboarder")
  expect_identical(bb$x$bb_opts$data$type, "bubble")
  
  bb <- billboarder(data = dat) %>% 
    bb_scatterplot(mapping = bbaes(x, y, group = groups))
  
  expect_is(bb, "billboarder")
  expect_identical(bb$x$bb_opts$data$type, "scatter")
  
  
  bb <- billboarder(data = dat) %>% 
    bb_scatterplot(mapping = bbaes(x, y, group = groups, size = z))
  
  expect_is(bb, "billboarder")
  expect_identical(bb$x$bb_opts$data$type, "bubble")

  # bubble without group, y variable not named "y"
  bb <- billboarder() %>%
    bb_scatterplot(data = iris, x = "Sepal.Length", y = "Sepal.Width", z = "Petal.Length")
  json <- bb$x$bb_opts$data$json
  expect_named(json, c("Sepal.Length", "Sepal.Width"))
  expect_identical(json$Sepal.Width[[1]], list(y = 3.5, z = 1.4))

  bb <- billboarder() %>%
    bb_scatterplot(data = iris, mapping = bbaes(Sepal.Length, Sepal.Width, size = Petal.Length))
  json <- bb$x$bb_opts$data$json
  expect_named(json, c("Sepal.Length", "Sepal.Width"))
  expect_identical(json$Sepal.Width[[1]], list(y = 3.5, z = 1.4))
})



test_that("bb_gaugechart works", {

  bb <- billboarder() %>% 
    bb_gaugechart(value = 50)
  
  expect_is(bb, "billboarder")
  expect_identical(bb$x$bb_opts$data$type, "gauge")
  
})





test_that("bb_piechart works", {
  
  dat <- data.frame(
    labels = c("A", "B", "C"), 
    values = c(1, 2, 3),
    groups = c("a", "a", "b")
  )
  
  bb <- billboarder(data = dat) %>% 
    bb_piechart(mapping = bbaes(labels, values))
  
  expect_is(bb, "billboarder")
  expect_identical(bb$x$bb_opts$data$type, "pie")
  
})



test_that("bb_donutchart works", {
  
  dat <- data.frame(
    labels = c("A", "B", "C"), 
    values = c(1, 2, 3),
    groups = c("a", "a", "b")
  )
  
  bb <- billboarder(data = dat) %>% 
    bb_donutchart(mapping = bbaes(labels, values))
  
  expect_is(bb, "billboarder")
  expect_identical(bb$x$bb_opts$data$type, "donut")
  
  bb <- billboarder() %>% 
    bb_donutchart(data = dat)
  
  expect_is(bb, "billboarder")
  expect_identical(bb$x$bb_opts$data$type, "donut")
  
})




test_that("bb_linechart works", {
  
  dat <- data.frame(
    index = seq_len(100),
    Sine = sin(1:100/10),
    Cosine = 0.5 * cos(1:100/10),
    Sine2 = sin(1:100/10) * 0.25 + 0.5
  )
  
  bb <- billboarder(data = dat) %>% 
    bb_linechart(mapping = bbaes(index, Sine), dasharray = 2, width = 5)
  
  expect_is(bb, "billboarder")
  expect_is(bb$x$bb_opts$data$type, "list")
  expect_true(length(bb$x$bb_opts$customStyle) > 0)
  
  
  bb <- billboarder() %>% 
    bb_linechart(data = rnorm(30))
  
  expect_is(bb, "billboarder")
  expect_identical(bb$x$bb_opts$data$type[[1]], "line")
})




test_that("bb_densityplot works", {
  
  dat <- data.frame(
    x = rnorm(100),
    groups = rep(c("A", "B"), each = 50)
  )
  
  bb <- billboarder(data = dat) %>% 
    bb_densityplot(mapping = bbaes(x))
  
  expect_is(bb, "billboarder")
  expect_identical(bb$x$bb_opts$data$type, "area-spline")
  
  bb <- billboarder(data = dat) %>% 
    bb_densityplot(mapping = bbaes(x, group = groups))
  
  expect_is(bb, "billboarder")
  expect_identical(bb$x$bb_opts$data$type, "area-spline")
})




test_that("bb_histogram works", {
  
  dat <- data.frame(
    x = rnorm(100),
    groups = rep(c("A", "B"), each = 50)
  )
  
  bb <- billboarder(data = dat) %>% 
    bb_histogram(mapping = bbaes(x))
  
  expect_is(bb, "billboarder")
  expect_identical(bb$x$bb_opts$data$type, "area-step")
  
  bb <- billboarder(data = dat) %>% 
    bb_histogram(mapping = bbaes(x, group = groups))
  
  expect_is(bb, "billboarder")
  expect_identical(bb$x$bb_opts$data$type, "area-step")

  # with proxy, x refers to the variable in json, whatever the name of the input variable
  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))
  dat2 <- data.frame(price = rnorm(100))
  billboarderProxy("mybb", session = session) %>%
    bb_histogram(data = dat2, x = "price")
  expect_identical(session$lastCustomMessage$type, "update-billboard-load")
  expect_identical(session$lastCustomMessage$message$data$x, "x")
  expect_named(session$lastCustomMessage$message$data$json, c("x", "y"))
})




test_that("bb_lollipop works", {
  
  dat <- data.frame(
    labels = c("A", "B", "C"), 
    values = c(1, 2, 3),
    groups = c("a", "a", "b")
  )
  
  bb <- billboarder(data = dat) %>% 
    bb_lollipop(mapping = bbaes(labels, values))
  
  expect_is(bb, "billboarder")
  expect_identical(bb$x$bb_opts$data$type, "bar")
  
})





test_that("bb_radarchart works", {
  
  data("avengers_wide")

  bb <- billboarder() %>%
    bb_radarchart(data = avengers_wide)
  
  expect_is(bb, "billboarder")
  expect_identical(bb$x$bb_opts$data$type, "radar")
  
  data("avengers")
  
  bb <- billboarder() %>%
    bb_radarchart(
      data = avengers, 
      mapping = bbaes(x = axis, y = value, group = group)
    )
  
  expect_is(bb, "billboarder")
  expect_identical(bb$x$bb_opts$data$type, "radar")
  
})


test_that("bb_categories works with proxy", {

  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))

  billboarderProxy("mybb", session = session) %>%
    bb_categories(categories = c("Paris", "Lyon"))
  expect_identical(session$lastCustomMessage$type, "update-billboard-categories")
  expect_identical(session$lastCustomMessage$message$data, list("Paris", "Lyon"))

  # only one category: still an array
  billboarderProxy("mybb", session = session) %>%
    bb_categories(categories = factor("Paris"))
  expect_identical(session$lastCustomMessage$message$data, list("Paris"))
  expect_identical(
    as.character(jsonlite::toJSON(session$lastCustomMessage$message$data, auto_unbox = TRUE)),
    '["Paris"]'
  )
})


test_that("bb_barchart works with proxy", {

  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))

  dat <- data.frame(sex = factor(c("Male", "Female")), Freq = c(1731, 470))
  billboarderProxy("mybb", session = session) %>%
    bb_unload() %>%
    bb_barchart(data = dat)
  # data and categories are sent in the same message
  expect_identical(session$lastCustomMessage$type, "update-billboard-load")
  msg <- session$lastCustomMessage$message$data
  expect_true(msg$unload)
  expect_identical(msg$categories, list("Male", "Female"))

  # only one row
  billboarderProxy("mybb", session = session) %>%
    bb_barchart(data = dat[1, ])
  expect_identical(session$lastCustomMessage$message$data$categories, list("Male"))
})


test_that("bb_linechart and bb_lollipop send types with proxy", {

  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))

  billboarderProxy("mybb", session = session) %>%
    bb_linechart(data = data.frame(x = 1:3, A = c(1, 2, 3)), type = "spline")
  msg <- session$lastCustomMessage$message$data
  expect_identical(session$lastCustomMessage$type, "update-billboard-load")
  expect_identical(msg$types, list(A = "spline"))
  expect_identical(msg$x, "x")

  billboarderProxy("mybb", session = session) %>%
    bb_lollipop(data = data.frame(cat = c("a", "b"), value = c(1, 2)), point_color = "red")
  msg <- session$lastCustomMessage$message$data
  expect_identical(msg$types, list(lollipop = "bar", value = "line"))
  expect_identical(msg$colors$value, "red")
  expect_identical(msg$x, "cat")
})
