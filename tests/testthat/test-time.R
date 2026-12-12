
test_that("clock_ms works with Date and POSIXct", {

  expect_identical(clock_ms(as.Date("2024-01-01")), as.numeric(as.POSIXct("2024-01-01", tz = "UTC")) * 1000)

  # clock time (as displayed in R), whatever the time zone of the variable
  paris <- as.POSIXct("2024-06-01 06:00:00", tz = "Europe/Paris")
  tokyo <- as.POSIXct("2024-06-01 06:00:00", tz = "Asia/Tokyo")
  utc <- as.POSIXct("2024-06-01 06:00:00", tz = "UTC")
  expect_identical(clock_ms(paris), clock_ms(utc))
  expect_identical(clock_ms(tokyo), clock_ms(utc))
  expect_identical(clock_ms(utc), as.numeric(utc) * 1000)

  # summer / winter time
  x <- as.POSIXct(c("2024-01-15 12:00", "2024-07-15 12:00"), tz = "Europe/Paris")
  expect_identical(clock_ms(x), clock_ms(as.POSIXct(c("2024-01-15 12:00", "2024-07-15 12:00"), tz = "UTC")))

  expect_true(is.na(clock_ms(as.POSIXct(NA))))
})

test_that("from_clock_ms restores Date and POSIXct", {

  d <- as.Date(c("2024-01-01", "2024-02-29"))
  expect_identical(from_clock_ms(clock_ms(d), type = "Date"), d)

  x <- as.POSIXct(c("2024-01-15 12:30:00", "2024-07-15 06:00:00"), tz = "Europe/Paris")
  res <- from_clock_ms(as.list(clock_ms(x)), type = "POSIXct", tz = "Europe/Paris")
  expect_identical(format(res, "%Y-%m-%d %H:%M:%S %Z"), format(x, "%Y-%m-%d %H:%M:%S %Z"))
  expect_identical(attr(res, "tzone"), "Europe/Paris")
})

test_that("convert_dates converts nested lists", {

  l <- list(
    a = as.Date("2024-01-01"),
    b = list(c = as.POSIXct("2024-01-01 06:00", tz = "UTC"), d = "text", e = 1:2),
    f = htmlwidgets::JS("function() {}")
  )
  res <- convert_dates(l)
  expect_identical(res$a, 1704067200000)
  expect_identical(res$b$c, 1704067200000 + 6 * 3600 * 1000)
  expect_identical(res$b$d, "text")
  expect_identical(res$b$e, 1:2)
  expect_is(res$f, "JS_EVAL")

  # only POSIXct
  res <- convert_dates(l, what = "POSIXt")
  expect_is(res$a, "Date")
  expect_is(res$b$c, "numeric")
})

test_that("dates are sent as numbers for timeseries", {

  dat <- data.frame(
    date = as.POSIXct(c("2024-06-01 00:00", "2024-06-01 06:00"), tz = "Europe/Paris"),
    y = c(1, 2)
  )
  bb <- billboarder() %>%
    bb_linechart(data = dat) %>%
    bb_x_grid(lines = list(list(value = dat$date[2], text = "event")))
  widget <- billboarder_prerender(bb)
  opts <- widget$x$bb_opts
  expect_identical(opts$data$json$date, clock_ms(dat$date))
  expect_identical(opts$grid$x$lines[[1]]$value, clock_ms(dat$date[2]))
  expect_false(opts$axis$x$localtime)
  expect_false(opts$data$xLocaltime)
  expect_identical(widget$x$time, list(type = "POSIXct", tz = "Europe/Paris"))

  # Date
  bb <- billboarder() %>%
    bb_linechart(data = data.frame(date = as.Date(c("2024-01-01", "2024-02-01")), y = 1:2))
  widget <- billboarder_prerender(bb)
  expect_identical(widget$x$time, list(type = "Date", tz = "UTC"))
  expect_identical(widget$x$bb_opts$data$json$date, clock_ms(as.Date(c("2024-01-01", "2024-02-01"))))

  # user's choice is kept
  widget <- billboarder_prerender(bb %>% bb_x_axis(localtime = TRUE))
  expect_true(widget$x$bb_opts$axis$x$localtime)

  # not a timeseries: nothing changed
  bb <- billboarder() %>%
    bb_barchart(data = data.frame(x = c("a", "b"), y = 1:2))
  expect_identical(billboarder_prerender(bb)$x$bb_opts, bb$x$bb_opts)
  expect_null(billboarder_prerender(bb)$x$time)
})

test_that("dates are sent as numbers with proxy", {

  session <- as.environment(list(
    ns = identity,
    sendCustomMessage = function(type, message) {
      session$lastCustomMessage <- list(type = type, message = message)
    }
  ))
  dat <- data.frame(
    date = as.POSIXct(c("2024-06-01 00:00", "2024-06-01 06:00"), tz = "Europe/Paris"),
    y = c(1, 2)
  )
  billboarderProxy("mybb", session = session) %>%
    bb_linechart(data = dat)
  expect_identical(session$lastCustomMessage$message$data$json$date, clock_ms(dat$date))
})

test_that("Shiny input handler restores dates", {

  # zoom
  res <- billboarder_time_handler(list(
    values = list(clock_ms(as.Date("2024-01-01")), clock_ms(as.Date("2024-03-01"))),
    time = list(type = "Date", tz = "UTC")
  ))
  expect_identical(res, as.Date(c("2024-01-01", "2024-03-01")))

  # data point
  x <- as.POSIXct("2024-06-01 06:00:00", tz = "Europe/Paris")
  res <- billboarder_time_handler(list(
    x = clock_ms(x), value = 3, id = "y", index = 1,
    time = list(type = "POSIXct", tz = "Europe/Paris")
  ))
  expect_identical(format(res$x, "%Y-%m-%d %H:%M:%S %Z"), format(x, "%Y-%m-%d %H:%M:%S %Z"))
  expect_identical(res$value, 3)
  expect_null(res$time)

  expect_null(billboarder_time_handler(NULL))
})
