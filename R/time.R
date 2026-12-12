
# Dates and times -----------------------------------------------------------
#
# Dates and times are sent to the browser as numbers: the number of milliseconds
# since 1970-01-01 of the *clock time* (date and time as displayed in R, in the
# time zone of the variable), as if it was UTC. billboard.js is then set to work
# in UTC (options axis.x.localtime and data.xLocaltime set to FALSE), so that
# values are displayed as in R, whatever the time zone of the browser.
# It's also faster than sending formatted strings: smaller JSON, no parsing in browser.


# Clock time in milliseconds
clock_ms <- function(x) {
  if (inherits(x, "Date")) {
    return(as.numeric(x) * 86400000)
  }
  x <- as.POSIXct(x)
  offset <- as.POSIXlt(x)$gmtoff
  if (is.null(offset))
    offset <- rep(NA_real_, length(x))
  if (anyNA(offset)) {
    # offset unknown on some platforms: compute it from the clock time
    missing <- is.na(offset) & !is.na(x)
    clock <- as.POSIXct(format(x[missing], format = "%Y-%m-%d %H:%M:%OS6"), tz = "UTC")
    offset[missing] <- as.numeric(clock) - as.numeric(x[missing])
  }
  (as.numeric(x) + offset) * 1000
}

# From clock time in milliseconds to Date or POSIXct (in time zone tz)
from_clock_ms <- function(ms, type = c("POSIXct", "Date"), tz = "") {
  type <- match.arg(type)
  ms <- as.numeric(unlist(ms))
  if (identical(type, "Date")) {
    return(as.Date(floor(ms / 86400000), origin = "1970-01-01"))
  }
  clock <- as.POSIXct(ms / 1000, origin = "1970-01-01", tz = "UTC")
  as.POSIXct(format(clock, format = "%Y-%m-%d %H:%M:%OS6"), tz = tz %||% "")
}

# Convert all Date / POSIXct in a (nested) list to clock time in milliseconds
convert_dates <- function(x, what = c("Date", "POSIXt")) {
  if (inherits(x, what)) {
    return(clock_ms(x))
  }
  if (is.list(x) && !inherits(x, "JS_EVAL")) {
    x[] <- lapply(x, convert_dates, what = what)
  }
  x
}

# Type and time zone of the x variable (for Shiny inputs)
time_info <- function(x) {
  if (inherits(x, "Date"))
    return(list(type = "Date", tz = "UTC"))
  if (inherits(x, "POSIXt"))
    return(list(type = "POSIXct", tz = attr(as.POSIXct(x), "tzone")[1] %||% ""))
  NULL
}

is_timeseries <- function(bb_opts) {
  identical(bb_opts$axis$x$type, "timeseries")
}

# Applied before the widget is rendered (static document or Shiny)
billboarder_prerender <- function(widget) {
  bb_opts <- widget$x$bb_opts
  if (is_timeseries(bb_opts)) {
    x_var <- bb_opts$data$x %||% bb_opts$data$xs[[1]]
    if (!is.null(x_var) && !is.null(bb_opts$data$json[[x_var]])) {
      widget$x$time <- time_info(bb_opts$data$json[[x_var]])
    }
    bb_opts <- convert_dates(bb_opts)
    # display dates as in R, whatever the time zone of the browser
    if (is.null(bb_opts$axis$x$localtime))
      bb_opts$axis$x$localtime <- FALSE
    if (is.null(bb_opts$data$xLocaltime))
      bb_opts$data$xLocaltime <- FALSE
    widget$x$bb_opts <- bb_opts
  }
  widget
}

# Shiny input handler: dates sent by the browser to Date / POSIXct
billboarder_time_handler <- function(data, ...) {
  if (is.null(data))
    return(NULL)
  info <- data$time
  if (is.null(info))
    return(data)
  if (!is.null(data$values)) {
    # zoom domain
    return(from_clock_ms(data$values, type = info$type, tz = info$tz))
  }
  # data point: x is a date
  data$time <- NULL
  if (!is.null(data$x))
    data$x <- from_clock_ms(data$x, type = info$type, tz = info$tz)
  data
}
