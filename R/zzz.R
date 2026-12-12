.onLoad <- function(libname, pkgname) {
  # don't override an option set by the user (e.g. in .Rprofile),
  # and store the function so that option "bb.empty.text" is read when the chart is created
  if (is.null(getOption("bb.empty")))
    options("bb.empty" = bb_empty)
  # dates in Shiny inputs (zoom, click, ...) are converted back to Date / POSIXct
  if (requireNamespace("shiny", quietly = TRUE)) {
    shiny::registerInputHandler("billboarder.time", billboarder_time_handler, force = TRUE)
  }
  invisible()
}

bb_empty <- function() {
  list(
    data = list(
      type = "bar", 
      json = list(value = list(1)),
      filter = JS("function(v) {return v.id !== 'value';}")
    ),
    axis = list(x = list(show = FALSE), y = list(show = FALSE)),
    grid = list(y = list(lines = list(list(
      value = 0.5, text = getOption(x = "bb.empty.text", default = "No data"), 
      position  = "middle", class = "empty"
    )))),
    legend = list(show = FALSE),
    tooltip = list(show = FALSE),
    customStyle = c(
      ".bb-ygrid-line.empty line{stroke: transparent;}",
      ".bb-ygrid-line.empty text{font-size: 200%;}"
    )
  )
}

