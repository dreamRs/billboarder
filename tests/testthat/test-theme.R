
context("theme")

test_that("set_theme works", {
  
  set_theme("billboard")
  expect_identical(getOption("billboard.theme"), "billboard.min.css")
  
  set_theme("insight")
  expect_identical(getOption("billboard.theme"), "insight.min.css")
  
  set_theme("graph")
  expect_identical(getOption("billboard.theme"), "graph.min.css")

  # minimal theme: CSS file exists, grid lines displayed by default
  set_theme("minimal")
  expect_identical(getOption("billboard.theme"), "minimal.min.css")
  expect_true(file.exists(system.file("htmlwidgets/lib/billboarder-minimal.css", package = "billboarder")))
  expect_identical(
    billboard_dependencies()$stylesheet,
    c("billboard/billboard.min.css", "billboarder-minimal.css", "billboarder.css")
  )
  bb <- billboarder()
  expect_true(bb$x$bb_opts$grid$x$show)
  expect_true(bb$x$bb_opts$grid$y$show)
  bb <- billboarder(bb_opts = list(grid = list(x = list(show = FALSE))))
  expect_false(bb$x$bb_opts$grid$x$show)

  # light theme
  set_theme("light")
  expect_identical(getOption("billboard.theme"), "light.min.css")
  expect_true(file.exists(system.file("htmlwidgets/lib/billboarder-light.css", package = "billboarder")))
  expect_identical(
    billboard_dependencies()$stylesheet,
    c("billboard/billboard.min.css", "billboarder-light.css", "billboarder.css")
  )
  expect_true(billboarder()$x$bb_opts$grid$y$show)

  set_theme("billboard")
  expect_null(billboarder()$x$bb_opts$grid)
  expect_identical(billboard_dependencies()$stylesheet, c("billboard/billboard.min.css", "billboarder.css"))
  
})


test_that("set_d3_locale works", {

  expect_true(all(c("fr-FR", "en-US", "de-DE") %in% d3_locales()))

  old <- options("billboard.d3.locale" = NULL)
  on.exit(options(old), add = TRUE)

  # no locale: no dependency
  expect_null(d3_locale_dependency())
  expect_length(widget_dependencies(), 1)

  set_d3_locale("fr-FR")
  expect_identical(getOption("billboard.d3.locale"), "fr-FR")
  dep <- d3_locale_dependency()
  expect_is(dep, "html_dependency")
  expect_true(grepl('d3.formatDefaultLocale({  "decimal": ",",', dep$head, fixed = TRUE))
  expect_length(widget_dependencies(), 2)
  expect_length(billboarder()$dependencies, 2)

  set_d3_locale(NULL)
  expect_null(getOption("billboard.d3.locale"))

  expect_error(set_d3_locale("xx-XX"))
})
