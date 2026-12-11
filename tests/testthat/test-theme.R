
context("theme")

test_that("set_theme works", {
  
  set_theme("billboard")
  expect_identical(getOption("billboard.theme"), "billboard.min.css")
  
  set_theme("insight")
  expect_identical(getOption("billboard.theme"), "insight.min.css")
  
  set_theme("graph")
  expect_identical(getOption("billboard.theme"), "graph.min.css")
  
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
