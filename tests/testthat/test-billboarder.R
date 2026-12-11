
context("billboarder")

test_that("billboarder works", {
  
  bb <- billboarder()
  
  expect_is(bb, "billboarder")
  
})



test_that("billboarder with list works", {
  
  bb <- billboarder(list(
    data = list(
      json = list(
        x = 1:10
      ),
      type = "bar"
    )
  ))
  
  expect_is(bb, "billboarder")
  
})


test_that("billboarder empty (function) works", {
  
  options("bb.empty" = bb_empty)
  bb <- billboarder()
  
  expect_is(bb, "billboarder")

  # option "bb.empty.text" is read when the chart is created
  old <- options("bb.empty.text" = "Pas de donn\u00e9es")
  on.exit(options(old), add = TRUE)
  bb <- billboarder()
  expect_identical(bb$x$bb_empty$grid$y$lines[[1]]$text, "Pas de donn\u00e9es")
})


test_that("billboard_dependency works", {
  
  bbdeps <- billboard_dependencies()
  
  expect_is(bbdeps, "html_dependency")
  
})


test_that("billboard_dependency works", {
  
  bbhtml <- billboarder_html(id = "id", style = "style", class = "class")
  
  expect_is(bbhtml, "shiny.tag")
  
})


test_that("billboarder_html container has not the classes of the widget", {

  bbhtml <- billboarder_html(
    id = "mybb", style = "width:100%;height:400px;",
    class = "billboarder html-widget-output shiny-report-size html-fill-item"
  )
  container_class <- bbhtml$attribs$class
  expect_identical(container_class, "billboarder-container html-widget-output html-fill-item")
  # the widget itself keeps its classes
  widget <- htmltools::tagQuery(bbhtml)$find("#mybb")$selectedTags()[[1]]
  expect_identical(widget$attribs$class, "billboarder html-widget-output shiny-report-size html-fill-item")
})
