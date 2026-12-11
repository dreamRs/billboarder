
context("bb_add_style")

test_that("bb_add_style works", {
  
  
  bb <- billboarder() %>% 
    bb_add_style(
      region = list(region1 = "fill:red"),
      x_grid = list(x1 = "stroke:red"),
      y_grid = list(y1 = "stroke:blue"),
      "bb-line" = "stroke: green",
      .list = list("bb-line" = "stroke: green")
    )
  
  expect_is(bb, "billboarder")
  expect_length(bb$x$bb_opts$customStyle, 5)

  # one CSS rule per element, so that each one is scoped to the widget in JS
  bb <- billboarder() %>%
    bb_add_style(
      region = list(region1 = "fill:red", region2 = "fill:blue"),
      y_grid = list(y1 = list(line = "stroke:blue", text = "fill:blue"))
    )
  expect_identical(
    unlist(bb$x$bb_opts$customStyle),
    c(
      ".bb-region.region1{fill:red}",
      ".bb-region.region2{fill:blue}",
      ".bb-ygrid-line.y1 line{stroke:blue}",
      ".bb-ygrid-line.y1 text{fill:blue}"
    )
  )
 
})
