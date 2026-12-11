
context("zzz")

test_that("bb_empty works", {
  
  empty <- bb_empty()
  expect_is(empty, "list")
  # style must be under the key read in JavaScript
  expect_identical(
    empty$customStyle,
    c(
      ".bb-ygrid-line.empty line{stroke: transparent;}",
      ".bb-ygrid-line.empty text{font-size: 200%;}"
    )
  )
  expect_null(empty$customstyle)
  
  .onLoad()
  expect_is(getOption("bb.empty"), "list")
  
})
