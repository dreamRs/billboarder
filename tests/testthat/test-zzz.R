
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
  
  # .onLoad() does not override an option set by the user
  old <- options("bb.empty" = list(custom = TRUE))
  on.exit(options(old), add = TRUE)
  .onLoad()
  expect_identical(getOption("bb.empty"), list(custom = TRUE))

  # default value is the function, evaluated when chart is created
  options("bb.empty" = NULL)
  .onLoad()
  expect_is(getOption("bb.empty"), "function")
  
})
