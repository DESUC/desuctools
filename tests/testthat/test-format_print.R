test_that("Formato CLP, $ y numerico", {
  val <- 10000.07

  expect_equal(format_clp(val, digits = 1), "CLP 10.000,1")

  expect_equal(format_dinero(val, digits = 1), "$ 10.000,1")

  expect_equal(format_num(val, digits = 1), "10.000,1")
})

test_that("trim = TRUE no rellena con espacios", {
  x <- c(1, 1e6, NA)

  expect_identical(format_num(x, trim = TRUE), c("1", "1.000.000", "NA"))
  expect_identical(
    format_clp(x[1:2], trim = TRUE),
    c("CLP 1", "CLP 1.000.000")
  )
  expect_identical(format_dinero(x[1:2], trim = TRUE), c("$ 1", "$ 1.000.000"))
  expect_identical(format_num(x[1:2]), c("        1", "1.000.000"))
})
