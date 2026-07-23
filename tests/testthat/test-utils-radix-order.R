# Sanity guard for order(x, method = "radix") on the input types we use.
# The refactor swaps `order()` at several call sites to `method = "radix"`
# for speed. This test just makes sure the sort order is identical to the
# default algorithm on doubles (which is what we sort in every site touched).

test_that("radix sort agrees with default order() on doubles", {
  set.seed(21L)
  x <- runif(1000)
  expect_identical(order(x, method = "radix"), order(x))
})

test_that("radix sort agrees on multi-key sorts (group, value)", {
  set.seed(22L)
  g <- sample(1:10, 1000, replace = TRUE)
  v <- runif(1000)
  expect_identical(
    order(g, v, method = "radix"),
    order(g, v)
  )
})

test_that("radix sort handles NAs the same way as default", {
  set.seed(23L)
  x <- runif(500)
  x[sample.int(500, 20)] <- NA_real_
  expect_identical(order(x, method = "radix"), order(x))
  expect_identical(
    order(x, method = "radix", na.last = FALSE),
    order(x, na.last = FALSE)
  )
})
