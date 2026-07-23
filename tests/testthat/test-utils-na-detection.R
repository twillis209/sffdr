# Guards for the apply(x, 1, anyNA) -> .rowSums(is.na(x), ...) swap.

test_that(".rowSums(is.na(...)) > 0 matches apply(x, 1, anyNA)", {
  set.seed(42L)
  n <- 500L
  p <- 4L
  x <- matrix(runif(n * p), nrow = n)
  # Sprinkle NAs in random positions.
  na_pos <- sample(n * p, size = floor(0.05 * n * p))
  x[na_pos] <- NA_real_

  ref <- apply(x, 1, anyNA)
  fast <- .rowSums(is.na(x), n, p) > 0

  expect_identical(unname(fast), unname(ref))
})

test_that(".rowSums(is.na(...)) > 0 handles all-NA and no-NA rows", {
  x <- matrix(runif(30), nrow = 6)
  x[1, ] <- NA_real_
  x[3, 2] <- NA_real_
  # rows 2, 4, 5, 6 fully populated

  n <- nrow(x); p <- ncol(x)
  fast <- .rowSums(is.na(x), n, p) > 0
  ref <- apply(x, 1, anyNA)
  expect_identical(unname(fast), unname(ref))
})
