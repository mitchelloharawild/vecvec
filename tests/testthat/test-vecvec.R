test_that("unvecvec", {
  expect_equal(
    unvecvec(x <- vecvec(1:5, pi, exp(1))),
    y <- c(1:5, pi, exp(1))
  )

  expect_equal(
    unvecvec(x[c(3, 7, 4, 5, 6, 2, 1)]),
    y[c(3, 7, 4, 5, 6, 2, 1)]
  )
})

test_that("unvecvec zero-length", {
  expect_equal(
    unvecvec(vecvec()),
    NULL
  )
  expect_equal(
    unvecvec(vecvec(numeric(0))),
    numeric(0)
  )
})

test_that("unvecvec missing values", {
  expect_equal(
    unvecvec(vecvec(c(1, NA, 3), c(NA, 5))),
    c(1, NA, 3, NA, 5)
  )
})

test_that("unvecvec row-scatters matrix and data.frame results", {
  # `[<-` on a matrix/data.frame is column selection, not row selection, so
  # `unvecvec()` must use vec_slice()/vec_assign() (row-respecting) to scatter
  # values into place instead of single-bracket indexing.
  m <- matrix(1:8, nrow = 4, ncol = 2, byrow = TRUE)
  vv <- class_vecvec(x = list(m), i = c(1L, 3L, 2L, 4L, 3L))
  expect_equal(
    unname(unvecvec(vv)),
    unname(m[c(1, 3, 2, 4, 3), , drop = FALSE])
  )

  df <- data.frame(a = 1:4, b = letters[1:4])
  vvd <- class_vecvec(x = list(df), i = c(1L, NA, 3L, 2L))
  expect_equal(
    unvecvec(vvd),
    data.frame(a = c(1L, NA, 3L, 2L), b = c("a", NA, "c", "b"))
  )
})


test_that("Replicating vectors", {
  rand <- rnorm(5, sd = 5)
  expect_equal(
    as.numeric(rep(vecvec(1:10, rand), 5)),
    rep(c(1:10, rand), 5)
  )
})

test_that("c() of zero-length vecvecs", {
  v <- vecvec(1:3, letters[1:2])

  # A single empty input previously produced invalid (list) indices
  expect_identical(c(v[0]), v[0])
  expect_identical(c(vecvec()), vecvec())
  expect_length(c(v[0], v[0]), 0L)
  expect_identical(c(v[0], v), c(v))
  expect_identical(c(v, v[0]), c(v))
  expect_identical(vctrs::vec_c(v[0]), v[0])
})

test_that("new_vecvec() matches the validating constructor", {
  expect_identical(new_vecvec(list(1:3, letters[1:2])), class_vecvec(list(1:3, letters[1:2])))
  expect_identical(new_vecvec(list(1:3)), class_vecvec(list(1:3)))
  expect_identical(new_vecvec(), class_vecvec())
  expect_identical(
    new_vecvec(list(1:3, letters[1:2]), c(4L, 1L)),
    class_vecvec(list(1:3, letters[1:2]), c(4L, 1L))
  )
})

test_that("new_vecvec() creates objects of classes extending class_vecvec", {
  my_vecvec <- S7::new_class("my_vecvec", parent = class_vecvec, package = NULL)
  x <- new_vecvec(list(1:3, c(1.5, 2.5)), class = my_vecvec)
  expect_identical(x, my_vecvec(list(1:3, c(1.5, 2.5))))
  expect_identical(unvecvec(x), c(1, 2, 3, 1.5, 2.5))

  # A redefined class (as with pkgload::load_all()) isn't given the old one's
  # attributes
  my_vecvec <- S7::new_class("my_vecvec", parent = class_vecvec, package = NULL)
  expect_identical(new_vecvec(list(1:3), class = my_vecvec), my_vecvec(list(1:3)))
})
