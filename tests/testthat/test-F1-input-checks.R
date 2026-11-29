
context("F1: k and input checks of the exported functions")

# The calls that aborted the R session before this fix (k above the available
# neighbours) are at the end of this file, so the other tests still run on the old code.

f1_env = new.env()
utils::data(Boston, package = 'KernelKnn', envir = f1_env)
f1_X = as.matrix(f1_env$Boston[1:10, -14])          # 10 distinct rows
f1_y = f1_env$Boston[1:10, 14]
f1_D = as.matrix(stats::dist(f1_X))


#=============================================
# Inf values in the data (TEST_data) are errors
#=============================================

testthat::test_that("Inf or -Inf in data or TEST_data gives an error in KernelKnn() and knn.index.dist()", {

  X_inf = f1_X; X_inf[2, 3] = Inf
  X_minf = f1_X; X_minf[5, 1] = -Inf

  testthat::expect_error(KernelKnn(X_inf, NULL, f1_y, k = 3, regression = TRUE), "infinite")
  testthat::expect_error(KernelKnn(X_minf, NULL, f1_y, k = 3, regression = TRUE), "infinite")
  testthat::expect_error(KernelKnn(as.data.frame(X_inf), NULL, f1_y, k = 3, regression = TRUE), "infinite")
  X_inf9 = f1_X; X_inf9[9, 4] = Inf
  testthat::expect_error(KernelKnn(f1_X[1:8, ], X_inf9[9:10, , drop = FALSE], f1_y[1:8], k = 3, regression = TRUE), "infinite")
  testthat::expect_error(KernelKnn(X_inf[1:8, ], f1_X[9:10, , drop = FALSE], f1_y[1:8], k = 3, regression = TRUE), "infinite")

  testthat::expect_error(knn.index.dist(X_inf, NULL, k = 3), "infinite")
  testthat::expect_error(knn.index.dist(as.data.frame(X_minf), NULL, k = 3), "infinite")
  testthat::expect_error(knn.index.dist(f1_X[1:8, ], X_minf[5:6, , drop = FALSE], k = 3), "infinite")
})


testthat::test_that("finite data with categorical columns still passes the Inf check", {

  df = as.data.frame(f1_X)
  df$grp = factor(rep(c("a", "b"), 5))
  res = KernelKnn(df, NULL, f1_y, k = 3, regression = TRUE, transf_categ_cols = TRUE)
  testthat::expect_equal(length(res), nrow(df))
  testthat::expect_true(all(is.finite(res)))

  idx = knn.index.dist(df, NULL, k = 3, transf_categ_cols = TRUE)
  testthat::expect_equal(dim(idx$train_knn_idx), c(nrow(df), 3L))
})


#================================
# Diagonal of the distance matrix
#================================

testthat::test_that("a diagonal of zeros and NA's is accepted and gives the same result as a zero diagonal", {

  D_na = f1_D; D_na[1, 1] = NA; D_na[4, 4] = NA
  testthat::expect_identical(distMat.knn.index.dist(D_na, k = 3), distMat.knn.index.dist(f1_D, k = 3))
  testthat::expect_identical(distMat.KernelKnn(D_na, NULL, f1_y, k = 3, regression = TRUE),
                             distMat.KernelKnn(f1_D, NULL, f1_y, k = 3, regression = TRUE))

  D_allna = f1_D; diag(D_allna) = NA
  testthat::expect_identical(distMat.knn.index.dist(D_allna, k = 3), distMat.knn.index.dist(f1_D, k = 3))
})


testthat::test_that("a diagonal with non-zero values gives an error, also when they sum to zero", {

  D_pm = f1_D; D_pm[1, 1] = 1; D_pm[2, 2] = -1
  testthat::expect_error(distMat.knn.index.dist(D_pm, k = 3), "diagonal of the distance matrix")
  testthat::expect_error(distMat.KernelKnn(D_pm, NULL, f1_y, k = 3, regression = TRUE), "diagonal of the distance matrix")

  D_napm = D_pm; D_napm[3, 3] = NA
  testthat::expect_error(distMat.knn.index.dist(D_napm, k = 3), "diagonal of the distance matrix")
  testthat::expect_error(distMat.KernelKnn(D_napm, NULL, f1_y, k = 3, regression = TRUE), "diagonal of the distance matrix")

  D_tiny = f1_D; D_tiny[5, 5] = 1e-300
  testthat::expect_error(distMat.knn.index.dist(D_tiny, k = 3), "diagonal of the distance matrix")
})


#=======================================================
# minkowski order p defaults to k, also with extrema
#=======================================================

testthat::test_that("with extrema = TRUE the minkowski order p defaults to k (the documented default)", {

  for (tst in list(NULL, f1_X[9:10, , drop = FALSE])) {
    xtr = if (is.null(tst)) f1_X else f1_X[1:8, ]
    ytr = if (is.null(tst)) f1_y else f1_y[1:8]
    for (k in 4:5) {
      a = KernelKnn(xtr, tst, ytr, k = k, method = 'minkowski', extrema = TRUE, regression = TRUE, weights_function = 'gaussian')
      b = KernelKnn(xtr, tst, ytr, k = k, method = 'minkowski', extrema = TRUE, regression = TRUE, weights_function = 'gaussian', p = k)
      testthat::expect_identical(a, b)
    }
  }
})


testthat::test_that("without extrema the default p is unchanged (p = k, also for a rounded k)", {

  a = KernelKnn(f1_X, NULL, f1_y, k = 3, method = 'minkowski', regression = TRUE)
  b = KernelKnn(f1_X, NULL, f1_y, k = 3, method = 'minkowski', regression = TRUE, p = 3)
  testthat::expect_identical(a, b)

  a = suppressWarnings(KernelKnn(f1_X, NULL, f1_y, k = 2.6, method = 'minkowski', regression = TRUE))
  b = suppressWarnings(KernelKnn(f1_X, NULL, f1_y, k = 2.6, method = 'minkowski', regression = TRUE, p = 3))
  testthat::expect_identical(a, b)
})


#=========================================
# TEST_indices: message and length of y
#=========================================

testthat::test_that("TEST_indices that are not the last indices give a message that says so", {

  testthat::expect_error(distMat.knn.index.dist(f1_D, TEST_indices = 1:3, k = 2), "must be the last indices")
  testthat::expect_error(distMat.KernelKnn(f1_D, TEST_indices = 1:3, y = f1_y[4:10], k = 2, regression = TRUE), "must be the last indices")
})


testthat::test_that("with TEST_indices a y shorter than the training rows gives an error", {

  testthat::expect_error(distMat.KernelKnn(f1_D, TEST_indices = 6:10, y = f1_y[1:3], k = 2, regression = TRUE), "length of 'y'")
  testthat::expect_error(distMat.KernelKnn(f1_D, TEST_indices = 6:10, y = f1_y[1:4], k = 2, regression = TRUE), "length of 'y'")
  testthat::expect_error(distMat.KernelKnn(f1_D, TEST_indices = 6:10, y = c(f1_y, 1), k = 2, regression = TRUE), "length of 'y'")

  # the training y (documented) and the full y (as the package's own tests pass it) give the same result
  r_train = distMat.KernelKnn(f1_D, TEST_indices = 6:10, y = f1_y[1:5], k = 2, regression = TRUE)
  r_full = distMat.KernelKnn(f1_D, TEST_indices = 6:10, y = f1_y, k = 2, regression = TRUE)
  testthat::expect_identical(r_train, r_full)
  testthat::expect_true(all(is.finite(r_train)))
})


testthat::test_that("with TEST_indices k above the training rows gives an error; k equal to them works", {

  # bound: k <= nrow(DIST_mat) - length(TEST_indices) = 5
  testthat::expect_error(distMat.knn.index.dist(f1_D, TEST_indices = 6:10, k = 6), "neighbours")
  testthat::expect_error(distMat.knn.index.dist(f1_D, TEST_indices = 6:10, k = 7), "neighbours")
  testthat::expect_error(distMat.KernelKnn(f1_D, TEST_indices = 6:10, y = f1_y[1:5], k = 6, regression = TRUE), "neighbours")

  res = distMat.knn.index.dist(f1_D, TEST_indices = 6:10, k = 5)
  testthat::expect_true(all(res$test_knn_idx <= 5))
  testthat::expect_true(all(is.finite(res$test_knn_dist)))
  ref = t(apply(f1_D[6:10, 1:5], 1, order))
  testthat::expect_equal(unname(res$test_knn_idx), unname(ref))

  res4 = distMat.knn.index.dist(f1_D, TEST_indices = 6:10, k = 4)
  testthat::expect_true(all(res4$test_knn_idx <= 5))

  pr = distMat.KernelKnn(f1_D, TEST_indices = 6:10, y = f1_y[1:5], k = 5, regression = TRUE)
  testthat::expect_equal(unname(pr), rep(mean(f1_y[1:5]), 5))
})


#=====================================================================
# k (k + 2 with extrema) above the available neighbours: an R error.
# These calls aborted the R session before the fix.
#=====================================================================

testthat::test_that("KernelKnn(): k + 2 with extrema at, below and above the available neighbours", {

  X7 = f1_X[1:7, ]; y7 = f1_y[1:7]

  # train only: bound k + 2 <= nrow(data) - 1 = 6
  res = KernelKnn(X7, NULL, y7, k = 4, extrema = TRUE, regression = TRUE)                 # k + 2 = 6 (at the bound)
  testthat::expect_true(length(res) == 7 && all(is.finite(res)))
  res = KernelKnn(f1_X[1:8, ], NULL, f1_y[1:8], k = 4, extrema = TRUE, regression = TRUE) # below the bound
  testthat::expect_true(length(res) == 8 && all(is.finite(res)))
  testthat::expect_error(KernelKnn(X7, NULL, y7, k = 5, extrema = TRUE, regression = TRUE), "neighbours")   # 7 > 6
  testthat::expect_error(KernelKnn(f1_X[1:6, ], NULL, f1_y[1:6], k = 4, extrema = TRUE, regression = TRUE), "neighbours")

  # with TEST_data: bound k + 2 <= nrow(data) = 6
  res = KernelKnn(f1_X[1:6, ], f1_X[7:10, ], f1_y[1:6], k = 4, extrema = TRUE, regression = TRUE)  # at the bound
  testthat::expect_true(length(res) == 4 && all(is.finite(res)))
  res = KernelKnn(X7, f1_X[8:10, ], y7, k = 4, extrema = TRUE, regression = TRUE)                    # below
  testthat::expect_true(length(res) == 3 && all(is.finite(res)))
  testthat::expect_error(KernelKnn(f1_X[1:5, ], f1_X[6, , drop = FALSE], f1_y[1:5], k = 4, extrema = TRUE, regression = TRUE), "neighbours")

  # classification takes the same check
  yc = rep(1:2, length.out = 6)
  testthat::expect_error(KernelKnn(f1_X[1:6, ], NULL, yc, k = 4, extrema = TRUE, Levels = 1:2), "neighbours")
})


testthat::test_that("KernelKnn(): a non-integer k rounded above the available neighbours gives an error", {

  # k = 4.6 passes the k < nrow(data) check, then is rounded to 5 > nrow(data) - 1 = 4
  testthat::expect_error(suppressWarnings(KernelKnn(f1_X[1:5, ], NULL, f1_y[1:5], k = 4.6, regression = TRUE)), "neighbours")
  # with TEST_data 5 neighbours are available, so k = 5 is fine
  res = suppressWarnings(KernelKnn(f1_X[1:5, ], f1_X[6:7, ], f1_y[1:5], k = 4.6, regression = TRUE))
  testthat::expect_equal(unname(res), rep(mean(f1_y[1:5]), 2))
})


testthat::test_that("distMat functions: k + 2 with extrema at and above the available neighbours", {

  # no TEST_indices: bound k + 2 <= nrow(DIST_mat) - 1
  D6 = f1_D[1:6, 1:6]; D7 = f1_D[1:7, 1:7]
  testthat::expect_error(distMat.KernelKnn(D6, NULL, f1_y[1:6], k = 4, extrema = TRUE, regression = TRUE), "neighbours")
  res = distMat.KernelKnn(D7, NULL, f1_y[1:7], k = 4, extrema = TRUE, regression = TRUE)
  testthat::expect_true(length(res) == 7 && all(is.finite(res)))

  # TEST_indices: bound k + 2 <= nrow(DIST_mat) - length(TEST_indices) = 6
  testthat::expect_error(distMat.KernelKnn(f1_D, 6:10, f1_y[1:5], k = 4, extrema = TRUE, regression = TRUE), "neighbours")
  res = distMat.KernelKnn(f1_D, 7:10, f1_y[1:6], k = 4, extrema = TRUE, regression = TRUE)
  testthat::expect_true(length(res) == 4 && all(is.finite(res)))

  # a rounded k above the bound
  testthat::expect_error(suppressWarnings(distMat.knn.index.dist(f1_D[1:5, 1:5], NULL, k = 4.6)), "neighbours")
  testthat::expect_error(suppressWarnings(distMat.KernelKnn(f1_D[1:5, 1:5], NULL, f1_y[1:5], k = 4.6, regression = TRUE)), "neighbours")
})


testthat::test_that("property: over a grid of n, k and extrema each call errors cleanly or returns finite predictions", {

  for (n in 5:8) {
    Xn = f1_X[1:n, ]; yn = f1_y[1:n]; Dn = f1_D[1:n, 1:n]
    Xte = f1_X[9:10, ]
    D_te = f1_D[c(1:n, 9:10), c(1:n, 9:10)]; te_idx = (n + 1):(n + 2)
    for (ext in c(FALSE, TRUE)) {
      for (k in (if (ext) 4 else 1):n) {
        keff = k + 2 * ext
        cases = list(
          list(f = function() KernelKnn(Xn, NULL, yn, k = k, extrema = ext, regression = TRUE), avail = n - 1, len = n, kmax = n - 1),
          list(f = function() KernelKnn(Xn, Xte, yn, k = k, extrema = ext, regression = TRUE), avail = n, len = 2, kmax = n - 1),
          list(f = function() distMat.KernelKnn(Dn, NULL, yn, k = k, extrema = ext, regression = TRUE), avail = n - 1, len = n, kmax = n - 1),
          list(f = function() distMat.KernelKnn(D_te, te_idx, yn, k = k, extrema = ext, regression = TRUE), avail = n, len = 2, kmax = n + 1))
        for (cs in cases) {
          if (k > cs$kmax) {
            testthat::expect_error(cs$f())                          # the old k < nrow() check
          } else if (keff > cs$avail) {
            testthat::expect_error(cs$f(), "neighbours")
          } else {
            res = cs$f()
            testthat::expect_true(length(res) == cs$len && all(is.finite(res)))
            testthat::expect_true(all(res >= min(yn) & res <= max(yn)))
          }
        }
      }
    }
  }
})
