
# kernel weights: equal distances, k = 1, uniform, compact support for h < 1, cosine and silverman formulas, h > 0

f3_data = function(name) {
  e = new.env()
  utils::data(list = name, package = 'KernelKnn', envir = e)
  get(name, envir = e)
}

f3_kernels = c('uniform', 'triangular', 'epanechnikov', 'biweight', 'triweight', 'tricube', 'gaussian', 'cosine',
               'logistic', 'gaussianSimple', 'silverman', 'inverse', 'exponential')

f3_compact = c('uniform', 'triangular', 'epanechnikov', 'biweight', 'triweight', 'tricube', 'cosine')

# independent base-R reference of the documented kernels, applied to u = (d - eps) / h with d the row's
# min-max scaled distances (all 0 for a row of equal distances); 0 outside |u| <= 1 for the compact kernels

f3_ref_kernel = function(kernel, D, h, eps = 1.0e-6) {
  D = as.matrix(D)
  out = matrix(NA_real_, nrow(D), ncol(D))
  for (i in seq_len(nrow(D))) {
    d = D[i, ]
    r = max(d) - min(d)
    s = if (r == 0) rep(0, length(d)) else (d - min(d)) / r
    u = (s - eps) / h
    a = abs(u)
    inside = as.numeric(a <= 1)
    K = switch(kernel,
               uniform = 0.5 * inside,
               triangular = (1 - a) * inside,
               epanechnikov = 0.75 * (1 - u^2) * inside,
               biweight = (15/16) * (1 - u^2)^2 * inside,
               triweight = (35/32) * (1 - u^2)^3 * inside,
               tricube = (70/81) * (1 - a^3)^3 * inside,
               cosine = (pi/4) * cos(pi * u / 2) * inside,
               gaussian = (1/sqrt(2 * pi)) * exp(-u^2 / 4),
               gaussianSimple = exp(-u^2),
               logistic = 1 / (exp(u) + 2 + exp(-u)),
               silverman = 0.5 * exp(-a / sqrt(2)) * sin(a / sqrt(2) + pi/4),
               inverse = 1 / a,
               exponential = exp(-a))
    if (sum(K) == 0) K = rep(1, length(K))           # all weights 0: equal weights
    out[i, ] = K / sum(K)
  }
  out
}

# random distance rows (sorted, as the neighbour search returns them) with ties and equal rows

f3_dist_rows = function(seed, n = 6, k = 5) {
  set.seed(seed)
  D = t(apply(matrix(round(stats::runif(n * k), 1), n, k), 1, sort))
  D[1, ] = 0.3                                         # all equal
  D[2, ] = c(0, 0, 0.5, 0.5, 1)                        # ties
  D
}


testthat::test_that("equal neighbour distances give equal weights for every kernel and a user function", {

  m = rbind(c(1, 0), c(0, 1), c(-1, 0), c(0, -1), c(5, 5))
  for (w in c(f3_kernels, 'tricube_gaussian_MULT', 'uniform_triangular_ADD')) {
    p = KernelKnn(m, TEST_data = matrix(c(0, 0), 1), y = 1:5, k = 4, weights_function = w, regression = TRUE)
    testthat::expect_equal(p, mean(1:4), info = w)
  }
  p = KernelKnn(m, TEST_data = matrix(c(0, 0), 1), y = 1:5, k = 4, weights_function = function(x) 1 - x, regression = TRUE)
  testthat::expect_equal(p, mean(1:4))

  io = f3_data('ionosphere')
  o = KernelKnn(io[, -c(2, 35)], NULL, as.numeric(io[, 35]), k = 5, method = 'hamming', weights_function = 'gaussian', Levels = 1:2)
  testthat::expect_false(any(is.na(o)))
  testthat::expect_equal(unname(rowSums(o)), rep(1, nrow(o)))
})


testthat::test_that("k = 1 works with every kernel, a combination and a user function, and equals the 1-NN prediction", {

  B = f3_data('Boston')
  X = B[, -14]
  y = B[, 14]
  ref = KernelKnn(X, X[1:3, ], y, k = 1, regression = TRUE)
  for (w in c(f3_kernels, 'tricube_gaussian_MULT')) {
    testthat::expect_equal(KernelKnn(X, X[1:3, ], y, k = 1, weights_function = w, regression = TRUE), ref, info = w)
  }
  testthat::expect_equal(KernelKnn(X, X[1:3, ], y, k = 1, weights_function = function(x) exp(-x), regression = TRUE), ref)
  D = as.matrix(stats::dist(X[1:30, ]))
  testthat::expect_equal(distMat.KernelKnn(D, NULL, y[1:30], k = 1, weights_function = 'gaussian', regression = TRUE),
                         distMat.KernelKnn(D, NULL, y[1:30], k = 1, regression = TRUE))
})


testthat::test_that("the uniform kernel gives the unweighted kNN result (constant kernel)", {

  B = f3_data('Boston')
  X = B[, -14]
  y = B[, 14]
  testthat::expect_equal(KernelKnn(X, NULL, y, k = 5, weights_function = 'uniform', regression = TRUE),
                         KernelKnn(X, NULL, y, k = 5, regression = TRUE))
  testthat::expect_equal(KernelKnn(X[1:400, ], X[401:506, ], y[1:400], k = 7, weights_function = 'uniform', regression = TRUE),
                         KernelKnn(X[1:400, ], X[401:506, ], y[1:400], k = 7, regression = TRUE))
  D = as.matrix(stats::dist(X[1:60, ]))
  testthat::expect_equal(distMat.KernelKnn(D, NULL, y[1:60], k = 5, weights_function = 'uniform', regression = TRUE),
                         distMat.KernelKnn(D, NULL, y[1:60], k = 5, regression = TRUE))
  io = f3_data('ionosphere')
  xi = io[, -c(2, 35)]
  yi = as.numeric(io[, 35])
  testthat::expect_equal(KernelKnn(xi, NULL, yi, k = 5, weights_function = 'uniform', Levels = 1:2),
                         KernelKnn(xi, NULL, yi, k = 5, Levels = 1:2))
})


testthat::test_that("kernel weights equal the closed-form kernels below, at and above every bound of h, on rows with ties", {

  for (h in c(1e-7, 1e-6, 0.3, 0.5, 0.999999, 1, 1.5, 10)) {
    for (seed in 1:3) {
      D = f3_dist_rows(seed)
      for (w in f3_kernels) {
        W = FUN_kernels(w, D, h)
        testthat::expect_equal(dim(W), dim(D))
        testthat::expect_equal(unname(W), f3_ref_kernel(w, D, h), info = paste(w, h, seed))
        testthat::expect_equal(unname(rowSums(W)), rep(1, nrow(D)), info = paste(w, h, seed))
        if (w != 'silverman') testthat::expect_true(all(W >= 0), info = paste(w, h, seed))
        testthat::expect_equal(unname(W[1, ]), rep(1/5, 5), info = paste(w, h, seed))   # equal distances
        testthat::expect_equal(W[2, 1], W[2, 2])                                        # ties: equal weights
        testthat::expect_equal(W[2, 3], W[2, 4])
      }
    }
  }
})


testthat::test_that("compact kernels are 0 outside |u| <= 1 and fall back to equal weights when every weight is 0", {

  D = matrix(c(1, 2, 3, 4), 1)                          # scaled distances 0, 1/3, 2/3, 1
  for (w in f3_compact) {
    W = FUN_kernels(w, D, 0.5)                           # u > 1 for the two farthest
    testthat::expect_equal(W[1, 3:4], c(0, 0), info = w)
    testthat::expect_true(all(W[1, 1:2] > 0), info = w)
    testthat::expect_true(W[1, 1] >= W[1, 2], info = w)
    W = FUN_kernels(w, D, 1e-7)                          # h < eps: |u| > 1 for every neighbour
    testthat::expect_equal(unname(W[1, ]), rep(1/4, 4), info = w)
  }
  testthat::expect_equal(unname(FUN_kernels('uniform', D, 1e-6)[1, ]), c(1, 0, 0, 0))   # h = eps: only the nearest at |u| = 1
  testthat::expect_equal(unname(FUN_kernels('triangular', D, 1e-6)[1, ]), rep(1/4, 4))  # kernel 0 at |u| = 1: equal weights
  for (w in setdiff(f3_compact, 'uniform')) {            # h >= 1: decreasing weights, the farthest above 0 only for h > 1
    testthat::expect_true(all(diff(FUN_kernels(w, D, 1)[1, ]) < 0), info = w)
    testthat::expect_true(all(FUN_kernels(w, D, 1.5)[1, ] > 0), info = w)
  }
})


testthat::test_that("predictions with non-negative kernels stay within the neighbours' responses for h below, at and above 1", {

  B = f3_data('Boston')
  X = B[, -14]
  y = B[, 14]
  idx = knn.index.dist(X, NULL, k = 5)$train_knn_idx
  lo = apply(matrix(y[idx], nrow(idx)), 1, min)
  hi = apply(matrix(y[idx], nrow(idx)), 1, max)
  for (h in c(0.25, 0.5, 0.9, 1, 2)) {
    for (w in c('epanechnikov', 'triangular', 'tricube', 'biweight', 'cosine', 'uniform_triangular_ADD', 'biweight_triweight_MULT')) {
      p = KernelKnn(X, NULL, y, k = 5, h = h, weights_function = w, regression = TRUE)
      testthat::expect_true(all(p >= lo - 1e-9 & p <= hi + 1e-9), info = paste(w, h))
    }
  }
  io = f3_data('ionosphere')
  o = KernelKnn(io[, -c(2, 35)], NULL, as.numeric(io[, 35]), k = 5, weights_function = 'triangular', h = 0.5, Levels = 1:2)
  testthat::expect_true(all(o >= 0 & o <= 1 + 1e-12))
})


testthat::test_that("cosine and silverman follow their closed forms; the nearest neighbour gets the largest weight", {

  D = matrix(c(1, 2, 3), 1)
  s = c(0, 0.5, 1) - 1e-6
  K = (pi/4) * cos(pi * s / 2)
  testthat::expect_equal(unname(FUN_kernels('cosine', D, 1)[1, ]), K / sum(K))
  K = 0.5 * exp(-abs(s) / sqrt(2)) * sin(abs(s) / sqrt(2) + pi/4)
  testthat::expect_equal(unname(FUN_kernels('silverman', D, 1)[1, ]), K / sum(K))
  testthat::expect_equal(which.max(FUN_kernels('cosine', D, 1)[1, ]), 1)
  K = (1/sqrt(2 * pi)) * exp(-s^2 / 4)                    # gaussian and inverse are unchanged
  testthat::expect_equal(unname(FUN_kernels('gaussian', D, 1)[1, ]), K / sum(K))
  K = 1 / abs(s)
  testthat::expect_equal(unname(FUN_kernels('inverse', D, 1)[1, ]), K / sum(K))
})


testthat::test_that("a missing distance keeps its row NA and leaves the other rows unchanged", {

  D = rbind(c(1, 2, NA), c(1, 2, 3))
  W = FUN_kernels('gaussian', D, 1)
  testthat::expect_true(all(is.na(W[1, ])))
  testthat::expect_equal(unname(W[2, ]), f3_ref_kernel('gaussian', D[2, , drop = FALSE], 1)[1, ])
})


testthat::test_that("h must be a positive number", {

  B = f3_data('Boston')
  X = B[1:40, -14]
  y = B[1:40, 14]
  D = as.matrix(stats::dist(X))
  for (h in list(0, -1, -0.5, NA, c(1, 2), 'a')) {
    testthat::expect_error(KernelKnn(X, NULL, y, k = 3, h = h, weights_function = 'gaussian', regression = TRUE), 'h must be')
    testthat::expect_error(distMat.KernelKnn(D, NULL, y, k = 3, h = h, weights_function = 'gaussian', regression = TRUE), 'h must be')
  }
  testthat::expect_error(KernelKnnCV(X, y, k = 3, folds = 3, h = -1, weights_function = 'gaussian', regression = TRUE), 'h must be')
  testthat::expect_silent(KernelKnn(X, NULL, y, k = 3, h = 1e-7, weights_function = 'gaussian', regression = TRUE))
})


testthat::test_that("the unused vector helper normalized() is removed (normalized_rows() replaces it)", {

  ns = asNamespace('KernelKnn')
  testthat::expect_false(exists('normalized', envir = ns, inherits = FALSE))
  testthat::expect_true(exists('normalized_rows', envir = ns, inherits = FALSE))
})
