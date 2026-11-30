context("Neighbour search: self-exclusion, minimize = FALSE, ties, canberra")

# base-R reference: the k best candidates of each row of D, ties broken by the lower index
ref_knn <- function(D, k, rows = seq_len(nrow(D)), cand_fun = function(i) setdiff(seq_len(ncol(D)), i), minimize = TRUE) {
  idx <- t(vapply(rows, function(i) {
    cand <- cand_fun(i)
    key <- if (minimize) D[i, cand] else -D[i, cand]
    cand[order(key, cand)][seq_len(k)]
  }, numeric(k)))
  if (k == 1) idx <- matrix(idx, ncol = 1)
  dst <- matrix(D[cbind(rep(rows, k), as.vector(idx))], ncol = k)
  list(idx = unname(idx), dist = unname(dst))
}

ref_dist <- function(X, Q, method) {
  f <- switch(method,
              euclidean = function(a, b) sqrt(sum((a - b)^2)),
              manhattan = function(a, b) sum(abs(a - b)),
              canberra = function(a, b) { den <- abs(a) + abs(b); sum(abs(a - b)[den > 0] / den[den > 0]) })
  outer(seq_len(nrow(Q)), seq_len(nrow(X)), Vectorize(function(i, j) f(Q[i, ], X[j, ])))
}

int_data <- function(n, p, seed) {          # small integers: many exact ties and duplicate rows
  set.seed(seed)
  X <- matrix(sample(0:2, n * p, replace = TRUE), n, p)
  X[n, ] <- X[1, ]                          # an exact duplicate row
  X
}

test_that("train neighbours never include the row itself (iris has duplicate rows 102 and 143)", {
  X <- as.matrix(iris[, 1:4])
  for (k in c(1, 3, 10)) {
    r <- knn.index.dist(X, k = k, method = "euclidean")
    expect_false(any(vapply(1:150, function(i) i %in% r$train_knn_idx[i, ], logical(1))))
    ref <- ref_knn(ref_dist(X, X, "euclidean"), k)
    expect_equal(unname(r$train_knn_dist), ref$dist, tolerance = 1e-12)
  }
  r <- knn.index.dist(X, k = 3)$train_knn_idx
  expect_equal(r[143, 1], 102)
  expect_equal(r[102, 1], 143)
})

test_that("train and test neighbours equal the base-R reference on data with ties and duplicates, k at its limits", {
  for (n in 2:8) for (method in c("euclidean", "manhattan")) {
    X <- int_data(n, 3, seed = n)
    D <- ref_dist(X, X, method)
    for (k in unique(c(1, n - 1))) {
      if (k < 1) next
      r <- knn.index.dist(X, k = k, method = method)
      ref <- ref_knn(D, k)
      expect_equal(unname(r$train_knn_idx), ref$idx)
      expect_equal(unname(r$train_knn_dist), ref$dist, tolerance = 1e-12)
      Q <- X[c(1, n), , drop = FALSE]
      r <- knn.index.dist(X, TEST_data = Q, k = k, method = method)
      ref <- ref_knn(ref_dist(X, Q, method), k, cand_fun = function(i) seq_len(n))
      expect_equal(unname(r$test_knn_idx), ref$idx)
      expect_equal(unname(r$test_knn_dist), ref$dist, tolerance = 1e-12)
    }
  }
})

test_that("k bounds in C++: k = n - 1 (train) and k = n (test) work, one more gives an error, not a crash", {
  X <- int_data(6, 3, seed = 1)
  empty <- matrix(numeric(0), 0, 0)
  expect_equal(dim(knn_index_dist_rcpp(X, empty, k = 5, method = "euclidean", threads = 1, p = 2)$train_knn_idx), c(6, 5))
  expect_error(knn_index_dist_rcpp(X, empty, k = 6, method = "euclidean", threads = 1, p = 2))
  expect_error(knn_index_dist_rcpp(X, empty, k = 0, method = "euclidean", threads = 1, p = 2))
  r <- knn_index_dist_rcpp(X, X[1:2, ], k = 6, method = "euclidean", threads = 1, p = 2)
  expect_equal(unname(r$test_knn_idx), ref_knn(ref_dist(X, X[1:2, ], "euclidean"), 6, cand_fun = function(i) 1:6)$idx)
  expect_error(knn_index_dist_rcpp(X, X[1:2, ], k = 7, method = "euclidean", threads = 1, p = 2))
  expect_error(knn_index_dist_rcpp(X, X[1:2, ], k = 0, method = "euclidean", threads = 1, p = 2), "k must be greater than 0")
  D <- ref_dist(X, X, "euclidean")
  expect_equal(dim(DIST_MATRIX_knn(D, NULL, TRUE, 5, 1, TRUE)$train_knn_idx), c(6, 5))
  expect_error(DIST_MATRIX_knn(D, NULL, TRUE, 6, 1, TRUE))
  expect_error(DIST_MATRIX_knn(D, NULL, TRUE, 0, 1, TRUE), "k must be greater than 0")
  expect_error(DIST_MATRIX_knn(D, c(5, 6), TRUE, 0, 1, TRUE), "k must be greater than 0")
  expect_equal(dim(DIST_MATRIX_knn(D, c(5, 6), TRUE, 4, 1, TRUE)$test_knn_idx), c(2, 4))
  expect_error(DIST_MATRIX_knn(D, c(5, 6), TRUE, 5, 1, TRUE))
  expect_error(DIST_MATRIX_knn(D, c(0, 6), TRUE, 2, 1, TRUE))
  expect_error(DIST_MATRIX_knn(D, c(5, 7), TRUE, 2, 1, TRUE))
})

test_that("distance matrix, minimize = FALSE: each row keeps its most similar neighbour (reference: order())", {
  set.seed(1); A <- matrix(runif(36), 6); S <- crossprod(A); diag(S) <- 0
  r <- distMat.knn.index.dist(S, k = 2, minimize = FALSE)
  expect_equal(r$train_knn_idx[1, ], c(3, 6))
  ref <- ref_knn(S, 2, minimize = FALSE)
  expect_equal(unname(r$train_knn_idx), ref$idx)
  expect_equal(unname(r$train_knn_dist), ref$dist)
})

test_that("distance matrix neighbours equal the reference with ties, duplicates, Inf, NA diagonal, minimize both ways", {
  for (n in 3:8) {
    X <- int_data(n, 3, seed = 10 + n)
    D <- ref_dist(X, X, "manhattan")
    D[1, n - 1] <- D[n - 1, 1] <- Inf
    D_na_all <- D; diag(D_na_all) <- NA          # an all-NA diagonal is accepted by the R wrapper
    D_na <- D; diag(D_na)[1] <- NA               # a partly NA diagonal, sent straight to the C++ search
    for (minimize in c(TRUE, FALSE)) for (k in unique(c(1, n - 1))) {
      ref <- ref_knn(D, k, minimize = minimize)
      for (DM in list(D, D_na_all)) {
        r <- distMat.knn.index.dist(DM, k = k, minimize = minimize)
        expect_equal(unname(r$train_knn_idx), ref$idx)
        expect_equal(unname(r$train_knn_dist), ref$dist)
      }
      r <- KernelKnn:::DIST_MATRIX_knn(D_na, NULL, minimize, as.integer(k), 1L, TRUE)   # the row itself is skipped, so its diagonal value is never read
      expect_equal(unname(r$train_knn_idx), ref$idx)
      expect_equal(unname(r$train_knn_dist), ref$dist)
      ntr <- n - 2; tst <- (ntr + 1):n
      if (k <= ntr) {
        r <- distMat.knn.index.dist(D, TEST_indices = tst, k = k, minimize = minimize)
        ref <- ref_knn(D, k, rows = tst, cand_fun = function(i) seq_len(ntr), minimize = minimize)
        expect_equal(unname(r$test_knn_idx), ref$idx)
        expect_equal(unname(r$test_knn_dist), ref$dist)
      }
      r <- distMat.knn.index.dist(D, TEST_indices = tst, k = ntr, minimize = minimize)   # k at the training rows
      expect_true(all(r$test_knn_idx <= ntr))
    }
  }
})

test_that("the distance matrix passed in is not modified", {
  X <- int_data(7, 3, seed = 3); D <- ref_dist(X, X, "euclidean"); D0 <- D + 0
  invisible(distMat.knn.index.dist(D, TEST_indices = 6:7, k = 2))
  invisible(distMat.KernelKnn(D, y = as.numeric(1:7), k = 2, regression = TRUE))
  expect_identical(D, D0)
})

test_that("canberra drops 0/0 terms: equals stats::dist without zeros, the dropped-terms sum with zeros", {
  set.seed(2)
  X <- matrix(runif(40, 0.5, 3), 8)                       # no zeros: no term is dropped
  r <- knn.index.dist(X, TEST_data = X[1:2, ], k = 7, method = "canberra")
  D <- as.matrix(dist(X, method = "canberra"))
  for (i in 1:2) expect_equal(unname(r$test_knn_dist[i, ]), unname(D[i, r$test_knn_idx[i, ]]), tolerance = 1e-12)
  m <- rbind(c(0, 0, 1), c(0, 0, 1), c(5, 5, 5), c(0, 3, 0), c(1e-300, 0, 2))
  r <- knn.index.dist(m, TEST_data = m[1, , drop = FALSE], k = 4, method = "canberra")
  expect_equal(r$test_knn_dist[1, 1:2], c(0, 0))
  # stats::dist rescales by p / (number of terms kept); undo it to get the dropped-terms sum
  kept <- outer(1:5, 1:5, Vectorize(function(i, j) sum(abs(m[i, ]) + abs(m[j, ]) > 0)))
  ref <- as.matrix(dist(m, method = "canberra")) * kept / ncol(m)
  expect_equal(unname(r$test_knn_dist[1, ]), unname(ref[1, r$test_knn_idx[1, ]]), tolerance = 1e-12)
  expect_equal(unname(sort(ref[1, ])[1:4]),unname(r$test_knn_dist[1, ]), tolerance = 1e-12)
  z <- rbind(c(0, 0), c(0, 0), c(1, 1))                   # every term 0/0: distance 0
  expect_equal(knn.index.dist(z, k = 1, method = "canberra")$train_knn_dist[1:2, 1], c(0, 0))
  expect_equal(knn.index.dist(z, k = 2, method = "canberra")$train_knn_dist[1, ], c(0, 2))
})

test_that("1 thread and several threads give identical results", {
  X <- int_data(60, 4, seed = 5); y <- as.numeric(X[, 1] + X[, 2])
  for (method in c("euclidean", "manhattan", "canberra")) {
    a <- knn.index.dist(X, k = 7, method = method, threads = 1)
    b <- knn.index.dist(X, k = 7, method = method, threads = 4)
    expect_identical(a, b)
    a <- knn.index.dist(X[1:50, ], TEST_data = X[51:60, ], k = 7, method = method, threads = 1)
    b <- knn.index.dist(X[1:50, ], TEST_data = X[51:60, ], k = 7, method = method, threads = 4)
    expect_identical(a, b)
  }
  D <- ref_dist(X, X, "manhattan")
  for (minimize in c(TRUE, FALSE)) {
    expect_identical(distMat.knn.index.dist(D, k = 5, threads = 1, minimize = minimize),
                     distMat.knn.index.dist(D, k = 5, threads = 4, minimize = minimize))
    expect_identical(distMat.knn.index.dist(D, TEST_indices = 51:60, k = 5, threads = 1, minimize = minimize),
                     distMat.knn.index.dist(D, TEST_indices = 51:60, k = 5, threads = 4, minimize = minimize))
  }
  expect_identical(KernelKnn(X, y = y, k = 5, regression = TRUE, threads = 1),
                   KernelKnn(X, y = y, k = 5, regression = TRUE, threads = 4))
})

test_that("KernelKnn train predictions do not use the row's own response (duplicate rows)", {
  X <- int_data(30, 3, seed = 7); y <- as.numeric(seq_len(30))
  k <- 4
  ref <- ref_knn(ref_dist(X, X, "euclidean"), k)
  pred <- KernelKnn(X, TEST_data = NULL, y = y, k = k, method = "euclidean", regression = TRUE)
  expect_equal(as.vector(pred), rowMeans(matrix(y[ref$idx], ncol = k)))
})
