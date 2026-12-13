
# Neighbours, distances and predictions compared with a base-R reference (stats::dist() + order()).
# The data are continuous random numbers, so no two distances are equal (no ties) and no row is a duplicate.

f7_data = function(n = 40, n_test = 15, m = 4, seed = 1) {
  set.seed(seed)
  x = matrix(stats::rnorm(n * m), n, m)
  x_te = matrix(stats::rnorm(n_test * m), n_test, m)
  y = as.vector(x %*% seq_len(m) + stats::rnorm(n, sd = 0.1))
  y_class = as.numeric(y > stats::median(y)) + 1 + as.numeric(y > stats::quantile(y, 0.8))   # labels 1, 2, 3
  list(x = x, x_te = x_te, y = y, y_class = y_class)
}

# full distance matrix between the rows of a and b
f7_dist = function(a, b, method, p = 2) {
  ab = rbind(a, b)
  if (method %in% c('euclidean', 'manhattan', 'canberra', 'minkowski')) {
    D = as.matrix(stats::dist(ab, method = method, p = p))
  } else if (method == 'chebyshev') {
    D = as.matrix(stats::dist(ab, method = 'maximum'))
  } else if (method == 'braycurtis') {
    D = outer(seq_len(nrow(ab)), seq_len(nrow(ab)), Vectorize(function(i, j) sum(abs(ab[i, ] - ab[j, ])) / (sum(abs(ab[i, ])) + sum(abs(ab[j, ])))))
  } else if (method == 'pearson_correlation') {
    D = 1 - stats::cor(t(ab))
  }
  D[seq_len(nrow(a)), nrow(a) + seq_len(nrow(b)), drop = FALSE]
}

# k nearest neighbours: train-only (test = NULL, the row itself left out) or of the test rows among the train rows
f7_ref_knn = function(train, test = NULL, k, method = 'euclidean', p = 2) {
  if (is.null(test)) {
    D = f7_dist(train, train, method, p)
    diag(D) = Inf
  } else {
    D = t(f7_dist(train, test, method, p))     # rows: test, columns: train
  }
  idx = matrix(0L, nrow(D), k)
  dst = matrix(0, nrow(D), k)
  for (i in seq_len(nrow(D))) {
    idx[i, ] = order(D[i, ])[seq_len(k)]
    dst[i, ] = D[i, idx[i, ]]
  }
  list(idx = idx, dist = unname(dst))
}

f7_class_shares = function(lab_mat, levels) {
  t(apply(lab_mat, 1, function(r) sapply(levels, function(l) mean(r == l))))
}


testthat::test_that("knn.index.dist() (train only) gives the reference neighbours and distances for several metrics", {

  d = f7_data()
  # 'canberra' is left out: its formula is covered by the neighbour-search tests
  for (method in c('euclidean', 'manhattan', 'chebyshev', 'braycurtis', 'pearson_correlation')) {
    res = knn.index.dist(d$x, k = 5, method = method)
    ref = f7_ref_knn(d$x, k = 5, method = method)
    testthat::expect_equal(unname(res$train_knn_idx), ref$idx, info = method, ignore_attr = TRUE)
    testthat::expect_equal(unname(res$train_knn_dist), ref$dist, tolerance = 1e-10, info = method, ignore_attr = TRUE)
  }

  # minkowski with an explicit order and with the default p = k
  res = knn.index.dist(d$x, k = 4, method = 'minkowski', p = 3)
  ref = f7_ref_knn(d$x, k = 4, method = 'minkowski', p = 3)
  testthat::expect_equal(unname(res$train_knn_idx), ref$idx, ignore_attr = TRUE)
  testthat::expect_equal(unname(res$train_knn_dist), ref$dist, tolerance = 1e-10, ignore_attr = TRUE)

  res = knn.index.dist(d$x, k = 4, method = 'minkowski')
  ref = f7_ref_knn(d$x, k = 4, method = 'minkowski', p = 4)
  testthat::expect_equal(unname(res$train_knn_dist), ref$dist, tolerance = 1e-10, ignore_attr = TRUE)
})


testthat::test_that("knn.index.dist() with TEST_data gives the reference neighbours and distances", {

  d = f7_data()
  for (method in c('euclidean', 'manhattan', 'minkowski')) {
    res = knn.index.dist(d$x, d$x_te, k = 6, method = method, p = 3)        # p is used by 'minkowski' only
    ref = f7_ref_knn(d$x, d$x_te, k = 6, method = method, p = 3)
    testthat::expect_equal(unname(res$test_knn_idx), ref$idx, info = method, ignore_attr = TRUE)
    testthat::expect_equal(unname(res$test_knn_dist), ref$dist, tolerance = 1e-10, info = method, ignore_attr = TRUE)
  }
})


testthat::test_that("knn.index.dist() matches the reference at k = 1 and k = nrow(data) - 1", {

  d = f7_data(n = 25)
  n = nrow(d$x)
  for (k in c(1, 2, n - 1)) {
    res = knn.index.dist(d$x, k = k)
    ref = f7_ref_knn(d$x, k = k)
    testthat::expect_equal(unname(res$train_knn_idx), ref$idx, info = paste('train, k =', k), ignore_attr = TRUE)
    testthat::expect_equal(unname(res$train_knn_dist), ref$dist, tolerance = 1e-10, info = paste('train, k =', k), ignore_attr = TRUE)

    res = knn.index.dist(d$x, d$x_te, k = k)
    ref = f7_ref_knn(d$x, d$x_te, k = k)
    testthat::expect_equal(unname(res$test_knn_idx), ref$idx, info = paste('test, k =', k), ignore_attr = TRUE)
    testthat::expect_equal(unname(res$test_knn_dist), ref$dist, tolerance = 1e-10, info = paste('test, k =', k), ignore_attr = TRUE)
  }
})


testthat::test_that("distMat.knn.index.dist() gives the reference neighbours of a distance matrix", {

  d = f7_data()
  all_x = rbind(d$x, d$x_te)
  D = as.matrix(stats::dist(all_x))
  n = nrow(d$x)

  res = distMat.knn.index.dist(D, k = 5)
  ref = f7_ref_knn(all_x, k = 5)
  testthat::expect_equal(unname(res$train_knn_idx), ref$idx, ignore_attr = TRUE)
  testthat::expect_equal(unname(res$train_knn_dist), ref$dist, tolerance = 1e-10, ignore_attr = TRUE)

  te = n + seq_len(nrow(d$x_te))
  res = distMat.knn.index.dist(D, TEST_indices = te, k = 5)
  ref = f7_ref_knn(d$x, d$x_te, k = 5)
  testthat::expect_equal(unname(res$test_knn_idx), ref$idx, ignore_attr = TRUE)
  testthat::expect_equal(unname(res$test_knn_dist), ref$dist, tolerance = 1e-10, ignore_attr = TRUE)
})


testthat::test_that("KernelKnn() regression without a kernel is the mean response of the reference neighbours", {

  d = f7_data()
  n = nrow(d$x)
  for (k in c(1, 3, n - 1)) {
    ref = f7_ref_knn(d$x, k = k)
    pr = KernelKnn(d$x, NULL, d$y, k = k, regression = TRUE)
    testthat::expect_equal(as.vector(pr), rowMeans(matrix(d$y[ref$idx], ncol = k)), tolerance = 1e-12, info = paste('train, k =', k))

    ref = f7_ref_knn(d$x, d$x_te, k = k)
    pr = KernelKnn(d$x, d$x_te, d$y, k = k, regression = TRUE)
    testthat::expect_equal(as.vector(pr), rowMeans(matrix(d$y[ref$idx], ncol = k)), tolerance = 1e-12, info = paste('test, k =', k))
  }

  # manhattan, and a data frame input
  ref = f7_ref_knn(d$x, d$x_te, k = 4, method = 'manhattan')
  pr = KernelKnn(as.data.frame(d$x), as.data.frame(d$x_te), d$y, k = 4, method = 'manhattan', regression = TRUE)
  testthat::expect_equal(as.vector(pr), rowMeans(matrix(d$y[ref$idx], ncol = 4)), tolerance = 1e-12)
})


testthat::test_that("KernelKnn() with extrema = TRUE averages the reference neighbours 2 to k + 1 of k + 2", {

  d = f7_data()
  k = 5
  ref = f7_ref_knn(d$x, d$x_te, k = k + 2)
  pr = KernelKnn(d$x, d$x_te, d$y, k = k, regression = TRUE, extrema = TRUE)
  testthat::expect_equal(as.vector(pr), rowMeans(matrix(d$y[ref$idx[, 2:(k + 1)]], ncol = k)), tolerance = 1e-12)

  ref = f7_ref_knn(d$x, k = k + 2)
  pr = KernelKnn(d$x, NULL, d$y, k = k, regression = TRUE, extrema = TRUE)
  testthat::expect_equal(as.vector(pr), rowMeans(matrix(d$y[ref$idx[, 2:(k + 1)]], ncol = k)), tolerance = 1e-12)
})


testthat::test_that("KernelKnn() classification without a kernel gives the class shares of the reference neighbours", {

  d = f7_data()
  lev = 1:3
  for (k in c(1, 5)) {
    ref = f7_ref_knn(d$x, k = k)
    pr = KernelKnn(d$x, NULL, d$y_class, k = k, regression = FALSE, Levels = lev)
    testthat::expect_equal(unname(as.matrix(pr)), f7_class_shares(matrix(d$y_class[ref$idx], ncol = k), lev), tolerance = 1e-12, info = paste('train, k =', k))

    ref = f7_ref_knn(d$x, d$x_te, k = k)
    pr = KernelKnn(d$x, d$x_te, d$y_class, k = k, regression = FALSE, Levels = lev)
    testthat::expect_equal(unname(as.matrix(pr)), f7_class_shares(matrix(d$y_class[ref$idx], ncol = k), lev), tolerance = 1e-12, info = paste('test, k =', k))
  }
})


testthat::test_that("distMat.KernelKnn() predictions equal KernelKnn() and the reference on the same distances", {

  d = f7_data()
  all_x = rbind(d$x, d$x_te)
  D = as.matrix(stats::dist(all_x))
  n = nrow(d$x)
  te = n + seq_len(nrow(d$x_te))
  y_all = c(d$y, rep(0, length(te)))          # the response of the test rows is never used

  ref = f7_ref_knn(d$x, d$x_te, k = 5)
  pr = distMat.KernelKnn(D, TEST_indices = te, y = y_all, k = 5, regression = TRUE)
  testthat::expect_equal(as.vector(pr), rowMeans(matrix(d$y[ref$idx], ncol = 5)), tolerance = 1e-12)
  testthat::expect_equal(as.vector(pr), as.vector(KernelKnn(d$x, d$x_te, d$y, k = 5, regression = TRUE)), tolerance = 1e-12)

  yc_all = c(d$y_class, rep(1, length(te)))
  pr = distMat.KernelKnn(D, TEST_indices = te, y = yc_all, k = 5, regression = FALSE, Levels = 1:3)
  testthat::expect_equal(unname(as.matrix(pr)), f7_class_shares(matrix(d$y_class[ref$idx], ncol = 5), 1:3), tolerance = 1e-12)

  # train only on the distance matrix
  ref = f7_ref_knn(all_x, k = 4)
  pr = distMat.KernelKnn(D, y = c(d$y, d$y[seq_along(te)]), k = 4, regression = TRUE)
  testthat::expect_equal(as.vector(pr), rowMeans(matrix(c(d$y, d$y[seq_along(te)])[ref$idx], ncol = 4)), tolerance = 1e-12)
})


testthat::test_that("one thread and two threads give identical neighbours and predictions", {

  d = f7_data(n = 60)
  for (method in c('euclidean', 'canberra', 'mahalanobis')) {
    r1 = knn.index.dist(d$x, d$x_te, k = 7, method = method, threads = 1)
    r2 = knn.index.dist(d$x, d$x_te, k = 7, method = method, threads = 2)
    testthat::expect_identical(r1, r2, info = method)
    r1 = knn.index.dist(d$x, k = 7, method = method, threads = 1)
    r2 = knn.index.dist(d$x, k = 7, method = method, threads = 2)
    testthat::expect_identical(r1, r2, info = method)
  }
  p1 = KernelKnn(d$x, d$x_te, d$y, k = 5, regression = TRUE, threads = 1)
  p2 = KernelKnn(d$x, d$x_te, d$y, k = 5, regression = TRUE, threads = 2)
  testthat::expect_identical(p1, p2)
})
