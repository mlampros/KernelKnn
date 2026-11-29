
# Unweighted class probabilities: labels are mapped to columns by value, the Levels check works in
# both directions, and the probabilities are computed per level instead of one table() per row.

# base-R reference: the share of the k neighbours' labels equal to each sorted level
f4_reference_probs = function(labels_mat, Levels) {
  Levels = sort(Levels)
  out = matrix(0, nrow(labels_mat), length(Levels))
  for (i in seq_len(nrow(labels_mat))) {
    for (j in seq_along(Levels)) {
      out[i, j] = sum(labels_mat[i, ] == Levels[j]) / ncol(labels_mat)
    }
  }
  out
}

f4_X = as.matrix(iris[, 1:4])
f4_y = as.numeric(iris$Species)                        # 1, 2, 3


testthat::test_that("unweighted probabilities map non-contiguous and shifted labels to their own columns", {

  idx = knn.index.dist(f4_X, TEST_data = NULL, k = 5, method = 'euclidean', threads = 1)$train_knn_idx

  label_sets = list(c(1, 3), 2:4, c(2, 5, 9), c(1, 2, 3))

  for (lv in label_sets) {

    y_lv = lv[f4_y %% length(lv) + 1]                  # every level is used

    res = KernelKnn(f4_X, TEST_data = NULL, y_lv, k = 5, regression = FALSE, Levels = lv)

    ref = f4_reference_probs(matrix(y_lv[idx], ncol = 5), lv)

    testthat::expect_equal(unname(res), ref)
    testthat::expect_equal(colnames(res), paste0('class_', sort(lv)))
  }
})


testthat::test_that("unweighted probabilities with TEST_data and distMat.KernelKnn() map labels by value", {

  y_lv = c(2, 5, 9)[f4_y]
  tr = seq(1, 150, by = 2)
  te = seq(2, 150, by = 2)

  idx = knn.index.dist(f4_X[tr, ], TEST_data = f4_X[te, ], k = 4, method = 'euclidean', threads = 1)$test_knn_idx
  res = KernelKnn(f4_X[tr, ], TEST_data = f4_X[te, ], y_lv[tr], k = 4, regression = FALSE, Levels = c(9, 2, 5))
  testthat::expect_equal(unname(res), f4_reference_probs(matrix(y_lv[tr][idx], ncol = 4), c(2, 5, 9)))

  D = as.matrix(dist(f4_X))
  idx_d = distMat.knn.index.dist(D, TEST_indices = NULL, k = 4, threads = 1, minimize = TRUE)$train_knn_idx
  res_d = distMat.KernelKnn(D, TEST_indices = NULL, y_lv, k = 4, regression = FALSE, Levels = c(2, 5, 9))
  testthat::expect_equal(unname(res_d), f4_reference_probs(matrix(y_lv[idx_d], ncol = 4), c(2, 5, 9)))
})


testthat::test_that("a single class gives probability 1 in its column", {

  y7 = rep(7, 150)
  res = KernelKnn(f4_X, TEST_data = NULL, y7, k = 3, regression = FALSE, Levels = 7)
  testthat::expect_equal(dim(res), c(150L, 1L))
  testthat::expect_true(all(res == 1))
})


testthat::test_that("labels 1..L give the same probabilities as before (equal to the base-R reference)", {

  for (k in c(1, 5, 149)) {

    idx = knn.index.dist(f4_X, TEST_data = NULL, k = k, method = 'euclidean', threads = 1)$train_knn_idx
    res = KernelKnn(f4_X, TEST_data = NULL, f4_y, k = k, regression = FALSE, Levels = 1:3)
    testthat::expect_equal(unname(res), f4_reference_probs(matrix(f4_y[idx], ncol = k), 1:3))
  }
})


testthat::test_that("Levels must equal the unique labels of y in both directions", {

  msg = "The specified 'Levels' must match the unique 'y' labels!"

  # y has a label missing from Levels: unweighted and weighted paths, both functions
  testthat::expect_error(KernelKnn(f4_X, TEST_data = NULL, f4_y, k = 5, regression = FALSE, Levels = c(1, 2)), msg, fixed = TRUE)
  testthat::expect_error(KernelKnn(f4_X, TEST_data = NULL, f4_y, k = 5, regression = FALSE, weights_function = 'gaussian',
                                   Levels = c(1, 2)), msg, fixed = TRUE)
  D = as.matrix(dist(f4_X))
  testthat::expect_error(distMat.KernelKnn(D, TEST_indices = NULL, f4_y, k = 5, regression = FALSE, Levels = c(1, 3)), msg, fixed = TRUE)
  testthat::expect_error(distMat.KernelKnn(D, TEST_indices = NULL, f4_y, k = 5, regression = FALSE, weights_function = 'gaussian',
                                           Levels = c(2, 3)), msg, fixed = TRUE)

  # Levels has a label missing from y (rejected before as well)
  testthat::expect_error(KernelKnn(f4_X, TEST_data = NULL, f4_y, k = 5, regression = FALSE, Levels = 1:4), msg, fixed = TRUE)
  testthat::expect_error(distMat.KernelKnn(D, TEST_indices = NULL, f4_y, k = 5, regression = FALSE, Levels = 1:4), msg, fixed = TRUE)

  # disjoint sets
  testthat::expect_error(KernelKnn(f4_X, TEST_data = NULL, f4_y, k = 5, regression = FALSE, Levels = 4:6), msg, fixed = TRUE)

  # the same set in another order or with labels repeated in y is accepted
  testthat::expect_silent(KernelKnn(f4_X, TEST_data = NULL, f4_y, k = 5, regression = FALSE, Levels = c(3, 1, 2)))
})


testthat::test_that("property grid: probabilities are in [0, 1], rows sum to 1 and equal the reference", {

  set.seed(4)

  level_sets = list(1:3, c(1, 3), c(2, 5, 9), 7, c(4, 1, 10, 6))

  for (lv in level_sets) {
    for (k in c(1, 2, 5, 30)) {

      DF = matrix(lv[sample.int(length(lv), 40 * k, replace = TRUE)], nrow = 40, ncol = k)   # sample(7) would mean 1:7
      res = KernelKnn:::func_tbl_dist(DF, sort(lv))

      testthat::expect_equal(dim(res), c(40L, length(lv)))
      testthat::expect_true(all(res >= 0 & res <= 1))
      testthat::expect_equal(rowSums(res), rep(1, 40))
      testthat::expect_equal(res, f4_reference_probs(DF, lv))
    }
  }
})


testthat::test_that("func_tbl_dist() does not loop over rows with table() (much faster than a per-row table())", {

  set.seed(1)
  n = 3000
  DF = matrix(sample(1:3, n * 5, replace = TRUE), nrow = n, ncol = 5)

  per_row_table = function(DF) {
    mat = matrix(0, nrow(DF), 3)
    for (i in seq_len(nrow(DF))) {
      tmp = prop.table(table(DF[i, ]))
      mat[i, as.numeric(names(tmp))] = tmp
    }
    mat
  }

  t_ref = min(replicate(3, system.time(per_row_table(DF))[["elapsed"]]))
  t_new = min(replicate(3, system.time(KernelKnn:::func_tbl_dist(DF, 1:3))[["elapsed"]]))

  testthat::expect_equal(KernelKnn:::func_tbl_dist(DF, 1:3), per_row_table(DF))
  testthat::expect_lt(t_new, 0.2 * t_ref)
})


testthat::test_that("distMat.KernelKnn() with TEST_indices and a full-length y uses only its training labels", {

  # documented: with TEST_indices "a y of length nrow(DIST_mat) is also accepted; only its training
  # values are used", so a full-length y must give exactly the result of its training part
  D = as.matrix(stats::dist(f4_X))
  test_idx = 101:150                          # all of class 3 in iris
  n_tr = 100
  msg = "The specified 'Levels' must match the unique 'y' labels!"

  for (wf in list(NULL, "gaussian", function(W) W)) {
    ks = if (is.null(wf)) c(1, 5, n_tr - 1) else c(2, 5, n_tr - 1)     # k = 1 with a kernel is not this test's subject
    for (k in ks) {

      # test rows hold a label (3) that the training rows do not have
      ref = distMat.KernelKnn(D, TEST_indices = test_idx, f4_y[1:n_tr], k = k, weights_function = wf, regression = FALSE, Levels = 1:2)
      full = distMat.KernelKnn(D, TEST_indices = test_idx, f4_y, k = k, weights_function = wf, regression = FALSE, Levels = 1:2)
      testthat::expect_equal(full, ref)
      testthat::expect_equal(unname(rowSums(full)), rep(1, length(test_idx)))

      # placeholder test labels (NA, 0) are never used either
      for (ph in c(NA, 0)) {
        y_ph = f4_y
        y_ph[test_idx] = ph
        testthat::expect_equal(distMat.KernelKnn(D, TEST_indices = test_idx, y_ph, k = k, weights_function = wf, regression = FALSE, Levels = 1:2), ref)
      }

      # a level present only in the test part is rejected, as with the training-length y
      testthat::expect_error(distMat.KernelKnn(D, TEST_indices = test_idx, f4_y[1:n_tr], k = k, weights_function = wf, regression = FALSE, Levels = 1:3), msg, fixed = TRUE)
      testthat::expect_error(distMat.KernelKnn(D, TEST_indices = test_idx, f4_y, k = k, weights_function = wf, regression = FALSE, Levels = 1:3), msg, fixed = TRUE)
    }
  }

  # regression: the test part of a full-length y is ignored as well
  y_reg = iris$Sepal.Length
  ref_reg = distMat.KernelKnn(D, TEST_indices = test_idx, y_reg[1:n_tr], k = 5, regression = TRUE)
  y_reg[test_idx] = NA
  testthat::expect_equal(distMat.KernelKnn(D, TEST_indices = test_idx, y_reg, k = 5, regression = TRUE), ref_reg)

  # a training label missing from Levels is still rejected with a full-length y
  testthat::expect_error(distMat.KernelKnn(D, TEST_indices = 121:150, f4_y, k = 5, regression = FALSE, Levels = 1:2), msg, fixed = TRUE)
})
