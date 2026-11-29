
# stratified folds of class_folds() (used by KernelKnnCV() in classification)

f5_check_folds = function(spl, y, folds) {

  y = as.vector(y)
  n = length(y)

  testthat::expect_length(spl, folds)
  testthat::expect_identical(names(spl), paste0('fold_', 1:folds))

  # a partition of 1:n: no index twice, none missing
  testthat::expect_identical(sort(as.integer(unlist(spl))), seq_len(n))

  # fold sizes: floor or ceiling of n / folds
  sizes = sapply(spl, length)
  testthat::expect_true(all(sizes %in% c(floor(n / folds), ceiling(n / folds))))

  # each class: floor or ceiling of its size / folds in every fold
  for (cl in unique(y)) {
    n_cl = sum(y == cl)
    cnt = sapply(spl, function(idx) sum(y[idx] == cl))
    testthat::expect_true(all(cnt %in% c(floor(n_cl / folds), ceiling(n_cl / folds))),
                          info = paste0('class ', cl, ' (', n_cl, ' items), counts per fold: ', paste(cnt, collapse = ', ')))
  }
}


testthat::test_that("class_folds() stratifies an unsorted response (ionosphere)", {

  utils::data('ionosphere', package = 'KernelKnn', envir = environment())
  y = as.numeric(ionosphere[, 35])

  set.seed(1)
  spl = class_folds(5, as.factor(y))

  f5_check_folds(spl, y, 5)
})


testthat::test_that("property grid: partition, fold sizes and per-class counts for class sizes below, at and above folds", {

  # class sizes relative to folds: below (1, folds - 1), at (folds), multiple (2 * folds), between multiples (folds + 1, 2 * folds + 3)
  for (folds in c(2, 3, 5, 10)) {
    for (seed in 1:3) {
      set.seed(seed)
      sizes = c(1, max(folds - 1, 1), folds, 2 * folds, folds + 1, 2 * folds + 3)
      y = sample(rep(seq_along(sizes), times = sizes))           # unsorted labels
      spl = class_folds(folds, as.factor(y))
      f5_check_folds(spl, y, folds)
    }
  }
})


testthat::test_that("folds = n (one item per fold) and folds = 2 (the minimum)", {

  set.seed(2)
  y = sample(rep(1:3, times = c(4, 3, 5)))
  f5_check_folds(class_folds(length(y), as.factor(y)), y, length(y))
  f5_check_folds(class_folds(2, as.factor(y)), y, 2)
})


testthat::test_that("a fold or class with one item keeps that item (no index drawn from 1:x)", {

  y = c(1, 1, 2)

  for (seed in 1:20) {
    set.seed(seed)
    spl = class_folds(2, as.factor(y))
    testthat::expect_identical(sort(as.integer(unlist(spl))), 1:3, info = paste('seed', seed))
  }
})


testthat::test_that("the overlap check of class_folds() detects an index in two folds", {

  # a broken shuffle that puts index 1 into every group: the folds then overlap

  testthat::local_mocked_bindings(func_shuffle = function(vec, times = 10) c(1L, vec[-1]))

  testthat::expect_error(class_folds(3, as.factor(rep(1:2, 15))), "there is an intersection between the resulted indexes of the folds")
})


testthat::test_that("KernelKnnCV() uses stratified, reproducible folds", {

  utils::data('ionosphere', package = 'KernelKnn', envir = environment())
  X = ionosphere[, -c(2, 35)]
  y = as.numeric(ionosphere[, 35])

  out1 = suppressMessages(utils::capture.output(res1 <- KernelKnnCV(X, y, k = 5, folds = 5, regression = FALSE, Levels = unique(y), seed_num = 3)))
  out2 = suppressMessages(utils::capture.output(res2 <- KernelKnnCV(X, y, k = 5, folds = 5, regression = FALSE, Levels = unique(y), seed_num = 3)))

  f5_check_folds(res1$folds, y, 5)
  testthat::expect_identical(res1$folds, res2$folds)
  testthat::expect_identical(unname(sapply(res1$preds, nrow)), unname(sapply(res1$folds, length)))
})
