
context("F8 small input fixes")

# tie-free numeric data (continuous random values)
f8_data = function(n = 30, p = 4, seed = 1) {
  set.seed(seed)
  matrix(rnorm(n * p), n, p)
}


#----------------------------------------------------------------- non-integer k in knn.index.dist()

testthat::test_that("knn.index.dist() rounds a non-integer k with a warning, as KernelKnn() does", {

  x = f8_data()

  testthat::expect_warning(out <- knn.index.dist(x, k = 2.7), "k is float and will be rounded to : 3")
  ref = knn.index.dist(x, k = 3)
  testthat::expect_equal(dim(out$train_knn_idx), c(30L, 3L))
  testthat::expect_equal(out, ref)

  testthat::expect_warning(out <- knn.index.dist(x, k = 2.2), "rounded to : 2")
  testthat::expect_equal(out, knn.index.dist(x, k = 2))

  testthat::expect_warning(out <- knn.index.dist(x, k = 1.4), "rounded to : 1")
  testthat::expect_equal(out, knn.index.dist(x, k = 1))

  # the default p = k is the rounded k (as in KernelKnn())
  testthat::expect_warning(out <- knn.index.dist(x, k = 2.7, method = 'minkowski'), "rounded")
  testthat::expect_equal(out, knn.index.dist(x, k = 3, method = 'minkowski', p = 3))

  # with TEST_data
  testthat::expect_warning(out <- knn.index.dist(x[1:20, ], TEST_data = x[21:30, ], k = 3.6), "rounded to : 4")
  testthat::expect_equal(out, knn.index.dist(x[1:20, ], TEST_data = x[21:30, ], k = 4))
})


testthat::test_that("knn.index.dist() rejects a k below 1 or one that rounds to nrow(data)", {

  x = f8_data(n = 6)

  testthat::expect_error(knn.index.dist(x, k = 0.6), "k must be of type integer")
  testthat::expect_error(suppressWarnings(knn.index.dist(x, k = 5.6)), "k must be of type integer")
  testthat::expect_error(suppressWarnings(knn.index.dist(x[1:5, ], TEST_data = x[6, , drop = FALSE], k = 4.5 + 0.1)), "k must be of type integer")
  testthat::expect_warning(out <- knn.index.dist(x, k = 4.6), "rounded to : 5")
  testthat::expect_equal(dim(out$train_knn_idx), c(6L, 5L))
})


#----------------------------------------------------------------- binary-data check of knn.index.dist()

testthat::test_that("knn.index.dist() binary check rejects non-binary columns and accepts constant 0/1 columns", {

  mb = cbind(c(0, 1, 2, 0, 1, 1), c(1, 0, 1, 0, 1, 0))           # a 2 in the first column
  mb2 = cbind(c(0, 1, 1, 0, 1, 1), 0)                              # a constant 0 column
  mb3 = cbind(c(0, 1, 1, 0, 1, 1), 1)                              # a constant 1 column

  for (meth in c('simple_matching_coefficient', 'jaccard_coefficient', 'Rao_coefficient')) {

    testthat::expect_error(knn.index.dist(mb, k = 2, method = meth), "require the data to be in binary form")
    testthat::expect_error(knn.index.dist(mb2, TEST_data = mb, k = 2, method = meth), "require the TEST_data to be in binary form")

    out = knn.index.dist(mb2, k = 2, method = meth)
    testthat::expect_equal(dim(out$train_knn_idx), c(6L, 2L))
    out = knn.index.dist(mb3, TEST_data = mb2, k = 2, method = meth)
    testthat::expect_equal(dim(out$test_knn_idx), c(6L, 2L))

    # the same answers as KernelKnn()
    testthat::expect_error(KernelKnn(mb, NULL, 1:6, k = 2, method = meth, regression = TRUE), "require the data to be in binary form")
    testthat::expect_length(KernelKnn(mb2, NULL, 1:6, k = 2, method = meth, regression = TRUE), 6)
  }
})


#----------------------------------------------------------------- character columns with transf_categ_cols = TRUE

testthat::test_that("transf_categ_cols = TRUE converts character columns as factor columns", {

  set.seed(1)
  d_chr = data.frame(a = rnorm(20), b = sample(c("x", "y", "z"), 20, TRUE), stringsAsFactors = FALSE)
  d_fac = d_chr
  d_fac$b = factor(d_fac$b)

  testthat::expect_equal(knn.index.dist(d_chr, k = 2, transf_categ_cols = TRUE),
                         knn.index.dist(d_fac, k = 2, transf_categ_cols = TRUE))

  testthat::expect_equal(knn.index.dist(d_chr[1:15, ], TEST_data = d_chr[16:20, ], k = 2, transf_categ_cols = TRUE),
                         knn.index.dist(d_fac[1:15, ], TEST_data = d_fac[16:20, ], k = 2, transf_categ_cols = TRUE))

  y = d_chr$a * 2 + 1
  testthat::expect_equal(KernelKnn(d_chr, NULL, y, k = 3, regression = TRUE, transf_categ_cols = TRUE),
                         KernelKnn(d_fac, NULL, y, k = 3, regression = TRUE, transf_categ_cols = TRUE))
  testthat::expect_equal(KernelKnn(d_chr[1:15, ], d_chr[16:20, ], y[1:15], k = 3, regression = TRUE, transf_categ_cols = TRUE),
                         KernelKnn(d_fac[1:15, ], d_fac[16:20, ], y[1:15], k = 3, regression = TRUE, transf_categ_cols = TRUE))

  # two character columns, one of them with 32 or more values (converted to numeric codes)
  set.seed(2)
  d2_chr = data.frame(a = rnorm(40), b = sample(c("x", "y"), 40, TRUE), c = sprintf("v%02d", sample(1:35, 40, TRUE)),
                      stringsAsFactors = FALSE)
  d2_fac = d2_chr
  d2_fac$b = factor(d2_fac$b)
  d2_fac$c = factor(d2_fac$c)
  testthat::expect_equal(knn.index.dist(d2_chr, k = 3, transf_categ_cols = TRUE),
                         knn.index.dist(d2_fac, k = 3, transf_categ_cols = TRUE))

  # a character matrix
  m_chr = cbind(sample(c("p", "q"), 20, TRUE), sample(c("r", "s", "t"), 20, TRUE))
  m_fac = data.frame(V1 = factor(m_chr[, 1]), V2 = factor(m_chr[, 2]))
  testthat::expect_equal(knn.index.dist(m_chr, k = 2, transf_categ_cols = TRUE),
                         knn.index.dist(m_fac, k = 2, transf_categ_cols = TRUE))

  # still an error without transf_categ_cols = TRUE
  testthat::expect_error(knn.index.dist(d_chr, k = 2), "Categorical columns present")
  testthat::expect_error(KernelKnn(d_chr, NULL, y, k = 3, regression = TRUE), "Categorical columns present")
})


#----------------------------------------------------------------- categorical-column check on a matrix

testthat::test_that("the categorical-column check does not visit every element of a matrix", {

  x = f8_data(n = 300, p = 10)
  y = x[, 1] + x[, 2]
  counter = new.env()
  counter$n = 0
  suppressMessages(trace("is.factor", tracer = bquote(assign("n", get("n", envir = .(counter)) + 1, envir = .(counter))),
                         print = FALSE, where = baseenv()))
  on.exit(suppressMessages(untrace("is.factor", where = baseenv())), add = TRUE)

  invisible(knn.index.dist(x, k = 3))
  n_idx = counter$n
  counter$n = 0
  invisible(KernelKnn(x, NULL, y, k = 3, regression = TRUE))
  n_kknn = counter$n
  counter$n = 0
  invisible(KernelKnn(x, NULL, y, k = 3, regression = TRUE, transf_categ_cols = TRUE))
  n_categ = counter$n
  counter$n = 0
  invisible(knn.index.dist(x, x[1:5, ], k = 3, transf_categ_cols = TRUE))
  n_categ_idx = counter$n

  suppressMessages(untrace("is.factor", where = baseenv()))

  # one call per element (3000) before; the matrix has a single type
  testthat::expect_lt(n_idx, 100)
  testthat::expect_lt(n_kknn, 100)
  testthat::expect_lt(n_categ, 100)
  testthat::expect_lt(n_categ_idx, 100)

  # a numeric matrix comes back unchanged from the categorical conversion
  testthat::expect_identical(KernelKnn:::func_categorical_preds(x), x)
  testthat::expect_equal(KernelKnn(x, NULL, y, k = 3, regression = TRUE, transf_categ_cols = TRUE),
                         KernelKnn(x, NULL, y, k = 3, regression = TRUE))

  # data frames keep the per-column check
  d = data.frame(x)
  d$X2 = factor(d$X2 > 0)
  testthat::expect_error(knn.index.dist(d, k = 3), "Categorical columns present")
  testthat::expect_error(KernelKnn(d, NULL, y, k = 3, regression = TRUE), "Categorical columns present")
})


#----------------------------------------------------------------- README URLs

testthat::test_that("README uses the canonical https CRAN and r-pkg.org URLs", {

  readme = testthat::test_path("..", "..", "README.md")
  testthat::skip_if_not(file.exists(readme), "README.md is not available (installed package)")
  txt = readLines(readme, warn = FALSE)

  testthat::expect_false(any(grepl("http://cran.r-project.org", txt, fixed = TRUE)))
  testthat::expect_false(any(grepl("http://(www\\.|cranlogs\\.)?r-pkg\\.org", txt)))
  testthat::expect_true(any(grepl("https://CRAN.R-project.org/package=KernelKnn", txt, fixed = TRUE)))
})
