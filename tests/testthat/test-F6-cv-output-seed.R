
# KernelKnnCV() must not print to stdout and must leave the caller's random number state as it was

f6_data = function() {
  data(Boston, package = 'KernelKnn', envir = environment())
  list(x = Boston[1:120, -14], y = Boston[1:120, 14])
}


testthat::test_that("KernelKnnCV() writes nothing to stdout (regression and classification)", {

  d = f6_data()
  out = utils::capture.output(res <- suppressMessages(KernelKnnCV(d$x, d$y, k = 3, folds = 3, regression = TRUE)))
  testthat::expect_identical(out, character(0))
  testthat::expect_length(res$preds, 3)

  yc = as.numeric(d$y > stats::median(d$y)) + 1
  out_c = utils::capture.output(res_c <- suppressMessages(KernelKnnCV(d$x, yc, k = 3, folds = 3, regression = FALSE, Levels = c(1, 2))))
  testthat::expect_identical(out_c, character(0))
  testthat::expect_length(res_c$preds, 3)
})


testthat::test_that("the progress messages of KernelKnnCV() are messages that suppressMessages() silences", {

  d = f6_data()
  testthat::expect_message(KernelKnnCV(d$x, d$y, k = 3, folds = 3, regression = TRUE), "cross-validation starts")
  msgs = character(0)
  withCallingHandlers(invisible(KernelKnnCV(d$x, d$y, k = 3, folds = 3, regression = TRUE)),
                      message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
  testthat::expect_true(any(grepl("time to complete", msgs)))
})


testthat::test_that("KernelKnnCV() restores the caller's random number state", {

  d = f6_data()

  set.seed(123)
  seed_before = get(".Random.seed", envir = globalenv())
  invisible(suppressMessages(KernelKnnCV(d$x, d$y, k = 3, folds = 3, regression = TRUE, seed_num = 1)))
  testthat::expect_true(identical(get(".Random.seed", envir = globalenv()), seed_before))

  # the next random draw is the one the caller would have had without the call
  set.seed(123)
  ref = stats::runif(3)
  set.seed(123)
  invisible(suppressMessages(KernelKnnCV(d$x, d$y, k = 3, folds = 3, regression = TRUE, seed_num = 5)))
  testthat::expect_identical(stats::runif(3), ref)

  # classification too
  yc = as.numeric(d$y > stats::median(d$y)) + 1
  set.seed(77)
  seed_before = get(".Random.seed", envir = globalenv())
  invisible(suppressMessages(KernelKnnCV(d$x, yc, k = 3, folds = 3, regression = FALSE, Levels = c(1, 2))))
  testthat::expect_true(identical(get(".Random.seed", envir = globalenv()), seed_before))
})


testthat::test_that("KernelKnnCV() leaves no .Random.seed behind if the caller had none", {

  d = f6_data()
  had_seed = exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (had_seed) saved = get(".Random.seed", envir = globalenv())
  on.exit(if (had_seed) assign(".Random.seed", saved, envir = globalenv()), add = TRUE)

  if (had_seed) rm(".Random.seed", envir = globalenv())
  invisible(suppressMessages(KernelKnnCV(d$x, d$y, k = 3, folds = 3, regression = TRUE)))
  testthat::expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
})


testthat::test_that("the folds still depend only on seed_num (same folds for the same seed, others for another)", {

  d = f6_data()
  set.seed(1)
  ref_folds = regr_folds(3, d$y)

  set.seed(999)
  r1 = suppressMessages(KernelKnnCV(d$x, d$y, k = 3, folds = 3, regression = TRUE, seed_num = 1))
  testthat::expect_identical(r1$folds, ref_folds)

  r2 = suppressMessages(KernelKnnCV(d$x, d$y, k = 3, folds = 3, regression = TRUE, seed_num = 1))
  testthat::expect_identical(r2$folds, r1$folds)
  testthat::expect_identical(r2$preds, r1$preds)

  r3 = suppressMessages(KernelKnnCV(d$x, d$y, k = 3, folds = 3, regression = TRUE, seed_num = 2))
  testthat::expect_false(identical(r3$folds, r1$folds))
})
