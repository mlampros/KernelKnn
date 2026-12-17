# Changelog

## KernelKnn 1.1.7

CRAN release: 2026-12-14

- I removed the `SystemRequirements` from the DESCRIPTION file.
- [`KernelKnn()`](https://mlampros.github.io/KernelKnn/reference/KernelKnn.md),
  [`KernelKnnCV()`](https://mlampros.github.io/KernelKnn/reference/KernelKnnCV.md),
  [`distMat.KernelKnn()`](https://mlampros.github.io/KernelKnn/reference/distMat.KernelKnn.md)
  and
  [`distMat.knn.index.dist()`](https://mlampros.github.io/KernelKnn/reference/distMat.knn.index.dist.md)
  now stop with a clear error when `k` (or `k + 2` with
  `extrema = TRUE`, or a `k` that is rounded up) exceeds the neighbours
  available; before, this could abort the R session. With
  `TEST_indices`, a `k` above the training rows or a `y` shorter than
  them now gives an error instead of NA predictions.
- With `extrema = TRUE` and `method = 'minkowski'`, the default order
  `p` is now `k`, as documented (it was `k + 2`). Results can change in
  this case.
- [`KernelKnn()`](https://mlampros.github.io/KernelKnn/reference/KernelKnn.md)
  and
  [`knn.index.dist()`](https://mlampros.github.io/KernelKnn/reference/knn.index.dist.md)
  now reject `Inf` and `-Inf` values in the data, which gave made-up
  distances before.
- [`distMat.KernelKnn()`](https://mlampros.github.io/KernelKnn/reference/distMat.KernelKnn.md)
  and
  [`distMat.knn.index.dist()`](https://mlampros.github.io/KernelKnn/reference/distMat.knn.index.dist.md)
  accept a diagonal that mixes zeros and NA’s, and reject any non-zero
  diagonal value (before, values such as 1 and -1 were accepted because
  they sum to zero).
- The documentation now says that classification returns a matrix of
  class probabilities, and the `TEST_indices` error message states the
  requirement correctly.
- The neighbour search now always leaves out the row itself: with
  duplicate rows a row could be its own neighbour, and
  [`distMat.KernelKnn()`](https://mlampros.github.io/KernelKnn/reference/distMat.KernelKnn.md)
  and
  [`distMat.knn.index.dist()`](https://mlampros.github.io/KernelKnn/reference/distMat.knn.index.dist.md)
  with `minimize = FALSE` dropped each row’s most similar neighbour.
  Neighbours at equal distance now come in index order, the `'canberra'`
  distance counts 0/0 terms as 0 (it counted them as 1; unlike
  [`stats::dist()`](https://rdrr.io/r/stats/dist.html), the sum is not
  rescaled for the terms left out), only the k nearest neighbours are
  sorted, and the distance matrix is no longer copied. Results can
  change.
- Kernel weights: a row of equal neighbour distances now gives equal
  weights (it gave NaN predictions), any kernel works with `k = 1` (it
  gave an error), the `'uniform'` kernel gives equal weights (it gave
  larger weights to farther neighbours), the compact kernels (uniform,
  triangular, epanechnikov, biweight, triweight, tricube, cosine) are 0
  outside their support, so `h < 1` no longer gives negative or rising
  weights, and `'cosine'` and `'silverman'` use their standard formulas.
  A non-positive `h` now gives an error. The formulas are listed in the
  details of
  [`KernelKnn()`](https://mlampros.github.io/KernelKnn/reference/KernelKnn.md).
  Results can change.
- Classification without a kernel (`weights_function = NULL`) in
  [`KernelKnn()`](https://mlampros.github.io/KernelKnn/reference/KernelKnn.md)
  and
  [`distMat.KernelKnn()`](https://mlampros.github.io/KernelKnn/reference/distMat.KernelKnn.md)
  now works with labels that are not exactly 1, 2, …, L (for example
  `Levels = c(1, 3)` or `2:4`), which gave a “subscript out of bounds”
  error, and computes the class probabilities faster (3.17 s to 0.005 s
  on a 20000 x 5 matrix of neighbour labels with 3 classes, best of 3
  runs). `Levels` must now contain exactly the unique labels of `y`: a
  label of `y` missing from `Levels` gives an error (before, it gave an
  error without a kernel and rows of probabilities that did not sum to 1
  with a kernel). Results for labels 1, …, L do not change. In
  [`distMat.KernelKnn()`](https://mlampros.github.io/KernelKnn/reference/distMat.KernelKnn.md)
  with `TEST_indices` and a `y` of length `nrow(DIST_mat)`, only the
  training values of `y` are checked and used, so the values of its test
  rows (a placeholder, `NA`, or a class absent from training) no longer
  give an error, and a `Levels` value found only in the test rows is
  rejected, as with a training-length `y`.
- [`KernelKnnCV()`](https://mlampros.github.io/KernelKnn/reference/KernelKnnCV.md)
  in classification now builds stratified folds whatever the order of
  `y`: each fold holds about the same share of every class (before, the
  folds were stratified only when `y` was sorted by class). The fold
  membership, and so the cross-validated predictions, can change.
- [`KernelKnnCV()`](https://mlampros.github.io/KernelKnn/reference/KernelKnnCV.md)
  no longer prints to the console: its progress lines are now messages
  (silenced by
  [`suppressMessages()`](https://rdrr.io/r/base/message.html)), the
  progress bar is shown only in interactive sessions, and the caller’s
  random number state is restored after the folds are drawn with
  `seed_num`. Results do not change.
- [`knn.index.dist()`](https://mlampros.github.io/KernelKnn/reference/knn.index.dist.md)
  now rounds a non-integer `k` with a warning, as
  [`KernelKnn()`](https://mlampros.github.io/KernelKnn/reference/KernelKnn.md)
  does (it was truncated, so `k = 2.7` gave 2 neighbours instead of 3),
  and its check for the binary methods now rejects columns with values
  other than 0 and 1 and accepts constant 0/1 columns. With
  `transf_categ_cols = TRUE`, character columns are now converted like
  factor columns (they gave an error). The categorical-column check of
  [`KernelKnn()`](https://mlampros.github.io/KernelKnn/reference/KernelKnn.md)
  and
  [`knn.index.dist()`](https://mlampros.github.io/KernelKnn/reference/knn.index.dist.md)
  no longer visits every element of a matrix (0.47 s to under 0.001 s on
  a 10000 x 20 matrix, best of 3 runs), and neither does the conversion
  with `transf_categ_cols = TRUE`, which returns a numeric matrix
  unchanged (0.98 s to under 0.001 s on the same matrix size, best of 3
  runs). Results can change for a non-integer `k` in
  [`knn.index.dist()`](https://mlampros.github.io/KernelKnn/reference/knn.index.dist.md),
  and a `k` that rounds up to `nrow(data)` now gives an error.
- I added tests that compare the neighbours, distances and predictions
  of
  [`knn.index.dist()`](https://mlampros.github.io/KernelKnn/reference/knn.index.dist.md),
  [`distMat.knn.index.dist()`](https://mlampros.github.io/KernelKnn/reference/distMat.knn.index.dist.md),
  [`KernelKnn()`](https://mlampros.github.io/KernelKnn/reference/KernelKnn.md)
  and
  [`distMat.KernelKnn()`](https://mlampros.github.io/KernelKnn/reference/distMat.KernelKnn.md)
  with a base R reference
  ([`stats::dist()`](https://rdrr.io/r/stats/dist.html) and
  [`order()`](https://rdrr.io/r/base/order.html)).

## KernelKnn 1.1.6

CRAN release: 2025-09-15

- I updated the `Makevars` and `Makevars.win` files by adding
  `-DARMA_USE_CURRENT` (see issue:
  <https://github.com/RcppCore/RcppArmadillo/issues/476>)
- I removed the `-mthreads` compilation option from the “Makevars.win”
  file
- I removed the “CXX_STD = CXX11” from the “Makevars” files, and the
  “\[\[Rcpp::plugins(cpp11)\]\]” from the “distance_metrics.cpp” file
  due to the following NOTE from CRAN, “NOTE Specified C++11: please
  drop specification unless essential” (see also:
  <https://www.tidyverse.org/blog/2023/03/cran-checks-compiled-code/#note-regarding-systemrequirements-c11>)

## KernelKnn 1.1.5

CRAN release: 2023-01-06

- I added the order *‘p’* of the “minkowski” method as a new parameter
  to the *‘KernelKnn()’*, *‘KernelKnnCV()’* and *‘knn.index.dist()’*
  functions. It defaults to ‘k’ (see
  <https://github.com/mlampros/KernelKnn/issues/9>)
- I added test cases for the *‘KernelKnn()’* and *‘knn.index.dist()’*
  functions

## KernelKnn 1.1.4

CRAN release: 2021-10-29

- The pull request 7 fixed a bug in the checking of the Levels argument
  (see <https://github.com/mlampros/KernelKnn/pull/7>)
- I fixed an omission of the column names in case of classification in
  the *KernelKnn()* and *distMat.KernelKnn()* functions (see
  <https://github.com/mlampros/KernelKnn/issues/8>)

## KernelKnn 1.1.3

CRAN release: 2021-09-29

- I updated the References section of the *switch.ops()* function in the
  *utils.R* file which explain how the combination of the kernels work
- I added an error case in all functions that make usage of the ‘Levels’
  parameter if the ‘Levels’ do not match the unique ‘y’ labels
- I removed the *distMat.KernelKnnCV()* function (and the
  *tests/test-dist_kernelknnCV.R* file) because based on the current
  implementation of the *distMat.KernelKnn()* function the
  *TEST_indices* parameter *must* consist of the *last indices* of the
  input *DIST_mat* distance matrix and this is not the case if we run
  cross-validation (see [issue
  5](https://github.com/mlampros/KernelKnn/issues/5))

## KernelKnn 1.1.2

CRAN release: 2021-05-04

- I’ve fixed an error in the *CITATION* file

## KernelKnn 1.1.1

CRAN release: 2021-05-03

- I’ve added the *CITATION* file in the *inst* directory

## KernelKnn 1.1.0

CRAN release: 2019-11-29

- I fixed the *“failure: the condition has length \> 1”* CRAN error
  which appeared mainly due to the misuse of the base *class()* function
  in multiple code snippets in the package (for more info on this matter
  see:
  <https://developer.r-project.org/Blog/public/2019/11/09/when-you-think-class.-think-again/index.html>)

## KernelKnn 1.0.9

CRAN release: 2019-04-14

I added a test case to check equality of the results between
*KernelKnnCV* and *distMat.KernelKnnCV* functions

## KernelKnn 1.0.8

CRAN release: 2018-01-16

I added the *DARMA_64BIT_WORD* flag in the Makevars file to allow the
package processing big datasets

## KernelKnn 1.0.7

CRAN release: 2017-11-30

I modified the *input_dist_mat* function of the *distance_metrics.cpp*
file due to a bug. I modified the *distMat.KernelKnn* function so that
it does not return an error if the rows of the *DIST_mat* distance
matrix is not equal to the length of *y* (added comments in the function
documentation).

## KernelKnn 1.0.6

CRAN release: 2017-10-30

In this version the following functions/parameters were added:

- *seed_num* : parameter in *KernelKnnCV* and *distMat.KernelKnnCV*
  cross-validation functions, which specifies the seed of R’s random
  number generator
- *distMat.KernelKnn* : this function performs kernel k-nearest-neighbor
  search by using a *distance matrix* as input
- *distMat.knn.index.dist* : this function returns the indices and
  distances for k-nearest neighbors using a distance matrix
- *distMat.KernelKnnCV* : this function performs cross-validated kernel
  k-nearest-neighbor search using a distance matrix as input

I also modified the *OpenMP* clauses of the .cpp file to address the
ASAN errors.

## KernelKnn 1.0.5

CRAN release: 2017-02-21

I removed *OpenImageR* and *irlba* as package dependencies. I also added
an *init.c* file in the *src* folder due to a change in CRAN submissions
for compiled code \[ *references* :
<http://stackoverflow.com/questions/42313373/r-cmd-check-note-found-no-calls-to-r-registerroutines-r-usedynamicsymbols>,
<https://github.com/RcppCore/Rcpp/issues/636> \]

## KernelKnn 1.0.4

CRAN release: 2017-02-10

I added a try-catch Rcpp function to make possible the calculation of
singular covariance matrices as sugggested in
<https://github.com/mlampros/KernelKnn/issues/1>

## KernelKnn 1.0.3

CRAN release: 2016-12-07

Reimplementation of the Rcpp function due to ASAN-memory-errors

## KernelKnn 1.0.2

CRAN release: 2016-09-08

I updated the Description file with a URL and a BugReports web-address.

## KernelKnn 1.0.1

CRAN release: 2016-07-11

Currently, Software platforms like OSX do not support openMP, thus I’ve
made openMP optional for all cpp functions.

## KernelKnn 1.0.0
