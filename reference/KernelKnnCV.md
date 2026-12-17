# kernel-k-nearest-neighbors using cross-validation

This function performs kernel k nearest neighbors regression and
classification using cross validation

## Usage

``` r
KernelKnnCV(
  data,
  y,
  k = 5,
  folds = 5,
  h = 1,
  method = "euclidean",
  weights_function = NULL,
  regression = F,
  transf_categ_cols = F,
  threads = 1,
  extrema = F,
  Levels = NULL,
  seed_num = 1,
  p = k
)
```

## Arguments

- data:

  a data frame or matrix

- y:

  a numeric vector (in classification the labels must be numeric from
  1:Inf)

- k:

  an integer specifying the k-nearest-neighbors

- folds:

  the number of cross validation folds (must be greater than 1)

- h:

  the bandwidth (applicable if the weights_function is not NULL,
  defaults to 1.0)

- method:

  a string specifying the method. Valid methods are 'euclidean',
  'manhattan', 'chebyshev', 'canberra', 'braycurtis',
  'pearson_correlation', 'simple_matching_coefficient', 'minkowski' (by
  default the order 'p' of the minkowski parameter equals k), 'hamming',
  'mahalanobis', 'jaccard_coefficient', 'Rao_coefficient'

- weights_function:

  there are various ways of specifying the kernel function. See the
  details section.

- regression:

  a boolean (TRUE,FALSE) specifying if regression or classification
  should be performed

- transf_categ_cols:

  a boolean (TRUE, FALSE) specifying if the categorical columns should
  be converted to numeric or to dummy variables

- threads:

  the number of cores to be used in parallel (openmp will be employed)

- extrema:

  if TRUE then the minimum and maximum values from the
  k-nearest-neighbors will be removed (can be thought as outlier
  removal)

- Levels:

  a numeric vector. In case of classification the unique levels of the
  response variable are necessary

- seed_num:

  a numeric value specifying the seed of the random number generator
  used to build the folds (the caller's random number state is restored
  on exit)

- p:

  a numeric value specifying the 'minkowski' order, i.e. if 'method' is
  set to 'minkowski'. This parameter defaults to 'k'

## Value

a list of length 2. The first sublist is a list of predictions (the
length of the list equals the number of the folds). The second sublist
is a list with the indices for each fold.

## Details

This function takes a number of arguments (including the number of
cross-validation-folds) and it returns predicted values and indices for
each fold. Progress is reported with message() (silence it with
suppressMessages()), and a progress bar is shown only in an interactive
session. There are three possible ways to specify the weights function,
1st option : if the weights_function is NULL then a simple
k-nearest-neighbor is performed. 2nd option : the weights_function is
one of 'uniform', 'triangular', 'epanechnikov', 'biweight', 'triweight',
'tricube', 'gaussian', 'cosine', 'logistic', 'gaussianSimple',
'silverman', 'inverse', 'exponential'. The 2nd option can be extended by
combining kernels from the existing ones (adding or multiplying). For
instance, I can multiply the tricube with the gaussian kernel by giving
'tricube_gaussian_MULT' or I can add the previously mentioned kernels by
giving 'tricube_gaussian_ADD'. 3rd option : a user defined kernel
function

The kernels are evaluated at u = (d - 1e-6) / h, where d are the k
neighbour distances of a row scaled to \[0, 1\] (0 for the nearest, 1
for the farthest, and 0 for all of them if the k distances are equal).
The compact kernels are 0 for \|u\| \> 1: uniform 1/2, triangular 1 -
\|u\|, epanechnikov (3/4)(1 - u^2), biweight (15/16)(1 - u^2)^2,
triweight (35/32)(1 - u^2)^3, tricube (70/81)(1 - \|u\|^3)^3 and cosine
(pi/4) cos(pi u / 2). The other kernels are gaussian (1 / sqrt(2 pi))
exp(-u^2 / 4), gaussianSimple exp(-u^2), logistic 1 / (exp(u) + 2 +
exp(-u)), silverman (1/2) exp(-\|u\| / sqrt(2)) sin(\|u\| / sqrt(2) +
pi/4), inverse 1 / \|u\| and exponential exp(-\|u\|). The weights of a
row are its kernel values divided by their sum; if all of them are 0 (a
compact kernel with a small h), the k neighbours get equal weights. The
bandwidth h must be a positive number.

## Author

Lampros Mouselimis

## Examples

``` r

if (FALSE) { # \dontrun{
data(ionosphere)

X = ionosphere[, -c(2, ncol(ionosphere))]
y = as.numeric(ionosphere[, ncol(ionosphere)])

out = KernelKnnCV(X, y, k = 5, folds = 3, regression = FALSE, Levels = unique(y))
} # }
```
