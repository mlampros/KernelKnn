# define ARMA_WARN_LEVEL 0
# include <RcppArmadillo.h>
# include <algorithm>
# include <cmath>
# include <vector>
// [[Rcpp::depends("RcppArmadillo")]]
// [[Rcpp::plugins(openmp)]]


#ifdef _OPENMP
#include <omp.h>
#endif



// return data struct
//

struct return_data {

  arma::mat knn_idx;

  arma::mat knn_dist;
};



// kernelknn-class
//


class kernelKnn {

  private:

    arma::mat knn_indices;

    arma::mat knn_distances;

  public:

    kernelKnn() { }


    // inner loop [ no difference between threaded and non-threaded version for the 'inner_loop' method (parallelization) ]
    //

    arma::rowvec inner_loop(arma::mat& MATRIX_1st, arma::mat& MATRIX_2nd, int i, int ITERS, int k, std::string& method, arma::mat& cov_mat, double p, double eps = 1.0e-6) {


      arma::rowvec tmp_out = arma::zeros<arma::rowvec>(ITERS);


      for (int j = 0; j < ITERS; j++) {                                                                                                                                                        // http://scikit-learn.org/stable/modules/generated/sklearn.neighbors.DistanceMetric.html

        double tmp_idx;

        if (method == "euclidean") {

          tmp_idx = std::sqrt(arma::as_scalar(arma::accu(arma::square((MATRIX_1st.row(j) - MATRIX_2nd.row(i))))));
        }

        else if (method == "manhattan") {

          tmp_idx = arma::as_scalar(arma::accu(arma::abs((MATRIX_1st.row(j) - MATRIX_2nd.row(i)))));
        }

        else if (method == "chebyshev") {

          tmp_idx = arma::as_scalar(max(arma::abs((MATRIX_1st.row(j) - MATRIX_2nd.row(i)))));
        }

        else if (method == "canberra") {

          tmp_idx = 0.0;                                           // sum of |x - y| / (|x| + |y|) over the terms with a non-zero denominator (0/0 terms count as 0; unlike stats::dist, the sum is not rescaled)

          for (unsigned int t = 0; t < MATRIX_1st.n_cols; t++) {

            double x = MATRIX_1st(j, t), y = MATRIX_2nd(i, t);

            double denom = std::abs(x) + std::abs(y);

            if (denom > 0.0) {

              tmp_idx += std::abs(x - y) / denom;
            }
          }
        }

        else if (method == "braycurtis") {

          tmp_idx = arma::as_scalar(arma::accu(arma::abs((MATRIX_1st.row(j) - MATRIX_2nd.row(i))))/(arma::accu(arma::abs(MATRIX_1st.row(j))) + arma::accu(arma::abs(MATRIX_2nd.row(i)))));
        }

        else if (method == "pearson_correlation") {

          tmp_idx = arma::as_scalar(1.0 - arma::cor(MATRIX_1st.row(j), MATRIX_2nd.row(i)));
        }

        else if (method == "simple_matching_coefficient") {

          double a = eps;
          double d = eps;

          for (unsigned int t = 0; t < MATRIX_1st.row(j).n_elem; t++) {

            if (MATRIX_1st.row(j)(t) == 1 && MATRIX_2nd.row(i)(t) == 1) {

              a += 1.0;}

            if (MATRIX_1st.row(j)(t) == 0 && MATRIX_2nd.row(i)(t) == 0) {

              d += 1.0;
            }
          }

          tmp_idx = 1.0 - ((a + d) / MATRIX_1st.row(j).n_elem);
        }

        else if (method == "minkowski") {                                                                                                       // by default the order of the minkowski parameter equals k

          tmp_idx = std::pow(arma::as_scalar(arma::accu(arma::pow(arma::abs((MATRIX_1st.row(j) - MATRIX_2nd.row(i))), p))), 1.0/p);
        }

        else if (method == "hamming") {                                                                                                          // for binary data

          tmp_idx = arma::as_scalar(accu(MATRIX_1st.row(j) != MATRIX_2nd.row(i))/(MATRIX_1st.row(j).n_elem * 1.0));
        }

        else if (method == "mahalanobis") {                                                                                                       // first create covariance matrix from data

          tmp_idx = arma::as_scalar(std::sqrt(arma::as_scalar(((MATRIX_1st.row(j) - MATRIX_2nd.row(i)) * cov_mat) * (MATRIX_1st.row(j) - MATRIX_2nd.row(i)).t())));
        }

        else if (method == "jaccard_coefficient") {                                                                                                // for binary data

          double a = eps;
          double b = eps;
          double c = eps;

          for (unsigned int t = 0; t < MATRIX_1st.row(j).n_elem; t++) {

            if (MATRIX_1st.row(j)(t) == 1 && MATRIX_2nd.row(i)(t) == 1) {

              a += 1.0;}

            if (MATRIX_1st.row(j)(t) == 1 && MATRIX_2nd.row(i)(t) == 0) {

              b += 1.0;}

            if (MATRIX_1st.row(j)(t) == 0 && MATRIX_2nd.row(i)(t) == 1) {

              c += 1.0;
            }
          }

          tmp_idx = 1.0 - (a / (a + b + c));
        }

        else if (method == "Rao_coefficient") {                                                                                     // for binary data

          double a = eps;

          for (unsigned int t = 0; t < MATRIX_1st.row(j).n_elem; t++) {

            if (MATRIX_1st.row(j)(t) == 1 && MATRIX_2nd.row(i)(t) == 1) {

              a += 1.0;
            }
          }

          tmp_idx = 1.0 - (a / MATRIX_1st.row(j).n_elem);
        }

        else {

          tmp_idx = 0;                                             // default = 0; create exceptions in R, so that tmp_idx is never 0;
        }

        if ( tmp_idx != tmp_idx ) {                                // handling of NAs, if NaN then distance 1.0 [  NaN will compare false to everything, including itself ], http://stackoverflow.com/questions/11569337/using-an-if-statement-to-switch-nan-values-in-an-array-to-0-0]

          tmp_out(j) = 1.0;
        }

        else {

          tmp_out(j) = tmp_idx;
        }
      }

      return tmp_out;
    }


    // calculate the 'inverse' AND in case of exception the 'Moore-Penrose pseudo-inverse' of the covariance matrix FOR the 'mahalanobis' distance
    // https://github.com/mlampros/KernelKnn/issues/1
    //

    arma::mat INV_EXC(arma::mat cov_data) {

      arma::mat inv_tmp;

      try {

        inv_tmp = arma::inv(arma::cov(cov_data));
      }

      catch(...) {

        Rcpp::warning("the input matrix seems singular. The Moore-Penrose pseudo-inverse of the covariance matrix will be calculated");
      }

      if (inv_tmp.empty()) {

        inv_tmp = arma::pinv(arma::cov(cov_data));
      }

      return inv_tmp;
    }


    // put the k best of the candidate indices 'cand' first, in order (lowest distances if 'is_min', else highest).
    // Ties are broken by the lower index (as R's order()), NaN values come last. Requires 1 <= k <= cand.size().
    //

    static void select_k(const double *dist, std::vector<arma::uword>& cand, int k, bool is_min) {

      auto cmp = [dist, is_min](arma::uword a, arma::uword b) {

        double da = dist[a], db = dist[b];

        bool na = std::isnan(da), nb = std::isnan(db);

        if (na != nb) return nb;                                         // a non-NaN value comes before a NaN

        if (!na && da != db) return is_min ? (da < db) : (da > db);

        return a < b;
      };

      std::partial_sort(cand.begin(), cand.begin() + k, cand.end(), cmp);
    }


    // train-data-input-only
    //

    void train_only(arma::mat& MATRIX, int k, std::string& method, int threads, double p, double eps = 1.0e-6) {

      #ifdef _OPENMP
      omp_set_num_threads(threads);
      #endif

      unsigned int COLS = MATRIX.n_cols;

      arma::mat cov_mat(COLS, COLS);

      if (method == "mahalanobis") {

        cov_mat = INV_EXC(MATRIX);
      }

      int ITERS = MATRIX.n_rows;

      if (k < 1 || k > ITERS - 1) {                                                                     // checked on the main thread, before the parallel loop

        Rcpp::stop("k must be greater than 0 and less than the number of rows of the data");
      }

      knn_indices.set_size(ITERS, k);                                                                   // loop to calculate the distances for the TRAIN data [ MATRIX ]

      knn_distances.set_size(ITERS, k);

      int i,f;

      #ifdef _OPENMP
      #pragma omp parallel for schedule(static) shared(ITERS, p, eps, cov_mat, method, k, MATRIX) private(i, f)
      #endif
      for (i = 0; i < ITERS; i++) {

        arma::rowvec tmp_out = inner_loop(MATRIX, MATRIX, i, ITERS, k, method, cov_mat, p, eps);

        std::vector<arma::uword> cand;                                                                  // every row except the row itself (explicitly excluded, also when a duplicate row is at distance 0)

        cand.reserve(ITERS - 1);

        for (int j = 0; j < ITERS; j++) {

          if (j != i) cand.push_back(j);
        }

        select_k(tmp_out.memptr(), cand, k, true);

        for (f = 0; f < k; f++) {

          arma::uword IDX_subset_iter = cand[f];

          knn_indices(i,f) = IDX_subset_iter + 1;                                                       // 'knn_indices', 'knn_distances' : class-members, each thread writes only its own rows i

          knn_distances(i,f) = tmp_out[IDX_subset_iter];
        }
      }
    }


    // test-data-only
    //

    void test_only(arma::mat& MATRIX, arma::mat& TEST_DATA, int k, std::string& method, int threads, double p, double eps = 1.0e-6) {

      #ifdef _OPENMP
      omp_set_num_threads(threads);
      #endif

      unsigned int COLS = MATRIX.n_cols;

      arma::mat cov_mat(COLS, COLS);

      if (method == "mahalanobis") {

        cov_mat = INV_EXC(arma::join_vert(MATRIX, TEST_DATA));
      }

      int ITERS_TEST = TEST_DATA.n_rows;

      int ITERS_TRAIN = MATRIX.n_rows;

      if (k < 1 || k > ITERS_TRAIN) {                                                                   // checked on the main thread, before the parallel loop

        Rcpp::stop("k must be greater than 0 and at most the number of rows of the data");
      }

      knn_indices.set_size(ITERS_TEST, k);

      knn_distances.set_size(ITERS_TEST, k);

      int i,f;

      #ifdef _OPENMP
      #pragma omp parallel for schedule(static) shared(ITERS_TEST, p, eps, cov_mat, threads, method, k, ITERS_TRAIN, TEST_DATA, MATRIX) private(i, f)
      #endif
      for (i = 0; i < ITERS_TEST; i++) {

        arma::rowvec tmp_out = inner_loop(MATRIX, TEST_DATA, i, ITERS_TRAIN, k, method, cov_mat, p, eps);

        std::vector<arma::uword> cand(ITERS_TRAIN);

        for (int j = 0; j < ITERS_TRAIN; j++) cand[j] = j;

        select_k(tmp_out.memptr(), cand, k, true);

        for (f = 0; f < k; f++) {

          arma::uword IDX_subset_iter = cand[f];

          knn_indices(i,f) = IDX_subset_iter + 1;

          knn_distances(i,f) = tmp_out[IDX_subset_iter];
        }
      }
    }


    // input data is a distance matrix (read only: it is R's own memory, never written)
    //

    void input_dist_mat(const arma::mat& DIST_MAT, Rcpp::Nullable<Rcpp::NumericVector> TEST_IDX = R_NilValue, bool is_min = true, int k = 5, int threads = 1) {

      #ifdef _OPENMP
      omp_set_num_threads(threads);
      #endif

      long long N = DIST_MAT.n_cols;

      if ((long long) DIST_MAT.n_rows != N) {

        Rcpp::stop("the distance matrix must be square");
      }

      std::vector<char> is_test(N, 0);

      std::vector<arma::uword> query_rows;                                     // the rows whose neighbours are returned: the TEST_IDX rows, or every row

      bool idx_openmp_flag = TEST_IDX.isNotNull();

      if (idx_openmp_flag) {

        Rcpp::NumericVector tst(TEST_IDX);

        for (R_xlen_t t = 0; t < tst.size(); t++) {

          double v = tst[t];

          if (!(v >= 1 && v <= (double) N)) {

            Rcpp::stop("the TEST_indices must be between 1 and nrow(DIST_mat)");
          }

          arma::uword r = (arma::uword) v - 1;                                 // adjust the indices to c++ indexing (which begins from 0)

          query_rows.push_back(r);

          is_test[r] = 1;
        }
      }

      else {

        query_rows.resize(N);

        for (long long j = 0; j < N; j++) query_rows[j] = j;
      }

      std::vector<arma::uword> train_cand;                                     // with TEST_IDX: the candidate neighbours are the training columns only

      if (idx_openmp_flag) {

        for (long long j = 0; j < N; j++) {

          if (!is_test[j]) train_cand.push_back(j);
        }
      }

      long long avail = idx_openmp_flag ? (long long) train_cand.size() : N - 1;

      if (k < 1 || (long long) k > avail) {                                    // checked on the main thread, before the parallel loop

        Rcpp::stop("k must be greater than 0 and at most the number of available neighbours of the distance matrix");
      }

      long long ROWS = query_rows.size();

      knn_indices.set_size(ROWS, k);

      knn_distances.set_size(ROWS, k);

      long long i;

      #ifdef _OPENMP
      #pragma omp parallel for schedule(static) shared(ROWS, N, DIST_MAT, idx_openmp_flag, query_rows, train_cand, is_min, k) private(i)
      #endif
      for (i = 0; i < ROWS; i++) {

        arma::uword r = query_rows[i];

        std::vector<double> row(N);

        for (long long j = 0; j < N; j++) row[j] = DIST_MAT.at(r, j);

        std::vector<arma::uword> cand;

        if (idx_openmp_flag) {

          cand = train_cand;
        }

        else {                                                                   // every column except the row itself (explicitly excluded, so that minimize = FALSE and ties at distance 0 work)

          cand.reserve(N - 1);

          for (long long j = 0; j < N; j++) {

            if ((arma::uword) j != r) cand.push_back(j);
          }
        }

        select_k(row.data(), cand, k, is_min);

        for (int f = 0; f < k; f++) {

          arma::uword IDX_subset_iter = cand[f];

          knn_indices(i,f) = IDX_subset_iter + 1;

          knn_distances(i,f) = row[IDX_subset_iter];
        }
      }
    }


    // return data for either train or test
    //

    return_data return_train_test() {

      return { knn_indices, knn_distances };
    }


    ~kernelKnn() { }
};




//------------------------------------------Rcpp::export


// kernel-knn (input : raw data)
//------------------------------

// [[Rcpp::export]]
Rcpp::List knn_index_dist_rcpp(arma::mat& MATRIX, arma::mat& TEST_DATA, int k, std::string& method, int threads, double p, double eps = 1.0e-6) {

  kernelKnn kn;

  std::string name_idx;

  std::string name_dist;

  if (TEST_DATA.is_empty()) {

    kn.train_only( MATRIX, k, method, threads, p, eps );

    name_idx = "train_knn_idx";

    name_dist = "train_knn_dist";
  }

  if (!TEST_DATA.is_empty()) {

    kn.test_only( MATRIX, TEST_DATA, k, method, threads, p, eps );

    name_idx = "test_knn_idx";

    name_dist = "test_knn_dist";
  }

  return_data dat = kn.return_train_test();

  return Rcpp::List::create(Rcpp::Named(name_idx) = dat.knn_idx, Rcpp::Named(name_dist) = dat.knn_dist);
}




// kernel-knn (input : distance matrix)
//-------------------------------------

// [[Rcpp::export]]
Rcpp::List DIST_MATRIX_knn(arma::mat& DIST_MAT, Rcpp::Nullable<Rcpp::NumericVector> TEST_IDX = R_NilValue, bool is_min = true, int k = 5, int threads = 1, bool rcpp_list_names = false) {

  kernelKnn dist_knn;

  dist_knn.input_dist_mat(DIST_MAT, TEST_IDX, is_min, k, threads);

  return_data dat = dist_knn.return_train_test();

  std::string name_idx, name_dist;

  if (!rcpp_list_names) {                 // used in 'distMat.KernelKnn'

    name_idx = "knn_idx";
    name_dist = "knn_dist";}

  else {

    if (TEST_IDX.isNull()) {              // used in 'distMat.knn.index.dist'

      name_idx = "train_knn_idx";
      name_dist = "train_knn_dist";}

    else {

      name_idx = "test_knn_idx";
      name_dist = "test_knn_dist";
    }
  }

  return Rcpp::List::create(Rcpp::Named(name_idx) = dat.knn_idx, Rcpp::Named(name_dist) = dat.knn_dist);
}



