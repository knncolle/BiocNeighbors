#include "Rcpp.h"
#include "BiocNeighbors.h"
#include "utils.h"

#include "knncolle/knncolle.hpp"

#include <stdexcept>
#include <vector>
#include <cstddef>
#include <algorithm>

template<class Query_>
SEXP generic_query_knn_base(
    SEXP prebuilt_ptr,
    const Query_& query,
    Rcpp::IntegerVector num_neighbors,
    bool force_variable_neighbors,
    int num_threads,
    bool last_distance_only,
    bool report_index,
    bool report_distance,
    bool fail_nonfinite
) {
    BiocNeighbors::PrebuiltPointer cast(prebuilt_ptr); 
    if (!R_ExternalPtrAddr(SEXP(cast))) {
        throw std::runtime_error("null pointer to a prebuilt index");
    }
    const auto& prebuilt = *cast;
    const auto nobs = prebuilt.num_observations();
    const auto ndim = prebuilt.num_dimensions();

    const auto nquery = query.num_obs();
    if (!sanisizer::is_equal(query.num_dim(), ndim)) {
        throw std::runtime_error("mismatch in dimensionality between index and 'query'");
    }

    // Checking that 'k' is valid.
    auto sanitize_k = [&](int k) -> int {
        if (k <= nobs) {
            return k;
        }
        Rcpp::warning("'k' capped at the number of observations");
        return nobs;
    };

    bool is_k_variable = false;
    int const_k = 0;
    std::vector<int> variable_k;
    if (num_neighbors.size() != 1 || force_variable_neighbors) {
        is_k_variable = true;
        if (!sanisizer::is_equal(num_neighbors.size(), nquery)) {
            throw std::runtime_error("length of 'k' must be equal to the number of points in the index or 'subset'");
        }
        sanisizer::resize(variable_k, nquery);
        for (I<decltype(nquery)> o = 0; o < nquery; ++o) {
            variable_k[o] = sanitize_k(num_neighbors[o]);
        }
    } else {
        const_k = sanitize_k(num_neighbors[0]);
    }

    // Formatting all the possible output containers.
    Rcpp::IntegerMatrix const_i;
    Rcpp::NumericMatrix const_d;
    Rcpp::NumericVector last_d;
    int* out_i_ptr = NULL; 
    double* out_d_ptr = NULL; 
    std::vector<std::vector<BiocNeighbors::Index> > var_i;
    std::vector<std::vector<BiocNeighbors::Distance> > var_d;

    if (last_distance_only) {
        last_d = sanisizer::create<Rcpp::NumericVector>(nquery);
        out_d_ptr = last_d.begin();
        report_index = false;
        report_distance = true;

    } else if (is_k_variable) {
        if (report_index) {
            var_i.resize(nquery);
        }
        if (report_distance) {
            var_d.resize(nquery);
        }

    } else {
        out_i_ptr = prepare_output<int>(const_i, report_index, const_k, nquery);
        out_d_ptr = prepare_output<double>(const_d, report_distance, const_k, nquery);
    }

    knncolle::parallelize(num_threads, nquery, [&](int, I<decltype(nquery)> start, I<decltype(nquery)> length) {
        auto searcher = prebuilt.initialize();
        std::vector<BiocNeighbors::Index> tmp_i;
        std::vector<BiocNeighbors::Distance> tmp_d;

        auto qwrk = query.create_workspace(start, length);
        for (I<decltype(nquery)> o = start, end = start + length; o < end; ++o) {
            const auto qptr = query.next(qwrk);
            if (fail_nonfinite) {
                check_nonfinite(qptr, ndim);
            }

            searcher->search(
                qptr,
                (is_k_variable ? variable_k[o] : const_k),
                (report_index ? &tmp_i : NULL),
                (report_distance ? &tmp_d : NULL)
            );

            if (report_index) {
                for (auto& i : tmp_i) { // getting back to 1-based indices on output.
                    ++i;
                }
                if (is_k_variable) {
                    var_i[o].swap(tmp_i);
                } else {
                    std::copy_n(tmp_i.begin(), const_k, out_i_ptr + sanisizer::product_unsafe<std::size_t>(o, const_k));
                }
            }

            if (report_distance) {
                if (last_distance_only) {
                    out_d_ptr[o] = (tmp_d.empty() ? 0 : tmp_d.back());
                } else if (is_k_variable) {
                    var_d[o].swap(tmp_d);
                } else {
                    std::copy_n(tmp_d.begin(), const_k, out_d_ptr + sanisizer::product_unsafe<std::size_t>(o, const_k));
                }
            }
        }
    });

    if (last_distance_only) {
        return last_d;

    } else if (is_k_variable) {
        return Rcpp::List::create(
            Rcpp::Named("index") = format_range_output<Rcpp::IntegerVector>(var_i),
            Rcpp::Named("distance") = format_range_output<Rcpp::NumericVector>(var_d)
        );

    } else {
        return Rcpp::List::create(
            Rcpp::Named("index") = const_i,
            Rcpp::Named("distance") = const_d
        );
    }
}

//[[Rcpp::export(rng=false)]]
SEXP generic_query_knn_simple(
    SEXP prebuilt_ptr,
    Rcpp::NumericMatrix query,
    Rcpp::IntegerVector num_neighbors,
    bool force_variable_neighbors,
    int num_threads,
    bool last_distance_only,
    bool report_index,
    bool report_distance,
    bool fail_nonfinite
) {
    return generic_query_knn_base(
        prebuilt_ptr,
        RcppMatrixQuery(query),
        num_neighbors,
        force_variable_neighbors,
        num_threads,
        last_distance_only,
        report_index,
        report_distance,
        fail_nonfinite
    );
}

//[[Rcpp::export(rng=false)]]
SEXP generic_query_knn_tatami(
    SEXP prebuilt_ptr,
    SEXP query,
    Rcpp::IntegerVector num_neighbors,
    bool force_variable_neighbors,
    int num_threads,
    bool last_distance_only,
    bool report_index,
    bool report_distance,
    bool fail_nonfinite
) {
    return generic_query_knn_base(
        prebuilt_ptr,
        TatamiMatrixQuery(query),
        num_neighbors,
        force_variable_neighbors,
        num_threads,
        last_distance_only,
        report_index,
        report_distance,
        fail_nonfinite
    );
}
