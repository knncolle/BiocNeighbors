#include "Rcpp.h"
#include "BiocNeighbors.h"
#include "utils.h"

#include "knncolle/knncolle.hpp"

#include <stdexcept>
#include <vector>

template<class Query_>
SEXP generic_query_all_base(
    SEXP prebuilt_ptr,
    Query_ query,
    Rcpp::NumericVector thresholds,
    int num_threads,
    bool report_index,
    bool report_distance,
    bool fail_nonfinite
) {
    BiocNeighbors::PrebuiltPointer cast(prebuilt_ptr); 
    if (!R_ExternalPtrAddr(SEXP(cast))) {
        throw std::runtime_error("null pointer to a prebuilt index");
    }
    const auto& prebuilt = *cast;
    const auto ndim = prebuilt.num_dimensions();

    const auto nquery = query.num_obs();
    if (!sanisizer::is_equal(query.num_dim(), ndim)) {
        throw std::runtime_error("mismatch in dimensionality between index and 'query'");
    }

    auto out_d = sanisizer::create<std::vector<std::vector<double> > >(report_distance ? nquery : 0);
    auto out_i = sanisizer::create<std::vector<std::vector<int> > >(report_index ? nquery : 0);

    bool store_count = !report_distance && !report_index;
    auto counts = sanisizer::create<Rcpp::IntegerVector>(store_count ? nquery : 0);
    int* counts_ptr = counts.begin();

    const auto nthresholds = thresholds.size();
    const bool multiple_thresholds = (nthresholds != 1);
    if (multiple_thresholds && !sanisizer::is_equal(nthresholds, nquery)) {
        throw std::runtime_error("'threshold' should have length equal to 'subset'");
    }
    const double* threshold_ptr = thresholds.begin();

    bool no_support = false;
    knncolle::parallelize(num_threads, nquery, [&](int tid, I<decltype(nquery)> start, I<decltype(nquery)> length) {
        auto searcher = prebuilt.initialize();
        if (!searcher->can_search_all()) {
            // Make sure only the first thread edits the failure variable.
            if (tid == 0) {
                no_support = true;
            }
            return;
        }

        auto qwork = query.create_workspace(start, length);
        for (I<decltype(nquery)> o = start, end = start + length; o < end; ++o) {
            const auto qptr = query.next(qwork);
            if (fail_nonfinite) {
                check_nonfinite(qptr, ndim);
            }

            auto count = searcher->search_all(
                qptr,
                threshold_ptr[multiple_thresholds ? o : 0],
                (report_index ? &out_i[o] : NULL),
                (report_distance ? &out_d[o] : NULL)
            ); 

            if (store_count) {
                counts_ptr[o] = count;
            } else if (report_index) {
                for (auto& i : out_i[o]) {
                    ++i; // get back to 1-based indexing.
                }
            }
        }
    });

    if (no_support) {
        throw std::runtime_error("algorithm does not support search by distance");
    }

    if (store_count) {
        return counts;
    } else {
        return Rcpp::List::create(
            Rcpp::Named("index") = format_range_output<Rcpp::IntegerVector>(out_i),
            Rcpp::Named("distance") = format_range_output<Rcpp::NumericVector>(out_d)
        );
    }
} 

//[[Rcpp::export(rng=false)]]
SEXP generic_query_all_simple(
    SEXP prebuilt_ptr,
    Rcpp::NumericMatrix query,
    Rcpp::NumericVector thresholds,
    int num_threads,
    bool report_index,
    bool report_distance,
    bool fail_nonfinite
) {
    return generic_query_all_base(
        prebuilt_ptr,
        RcppMatrixQuery(query),
        thresholds,
        num_threads,
        report_index,
        report_distance,
        fail_nonfinite
    );
}

//[[Rcpp::export(rng=false)]]
SEXP generic_query_all_tatami(
    SEXP prebuilt_ptr,
    SEXP query,
    Rcpp::NumericVector thresholds,
    int num_threads,
    bool report_index,
    bool report_distance,
    bool fail_nonfinite
) {
    return generic_query_all_base(
        prebuilt_ptr,
        TatamiMatrixQuery(query),
        thresholds,
        num_threads,
        report_index,
        report_distance,
        fail_nonfinite
    );
}
