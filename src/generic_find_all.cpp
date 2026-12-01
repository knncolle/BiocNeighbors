#include "Rcpp.h"
#include "BiocNeighbors.h"
#include "utils.h"

#include "knncolle/knncolle.hpp"

#include <stdexcept>
#include <vector>

//[[Rcpp::export(rng=false)]]
SEXP generic_find_all(SEXP prebuilt_ptr, Rcpp::Nullable<Rcpp::IntegerVector> chosen, Rcpp::NumericVector thresholds, int num_threads, bool report_index, bool report_distance) {
    BiocNeighbors::PrebuiltPointer cast(prebuilt_ptr); 
    if (!R_ExternalPtrAddr(SEXP(cast))) {
        throw std::runtime_error("null pointer to a prebuilt index");
    }
    const auto& prebuilt = *cast;
    const auto nobs = prebuilt.num_observations();

    auto num_output = nobs;
    const int* subset_ptr = NULL;
    Rcpp::IntegerVector subset;
    if (!chosen.isNull()) {
        subset = Rcpp::IntegerVector(chosen);
        for (auto s : subset) {
            if (s <= 0 || s > nobs) {
                throw std::runtime_error("'subset' contains out-of-range indices");
            } 
        }
        subset_ptr = subset.begin();
        num_output = sanisizer::cast<I<decltype(num_output)> >(subset.size());
    }

    std::vector<std::vector<BiocNeighbors::Index> > out_i(report_index ? num_output : 0);
    std::vector<std::vector<BiocNeighbors::Distance> > out_d(report_distance ? num_output : 0);

    bool store_count = !report_distance && !report_index;
    auto counts = sanisizer::create<Rcpp::IntegerVector>(store_count ? num_output : 0);
    int* counts_ptr = counts.begin();

    const auto nthresholds = thresholds.size();
    bool multiple_thresholds = (nthresholds != 1);
    if (multiple_thresholds && nthresholds != num_output) {
        throw std::runtime_error("'threshold' should have length equal to the number of observations or 'subset'");
    }
    const double* threshold_ptr = thresholds.begin();

    bool no_support = false;
    knncolle::parallelize(num_threads, num_output, [&](int tid, I<decltype(num_output)> start, I<decltype(num_output)> length) {
        auto searcher = prebuilt.initialize();
        if (!searcher->can_search_all()) {
            // Make sure only the first thread edits the failure variable.
            if (tid == 0) {
                no_support = true;
            }
            return;
        }

        for (I<decltype(num_output)> o = start, end = start + length; o < end; ++o) {
            auto count = searcher->search_all(
                (subset_ptr != NULL ? subset_ptr[o] - 1 : o), // get subsets to 0-based indexing.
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
