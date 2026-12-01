#ifndef BIOCNEIGHBORS_UTILS_H
#define BIOCNEIGHBORS_UTILS_H

#include "Rcpp.h"
#include "BiocNeighbors.h"
#include "Rtatami.h"

#include "sanisizer/sanisizer.hpp"

#include <type_traits>
#include <vector>
#include <cstddef>
#include <stdexcept>
#include <cmath>
#include <memory>
#include <algorithm>

template<typename Input_>
using I = std::remove_cv_t<std::remove_reference_t<Input_> >;

inline void check_nonfinite(const BiocNeighbors::Data* ptr, std::size_t n) {
    std::size_t count = 0; 
    for (std::size_t i = 0; i < n; ++i) {
        count += !std::isfinite(ptr[i]);
    }
    if (count) { // checking once at the end, to allow vectorization of the loop. 
        throw std::runtime_error("non-finite values are not supported");
    }
}

template<typename Value_, typename Matrix_>
Value_* prepare_output(Matrix_& mat, bool report, int k, BiocNeighbors::Index nobs) {
    if (report) {
        mat = Matrix_(
            sanisizer::cast<I<decltype(mat.rows())> >(k),
            sanisizer::cast<I<decltype(mat.cols())> >(nobs)
        );
        return mat.begin();
    } else {
        return NULL;
    }
}

template<typename Vector_, typename Value_>
Rcpp::List format_range_output(const std::vector<std::vector<Value_> >& results) {
    const auto nres = results.size();
    auto output = sanisizer::create<Rcpp::List>(nres);
    for (I<decltype(nres)> r = 0; r < nres; ++r) {
        output[r] = Vector_(results[r].begin(), results[r].end());
    }
    return output;
}

template<bool no_copy_ = std::is_same<BiocNeighbors::Data, double>::value>
class RcppMatrixQuery {
public:
    RcppMatrixQuery(const Rcpp::NumericMatrix& mat) : 
        my_mat(mat),
        my_dim(sanisizer::cast<std::size_t>(mat.rows())),
        my_ptr(my_mat.begin())
    {}

    std::size_t num_dim() const {
        return my_dim;
    }

    BiocNeighbors::Index num_obs() const {
        return sanisizer::cast<BiocNeighbors::Index>(my_mat.cols());
    }

private:
    const Rcpp::NumericMatrix& my_mat;
    std::size_t my_dim;
    const double* my_ptr;

public:
    struct Workspace {
        BiocNeighbors::Index counter = 0;
        std::conditional_t<no_copy_, bool, std::vector<BiocNeighbors::Data> > buffer;
    };

    Workspace create_workspace(BiocNeighbors::Index start, BiocNeighbors::Index len) const {
        Workspace output;
        output.counter = start;
        if constexpr(!no_copy_) {
            sanisizer::resize(output.buffer, my_dim);
        }
        return output;
    }

    const BiocNeighbors::Data* next(Workspace& work) const {
        auto optr = my_ptr + sanisizer::product_unsafe<std::size_t>(work.counter++, my_dim);
        if constexpr(no_copy_) { 
            return optr;
        } else {
            std::copy_n(optr, my_dim, work.buffer.data());
            return work.buffer.data();
        }
    }
};

template<bool no_copy_ = std::is_same<BiocNeighbors::Data, Rtatami::Value>::value>
class TatamiMatrixQuery {
public:
    TatamiMatrixQuery(SEXP ptr) : 
        my_mat(*(Rtatami::BoundNumericPointer(ptr)->ptr)),
        my_dim(my_mat.nrow()) // tatami indices can always be stored in a size_t, so no need to cast.
    {}

    std::size_t num_dim() const {
        return my_dim;
    }

    BiocNeighbors::Index num_obs() const {
        return sanisizer::cast<BiocNeighbors::Index>(my_mat.ncol());
    }

private:
    const Rtatami::NumericMatrix& my_mat;
    std::size_t my_dim;

public:
    struct Workspace {
        std::unique_ptr<tatami::OracularDenseExtractor<Rtatami::Value, Rtatami::Index> > ext;
        std::vector<Rtatami::Value> buffer;
        std::conditional_t<no_copy_, bool, std::vector<BiocNeighbors::Data> > outbuffer;
    };

    Workspace create_workspace(BiocNeighbors::Index start, BiocNeighbors::Index len) const {
        Workspace output;
        output.ext = tatami::consecutive_extractor<false, Rtatami::Value, Rtatami::Index>(my_mat, false, start, len);
        sanisizer::resize(output.buffer, my_dim);
        if constexpr(!no_copy_) {
            sanisizer::resize(output.outbuffer, my_dim);
        }
        return output;
    }

    // Rtatami::Value and BiocNeighbors::Data had better be the same!
    const Rtatami::Value* next(Workspace& work) const {
        auto optr = work.ext->fetch(work.buffer.data());
        if constexpr(no_copy_) {
            return optr;
        } else {
            std::copy_n(optr, my_dim, work.outbuffer.data());
            return work.outbuffer.data();
        }
    }
};

#endif
