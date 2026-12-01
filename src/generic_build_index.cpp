#include "Rcpp.h"
#include "BiocNeighbors.h"
#include "Rtatami.h"
#include "utils.h"

#include "knncolle/knncolle.hpp"
#include "knncolle_tatami/knncolle_tatami.hpp"

#include <memory>
#include <cstddef>
#include <stdexcept>

class NonfiniteMatrixExtractor final : public knncolle::MatrixExtractor<BiocNeighbors::Data> {
public:
    NonfiniteMatrixExtractor(std::unique_ptr<knncolle::MatrixExtractor<BiocNeighbors::Data> > ptr, std::size_t ndim) :
        my_ptr(std::move(ptr)),
        my_ndim(ndim)
    {}

private:
    std::unique_ptr<knncolle::MatrixExtractor<BiocNeighbors::Data> > my_ptr;
    std::size_t my_ndim;

public:
    const BiocNeighbors::Data* next() {
        const auto output = my_ptr->next();
        check_nonfinite(output, my_ndim);
        return output;
    }
};

class NonfiniteChecker final : public knncolle::Matrix<BiocNeighbors::Index, BiocNeighbors::Data> {
public:
    NonfiniteChecker(std::unique_ptr<knncolle::Matrix<BiocNeighbors::Index, BiocNeighbors::Data> > ptr) : my_ptr(std::move(ptr)) {}

private:
    std::unique_ptr<knncolle::Matrix<BiocNeighbors::Index, BiocNeighbors::Data> > my_ptr;

public:
    BiocNeighbors::Index num_observations() const {
        return my_ptr->num_observations();
    }

    std::size_t num_dimensions() const {
        return my_ptr->num_dimensions();
    }

    std::unique_ptr<knncolle::MatrixExtractor<BiocNeighbors::Data> > new_extractor() const {
        return std::make_unique<NonfiniteMatrixExtractor>(my_ptr->new_extractor(), my_ptr->num_dimensions());
    }
};

//[[Rcpp::export(rng=false)]]
SEXP generic_build(SEXP builder, SEXP data, bool fail_nonfinite) {
    std::optional<Rcpp::NumericMatrix> mat;
    std::unique_ptr<BiocNeighbors::Matrix> matptr;

    switch (TYPEOF(data)) {
        case REALSXP: case INTSXP: case LGLSXP: // allow any coercible-to-double type, for back-compatibility.
            mat = Rcpp::NumericMatrix(data);
            matptr.reset(
                new knncolle::SimpleMatrix<
                    BiocNeighbors::Index,
                    BiocNeighbors::Data
                >(
                    sanisizer::cast<BiocNeighbors::Index>(mat->rows()),
                    sanisizer::cast<std::size_t>(mat->cols()),
                    mat->begin()
                )
            );
            break;
        case EXTPTRSXP:
            matptr.reset(
                new knncolle_tatami::Matrix<
                    BiocNeighbors::Index,
                    BiocNeighbors::Data,
                    BiocNeighbors::Distance,
                    BiocNeighbors::Index,
                    const Rtatami::NumericMatrix*
                >(
                    Rtatami::BoundNumericPointer(data)->get(),
                    false
                )
            );
            break;
        default:
            throw std::runtime_error("unknown type for 'data'");
    }

    if (fail_nonfinite) {
        auto newmat = std::make_unique<NonfiniteChecker>(std::move(matptr));
        matptr = std::move(newmat);
    }

    auto out = BiocNeighbors::BuilderPointer(builder);
    return BiocNeighbors::PrebuiltPointer(out->build_raw(*matptr));
}


//[[Rcpp::export(rng=false)]]
int generic_num_obs(SEXP prebuilt_ptr) {
    BiocNeighbors::PrebuiltPointer cast(prebuilt_ptr);
    if (!R_ExternalPtrAddr(SEXP(cast))) {
        throw std::runtime_error("null pointer to a prebuilt index");
    }
    const auto& prebuilt = *cast;
    return prebuilt.num_observations();
}

//[[Rcpp::export(rng=false)]]
int generic_num_dim(SEXP prebuilt_ptr) {
    BiocNeighbors::PrebuiltPointer cast(prebuilt_ptr);
    if (!R_ExternalPtrAddr(SEXP(cast))) {
        throw std::runtime_error("null pointer to a prebuilt index");
    }
    const auto& prebuilt = *cast;
    return prebuilt.num_dimensions();
}
