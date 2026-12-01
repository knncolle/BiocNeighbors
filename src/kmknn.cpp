#include "Rcpp.h"
#include "BiocNeighbors.h"

#include <string>
#include <memory>
#include <stdexcept>

#include "knncolle_kmknn/knncolle_kmknn.hpp"

//[[Rcpp::export(rng=false)]]
SEXP kmknn_builder(std::string distance) {
    knncolle_kmknn::KmknnOptions<BiocNeighbors::Index, BiocNeighbors::Data, BiocNeighbors::Distance> opt;

    if (distance == "Manhattan") {
        auto distfun = std::make_shared<knncolle::ManhattanDistance<BiocNeighbors::Data, BiocNeighbors::Distance> >();
        auto copy = distfun;
        return BiocNeighbors::BuilderPointer(
            new knncolle_kmknn::KmknnBuilder<BiocNeighbors::Index, BiocNeighbors::Data, BiocNeighbors::Distance>(   
                std::move(distfun),
                std::move(copy),
                opt
            )
        );

    } else if (distance == "Euclidean") {
        auto distfun = std::make_shared<knncolle::EuclideanDistance<BiocNeighbors::Data, BiocNeighbors::Distance> >();
        auto copy = distfun;
        return BiocNeighbors::BuilderPointer(
            new knncolle_kmknn::KmknnBuilder<BiocNeighbors::Index, BiocNeighbors::Data, BiocNeighbors::Distance>(
                std::move(distfun),
                std::move(copy),
                opt
            )
        );

    } else if (distance == "Cosine") {
        auto distfun = std::make_shared<knncolle::EuclideanDistance<BiocNeighbors::Data, BiocNeighbors::Distance> >();
        auto copy = distfun;
        return BiocNeighbors::BuilderPointer(
            new knncolle::L2NormalizedBuilder<BiocNeighbors::Index, BiocNeighbors::Data, BiocNeighbors::Distance, BiocNeighbors::Data>(
                std::make_shared<knncolle_kmknn::KmknnBuilder<BiocNeighbors::Index, BiocNeighbors::Data, BiocNeighbors::Distance> >(
                    std::move(distfun),
                    std::move(copy),
                    opt
                )
            )
        );

    } else {
        throw std::runtime_error("unknown distance type '" + distance + "'");
        return R_NilValue;
    }
}
