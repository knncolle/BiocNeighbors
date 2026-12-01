#ifndef BIOCNEIGHBORS_H
#define BIOCNEIGHBORS_H

#include <memory>
#include <stdexcept>
#include <type_traits>

#include "knncolle/knncolle.hpp"
#include "Rcpp.h"

/**
 * @file BiocNeighbors.h
 * @brief Type definitions for **BiocNeighbors**.
 */

/**
 * @namespace BiocNeighbors
 * @brief Type definitions for **BiocNeighbors**.
 */
namespace BiocNeighbors {

/**
 * Type of the observation index.
 */
typedef int Index;

/**
 * Type of the input or query data.
 */
typedef double Data;

/**
 * Type of the distance to each neighbor.
 */
typedef double Distance;

/**
 * Type alias for a `knncolle::Matrix` instance with typical R types.
 */
typedef knncolle::Matrix<Index, Data> Matrix;

/**
 * Type alias for a `knncolle::Builder` instance with typical R types.
 */
typedef knncolle::Builder<Index, Data, Distance> Builder;

/**
 * Type alias for an external pointer to a `knncolle::Builder` instance,
 * as returned by **BiocNeighbors**'s `defineBuilder()` function.
 */
typedef Rcpp::XPtr<Builder> BuilderPointer;

/**
 * Type alias for a `knncolle::Prebuilt` instance with typical R types.
 */
typedef knncolle::Prebuilt<Index, Data, Distance> Prebuilt;

/**
 * Type alias for the external pointer to a `knncolle::Prebuilt` instance,
 * as returned by **BiocNeighbors**'s `buildIndex()` function.
 */
typedef Rcpp::XPtr<Prebuilt> PrebuiltPointer;

/**
 * Type alias for the external pointer to the registry from `knncolle::load_prebuilt_registry()`.
 */
typedef Rcpp::XPtr<std::remove_reference_t<decltype(knncolle::load_prebuilt_registry<Index, Data, Distance>())> > LoadPrebuiltRegistryPointer;

}

#endif
