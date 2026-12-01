#' The BiocNeighborIndex class
#'
#' A virtual class for indexing structures of different nearest-neighbor search algorithms.
#' Developers should define subclasses for their own \code{\link{buildIndex}} and/or \code{\link{defineBuilder}} methods.
#'
#' @details
#' In general, the internal structure of a BiocNeighborIndex class is arbitrary and left to the discretion of the developer.
#' If an arbitrary structure is used, the associated methods should be written for the following generics:
#' \itemize{
#' \item \code{numDimensions}, returning the number of dimensions in the dataset used to construct the index.
#' \item \code{numObservations}, returning the number of observations in the dataset used to construct the index.
#' \item \code{observationNames}, returning a character vector of length equal to the number of observations, containing the name of each observation.
#' Alternatively, it may return \code{NULL} if no names are available in the dataset. 
#' \item \code{\link{findKnnFromIndex}} and \code{\link{queryKnnFromIndex}}, to support k-nearest-neighbor searches.
#' \item \code{\link{findDistanceFromIndex}} and \code{\link{queryDistanceFromIndex}}, to calculate the distance to the k-th nearest neighbor.
#' \item \code{\link{findNeighborsFromIndex}} and \code{\link{queryNeighborsFromIndex}}, to find all neighbors within a threshold distance.
#' }
#' If an algorithm does not support certain search patterns, an appropriate error should be thrown in the corresponding method.
#'
#' Alternatively, developers may choose to derive from the BiocNeighborGenericIndex class.
#' This expects:
#' \itemize{
#' \item A \code{ptr} slot containing an external pointer that refers to a \code{BiocNeighbors::Prebuilt} object
#' (see definition in \code{system.file("include", "BiocNeighbors.h", package="BiocNeighbors")}).
#' \item A \code{names} slot containing a character vector with the names of the observations, or \code{NULL} if no names are available.
#' This is used by \code{subset=} in the various \code{find*} generics.
#' }
#' In this case, no additional methods are required for the downstream generics.
#'
#' Users should assume that the index is not serializable (i.e., saved or transferred between processes) via R's usual mechanisms.
#' If the index must be saved to disk, consider using \code{\link{saveIndex}} instead. 
#'
#' @author
#' Aaron Lun
#'
#' @aliases BiocNeighborIndex-class
#' @aliases show,BiocNeighborIndex-method
#' @aliases numObservations
#' @aliases numObservations,BiocNeighborGenericIndex-method
#' @aliases numDimensions
#' @aliases numDimensions,BiocNeighborGenericIndex-method
#' @aliases observationNames
#' @aliases observationNames,BiocNeighborGenericIndex-method
#' @aliases BiocNeighborGenericIndex-class
#' @name BiocNeighborIndex
NULL

#' @export
#' @importFrom methods show
setMethod("show", "BiocNeighborIndex", function(object) {
    cat(sprintf("class: %s\n", class(object)))
})

#' @export
setMethod("numObservations", "BiocNeighborGenericIndex", function(BNINDEX) {
    generic_num_obs(BNINDEX@ptr)
})

#' @export
setMethod("numDimensions", "BiocNeighborGenericIndex", function(BNINDEX) {
    generic_num_dim(BNINDEX@ptr)
})

#' @export
setMethod("observationNames", "BiocNeighborGenericIndex", function(BNINDEX) {
    BNINDEX@names
})
