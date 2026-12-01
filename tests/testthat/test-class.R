# library(testthat); library(BiocNeighbors); source("setup.R"); source("test-class.R")

test_that("other index methods work as expected", {
    Y <- matrix(rnorm(10000), ncol=20)
    built <- buildIndex(Y, k=8)
    expect_identical(numObservations(built), nrow(Y))
    expect_identical(numDimensions(built), ncol(Y))

    rownames(Y) <- sprintf("SAMPLE_%i", seq_len(nrow(Y)))
    built <- buildIndex(Y, k=8)
    expect_identical(observationNames(built), rownames(Y))
})
