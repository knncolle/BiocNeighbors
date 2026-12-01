#include "BiocNeighbors.h"
#include "knncolle/knncolle.hpp"
#include "knncolle_kmknn/knncolle_kmknn.hpp"
#include "knncolle_hnsw/knncolle_hnsw.hpp"
#include "annoy.h"

//[[Rcpp::export(rng=false)]]
SEXP load_index(std::string prefix) {
    return BiocNeighbors::PrebuiltPointer(knncolle::load_prebuilt_raw<BiocNeighbors::Index, BiocNeighbors::Data, BiocNeighbors::Distance>(prefix));
}

//[[Rcpp::export(rng=false)]]
SEXP initialize_load_index_registry() {
    knncolle::register_load_euclidean_distance<BiocNeighbors::Data, BiocNeighbors::Distance>();
    knncolle::register_load_manhattan_distance<BiocNeighbors::Data, BiocNeighbors::Distance>();

    auto& reg = knncolle::load_prebuilt_registry<BiocNeighbors::Index, BiocNeighbors::Data, BiocNeighbors::Distance>();

    typedef knncolle::Prebuilt<BiocNeighbors::Index, BiocNeighbors::Data, BiocNeighbors::Distance>* PrebuiltPtr;

    reg[knncolle::bruteforce_prebuilt_save_name] = [](const std::filesystem::path& dir) -> PrebuiltPtr {
        return knncolle::load_bruteforce_prebuilt<BiocNeighbors::Index, BiocNeighbors::Data, BiocNeighbors::Distance>(dir);
    };

    reg[knncolle::vptree_prebuilt_save_name] = [](const std::filesystem::path& dir) -> PrebuiltPtr {
        return knncolle::load_vptree_prebuilt<BiocNeighbors::Index, BiocNeighbors::Data, BiocNeighbors::Distance>(dir);
    };

    reg[knncolle::l2normalized_prebuilt_save_name] = [](const std::filesystem::path& dir) -> PrebuiltPtr {
        auto config = knncolle::load_l2normalized_prebuilt_types(dir);
        if (config.normalized != knncolle::get_numeric_type<BiocNeighbors::Distance>()) {
            throw std::runtime_error("unexpected type for the L2Normalized index");
        }
        return knncolle::load_l2normalized_prebuilt<BiocNeighbors::Index, BiocNeighbors::Data, BiocNeighbors::Distance, BiocNeighbors::Distance>(dir);
    };

    reg[knncolle_kmknn::kmknn_prebuilt_save_name] = [](const std::filesystem::path& dir) -> PrebuiltPtr {
        auto config = knncolle_kmknn::load_kmknn_prebuilt_types(dir);
        if (config.kmeansfloat != knncolle::get_numeric_type<double>()) {
            throw std::runtime_error("unexpected type for the k-means centroids");
        }
        return knncolle_kmknn::load_kmknn_prebuilt<BiocNeighbors::Index, BiocNeighbors::Data, BiocNeighbors::Distance>(dir);
    };

    reg[knncolle_annoy::annoy_prebuilt_save_name] = [](const std::filesystem::path& dir) -> PrebuiltPtr {
        auto config = knncolle_annoy::load_annoy_prebuilt_types(dir);
        if (config.index != knncolle::get_numeric_type<BiocNeighbors::Index>()) {
            throw std::runtime_error("unexpected type for the Annoy index");
        }
        if (config.data != knncolle::get_numeric_type<float>()) {
            throw std::runtime_error("unexpected type for the Annoy data");
        }

        if (config.distance == "euclidean") {
            return knncolle_annoy::load_annoy_prebuilt<BiocNeighbors::Index, BiocNeighbors::Data, BiocNeighbors::Distance, Annoy::Euclidean>(dir);
        } else if (config.distance != "manhattan") {
            throw std::runtime_error("unknown Annoy distance");
        }
        return knncolle_annoy::load_annoy_prebuilt<BiocNeighbors::Index, BiocNeighbors::Data, BiocNeighbors::Distance, Annoy::Manhattan>(dir);
    };

    reg[knncolle_hnsw::hnsw_prebuilt_save_name] = [](const std::filesystem::path& dir) -> PrebuiltPtr {
        auto config = knncolle_hnsw::load_hnsw_prebuilt_types(dir);
        if (config.data != knncolle::get_numeric_type<float>()) {
            throw std::runtime_error("unexpected type for the HNSW data");
        }
        return knncolle_hnsw::load_hnsw_prebuilt<BiocNeighbors::Index, BiocNeighbors::Data, BiocNeighbors::Distance>(dir);
    };

    return R_NilValue;
}

//[[Rcpp::export(rng=false)]]
SEXP get_load_index_registry() {
    auto& reg = knncolle::load_prebuilt_registry<BiocNeighbors::Index, BiocNeighbors::Data, BiocNeighbors::Distance>();
    return BiocNeighbors::LoadPrebuiltRegistryPointer(&reg, false); // no finalizer as we don't own it so we can't delete it.
}
