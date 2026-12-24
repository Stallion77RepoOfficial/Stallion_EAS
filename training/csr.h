// Sparse NNUE training batches, built by sbin.cpp and binpack_loader.cpp.
#pragma once

#include "../engine/src/nnue.h"

#include <algorithm>
#include <cstdint>
#include <vector>

// Bags [0, count) list the active features of the side to move, bags [count, 2 * count)
// those of the other side; offsets has 2 * count + 1 entries. t_bags and t_offsets are
// the same matrix grouped by feature, for the gradient.
struct CsrBatch {
    int64_t* indices;
    int64_t* offsets;
    int64_t* t_bags;
    int64_t* t_offsets;
    int64_t* buckets;
    float* targets;
};

// Fills t_bags and t_offsets from the finished indices and offsets.
inline void group_by_feature(const CsrBatch& batch, size_t bags) {
    std::fill_n(batch.t_offsets, INPUT_SIZE + 1, 0);
    for (int64_t entry = 0; entry < batch.offsets[bags]; ++entry) ++batch.t_offsets[batch.indices[entry] + 1];
    for (size_t feature = 0; feature < INPUT_SIZE; ++feature) batch.t_offsets[feature + 1] += batch.t_offsets[feature];
    std::vector<int64_t> cursor(batch.t_offsets, batch.t_offsets + INPUT_SIZE);
    for (size_t bag = 0; bag < bags; ++bag)
        for (int64_t entry = batch.offsets[bag]; entry < batch.offsets[bag + 1]; ++entry)
            batch.t_bags[cursor[batch.indices[entry]]++] = static_cast<int64_t>(bag);
}
