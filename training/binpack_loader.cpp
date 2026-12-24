// Native half of train_binpack_v2.py: quiet positions of a Stockfish .binpack file as
// sparse training batches, read and filtered on worker threads.

#include "binpack.h"
#include "csr.h"
#include "../engine/src/utils.h"

#include <array>
#include <atomic>
#include <cmath>
#include <condition_variable>
#include <fstream>
#include <memory>
#include <mutex>
#include <numeric>
#include <optional>
#include <random>
#include <stdexcept>
#include <string>
#include <thread>
#include <utility>

namespace {

constexpr int NoScore = 32002;  // Stockfish's VALUE_NONE
constexpr int MinPly = 8;
constexpr int MaxPieces = 32;

struct Settings {
    std::string path;
    int max_abs_cp;         // positions with a larger score are skipped
    int mat_unit;           // score a pawn of extra material is worth
    double draw_keep_prob;  // share of level, drawn positions that is kept
    double cp_scale_e;      // score with a winning chance of 1 / (1 + 1/e)
    double wdl_lambda;      // weight of the game result in the target
};

struct Chunk {
    std::streamoff offset;
    size_t size;
};

struct Entry {
    std::array<uint16_t, MaxPieces> us;
    std::array<uint16_t, MaxPieces> them;
    int16_t score;
    int8_t result;
    uint8_t pieces;
    bool sharp;  // a clear score, or one that the material does not explain
    bool dull;   // level material, no score and a drawn game
};

uint64_t next_random(uint64_t& state) { return mix_key(state += 0x9e3779b97f4a7c15ULL); }

std::ifstream open_file(const std::string& path) {
    std::ifstream file(path, std::ios::binary);
    if (!file) throw std::runtime_error("binpack açılamadı: " + path);
    return file;
}

std::vector<Chunk> find_chunks(const std::string& path) {
    std::ifstream file = open_file(path);
    file.seekg(0, std::ios::end);
    const std::streamoff length = file.tellg();
    std::vector<Chunk> chunks;
    for (std::streamoff offset = 0; offset < length;) {
        std::array<unsigned char, 8> header;
        file.seekg(offset);
        if (!file.read(reinterpret_cast<char*>(header.data()), header.size()) ||
            !std::equal(header.begin(), header.begin() + 4, "BINP"))
            throw std::runtime_error("geçersiz BINP başlığı: " + path);
        const size_t size = header[4] | header[5] << 8 | header[6] << 16 | size_t(header[7]) << 24;
        offset += header.size();
        if (size > binpack::maxChunkSize || offset + std::streamoff(size) > length)
            throw std::runtime_error("yarım veya bozuk BINP parçası: " + path);
        chunks.push_back({offset, size});
        offset += size;
    }
    return chunks;
}

// Calls visit(entry) for every position of a chunk until it returns false.
template <typename Visit>
void read_chunk(std::ifstream& file, const Chunk& chunk, Visit visit) {
    std::vector<unsigned char> bytes(chunk.size);
    file.seekg(chunk.offset);
    if (!file.read(reinterpret_cast<char*>(bytes.data()), std::streamsize(bytes.size())))
        throw std::runtime_error("BINP parçası okunamadı");
    binpack::ChunkReader reader;
    while (reader.hasNext(bytes) && visit(reader.next(bytes))) {}
}

// Nothing for a position the network is not trained on: no score, an opening move, a
// check, or a capture or promotion as the best move.
std::optional<Entry> encode(const binpack::TrainingDataEntry& data, const Settings& settings) {
    const int score = data.score;
    if (score == NoScore || std::abs(score) > settings.max_abs_cp || data.ply < MinPly || data.isInCheck() ||
        data.isCapturingMove() || data.move.type == chess::MoveType::Promotion ||
        data.move.type == chess::MoveType::EnPassant) return std::nullopt;

    const bool black = data.pos.sideToMove() == chess::Color::Black;
    const size_t w_bucket = KingBucketTable[chess::ordinal(data.pos.kingSquare(chess::Color::White))];
    const size_t b_bucket = KingBucketTable[chess::ordinal(data.pos.kingSquare(chess::Color::Black)) ^ 56];
    constexpr std::array<int, 6> pawns_worth{1, 3, 3, 5, 9, 0};
    Entry entry{};
    int material = 0;
    for (uint64_t rest = data.pos.piecesBB().bits(); rest;) {
        const int sq = pop_lsb(rest);
        const chess::Piece piece = data.pos.pieceAt(chess::Square(sq));
        const int type = chess::ordinal(piece.type());
        const int color = chess::ordinal(piece.color());
        material += color == int(black) ? pawns_worth[type] : -pawns_worth[type];
        const auto [white_index, black_index] =
            feature_indices(static_cast<int16_t>(2 * (type + 1) + color), static_cast<int16_t>(sq), w_bucket, b_bucket);
        entry.us[entry.pieces] = static_cast<uint16_t>(black ? black_index : white_index);
        entry.them[entry.pieces++] = static_cast<uint16_t>(black ? white_index : black_index);
    }
    entry.score = data.score;
    entry.result = static_cast<int8_t>(std::clamp<int>(data.result, -1, 1));
    entry.sharp = std::abs(score) >= 100 || std::abs(score - settings.mat_unit * material) >= 150 ||
                  (material < 0 && score >= 0) || (material > 0 && score <= 0);
    entry.dull = !entry.sharp && std::abs(score) < 35 && material == 0 && entry.result == 0;
    return entry;
}

int64_t build_batch(const Entry* entries, size_t count, const Settings& settings, const CsrBatch& batch) {
    int64_t size = 0;
    const auto add_bag = [&](size_t bag, const auto& features, int pieces) {
        batch.offsets[bag] = size;
        std::copy_n(features.begin(), pieces, batch.indices + size);
        size += pieces;
    };
    for (size_t i = 0; i < count; ++i) {
        const Entry& entry = entries[i];
        add_bag(i, entry.us, entry.pieces);
        batch.buckets[i] = static_cast<int64_t>(output_bucket(entry.pieces));
        const double eval_wdl = 1.0 / (1.0 + std::exp(-entry.score / settings.cp_scale_e));
        const double game_wdl = 0.5 * (entry.result + 1.0);
        batch.targets[i] = static_cast<float>((1.0 - settings.wdl_lambda) * eval_wdl + settings.wdl_lambda * game_wdl);
    }
    for (size_t i = 0; i < count; ++i) add_bag(count + i, entries[i].them, entries[i].pieces);
    batch.offsets[2 * count] = size;
    group_by_feature(batch, 2 * count);
    return size;
}

class Stream {
public:
    // The last val_chunks chunks are only used for validation.
    Stream(Settings settings, size_t val_chunks, size_t max_validation, size_t pool_size, int workers, uint64_t seed)
        : settings_(std::move(settings)), chunks_(find_chunks(settings_.path)), pool_size_(pool_size),
          seed_(seed), sample_state_(seed ^ 0xabcdef1234567890ULL) {
        if (chunks_.size() <= val_chunks) throw std::runtime_error("doğrulama ayrımı için yeterli BINP parçası yok");
        order_.resize(chunks_.size() - val_chunks);
        std::iota(order_.begin(), order_.end(), size_t{0});
        load_validation(max_validation);
        shuffle_chunks();
        pool_.reserve(pool_size_);
        for (int id = 1; id <= workers; ++id)
            workers_.emplace_back(&Stream::work, this, seed_ ^ (uint64_t(id) * 0x517cc1b727220a95ULL));
    }

    ~Stream() {
        stop({});
        for (std::thread& worker : workers_) worker.join();
    }

    size_t validation_size() const { return validation_.size(); }

    // Past the end, the last position repeats.
    int64_t validation_batch(size_t start, size_t count, const CsrBatch& batch) const {
        std::vector<Entry> chosen(count);
        for (size_t i = 0; i < count; ++i) chosen[i] = validation_[std::min(start + i, validation_.size() - 1)];
        return build_batch(chosen.data(), count, settings_, batch);
    }

    // Random positions of the pool, each used once.
    int64_t next_batch(size_t count, const CsrBatch& batch) {
        if (count > pool_size_) throw std::runtime_error("konum havuzu batch boyutundan küçük");
        std::vector<Entry> chosen(count);
        {
            std::unique_lock lock(pool_mutex_);
            const size_t enough = std::max(count, std::min<size_t>(pool_size_ / 2, 131072));
            pool_filled_.wait(lock, [&] { return stopped_ || pool_.size() >= enough; });
            if (stopped_) throw std::runtime_error(failure_);
            for (Entry& entry : chosen) {
                Entry& picked = pool_[next_random(sample_state_) % pool_.size()];
                entry = std::exchange(picked, pool_.back());
                pool_.pop_back();
            }
        }
        pool_drained_.notify_all();
        return build_batch(chosen.data(), count, settings_, batch);
    }

    void stats(uint64_t* out) {
        *out++ = raw_;
        *out++ = quiet_;
        *out++ = sharp_;
        *out++ = kept_;
        std::lock_guard lock(order_mutex_);
        *out = epoch_;
    }

private:
    void load_validation(size_t limit) {
        std::ifstream file = open_file(settings_.path);
        uint64_t state = seed_ ^ 0x9999888877776666ULL;
        for (size_t i = order_.size(); i < chunks_.size() && validation_.size() < limit; ++i)
            read_chunk(file, chunks_[i], [&](const binpack::TrainingDataEntry& data) {
                // One in six positions, to reach every validation chunk.
                const std::optional<Entry> entry = encode(data, settings_);
                if (entry && next_random(state) % 6 == 0) validation_.push_back(*entry);
                return validation_.size() < limit;
            });
    }

    void shuffle_chunks() {
        std::mt19937_64 random(seed_ + epoch_ * 0x9e3779b97f4a7c15ULL);
        std::shuffle(order_.begin(), order_.end(), random);
        cursor_ = 0;
        ++epoch_;
    }

    size_t next_chunk() {
        std::lock_guard lock(order_mutex_);
        if (cursor_ == order_.size()) shuffle_chunks();
        return order_[cursor_++];
    }

    void stop(const std::string& failure) {
        {
            std::lock_guard lock(pool_mutex_);
            stopped_ = true;
            failure_ = failure;
        }
        pool_filled_.notify_all();
        pool_drained_.notify_all();
    }

    void work(uint64_t state) {
        try {
            std::ifstream file = open_file(settings_.path);
            std::vector<Entry> entries;
            do {
                entries.clear();
                uint64_t raw = 0, quiet = 0, sharp = 0;
                read_chunk(file, chunks_[next_chunk()], [&](const binpack::TrainingDataEntry& data) {
                    ++raw;
                    const std::optional<Entry> entry = encode(data, settings_);
                    if (!entry) return true;
                    ++quiet;
                    if (entry->dull && settings_.draw_keep_prob < 1.0 &&
                        double(next_random(state) >> 11) * 0x1p-53 > settings_.draw_keep_prob) return true;
                    sharp += entry->sharp;
                    entries.push_back(*entry);
                    return true;
                });
                raw_ += raw;
                quiet_ += quiet;
                sharp_ += sharp;
                kept_ += entries.size();
            } while (add_to_pool(entries));
        } catch (const std::exception& error) {
            stop(error.what());
        }
    }

    // In small slices, so a batch never waits for a whole chunk. False once stopped.
    bool add_to_pool(const std::vector<Entry>& entries) {
        for (size_t done = 0; done < entries.size();) {
            std::unique_lock lock(pool_mutex_);
            pool_drained_.wait(lock, [&] { return stopped_ || pool_.size() < pool_size_; });
            if (stopped_) return false;
            const size_t count = std::min({size_t{8192}, entries.size() - done, pool_size_ - pool_.size()});
            pool_.insert(pool_.end(), entries.begin() + done, entries.begin() + done + count);
            done += count;
            lock.unlock();
            pool_filled_.notify_all();
        }
        std::lock_guard lock(pool_mutex_);
        return !stopped_;
    }

    const Settings settings_;
    const std::vector<Chunk> chunks_;
    const size_t pool_size_;
    const uint64_t seed_;
    std::vector<Entry> validation_;

    std::mutex order_mutex_;
    std::vector<size_t> order_;  // training chunks in the order of this epoch
    size_t cursor_ = 0;
    uint64_t epoch_ = 0;

    std::mutex pool_mutex_;
    std::condition_variable pool_drained_;
    std::condition_variable pool_filled_;
    std::vector<Entry> pool_;
    bool stopped_ = false;
    std::string failure_;
    uint64_t sample_state_;

    std::atomic<uint64_t> raw_ = 0;
    std::atomic<uint64_t> quiet_ = 0;
    std::atomic<uint64_t> sharp_ = 0;
    std::atomic<uint64_t> kept_ = 0;
    std::vector<std::thread> workers_;
};

thread_local std::string last_error;

// Result of call(), or `failed` with the reason in bp_error().
template <typename Call, typename Result>
Result guarded(Call call, Result failed) {
    try {
        return call();
    } catch (const std::exception& error) {
        last_error = error.what();
        return failed;
    }
}

}  // namespace

extern "C" {

// Reason of the last failed call on this thread.
const char* bp_error() { return last_error.c_str(); }

Stream* bp_open(const char* path, size_t val_chunks, size_t max_validation, int max_abs_cp, int mat_unit,
                double draw_keep_prob, double cp_scale_e, double wdl_lambda, size_t pool_size, int workers,
                uint64_t seed) {
    return guarded([&] {
        return new Stream({path, max_abs_cp, mat_unit, draw_keep_prob, cp_scale_e, wdl_lambda},
                          val_chunks, max_validation, pool_size, workers, seed);
    }, static_cast<Stream*>(nullptr));
}

size_t bp_validation_size(const Stream* stream) { return stream->validation_size(); }

// Both return the number of features or -1.
int64_t bp_validation_batch(const Stream* stream, size_t start, size_t count, const CsrBatch* batch) {
    return guarded([&] { return stream->validation_batch(start, count, *batch); }, int64_t{-1});
}

int64_t bp_next_batch(Stream* stream, size_t count, const CsrBatch* batch) {
    return guarded([&] { return stream->next_batch(count, *batch); }, int64_t{-1});
}

// Positions read, quiet, sharp and kept, then the epoch.
void bp_stats(Stream* stream, uint64_t* out) { stream->stats(out); }

void bp_close(Stream* stream) { delete stream; }

}  // extern "C"
