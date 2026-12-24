// Native half of sbin_tool.py, built from the engine headers: the FEN codec, record
// validation, selection, label calibration and NNUE training batches.

#include "csr.h"
#include "../engine/src/movegen.h"
#include "../engine/src/sbin_format.h"

#include <algorithm>
#include <array>
#include <bit>
#include <cmath>
#include <cstdint>
#include <cstring>
#include <string>
#include <utility>
#include <vector>

namespace {

// Bits of a filter mask; sbin_tool.FILTERS has the names.
enum Filter : uint64_t {
    SkipMate = 1,      // +-2000 cp mate sentinel with a decisive stored WDL
    SkipCheck = 2,     // the side to move is in check
    SkipTactical = 4,  // a capture or promotion wins material
};

// Slots of the stats[] array; sbin_tool.STAT_NAMES has the names. The first six are
// also the verdicts of sbin_screen_batch, where Selected means usable.
enum Stat : uint8_t {
    Selected, Invalid, Duplicate, Mate, Check, Tactical, Scanned, NextOffset,
    Endgame, LateMiddle, Midgame, Opening, Puzzles, Sacrifices, Sharp, Mirrored,
    Sac1, Sac2, Sac3, Sac4, Sac5, Sac9, StatCount
};

// Calls visit(square, piece) for every piece of a record in square order.
template <typename Visit>
void for_each_piece(const PackedPosition& record, Visit visit) {
    int index = 0;
    for (uint64_t rest = record.occupied; rest; ++index)
        visit(pop_lsb(rest), record.pieces[index / 2] >> (index % 2 * 4) & 15);
}

// Inverse of pack_position with all keys zero. False for a record no game can produce:
// bad ranges, piece codes or padding, an implausible board or impossible checks.
bool unpack_position(const PackedPosition& record, Position& pos) {
    const auto within = [](int64_t value, int64_t low, int64_t high) { return low <= value && value <= high; };
    if (!within(record.flags, 0, 31) || !within(record.halfmove, 0, UINT16_MAX) ||
        !within(record.fullmove, 1, UINT32_MAX) || !within(record.ep_file, 0, 8) ||
        !within(record.wdl, 0, 65535) || !within(record.stored_wdl, 0, 65535)) return false;

    pos = Position{};
    bool codes_valid = true;
    for_each_piece(record, [&](int sq, int piece) {
        if (piece < Pieces::WPawn || piece > Pieces::BKing) {
            codes_valid = false;
            return;
        }
        pos.board[sq] = static_cast<uint8_t>(piece);
        pos.colors_bb[get_color(piece)] |= 1ULL << sq;
        pos.pieces_bb[get_piece_type(piece)] |= 1ULL << sq;
    });
    const int count = pop_count(record.occupied);
    if (!codes_valid || (count % 2 && record.pieces[count / 2] >> 4)) return false;
    if (std::any_of(record.pieces + (count + 1) / 2, std::end(record.pieces), [](uint8_t pair) { return pair != 0; }))
        return false;

    pos.color = record.flags & 1;
    pos.halfmoves = static_cast<uint16_t>(record.halfmove);
    pos.fullmove = static_cast<uint32_t>(record.fullmove);
    if (record.ep_file) pos.ep_square = static_cast<uint8_t>((pos.color ? 16 : 40) + record.ep_file - 1);
    for (const int color : {Colors::White, Colors::Black}) {
        const int first = 56 * color;
        for (const auto [side, right, rook_sq] : {std::array{Sides::Kingside + 0, 2, first + 7},
                                                  std::array{Sides::Queenside + 0, 4, first}}) {
            const bool allowed = record.flags & (right << (2 * color));
            if (allowed && (pos.board[first + 4] != Pieces::WKing + color ||
                            pos.board[rook_sq] != Pieces::WRook + color)) return false;
            pos.castling_squares[color][side] = static_cast<uint8_t>(allowed ? rook_sq : SquareNone);
        }
    }
    if (!is_plausible(pos)) return false;

    // Two checkers need a slider among them, and right after a double push only that
    // pawn or a slider can give check.
    const uint64_t checkers = get_checkers(pos);
    const uint64_t leapers = checkers & ~(diagonal_sliders(pos) | straight_sliders(pos));
    if (pop_count(checkers) > 2 || pop_count(leapers) > 1) return false;
    return pos.ep_square == SquareNone || !(leapers & ~(1ULL << ep_victim_square(pos, pos.ep_square)));
}

// Position identity as the network sees it: the board from the side to move's point
// of view, so color-flipped twins share a key. Never 0.
uint64_t group_key(const PackedPosition& record) {
    const int flip = record.flags & 1;
    uint64_t hash = 0;
    for_each_piece(record, [&](int sq, int piece) {
        hash ^= mix_key(uint64_t(sq ^ (56 * flip)) * 16 + uint64_t(piece ^ flip) + 1);
    });
    const uint64_t key = mix_key(hash ^ uint64_t(pop_count(record.occupied)));
    return key ? key : 1;
}

// Active input features of both sides; returns the piece count.
int position_features(const PackedPosition& record, int64_t* us, int64_t* them) {
    std::array<int, 2> kings{};
    for_each_piece(record, [&](int sq, int piece) {
        if (get_piece_type(piece) == PieceTypes::King) kings[get_color(piece)] = sq;
    });
    const size_t w_bucket = KingBucketTable[kings[0]];
    const size_t b_bucket = KingBucketTable[kings[1] ^ 56];
    int64_t* white = record.flags & 1 ? them : us;
    int64_t* black = record.flags & 1 ? us : them;
    int count = 0;
    for_each_piece(record, [&](int sq, int piece) {
        const auto [white_index, black_index] = feature_indices(piece, sq, w_bucket, b_bucket);
        white[count] = static_cast<int64_t>(white_index);
        black[count++] = static_cast<int64_t>(black_index);
    });
    return count;
}

bool is_mate_record(const PackedPosition& record) {
    return (record.eval == 2000 || record.eval == -2000) &&
           (record.stored_wdl == 0 || record.stored_wdl == 65535);
}

// WDL label from the cp field (cp_scale cp are odds of 10 to 1) blended with the stored WDL.
int64_t calibrated_wdl(const PackedPosition& record, double lambda, double cp_scale = SCALE) {
    if (is_mate_record(record)) return record.eval > 0 ? 65535 : 0;
    const double cp = static_cast<double>(record.eval);
    const double positive = 1.0 / (1.0 + std::exp(-std::abs(cp) * std::log(10.0) / cp_scale));
    const double cp_wdl = cp < 0 ? 1.0 - positive : positive;
    const double value = (1.0 - lambda) * cp_wdl + lambda * (record.stored_wdl / 65535.0);
    return static_cast<int64_t>(std::llround(value * 65535.0));
}

// A capture or promotion that wins material by static exchange.
bool has_winning_tactic(const Position& pos) {
    std::array<Move, MaxMoves> moves;
    const int count = movegen(pos, moves.data(), 0, Generate::GenCaptures);
    return std::any_of(moves.begin(), moves.begin() + count, [&](Move move) { return SEE(pos, move, 1); });
}

// The first filter that rejects an unpacked record, else Selected.
Stat filter_verdict(const PackedPosition& record, const Position& pos, uint64_t filters) {
    if ((filters & SkipMate) && is_mate_record(record)) return Mate;
    if ((filters & SkipCheck) && get_checkers(pos)) return Check;
    if ((filters & SkipTactical) && has_winning_tactic(pos)) return Tactical;
    return Selected;
}

Stat screen(const PackedPosition& record, uint64_t filters, Position& pos) {
    return unpack_position(record, pos) ? filter_verdict(record, pos, filters) : Invalid;
}

// Endgame, LateMiddle, Midgame or Opening.
Stat position_phase(const Position& pos) {
    int material = 0;
    for (int type = PieceTypes::Pawn; type < PieceTypes::King; ++type)
        material += pop_count(pos.pieces_bb[type]) * MaterialValues[type];
    if (material <= 3000) return Endgame;
    if (material <= 4200) return LateMiddle;
    if (pos.fullmove > 1) return pos.fullmove <= 10 ? Opening : Midgame;
    // Sources without move numbers: an opening has at least six pieces of each side at home.
    return pop_count(pos.colors_bb[0] & Ranks[0]) >= 6 && pop_count(pos.colors_bb[1] & Ranks[7]) >= 6
               ? Opening : Midgame;
}

// Sac1..Sac9 if the side to move has given material without standing worse, else Selected.
Stat sacrifice_kind(const Position& pos, int64_t white_cp) {
    const uint64_t own = pos.colors_bb[pos.color];
    const uint64_t enemy = pos.colors_bb[pos.color ^ 1];
    const auto fewer = [&](uint64_t kind) { return pop_count(kind & enemy) - pop_count(kind & own); };
    const int queens = fewer(pos.pieces_bb[PieceTypes::Queen]);
    const int rooks = fewer(pos.pieces_bb[PieceTypes::Rook]);
    const int minors = fewer(pos.pieces_bb[PieceTypes::Knight] | pos.pieces_bb[PieceTypes::Bishop]);
    const int down = queens * MaterialValues[PieceTypes::Queen] + rooks * MaterialValues[PieceTypes::Rook] +
                     minors * MaterialValues[PieceTypes::Knight] +
                     fewer(pos.pieces_bb[PieceTypes::Pawn]) * MaterialValues[PieceTypes::Pawn];
    if (down < 80 || (pos.color ? white_cp > 30 : white_cp < -30)) return Selected;
    if (queens > 0) return Sac9;
    if (rooks > 0) return Sac5;
    if (minors > 0) return down >= 350 ? Sac4 : Sac3;
    return down >= 180 ? Sac2 : Sac1;
}

// Left-right mirror image; only defined without castling rights.
PackedPosition mirrored_record(const PackedPosition& record, const Position& pos) {
    Position mirror = pos;
    mirror.colors_bb.fill(0);
    for (int sq = 0; sq < 64; ++sq) {
        const int piece = mirror.board[sq ^ 7] = pos.board[sq];
        if (piece) mirror.colors_bb[get_color(piece)] |= 1ULL << (sq ^ 7);
    }
    if (pos.ep_square != SquareNone) mirror.ep_square = pos.ep_square ^ 7;
    PackedPosition out = pack_position(mirror);
    out.eval = record.eval;
    out.wdl = record.wdl;
    out.stored_wdl = record.stored_wdl;
    return out;
}

// Open-addressing set of nonzero 64-bit keys.
class KeySet {
public:
    explicit KeySet(size_t expected) : slots_(std::bit_ceil(expected * 2 + 16)), mask_(slots_.size() - 1) {}

    // False if the key is already there.
    bool insert(uint64_t key) {
        size_t slot = key & mask_;
        while (slots_[slot] && slots_[slot] != key) slot = (slot + 1) & mask_;
        return std::exchange(slots_[slot], key) != key;
    }

private:
    std::vector<uint64_t> slots_;
    size_t mask_;
};

// Visits [start, count) then [0, start) until visit() returns false.
template <typename Visit>
void scan_wrapped(size_t count, size_t start, uint64_t* stats, Visit visit) {
    for (size_t step = 0; step < count; ++step) {
        const size_t row = (start + step) % count;
        ++stats[Scanned];
        stats[NextOffset] = (row + 1) % count;
        if (!visit(row)) return;
    }
}

}  // namespace

extern "C" {

int sbin_format_version() { return static_cast<int>(SbinHeader{}.version); }
int sbin_stat_count() { return StatCount; }

// Fills sbin_tool.Engine: the network's sizes and arithmetic, then the unit of UCI scores.
void sbin_engine_constants(int64_t* out) {
    for (const int64_t value : std::initializer_list<int64_t>{
             FEATURE_SLOTS, INPUT_SIZE, LAYER1_SIZE, OUTPUT_BUCKETS, DEEP_SLICE, L2_SIZE, L3_SIZE,
             QA, QB, SCALE, OUTPUT_WEIGHT_MAX, MaxEval, NormalizationFactor}) *out++ = value;
}

int sbin_king_bucket(int square) { return KingBucketTable[square]; }

bool sbin_pack_fen(const char* fen, float wdl, int64_t eval, PackedPosition* out) {
    Position pos;
    if (!(wdl >= 0 && wdl <= 1) || !set_board(pos, fen)) return false;
    *out = pack_position(pos);
    out->eval = eval;
    out->wdl = out->stored_wdl = std::lround(wdl * 65535.0f);
    return unpack_position(*out, pos);
}

bool sbin_unpack_fen(const PackedPosition* record, char* fen, size_t size) {
    Position pos;
    if (!unpack_position(*record, pos)) return false;
    const std::string text = export_fen(pos);
    if (text.size() >= size) return false;
    std::memcpy(fen, text.c_str(), text.size() + 1);
    return true;
}

size_t sbin_count_valid(const PackedPosition* records, size_t count) {
    Position pos;
    return std::count_if(records, records + count,
                         [&](const PackedPosition& record) { return unpack_position(record, pos); });
}

void sbin_screen_batch(const PackedPosition* records, size_t count, uint64_t filters, uint8_t* verdicts) {
    Position pos;
    for (size_t i = 0; i < count; ++i) verdicts[i] = screen(records[i], filters, pos);
}

// Indices in sbin_tool.PHASES of valid records.
void sbin_phases(const PackedPosition* records, size_t count, uint8_t* phases) {
    Position pos;
    for (size_t i = 0; i < count; ++i) {
        unpack_position(records[i], pos);
        phases[i] = position_phase(pos) - Endgame;
    }
}

void sbin_group_keys(const PackedPosition* records, size_t count, uint64_t* keys) {
    std::transform(records, records + count, keys, group_key);
}

void sbin_calibrate_labels(PackedPosition* records, size_t count, double lambda, double cp_scale) {
    for (size_t i = 0; i < count; ++i) records[i].wdl = calibrated_wdl(records[i], lambda, cp_scale);
}

// One training batch of valid records. Returns the number of features or -1 for a bad row.
int64_t sbin_build_batch(const PackedPosition* records, size_t record_count,
                         const int64_t* rows, size_t count, float dropout, uint64_t seed,
                         const CsrBatch* batch) {
    int64_t* const indices = batch->indices;
    int64_t* const offsets = batch->offsets;
    constexpr uint64_t golden = 0x9e3779b97f4a7c15ULL;
    const uint64_t keep = uint64_t((1.0 - double(dropout)) * 18446744073709551615.0);
    // Drops features at random; returns how many are left.
    const auto thin_out = [&](int64_t* features, int size, uint64_t& state) {
        if (dropout <= 0.0f) return size;
        int kept = 0;
        for (int k = 0; k < size; ++k)
            if (mix_key(state += golden) <= keep) features[kept++] = features[k];
        return kept;
    };
    std::vector<int64_t> them(count * FEATURE_SLOTS);
    std::vector<int> them_count(count);
    int64_t entries = 0;
    for (size_t i = 0; i < count; ++i) {
        const int64_t row = rows[i];
        if (row < 0 || static_cast<size_t>(row) >= record_count) return -1;
        const PackedPosition& record = records[row];
        int64_t* us = indices + entries;
        int64_t* other = them.data() + i * FEATURE_SLOTS;
        const int pieces = position_features(record, us, other);
        uint64_t state = mix_key(seed ^ (uint64_t(row) * golden));
        offsets[i] = entries;
        entries += thin_out(us, pieces, state);
        them_count[i] = thin_out(other, pieces, state);
        batch->buckets[i] = static_cast<int64_t>(output_bucket(pieces));
        const float wdl = record.wdl / 65535.0f;
        batch->targets[i] = record.flags & 1 ? 1.0f - wdl : wdl;
    }
    for (size_t i = 0; i < count; ++i) {
        offsets[count + i] = entries;
        std::copy_n(them.data() + i * FEATURE_SLOTS, them_count[i], indices + entries);
        entries += them_count[i];
    }
    offsets[2 * count] = entries;
    group_by_feature(*batch, 2 * count);
    return entries;
}

// Fills the quotas (endgame, late_middle, midgame, opening) from [start, count) then
// [0, start). Returns the number of records written to out, or -1 for a bad start.
int64_t sbin_select_base(const PackedPosition* source, size_t count, size_t start,
                         const uint64_t quotas[4], uint64_t filters, bool labels_cp,
                         double lambda, PackedPosition* out, uint64_t* stats) {
    std::fill_n(stats, StatCount, 0);
    if (start >= count) return -1;
    const uint64_t target = quotas[0] + quotas[1] + quotas[2] + quotas[3];
    KeySet seen(target);
    Position pos;
    scan_wrapped(count, start, stats, [&](size_t row) {
        const PackedPosition& record = source[row];
        if (!unpack_position(record, pos)) {
            ++stats[Invalid];
            return true;
        }
        const Stat phase = position_phase(pos);
        if (stats[phase] >= quotas[phase - Endgame]) return true;
        Stat verdict = filter_verdict(record, pos, filters);
        if (verdict == Selected && !seen.insert(group_key(record))) verdict = Duplicate;
        if (verdict == Selected) {
            PackedPosition& chosen = out[stats[Selected]] = record;
            if (labels_cp) chosen.wdl = calibrated_wdl(record, lambda);
            ++stats[phase];
        }
        ++stats[verdict];
        return stats[Selected] < target;
    });
    return static_cast<int64_t>(stats[Selected]);
}

// Puzzle rows first, then sacrifices and sharp positions from the source (count may
// be 0). Returns the number of records written to out, or -1 for a bad start or target.
int64_t sbin_select_aggressive(const PackedPosition* puzzles, const int64_t* puzzle_rows,
                               size_t puzzle_count, const PackedPosition* source, size_t count,
                               size_t start, uint64_t target, double sac_ratio,
                               bool augment_mirror, uint64_t filters, bool labels_cp,
                               double lambda, PackedPosition* out, uint64_t* stats) {
    std::fill_n(stats, StatCount, 0);
    if (!target || (count && start >= count)) return -1;
    KeySet seen(target);
    Position pos;
    const auto add = [&](const PackedPosition& record) {
        if (!seen.insert(group_key(record))) return false;
        out[stats[Selected]++] = record;
        return true;
    };
    for (size_t i = 0; i < puzzle_count && stats[Selected] < target; ++i) {
        const PackedPosition& record = puzzles[puzzle_rows[i]];
        const Stat verdict = screen(record, filters, pos);
        ++stats[verdict != Selected ? verdict : add(record) ? Puzzles : Duplicate];
    }

    // Puzzles count as sacrifices; sharp positions fill the rest of the target.
    const uint64_t sac_limit = std::clamp<uint64_t>(uint64_t(double(target) * sac_ratio), stats[Puzzles], target);
    const uint64_t sharp_limit = target - sac_limit;
    stats[Sacrifices] = stats[Puzzles];
    if (stats[Selected] == target) return static_cast<int64_t>(target);
    scan_wrapped(count, start, stats, [&](size_t row) {
        PackedPosition record = source[row];
        if (!unpack_position(record, pos)) {
            ++stats[Invalid];
            return true;
        }
        const Stat sac = sacrifice_kind(pos, record.eval);
        const bool sharp = position_phase(pos) != Endgame && (record.eval > 50 || record.eval < -50);
        Stat group;
        if (sac != Selected && stats[Sacrifices] < sac_limit) group = Sacrifices;
        else if (sharp && stats[Sharp] < sharp_limit) group = Sharp;
        else return true;
        const Stat verdict = filter_verdict(record, pos, filters);
        if (verdict != Selected) {
            ++stats[verdict];
            return true;
        }
        if (labels_cp) record.wdl = calibrated_wdl(record, lambda);
        if (!add(record)) {
            ++stats[Duplicate];
            return true;
        }
        ++stats[group];
        if (group == Sacrifices) ++stats[sac];
        const bool castling_rights = record.flags > 1;
        if (augment_mirror && !castling_rights && stats[group] < (group == Sharp ? sharp_limit : sac_limit) &&
            add(mirrored_record(record, pos))) {
            ++stats[group];
            ++stats[Mirrored];
        }
        return stats[Selected] < target;
    });
    return static_cast<int64_t>(stats[Selected]);
}

}  // extern "C"
