#pragma once

#include "movegen.h"
#include "poly_random.h"

#include <algorithm>
#include <array>
#include <filesystem>
#include <fstream>
#include <random>
#include <unordered_map>
#include <vector>

// Opening book in Polyglot format.
class OpeningBook {
  struct Entry {
    uint16_t move;
    uint16_t weight;
  };
  std::unordered_map<uint64_t, std::vector<Entry>> positions_;
  std::array<uint64_t, 32> recent_keys_{};
  uint8_t recent_head_ = 0;

  template <typename Int>
  static Int read_big_endian(const unsigned char *bytes) noexcept {
    Int value = 0;
    for (size_t i = 0; i < sizeof(Int); ++i) value = static_cast<Int>((value << 8) | bytes[i]);
    return value;
  }

  // Castling is king takes own rook, as in our own move encoding.
  static uint16_t polyglot_move(Move move) noexcept {
    const int promotion =
        extract_type(move) == MoveTypes::Promotion ? extract_promo(move) + 1 : 0;
    return static_cast<uint16_t>((promotion << 12) | (extract_from(move) << 6) |
                                 extract_to(move));
  }

  static uint64_t polyglot_key(const Position &pos) noexcept {
    uint64_t key = pos.color == Colors::White ? poly_random[780] : 0ULL;
    for (int sq = 0; sq < 64; ++sq) {
      const int pc = pos.board[sq];
      if (!pc) continue;
      const int poly_piece =
          (get_piece_type(pc) - 1) * 2 + (get_color(pc) == Colors::White ? 1 : 0);
      key ^= poly_random[64 * poly_piece + sq];
    }

    static constexpr int kCastleOffsets[2][2] = {{769, 768}, {771, 770}};
    for (int c = 0; c < 2; ++c) {
      for (int s = 0; s < 2; ++s) {
        if (pos.castling_squares[c][s] != SquareNone) key ^= poly_random[kCastleOffsets[c][s]];
      }
    }
    if (ep_takers(pos)) key ^= poly_random[772 + get_file(pos.ep_square)];
    return key;
  }

 public:
  bool is_loaded() const noexcept { return !positions_.empty(); }
  void clear() noexcept { positions_.clear(); }
  void new_game() noexcept { recent_keys_.fill(0ULL); }

  // False if the file is missing or not a Polyglot book.
  bool load(const std::filesystem::path &path) {
    clear();
    std::ifstream stream(path, std::ios::binary);
    std::array<unsigned char, 16> record{};
    while (stream.read(reinterpret_cast<char *>(record.data()), record.size())) {
      const uint64_t key = read_big_endian<uint64_t>(record.data());
      if (key == 0ULL) continue;  // header text record

      const Entry entry{read_big_endian<uint16_t>(record.data() + 8),
                        read_big_endian<uint16_t>(record.data() + 10)};
      if (entry.move >= (5U << 12U) || ((entry.move >> 6U) & 63U) == (entry.move & 63U)) {
        return false;
      }
      positions_[key].push_back(entry);
    }
    return stream.eof() && stream.gcount() == 0 && is_loaded();
  }

  // Random book move by weight, or MoveNone when the position is not covered.
  Move pick(const Position &pos) {
    const uint64_t played_halfmoves =
        static_cast<uint64_t>(pos.fullmove - 1U) * 2ULL + pos.color;
    if (settings.book_depth_limit != 0 &&
        played_halfmoves >= static_cast<uint64_t>(settings.book_depth_limit)) {
      return MoveNone;
    }
    const uint64_t key = polyglot_key(pos);
    const auto known = positions_.find(key);
    if (known == positions_.end()) return MoveNone;

    std::array<Move, MaxMoves> legal;
    const int legal_count = legal_movegen(pos, legal.data());
    std::vector<std::pair<Move, unsigned>> pool;
    unsigned weight_sum = 0;
    for (const Entry &entry : known->second) {
      if (entry.weight < settings.book_min_weight) continue;
      const Move *const move =
          std::find_if(legal.data(), legal.data() + legal_count,
                       [&](Move m) { return polyglot_move(m) == entry.move; });
      if (move == legal.data() + legal_count) continue;
      weight_sum += entry.weight;
      pool.emplace_back(*move, weight_sum);
    }
    if (weight_sum == 0) return MoveNone;

    const unsigned draw = std::uniform_int_distribution<unsigned>(1, weight_sum)(Random::rd);
    const Move chosen = std::find_if(pool.begin(), pool.end(), [draw](const auto &item) {
                          return draw <= item.second;
                        })->first;

    // Leave the book now and then in a position it already answered.
    if (std::find(recent_keys_.begin(), recent_keys_.end(), key) != recent_keys_.end() &&
        std::uniform_int_distribution<int>(0, 99)(Random::rd) < BookRepeatSkipPct) {
      return MoveNone;
    }
    recent_keys_[recent_head_++ % recent_keys_.size()] = key;
    return chosen;
  }
};

inline OpeningBook opening_book;
