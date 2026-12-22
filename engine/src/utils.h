#pragma once

#include "bitboard.h"
#include "defs.h"
#include "nnue.h"
#include "poly_random.h"

#include <algorithm>
#include <atomic>
#include <cctype>
#include <condition_variable>
#include <cstdarg>
#include <cstdio>
#include <cstdlib>
#include <filesystem>
#include <fstream>
#include <iostream>
#include <memory>
#include <mutex>
#include <string>
#include <thread>
#include <unordered_map>
#include <utility>
#include <vector>

inline std::filesystem::path engine_directory;

inline std::string resolve_file_path(const std::string &name) {
  namespace fs = std::filesystem;
  const fs::path input_path(name);
  if (name.empty() || input_path.is_absolute()) return name;

  std::error_code ec;
  if (fs::is_regular_file(input_path, ec)) return input_path.string();
  if (!engine_directory.empty()) {
    const fs::path rel_to_exe = engine_directory / input_path;
    if (fs::is_regular_file(rel_to_exe, ec)) return rel_to_exe.string();
  }
  return name;
}

using uint128_t = unsigned __int128;

struct BookEntry {
  Action move;
  uint16_t weight;
};

class OpeningBook {
private:
  using Positions = std::unordered_map<uint64_t, std::vector<BookEntry>>;
  std::shared_ptr<const Positions> book_positions;

public:
  OpeningBook() = default;

  bool load_book(const std::string &path);
  Action probe_book(const BoardState &position, int min_weight = 1);
  bool is_loaded() const noexcept {
    return book_positions && !book_positions->empty();
  }
  void clear_book() noexcept { book_positions.reset(); }

  uint64_t polyglot_key(const BoardState &pos);

private:
  bool load_polyglot_book(const std::string &filename);
};

struct TimeManager {
  uint64_t allocated_time = 0;
  uint64_t max_time = 0;
  uint64_t soft_limit = 0;
  uint64_t hard_limit = 0;

  TimeManager() = default;

  void initialize(uint64_t time_left, uint64_t increment, int moves_to_go,
                  uint32_t game_move) noexcept;
  bool should_stop(uint64_t elapsed, bool best_move_stable,
                   bool eval_dropping = false,
                   bool is_movetime = false) noexcept;
};

constexpr int MinUciElo = 1000;
constexpr int MaxUciElo = 3200;
constexpr int DefaultUciElo = 3000;

struct ThreadInfoBase {
  uint16_t thread_id = 0;
  std::array<StateRecord, MaxGameLen> game_hist{};
  uint16_t game_ply = 0;
  uint16_t search_ply = 0;

  std::vector<RootAction> root_moves;

  std::chrono::steady_clock::time_point start_time;

  int seldepth = 0;

  uint64_t max_time = 0;
  uint64_t opt_time = 0;
  uint64_t original_opt = 0;

  uint16_t time_checks = 0;

  NNUE_State nnue_state;
  MoveBufferPool move_buffers;

  MultiArray<int16_t, 14, 64> HistoryScores{};
  MultiArray<int16_t, 14, 64, 14, 64> ContHistScores{};
  MultiArray<int16_t, 14, 64, 7> CapHistScores{};
  MultiArray<int16_t, MaxLowPlyHistDepth, 14, 64> LowPlyHistory{};
  MultiArray<int16_t, 2, 16384> PawnCorrHist{};
  MultiArray<int16_t, 2, 2, 16384> NonPawnCorrHist{};
  MultiArray<int16_t, 2, 16384> MajorCorrHist{};
  MultiArray<int16_t, 2, 16384> MinorCorrHist{};
  MultiArray<int16_t, 2, 14, 64> Cont1CorrHist{};
  MultiArray<int16_t, 2, 14, 64> Cont2CorrHist{};
  MultiArray<Action, MaxSearchPly + 1, 2> KillerMoves{};
  MultiArray<Action, 14, 64> CounterMoves{};

  uint16_t current_iter = 0;

  uint16_t multipv = 1;
  uint16_t multipv_index = 0;

  Action excluded_move = MoveNone;
  int nmp_min_ply = 0;
  std::array<Action, MaxActions> best_moves{};
  std::array<int, MaxActions> best_scores{};

  int max_iter_depth = MaxRootDepth;
  int mate_search = 0;
  uint64_t max_nodes_searched = UINT64_MAX / 2;

  std::array<Action, MaxSearchPly * MaxSearchPly> pv{};

  BoardState position;

  uint8_t searches = 0;
  bool infinite_search = false;
  bool root_moves_limited = false;

  uint64_t max_move_time = 0;
  uint64_t move_overhead = 30;

  uint16_t max_depth = 0;

  uint64_t max_nodes = 0;

  bool use_ponder = true;

  Action ponder_move = MoveNone;

  bool use_syzygy = false;
  std::string syzygy_path;

  TimeManager time_manager;
  bool is_movetime = false;
  bool best_move_stable = false;
  bool eval_dropping = false;
  int stability_counter = 0;

  OpeningBook opening_book;
  bool use_opening_book = false;
  std::string book_path;
  int book_depth_limit = 0;

  int syzygy_probe_depth = 6;
  int syzygy_probe_limit = 6;
  bool syzygy_50_move_rule = true;
  int book_min_weight = 0;
  int ponder_time_factor = 200;

  bool uci_limit_strength = false;
  int uci_elo = DefaultUciElo;

  std::array<uint64_t, 32> recent_book_keys{};
  uint8_t recent_book_head = 0;
  uint8_t root_color = Colors::White;

  std::array<uint64_t, 8192> eval_cache{};
};

inline uint64_t uci_elo_max_nodes(int elo) noexcept {
  const double bounded = static_cast<double>(std::clamp(elo, MinUciElo, MaxUciElo));
  const double norm = (bounded - MinUciElo) / static_cast<double>(MaxUciElo - MinUciElo);
  return static_cast<uint64_t>(std::llround(64.0 * std::pow(10.0, norm * 3.8)));
}

struct ThreadInfo : ThreadInfoBase {
  std::atomic<uint64_t> nodes{0};
  std::atomic<bool> pondering{false};

  ThreadInfo() = default;
  ThreadInfo(const ThreadInfo &other) : ThreadInfoBase(other) {
    nodes.store(other.nodes.load(std::memory_order_relaxed), std::memory_order_relaxed);
    pondering.store(other.pondering.load(std::memory_order_relaxed), std::memory_order_relaxed);
  }
  ThreadInfo &operator=(const ThreadInfo &other) {
    if (this != &other) {
      ThreadInfoBase::operator=(other);
      nodes.store(other.nodes.load(std::memory_order_relaxed), std::memory_order_relaxed);
      pondering.store(other.pondering.load(std::memory_order_relaxed), std::memory_order_relaxed);
    }
    return *this;
  }
};

inline RootAction *find_root_move(ThreadInfo &ti, Action move) noexcept {
  for (RootAction &item : ti.root_moves) {
    if (item.move == move) return &item;
  }
  return nullptr;
}

struct ThreadData {
  std::vector<std::unique_ptr<ThreadInfo>> thread_infos;
  std::vector<std::thread> threads;
  std::atomic<bool> stop{true};
  std::atomic<bool> emit_bestmove{true};

  std::atomic<bool> is_frc{false};
  std::mutex data_mutex;
  std::atomic<uint64_t> tb_hits{0};
  std::atomic<bool> pondering{false};
  std::atomic<int64_t> ponder_hit_time{-1};
  std::mutex control_mutex;
  std::condition_variable control_cv;

  std::mutex pool_mutex;
  std::condition_variable pool_start_cv;
  std::condition_variable pool_done_cv;
  uint64_t pool_generation{0};
  size_t pool_active{0};
  bool pool_shutdown{false};
  TranspositionTable *pool_table{nullptr};

  void shutdown_pool() noexcept {
    {
      std::lock_guard<std::mutex> lock(pool_mutex);
      if (threads.empty()) {
        thread_infos.clear();
        return;
      }
      pool_shutdown = true;
    }
    pool_start_cv.notify_all();
    for (std::thread &t : threads) {
      if (t.joinable()) t.join();
    }
    threads.clear();
    thread_infos.clear();
    {
      std::lock_guard<std::mutex> lock(pool_mutex);
      pool_shutdown = false;
      pool_active = 0;
      pool_table = nullptr;
    }
  }

  ~ThreadData() { shutdown_pool(); }
};

inline ThreadData thread_data;

inline void shutdown_worker_pool() noexcept { thread_data.shutdown_pool(); }

inline std::mutex &get_print_mutex() {
  static std::mutex io_mutex;
  return io_mutex;
}

inline bool search_output_enabled = true;

inline void safe_printf(const char *fmt, ...) {
  if (!search_output_enabled) return;
  std::lock_guard<std::mutex> guard(get_print_mutex());
  va_list args;
  va_start(args, fmt);
  std::vprintf(fmt, args);
  va_end(args);
  std::fflush(stdout);
}

constexpr int DefaultHashMB = 256;
inline uint64_t TT_size = 0;
inline TranspositionTable TT;
inline std::atomic<bool> TT_resizing{false};

constexpr inline int32_t score_to_tt(int32_t score, int32_t ply) noexcept {
  if (score == ScoreNone) return ScoreNone;
  if (score >= MateThreshold) return score + ply;
  if (score <= -MateThreshold) return score - ply;
  return score;
}

constexpr inline int32_t score_from_tt(int32_t score, int32_t ply) noexcept {
  if (score == ScoreNone) return ScoreNone;
  if (score >= MateThreshold) return score - ply;
  if (score <= -MateThreshold) return score + ply;
  return score;
}

inline uint64_t require_TT_size(const TranspositionTable &table) noexcept {
  // Search threads are idle before resizing or clearing the table.
  if (TT_resizing.load(std::memory_order_acquire) || table.empty()) {
    std::exit(EXIT_FAILURE);
  }
  return table.size();
}

inline uint64_t safe_TT_size() noexcept {
  std::lock_guard<std::mutex> guard(thread_data.data_mutex);
  return require_TT_size(TT);
}

inline int entry_quality(const TTEntry &entry, int searches) noexcept {
  const int elapsed_age = (MaxAge + searches - entry.get_age()) % MaxAge;
  return entry.depth - elapsed_age * TtAgePenalty + (entry.get_pv() ? TtPvBonus : 0);
}

namespace detail_util {

constexpr inline uint64_t tt_slot_index(uint64_t hash, uint64_t table_len) noexcept {
  return static_cast<uint64_t>((uint128_t(hash) * uint128_t(table_len)) >> 64);
}

constexpr inline uint8_t pack_age_bound(uint8_t age_gen, uint8_t bound_type,
                                        bool is_pv = false) noexcept {
  return static_cast<uint8_t>(((age_gen & 0x1FU) << 3U) | (is_pv ? 0x04U : 0U) |
                              (bound_type & 0x03U));
}

constexpr inline uint64_t pack_tt_data(int16_t static_eval, int16_t score,
                                       Move best_move, uint8_t depth,
                                       uint8_t age_bound) noexcept {
  return static_cast<uint64_t>(static_cast<uint16_t>(static_eval)) |
         (static_cast<uint64_t>(static_cast<uint16_t>(score)) << 16U) |
         (static_cast<uint64_t>(best_move) << 32U) |
         (static_cast<uint64_t>(depth) << 48U) |
         (static_cast<uint64_t>(age_bound) << 56U);
}

constexpr inline TTEntry unpack_tt_data(uint64_t word) noexcept {
  TTEntry e;
  e.static_eval = static_cast<int16_t>(static_cast<uint16_t>(word & 0xFFFFULL));
  e.score = static_cast<int16_t>(static_cast<uint16_t>((word >> 16U) & 0xFFFFULL));
  e.best_move = static_cast<Move>((word >> 32U) & 0xFFFFULL);
  e.depth = static_cast<uint8_t>((word >> 48U) & 0xFFULL);
  e.age_bound = static_cast<uint8_t>((word >> 56U) & 0xFFULL);
  return e;
}

constexpr inline uint64_t read_be64(const unsigned char *p) noexcept {
  uint64_t v = 0;
  for (int i = 0; i < 8; ++i) v = (v << 8) | p[i];
  return v;
}

constexpr inline uint16_t read_be16(const unsigned char *p) noexcept {
  return static_cast<uint16_t>((static_cast<unsigned>(p[0]) << 8) | p[1]);
}

}  // namespace detail_util

inline void clear_thread_tables(ThreadInfo &ti) noexcept {
  ti.HistoryScores.fill({});
  ti.ContHistScores.fill({});
  ti.CapHistScores.fill({});
  ti.LowPlyHistory.fill({});
  ti.PawnCorrHist.fill({});
  ti.NonPawnCorrHist.fill({});
  ti.MajorCorrHist.fill({});
  ti.MinorCorrHist.fill({});
  ti.Cont1CorrHist.fill({});
  ti.Cont2CorrHist.fill({});
  ti.KillerMoves.fill({});
  ti.CounterMoves.fill({});
  ti.eval_cache.fill(0ULL);
}

inline void new_game(ThreadInfo &ti, TranspositionTable &table,
                     bool clear_tt = true) {
  std::lock_guard<std::mutex> guard(thread_data.data_mutex);
  ti.thread_id = 0;
  ti.game_ply = 0;
  ti.search_ply = 0;
  ti.searches = 0;
  ti.nodes.store(0);

  clear_thread_tables(ti);
  ti.game_hist.fill({});
  ti.recent_book_keys.fill(0);
  ti.recent_book_head = 0;

  for (auto &helper : thread_data.thread_infos) {
    clear_thread_tables(*helper);
    helper->searches = 0;
    helper->nodes.store(0, std::memory_order_relaxed);
  }

  if (clear_tt) {
    TT_resizing.store(true, std::memory_order_release);
    table.clear();
    TT_resizing.store(false, std::memory_order_release);
  }
}

inline void resize_TT(int size_mb) {
  std::lock_guard<std::mutex> guard(thread_data.data_mutex);
  const int bounded_mb = std::clamp(size_mb, 1, 131072);
  TT_resizing.store(true, std::memory_order_release);

  const uint64_t bucket_count =
      std::max<uint64_t>(1ULL, static_cast<uint64_t>(bounded_mb) * 1024ULL * 1024ULL / sizeof(TTBucket));
  try {
    TT.resize(bucket_count);
    TT_size = TT.size();
  } catch (const std::bad_alloc &) {
    std::exit(EXIT_FAILURE);
  }
  TT_resizing.store(false, std::memory_order_release);
}

inline void safe_TT_prefetch(uint64_t hash) noexcept {
  const uint64_t len = require_TT_size(TT);
  const uint64_t idx = detail_util::tt_slot_index(hash, len);
  __builtin_prefetch(&TT[static_cast<size_t>(idx)], 0, 1);
}

inline TTEntry probe_entry(uint64_t hash, bool &hit, uint8_t searches,
                           TranspositionTable &table) noexcept {
  const uint64_t len = require_TT_size(table);
  const uint64_t idx = detail_util::tt_slot_index(hash, len);
  TTBucket &bucket = table[static_cast<size_t>(idx)];

  const int cur_age = static_cast<int>(searches & 0x1FU);
  for (TTSlot &slot : bucket.entries) {
    const uint64_t d = slot.data.load(std::memory_order_relaxed);
    if (d == 0ULL) continue;
    const uint64_t k = slot.key.load(std::memory_order_relaxed);
    if ((k ^ d) == hash) {
      const TTEntry entry = detail_util::unpack_tt_data(d);
      if (entry.get_type() != EntryTypes::None) {
        if (entry.get_age() != cur_age) {
          const uint8_t refreshed_meta = detail_util::pack_age_bound(
              searches, entry.get_type(), entry.get_pv());
          const uint64_t refreshed = detail_util::pack_tt_data(
              entry.static_eval, entry.score, entry.best_move, entry.depth,
              refreshed_meta);
          slot.data.store(refreshed, std::memory_order_relaxed);
          slot.key.store(hash ^ refreshed, std::memory_order_relaxed);
        }
        hit = true;
        return entry;
      }
    }
  }

  hit = false;
  return TTEntry{};
}

inline void insert_entry(uint64_t hash, int depth, Action best_move,
                         int32_t static_eval, int32_t score, uint8_t bound_type,
                         uint8_t searches, bool tt_pv = false) noexcept {
  const uint64_t len = require_TT_size(TT);
  const uint64_t idx = detail_util::tt_slot_index(hash, len);
  auto &slots = TT[static_cast<size_t>(idx)].entries;

  const uint8_t clamped_depth = static_cast<uint8_t>(std::clamp(depth, 0, 255));
  TTSlot *empty_slot = nullptr;
  TTSlot *victim_slot = &slots[0];
  int min_quality = INT32_MAX;

  for (TTSlot &slot : slots) {
    const uint64_t d = slot.data.load(std::memory_order_relaxed);
    if (d == 0ULL) {
      if (!empty_slot) empty_slot = &slot;
      continue;
    }
    const uint64_t k = slot.key.load(std::memory_order_relaxed);
    const TTEntry existing = detail_util::unpack_tt_data(d);
    if ((k ^ d) == hash && existing.get_type() != EntryTypes::None) {
      const bool pv_flag = tt_pv || existing.get_pv();
      if (bound_type != EntryTypes::Exact &&
          ((depth == 0 && existing.depth > 0) ||
           existing.depth > depth + TtReplaceDepthMargin)) {
        const Move kept_move =
            (existing.best_move != MoveNone) ? existing.best_move : best_move;
        if (kept_move != existing.best_move || (pv_flag && !existing.get_pv())) {
          const uint8_t meta =
              detail_util::pack_age_bound(searches, existing.get_type(), pv_flag);
          const uint64_t updated = detail_util::pack_tt_data(
              existing.static_eval, existing.score, kept_move, existing.depth, meta);
          slot.data.store(updated, std::memory_order_relaxed);
          slot.key.store(hash ^ updated, std::memory_order_relaxed);
        }
        return;
      }
      const Move out_move = (best_move != MoveNone) ? best_move : existing.best_move;
      const uint8_t meta = detail_util::pack_age_bound(searches, bound_type, pv_flag);
      const uint64_t packed = detail_util::pack_tt_data(
          static_cast<int16_t>(static_eval), static_cast<int16_t>(score), out_move,
          clamped_depth, meta);
      slot.data.store(packed, std::memory_order_relaxed);
      slot.key.store(hash ^ packed, std::memory_order_relaxed);
      return;
    }
    const int q = entry_quality(existing, searches);
    if (q < min_quality) {
      min_quality = q;
      victim_slot = &slot;
    }
  }

  TTSlot *target = empty_slot ? empty_slot : victim_slot;
  const uint8_t meta = detail_util::pack_age_bound(searches, bound_type, tt_pv);
  const uint64_t packed = detail_util::pack_tt_data(
      static_cast<int16_t>(static_eval), static_cast<int16_t>(score), best_move,
      clamped_depth, meta);
  target->data.store(packed, std::memory_order_relaxed);
  target->key.store(hash ^ packed, std::memory_order_relaxed);
}

constexpr inline uint64_t mix_key(uint64_t val) noexcept {
  val = (val ^ (val >> 30)) * 0xbf58476d1ce4e5b9ULL;
  val = (val ^ (val >> 27)) * 0x94d049bb133111ebULL;
  return val ^ (val >> 31);
}

inline uint64_t castling_key(int color, int side, int square) noexcept {
  if (square == SquareNone) return 0ULL;
  return mix_key(zobrist_keys[castling_index + color * 2 + side] ^
                 static_cast<uint64_t>(square));
}

inline uint64_t ep_key(const BoardState &pos) noexcept {
  const int ep = pos.ep_square;
  const int stm = pos.color;
  if (!is_valid_square(ep)) return 0ULL;

  const int victim_sq = ep + (stm ? Directions::North : Directions::South);
  if (!is_valid_square(victim_sq) || pos.board[ep] != Pieces::Blank ||
      pos.board[victim_sq] != Pieces::WPawn + (stm ^ 1)) {
    return 0ULL;
  }

  const uint64_t king_mask = pos.colors_bb[stm] & pos.pieces_bb[PieceTypes::King];
  if (!king_mask) return 0ULL;
  const int king_sq = get_lsb(king_mask);
  const uint64_t base_occ = pos.colors_bb[0] | pos.colors_bb[1];

  uint64_t takers = PAWN_ATK_SAFE(stm ^ 1, ep) & pos.colors_bb[stm] &
                    pos.pieces_bb[PieceTypes::Pawn];
  while (takers) {
    const int taker_sq = pop_lsb(takers);
    const uint64_t after_occ =
        (base_occ & ~(1ULL << taker_sq) & ~(1ULL << victim_sq)) | (1ULL << ep);
    if (!(attackers_to(pos, king_sq, stm ^ 1, after_occ) & ~(1ULL << victim_sq))) {
      return mix_key(zobrist_keys[ep_index] ^ static_cast<uint64_t>(get_file(ep)));
    }
  }
  return 0ULL;
}

inline void calculate(BoardState &pos) noexcept {
  uint64_t full_hash = 0ULL;
  uint64_t pawn_hash = 0ULL;
  pos.non_pawn_key[Colors::White] = 0ULL;
  pos.non_pawn_key[Colors::Black] = 0ULL;
  pos.major_key = 0ULL;
  pos.minor_key = 0ULL;

  for (int sq = 0; sq < 64; ++sq) {
    const int pc = pos.board[sq];
    if (!pc) continue;
    const uint64_t k = zobrist_keys[get_zobrist_key(pc, sq)];
    full_hash ^= k;
    const int pt = get_piece_type(pc);
    if (pt == PieceTypes::Pawn) {
      pawn_hash ^= k;
    } else {
      pos.non_pawn_key[get_color(pc)] ^= k;
      if (is_major_corr_piece(pt)) pos.major_key ^= k;
      if (is_minor_corr_piece(pt)) pos.minor_key ^= k;
    }
  }

  if (pos.color) full_hash ^= zobrist_keys[side_index];
  full_hash ^= ep_key(pos);
  for (int stm = 0; stm < 2; ++stm) {
    for (int wing = 0; wing < 2; ++wing) {
      full_hash ^= castling_key(stm, wing, pos.castling_squares[stm][wing]);
    }
  }

  pos.zobrist_key = full_hash;
  pos.pawn_key = pawn_hash;
}

constexpr inline int get_corrhist_index(uint64_t key) noexcept {
  return static_cast<int>(key % 16384ULL);
}

inline int64_t time_elapsed(std::chrono::steady_clock::time_point start_time) noexcept {
  const auto now = std::chrono::steady_clock::now();
  return std::chrono::duration_cast<std::chrono::milliseconds>(now - start_time).count();
}

inline bool OpeningBook::load_book(const std::string &path) {
  clear_book();
  return !path.empty() && load_polyglot_book(resolve_file_path(path));
}

int legal_movegen(const BoardState &position, Action *moves);

inline Action OpeningBook::probe_book(const BoardState &position, int min_weight) {
  if (!is_loaded()) return MoveNone;
  const auto it = book_positions->find(polyglot_key(position));
  if (it == book_positions->end()) return MoveNone;

  std::array<Action, MaxActions> legal{};
  const int legal_count = legal_movegen(position, legal.data());
  const int floor_weight = std::max(0, min_weight);

  std::vector<BookEntry> pool;
  uint64_t weight_sum = 0;
  for (const BookEntry &raw_entry : it->second) {
    if (raw_entry.weight == 0 || raw_entry.weight < floor_weight) continue;

    const int target_from = extract_from(raw_entry.move);
    const int target_to = extract_to(raw_entry.move);
    const bool target_is_promo = extract_type(raw_entry.move) == MoveTypes::Promotion;
    const int target_promo = extract_promo(raw_entry.move);

    for (int i = 0; i < legal_count; ++i) {
      const Action m = legal[i];
      if (extract_from(m) != target_from || extract_to(m) != target_to) continue;
      const bool m_is_promo = extract_type(m) == MoveTypes::Promotion;
      if (m_is_promo != target_is_promo) continue;
      if (m_is_promo && extract_promo(m) != target_promo) continue;

      pool.push_back(BookEntry{m, raw_entry.weight});
      weight_sum += raw_entry.weight;
      break;
    }
  }

  if (weight_sum == 0) return MoveNone;
  uint64_t pick =
      std::uniform_int_distribution<uint64_t>(0, weight_sum - 1)(Random::rd);
  for (const BookEntry &cand : pool) {
    if (pick < cand.weight) return cand.move;
    pick -= cand.weight;
  }
  return MoveNone;
}

inline bool OpeningBook::load_polyglot_book(const std::string &filename) {
  std::ifstream stream(filename, std::ios::binary | std::ios::ate);
  if (!stream || stream.tellg() <= 0 || stream.tellg() % 16 != 0) return false;
  stream.seekg(0);

  auto loaded = std::make_shared<Positions>();
  std::array<unsigned char, 16> record{};
  while (stream.read(reinterpret_cast<char *>(record.data()), record.size())) {
    const uint64_t key = detail_util::read_be64(record.data());
    if (key == 0ULL) continue;

    const unsigned raw_move = detail_util::read_be16(record.data() + 8);
    const uint16_t weight = detail_util::read_be16(record.data() + 10);
    const int src = (raw_move >> 6) & 63;
    const int dst = raw_move & 63;
    const int promo = (raw_move >> 12) & 7;
    if ((raw_move & 0x8000U) != 0U || promo > 4 || src == dst) {
      clear_book();
      return false;
    }

    const Action move = promo ? pack_move_promo(src, dst, promo - 1)
                              : pack_move(src, dst, MoveTypes::Normal);
    (*loaded)[key].push_back(BookEntry{move, weight});
  }

  if (!stream.eof()) {
    clear_book();
    return false;
  }
  book_positions = std::move(loaded);
  return is_loaded();
}

inline uint64_t OpeningBook::polyglot_key(const BoardState &pos) {
  uint64_t key = 0ULL;

  for (int sq = 0; sq < 64; ++sq) {
    const int pc = pos.board[sq];
    if (!pc) continue;
    const int ptype = get_piece_type(pc);
    if (ptype >= PieceTypes::Pawn && ptype <= PieceTypes::King) {
      const int poly_piece =
          (ptype - 1) * 2 + (get_color(pc) == Colors::White ? 1 : 0);
      key ^= poly_random[64 * poly_piece + sq];
    }
  }

  static constexpr int kCastleOffsets[2][2] = {{769, 768}, {771, 770}};
  for (int c = 0; c < 2; ++c) {
    for (int s = 0; s < 2; ++s) {
      if (pos.castling_squares[c][s] != SquareNone) {
        key ^= poly_random[kCastleOffsets[c][s]];
      }
    }
  }

  if (pos.ep_square != SquareNone && pos.ep_square < 64) {
    const int ep_file = get_file(pos.ep_square);
    const int ep_rank = get_rank(pos.ep_square);
    if (ep_rank == (pos.color == Colors::White ? 5 : 2)) {
      const uint64_t ep_takers =
          PAWN_ATK_SAFE(pos.color ^ 1, pos.ep_square) &
          pos.colors_bb[pos.color] & pos.pieces_bb[PieceTypes::Pawn];
      if (ep_takers != 0ULL) key ^= poly_random[772 + ep_file];
    }
  }

  if (pos.color == Colors::White) key ^= poly_random[780];
  return key;
}

inline void TimeManager::initialize(uint64_t time_left, uint64_t increment,
                                    int moves_to_go, uint32_t game_move) noexcept {
  const uint64_t reserve = std::min<uint64_t>(
      static_cast<uint64_t>(TmReserveMax),
      time_left * static_cast<uint64_t>(TmReservePct) / 100ULL);
  const uint64_t usable =
      (time_left > reserve) ? (time_left - reserve) : std::max<uint64_t>(1ULL, time_left / 2ULL);

  if (moves_to_go > 0) {
    const uint64_t rem = static_cast<uint64_t>(moves_to_go);
    const uint64_t pool = usable + increment * (rem - 1ULL);
    allocated_time = std::min<uint64_t>(pool / rem, usable / 2ULL);
  } else {
    const double phase_scale =
        (game_move < static_cast<uint32_t>(TmOpeningMoves))
            ? (TmOpeningPct / 100.0)
            : ((game_move < static_cast<uint32_t>(TmMidgameMoves))
                   ? (TmMidgamePct / 100.0)
                   : (TmEndgamePct / 100.0));
    const double base_budget =
        (usable / static_cast<double>(TmBaseDiv) + increment * (TmIncPct / 100.0)) * phase_scale;
    allocated_time = std::max<uint64_t>(1ULL, static_cast<uint64_t>(base_budget));
  }

  allocated_time = std::min<uint64_t>(allocated_time, usable);
  max_time = std::max<uint64_t>(
      allocated_time,
      std::min<uint64_t>(allocated_time * static_cast<uint64_t>(TmMaxAllocMult) / 100ULL,
                         usable * static_cast<uint64_t>(TmMaxUsablePct) / 100ULL));
  hard_limit = std::min<uint64_t>(max_time, usable);
  soft_limit = std::min<uint64_t>(allocated_time, hard_limit);
}

inline bool TimeManager::should_stop(uint64_t elapsed, bool best_move_stable,
                                     bool eval_dropping,
                                     bool is_movetime) noexcept {
  if (elapsed >= hard_limit) return true;
  if (is_movetime) return false;
  if (elapsed >= soft_limit) {
    if (best_move_stable && !eval_dropping) return true;
    soft_limit = std::min<uint64_t>(
        soft_limit + allocated_time / static_cast<uint64_t>(TmSoftExtDiv), hard_limit);
  }
  return false;
}

inline void adjust_soft_limit(ThreadInfo &ti, uint64_t best_move_nodes,
                              int bm_stability,
                              double eval_scale = 1.0) noexcept {
  const uint64_t visited = ti.nodes.load(std::memory_order_relaxed);
  if (visited == 0) return;

  const double bm_share =
      std::clamp(static_cast<double>(best_move_nodes) / visited, 0.0, 1.0);
  const double raw_node_scale =
      (static_cast<double>(NodeTmFactor1) / 100.0 - bm_share) * NodeTmFactor2 / 100.0;
  const double node_scale = std::max(0.65, raw_node_scale);
  const double stability_scale =
      std::max(BmMinFactor / 100.0,
               BmFactor1 / 100.0 - (bm_stability * (BmStabilityStep / 100.0)));

  const long double scaled_time = static_cast<long double>(ti.original_opt) *
                                  node_scale * stability_scale * eval_scale;
  const uint64_t min_opt = std::min<uint64_t>(
      ti.max_time,
      std::max<uint64_t>(1ULL, ti.original_opt * static_cast<uint64_t>(TmMinOptPct) / 100ULL));
  const uint64_t clamped_time = static_cast<uint64_t>(std::clamp<long double>(
      scaled_time, static_cast<long double>(min_opt), static_cast<long double>(ti.max_time)));
  ti.opt_time = std::min<uint64_t>(clamped_time, ti.max_time);
  ti.time_manager.soft_limit =
      std::min<uint64_t>(ti.max_time, std::max<uint64_t>(ti.opt_time, ti.original_opt));
}
