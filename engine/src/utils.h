#pragma once

#include "bitboard.h"
#include "defs.h"
#include "nnue.h"

#include <algorithm>
#include <array>
#include <atomic>
#include <charconv>
#include <chrono>
#include <condition_variable>
#include <cstdarg>
#include <cstdio>
#include <memory>
#include <mutex>
#include <string>
#include <string_view>
#include <thread>
#include <vector>

// Reads a whole string as a decimal integer.
template <typename Int>
inline bool parse_int(std::string_view text, Int &out) noexcept {
  const char *const end = text.data() + text.size();
  const auto [stop, error] = std::from_chars(text.data(), end, out);
  return error == std::errc() && stop == end;
}

constexpr int MinUciElo = 1000;
constexpr int MaxUciElo = 3200;

// UCI options that are not tunables; written only while no search is running.
struct EngineSettings {
  int hash_mb = 256;
  int threads = 1;
  int multipv = 1;
  bool chess960 = false;
  bool limit_strength = false;
  int elo = 3000;
  int max_move_time = 0;
  int move_overhead = 30;
  bool ponder = true;
  int max_depth = 0;
  int max_nodes = 0;
  bool use_syzygy = false;
  std::string syzygy_path;
  int syzygy_probe_depth = 6;
  int syzygy_probe_limit = 6;
  bool syzygy_50_move_rule = true;
  bool use_opening_book = false;
  std::string book_path;
  int book_depth_limit = 0;
  int book_min_weight = 0;
  int ponder_time_factor = 200;

  bool limits_elo() const noexcept { return limit_strength && elo < MaxUciElo; }
};
inline EngineSettings settings;

constexpr uint64_t UnlimitedTime = UINT64_MAX / 2;

// Time limits of one search in milliseconds.
struct TimeManager {
  uint64_t allocated = UnlimitedTime;   // plan made before the search
  uint64_t opt_time = UnlimitedTime;    // no further iteration after this
  uint64_t soft_limit = UnlimitedTime;  // ends an iteration if the best move is stable
  uint64_t hard_limit = UnlimitedTime;
  bool adaptive = false;                // the limits follow the search

  void set(uint64_t planned, uint64_t maximum) noexcept {
    allocated = opt_time = soft_limit = planned;
    hard_limit = maximum;
  }
  void plan_clock(uint64_t time_left, uint64_t increment, int moves_to_go,
                  uint32_t game_move) noexcept;
  bool should_stop(uint64_t elapsed, bool best_move_stable) noexcept;
  void extend_after_fail_low() noexcept;
  void rescale(double best_move_share, int stability, double eval_scale) noexcept;
};

struct ThreadInfo {
  uint16_t thread_id = 0;
  std::array<StateRecord, MaxGameLen> game_hist{};
  uint16_t game_ply = 0;
  uint16_t search_ply = 0;

  std::vector<RootMove> root_moves;
  bool root_moves_limited = false;

  std::chrono::steady_clock::time_point start_time;
  TimeManager time_manager;
  bool best_move_stable = false;
  uint16_t time_checks = 0;

  int seldepth = 0;

  NNUE_State nnue_state;
  MoveBufferPool move_buffers;

  MultiArray<int16_t, 14, 64> HistoryScores{};
  MultiArray<int16_t, 14, 64, 14, 64> ContHistScores{};
  MultiArray<int16_t, 14, 64, 7> CapHistScores{};
  MultiArray<int16_t, MaxLowPlyHistDepth, 14, 64> LowPlyHistory{};
  MultiArray<int16_t, 2, CorrHistSize> PawnCorrHist{};
  MultiArray<int16_t, 2, 2, CorrHistSize> NonPawnCorrHist{};
  MultiArray<int16_t, 2, CorrHistSize> MajorCorrHist{};
  MultiArray<int16_t, 2, CorrHistSize> MinorCorrHist{};
  MultiArray<int16_t, 2, 14, 64> Cont1CorrHist{};
  MultiArray<int16_t, 2, 14, 64> Cont2CorrHist{};
  MultiArray<Move, MaxSearchPly + 1, 2> KillerMoves{};
  MultiArray<Move, 14, 64> CounterMoves{};

  uint16_t current_iter = 0;
  uint16_t multipv_index = 0;

  Move excluded_move = MoveNone;
  int nmp_min_ply = 0;
  std::array<Move, MaxMoves> best_moves{};
  std::array<int, MaxMoves> best_scores{};

  int max_iter_depth = MaxRootDepth;
  int mate_search = 0;
  uint64_t max_nodes_searched = UINT64_MAX;
  bool infinite_search = false;

  std::array<Move, MaxSearchPly * MaxSearchPly> pv{};

  Position position;  // helper threads search their own copy

  uint8_t searches = 0;
  uint8_t root_color = Colors::White;

  std::array<uint64_t, 8192> eval_cache{};

  std::atomic<uint64_t> nodes{0};
};

struct ThreadData {
  std::vector<std::unique_ptr<ThreadInfo>> thread_infos;
  std::vector<std::thread> threads;
  std::atomic<bool> stop{true};
  std::atomic<bool> emit_output{true};  // info lines and bestmove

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

  void shutdown_pool() noexcept {
    {
      std::lock_guard<std::mutex> lock(pool_mutex);
      pool_shutdown = true;
    }
    pool_start_cv.notify_all();
    for (std::thread &t : threads) t.join();
    threads.clear();
    thread_infos.clear();
    pool_shutdown = false;
    pool_generation = 0;
  }

  ~ThreadData() { shutdown_pool(); }
};

inline ThreadData thread_data;

inline RootMove *find_root_move(ThreadInfo &ti, Move move) noexcept {
  for (RootMove &item : ti.root_moves) {
    if (item.move == move) return &item;
  }
  return nullptr;
}

// Prints to the GUI at once.
inline void uci_printf(const char *fmt, ...) {
  va_list args;
  va_start(args, fmt);
  std::vprintf(fmt, args);
  va_end(args);
  std::fflush(stdout);
}

inline TranspositionTable TT;

// Mate scores are stored relative to the node instead of the root.
constexpr inline int32_t score_to_tt(int32_t score, int32_t ply) noexcept {
  if (score >= MateThreshold) return score + ply;
  if (score <= -MateThreshold) return score - ply;
  return score;
}

constexpr inline int32_t score_from_tt(int32_t score, int32_t ply) noexcept {
  if (score >= MateThreshold) return score - ply;
  if (score <= -MateThreshold) return score + ply;
  return score;
}

inline int entry_quality(const TTEntry &entry, int searches) noexcept {
  const int elapsed_age = (MaxAge + searches - entry.get_age()) % MaxAge;
  return entry.depth - elapsed_age * TtAgePenalty + (entry.get_pv() ? TtPvBonus : 0);
}

namespace detail_util {

constexpr inline uint8_t pack_age_bound(uint8_t age_gen, uint8_t bound_type,
                                        bool is_pv) noexcept {
  return static_cast<uint8_t>((age_gen << 3U) | (is_pv ? 0x04U : 0U) | bound_type);
}

constexpr inline uint64_t pack_tt_data(const TTEntry &e) noexcept {
  return static_cast<uint64_t>(static_cast<uint16_t>(e.static_eval)) |
         (static_cast<uint64_t>(static_cast<uint16_t>(e.score)) << 16U) |
         (static_cast<uint64_t>(e.best_move) << 32U) |
         (static_cast<uint64_t>(e.depth) << 48U) |
         (static_cast<uint64_t>(e.age_bound) << 56U);
}

constexpr inline TTEntry unpack_tt_data(uint64_t word) noexcept {
  TTEntry e;
  e.static_eval = static_cast<int16_t>(word);
  e.score = static_cast<int16_t>(word >> 16U);
  e.best_move = static_cast<Move>(word >> 32U);
  e.depth = static_cast<uint8_t>(word >> 48U);
  e.age_bound = static_cast<uint8_t>(word >> 56U);
  return e;
}

// The key is stored xor-ed with the data, so a torn write cannot match.
inline void store_slot(TTSlot &slot, uint64_t hash, const TTEntry &entry) noexcept {
  const uint64_t data = pack_tt_data(entry);
  slot.data.store(data, std::memory_order_relaxed);
  slot.key.store(hash ^ data, std::memory_order_relaxed);
}

}  // namespace detail_util

inline TTEntry probe_entry(uint64_t hash, bool &hit, uint8_t searches) noexcept {
  for (TTSlot &slot : TT.bucket(hash).entries) {
    const uint64_t data = slot.data.load(std::memory_order_relaxed);
    if (data == 0ULL || (slot.key.load(std::memory_order_relaxed) ^ data) != hash) continue;

    const TTEntry entry = detail_util::unpack_tt_data(data);
    if (entry.get_age() != searches) {
      TTEntry refreshed = entry;
      refreshed.age_bound =
          detail_util::pack_age_bound(searches, entry.get_type(), entry.get_pv());
      detail_util::store_slot(slot, hash, refreshed);
    }
    hit = true;
    return entry;
  }

  hit = false;
  return TTEntry{};
}

inline void insert_entry(uint64_t hash, int depth, Move best_move,
                         int32_t static_eval, int32_t score, uint8_t bound_type,
                         uint8_t searches, bool tt_pv = false) noexcept {
  auto &slots = TT.bucket(hash).entries;
  TTEntry fresh;
  fresh.static_eval = static_cast<int16_t>(static_eval);
  fresh.score = static_cast<int16_t>(score);
  fresh.best_move = best_move;
  fresh.depth = static_cast<uint8_t>(depth);
  fresh.age_bound = detail_util::pack_age_bound(searches, bound_type, tt_pv);

  TTSlot *empty_slot = nullptr;
  TTSlot *victim_slot = &slots[0];
  int min_quality = INT32_MAX;

  for (TTSlot &slot : slots) {
    const uint64_t data = slot.data.load(std::memory_order_relaxed);
    if (data == 0ULL) {
      if (!empty_slot) empty_slot = &slot;
      continue;
    }
    const TTEntry existing = detail_util::unpack_tt_data(data);
    if ((slot.key.load(std::memory_order_relaxed) ^ data) != hash) {
      const int quality = entry_quality(existing, searches);
      if (quality < min_quality) {
        min_quality = quality;
        victim_slot = &slot;
      }
      continue;
    }

    const bool pv_flag = tt_pv || existing.get_pv();
    if (bound_type != EntryTypes::Exact &&
        ((depth == 0 && existing.depth > 0) ||
         existing.depth > depth + TtReplaceDepthMargin)) {
      // Keep the deeper result and only fill in what it lacks.
      TTEntry kept = existing;
      if (kept.best_move == MoveNone) kept.best_move = best_move;
      if (kept.best_move != existing.best_move || pv_flag != existing.get_pv()) {
        kept.age_bound = detail_util::pack_age_bound(searches, existing.get_type(), pv_flag);
        detail_util::store_slot(slot, hash, kept);
      }
      return;
    }
    if (best_move == MoveNone) fresh.best_move = existing.best_move;
    fresh.age_bound = detail_util::pack_age_bound(searches, bound_type, pv_flag);
    detail_util::store_slot(slot, hash, fresh);
    return;
  }

  detail_util::store_slot(empty_slot ? *empty_slot : *victim_slot, hash, fresh);
}

// Forgets everything learned in earlier searches.
inline void new_game(ThreadInfo &ti) {
  const auto clear_thread = [](ThreadInfo &thread) noexcept {
    thread.HistoryScores.fill({});
    thread.ContHistScores.fill({});
    thread.CapHistScores.fill({});
    thread.LowPlyHistory.fill({});
    thread.PawnCorrHist.fill({});
    thread.NonPawnCorrHist.fill({});
    thread.MajorCorrHist.fill({});
    thread.MinorCorrHist.fill({});
    thread.Cont1CorrHist.fill({});
    thread.Cont2CorrHist.fill({});
    thread.KillerMoves.fill({});
    thread.CounterMoves.fill({});
    thread.eval_cache.fill(0ULL);
    thread.nodes.store(0, std::memory_order_relaxed);
  };
  clear_thread(ti);
  for (auto &helper : thread_data.thread_infos) clear_thread(*helper);
  ti.searches = 0;
  TT.clear();
}

constexpr inline uint64_t mix_key(uint64_t val) noexcept {
  val = (val ^ (val >> 30)) * 0xbf58476d1ce4e5b9ULL;
  val = (val ^ (val >> 27)) * 0x94d049bb133111ebULL;
  return val ^ (val >> 31);
}

inline uint64_t piece_key(int piece, int sq) noexcept {
  return zobrist_keys[get_zobrist_key(piece, sq)];
}

inline uint64_t castling_key(int color, int side, int square) noexcept {
  if (square == SquareNone) return 0ULL;
  return mix_key(zobrist_keys[castling_index + color * 2 + side] ^
                 static_cast<uint64_t>(square));
}

// Nonzero only if an en passant capture is legal.
inline uint64_t ep_key(const Position &pos) noexcept {
  uint64_t takers = ep_takers(pos);
  if (!takers) return 0ULL;

  const int stm = pos.color;
  const int king_sq = get_king_pos(pos, stm);
  const uint64_t victim = 1ULL << ep_victim_square(pos, pos.ep_square);
  const uint64_t base_occ =
      ((pos.colors_bb[0] | pos.colors_bb[1]) & ~victim) | (1ULL << pos.ep_square);
  while (takers) {
    const uint64_t after_occ = base_occ & ~(1ULL << pop_lsb(takers));
    if (!(attackers_to(pos, king_sq, stm ^ 1, after_occ) & ~victim)) {
      return mix_key(zobrist_keys[ep_index] ^ static_cast<uint64_t>(get_file(pos.ep_square)));
    }
  }
  return 0ULL;
}

// Toggles a piece in the partial keys used by the correction histories.
inline void toggle_correction_keys(Position &pos, int piece, uint64_t key) noexcept {
  const int type = get_piece_type(piece);
  if (type == PieceTypes::Pawn) {
    pos.pawn_key ^= key;
    return;
  }
  pos.non_pawn_key[get_color(piece)] ^= key;
  if (is_major_corr_piece(type)) pos.major_key ^= key;
  if (is_minor_corr_piece(type)) pos.minor_key ^= key;
}

// Computes every key of a position from scratch.
inline void calculate(Position &pos) noexcept {
  pos.zobrist_key = pos.pawn_key = pos.major_key = pos.minor_key = 0ULL;
  pos.non_pawn_key.fill(0ULL);

  for (int sq = 0; sq < 64; ++sq) {
    const int pc = pos.board[sq];
    if (!pc) continue;
    pos.zobrist_key ^= piece_key(pc, sq);
    toggle_correction_keys(pos, pc, piece_key(pc, sq));
  }

  if (pos.color) pos.zobrist_key ^= zobrist_keys[side_index];
  pos.zobrist_key ^= ep_key(pos);
  for (int stm = 0; stm < 2; ++stm) {
    for (int wing = 0; wing < 2; ++wing) {
      pos.zobrist_key ^= castling_key(stm, wing, pos.castling_squares[stm][wing]);
    }
  }
}

constexpr inline int get_corrhist_index(uint64_t key) noexcept {
  return static_cast<int>(key % CorrHistSize);
}

inline int64_t time_elapsed(std::chrono::steady_clock::time_point start_time) noexcept {
  const auto now = std::chrono::steady_clock::now();
  return std::chrono::duration_cast<std::chrono::milliseconds>(now - start_time).count();
}

inline void TimeManager::plan_clock(uint64_t time_left, uint64_t increment,
                                    int moves_to_go, uint32_t game_move) noexcept {
  const uint64_t reserve = std::min<uint64_t>(
      TmReserveMax, time_left * static_cast<uint64_t>(TmReservePct) / 100ULL);
  const uint64_t usable = time_left - reserve;

  uint64_t planned;
  if (moves_to_go > 0) {
    const uint64_t rem = static_cast<uint64_t>(moves_to_go);
    const uint64_t pool = usable + increment * (rem - 1ULL);
    planned = std::min<uint64_t>(pool / rem, usable / 2ULL);
  } else {
    const int phase_pct = game_move < static_cast<uint32_t>(TmOpeningMoves)   ? TmOpeningPct
                          : game_move < static_cast<uint32_t>(TmMidgameMoves) ? TmMidgamePct
                                                                              : TmEndgamePct;
    const double base_budget =
        (usable / static_cast<double>(TmBaseDiv) + increment * (TmIncPct / 100.0)) *
        (phase_pct / 100.0);
    planned = std::clamp<uint64_t>(static_cast<uint64_t>(base_budget), 1ULL, usable);
  }

  set(planned, std::max<uint64_t>(
                   planned, std::min<uint64_t>(
                                planned * static_cast<uint64_t>(TmMaxAllocMult) / 100ULL,
                                usable * static_cast<uint64_t>(TmMaxUsablePct) / 100ULL)));
}

// Past the soft limit an unsettled search gets more time in steps.
inline bool TimeManager::should_stop(uint64_t elapsed, bool best_move_stable) noexcept {
  if (elapsed >= hard_limit) return true;
  if (elapsed < soft_limit) return false;
  if (best_move_stable) return true;
  soft_limit = std::min<uint64_t>(
      soft_limit + allocated / static_cast<uint64_t>(TmSoftExtDiv), hard_limit);
  return false;
}

inline void TimeManager::extend_after_fail_low() noexcept {
  opt_time = std::min<uint64_t>(
      hard_limit, opt_time + allocated * static_cast<uint64_t>(FailLowTimePct) / 100ULL);
  soft_limit = std::max<uint64_t>(soft_limit, opt_time);
}

// Fits the limits to the node share and stability of the best move after an iteration.
inline void TimeManager::rescale(double best_move_share, int stability,
                                 double eval_scale) noexcept {
  const double node_scale =
      std::max(0.65, (NodeTmFactor1 / 100.0 - best_move_share) * NodeTmFactor2 / 100.0);
  const double stability_scale =
      std::max(BmMinFactor / 100.0, BmFactor1 / 100.0 - (stability * (BmStabilityStep / 100.0)));
  const uint64_t scaled =
      static_cast<uint64_t>(allocated * node_scale * stability_scale * eval_scale);
  const uint64_t minimum = std::max<uint64_t>(
      1ULL, allocated * static_cast<uint64_t>(TmMinOptPct) / 100ULL);
  opt_time = std::min<uint64_t>(std::max<uint64_t>(scaled, minimum), hard_limit);
  soft_limit = std::min<uint64_t>(std::max<uint64_t>(opt_time, allocated), hard_limit);
}
