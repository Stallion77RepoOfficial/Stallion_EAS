#pragma once

#include "../fathom/src/tbprobe.h"
#include "movepick.h"

#include <algorithm>
#include <array>
#include <cassert>
#include <cinttypes>
#include <cmath>
#include <cstdlib>
#include <memory>
#include <random>
#include <span>
#include <string>
#include <utility>
#include <vector>

// Best line of a quiescence node and the position whose score it returned.
struct QTraceRow {
  std::vector<Move> line;
  std::string leaf_fen;
  const char *kind = "unknown";
  int leaf_raw = ScoreNone;
  int leaf_corrected = ScoreNone;
};

struct QSearchTrace {
  std::array<QTraceRow, MaxSearchPly + 1> rows;
  uint64_t searched_moves = 0;
  uint64_t delta_pruned = 0;
  bool truncated = false;
};

// Filled by qsearch<true>().
inline QSearchTrace qtrace;

inline Move uci_to_internal(const Position &pos, const std::string &uci) {
  std::array<Move, MaxMoves> legal;
  const int count = legal_movegen(pos, legal.data());
  for (int i = 0; i < count; ++i) {
    if (internal_to_uci(legal[i]) == uci) return legal[i];
  }
  return MoveNone;
}

// Fathom counts an en passant square only if a pawn can capture there.
inline unsigned tb_ep_square(const Position &pos) noexcept {
  return ep_takers(pos) ? pos.ep_square : 0U;
}

// TB_LARGEST is 0 while no tables are loaded.
inline bool tb_covers(const Position &pos) noexcept {
  if (!TB_LARGEST || pop_count(pos.colors_bb[0] | pos.colors_bb[1]) >
                         std::min<int>(TB_LARGEST, settings.syzygy_probe_limit)) {
    return false;
  }
  for (const auto &wing_rooks : pos.castling_squares) {
    for (int sq : wing_rooks) {
      if (sq != SquareNone) return false;
    }
  }
  return true;
}

inline int probe_wdl_tb(const Position &pos) noexcept {
  const bool rule50 = settings.syzygy_50_move_rule;
  if (!tb_covers(pos) || (rule50 && pos.halfmoves != 0)) return ScoreNone;

  const unsigned probe_res = tb_probe_wdl(
      pos.colors_bb[0], pos.colors_bb[1], pos.pieces_bb[PieceTypes::King],
      pos.pieces_bb[PieceTypes::Queen], pos.pieces_bb[PieceTypes::Rook],
      pos.pieces_bb[PieceTypes::Bishop], pos.pieces_bb[PieceTypes::Knight],
      pos.pieces_bb[PieceTypes::Pawn], tb_ep_square(pos),
      pos.color == Colors::White);
  if (probe_res == TB_RESULT_FAILED) return ScoreNone;

  ++thread_data.tb_hits;
  switch (probe_res) {
    case TB_WIN:
      return TB_WIN_SCORE;
    case TB_CURSED_WIN:
      return rule50 ? 0 : TB_WIN_SCORE;
    case TB_BLESSED_LOSS:
      return rule50 ? 0 : -TB_WIN_SCORE;
    case TB_LOSS:
      return -TB_WIN_SCORE;
    default:  // TB_DRAW
      return 0;
  }
}

// The closer an entry is to its limit, the less the same delta moves it.
inline void add_with_gravity(int16_t &entry, int delta, int limit) noexcept {
  entry += static_cast<int16_t>(delta - entry * std::abs(delta) / limit);
}

inline void update_history(int16_t &entry, int delta) noexcept {
  add_with_gravity(entry, delta, HistGravityMax);
}

inline void update_quiet_histories(ThreadInfo &ti, const HistoryContext &ctx, int piece,
                                   int sq, int delta) noexcept {
  update_history(ti.HistoryScores[piece][sq], delta);
  if (ctx.c1) update_history((*ctx.c1)[piece][sq], delta);
  if (ctx.c2) update_history((*ctx.c2)[piece][sq], delta);
  if (ctx.c4) update_history((*ctx.c4)[piece][sq], delta * HistCont4UpdPct / 100);
  if (ctx.c6) update_history((*ctx.c6)[piece][sq], delta * HistCont4UpdPct / 200);
}

inline uint64_t aggregate_nodes(const ThreadInfo &main_ti) noexcept {
  uint64_t total = main_ti.nodes.load(std::memory_order_relaxed);
  for (const auto &helper : thread_data.thread_infos) {
    total += helper->nodes.load(std::memory_order_relaxed);
  }
  return total;
}

inline void bump_nodes(ThreadInfo &ti) noexcept {
  ti.nodes.store(ti.nodes.load(std::memory_order_relaxed) + 1ULL,
                 std::memory_order_relaxed);
}

// Whether the opponent is still to move. A ponder hit restarts the clock and
// credits part of the time already used.
inline bool still_pondering(ThreadInfo &ti) noexcept {
  if (thread_data.pondering) return true;
  if (thread_data.ponder_hit_time < 0) return false;
  const std::chrono::steady_clock::time_point hit(
      std::chrono::milliseconds(thread_data.ponder_hit_time.exchange(-1)));
  const int64_t pondered = std::max<int64_t>(
      0, std::chrono::duration_cast<std::chrono::milliseconds>(hit - ti.start_time).count());
  ti.start_time = hit;
  TimeManager &limits = ti.time_manager;
  limits.opt_time = limits.soft_limit = std::min(
      limits.hard_limit,
      limits.opt_time + static_cast<uint64_t>(pondered) * settings.ponder_time_factor / 100);
  return false;
}

inline bool out_of_time(ThreadInfo &ti) noexcept {
  if (thread_data.stop.load(std::memory_order_relaxed)) return true;
  if (ti.thread_id != 0) return false;

  // Reading the clock and the helper node counts only now and then keeps nodes cheap.
  const uint16_t check_period = (ti.max_nodes_searched < 1024) ? 16 : 256;
  if (++ti.time_checks < check_period) return false;
  ti.time_checks = 0;

  if (still_pondering(ti)) return false;
  if (aggregate_nodes(ti) < ti.max_nodes_searched &&
      !ti.time_manager.should_stop(time_elapsed(ti.start_time), ti.best_move_stable)) {
    return false;
  }
  thread_data.stop = true;
  return true;
}

inline bool has_non_pawn_material(const Position &pos, int color) noexcept {
  return pos.colors_bb[color] &
         ~(pos.pieces_bb[PieceTypes::Pawn] | pos.pieces_bb[PieceTypes::King]);
}

// Network score of the side to move. A cache entry holds the upper 48 key bits
// and the 16-bit score.
inline int eval(const Position &pos, ThreadInfo &ti) {
  uint64_t &entry = ti.eval_cache[pos.zobrist_key % ti.eval_cache.size()];
  const uint64_t tag = pos.zobrist_key & ~0xFFFFULL;
  if (entry == 0ULL || (entry & ~0xFFFFULL) != tag) {
    entry = tag | static_cast<uint16_t>(ti.nnue_state.evaluate(pos));
  }
  const int raw = static_cast<int16_t>(entry);
  return std::clamp(raw * NnueEvalScale / 100, -MaxEval, MaxEval);
}

inline int king_attack_pressure(const Position &pos, int attacker) noexcept {
  const int defender = attacker ^ 1;
  const int def_king = get_king_pos(pos, defender);
  const uint64_t kz = enemy_king_zone(pos, defender);
  const uint64_t occ = pos.colors_bb[0] | pos.colors_bb[1];
  const uint64_t att_bb = pos.colors_bb[attacker];
  int pressure = 0;

  uint64_t bb = pos.pieces_bb[PieceTypes::Knight] & att_bb;
  while (bb) pressure += 2 * pop_count(get_knight_attacks(pop_lsb(bb)) & kz);

  bb = pos.pieces_bb[PieceTypes::Bishop] & att_bb;
  while (bb) pressure += 2 * pop_count(get_bishop_attacks(pop_lsb(bb), occ) & kz);

  bb = pos.pieces_bb[PieceTypes::Rook] & att_bb;
  while (bb) pressure += 3 * pop_count(get_rook_attacks(pop_lsb(bb), occ) & kz);

  bb = pos.pieces_bb[PieceTypes::Queen] & att_bb;
  while (bb) {
    const int sq = pop_lsb(bb);
    pressure +=
        5 * pop_count((get_bishop_attacks(sq, occ) | get_rook_attacks(sq, occ)) & kz);
  }

  const int kf = get_file(def_king);
  const uint64_t storm_files =
      Files[kf] | (kf > 0 ? Files[kf - 1] : 0ULL) | (kf < 7 ? Files[kf + 1] : 0ULL);
  bb = pos.pieces_bb[PieceTypes::Pawn] & att_bb & storm_files;
  while (bb) {
    const int sq = pop_lsb(bb);
    const int rel_r = (attacker == Colors::White) ? get_rank(sq) : (7 - get_rank(sq));
    if (rel_r >= 4) pressure += (rel_r - 3) * 2;
  }

  const uint64_t def_pawns = pos.pieces_bb[PieceTypes::Pawn] & pos.colors_bb[defender];
  for (int f = std::max(0, kf - 1); f <= std::min(7, kf + 1); ++f) {
    if (!(def_pawns & Files[f])) pressure += 3;
  }

  if (!(pos.pieces_bb[PieceTypes::Queen] & att_bb)) pressure /= 2;
  return pressure;
}

// Calls visit(entry, evaluation percent, update percent) for every correction
// history entry of the position.
template <typename Visit>
inline void visit_corrections(const Position &pos, ThreadInfo &ti, Visit visit) noexcept {
  const int stm = pos.color;
  visit(ti.PawnCorrHist[stm][get_corrhist_index(pos.pawn_key)], 100, 100);
  for (const int side : {Colors::White, Colors::Black}) {
    visit(ti.NonPawnCorrHist[stm][side][get_corrhist_index(pos.non_pawn_key[side])], 100, 100);
  }
  visit(ti.MajorCorrHist[stm][get_corrhist_index(pos.major_key)], CorrMajorEvalPct, 100);
  visit(ti.MinorCorrHist[stm][get_corrhist_index(pos.minor_key)], CorrMinorEvalPct, 100);
  if (const StateRecord *rec = played_before(ti, 1)) {
    visit(ti.Cont1CorrHist[stm][rec->piece_moved][extract_to(rec->played_move)],
          CorrCont1EvalPct, 100);
  }
  if (const StateRecord *rec = played_before(ti, 2)) {
    visit(ti.Cont2CorrHist[stm][rec->piece_moved][extract_to(rec->played_move)],
          CorrCont2EvalPct, CorrCont2UpdPct);
  }
}

inline int correct_eval(const Position &pos, ThreadInfo &ti, int raw_eval) noexcept {
  const int scaled =
      raw_eval * std::max(0, HalfmoveScaleMax - pos.halfmoves) / HalfmoveScaleMax;
  int corr = 0;
  visit_corrections(pos, ti, [&corr](int16_t entry, int eval_pct, int) {
    corr += entry * eval_pct / 100;
  });
  int attack_adj = 0;
  if (AttackBonus > 0) {
    const int att_us = king_attack_pressure(pos, pos.color);
    const int att_them = king_attack_pressure(pos, pos.color ^ 1);
    attack_adj = std::clamp((att_us - att_them) * AttackBonus / 16,
                            -AttackBonus * 3, AttackBonus * 3);
  }
  return std::clamp(scaled + (CorrWeight * corr / 640) + attack_adj, -MaxEval, MaxEval);
}

inline void update_corrections(const Position &pos, ThreadInfo &ti, int depth,
                               int best_score, int static_eval) noexcept {
  const int delta = std::clamp((best_score - static_eval) * depth / CorrDeltaDiv,
                               -CorrDeltaMax, CorrDeltaMax);
  visit_corrections(pos, ti, [delta](int16_t &entry, int, int update_pct) {
    add_with_gravity(entry, delta * update_pct / 100, CorrHistMax);
  });
}

inline int evaluate_corrected(const Position &pos, ThreadInfo &ti) {
  return correct_eval(pos, ti, eval(pos, ti));
}

inline void ss_push(const Position &pos, ThreadInfo &ti, Move move) noexcept {
  assert(ti.search_ply + 1 < MaxSearchPly);
  assert(ti.game_ply + 1 < MaxGameLen);
  record_move(pos, ti, move);
  ++ti.search_ply;
  ti.nnue_state.push();
}

inline void ss_pop(ThreadInfo &ti) noexcept {
  assert(ti.search_ply > 0 && ti.game_ply > 0);
  --ti.search_ply;
  --ti.game_ply;
  ti.nnue_state.pop();
}

inline bool material_draw(const Position &pos) noexcept {
  if (pos.pieces_bb[PieceTypes::Pawn] || pos.pieces_bb[PieceTypes::Rook] ||
      pos.pieces_bb[PieceTypes::Queen]) {
    return false;
  }
  const uint64_t knights = pos.pieces_bb[PieceTypes::Knight];
  const uint64_t bishops = pos.pieces_bb[PieceTypes::Bishop];
  if (pop_count(knights | bishops) <= 1) return true;
  constexpr uint64_t kDarkSquares = 0xAA55AA55AA55AA55ULL;
  return !knights && (!(bishops & kDarkSquares) || !(bishops & ~kDarkSquares));
}

inline bool is_draw(const Position &pos, const ThreadInfo &ti) noexcept {
  if (pos.halfmoves >= 100) {
    std::array<Move, MaxMoves> legal;
    return !get_checkers(pos) || legal_movegen(pos, legal.data());
  }
  if (material_draw(pos)) return true;

  // One repetition is enough inside the search, two are needed in the game.
  int seen_count = 0;
  const int floor_ply = std::max(0, ti.game_ply - pos.halfmoves);
  const int root_ply = ti.game_ply - ti.search_ply;
  for (int idx = ti.game_ply - 1; idx >= floor_ply; --idx) {
    const StateRecord &rec = ti.game_hist[idx];
    if (rec.played_move == MoveNone) break;
    if (rec.position_key == pos.zobrist_key && (++seen_count == 2 || idx >= root_ply)) {
      return true;
    }
  }
  return false;
}

// Slightly varied, so that the search does not see all draws as equal.
inline int draw_score(const Position &pos, const ThreadInfo &ti) noexcept {
  const int base = 1 - static_cast<int>(ti.nodes.load(std::memory_order_relaxed) & 3ULL);
  return base + (pos.color == ti.root_color ? -Contempt : Contempt);
}

// What the transposition table knows about a node.
struct TTLookup {
  bool hit = false;
  bool pv = false;
  int depth = 0;
  int bound = EntryTypes::None;
  int static_eval = ScoreNone;
  int score = ScoreNone;  // also ScoreNone near the fifty-move limit
  Move move = MoveNone;

  // Whether the score settles the node for this window.
  bool cuts_off(int alpha, int beta) const noexcept {
    if (score == ScoreNone) return false;
    return bound == EntryTypes::Exact || (bound == EntryTypes::LBound && score >= beta) ||
           (bound == EntryTypes::UBound && score <= alpha);
  }

  // Whether the score is a better estimate than the given evaluation.
  bool refines(int evaluation) const noexcept {
    if (score == ScoreNone) return false;
    return bound == EntryTypes::Exact || (bound == EntryTypes::LBound && score > evaluation) ||
           (bound == EntryTypes::UBound && score < evaluation);
  }
};

inline TTLookup look_up(const Position &pos, const ThreadInfo &ti) noexcept {
  TTLookup tt;
  const TTEntry entry = probe_entry(pos.zobrist_key, tt.hit, ti.searches);
  if (!tt.hit) return tt;
  tt.pv = entry.get_pv();
  tt.depth = entry.depth;
  tt.bound = entry.get_type();
  tt.static_eval = entry.static_eval;
  if (pos.halfmoves < TtHalfmoveLimit) tt.score = score_from_tt(entry.score, ti.search_ply);
  tt.move = entry.best_move;
  return tt;
}

// Rewards the move that caused a cutoff and penalizes the moves tried before it.
inline void update_fail_high_tables(const Position &pos, ThreadInfo &ti,
                                    const HistoryContext &ctx, int ply,
                                    int depth, int best_score, int beta,
                                    Move best_move, std::span<const Move> quiets,
                                    std::span<const Move> captures) noexcept {
  const int d = depth + (best_score > beta + HistDepthBoostMargin);
  const int bonus = std::min(HistBonus * d * (d + 1) / 4 + HistBonus / 2, HistMax);
  const auto update_capture = [&](Move m, int delta) {
    update_history(ti.CapHistScores[pos.board[extract_from(m)]][extract_to(m)]
                                   [captured_piece_type(pos, m)],
                   delta);
  };

  if (is_cap(pos, best_move)) {
    update_capture(best_move, bonus);
  } else {
    const auto update_quiet = [&](Move m, int delta) {
      update_quiet_histories(ti, ctx, pos.board[extract_from(m)], extract_to(m), delta);
    };
    for (const Move m : quiets) update_quiet(m, -bonus);
    update_quiet(best_move, bonus);

    if (ply < LowPlyHistDepth) {
      const int lp_bonus = std::min(bonus * (LowPlyHistDepth - ply) / 2, HistMax);
      const auto update_low_ply = [&](Move m, int delta) {
        update_history(ti.LowPlyHistory[ply][pos.board[extract_from(m)]][extract_to(m)], delta);
      };
      for (const Move m : quiets) update_low_ply(m, -lp_bonus);
      update_low_ply(best_move, lp_bonus);
    }
    if (best_move != ti.KillerMoves[ply][0]) {
      ti.KillerMoves[ply][1] = ti.KillerMoves[ply][0];
      ti.KillerMoves[ply][0] = best_move;
    }
    if (ctx.counter) *ctx.counter = best_move;
  }

  for (const Move m : captures) update_capture(m, -bonus);
}

// Squares from which each piece type would check the enemy king, and own pieces
// that uncover a check when they move.
struct CheckInfo {
  int opp_king;
  uint64_t occ;
  uint64_t our_diag;
  uint64_t our_orth;
  uint64_t dc_candidates = 0ULL;
  std::array<uint64_t, 7> check_sq{};
};

inline CheckInfo build_check_info(const Position &pos) noexcept {
  CheckInfo ci;
  const int opp = pos.color ^ 1;
  const uint64_t our_bb = pos.colors_bb[pos.color];
  ci.opp_king = get_king_pos(pos, opp);
  ci.occ = pos.colors_bb[0] | pos.colors_bb[1];
  ci.our_diag = our_bb & diagonal_sliders(pos);
  ci.our_orth = our_bb & straight_sliders(pos);

  ci.check_sq[PieceTypes::Pawn] = get_pawn_attacks(opp, ci.opp_king);
  ci.check_sq[PieceTypes::Knight] = get_knight_attacks(ci.opp_king);
  ci.check_sq[PieceTypes::Bishop] = get_bishop_attacks(ci.opp_king, ci.occ);
  ci.check_sq[PieceTypes::Rook] = get_rook_attacks(ci.opp_king, ci.occ);
  ci.check_sq[PieceTypes::Queen] =
      ci.check_sq[PieceTypes::Bishop] | ci.check_sq[PieceTypes::Rook];

  uint64_t sliders = (BishopAttacks[ci.opp_king][0] & ci.our_diag) |
                     (RookAttacks[ci.opp_king][0] & ci.our_orth);
  while (sliders) {
    const int s = pop_lsb(sliders);
    const uint64_t between = BetweenBBs[ci.opp_king][s] & ci.occ & ~(1ULL << s);
    if (between && !(between & (between - 1ULL))) ci.dc_candidates |= between;
  }
  ci.dc_candidates &= our_bb;
  return ci;
}

inline bool gives_check(const Position &pos, Move move, const CheckInfo &ci) noexcept {
  if (extract_type(move) != MoveTypes::Normal) {
    Position after = pos;
    make_move(after, move);
    return get_checkers(after) != 0ULL;
  }
  const uint64_t src = 1ULL << extract_from(move);
  const uint64_t dst = 1ULL << extract_to(move);
  if (ci.check_sq[get_piece_type(pos.board[extract_from(move)])] & dst) return true;
  if (!(ci.dc_candidates & src)) return false;
  const uint64_t occ_after = (ci.occ & ~src) | dst;
  return ((get_bishop_attacks(ci.opp_king, occ_after) & ci.our_diag & ~src) |
          (get_rook_attacks(ci.opp_king, occ_after) & ci.our_orth & ~src)) != 0ULL;
}

inline std::string format_uci_eval(int score) {
  if (std::abs(score) < MateThreshold) {
    return "cp " + std::to_string(score * 100 / NormalizationFactor);
  }
  return (score > 0 ? "mate " : "mate -") +
         std::to_string((MateScore - std::abs(score) + 1) / 2);
}

// Index drawn with probability proportional to exp((score - best) / temperature).
inline int sample_softmax(const int *scores, int count, double temperature) {
  const int best = *std::max_element(scores, scores + count);
  std::array<double, MaxMoves> weights;
  double total_weight = 0.0;
  for (int i = 0; i < count; ++i) {
    weights[i] = std::exp(std::max(-20.0, (scores[i] - best) / temperature));
    total_weight += weights[i];
  }
  double draw = std::uniform_real_distribution<double>(0.0, total_weight)(Random::rd);
  int picked = 0;
  while (picked < count - 1 && (draw -= weights[picked]) > 0.0) ++picked;
  return picked;
}

// UCI_Elo: picks among the best lines, more freely the lower the rating.
inline void apply_elo_move_selection(ThreadInfo &ti, int lines) {
  int count = 0;
  while (count < lines && ti.best_moves[count] != MoveNone) ++count;
  if (count <= 1) return;

  const double weakness =
      (MaxUciElo - settings.elo) / static_cast<double>(MaxUciElo - MinUciElo);
  const double temperature = std::max(1.0, weakness * weakness * 2.5 * NormalizationFactor);
  const int picked = sample_softmax(ti.best_scores.data(), count, temperature);
  ti.best_moves[0] = ti.best_moves[picked];
  ti.best_scores[0] = ti.best_scores[picked];
}

// SacrificeBias and Chaos options: prefers violent moves among near-equal lines.
inline void apply_aggressive_move_selection(const Position &pos, ThreadInfo &ti, int lines) {
  // An interrupted iteration can leave the same move in two lines.
  std::array<Move, MaxMoves> moves;
  std::array<int, MaxMoves> scores;
  int count = 0;
  for (int i = 0; i < lines; ++i) {
    const Move move = ti.best_moves[i];
    if (move == MoveNone || std::find(moves.begin(), moves.begin() + count, move) !=
                                moves.begin() + count) {
      continue;
    }
    moves[count] = move;
    scores[count++] = ti.best_scores[i];
  }
  if (count <= 1) return;

  const auto choose = [&](int index) {
    ti.best_moves[0] = moves[index];
    ti.best_scores[0] = scores[index];
  };
  const int best = static_cast<int>(
      std::max_element(scores.begin(), scores.begin() + count) - scores.begin());
  const int peak_score = scores[best];
  if (peak_score >= MateThreshold) return choose(best);  // never miss a forced mate

  const uint64_t opp_kz = enemy_king_zone(pos, pos.color ^ 1);
  const int opp_king_file = get_file(get_king_pos(pos, pos.color ^ 1));
  const CheckInfo check_info = build_check_info(pos);
  const auto style_bonus = [&](Move m) {
    const int dst = extract_to(m);
    const int mover_pt = get_piece_type(pos.board[extract_from(m)]);
    const bool cap = is_cap(pos, m);
    if (cap && mover_pt == PieceTypes::Queen &&
        captured_piece_type(pos, m) == PieceTypes::Queen && peak_score < 300) {
      return -SacrificeBias;
    }
    int bonus = 0;
    if (!SEE(pos, m, -30)) {
      if (cap) {
        bonus += SacrificeBias;
      } else if (mover_pt != PieceTypes::Pawn && mover_pt != PieceTypes::King) {
        bonus += (SacrificeBias * 85) / 100;
      }
    }
    if (gives_check(pos, m, check_info)) bonus += (SacrificeBias * 45) / 100;
    if ((opp_kz >> dst) & 1ULL) bonus += (SacrificeBias * 40) / 100;
    if (mover_pt == PieceTypes::Pawn && std::abs(get_file(dst) - opp_king_file) <= 2) {
      const int rel_r = (pos.color == Colors::White) ? get_rank(dst) : (7 - get_rank(dst));
      if (rel_r >= 4) bonus += (SacrificeBias * 30) / 100;
    }
    return bonus;
  };

  std::array<int, MaxMoves> eligible;
  std::array<int, MaxMoves> styled_scores;
  int n_eligible = 0;
  for (int i = 0; i < count; ++i) {
    if (scores[i] < peak_score - ChaosMargin) continue;
    if (peak_score > -MateThreshold && scores[i] <= -MateThreshold) continue;
    eligible[n_eligible] = i;
    styled_scores[n_eligible++] = scores[i] + style_bonus(moves[i]);
  }
  choose(eligible[ChaosTemp > 0
                      ? sample_softmax(styled_scores.data(), n_eligible, ChaosTemp)
                      : std::max_element(styled_scores.begin(),
                                         styled_scores.begin() + n_eligible) -
                            styled_scores.begin()]);
}

// Quiescence search of a position that has a legal move. With Trace, qtrace
// records which position every score came from.
template <bool Trace = false>
inline int qsearch(int alpha, int beta, const Position &pos, ThreadInfo &ti) {
  const int ply = ti.search_ply;
  const auto mark_leaf = [&](const char *kind, int raw = ScoreNone, int corrected = ScoreNone) {
    if constexpr (Trace) {
      qtrace.rows[ply] = {{}, export_fen(pos), kind, raw, corrected};
    }
  };
  mark_leaf("unknown");

  if (ply >= MaxSearchPly - 4) {
    if constexpr (Trace) qtrace.truncated = true;
    mark_leaf("ply_limit");
    return evaluate_corrected(pos, ti);
  }

  if (ply && is_draw(pos, ti)) {
    mark_leaf("draw");
    return draw_score(pos, ti);
  }

  if (out_of_time(ti)) {
    mark_leaf("budget");
    return evaluate_corrected(pos, ti);
  }

  const int tb_score = probe_wdl_tb(pos);
  if (tb_score != ScoreNone) {
    mark_leaf("tablebase");
    return tb_score;
  }

  bump_nodes(ti);
  if (ply > ti.seldepth) ti.seldepth = ply;

  const TTLookup tt = look_up(pos, ti);
  if (tt.cuts_off(alpha, beta)) {
    mark_leaf("transposition");
    return tt.score;
  }

  const uint64_t in_check = get_checkers(pos);
  int raw_eval = ScoreNone;
  int best_score = ScoreNone;
  Move best_move = MoveNone;
  bool raised_alpha = false;

  if (!in_check) {
    raw_eval = (tt.static_eval == ScoreNone) ? eval(pos, ti) : tt.static_eval;
    const int static_eval = correct_eval(pos, ti, raw_eval);
    const bool from_tt = tt.refines(static_eval);
    best_score = from_tt ? tt.score : static_eval;
    mark_leaf(from_tt ? "transposition_bound" : "stand_pat", raw_eval, static_eval);

    if (best_score >= beta) {
      insert_entry(pos.zobrist_key, 0, MoveNone, raw_eval, score_to_tt(best_score, ply),
                   EntryTypes::LBound, ti.searches);
      return best_score;
    }
    if (best_score > alpha) {
      alpha = best_score;
      raised_alpha = true;
    }
  }

  const int stand_pat = best_score;
  const Move tt_move = (in_check || is_cap(pos, tt.move)) ? tt.move : MoveNone;
  MoveBufferLease lease(ti.move_buffers);
  MovePicker picker(lease.buffers, in_check ? QSearchCheckSeeMargin : QSearchCapSeeMargin,
                    in_check);

  int qs_moves = 0;
  while (const Move move = next_move(picker, pos, ti, tt_move, !in_check)) {
    if (!in_check && picker.stage > Stages::Captures) break;
    if (!is_legal(pos, move, in_check)) continue;
    if (in_check && best_score > -MateThreshold && qs_moves >= 2 &&
        !is_cap(pos, move) && !SEE(pos, move, -100)) {
      continue;
    }
    ++qs_moves;

    if (!in_check) {
      int gain = MaterialValues[captured_piece_type(pos, move)];
      if (extract_type(move) == MoveTypes::Promotion) {
        gain += MaterialValues[PromoPieceTypes[extract_promo(move)]] -
                MaterialValues[PieceTypes::Pawn];
      }
      if (stand_pat + gain + DeltaMarginBase < alpha &&
          !gives_check(pos, move, build_check_info(pos))) {
        if constexpr (Trace) ++qtrace.delta_pruned;
        continue;
      }
    }

    Position child_pos = pos;
    make_move(child_pos, move);
    if constexpr (Trace) ++qtrace.searched_moves;
    ss_push(pos, ti, move);
    const int score = -qsearch<Trace>(-beta, -alpha, child_pos, ti);
    ss_pop(ti);
    if (thread_data.stop.load(std::memory_order_relaxed)) {
      return (best_score != ScoreNone) ? best_score : alpha;
    }

    if (score > best_score) {
      if constexpr (Trace) {
        QTraceRow row = qtrace.rows[ply + 1];
        row.line.insert(row.line.begin(), move);
        qtrace.rows[ply] = std::move(row);
      }
      best_score = score;
    }

    if (score > alpha) {
      alpha = score;
      best_move = move;
      raised_alpha = true;
      if (score >= beta) break;
    }
  }

  if (best_score == ScoreNone) {
    mark_leaf("mate");
    return -MateScore + ply;
  }

  const uint8_t bound =
      (best_score >= beta) ? EntryTypes::LBound
                           : (raised_alpha ? EntryTypes::Exact : EntryTypes::UBound);
  insert_entry(pos.zobrist_key, 0, best_move, raw_eval, score_to_tt(best_score, ply), bound,
               ti.searches);
  return best_score;
}

template <bool is_pv>
inline int search(int alpha, int beta, int depth, bool cutnode, const Position &pos,
                  ThreadInfo &ti) {
  const int ply = ti.search_ply;
  const bool at_root = (ply == 0);
  const int stm = pos.color;
  StateRecord *const ss = &ti.game_hist[ti.game_ply];
  Move *const pv = &ti.pv[ply * MaxSearchPly];
  const Move excluded_move = std::exchange(ti.excluded_move, MoveNone);
  const bool singular_search = (excluded_move != MoveNone);

  if (at_root) {
    ti.current_iter = depth;
    ti.seldepth = 0;
  }
  if constexpr (is_pv) pv[0] = MoveNone;
  if (ply > ti.seldepth) ti.seldepth = ply;

  if (ply >= MaxRootDepth || out_of_time(ti)) return evaluate_corrected(pos, ti);
  if (ply && is_draw(pos, ti)) return draw_score(pos, ti);
  depth = std::min(depth, MaxRootDepth - ply);
  if (depth <= 0) return qsearch(alpha, beta, pos, ti);

  bump_nodes(ti);

  beta = std::min(beta, MateScore - 1 - ply);
  if (alpha >= beta) return beta;

  TTLookup tt = look_up(pos, ti);
  const bool tt_pv = is_pv || tt.pv;
  if (singular_search) {
    // The entry describes the node with the excluded move.
    tt.bound = EntryTypes::None;
    tt.static_eval = tt.score = ScoreNone;
    tt.move = MoveNone;
  }
  const bool tt_capture = (tt.move != MoveNone && is_cap(pos, tt.move));

  if (!is_pv && tt.depth >= depth && tt.cuts_off(alpha, beta)) return tt.score;

  const uint64_t in_check = get_checkers(pos);
  int raw_eval = ScoreNone;
  int static_eval = ScoreNone;
  if (singular_search) {
    static_eval = raw_eval = ss->static_eval;
  } else if (!in_check) {
    raw_eval = (tt.static_eval == ScoreNone) ? eval(pos, ti) : tt.static_eval;
    static_eval = correct_eval(pos, ti, raw_eval);
  }
  ss->static_eval = static_eval;

  bool improving = false;
  if (!in_check) {
    if (ply > 1 && (ss - 2)->static_eval != ScoreNone) {
      improving = static_eval > (ss - 2)->static_eval;
    } else if (ply > 3 && (ss - 4)->static_eval != ScoreNone) {
      improving = static_eval > (ss - 4)->static_eval;
    }
  }

  if (tt.refines(static_eval)) static_eval = tt.score;

  if constexpr (!is_pv) {
    if (!in_check && !singular_search) {
      if (depth >= settings.syzygy_probe_depth) {
        const int tb_val = probe_wdl_tb(pos);
        if (tb_val != ScoreNone && (tb_val >= beta || tb_val <= alpha)) return tb_val;
      }

      if (ti.mate_search == 0) {
        if (depth <= RFPMaxDepth &&
            static_eval - RFPMargin * (depth - improving) - RFPTtPvMargin * tt_pv >= beta) {
          return (static_eval + beta) / 2;
        }

        if (depth <= RazorMaxDepth && static_eval + RazorMargin * depth < alpha) {
          const int razor_val = qsearch(alpha, beta, pos, ti);
          if (razor_val <= alpha) return razor_val;
        }

        if (static_eval >= beta && depth >= NMPMinDepth && ply >= ti.nmp_min_ply &&
            has_non_pawn_material(pos, stm) && (ss - 1)->played_move != MoveNone &&
            !(tt.bound == EntryTypes::UBound && tt.score < beta &&
              tt.depth >= depth - NMPBase)) {
          Position null_pos = pos;
          make_move(null_pos, MoveNone);
          ss_push(pos, ti, MoveNone);
          const int null_red =
              NMPBase + depth / NMPDepthDiv + std::min(NMPEvalMaxRed, (static_eval - beta) / NMPEvalDiv);
          int null_score = -search<false>(-beta, -beta + 1, depth - null_red,
                                          !cutnode, null_pos, ti);
          ss_pop(ti);

          if (null_score >= beta) {
            if (null_score >= MateThreshold) null_score = beta;
            if (ti.nmp_min_ply > 0 || depth < NMPVerifyDepth) {
              return null_score;
            }
            const int ver_depth = std::max(1, depth - null_red);
            ti.nmp_min_ply = ply + (NMPVerifyPct * ver_depth) / 100;
            const int ver_score = search<false>(beta - 1, beta, ver_depth, false, pos, ti);
            ti.nmp_min_ply = 0;
            if (ver_score >= beta) return null_score;
          }
        }
      }
    }
  }

  MoveBufferLease lease(ti.move_buffers);
  if (depth >= IIRMinDepth &&
      (tt.move == MoveNone ||
       (cutnode && depth >= 6 && tt.hit && tt.depth + 3 < depth))) {
    --depth;
  }

  if constexpr (!is_pv) {
    const int pc_beta = beta + ProbCutMargin;
    if (!in_check && !singular_search && ti.mate_search == 0 &&
        depth >= ProbCutMinDepth && std::abs(beta) < MateThreshold &&
        (!tt.hit || tt.depth + ProbCutTtDepthMargin <= depth || tt.score >= pc_beta)) {
      const int pc_threshold = pc_beta - static_eval;
      MovePicker pc_picker(lease.buffers, pc_threshold, in_check);
      const Move pc_tt = (tt_capture && SEE(pos, tt.move, pc_threshold)) ? tt.move : MoveNone;

      while (const Move move = next_move(pc_picker, pos, ti, pc_tt, true)) {
        if (pc_picker.stage > Stages::Captures) break;
        if (!is_legal(pos, move, in_check)) continue;

        Position child_pos = pos;
        make_move(child_pos, move);
        ss_push(pos, ti, move);
        int pc_score = -qsearch(-pc_beta, -pc_beta + 1, child_pos, ti);
        if (pc_score >= pc_beta) {
          pc_score = -search<false>(-pc_beta, -pc_beta + 1, depth - ProbCutReduction,
                                    false, child_pos, ti);
        }
        ss_pop(ti);
        if (pc_score >= pc_beta) return pc_score;
      }
    }
  }

  Move *const quiets = lease.buffers.quiet_history.data();
  Move *const captures = lease.buffers.capture_history.data();
  size_t quiet_count = 0;
  size_t cap_count = 0;
  ti.KillerMoves[ply + 1].fill(MoveNone);

  MovePicker picker(lease.buffers, MainCapSeeMargin, in_check);
  const HistoryContext hist_ctx = collect_history_context(ti);
  const auto [node_k0, node_k1] = ti.KillerMoves[ply];
  const Move node_counter = hist_ctx.counter ? *hist_ctx.counter : MoveNone;
  const uint64_t opp_king_zone = enemy_king_zone(pos, stm ^ 1);
  const CheckInfo check_info = build_check_info(pos);

  int best_score = ScoreNone;
  Move best_move = MoveNone;
  bool raised_alpha = false;
  int moves_played = 0;
  bool skip_quiets = false;

  while (const Move move = next_move(picker, pos, ti, tt.move, skip_quiets)) {
    RootMove *root_slot = nullptr;
    if (at_root) {
      // Skip moves outside searchmoves and those of the earlier MultiPV lines.
      root_slot = find_root_move(ti, move);
      const auto lines_end = ti.best_moves.begin() + ti.multipv_index;
      if (!root_slot || std::find(ti.best_moves.begin(), lines_end, move) != lines_end) continue;
    }
    if (move == excluded_move || !is_legal(pos, move, in_check)) continue;

    const uint64_t nodes_before =
        at_root ? ti.nodes.load(std::memory_order_relaxed) : 0ULL;
    const int src_sq = extract_from(move);
    const int dst_sq = extract_to(move);
    const int moved_pc = pos.board[src_sq];
    const bool is_pawn = (get_piece_type(moved_pc) == PieceTypes::Pawn);
    const int rel_rank =
        is_pawn ? ((stm == Colors::White) ? get_rank(dst_sq) : (7 - get_rank(dst_sq)))
                : 0;
    const bool advanced_pawn = (rel_rank >= 5);
    const bool move_is_cap = is_cap(pos, move);

    int full_hist = 0;
    int cap_hist = 0;
    if (move_is_cap) {
      cap_hist = ti.CapHistScores[moved_pc][dst_sq][captured_piece_type(pos, move)];
    } else {
      full_hist = ti.HistoryScores[moved_pc][dst_sq] +
                  (hist_ctx.c1 ? (*hist_ctx.c1)[moved_pc][dst_sq] : 0) +
                  (hist_ctx.c2 ? (*hist_ctx.c2)[moved_pc][dst_sq] : 0) +
                  (hist_ctx.c4 ? (*hist_ctx.c4)[moved_pc][dst_sq] : 0);
    }

    const bool checks = gives_check(pos, move, check_info);
    const bool in_king_zone = ((1ULL << dst_sq) & opp_king_zone) != 0ULL;
    const int base_r = (LMRTable[depth][moves_played] + 512) / 1024;
    const int lmr_depth = std::max(0, depth - base_r);

    if (!is_pv && !move_is_cap && !advanced_pawn && !in_check && !checks &&
        best_score > -MateScore && ti.mate_search == 0) {
      if (depth < LMPDepth &&
          moves_played >=
              (LMPBase + depth * depth) / (improving ? LmpImprDiv : LmpNoImprDiv)) {
        skip_quiets = true;
        continue;
      }
      if (lmr_depth <= FPDepth && picker.stage > Stages::Captures &&
          static_eval + (FPMargin1 + FPMargin2 * (lmr_depth - !improving)) +
                  full_hist / 2 / 32 < alpha) {
        continue;
      }
      if (lmr_depth <= HistPruneDepth &&
          full_hist < -HistPruneThreshold * 2 * std::max(1, lmr_depth)) {
        continue;
      }
    }

    if (!at_root && !in_check && !checks && rel_rank < 6 && best_score > -MateThreshold &&
        (move_is_cap ? (depth < SeePruningDepth) : (lmr_depth < SeePruningDepth))) {
      int see_thresh = move_is_cap
                           ? (depth * depth * SeePruningNoisyMargin - cap_hist / 64)
                           : (std::max(1, lmr_depth) * SeePruningQuietMargin);
      if (move_is_cap && in_king_zone && tt_pv && depth >= 3) see_thresh -= 120;
      const bool picker_proved_see =
          (move_is_cap && picker.stage == Stages::Captures && see_thresh <= MainCapSeeMargin);
      if (!picker_proved_see && !SEE(pos, move, see_thresh)) continue;
    }

    const bool bad_capture = (picker.stage == Stages::BadCaptures);

    int extension = 0;
    if (!at_root && ply < ti.current_iter * 2 && !singular_search &&
        depth >= SEDepth && move == tt.move && tt.score != ScoreNone &&
        std::abs(tt.score) < MateThreshold && tt.depth >= depth - SETtDepthMargin &&
        (tt.bound == EntryTypes::LBound || tt.bound == EntryTypes::Exact)) {
      const int s_beta = tt.score - (depth * SEBetaDepthFactor) / 100;
      ti.excluded_move = move;
      const int s_score = search<false>(s_beta - 1, s_beta, (depth - 1) / 2, cutnode, pos, ti);
      if (s_score < s_beta) {
        if (!is_pv && s_score + SEDoubleExtMargin < s_beta && ply < ti.current_iter) {
          extension = 2 + (!move_is_cap && s_score < s_beta - SETripleExtMargin);
        } else {
          extension = 1;
        }
      } else if (s_beta >= beta) {
        return s_beta;
      } else if (cutnode || (!is_pv && (tt.score >= beta || tt.score <= alpha))) {
        extension = -1;
      }
    }

    if (extension == 0) {
      const bool strong_history =
          is_pv && !move_is_cap && depth >= HistExtMinDepth && full_hist > HistExtThreshold;
      const bool forcing = depth >= 2 && ((!move_is_cap && rel_rank >= 6) || (is_pv && checks));
      if (strong_history || (forcing && SEE(pos, move, 0))) extension = 1;
    }
    if (extension > 0) {
      const int avail_budget = ti.current_iter + MaxExtBudget - (ply + depth);
      extension = std::clamp(avail_budget, 0, extension);
    }

    Position child_pos = pos;
    make_move(child_pos, move);
    ss_push(pos, ti, move);

    int next_depth = std::clamp(depth - 1 + extension, 0, MaxRootDepth - 1);
    int child_score = ScoreNone;
    bool run_zero_window = false;
    if (next_depth > 0 && depth >= LMRMinDepth && moves_played > is_pv &&
        ti.mate_search == 0) {
      int r1024 = LMRTable[depth][moves_played];
      if (move_is_cap) {
        r1024 = (bad_capture ? r1024 : (r1024 / 2)) - (cap_hist * 1024) / LMRCapHistoryDiv;
      } else {
        r1024 -= (full_hist * 1024) / LMRHistoryDiv;
        if (tt_capture) r1024 += 1024;
        if (move == node_k0 || move == node_k1 || move == node_counter) r1024 -= 512;
      }
      if (!is_pv) r1024 += 1024;
      if (tt_pv) r1024 -= 1024;
      if (tt_pv && tt.score != ScoreNone && tt.score <= alpha) r1024 += 1024;
      if (!improving) r1024 += 1024;
      if (cutnode) r1024 += (tt_pv || in_king_zone) ? 1024 : 1536;
      if (checks && SEE(pos, move, 0)) r1024 -= 1024;
      if (advanced_pawn && r1024 > 0) {
        r1024 = (rel_rank >= 6) ? 0 : std::max(0, r1024 - LMRAdvPawnRed * 1024);
      }
      const int max_r = (!is_pv && !move_is_cap && !checks && moves_played >= 3)
                            ? next_depth
                            : (next_depth - 1);
      const int r = std::clamp((r1024 + 512) / 1024, 0, max_r);

      child_score = -search<false>(-alpha - 1, -alpha, next_depth - r, r > 0 || !cutnode,
                                   child_pos, ti);
      if (child_score > alpha) {
        run_zero_window = (r > 0);
        const bool do_deeper =
            !at_root && r > 0 && child_score > best_score + 40 + 2 * next_depth;
        const bool do_shallower =
            !at_root && r >= 2 && child_score < best_score + next_depth;
        next_depth += static_cast<int>(do_deeper) - static_cast<int>(do_shallower);
        next_depth =
            std::clamp(next_depth, 0, std::min(MaxRootDepth - 1, depth + extension));
      }
    } else {
      run_zero_window = moves_played || !is_pv;
    }

    if (run_zero_window) {
      child_score = -search<false>(-alpha - 1, -alpha, next_depth, !cutnode, child_pos, ti);
    }
    if (is_pv && (child_score > alpha || !moves_played)) {
      child_score = -search<true>(-beta, -alpha, next_depth, false, child_pos, ti);
    }

    ss_pop(ti);
    if (thread_data.stop.load(std::memory_order_relaxed)) {
      return (best_score != ScoreNone) ? best_score : alpha;
    }

    if (root_slot) root_slot->nodes += ti.nodes.load(std::memory_order_relaxed) - nodes_before;

    if (child_score > best_score) {
      best_score = child_score;
      if (child_score > alpha) {
        best_move = move;
        raised_alpha = true;
        alpha = child_score;
        if constexpr (is_pv) {
          pv[0] = best_move;
          pv[1] = MoveNone;
          if (child_score < beta) {
            const Move *const child_pv = pv + MaxSearchPly;
            for (int n = 0; (pv[n + 1] = child_pv[n]) != MoveNone; ++n) {
            }
          }
        }
        if (child_score >= beta) break;
      }
    }

    if (move_is_cap) {
      captures[cap_count++] = move;
    } else {
      quiets[quiet_count++] = move;
    }
    ++moves_played;
  }

  if (best_score == ScoreNone) {
    return singular_search ? alpha : (in_check ? (-MateScore + ply) : 0);
  }

  if (at_root) {
    if (best_move != MoveNone) ti.best_moves[ti.multipv_index] = best_move;
    ti.best_scores[ti.multipv_index] = best_score;
  }

  if (best_score >= beta) {
    update_fail_high_tables(pos, ti, hist_ctx, ply, depth, best_score, beta, best_move,
                            {quiets, quiet_count}, {captures, cap_count});
  }

  if (!in_check && !singular_search && std::abs(best_score) < TB_WIN_SCORE &&
      (!best_move || !is_cap(pos, best_move)) &&
      !(best_score >= beta && best_score <= ss->static_eval) &&
      !(!best_move && best_score >= ss->static_eval)) {
    update_corrections(pos, ti, depth, best_score, ss->static_eval);
  }

  if (!singular_search &&
      !(at_root && (ti.root_moves_limited || ti.multipv_index))) {
    const uint8_t bound =
        (best_score >= beta) ? EntryTypes::LBound
                             : (raised_alpha ? EntryTypes::Exact : EntryTypes::UBound);
    insert_entry(pos.zobrist_key, depth, best_move, raw_eval, score_to_tt(best_score, ply),
                 bound, ti.searches, tt_pv);
  }

  return best_score;
}

// Principal variation of the root as far as it is legal.
inline std::string format_pv(const Position &pos, const ThreadInfo &ti) {
  Position cursor = pos;
  std::string line;
  for (int idx = 0; ti.pv[idx] != MoveNone; ++idx) {
    const Move move = ti.pv[idx];
    const uint64_t checks = get_checkers(cursor);
    if (!is_pseudo_legal(cursor, move, checks) || !is_legal(cursor, move, checks)) break;
    if (idx) line.push_back(' ');
    line += internal_to_uci(move);
    make_move(cursor, move);
  }
  return line;
}

inline void print_info(const ThreadInfo &ti, int depth, int score, const char *bound,
                       const std::string &pv) {
  const uint64_t nodes = aggregate_nodes(ti);
  const int64_t elapsed_ms = time_elapsed(ti.start_time);
  uci_printf("info multipv %i depth %i seldepth %i score %s%s nodes %" PRIu64
             " nps %" PRIu64 " time %" PRIi64 " tbhits %" PRIu64 " pv %s\n",
             ti.multipv_index + 1, depth, ti.seldepth, format_uci_eval(score).c_str(), bound,
             nodes, nodes * 1000 / std::max<int64_t>(1, elapsed_ms), elapsed_ms,
             thread_data.tb_hits.load(), pv.c_str());
}

inline void iterative_deepen(const Position &pos, ThreadInfo &ti) {
  const bool main_thread = (ti.thread_id == 0);
  ti.root_color = pos.color;
  ti.time_checks = 0;
  ti.nnue_state.reset_nnue(pos);
  ti.excluded_move = MoveNone;
  ti.nmp_min_ply = 0;
  ti.best_moves.fill(MoveNone);
  ti.best_scores.fill(ScoreNone);
  if (!ti.root_moves.empty()) ti.best_moves[0] = ti.root_moves[0].move;
  for (auto &row : ti.KillerMoves) row.fill(MoveNone);
  for (auto &tbl : ti.LowPlyHistory) {
    for (auto &row : tbl) {
      for (int16_t &v : row) v /= LowPlyDecayDiv;
    }
  }

  // Lines beyond the MultiPV option only feed the move selection at the end.
  int lines = 1;
  if (main_thread) {
    lines = settings.multipv;
    if (settings.limits_elo()) lines = std::max(lines, 4);
    if (ChaosTemp > 0 || SacrificeBias > 0) lines = std::max(lines, ChaosMultiPV);
  }
  lines = std::min(lines, static_cast<int>(ti.root_moves.size()));

  Move prev_best = MoveNone;
  int prev_score = ScoreNone;
  int alpha = ScoreNone;
  int beta = -ScoreNone;
  int stability = 0;

  // Results of finished lines; an interrupted line may leave others in ti.
  std::array<Move, MaxMoves> completed_moves{};
  std::array<int, MaxMoves> completed_scores;
  completed_scores.fill(ScoreNone);
  std::array<Move, MaxSearchPly> completed_pv{};

  bool aborted = ti.root_moves.empty();
  for (int depth = main_thread ? 1 : 1 + std::min<int>(ti.thread_id, 4);
       !aborted && !thread_data.stop && depth <= ti.max_iter_depth; ++depth) {
    for (ti.multipv_index = 0; ti.multipv_index < lines; ++ti.multipv_index) {
      const bool print_lines =
          main_thread && thread_data.emit_output && ti.multipv_index < settings.multipv;
      int window_depth = depth;
      int delta = std::max(AspMinDelta, AspStartWindow * AspDeltaPct / 100);
      bool failed_low = false;
      int score = search<true>(alpha, beta, depth, false, pos, ti);

      while ((score <= alpha || score >= beta) && !thread_data.stop) {
        if (print_lines) {
          print_info(ti, depth, score, score >= beta ? " lowerbound" : " upperbound",
                     internal_to_uci(score <= alpha ? prev_best
                                                    : ti.best_moves[ti.multipv_index]));
        }

        if (score <= alpha) {
          beta = (alpha + beta) / 2;
          alpha = std::max(alpha - delta, ScoreNone);
          if (score <= -MateThreshold) alpha = ScoreNone;
          window_depth = depth;
          if (main_thread && !failed_low && depth > AspMinDepth && ti.time_manager.adaptive &&
              !thread_data.pondering) {
            failed_low = true;
            ti.best_move_stable = false;
            ti.time_manager.extend_after_fail_low();
          }
        } else {
          beta = std::min(beta + delta, -ScoreNone);
          if (score >= MateThreshold) beta = -ScoreNone;
          window_depth = std::max(window_depth - 1, std::max(1, depth - 2));
        }
        delta = std::min(delta + delta * AspWidenPct / 100, MateScore * 2);
        score = search<true>(alpha, beta, window_depth, false, pos, ti);
      }

      if (thread_data.stop) {
        aborted = true;
        break;
      }

      completed_moves[ti.multipv_index] = ti.best_moves[ti.multipv_index];
      completed_scores[ti.multipv_index] = score;
      if (ti.multipv_index == 0) {
        std::copy_n(ti.pv.begin(), MaxSearchPly, completed_pv.begin());
      }

      if (main_thread) {
        if (print_lines) print_info(ti, depth, score, "", format_pv(pos, ti));

        if (ti.time_manager.adaptive && !thread_data.pondering && settings.multipv == 1 &&
            ti.multipv_index == 0 && depth > 6) {
          const bool best_move_changed =
              (prev_best != MoveNone && ti.best_moves[0] != prev_best);
          stability = (ti.best_moves[0] == prev_best) ? stability + 1 : 0;
          const int eval_drop =
              (prev_score != ScoreNone && std::abs(score) < MateThreshold &&
               std::abs(prev_score) < MateThreshold)
                  ? (prev_score - score)
                  : 0;
          ti.best_move_stable = stability >= BmStableCount && !failed_low &&
                                eval_drop <= EvalDropThreshold && !best_move_changed;
          double eval_scale = std::clamp(1.0 + eval_drop * (EvalScaleSlope / 1000.0),
                                         EvalScaleMin / 100.0, EvalScaleMax / 100.0);
          if (failed_low) eval_scale = std::max(eval_scale, FailLowEvalScale / 100.0);
          if (best_move_changed) eval_scale = std::max(eval_scale, BmChangeTimeScale / 100.0);
          const double share = static_cast<double>(find_root_move(ti, ti.best_moves[0])->nodes) /
                               ti.nodes.load(std::memory_order_relaxed);
          ti.time_manager.rescale(share, std::min(stability, 8), eval_scale);
        }

        if (!still_pondering(ti) &&
            (static_cast<uint64_t>(time_elapsed(ti.start_time)) > ti.time_manager.opt_time ||
             (settings.limit_strength && ti.multipv_index + 1 == lines &&
              aggregate_nodes(ti) >= ti.max_nodes_searched))) {
          thread_data.stop = true;
        }
      }

      if (thread_data.stop) {
        aborted = true;
        break;
      }

      if (ti.multipv_index == 0) {
        prev_best = ti.best_moves[0];
        prev_score = score;
      }

      if (depth > AspMinDepth && lines == 1) {
        // Stagger helper aspiration windows around the score to vary worker trees.
        const int half_win =
            std::max(AspMinHalfWin, AspStartWindow + AspHalfWinOffset) +
            (ti.thread_id % 4) * AspThreadSpread;
        alpha = score - half_win;
        beta = score + half_win;
      } else {
        alpha = ScoreNone;
        beta = -ScoreNone;
      }
    }
    if (aborted) break;

    const int mate_plies = MateScore - std::abs(completed_scores[0]);
    if (mate_plies > MaxSearchPly) continue;
    if (ti.mate_search > 0 && completed_scores[0] > 0 && (mate_plies + 1) / 2 <= ti.mate_search) {
      break;
    }
    // A mate this deep inside the search will not get shorter.
    if (depth >= mate_plies + 2 &&
        ((!ti.infinite_search && !thread_data.pondering) || lines == 1)) {
      break;
    }
  }
  if (!main_thread) return;

  if (completed_moves[0] != MoveNone) {
    ti.best_moves = completed_moves;
    ti.best_scores = completed_scores;
    std::copy(completed_pv.begin(), completed_pv.end(), ti.pv.begin());
    if (settings.limits_elo()) {
      apply_elo_move_selection(ti, lines);
    } else if (lines > 1 && (ChaosTemp > 0 || SacrificeBias > 0)) {
      apply_aggressive_move_selection(pos, ti, lines);
    }
  }

  {
    // An infinite or ponder search may only answer when the GUI ends it.
    std::unique_lock lock(thread_data.control_mutex);
    thread_data.control_cv.wait(lock, [&] {
      return thread_data.stop || (!ti.infinite_search && !thread_data.pondering);
    });
  }
  thread_data.stop = true;

  if (thread_data.emit_output) {
    std::string answer = internal_to_uci(ti.best_moves[0]);
    if (settings.ponder && ti.best_moves[0] != MoveNone && completed_pv[0] == ti.best_moves[0] &&
        completed_pv[1] != MoveNone) {
      answer += " ponder " + internal_to_uci(completed_pv[1]);
    }
    uci_printf("bestmove %s\n", answer.c_str());
  }
}

// Keeps only the root moves that preserve the tablebase result.
inline void filter_root_tablebase(const Position &pos, ThreadInfo &ti) {
  if (!tb_covers(pos)) return;

  const bool seen_before =
      std::any_of(ti.game_hist.begin(), ti.game_hist.begin() + ti.game_ply,
                  [&](const StateRecord &rec) { return rec.position_key == pos.zobrist_key; });
  auto root_tb = std::make_unique<TbRootMoves>();
  const bool use_rule50 = settings.syzygy_50_move_rule;
  const unsigned rule50 = use_rule50 ? std::min<unsigned>(pos.halfmoves, 100U) : 0U;
  const auto &pbb = pos.pieces_bb;
  // Without a DTZ table the WDL result decides, unless the move counter matters.
  if (!tb_probe_root_dtz(pos.colors_bb[0], pos.colors_bb[1], pbb[PieceTypes::King],
                         pbb[PieceTypes::Queen], pbb[PieceTypes::Rook],
                         pbb[PieceTypes::Bishop], pbb[PieceTypes::Knight],
                         pbb[PieceTypes::Pawn], rule50, tb_ep_square(pos),
                         pos.color == Colors::White, seen_before, root_tb.get()) &&
      (rule50 ||
       !tb_probe_root_wdl(pos.colors_bb[0], pos.colors_bb[1], pbb[PieceTypes::King],
                          pbb[PieceTypes::Queen], pbb[PieceTypes::Rook],
                          pbb[PieceTypes::Bishop], pbb[PieceTypes::Knight],
                          pbb[PieceTypes::Pawn], rule50, tb_ep_square(pos),
                          pos.color == Colors::White, use_rule50, root_tb.get()))) {
    return;
  }
  ++thread_data.tb_hits;

  std::vector<RootMove> filtered;
  int top_rank = INT32_MIN;
  for (unsigned i = 0; i < root_tb->size; ++i) {
    const auto &tb_entry = root_tb->moves[i];
    const unsigned tb_promo = TB_MOVE_PROMOTES(tb_entry.move);
    for (const RootMove &legal : ti.root_moves) {
      const Move m = legal.move;
      const bool promotion = extract_type(m) == MoveTypes::Promotion;
      if (extract_from(m) != TB_MOVE_FROM(tb_entry.move) ||
          extract_to(m) != TB_MOVE_TO(tb_entry.move) || promotion != (tb_promo != 0U) ||
          (promotion && extract_promo(m) != 4U - tb_promo)) {
        continue;
      }
      if (tb_entry.tbRank > top_rank) {
        top_rank = tb_entry.tbRank;
        filtered.clear();
      }
      if (tb_entry.tbRank == top_rank) filtered.push_back(legal);
      break;
    }
  }

  if (!filtered.empty()) {
    ti.root_moves = std::move(filtered);
    ti.root_moves_limited = true;
  }
}

inline void sync_worker_for_search(ThreadInfo &dst, const ThreadInfo &src,
                                   const Position &pos) {
  dst.position = pos;
  dst.game_ply = src.game_ply;
  std::copy_n(src.game_hist.begin(), src.game_ply, dst.game_hist.begin());
  dst.root_moves = src.root_moves;
  dst.root_moves_limited = src.root_moves_limited;
  dst.max_iter_depth = src.max_iter_depth;
  dst.mate_search = src.mate_search;
  dst.infinite_search = src.infinite_search;
  dst.searches = src.searches;
  dst.nodes.store(0, std::memory_order_relaxed);
}

inline void worker_thread_loop(ThreadInfo &worker) {
  uint64_t seen_gen = 0;
  for (;;) {
    {
      std::unique_lock<std::mutex> lock(thread_data.pool_mutex);
      thread_data.pool_start_cv.wait(lock, [&] {
        return thread_data.pool_shutdown || thread_data.pool_generation != seen_gen;
      });
      if (thread_data.pool_shutdown) return;
      seen_gen = thread_data.pool_generation;
    }

    iterative_deepen(worker.position, worker);

    std::lock_guard<std::mutex> lock(thread_data.pool_mutex);
    if (--thread_data.pool_active == 0) thread_data.pool_done_cv.notify_one();
  }
}

// Searches the position on all threads. ti.root_moves is used as given if
// ti.root_moves_limited is set.
inline void search_position(const Position &pos, ThreadInfo &ti) {
  ti.nodes.store(0);
  thread_data.tb_hits = 0;

  if (!ti.root_moves_limited) {
    std::array<Move, MaxMoves> legal;
    const int count = legal_movegen(pos, legal.data());
    ti.root_moves.clear();
    for (int i = 0; i < count; ++i) ti.root_moves.push_back(RootMove{legal[i], 0});
  }
  filter_root_tablebase(pos, ti);

  for (const auto &helper : thread_data.thread_infos) sync_worker_for_search(*helper, ti, pos);
  {
    std::lock_guard<std::mutex> lock(thread_data.pool_mutex);
    thread_data.pool_active = thread_data.threads.size();
    ++thread_data.pool_generation;
  }
  thread_data.pool_start_cv.notify_all();

  iterative_deepen(pos, ti);

  std::unique_lock<std::mutex> lock(thread_data.pool_mutex);
  thread_data.pool_done_cv.wait(lock, [] { return thread_data.pool_active == 0; });
  ti.searches = static_cast<uint8_t>((ti.searches + 1) % MaxAge);
}
