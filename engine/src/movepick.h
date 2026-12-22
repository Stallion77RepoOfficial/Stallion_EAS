#pragma once

#include "movegen.h"

#include <utility>

inline constexpr int QueenPromoScore = 5000000;
inline constexpr int GoodCaptureBaseScore = 2000000;
inline constexpr int KillerMoveScore = 100000;

namespace Stages {
enum : uint8_t { TT, GenCaptures, Captures, GenQuiets, Quiets, BadCaptures };
}  // namespace Stages

struct MovePicker {
  // The buffers are not cleared; lists are read only up to their len.
  MoveInfo &captures;
  MoveInfo &quiets;
  MoveInfo &bad_captures;
  const int see_threshold;
  const uint64_t checkers;
  int stage = Stages::TT;
  int idx = 0;

  MovePicker(MoveBuffers &buffers, int threshold, uint64_t check_bb) noexcept
      : captures(buffers.captures),
        quiets(buffers.quiets),
        bad_captures(buffers.bad_captures),
        see_threshold(threshold),
        checkers(check_bb) {
    captures.len = quiets.len = bad_captures.len = 0;
  }
};

inline void score_capture_list(MoveInfo &captures, const Position &pos,
                               const ThreadInfo &ti) noexcept {
  for (int i = 0; i < captures.len; ++i) {
    const Move candidate = captures.moves[i];
    const int dst = extract_to(candidate);
    const int mover_code = pos.board[extract_from(candidate)];
    const int victim = captured_piece_type(pos, candidate);

    int value;
    if (extract_type(candidate) == MoveTypes::Promotion) {
      const int promo = extract_promo(candidate);
      if (promo == Promos::Queen) {
        captures.scores[i] = QueenPromoScore;
        continue;
      }
      value = SeeValues[PromoPieceTypes[promo]];
    } else {
      value = SeeValues[victim] * MvvLvaVictimMult - SeeValues[get_piece_type(mover_code)] / 100;
    }
    captures.scores[i] = GoodCaptureBaseScore + value + ti.CapHistScores[mover_code][dst][victim];
  }
}

using PieceToHistory = MultiArray<int16_t, 14, 64>;

// Tables selected by the moves 1, 2, 4 and 6 plies before the node, and the slot
// of the reply to the last one. nullptr where no such move was played.
struct HistoryContext {
  PieceToHistory *c1;
  PieceToHistory *c2;
  PieceToHistory *c4;
  PieceToHistory *c6;
  Move *counter;
};

inline HistoryContext collect_history_context(ThreadInfo &ti) noexcept {
  const auto table = [&ti](int plies) -> PieceToHistory * {
    const StateRecord *const rec = played_before(ti, plies);
    return rec ? &ti.ContHistScores[rec->piece_moved][extract_to(rec->played_move)] : nullptr;
  };
  const StateRecord *const last = played_before(ti, 1);
  return {table(1), table(2), table(4), table(6),
          last ? &ti.CounterMoves[last->piece_moved][extract_to(last->played_move)] : nullptr};
}

// Squares attacked by enemy pieces of lower value, by own piece type.
using ThreatMasks = std::array<uint64_t, PieceTypes::King>;

inline ThreatMasks compute_threat_masks(const Position &pos) noexcept {
  const int opp = pos.color ^ 1;
  const uint64_t opp_bb = pos.colors_bb[opp];
  const uint64_t occ = pos.colors_bb[0] | pos.colors_bb[1];
  const uint64_t opp_pawns = pos.pieces_bb[PieceTypes::Pawn] & opp_bb;
  const int left = opp == Colors::White ? Directions::Northwest : Directions::Southwest;
  const int right = opp == Colors::White ? Directions::Northeast : Directions::Southeast;

  ThreatMasks threats{};
  uint64_t attacked = shift_pawns(opp_pawns & ~Files[0], left) |
                      shift_pawns(opp_pawns & ~Files[7], right);
  threats[PieceTypes::Knight] = threats[PieceTypes::Bishop] = attacked;

  uint64_t knights = pos.pieces_bb[PieceTypes::Knight] & opp_bb;
  while (knights) attacked |= get_knight_attacks(pop_lsb(knights));
  uint64_t bishops = pos.pieces_bb[PieceTypes::Bishop] & opp_bb;
  while (bishops) attacked |= get_bishop_attacks(pop_lsb(bishops), occ);
  threats[PieceTypes::Rook] = attacked;

  uint64_t rooks = pos.pieces_bb[PieceTypes::Rook] & opp_bb;
  while (rooks) attacked |= get_rook_attacks(pop_lsb(rooks), occ);
  threats[PieceTypes::Queen] = attacked;
  return threats;
}

// Squares around a king and one rank further toward the other side.
inline uint64_t enemy_king_zone(const Position &pos, int king_side) noexcept {
  const int king_sq = get_king_pos(pos, king_side);
  const uint64_t ring = get_king_attacks(king_sq) | (1ULL << king_sq);
  return ring |
         shift_pawns(ring, king_side == Colors::Black ? Directions::South : Directions::North);
}

inline void score_quiet_list(MoveInfo &quiets, const Position &pos,
                             ThreadInfo &ti) noexcept {
  static constexpr int kThreatBonus[PieceTypes::King] = {0, 0, 6500, 6500, 9000, 12000};
  const HistoryContext ctx = collect_history_context(ti);
  const ThreatMasks threats = compute_threat_masks(pos);
  const uint64_t opp_king_zone = enemy_king_zone(pos, pos.color ^ 1);
  const auto [k0, k1] = ti.KillerMoves[ti.search_ply];
  const Move counter = ctx.counter ? *ctx.counter : MoveNone;

  for (int i = 0; i < quiets.len; ++i) {
    const Move candidate = quiets.moves[i];
    if (candidate == k0) {
      quiets.scores[i] = KillerMoveScore;
      continue;
    }
    if (candidate == k1) {
      quiets.scores[i] = KillerMoveScore - Killer2Offset;
      continue;
    }

    const int src = extract_from(candidate);
    const int dst = extract_to(candidate);
    const int mover_code = pos.board[src];
    int val = ti.HistoryScores[mover_code][dst];
    if (ti.search_ply < LowPlyHistDepth) {
      val += LowPlyHistMult * ti.LowPlyHistory[ti.search_ply][mover_code][dst];
    }
    if (ctx.c1) val += (*ctx.c1)[mover_code][dst];
    if (ctx.c2) val += (*ctx.c2)[mover_code][dst];
    if (ctx.c4) val += (*ctx.c4)[mover_code][dst];
    if (ctx.c6) val += (*ctx.c6)[mover_code][dst] / 2;
    if (candidate == counter) val += CounterMoveBonus;

    const int pt = get_piece_type(mover_code);
    if (pt == PieceTypes::Pawn) {
      const int rel_rank =
          (pos.color == Colors::White) ? get_rank(dst) : (7 - get_rank(dst));
      if (rel_rank >= 6) {
        val += PawnPushRank7Bonus;
      } else if (rel_rank == 5) {
        val += PawnPushRank6Bonus;
      }
    } else if (pt != PieceTypes::King) {
      const bool in_zone = (opp_king_zone >> dst) & 1ULL;
      const bool src_attacked = (threats[pt] >> src) & 1ULL;
      const bool dst_attacked = (threats[pt] >> dst) & 1ULL;
      if (src_attacked && !dst_attacked) {
        val += kThreatBonus[pt];
      } else if (!src_attacked && dst_attacked && !in_zone) {
        val -= kThreatBonus[pt] / 2;
      }
      if (in_zone && !((threats[PieceTypes::Knight] >> dst) & 1ULL)) val += 1500;
    }
    quiets.scores[i] = val;
  }
}

// Swaps the best remaining move to the given position and returns it.
inline Move select_move(MoveInfo &list, int from) noexcept {
  int best = from;
  for (int i = from + 1; i < list.len; ++i) {
    if (list.scores[i] > list.scores[best]) best = i;
  }
  std::swap(list.moves[from], list.moves[best]);
  std::swap(list.scores[from], list.scores[best]);
  return list.moves[from];
}

// Next move in search order: transposition move, captures that pass the SEE
// threshold, quiet moves, the other captures. MoveNone at the end.
inline Move next_move(MovePicker &picker, const Position &pos, ThreadInfo &ti,
                      Move tt_move, bool skip_quiets) noexcept {
  switch (picker.stage) {
    case Stages::TT:
      ++picker.stage;
      if (is_pseudo_legal(pos, tt_move, picker.checkers)) return tt_move;
      [[fallthrough]];

    case Stages::GenCaptures:
      picker.captures.len = static_cast<uint16_t>(movegen(
          pos, picker.captures.moves.data(), picker.checkers, Generate::GenCaptures));
      score_capture_list(picker.captures, pos, ti);
      ++picker.stage;
      [[fallthrough]];

    case Stages::Captures:
      while (picker.idx < picker.captures.len) {
        const Move candidate = select_move(picker.captures, picker.idx++);
        if (candidate == tt_move) continue;
        if (SEE(pos, candidate, picker.see_threshold)) return candidate;
        picker.bad_captures.moves[picker.bad_captures.len++] = candidate;
      }
      picker.idx = 0;
      ++picker.stage;
      [[fallthrough]];

    case Stages::GenQuiets:
      if (!skip_quiets) {
        picker.quiets.len = static_cast<uint16_t>(movegen(
            pos, picker.quiets.moves.data(), picker.checkers, Generate::GenQuiets));
        score_quiet_list(picker.quiets, pos, ti);
      }
      ++picker.stage;
      [[fallthrough]];

    case Stages::Quiets:
      while (!skip_quiets && picker.idx < picker.quiets.len) {
        const Move candidate = select_move(picker.quiets, picker.idx++);
        if (candidate != tt_move) return candidate;
      }
      picker.idx = 0;
      ++picker.stage;
      [[fallthrough]];

    default:  // Stages::BadCaptures
      return picker.idx < picker.bad_captures.len
                 ? picker.bad_captures.moves[picker.idx++]
                 : MoveNone;
  }
}
