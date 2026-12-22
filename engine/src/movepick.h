#pragma once

#include "movegen.h"

namespace Stages {
enum : uint8_t {
  TT = 0,
  GenCaptures = 1,
  Captures = 2,
  GenQuiets = 3,
  Quiets = 4,
  BadCaptures = 5
};
}  // namespace Stages

struct MovePicker {
  int see_threshold{0};
  int stage{Stages::TT};
  uint64_t checkers{0};
  int idx{0};

  // Lists are read only up to their len; the buffers are not cleared.
  MoveInfo &captures;
  MoveInfo &quiets;
  MoveInfo &bad_captures;

  explicit MovePicker(MoveBuffers &buffers)
      : captures(buffers.captures),
        quiets(buffers.quiets),
        bad_captures(buffers.bad_captures) {}
};

static_assert(sizeof(MovePicker) <= 128,
              "Move lists must stay outside the thread stack");

inline void init_picker(MovePicker &picker, int threshold,
                        uint64_t check_bb) noexcept {
  picker.see_threshold = threshold;
  picker.stage = Stages::TT;
  picker.checkers = check_bb;
  picker.idx = 0;
  picker.captures.len = 0;
  picker.quiets.len = 0;
  picker.bad_captures.len = 0;
}

inline void score_capture_list(MovePicker &picker, const Position &pos,
                               const ThreadInfo &ti) noexcept {
  for (int i = 0; i < picker.captures.len; ++i) {
    const Action candidate = picker.captures.moves[static_cast<size_t>(i)];
    const int src = extract_from(candidate);
    const int dst = extract_to(candidate);

    const int mover_code = pos.board[static_cast<size_t>(src)];
    const int kind = extract_type(candidate);
    const int cap_pt = captured_piece_type(pos, candidate);

    if (kind == MoveTypes::Promotion) {
      const int promo = extract_promo(candidate);
      if (promo == Promos::Queen) {
        picker.captures.scores[static_cast<size_t>(i)] = QueenPromoScore;
      } else {
        int val = GoodCaptureBaseScore +
                  SeeValues[PromoPieceTypes[static_cast<size_t>(promo)]];
        if (mover_code >= Pieces::WPawn && mover_code <= Pieces::BKing) {
          val += ti.CapHistScores[static_cast<size_t>(mover_code)]
                                 [static_cast<size_t>(dst)]
                                 [static_cast<size_t>(cap_pt)];
        }
        picker.captures.scores[static_cast<size_t>(i)] = val;
      }
      continue;
    }

    const int victim_pt = (kind == MoveTypes::EnPassant)
                              ? static_cast<int>(PieceTypes::Pawn)
                              : cap_pt;
    const int mvv_lva = SeeValues[static_cast<size_t>(victim_pt)] * MvvLvaVictimMult -
                        SeeValues[static_cast<size_t>(get_piece_type(mover_code))] / 100;
    picker.captures.scores[static_cast<size_t>(i)] =
        GoodCaptureBaseScore + mvv_lva +
        ti.CapHistScores[static_cast<size_t>(mover_code)]
                        [static_cast<size_t>(dst)]
                        [static_cast<size_t>(cap_pt)];
  }
}

struct HistoryContext {
  int prev1_sq = SquareNone;
  int prev1_pc = Pieces::Blank;
  int prev2_sq = SquareNone;
  int prev2_pc = Pieces::Blank;
  int prev4_sq = SquareNone;
  int prev4_pc = Pieces::Blank;
  int prev6_sq = SquareNone;
  int prev6_pc = Pieces::Blank;
  const MultiArray<int16_t, 14, 64> *c1 = nullptr;
  const MultiArray<int16_t, 14, 64> *c2 = nullptr;
  const MultiArray<int16_t, 14, 64> *c4 = nullptr;
  const MultiArray<int16_t, 14, 64> *c6 = nullptr;
};

inline HistoryContext collect_history_context(const ThreadInfo &ti) noexcept {
  HistoryContext ctx;
  auto lookup = [&](int ply_back, int &dst_out, int &piece_out) noexcept {
    if (ti.game_ply >= ply_back && (ti.game_ply - ply_back) < MaxGameLen) {
      const StateRecord &rec =
          ti.game_hist[static_cast<size_t>(ti.game_ply - ply_back)];
      if (rec.played_move != MoveNone && rec.piece_moved >= Pieces::WPawn &&
          rec.piece_moved <= Pieces::BKing) {
        dst_out = extract_to(rec.played_move);
        piece_out = rec.piece_moved;
      }
    }
  };
  lookup(1, ctx.prev1_sq, ctx.prev1_pc);
  lookup(2, ctx.prev2_sq, ctx.prev2_pc);
  lookup(4, ctx.prev4_sq, ctx.prev4_pc);
  lookup(6, ctx.prev6_sq, ctx.prev6_pc);
  ctx.c1 = (ctx.prev1_sq != SquareNone)
               ? &ti.ContHistScores[static_cast<size_t>(ctx.prev1_pc)]
                                   [static_cast<size_t>(ctx.prev1_sq)]
               : nullptr;
  ctx.c2 = (ctx.prev2_sq != SquareNone)
               ? &ti.ContHistScores[static_cast<size_t>(ctx.prev2_pc)]
                                   [static_cast<size_t>(ctx.prev2_sq)]
               : nullptr;
  ctx.c4 = (ctx.prev4_sq != SquareNone)
               ? &ti.ContHistScores[static_cast<size_t>(ctx.prev4_pc)]
                                   [static_cast<size_t>(ctx.prev4_sq)]
               : nullptr;
  ctx.c6 = (ctx.prev6_sq != SquareNone)
               ? &ti.ContHistScores[static_cast<size_t>(ctx.prev6_pc)]
                                   [static_cast<size_t>(ctx.prev6_sq)]
               : nullptr;
  return ctx;
}

struct ThreatMasks {
  uint64_t by_pawn = 0ULL;
  uint64_t by_minor = 0ULL;
  uint64_t by_rook = 0ULL;
};

inline ThreatMasks compute_threat_masks(const Position &pos) noexcept {
  ThreatMasks t;
  const int opp = pos.color ^ 1;
  const uint64_t opp_bb = pos.colors_bb[opp];
  const uint64_t occ = pos.colors_bb[0] | pos.colors_bb[1];
  const uint64_t opp_pawns = pos.pieces_bb[PieceTypes::Pawn] & opp_bb;

  if (opp == Colors::White) {
    t.by_pawn = shift_pawns(opp_pawns & ~Files[0], Directions::Northwest) |
                shift_pawns(opp_pawns & ~Files[7], Directions::Northeast);
  } else {
    t.by_pawn = shift_pawns(opp_pawns & ~Files[0], Directions::Southwest) |
                shift_pawns(opp_pawns & ~Files[7], Directions::Southeast);
  }

  t.by_minor = t.by_pawn;
  uint64_t knights = pos.pieces_bb[PieceTypes::Knight] & opp_bb;
  while (knights) t.by_minor |= KNIGHT_ATK_SAFE(pop_lsb(knights));
  uint64_t bishops = pos.pieces_bb[PieceTypes::Bishop] & opp_bb;
  while (bishops) t.by_minor |= get_bishop_attacks(pop_lsb(bishops), occ);

  t.by_rook = t.by_minor;
  uint64_t rooks = pos.pieces_bb[PieceTypes::Rook] & opp_bb;
  while (rooks) t.by_rook |= get_rook_attacks(pop_lsb(rooks), occ);
  return t;
}

inline uint64_t enemy_king_zone(const Position &pos, int opp) noexcept {
  const int opp_king = get_king_pos(pos, opp);
  if (!is_valid_square(opp_king)) return 0ULL;
  const uint64_t ring = KING_ATK_SAFE(opp_king) | (1ULL << opp_king);
  const int fwd = (opp == Colors::Black) ? Directions::South : Directions::North;
  return ring | shift_pawns(ring, fwd);
}

inline void score_quiet_list(MovePicker &picker, const Position &pos,
                             const ThreadInfo &ti,
                             const HistoryContext *ext_ctx = nullptr,
                             uint64_t ext_king_zone = 0ULL) noexcept {
  HistoryContext local_ctx;
  if (!ext_ctx) local_ctx = collect_history_context(ti);
  const HistoryContext &ctx = ext_ctx ? *ext_ctx : local_ctx;
  const ThreatMasks threats = compute_threat_masks(pos);
  const uint64_t opp_king_zone =
      ext_ctx ? ext_king_zone : enemy_king_zone(pos, pos.color ^ 1);

  const bool ply_valid = ti.search_ply < MaxSearchPly;
  const Action k0 = ply_valid ? ti.KillerMoves[ti.search_ply][0] : MoveNone;
  const Action k1 = ply_valid ? ti.KillerMoves[ti.search_ply][1] : MoveNone;
  const Action counter =
      (ctx.prev1_pc != Pieces::Blank && ctx.prev1_sq != SquareNone)
          ? ti.CounterMoves[static_cast<size_t>(ctx.prev1_pc)]
                           [static_cast<size_t>(ctx.prev1_sq)]
          : MoveNone;

  for (int i = 0; i < picker.quiets.len; ++i) {
    const Action candidate = picker.quiets.moves[static_cast<size_t>(i)];
    const int src = extract_from(candidate);
    const int dst = extract_to(candidate);

    if (candidate == k0) {
      picker.quiets.scores[static_cast<size_t>(i)] = KillerMoveScore;
      continue;
    }
    if (candidate == k1) {
      picker.quiets.scores[static_cast<size_t>(i)] = KillerMoveScore - Killer2Offset;
      continue;
    }

    const int mover_code = pos.board[static_cast<size_t>(src)];
    int val = ti.HistoryScores[static_cast<size_t>(mover_code)][static_cast<size_t>(dst)];
    if (ti.search_ply < LowPlyHistDepth && ti.search_ply < MaxLowPlyHistDepth) {
      val += LowPlyHistMult * ti.LowPlyHistory[ti.search_ply][static_cast<size_t>(mover_code)]
                                              [static_cast<size_t>(dst)];
    }
    if (ctx.c1 != nullptr) val += (*ctx.c1)[static_cast<size_t>(mover_code)][static_cast<size_t>(dst)];
    if (ctx.c2 != nullptr) val += (*ctx.c2)[static_cast<size_t>(mover_code)][static_cast<size_t>(dst)];
    if (ctx.c4 != nullptr) val += (*ctx.c4)[static_cast<size_t>(mover_code)][static_cast<size_t>(dst)];
    if (ctx.c6 != nullptr) val += (*ctx.c6)[static_cast<size_t>(mover_code)][static_cast<size_t>(dst)] / 2;
    if (counter != MoveNone && candidate == counter) val += CounterMoveBonus;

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
      const uint64_t src_bit = 1ULL << src;
      const uint64_t dst_bit = 1ULL << dst;
      uint64_t danger = 0ULL;
      int threat_bonus = 0;
      if (pt == PieceTypes::Knight || pt == PieceTypes::Bishop) {
        danger = threats.by_pawn;
        threat_bonus = 6500;
      } else if (pt == PieceTypes::Rook) {
        danger = threats.by_minor;
        threat_bonus = 9000;
      } else if (pt == PieceTypes::Queen) {
        danger = threats.by_rook;
        threat_bonus = 12000;
      }
      if ((src_bit & danger) && !(dst_bit & danger)) {
        val += threat_bonus;
      } else if (!(src_bit & danger) && (dst_bit & danger) &&
                 !(dst_bit & opp_king_zone)) {
        val -= threat_bonus / 2;
      }
      if ((dst_bit & opp_king_zone) &&
          !(pt >= PieceTypes::Knight && (dst_bit & threats.by_pawn))) {
        val += 1500;
      }
    }
    picker.quiets.scores[static_cast<size_t>(i)] = val;
  }
}

inline Action next_move(MovePicker &picker, const Position &pos,
                        ThreadInfo &ti, Action tt_move,
                        bool skip_quiets,
                        const HistoryContext *ext_ctx = nullptr,
                        uint64_t ext_king_zone = 0ULL) noexcept {
  switch (picker.stage) {
    case Stages::TT:
      ++picker.stage;
      if (tt_move != MoveNone && is_pseudo_legal(pos, tt_move, picker.checkers)) {
        return tt_move;
      }
      [[fallthrough]];

    case Stages::GenCaptures:
      picker.captures.len = static_cast<uint16_t>(movegen(
          pos, picker.captures.moves.data(), picker.checkers, Generate::GenCaptures));
      score_capture_list(picker, pos, ti);
      ++picker.stage;
      [[fallthrough]];

    case Stages::Captures:
      while (picker.idx < picker.captures.len) {
        const Action candidate = get_next_move(
            picker.captures.moves.data(), picker.captures.scores.data(),
            picker.idx++, picker.captures.len);
        if (candidate == tt_move) continue;
        if (SEE(pos, candidate, picker.see_threshold)) return candidate;
        picker.bad_captures.moves[picker.bad_captures.len++] = candidate;
      }
      picker.idx = 0;
      ++picker.stage;
      [[fallthrough]];

    case Stages::GenQuiets:
      if (skip_quiets) {
        picker.idx = 0;
        picker.stage = Stages::BadCaptures;
        return picker.idx < picker.bad_captures.len
                   ? picker.bad_captures.moves[picker.idx++]
                   : MoveNone;
      }
      picker.quiets.len = static_cast<uint16_t>(movegen(
          pos, picker.quiets.moves.data(), picker.checkers, Generate::GenQuiets));
      score_quiet_list(picker, pos, ti, ext_ctx, ext_king_zone);
      ++picker.stage;
      [[fallthrough]];

    case Stages::Quiets:
      while (!skip_quiets && picker.idx < picker.quiets.len) {
        const Action candidate = get_next_move(
            picker.quiets.moves.data(), picker.quiets.scores.data(),
            picker.idx++, picker.quiets.len);
        if (candidate != tt_move) return candidate;
      }
      picker.idx = 0;
      ++picker.stage;
      [[fallthrough]];

    case Stages::BadCaptures:
      return picker.idx < picker.bad_captures.len
                 ? picker.bad_captures.moves[picker.idx++]
                 : MoveNone;

    default:
      return MoveNone;
  }
}
