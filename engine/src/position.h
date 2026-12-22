#pragma once

#include "bitboard.h"
#include "utils.h"

#include <algorithm>
#include <cctype>
#include <sstream>
#include <string>
#include <string_view>

inline constexpr const char *StartFen =
    "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1";

namespace detail_pos {

inline void revoke_castle_wing(Position &pos, int side_color, int wing,
                               uint64_t &hash_acc) noexcept {
  const int rook_sq = pos.castling_squares[side_color][wing];
  if (rook_sq == SquareNone) return;
  hash_acc ^= castling_key(side_color, wing, rook_sq);
  pos.castling_squares[side_color][wing] = SquareNone;
}

inline bool apply_fen_castling(Position &parsed, const std::string &rights) noexcept {
  if (rights == "-") return true;

  for (unsigned char raw_ch : rights) {
    const int stm = std::islower(raw_ch) ? Colors::Black : Colors::White;
    const char token = static_cast<char>(std::tolower(raw_ch));
    const int king_sq = get_king_pos(parsed, stm);
    const int back_rank_base = 56 * stm;
    if (get_rank(king_sq) != 7 * stm) return false;

    int rook_sq = SquareNone;
    if (token >= 'a' && token <= 'h') {
      if (!settings.chess960) return false;
      rook_sq = back_rank_base + (token - 'a');
    } else if (token == 'k' || token == 'q') {
      if (!settings.chess960) {
        if (king_sq != back_rank_base + 4) return false;
        rook_sq = back_rank_base + (token == 'k' ? 7 : 0);
      } else {
        for (int sq = back_rank_base; sq < back_rank_base + 8; ++sq) {
          if (parsed.board[sq] != Pieces::WRook + stm) continue;
          if (token == 'k' && sq > king_sq) rook_sq = sq;
          if (token == 'q' && sq < king_sq && rook_sq == SquareNone) rook_sq = sq;
        }
      }
    } else {
      return false;
    }

    if (rook_sq == SquareNone || parsed.board[rook_sq] != Pieces::WRook + stm) return false;

    const int wing = (rook_sq > king_sq) ? Sides::Kingside : Sides::Queenside;
    if (parsed.castling_squares[stm][wing] != SquareNone) return false;
    parsed.castling_squares[stm][wing] = rook_sq;
  }

  return true;
}

inline void execute_null_move(Position &pos) noexcept {
  if (pos.halfmoves < UINT16_MAX) ++pos.halfmoves;
  pos.zobrist_key ^= ep_key(pos);
  pos.ep_square = SquareNone;
  pos.color ^= 1;
  pos.zobrist_key ^= zobrist_keys[side_index];
}

inline void execute_castle_move(Position &pos, int stm, int king_from,
                                int rook_from) noexcept {
  const int wing = (rook_from > king_from) ? Sides::Kingside : Sides::Queenside;
  const int king_dest = 56 * stm + 2 + 4 * wing;
  const int rook_dest = 56 * stm + 3 + 2 * wing;
  const uint64_t cleared_pair = (1ULL << king_from) | (1ULL << rook_from);

  pos.board[king_from] = Pieces::Blank;
  pos.board[rook_from] = Pieces::Blank;
  pos.board[king_dest] = Pieces::WKing + stm;
  pos.board[rook_dest] = Pieces::WRook + stm;

  pos.colors_bb[stm] =
      (pos.colors_bb[stm] & ~cleared_pair) | (1ULL << king_dest) | (1ULL << rook_dest);
  pos.pieces_bb[PieceTypes::King] =
      (pos.pieces_bb[PieceTypes::King] & ~(1ULL << king_from)) | (1ULL << king_dest);
  pos.pieces_bb[PieceTypes::Rook] =
      (pos.pieces_bb[PieceTypes::Rook] & ~(1ULL << rook_from)) | (1ULL << rook_dest);

  pos.castling_squares[stm].fill(SquareNone);
  pos.ep_square = SquareNone;
  pos.color ^= 1;
  calculate(pos);
}

}  // namespace detail_pos

inline std::string internal_to_uci(Move move) {
  if (move == MoveNone) return "0000";

  const int src = extract_from(move);
  int dst = extract_to(move);

  const int kind = extract_type(move);
  if (kind == MoveTypes::Castling && !settings.chess960) {
    dst += (get_file(dst) == 0) ? 2 : -1;
  }

  std::string text;
  text.reserve(5);
  text.push_back(static_cast<char>('a' + get_file(src)));
  text.push_back(static_cast<char>('1' + get_rank(src)));
  text.push_back(static_cast<char>('a' + get_file(dst)));
  text.push_back(static_cast<char>('1' + get_rank(dst)));

  if (kind == MoveTypes::Promotion) {
    text.push_back("nbrq"[extract_promo(move)]);
  }
  return text;
}

inline void print_board(const Position &pos) {
  constexpr std::string_view kSep = "+---+---+---+---+---+---+---+---+\n";

  std::string buf;
  buf.reserve(512);
  for (int row = 7; row >= 0; --row) {
    buf += kSep;
    for (int col = 0; col < 8; ++col) {
      buf += "| ";
      buf.push_back(Pieces::Letters[pos.board[row * 8 + col]]);
      buf.push_back(' ');
    }
    buf += "|\n";
  }
  buf += kSep;
  uci_printf("%s\n", buf.c_str());
}

inline uint64_t attacks_square(const Position &pos, int sq, int color) noexcept {
  return attackers_to(pos, sq, color, pos.colors_bb[0] | pos.colors_bb[1]);
}

inline uint64_t attacks_square(const Position &pos, int sq, int color,
                               uint64_t occ) noexcept {
  return attackers_to(pos, sq, color, occ) & occ;
}

// Pieces that give check to the side to move.
inline uint64_t get_checkers(const Position &pos) noexcept {
  return attacks_square(pos, get_king_pos(pos, pos.color), pos.color ^ 1);
}

// Whether the pieces could stand like this in a game: one king each, no pawn on the
// first or last rank, the side that just moved not in check, and a pawn that just
// passed the en passant square.
inline bool is_plausible(const Position &pos) noexcept {
  for (const uint64_t side : pos.colors_bb) {
    if (pop_count(side & pos.pieces_bb[PieceTypes::King]) != 1) return false;
  }
  if (pos.pieces_bb[PieceTypes::Pawn] & (Ranks[0] | Ranks[7])) return false;
  if (attacks_square(pos, get_king_pos(pos, pos.color ^ 1), pos.color)) return false;
  if (pos.ep_square == SquareNone) return true;

  const int victim_sq = ep_victim_square(pos, pos.ep_square);
  const int push_origin = 2 * pos.ep_square - victim_sq;
  return !pos.board[pos.ep_square] && !pos.board[push_origin] &&
         pos.board[victim_sq] == Pieces::WPawn + (pos.color ^ 1);
}

// Leaves the position unchanged and returns false if the FEN is not valid.
inline bool set_board(Position &position, const std::string &fen_str) {
  std::istringstream parser(fen_str);
  std::string placement, turn_str, castle_str, ep_str;
  std::string half_str = "0", full_str = "1", trailing;
  if (!(parser >> placement >> turn_str >> castle_str >> ep_str)) return false;
  if (parser >> half_str) {
    if (!(parser >> full_str) || (parser >> trailing)) return false;
  }

  Position parsed{};
  parsed.ep_square = SquareNone;
  for (auto &row : parsed.castling_squares) row.fill(SquareNone);

  int rank = 7;
  int file = 0;
  for (char ch : placement) {
    if (ch == '/') {
      if (file != 8 || rank == 0) return false;
      --rank;
      file = 0;
      continue;
    }
    if (ch >= '1' && ch <= '8') {
      file += ch - '0';
      if (file > 8) return false;
      continue;
    }

    const size_t pc = Pieces::Letters.find(ch);
    if (pc == std::string_view::npos || file >= 8) return false;

    const int sq = rank * 8 + file++;
    parsed.board[sq] = static_cast<uint8_t>(pc);
    parsed.colors_bb[get_color(pc)] |= 1ULL << sq;
    parsed.pieces_bb[get_piece_type(pc)] |= 1ULL << sq;
  }

  if (rank != 0 || file != 8 || (turn_str != "w" && turn_str != "b")) return false;
  parsed.color = (turn_str == "b") ? Colors::Black : Colors::White;

  if (ep_str != "-") {
    if (ep_str.size() != 2 || ep_str[0] < 'a' || ep_str[0] > 'h' ||
        ep_str[1] != (parsed.color ? '3' : '6')) {
      return false;
    }
    parsed.ep_square = (ep_str[1] - '1') * 8 + (ep_str[0] - 'a');
  }
  if (!is_plausible(parsed) || !detail_pos::apply_fen_castling(parsed, castle_str)) return false;

  uint64_t half_val = 0;
  if (!parse_int(half_str, half_val) || !parse_int(full_str, parsed.fullmove) ||
      parsed.fullmove == 0) {
    return false;
  }
  parsed.halfmoves = static_cast<uint16_t>(std::min<uint64_t>(half_val, UINT16_MAX));
  calculate(parsed);

  position = parsed;
  return true;
}

inline std::string export_fen(const Position &pos) {
  std::string out;
  out.reserve(80);

  for (int row = 7; row >= 0; --row) {
    int blanks = 0;
    for (int col = 0; col < 8; ++col) {
      const int pc = pos.board[row * 8 + col];
      if (!pc) {
        ++blanks;
        continue;
      }
      if (blanks) {
        out.push_back(static_cast<char>('0' + blanks));
        blanks = 0;
      }
      out.push_back(Pieces::Letters[pc]);
    }
    if (blanks) out.push_back(static_cast<char>('0' + blanks));
    if (row) out.push_back('/');
  }

  out += pos.color ? " b " : " w ";

  std::string castle_text;
  for (int side = 0; side < 2; ++side) {
    for (int wing : {Sides::Kingside, Sides::Queenside}) {
      const int rook_sq = pos.castling_squares[side][wing];
      if (rook_sq == SquareNone) continue;
      if (settings.chess960) {
        castle_text.push_back(static_cast<char>((side ? 'a' : 'A') + get_file(rook_sq)));
      } else {
        const char ch = (wing == Sides::Kingside) ? 'k' : 'q';
        castle_text.push_back(side ? ch : static_cast<char>(std::toupper(ch)));
      }
    }
  }
  out += castle_text.empty() ? "-" : castle_text;
  out.push_back(' ');

  if (pos.ep_square == SquareNone) {
    out.push_back('-');
  } else {
    out.push_back(static_cast<char>('a' + get_file(pos.ep_square)));
    out.push_back(static_cast<char>('1' + get_rank(pos.ep_square)));
  }

  out += ' ';
  out += std::to_string(pos.halfmoves);
  out += ' ';
  out += std::to_string(pos.fullmove);
  return out;
}

// Captures and all promotions, the moves of the capture stage.
constexpr inline bool is_cap(const Position &pos, Move move) noexcept {
  const int kind = extract_type(move);
  if (kind == MoveTypes::Normal) return pos.board[extract_to(move)] != Pieces::Blank;
  return kind != MoveTypes::Castling;
}

inline bool can_castle(const Position &pos, int king_sq, int rook_sq) noexcept {
  const int stm = pos.color;
  const int wing = (rook_sq > king_sq) ? Sides::Kingside : Sides::Queenside;
  if (pos.board[king_sq] != Pieces::WKing + stm ||
      pos.castling_squares[stm][wing] != rook_sq) {
    return false;
  }

  const int king_dest = 56 * stm + 2 + 4 * wing;
  const int rook_dest = 56 * stm + 3 + 2 * wing;
  const uint64_t occ = pos.colors_bb[0] | pos.colors_bb[1];
  const uint64_t without_pair = occ & ~(1ULL << king_sq) & ~(1ULL << rook_sq);

  if (without_pair & (BetweenBBs[king_sq][king_dest] | BetweenBBs[rook_sq][rook_dest])) {
    return false;
  }
  if (attacks_square(pos, king_sq, stm ^ 1)) return false;

  if (king_sq != king_dest) {
    const int delta = (king_dest > king_sq) ? 1 : -1;
    const uint64_t no_king = occ & ~(1ULL << king_sq);
    for (int sq = king_sq + delta; sq != king_dest; sq += delta) {
      if (attacks_square(pos, sq, stm ^ 1, no_king)) return false;
    }
  }

  return !attacks_square(pos, king_dest, stm ^ 1, without_pair | (1ULL << rook_dest));
}

inline void make_move(Position &pos, Move move) noexcept {
  if (move == MoveNone) {
    detail_pos::execute_null_move(pos);
    return;
  }

  const int src = extract_from(move);
  const int dst = extract_to(move);
  const int moved_pc = pos.board[src];
  const int stm = pos.color;
  const int kind = extract_type(move);
  const int moved_type = get_piece_type(moved_pc);

  assert(moved_pc != Pieces::Blank && get_color(moved_pc) == stm);
  assert(kind == MoveTypes::Castling ||
         (src != dst && (!pos.board[dst] || get_color(pos.board[dst]) != stm) &&
          pos.board[dst] != Pieces::WKing + (stm ^ 1)));
  assert(kind != MoveTypes::Castling || can_castle(pos, src, dst));
  assert(kind != MoveTypes::Promotion ||
         (moved_type == PieceTypes::Pawn && get_rank(dst) == (stm ? 0 : 7)));
  assert(moved_type != PieceTypes::Pawn || kind == MoveTypes::Promotion ||
         get_rank(dst) != (stm ? 0 : 7));
  assert(kind != MoveTypes::EnPassant ||
         (dst == pos.ep_square && pos.board[dst] == Pieces::Blank &&
          pos.board[ep_victim_square(pos, dst)] == Pieces::WPawn + (stm ^ 1)));

  if (pos.halfmoves < UINT16_MAX) ++pos.halfmoves;
  if (stm && pos.fullmove < UINT32_MAX) ++pos.fullmove;

  if (kind == MoveTypes::Castling) {
    detail_pos::execute_castle_move(pos, stm, src, dst);
    return;
  }

  uint64_t next_hash = pos.zobrist_key ^ ep_key(pos);
  const int opp = stm ^ 1;

  const int captured_sq = kind == MoveTypes::EnPassant ? ep_victim_square(pos, dst) : dst;
  const int captured_pc = pos.board[captured_sq];
  if (captured_pc != Pieces::Blank) {
    pos.halfmoves = 0;
    pos.board[captured_sq] = Pieces::Blank;
    const uint64_t cap_zob = piece_key(captured_pc, captured_sq);
    next_hash ^= cap_zob;
    toggle_correction_keys(pos, captured_pc, cap_zob);
  }

  int next_ep = SquareNone;
  int placed_pc = moved_pc;
  if (moved_type == PieceTypes::Pawn) {
    pos.halfmoves = 0;
    if (kind == MoveTypes::Promotion) {
      placed_pc = PromoPieceTypes[extract_promo(move)] * 2 + stm;
    } else if (dst == src + Directions::North * 2 ||
               dst == src + Directions::South * 2) {
      next_ep = (dst + src) >> 1;
    }
  } else if (moved_type == PieceTypes::King) {
    detail_pos::revoke_castle_wing(pos, stm, Sides::Queenside, next_hash);
    detail_pos::revoke_castle_wing(pos, stm, Sides::Kingside, next_hash);
  }

  pos.board[src] = Pieces::Blank;
  pos.board[dst] = placed_pc;

  // A rook that leaves its square or is captured there ends that castling right.
  for (const int wing : {Sides::Queenside, Sides::Kingside}) {
    if (src == pos.castling_squares[stm][wing]) {
      detail_pos::revoke_castle_wing(pos, stm, wing, next_hash);
    }
    if (dst == pos.castling_squares[opp][wing]) {
      detail_pos::revoke_castle_wing(pos, opp, wing, next_hash);
    }
  }

  const uint64_t src_zob = piece_key(moved_pc, src);
  const uint64_t dst_zob = piece_key(placed_pc, dst);
  next_hash ^= src_zob ^ dst_zob ^ zobrist_keys[side_index];
  toggle_correction_keys(pos, moved_pc, src_zob);
  toggle_correction_keys(pos, placed_pc, dst_zob);

  pos.colors_bb[stm] ^= (1ULL << src) | (1ULL << dst);
  pos.pieces_bb[moved_type] ^= 1ULL << src;
  pos.pieces_bb[get_piece_type(placed_pc)] ^= 1ULL << dst;
  if (captured_pc != Pieces::Blank) {
    pos.colors_bb[opp] ^= 1ULL << captured_sq;
    pos.pieces_bb[get_piece_type(captured_pc)] ^= 1ULL << captured_sq;
  }

  pos.color = opp;
  pos.ep_square = next_ep;
  pos.zobrist_key = next_hash ^ ep_key(pos);

  __builtin_prefetch(&TT.bucket(pos.zobrist_key), 0, 1);
}

// Appends a position and the move played in it to the game history.
inline void record_move(const Position &pos, ThreadInfo &ti, Move move) noexcept {
  StateRecord &rec = ti.game_hist[ti.game_ply++];
  rec.position_key = pos.zobrist_key;
  rec.played_move = move;
  rec.piece_moved = move == MoveNone ? Pieces::Blank : pos.board[extract_from(move)];
}

// The move played some plies ago, or nullptr if there was none or a null move.
inline const StateRecord *played_before(const ThreadInfo &ti, int plies) noexcept {
  if (ti.game_ply < plies) return nullptr;
  const StateRecord &rec = ti.game_hist[ti.game_ply - plies];
  return rec.played_move != MoveNone ? &rec : nullptr;
}

// Plays a game move. Long games drop their older half, so that a search always
// finds room for MaxSearchPly more records.
inline void record_and_make_move(Position &pos, ThreadInfo &ti,
                                 Move move) noexcept {
  if (ti.game_ply >= MaxGameLen - MaxSearchPly - 2) {
    std::move(ti.game_hist.begin() + MaxGameLen / 2, ti.game_hist.end(),
              ti.game_hist.begin());
    ti.game_ply -= MaxGameLen / 2;
  }
  record_move(pos, ti, move);
  make_move(pos, move);
}

// Whether a stored move could have come from movegen() in this position.
inline bool is_pseudo_legal(const Position &pos, Move move,
                            uint64_t checkers) noexcept {
  if (move == MoveNone) return false;
  const int src = extract_from(move);
  const int dst = extract_to(move);

  const int stm = pos.color;
  const int kind = extract_type(move);
  const uint64_t own_occ = pos.colors_bb[stm];
  if (kind != MoveTypes::Castling && ((1ULL << dst) & own_occ)) return false;

  const int pc = pos.board[src];
  if (pc == Pieces::Blank || get_color(pc) != stm) return false;
  const int ptype = get_piece_type(pc);

  // Double check permits only a non-castling king step.
  if (checkers & (checkers - 1)) {
    return kind == MoveTypes::Normal && ptype == PieceTypes::King &&
           (get_king_attacks(src) & (1ULL << dst));
  }

  if (kind == MoveTypes::Castling) return !checkers && can_castle(pos, src, dst);

  if (kind == MoveTypes::EnPassant) {
    return dst == pos.ep_square && (ep_takers(pos) & (1ULL << src));
  }

  if (kind == MoveTypes::Promotion &&
      (ptype != PieceTypes::Pawn || get_rank(dst) != (stm ? 0 : 7))) {
    return false;
  }

  if (ptype == PieceTypes::King) return (get_king_attacks(src) & (1ULL << dst)) != 0;

  if (checkers && !(BetweenBBs[get_king_pos(pos, stm)][get_lsb(checkers)] & (1ULL << dst))) {
    return false;
  }

  const uint64_t occ = pos.colors_bb[0] | pos.colors_bb[1];
  if (ptype == PieceTypes::Pawn) {
    const int push_dir = (stm == Colors::White) ? Directions::North : Directions::South;
    const uint64_t third_rank = (stm == Colors::White) ? Ranks[2] : Ranks[5];
    const uint64_t empty = ~occ;

    const uint64_t step1 = shift_pawns(1ULL << src, push_dir) & empty;
    const uint64_t step2 = shift_pawns(step1 & third_rank, push_dir) & empty;
    const uint64_t caps = get_pawn_attacks(stm, src) & pos.colors_bb[stm ^ 1];
    uint64_t reach = step1 | step2 | caps;
    if (kind != MoveTypes::Promotion) reach &= ~(Ranks[0] | Ranks[7]);
    return ((reach >> dst) & 1ULL) != 0;
  }

  uint64_t atk = 0;
  switch (ptype) {
    case PieceTypes::Knight:
      atk = get_knight_attacks(src);
      break;
    case PieceTypes::Bishop:
      atk = get_bishop_attacks(src, occ);
      break;
    case PieceTypes::Rook:
      atk = get_rook_attacks(src, occ);
      break;
    case PieceTypes::Queen:
      atk = get_bishop_attacks(src, occ) | get_rook_attacks(src, occ);
      break;
    default:
      break;
  }
  return (atk & (1ULL << dst)) != 0;
}

// Whether a pseudo-legal move leaves the own king safe. Castling is only ever
// generated or accepted when it is legal.
inline bool is_legal(const Position &pos, Move move, uint64_t checkers) noexcept {
  const int kind = extract_type(move);
  if (kind == MoveTypes::Castling) return true;

  const int src = extract_from(move);
  const int dst = extract_to(move);
  const int stm = pos.color;
  const bool king_moves = pos.board[src] == Pieces::WKing + stm;
  const int king_sq = king_moves ? dst : get_king_pos(pos, stm);

  if (!checkers && !king_moves && kind != MoveTypes::EnPassant &&
      !((BishopAttacks[king_sq][0] | RookAttacks[king_sq][0]) & (1ULL << src))) {
    return true;
  }

  uint64_t occ = ((pos.colors_bb[0] | pos.colors_bb[1]) & ~(1ULL << src)) | (1ULL << dst);
  if (kind == MoveTypes::EnPassant) occ ^= 1ULL << ep_victim_square(pos, dst);
  return !(attacks_square(pos, king_sq, stm ^ 1, occ) & ~(1ULL << dst));
}
