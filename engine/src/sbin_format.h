#pragma once

#include "bitboard.h"

#include <bit>
#include <cstdint>

// Training dataset: one header, then the records, all little endian.
struct SbinHeader {
  char magic[16] = "STALLION_SBIN64";
  uint64_t version = 3;
  uint64_t record_size = 96;
};

struct PackedPosition {
  uint64_t occupied;
  uint8_t pieces[32];  // two piece codes per byte in square order
  int64_t eval;        // from White's point of view
  int64_t wdl;         // training label, 0..65535 for White
  int64_t flags;       // bit 0 Black to move, bits 1-4 castling rights KQkq
  int64_t halfmove;
  int64_t fullmove;
  int64_t ep_file;     // 1..8, 0 without an en passant square
  int64_t stored_wdl;  // original label, kept for other blends
};

static_assert(std::endian::native == std::endian::little);
static_assert(sizeof(SbinHeader) == 32);
static_assert(sizeof(PackedPosition) == SbinHeader{}.record_size);

// Record of a position without Chess960 castling; eval and the labels stay zero.
inline PackedPosition pack_position(const Position &pos) noexcept {
  PackedPosition record{};
  record.occupied = pos.colors_bb[0] | pos.colors_bb[1];
  int index = 0;
  for (uint64_t rest = record.occupied; rest; ++index) {
    record.pieces[index / 2] |= static_cast<uint8_t>(pos.board[pop_lsb(rest)] << (index % 2 * 4));
  }
  record.flags = pos.color;
  for (const int color : {Colors::White, Colors::Black}) {
    if (pos.castling_squares[color][Sides::Kingside] != SquareNone) record.flags |= 2 << (color * 2);
    if (pos.castling_squares[color][Sides::Queenside] != SquareNone) record.flags |= 4 << (color * 2);
  }
  record.halfmove = pos.halfmoves;
  record.fullmove = pos.fullmove;
  record.ep_file = pos.ep_square == SquareNone ? 0 : get_file(pos.ep_square) + 1;
  return record;
}
