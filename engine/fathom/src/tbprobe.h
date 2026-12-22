#ifndef TBPROBE_H
#define TBPROBE_H

#include <stdint.h>

#define TB_MAX_MOVES                (192+1)
#define TB_MAX_CAPTURES             64

#define TB_LOSS                     0
#define TB_BLESSED_LOSS             1
#define TB_DRAW                     2
#define TB_CURSED_WIN               3
#define TB_WIN                      4

#define TB_PROMOTES_NONE            0
#define TB_PROMOTES_QUEEN           1
#define TB_PROMOTES_ROOK            2
#define TB_PROMOTES_BISHOP          3
#define TB_PROMOTES_KNIGHT          4

#define TB_RESULT_FAILED            0xFFFFFFFF

typedef uint16_t TbMove;

#define TB_MOVE_FROM(move)          (((move) >> 6) & 0x3F)
#define TB_MOVE_TO(move)            ((move) & 0x3F)
#define TB_MOVE_PROMOTES(move)      (((move) >> 12) & 0x7)

struct TbRootMove {
  TbMove move;
  int32_t tbRank;
};

struct TbRootMoves {
  unsigned size;
  struct TbRootMove moves[TB_MAX_MOVES];
};

// Piece count of the largest table found by tb_init; 0 when none is loaded.
extern unsigned TB_LARGEST;

// Replaces the loaded tables with those found in path, a list of directories
// separated by ':' (';' on Windows). A damaged table ends the process.
void tb_init(const char *path);

void tb_free(void);

// The probes know nothing about castling: never call them for a position
// that still has castling rights.

// Thread safe. Returns TB_LOSS..TB_WIN for the side to move, assuming the
// fifty-move counter is 0, or TB_RESULT_FAILED.
unsigned tb_probe_wdl(
    uint64_t white,
    uint64_t black,
    uint64_t kings,
    uint64_t queens,
    uint64_t rooks,
    uint64_t bishops,
    uint64_t knights,
    uint64_t pawns,
    unsigned ep,
    bool turn);

// Rank every legal root move by distance to zeroing. Returns 0 on failure.
int tb_probe_root_dtz(
    uint64_t white,
    uint64_t black,
    uint64_t kings,
    uint64_t queens,
    uint64_t rooks,
    uint64_t bishops,
    uint64_t knights,
    uint64_t pawns,
    unsigned rule50,
    unsigned ep,
    bool turn,
    bool hasRepeated,
    struct TbRootMoves *results);

// Rank every legal root move by win/draw/loss only. Returns 0 on failure.
int tb_probe_root_wdl(
    uint64_t white,
    uint64_t black,
    uint64_t kings,
    uint64_t queens,
    uint64_t rooks,
    uint64_t bishops,
    uint64_t knights,
    uint64_t pawns,
    unsigned rule50,
    unsigned ep,
    bool turn,
    bool useRule50,
    struct TbRootMoves *results);

#endif
