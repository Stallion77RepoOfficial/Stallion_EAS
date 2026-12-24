#pragma once
#include "bitboard.h"
#include "defs.h"
#include <algorithm>
#include <array>
#include <bit>
#include <cassert>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <memory>

#if defined(__aarch64__)
#include <arm_neon.h>
#define STALLION_SIMD_NEON 1
#elif defined(__AVX2__)
#include <immintrin.h>
#define STALLION_SIMD_AVX2 1
#elif defined(__SSE2__)
#include <emmintrin.h>
#define STALLION_SIMD_SSE2 1
#endif

static_assert(std::endian::native == std::endian::little,
              "The network file is copied into memory as native little-endian integers");

// Input layout: king bucket, piece code, square.
constexpr size_t KING_BUCKETS = 32;
constexpr size_t FEATURES_PER_PIECE = 64;
constexpr size_t FEATURES_PER_COLOR = 6 * FEATURES_PER_PIECE;
constexpr size_t FEATURES_PER_KING_BUCKET = 2 * FEATURES_PER_COLOR;
constexpr size_t INPUT_SIZE = KING_BUCKETS * FEATURES_PER_KING_BUCKET;
// One active piece feature per occupied board square.
constexpr int FEATURE_SLOTS = 64;
constexpr size_t LAYER1_SIZE = 4096;
constexpr size_t OUTPUT_BUCKETS = 16;
constexpr size_t DEEP_SLICE = 256;
constexpr size_t L2_INPUT_SIZE = DEEP_SLICE * 2;
constexpr size_t L2_SIZE = 16;
constexpr size_t L3_SIZE = 32;
static_assert(LAYER1_SIZE % 64 == 0);
static_assert(DEEP_SLICE % 32 == 0 && DEEP_SLICE <= LAYER1_SIZE);

constexpr int16_t KingBucketTable[64] = {
     0,  1,  2,  3,  3,  2,  1,  0,
     4,  5,  6,  7,  7,  6,  5,  4,
     8,  9, 10, 11, 11, 10,  9,  8,
    12, 13, 14, 15, 15, 14, 13, 12,
    16, 17, 18, 19, 19, 18, 17, 16,
    20, 21, 22, 23, 23, 22, 21, 20,
    24, 25, 26, 27, 27, 26, 25, 24,
    28, 29, 30, 31, 31, 30, 29, 28
};

constexpr int16_t SCRELU_MIN = 0;
constexpr int16_t SCRELU_MAX = 255;

constexpr int16_t SCALE = 400;

constexpr int16_t QA = 255;
constexpr int16_t QB = 64;
constexpr int16_t QAB = QA * QB;
// screlu_side multiplies activation (up to QA) by weight in int16.
constexpr int16_t OUTPUT_WEIGHT_MAX = 128;
static_assert(QA * OUTPUT_WEIGHT_MAX <= INT16_MAX);

struct alignas(64) NNUE_Params {
  std::array<int16_t, INPUT_SIZE * LAYER1_SIZE> feature_v;
  std::array<int16_t, LAYER1_SIZE> feature_bias;
  std::array<std::array<int16_t, LAYER1_SIZE * 2>, OUTPUT_BUCKETS> output_v;
  std::array<int16_t, OUTPUT_BUCKETS> output_bias;
  bool has_deep_head = false;
  alignas(64) std::array<std::array<std::array<std::array<int8_t, 4>, L2_SIZE>, L2_INPUT_SIZE / 4>, OUTPUT_BUCKETS> l2_w{};
  alignas(64) std::array<std::array<int32_t, L2_SIZE>, OUTPUT_BUCKETS> l2_b{};
  alignas(64) std::array<std::array<std::array<int8_t, L2_SIZE>, L3_SIZE>, OUTPUT_BUCKETS> l3_w{};
  alignas(64) std::array<std::array<int32_t, L3_SIZE>, OUTPUT_BUCKETS> l3_b{};
  alignas(64) std::array<std::array<int16_t, L3_SIZE>, OUTPUT_BUCKETS> l4_w{};
};

inline std::unique_ptr<const NNUE_Params> g_nnue;

extern "C" {
extern const unsigned char stallion_nnue[];
extern const unsigned char stallion_nnue_end[];
}

inline std::unique_ptr<NNUE_Params> read_nnue_embedded() {
  constexpr size_t base_words = INPUT_SIZE * LAYER1_SIZE + LAYER1_SIZE + OUTPUT_BUCKETS * LAYER1_SIZE * 2 + OUTPUT_BUCKETS;
  constexpr size_t header_v1 = 32;
  constexpr size_t payload_v1 = header_v1 + base_words * sizeof(int16_t);
  constexpr size_t padded_v1 = (payload_v1 + 63) / 64 * 64;

  static_assert(sizeof(NNUE_Params::l2_w) == OUTPUT_BUCKETS * (L2_INPUT_SIZE / 4) * L2_SIZE * 4);
  static_assert(sizeof(NNUE_Params::l2_b) == OUTPUT_BUCKETS * L2_SIZE * sizeof(int32_t));
  static_assert(sizeof(NNUE_Params::l3_w) == OUTPUT_BUCKETS * L3_SIZE * L2_SIZE);
  static_assert(sizeof(NNUE_Params::l3_b) == OUTPUT_BUCKETS * L3_SIZE * sizeof(int32_t));
  static_assert(sizeof(NNUE_Params::l4_w) == OUTPUT_BUCKETS * L3_SIZE * sizeof(int16_t));

  constexpr size_t header_v2 = 48;
  constexpr size_t deep_bytes =
      sizeof(NNUE_Params::l2_w) + sizeof(NNUE_Params::l2_b) +
      sizeof(NNUE_Params::l3_w) + sizeof(NNUE_Params::l3_b) + sizeof(NNUE_Params::l4_w);
  constexpr size_t payload_v2 = header_v2 + base_words * sizeof(int16_t) + deep_bytes;
  constexpr size_t padded_v2 = (payload_v2 + 63) / 64 * 64;

  const unsigned char *const data = stallion_nnue;
  const size_t length = static_cast<size_t>(stallion_nnue_end - stallion_nnue);
  constexpr unsigned char magic_v1[8] = {'S','T','L','N','N','1','6',0};
  constexpr unsigned char magic_v2[8] = {'S','T','L','N','N','2',0,0};
  const bool is_v1 = (length == payload_v1 || length == padded_v1) && !std::memcmp(data, magic_v1, 8);
  const bool is_v2 = (length == payload_v2 || length == padded_v2) && !std::memcmp(data, magic_v2, 8);
  if (!is_v1 && !is_v2) return nullptr;

  size_t offset = 8;
  auto dimension = [&]() {
    uint64_t value = 0;
    for (size_t byte = 0; byte < 8; ++byte) value |= uint64_t(data[offset++]) << (8 * byte);
    return value;
  };
  if (dimension() != INPUT_SIZE || dimension() != LAYER1_SIZE || dimension() != OUTPUT_BUCKETS) return nullptr;
  if (is_v2 && (dimension() != L2_SIZE || dimension() != L3_SIZE)) return nullptr;

  auto net = std::make_unique<NNUE_Params>();
  net->has_deep_head = is_v2;
  auto copy_section = [&](auto &section) noexcept {
    std::memcpy(section.data(), data + offset, sizeof(section));
    offset += sizeof(section);
  };
  copy_section(net->feature_v);
  copy_section(net->feature_bias);
  copy_section(net->output_v);
  copy_section(net->output_bias);
  if (is_v2) {
    copy_section(net->l2_w);
    copy_section(net->l2_b);
    copy_section(net->l3_w);
    copy_section(net->l3_b);
    copy_section(net->l4_w);
  }
  return net;
}

// Prove representation safety for these coefficients, including all 64 squares
// and add-before-subtract incremental updates. No coefficient is clipped.
inline bool nnue_arithmetic_fits(const NNUE_Params &net) noexcept {
  for (size_t bucket = 0; bucket < KING_BUCKETS; ++bucket) {
    for (size_t neuron = 0; neuron < LAYER1_SIZE; ++neuron) {
      int32_t low = 0, high = 0;
      for (size_t square = 0; square < 64; ++square) {
        int32_t smallest = 0, largest = 0;
        for (size_t piece = 0; piece < 12; ++piece) {
          const int32_t v = net.feature_v[(bucket * 768 + piece * 64 + square) * LAYER1_SIZE + neuron];
          smallest = std::min(smallest, v);
          largest = std::max(largest, v);
        }
        low += smallest;
        high += largest;
      }
      const int32_t bias = net.feature_bias[neuron];
      if (2 * low + bias < INT16_MIN || 2 * high + bias > INT16_MAX) return false;
    }
  }
  if (net.has_deep_head) {
    for (size_t bucket = 0; bucket < OUTPUT_BUCKETS; ++bucket) {
      for (const auto &chunk : net.l2_w[bucket]) {
        for (const auto &row : chunk) {
          for (const int8_t w : row) {
            if (w < -127 || w > 127) return false;
          }
        }
      }
      for (const int32_t b : net.l2_b[bucket]) {
        if (b < -1000000000 || b > 1000000000) return false;
      }
      for (const auto &row : net.l3_w[bucket]) {
        for (const int8_t w : row) {
          if (w < -127 || w > 127) return false;
        }
      }
      for (const int32_t b : net.l3_b[bucket]) {
        if (b < -1000000000 || b > 1000000000) return false;
      }
    }
  }
  for (size_t bucket = 0; bucket < OUTPUT_BUCKETS; ++bucket) {
    int64_t low = 0, high = 0;
    for (const int16_t weight : net.output_v[bucket]) {
      if (weight < -OUTPUT_WEIGHT_MAX || weight > OUTPUT_WEIGHT_MAX) return false;
      low += std::min<int64_t>(weight, 0) * 65025;
      high += std::max<int64_t>(weight, 0) * 65025;
    }
    int64_t deep_low = 0, deep_high = 0;
    if (net.has_deep_head) {
      for (const int16_t w : net.l4_w[bucket]) {
        deep_low += std::min<int64_t>(w, 0) * 127;
        deep_high += std::max<int64_t>(w, 0) * 127;
      }
    }
    if (low < INT32_MIN || high > INT32_MAX ||
        low / QA + net.output_bias[bucket] + deep_low < INT32_MIN ||
        high / QA + net.output_bias[bucket] + deep_high > INT32_MAX ||
        (low / QA + net.output_bias[bucket] + deep_low) * SCALE < INT32_MIN ||
        (high / QA + net.output_bias[bucket] + deep_high) * SCALE > INT32_MAX) return false;
  }
  return true;
}

inline bool load_embedded_nnue() {
  auto net = read_nnue_embedded();
  if (!net || !nnue_arithmetic_fits(*net)) return false;
  g_nnue = std::move(net);
  return true;
}

constexpr inline std::pair<size_t, size_t> feature_indices(int16_t piece, int16_t sq, size_t w_bucket, size_t b_bucket) noexcept {
  assert(piece >= Pieces::WPawn && piece <= Pieces::BKing && sq >= 0 && sq < 64 &&
         w_bucket < KING_BUCKETS && b_bucket < KING_BUCKETS);
  constexpr size_t color_stride = FEATURES_PER_COLOR;
  constexpr size_t piece_stride = FEATURES_PER_PIECE;

  const size_t base = static_cast<size_t>((piece >> 1) - 1);
  const size_t color = static_cast<size_t>(piece & 1);

  const size_t whiteIdx = w_bucket * FEATURES_PER_KING_BUCKET + color * color_stride + base * piece_stride + static_cast<size_t>(sq);
  const size_t blackIdx = b_bucket * FEATURES_PER_KING_BUCKET + (color ^ 1) * color_stride + base * piece_stride + static_cast<size_t>(sq ^ 56);

  return {whiteIdx, blackIdx};
}

constexpr inline size_t output_bucket(int piece_count) noexcept {
  return std::min<size_t>((piece_count - 1) / 2, OUTPUT_BUCKETS - 1);
}

struct alignas(64) Accumulator {
  alignas(64) std::array<int16_t, LAYER1_SIZE> white;
  alignas(64) std::array<int16_t, LAYER1_SIZE> black;
};

constexpr inline int32_t screlu(int16_t x) noexcept {
  const int32_t clipped = std::clamp<int32_t>(x, SCRELU_MIN, SCRELU_MAX);
  return clipped * clipped;
}

namespace detail_nnue {

#if defined(STALLION_SIMD_AVX2)
inline int32_t hsum256_epi32(__m256i v) noexcept {
  const __m128i lo = _mm256_castsi256_si128(v);
  const __m128i hi = _mm256_extracti128_si256(v, 1);
  __m128i s = _mm_add_epi32(lo, hi);
  s = _mm_add_epi32(s, _mm_unpackhi_epi64(s, s));
  s = _mm_add_epi32(s, _mm_shuffle_epi32(s, 1));
  return _mm_cvtsi128_si32(s);
}
#endif

#if defined(STALLION_SIMD_AVX2) || defined(STALLION_SIMD_SSE2)
inline int32_t hsum128_epi32(__m128i s) noexcept {
  s = _mm_add_epi32(s, _mm_unpackhi_epi64(s, s));
  s = _mm_add_epi32(s, _mm_shuffle_epi32(s, 1));
  return _mm_cvtsi128_si32(s);
}
#endif

}  // namespace detail_nnue

struct alignas(64) NnzTable {
  alignas(64) uint16_t indices[256][8]{};
  uint8_t counts[256]{};
};

constexpr NnzTable make_nnz_table() noexcept {
  NnzTable t{};
  for (int mask = 0; mask < 256; ++mask) {
    uint8_t cnt = 0;
    for (int bit = 0; bit < 8; ++bit) {
      if (mask & (1 << bit)) t.indices[mask][cnt++] = static_cast<uint16_t>(bit);
    }
    t.counts[mask] = cnt;
  }
  return t;
}

inline constexpr NnzTable kNnzTable = make_nnz_table();

inline int32_t eval_deep_head(const int16_t *us, const int16_t *them,
                              size_t b) noexcept {
  alignas(64) uint8_t p[L2_INPUT_SIZE];
  constexpr size_t NChunks = L2_INPUT_SIZE / 4;
  [[maybe_unused]] constexpr size_t HalfChunks = DEEP_SLICE / 4;
  static_assert(DEEP_SLICE % 32 == 0 && NChunks % 8 == 0 && L3_SIZE % 8 == 0);
  alignas(64) uint16_t nnz_idx[NChunks + 8];
  size_t nnz_cnt = 0;

#if defined(STALLION_SIMD_NEON)
  const int16x8_t zero16 = vdupq_n_s16(SCRELU_MIN);
  const int16x8_t max255 = vdupq_n_s16(SCRELU_MAX);
  alignas(16) static constexpr uint32_t kBits0[4] = {1, 2, 4, 8};
  alignas(16) static constexpr uint32_t kBits1[4] = {16, 32, 64, 128};
  const uint32x4_t bit0 = vld1q_u32(kBits0);
  const uint32x4_t bit1 = vld1q_u32(kBits1);

  auto compress_and_nnz = [&](const int16_t *src, uint8_t *dst, size_t chunk_base) noexcept {
    auto pack16 = [&](const int16_t *s) noexcept -> uint8x16_t {
      const uint16x8_t a0 = vreinterpretq_u16_s16(
          vminq_s16(vmaxq_s16(vld1q_s16(s + 0), zero16), max255));
      const uint16x8_t a1 = vreinterpretq_u16_s16(
          vminq_s16(vmaxq_s16(vld1q_s16(s + 8), zero16), max255));
      const uint8x8_t r0 = vmovn_u16(vshrq_n_u16(vmulq_u16(a0, a0), 9));
      const uint8x8_t r1 = vmovn_u16(vshrq_n_u16(vmulq_u16(a1, a1), 9));
      return vcombine_u8(r0, r1);
    };
    for (size_t i = 0; i < DEEP_SLICE; i += 32) {
      const uint8x16_t v0 = pack16(src + i);
      const uint8x16_t v1 = pack16(src + i + 16);
      vst1q_u8(dst + i, v0);
      vst1q_u8(dst + i + 16, v1);
      const uint32x4_t u0 = vreinterpretq_u32_u8(v0);
      const uint32x4_t u1 = vreinterpretq_u32_u8(v1);
      const uint32_t mask =
          vaddvq_u32(vorrq_u32(vandq_u32(vtstq_u32(u0, u0), bit0),
                               vandq_u32(vtstq_u32(u1, u1), bit1)));
      const uint16x8_t base = vdupq_n_u16(static_cast<uint16_t>(chunk_base + i / 4));
      vst1q_u16(nnz_idx + nnz_cnt, vaddq_u16(base, vld1q_u16(kNnzTable.indices[mask])));
      nnz_cnt += kNnzTable.counts[mask];
    }
  };
  compress_and_nnz(us, p, 0);
  compress_and_nnz(them, p + DEEP_SLICE, HalfChunks);

  const int8_t *const l2_base = &g_nnue->l2_w[b][0][0][0];
  int32x4_t a0 = vld1q_s32(g_nnue->l2_b[b].data() + 0);
  int32x4_t a1 = vld1q_s32(g_nnue->l2_b[b].data() + 4);
  int32x4_t a2_acc = vld1q_s32(g_nnue->l2_b[b].data() + 8);
  int32x4_t a3_acc = vld1q_s32(g_nnue->l2_b[b].data() + 12);
#if defined(__ARM_FEATURE_DOTPROD)
  int32x4_t b0 = vdupq_n_s32(0), b1 = vdupq_n_s32(0);
  int32x4_t b2 = vdupq_n_s32(0), b3 = vdupq_n_s32(0);
  size_t i = 0;
  for (; i + 1 < nnz_cnt; i += 2) {
    const size_t k0 = nnz_idx[i];
    const size_t k1 = nnz_idx[i + 1];
    uint32_t c0, c1;
    std::memcpy(&c0, p + k0 * 4, 4);
    std::memcpy(&c1, p + k1 * 4, 4);
    const int8x16_t pv0 = vreinterpretq_s8_u32(vdupq_n_u32(c0));
    const int8x16_t pv1 = vreinterpretq_s8_u32(vdupq_n_u32(c1));
    const int8_t *const w0 = l2_base + k0 * (L2_SIZE * 4);
    const int8_t *const w1 = l2_base + k1 * (L2_SIZE * 4);
    a0 = vdotq_s32(a0, pv0, vld1q_s8(w0 + 0));
    a1 = vdotq_s32(a1, pv0, vld1q_s8(w0 + 16));
    a2_acc = vdotq_s32(a2_acc, pv0, vld1q_s8(w0 + 32));
    a3_acc = vdotq_s32(a3_acc, pv0, vld1q_s8(w0 + 48));
    b0 = vdotq_s32(b0, pv1, vld1q_s8(w1 + 0));
    b1 = vdotq_s32(b1, pv1, vld1q_s8(w1 + 16));
    b2 = vdotq_s32(b2, pv1, vld1q_s8(w1 + 32));
    b3 = vdotq_s32(b3, pv1, vld1q_s8(w1 + 48));
  }
  a0 = vaddq_s32(a0, b0);
  a1 = vaddq_s32(a1, b1);
  a2_acc = vaddq_s32(a2_acc, b2);
  a3_acc = vaddq_s32(a3_acc, b3);
  if (i < nnz_cnt) {
    const size_t k = nnz_idx[i];
    uint32_t chunk;
    std::memcpy(&chunk, p + k * 4, 4);
    const int8x16_t pv = vreinterpretq_s8_u32(vdupq_n_u32(chunk));
    const int8_t *const w = l2_base + k * (L2_SIZE * 4);
    a0 = vdotq_s32(a0, pv, vld1q_s8(w + 0));
    a1 = vdotq_s32(a1, pv, vld1q_s8(w + 16));
    a2_acc = vdotq_s32(a2_acc, pv, vld1q_s8(w + 32));
    a3_acc = vdotq_s32(a3_acc, pv, vld1q_s8(w + 48));
  }
#else
  for (size_t i = 0; i < nnz_cnt; ++i) {
    const size_t k = nnz_idx[i];
    uint32_t chunk;
    std::memcpy(&chunk, p + k * 4, 4);
    const uint64_t pdup = uint64_t(chunk) | (uint64_t(chunk) << 32);
    const int8x8_t pv8 = vreinterpret_s8_u64(vdup_n_u64(pdup));
    const int8_t *const w = l2_base + k * (L2_SIZE * 4);
    auto step4 = [&](int32x4_t &acc, const int8_t *wp) noexcept {
      const int32x4_t q0 = vpaddlq_s16(vmull_s8(pv8, vld1_s8(wp + 0)));
      const int32x4_t q1 = vpaddlq_s16(vmull_s8(pv8, vld1_s8(wp + 8)));
      acc = vaddq_s32(acc, vpaddq_s32(q0, q1));
    };
    step4(a0, w + 0);
    step4(a1, w + 16);
    step4(a2_acc, w + 32);
    step4(a3_acc, w + 48);
  }
#endif

  const int32x4_t zero32 = vdupq_n_s32(0);
  const int32x4_t max127 = vdupq_n_s32(127);
  const uint16x8_t q01 = vcombine_u16(
      vqmovun_s32(vminq_s32(vmaxq_s32(vshrq_n_s32(a0, 6), zero32), max127)),
      vqmovun_s32(vminq_s32(vmaxq_s32(vshrq_n_s32(a1, 6), zero32), max127)));
  const uint16x8_t q23 = vcombine_u16(
      vqmovun_s32(vminq_s32(vmaxq_s32(vshrq_n_s32(a2_acc, 6), zero32), max127)),
      vqmovun_s32(vminq_s32(vmaxq_s32(vshrq_n_s32(a3_acc, 6), zero32), max127)));
  const int8x16_t a2v = vreinterpretq_s8_u8(vcombine_u8(vmovn_u16(q01), vmovn_u16(q23)));

  int32x4_t l4_acc0 = vdupq_n_s32(0);
  int32x4_t l4_acc1 = vdupq_n_s32(0);
  auto l3_l4_4 = [&](size_t m, int32x4_t &acc) noexcept {
#if defined(__ARM_FEATURE_DOTPROD)
    const int32x4_t d0 = vdotq_s32(zero32, a2v, vld1q_s8(g_nnue->l3_w[b][m + 0].data()));
    const int32x4_t d1 = vdotq_s32(zero32, a2v, vld1q_s8(g_nnue->l3_w[b][m + 1].data()));
    const int32x4_t d2 = vdotq_s32(zero32, a2v, vld1q_s8(g_nnue->l3_w[b][m + 2].data()));
    const int32x4_t d3 = vdotq_s32(zero32, a2v, vld1q_s8(g_nnue->l3_w[b][m + 3].data()));
#else
    auto row_vec = [&](size_t idx) noexcept -> int32x4_t {
      const int8x16_t w = vld1q_s8(g_nnue->l3_w[b][idx].data());
      const int16x8_t lo = vmull_s8(vget_low_s8(a2v), vget_low_s8(w));
      const int16x8_t hi = vmull_high_s8(a2v, w);
      return vpadalq_s16(vpaddlq_s16(lo), hi);
    };
    const int32x4_t d0 = row_vec(m + 0);
    const int32x4_t d1 = row_vec(m + 1);
    const int32x4_t d2 = row_vec(m + 2);
    const int32x4_t d3 = row_vec(m + 3);
#endif
    const int32x4_t dots = vpaddq_s32(vpaddq_s32(d0, d1), vpaddq_s32(d2, d3));
    const int32x4_t s = vaddq_s32(dots, vld1q_s32(&g_nnue->l3_b[b][m]));
    const int32x4_t r = vminq_s32(vmaxq_s32(vshrq_n_s32(s, 6), zero32), max127);
    const int32x4_t w4 = vmovl_s16(vld1_s16(&g_nnue->l4_w[b][m]));
    acc = vmlaq_s32(acc, r, w4);
  };
  for (size_t m = 0; m < L3_SIZE; m += 8) {
    l3_l4_4(m + 0, l4_acc0);
    l3_l4_4(m + 4, l4_acc1);
  }
  return vaddvq_s32(vaddq_s32(l4_acc0, l4_acc1));

#elif defined(STALLION_SIMD_AVX2)
  const __m256i zero256 = _mm256_setzero_si256();
  const __m256i max255 = _mm256_set1_epi16(SCRELU_MAX);
  auto compress_and_nnz = [&](const int16_t *src, uint8_t *dst, size_t chunk_base) noexcept {
    for (size_t i = 0; i < DEEP_SLICE; i += 32) {
      const __m256i a0 = _mm256_min_epi16(
          _mm256_max_epi16(_mm256_loadu_si256(reinterpret_cast<const __m256i *>(src + i)), zero256),
          max255);
      const __m256i p0 = _mm256_mulhi_epu16(_mm256_slli_epi16(a0, 7), a0);

      const __m256i a1 = _mm256_min_epi16(
          _mm256_max_epi16(_mm256_loadu_si256(reinterpret_cast<const __m256i *>(src + i + 16)), zero256),
          max255);
      const __m256i p1 = _mm256_mulhi_epu16(_mm256_slli_epi16(a1, 7), a1);

      const __m256i packed = _mm256_permute4x64_epi64(_mm256_packus_epi16(p0, p1), 0xD8);
      _mm256_store_si256(reinterpret_cast<__m256i *>(dst + i), packed);

      const __m256i eq = _mm256_cmpeq_epi32(packed, zero256);
      const uint32_t mask =
          static_cast<uint32_t>(_mm256_movemask_ps(_mm256_castsi256_ps(eq))) ^ 0xFFU;
      const __m128i base = _mm_set1_epi16(static_cast<int16_t>(chunk_base + i / 4));
      const __m128i lut = _mm_loadu_si128(reinterpret_cast<const __m128i *>(kNnzTable.indices[mask]));
      _mm_storeu_si128(reinterpret_cast<__m128i *>(nnz_idx + nnz_cnt), _mm_add_epi16(base, lut));
      nnz_cnt += kNnzTable.counts[mask];
    }
  };
  compress_and_nnz(us, p, 0);
  compress_and_nnz(them, p + DEEP_SLICE, HalfChunks);

  const int8_t *const l2_base = &g_nnue->l2_w[b][0][0][0];
  __m256i a0 = _mm256_load_si256(reinterpret_cast<const __m256i *>(g_nnue->l2_b[b].data() + 0));
  __m256i a1 = _mm256_load_si256(reinterpret_cast<const __m256i *>(g_nnue->l2_b[b].data() + 8));
  const __m256i ones = _mm256_set1_epi16(1);
  for (size_t i = 0; i < nnz_cnt; ++i) {
    const size_t k = nnz_idx[i];
    uint32_t chunk;
    std::memcpy(&chunk, p + k * 4, 4);
    const __m256i pv = _mm256_set1_epi32(static_cast<int32_t>(chunk));
    const int8_t *const w = l2_base + k * (L2_SIZE * 4);
    const __m256i m0 = _mm256_maddubs_epi16(
        pv, _mm256_loadu_si256(reinterpret_cast<const __m256i *>(w + 0)));
    const __m256i m1 = _mm256_maddubs_epi16(
        pv, _mm256_loadu_si256(reinterpret_cast<const __m256i *>(w + 32)));
    a0 = _mm256_add_epi32(a0, _mm256_madd_epi16(m0, ones));
    a1 = _mm256_add_epi32(a1, _mm256_madd_epi16(m1, ones));
  }

  const __m256i max127_256 = _mm256_set1_epi32(127);
  const __m256i q0 = _mm256_min_epi32(_mm256_max_epi32(_mm256_srai_epi32(a0, 6), zero256), max127_256);
  const __m256i q1 = _mm256_min_epi32(_mm256_max_epi32(_mm256_srai_epi32(a1, 6), zero256), max127_256);
  const __m128i p01 = _mm_packs_epi32(_mm256_castsi256_si128(q0), _mm256_extracti128_si256(q0, 1));
  const __m128i p23 = _mm_packs_epi32(_mm256_castsi256_si128(q1), _mm256_extracti128_si256(q1, 1));
  const __m128i a2v = _mm_packus_epi16(p01, p23);
  const __m256i a2v256 = _mm256_broadcastsi128_si256(a2v);

  const __m128i zero128 = _mm_setzero_si128();
  const __m128i max127_128 = _mm_set1_epi32(127);
  __m128i l4_acc = _mm_setzero_si128();
  for (size_t m = 0; m < L3_SIZE; m += 4) {
    const __m256i w01 = _mm256_loadu_si256(reinterpret_cast<const __m256i *>(g_nnue->l3_w[b][m].data()));
    const __m256i w23 = _mm256_loadu_si256(reinterpret_cast<const __m256i *>(g_nnue->l3_w[b][m + 2].data()));
    const __m256i d01 = _mm256_madd_epi16(_mm256_maddubs_epi16(a2v256, w01), ones);
    const __m256i d23 = _mm256_madd_epi16(_mm256_maddubs_epi16(a2v256, w23), ones);
    const __m256i h0 = _mm256_hadd_epi32(d01, d23);
    const __m256i h1 = _mm256_hadd_epi32(h0, h0);
    const __m128i dots = _mm_unpacklo_epi32(_mm256_castsi256_si128(h1), _mm256_extracti128_si256(h1, 1));
    const __m128i s = _mm_add_epi32(dots, _mm_loadu_si128(reinterpret_cast<const __m128i *>(&g_nnue->l3_b[b][m])));
    const __m128i r = _mm_min_epi32(_mm_max_epi32(_mm_srai_epi32(s, 6), zero128), max127_128);
    const __m128i w4 = _mm_cvtepi16_epi32(_mm_loadl_epi64(reinterpret_cast<const __m128i *>(&g_nnue->l4_w[b][m])));
    l4_acc = _mm_add_epi32(l4_acc, _mm_mullo_epi32(r, w4));
  }
  return detail_nnue::hsum128_epi32(l4_acc);

#else
  auto compress_half = [&](const int16_t *src, uint8_t *dst) noexcept {
    for (size_t i = 0; i < DEEP_SLICE; ++i) {
      const uint32_t a = static_cast<uint32_t>(std::clamp(src[i], SCRELU_MIN, SCRELU_MAX));
      dst[i] = static_cast<uint8_t>((a * a) >> 9);
    }
  };
  compress_half(us, p);
  compress_half(them, p + DEEP_SLICE);

  alignas(64) int32_t acc2[L2_SIZE];
  std::memcpy(acc2, g_nnue->l2_b[b].data(), sizeof(acc2));
  for (size_t k = 0; k < NChunks; ++k) {
    uint32_t chunk;
    std::memcpy(&chunk, p + k * 4, 4);
    if (chunk) nnz_idx[nnz_cnt++] = static_cast<uint16_t>(k);
  }
  const int8_t *const l2_base = &g_nnue->l2_w[b][0][0][0];
  for (size_t i = 0; i < nnz_cnt; ++i) {
    const size_t k = nnz_idx[i];
    const int32_t p0 = p[k * 4 + 0];
    const int32_t p1 = p[k * 4 + 1];
    const int32_t p2 = p[k * 4 + 2];
    const int32_t p3 = p[k * 4 + 3];
    const int8_t *const w = l2_base + k * (L2_SIZE * 4);
    for (size_t j = 0; j < L2_SIZE; ++j) {
      acc2[j] += p0 * w[j * 4 + 0] + p1 * w[j * 4 + 1] +
                 p2 * w[j * 4 + 2] + p3 * w[j * 4 + 3];
    }
  }

  alignas(16) uint8_t a2[L2_SIZE];
  for (size_t j = 0; j < L2_SIZE; ++j) {
    a2[j] = static_cast<uint8_t>(std::clamp<int32_t>(acc2[j] >> 6, 0, 127));
  }

  alignas(64) uint8_t a3[L3_SIZE];
  for (size_t m = 0; m < L3_SIZE; ++m) {
    int32_t s = g_nnue->l3_b[b][m];
    for (size_t j = 0; j < L2_SIZE; ++j) {
      s += static_cast<int32_t>(a2[j]) * static_cast<int32_t>(g_nnue->l3_w[b][m][j]);
    }
    a3[m] = static_cast<uint8_t>(std::clamp<int32_t>(s >> 6, 0, 127));
  }

  int32_t deep_term = 0;
  for (size_t m = 0; m < L3_SIZE; ++m) {
    deep_term += static_cast<int32_t>(a3[m]) * static_cast<int32_t>(g_nnue->l4_w[b][m]);
  }
  return deep_term;
#endif
}

// Un-scaled SCReLU dot product for one perspective. nnue_arithmetic_fits()
// proves that every product x * w fits int16 and the total sum fits int32.
inline int32_t screlu_side(const int16_t *values,
                               const int16_t *weights) noexcept {
#if defined(STALLION_SIMD_NEON)
  const int16x8_t zero = vdupq_n_s16(SCRELU_MIN);
  const int16x8_t maximum = vdupq_n_s16(SCRELU_MAX);
  int32x4_t a0 = vdupq_n_s32(0), a1 = vdupq_n_s32(0);
  int32x4_t a2 = vdupq_n_s32(0), a3 = vdupq_n_s32(0);
  int32x4_t a4 = vdupq_n_s32(0), a5 = vdupq_n_s32(0);
  int32x4_t a6 = vdupq_n_s32(0), a7 = vdupq_n_s32(0);
  const auto step = [&](size_t idx, int32x4_t &lo, int32x4_t &hi) noexcept {
    const int16x8_t x = vminq_s16(vmaxq_s16(vld1q_s16(values + idx), zero), maximum);
    const int16x8_t p = vmulq_s16(x, vld1q_s16(weights + idx));
    lo = vmlal_s16(lo, vget_low_s16(x), vget_low_s16(p));
    hi = vmlal_high_s16(hi, x, p);
  };
  for (size_t i = 0; i < LAYER1_SIZE; i += 32) {
    step(i + 0, a0, a1);
    step(i + 8, a2, a3);
    step(i + 16, a4, a5);
    step(i + 24, a6, a7);
  }
  const int32x4_t s0 = vaddq_s32(vaddq_s32(a0, a1), vaddq_s32(a2, a3));
  const int32x4_t s1 = vaddq_s32(vaddq_s32(a4, a5), vaddq_s32(a6, a7));
  return vaddvq_s32(vaddq_s32(s0, s1));
#elif defined(STALLION_SIMD_AVX2)
  const __m256i zero = _mm256_setzero_si256();
  const __m256i maximum = _mm256_set1_epi16(SCRELU_MAX);
  __m256i a0 = _mm256_setzero_si256(), a1 = _mm256_setzero_si256();
  __m256i a2 = _mm256_setzero_si256(), a3 = _mm256_setzero_si256();
  const auto step = [&](size_t idx, __m256i &acc) noexcept {
    const __m256i raw = _mm256_loadu_si256(reinterpret_cast<const __m256i *>(values + idx));
    const __m256i w = _mm256_loadu_si256(reinterpret_cast<const __m256i *>(weights + idx));
    const __m256i x = _mm256_min_epi16(_mm256_max_epi16(raw, zero), maximum);
    const __m256i prod = _mm256_mullo_epi16(x, w);
    acc = _mm256_add_epi32(acc, _mm256_madd_epi16(x, prod));
  };
  for (size_t i = 0; i < LAYER1_SIZE; i += 64) {
    step(i + 0, a0);
    step(i + 16, a1);
    step(i + 32, a2);
    step(i + 48, a3);
  }
  return detail_nnue::hsum256_epi32(
      _mm256_add_epi32(_mm256_add_epi32(a0, a1), _mm256_add_epi32(a2, a3)));
#elif defined(STALLION_SIMD_SSE2)
  const __m128i zero = _mm_setzero_si128();
  const __m128i maximum = _mm_set1_epi16(SCRELU_MAX);
  __m128i a0 = _mm_setzero_si128(), a1 = _mm_setzero_si128();
  __m128i a2 = _mm_setzero_si128(), a3 = _mm_setzero_si128();
  const auto step = [&](size_t idx, __m128i &acc) noexcept {
    const __m128i raw = _mm_loadu_si128(reinterpret_cast<const __m128i *>(values + idx));
    const __m128i w = _mm_loadu_si128(reinterpret_cast<const __m128i *>(weights + idx));
    const __m128i x = _mm_min_epi16(_mm_max_epi16(raw, zero), maximum);
    const __m128i prod = _mm_mullo_epi16(x, w);
    acc = _mm_add_epi32(acc, _mm_madd_epi16(x, prod));
  };
  for (size_t i = 0; i < LAYER1_SIZE; i += 32) {
    step(i + 0, a0);
    step(i + 8, a1);
    step(i + 16, a2);
    step(i + 24, a3);
  }
  return detail_nnue::hsum128_epi32(
      _mm_add_epi32(_mm_add_epi32(a0, a1), _mm_add_epi32(a2, a3)));
#else
  int32_t sum = 0;
  for (size_t i = 0; i < LAYER1_SIZE; ++i) sum += screlu(values[i]) * weights[i];
  return sum;
#endif
}

// Pieces of one position, one bitboard per piece code (2..13).
using PieceSet = std::array<uint64_t, 14>;

inline PieceSet piece_set(const Position &position) noexcept {
  PieceSet pieces{};
  for (int16_t piece = Pieces::WPawn; piece <= Pieces::BKing; ++piece)
    pieces[piece] = position.colors_bb[piece & 1] & position.pieces_bb[piece >> 1];
  return pieces;
}

// Feature rows to add to and subtract from one accumulator perspective.
struct RowDelta {
  const int16_t *add[FEATURE_SLOTS];
  const int16_t *sub[FEATURE_SLOTS];
  int16_t n_add = 0, n_sub = 0;
};

namespace detail_nnue {

template <size_t Tile, int NAdd, int NSub>
inline void apply_rows_impl(int16_t *out, const int16_t *in,
                            const RowDelta &delta) noexcept {
  const int n_add = (NAdd >= 0) ? NAdd : delta.n_add;
  const int n_sub = (NSub >= 0) ? NSub : delta.n_sub;
#if defined(STALLION_SIMD_AVX2)
  constexpr size_t Vecs = Tile / 16;
  for (size_t base = 0; base < LAYER1_SIZE; base += Tile) {
    __m256i tile[Vecs];
    for (size_t i = 0; i < Vecs; ++i)
      tile[i] = _mm256_loadu_si256(reinterpret_cast<const __m256i *>(in + base + 16 * i));
    for (int k = 0; k < n_add; ++k)
      for (size_t i = 0; i < Vecs; ++i)
        tile[i] = _mm256_add_epi16(tile[i], _mm256_loadu_si256(reinterpret_cast<const __m256i *>(delta.add[k] + base + 16 * i)));
    for (int k = 0; k < n_sub; ++k)
      for (size_t i = 0; i < Vecs; ++i)
        tile[i] = _mm256_sub_epi16(tile[i], _mm256_loadu_si256(reinterpret_cast<const __m256i *>(delta.sub[k] + base + 16 * i)));
    for (size_t i = 0; i < Vecs; ++i)
      _mm256_storeu_si256(reinterpret_cast<__m256i *>(out + base + 16 * i), tile[i]);
  }
#elif defined(STALLION_SIMD_SSE2)
  constexpr size_t Vecs = Tile / 8;
  for (size_t base = 0; base < LAYER1_SIZE; base += Tile) {
    __m128i tile[Vecs];
    for (size_t i = 0; i < Vecs; ++i)
      tile[i] = _mm_loadu_si128(reinterpret_cast<const __m128i *>(in + base + 8 * i));
    for (int k = 0; k < n_add; ++k)
      for (size_t i = 0; i < Vecs; ++i)
        tile[i] = _mm_add_epi16(tile[i], _mm_loadu_si128(reinterpret_cast<const __m128i *>(delta.add[k] + base + 8 * i)));
    for (int k = 0; k < n_sub; ++k)
      for (size_t i = 0; i < Vecs; ++i)
        tile[i] = _mm_sub_epi16(tile[i], _mm_loadu_si128(reinterpret_cast<const __m128i *>(delta.sub[k] + base + 8 * i)));
    for (size_t i = 0; i < Vecs; ++i)
      _mm_storeu_si128(reinterpret_cast<__m128i *>(out + base + 8 * i), tile[i]);
  }
#elif defined(STALLION_SIMD_NEON)
  constexpr size_t Vecs = Tile / 8;
  for (size_t base = 0; base < LAYER1_SIZE; base += Tile) {
    int16x8_t tile[Vecs];
    for (size_t i = 0; i < Vecs; ++i) tile[i] = vld1q_s16(in + base + 8 * i);
    for (int k = 0; k < n_add; ++k)
      for (size_t i = 0; i < Vecs; ++i) tile[i] = vaddq_s16(tile[i], vld1q_s16(delta.add[k] + base + 8 * i));
    for (int k = 0; k < n_sub; ++k)
      for (size_t i = 0; i < Vecs; ++i) tile[i] = vsubq_s16(tile[i], vld1q_s16(delta.sub[k] + base + 8 * i));
    for (size_t i = 0; i < Vecs; ++i) vst1q_s16(out + base + 8 * i, tile[i]);
  }
#else
  for (size_t base = 0; base < LAYER1_SIZE; base += Tile) {
    int32_t tile[Tile];
    for (size_t i = 0; i < Tile; ++i) tile[i] = in[base + i];
    for (int k = 0; k < n_add; ++k)
      for (size_t i = 0; i < Tile; ++i) tile[i] += delta.add[k][base + i];
    for (int k = 0; k < n_sub; ++k)
      for (size_t i = 0; i < Tile; ++i) tile[i] -= delta.sub[k][base + i];
    for (size_t i = 0; i < Tile; ++i) out[base + i] = static_cast<int16_t>(tile[i]);
  }
#endif
}

template <size_t Tile, int NAdd, int NSub, bool Dual>
inline int32_t apply_rows_screlu_impl(int16_t *out, int16_t *aux_out,
                                      const int16_t *in, const RowDelta &delta,
                                      const int16_t *weights) noexcept {
  const int n_add = (NAdd >= 0) ? NAdd : delta.n_add;
  const int n_sub = (NSub >= 0) ? NSub : delta.n_sub;
#if defined(STALLION_SIMD_NEON)
  static_assert(LAYER1_SIZE % Tile == 0);
  constexpr size_t Vecs = Tile / 8;
  const int16x8_t zero = vdupq_n_s16(SCRELU_MIN);
  const int16x8_t maximum = vdupq_n_s16(SCRELU_MAX);
  int32x4_t acc[8] = {
      vdupq_n_s32(0), vdupq_n_s32(0), vdupq_n_s32(0), vdupq_n_s32(0),
      vdupq_n_s32(0), vdupq_n_s32(0), vdupq_n_s32(0), vdupq_n_s32(0)};
  for (size_t base = 0; base < LAYER1_SIZE; base += Tile) {
    int16x8_t tile[Vecs];
    for (size_t i = 0; i < Vecs; ++i) tile[i] = vld1q_s16(in + base + 8 * i);
    for (int k = 0; k < n_add; ++k)
      for (size_t i = 0; i < Vecs; ++i)
        tile[i] = vaddq_s16(tile[i], vld1q_s16(delta.add[k] + base + 8 * i));
    for (int k = 0; k < n_sub; ++k)
      for (size_t i = 0; i < Vecs; ++i)
        tile[i] = vsubq_s16(tile[i], vld1q_s16(delta.sub[k] + base + 8 * i));
    for (size_t i = 0; i < Vecs; ++i) {
      vst1q_s16(out + base + 8 * i, tile[i]);
      if constexpr (Dual) vst1q_s16(aux_out + base + 8 * i, tile[i]);
      const int16x8_t x = vminq_s16(vmaxq_s16(tile[i], zero), maximum);
      const int16x8_t p = vmulq_s16(x, vld1q_s16(weights + base + 8 * i));
      const size_t lo_i = (2 * i) & 7U;
      acc[lo_i] = vmlal_s16(acc[lo_i], vget_low_s16(x), vget_low_s16(p));
      acc[lo_i + 1] = vmlal_high_s16(acc[lo_i + 1], x, p);
    }
  }
  const int32x4_t s0 = vaddq_s32(vaddq_s32(acc[0], acc[1]), vaddq_s32(acc[2], acc[3]));
  const int32x4_t s1 = vaddq_s32(vaddq_s32(acc[4], acc[5]), vaddq_s32(acc[6], acc[7]));
  return vaddvq_s32(vaddq_s32(s0, s1));
#elif defined(STALLION_SIMD_AVX2)
  static_assert(LAYER1_SIZE % Tile == 0);
  constexpr size_t Vecs = Tile / 16;
  const __m256i zero = _mm256_setzero_si256();
  const __m256i maximum = _mm256_set1_epi16(SCRELU_MAX);
  __m256i acc[4] = {_mm256_setzero_si256(), _mm256_setzero_si256(),
                    _mm256_setzero_si256(), _mm256_setzero_si256()};
  for (size_t base = 0; base < LAYER1_SIZE; base += Tile) {
    __m256i tile[Vecs];
    for (size_t i = 0; i < Vecs; ++i)
      tile[i] = _mm256_loadu_si256(reinterpret_cast<const __m256i *>(in + base + 16 * i));
    for (int k = 0; k < n_add; ++k)
      for (size_t i = 0; i < Vecs; ++i)
        tile[i] = _mm256_add_epi16(tile[i], _mm256_loadu_si256(reinterpret_cast<const __m256i *>(delta.add[k] + base + 16 * i)));
    for (int k = 0; k < n_sub; ++k)
      for (size_t i = 0; i < Vecs; ++i)
        tile[i] = _mm256_sub_epi16(tile[i], _mm256_loadu_si256(reinterpret_cast<const __m256i *>(delta.sub[k] + base + 16 * i)));
    for (size_t i = 0; i < Vecs; ++i) {
      _mm256_storeu_si256(reinterpret_cast<__m256i *>(out + base + 16 * i), tile[i]);
      if constexpr (Dual)
        _mm256_storeu_si256(reinterpret_cast<__m256i *>(aux_out + base + 16 * i), tile[i]);
      const __m256i x = _mm256_min_epi16(_mm256_max_epi16(tile[i], zero), maximum);
      const __m256i w = _mm256_loadu_si256(reinterpret_cast<const __m256i *>(weights + base + 16 * i));
      const __m256i prod = _mm256_mullo_epi16(x, w);
      acc[i & 3U] = _mm256_add_epi32(acc[i & 3U], _mm256_madd_epi16(x, prod));
    }
  }
  return hsum256_epi32(
      _mm256_add_epi32(_mm256_add_epi32(acc[0], acc[1]), _mm256_add_epi32(acc[2], acc[3])));
#else
  (void)n_add;
  (void)n_sub;
  apply_rows_impl<64, NAdd, NSub>(out, in, delta);
  if constexpr (Dual) std::copy_n(out, LAYER1_SIZE, aux_out);
  return screlu_side(Dual ? aux_out : out, weights);
#endif
}

}  // namespace detail_nnue

// Adds and subtracts rows and returns the SCReLU sum of the result in one pass;
// Dual also stores the result in aux_out. Every partial update is covered by
// nnue_arithmetic_fits(), including out == in.
template <bool Dual>
inline int32_t apply_rows_screlu(int16_t *out, int16_t *aux_out,
                                 const int16_t *in, const RowDelta &delta,
                                 const int16_t *weights) noexcept {
#if defined(STALLION_SIMD_NEON)
  constexpr size_t Tile = 32;
#else
  constexpr size_t Tile = 64;
#endif
  if (delta.n_add == 1 && delta.n_sub == 1) {
    return detail_nnue::apply_rows_screlu_impl<Tile, 1, 1, Dual>(out, aux_out, in, delta, weights);
  }
  if (delta.n_add == 1 && delta.n_sub == 2) {
    return detail_nnue::apply_rows_screlu_impl<Tile, 1, 2, Dual>(out, aux_out, in, delta, weights);
  }
  if (delta.n_add == 2 && delta.n_sub == 2) {
    return detail_nnue::apply_rows_screlu_impl<Tile, 2, 2, Dual>(out, aux_out, in, delta, weights);
  }
  return detail_nnue::apply_rows_screlu_impl<Tile, -1, -1, Dual>(out, aux_out, in, delta, weights);
}

// Accumulators are built lazily: a move only records the new pieces, and
// evaluate() brings the current level up to date from the nearest computed
// ancestor by adding the piece differences. A king-bucket
// change for a perspective goes through the refresh cache instead.
class alignas(64) NNUE_State {
public:
  struct Level {
    PieceSet pieces{};
    int16_t w_bucket = 0, b_bucket = 0;
    // Computed levels may share an immutable ancestor accumulator.
    int16_t accumulator = -1;
  };

  // Refresh cache ("Finny table"): per perspective and king bucket, the last
  // accumulator built for that bucket with the pieces it holds. Each entry is
  // always self-consistent, so it is never reset.
  struct RefreshEntry {
    alignas(64) std::array<int16_t, LAYER1_SIZE> acc;
    PieceSet pieces{};
  };

  alignas(64) Accumulator m_accumulator_stack[MaxSearchPly];
  Level m_levels[MaxSearchPly];
  int16_t m_idx = 0;
  std::unique_ptr<RefreshEntry[]> m_refresh;

  inline void reset_nnue(const Position &position) noexcept {
    m_idx = 0;
    Level &level = m_levels[0];
    level.pieces = piece_set(position);
    compute_metadata(level);
    refresh_side(false);
    refresh_side(true);
    level.accumulator = 0;
  }

  inline void push() noexcept {
    assert(m_idx + 1 < MaxSearchPly);
    ++m_idx;
    m_levels[m_idx].accumulator = -1;
  }

  inline void pop() noexcept {
    assert(m_idx > 0);
    --m_idx;
  }

  inline int32_t evaluate(const Position &position) noexcept {
    const size_t b = output_bucket(pop_count(position.colors_bb[0] | position.colors_bb[1]));
    const bool white = position.color == Colors::White;
    const int16_t *const out_v = g_nnue->output_v[b].data();
    const int16_t *const w_weights = white ? out_v : out_v + LAYER1_SIZE;
    const int16_t *const b_weights = white ? out_v + LAYER1_SIZE : out_v;

    Level &now = m_levels[m_idx];
    int32_t sum;
    if (now.accumulator >= 0 || share_ancestor(position)) {
      const Accumulator &acc = m_accumulator_stack[now.accumulator];
      sum = screlu_side(acc.white.data(), w_weights) +
            screlu_side(acc.black.data(), b_weights);
    } else {
      sum = update_and_screlu(w_weights, b_weights);
    }

    int32_t output = sum / QA + g_nnue->output_bias[b];
    if (g_nnue->has_deep_head) {
      const Accumulator &acc = m_accumulator_stack[now.accumulator];
      output += eval_deep_head(white ? acc.white.data() : acc.black.data(),
                               white ? acc.black.data() : acc.white.data(), b);
    }
    return std::clamp(output * SCALE / QAB, -MaxEval, MaxEval);
  }

private:
  // Nearest computed level below the current one; reset_nnue() computes level 0.
  inline const Level &computed_ancestor() const noexcept {
    int16_t ancestor = m_idx - 1;
    while (m_levels[ancestor].accumulator < 0) --ancestor;
    return m_levels[ancestor];
  }

  // Records the pieces of a new level. A null move leaves them unchanged and
  // reuses the ancestor's accumulator.
  inline bool share_ancestor(const Position &position) noexcept {
    Level &now = m_levels[m_idx];
    now.pieces = piece_set(position);
    const Level &from = computed_ancestor();
    if (now.pieces != from.pieces) return false;
    now = from;
    return true;
  }

  // Builds the current level's accumulator and returns its SCReLU sum.
  inline int32_t update_and_screlu(const int16_t *w_weights,
                                   const int16_t *b_weights) noexcept {
    Level &now = m_levels[m_idx];
    const Level &from = computed_ancestor();
    compute_metadata(now);
    const Accumulator &from_acc = m_accumulator_stack[from.accumulator];
    Accumulator &acc = m_accumulator_stack[m_idx];
    now.accumulator = m_idx;

    if (now.w_bucket == from.w_bucket && now.b_bucket == from.b_bucket) {
      RowDelta w_delta, b_delta;
      piece_rows_both(from.pieces, now.pieces, static_cast<size_t>(now.w_bucket),
                      static_cast<size_t>(now.b_bucket), w_delta, b_delta);
      return apply_rows_screlu<false>(acc.white.data(), nullptr, from_acc.white.data(),
                                      w_delta, w_weights) +
             apply_rows_screlu<false>(acc.black.data(), nullptr, from_acc.black.data(),
                                      b_delta, b_weights);
    }

    int32_t sum = 0;
    for (const bool black : {false, true}) {
      const int16_t bucket = black ? now.b_bucket : now.w_bucket;
      const int16_t *const weights = black ? b_weights : w_weights;
      if (bucket != (black ? from.b_bucket : from.w_bucket)) {
        sum += refresh_side_and_screlu(black, weights);
        continue;
      }
      RowDelta delta;
      piece_rows(from.pieces, now.pieces, static_cast<size_t>(bucket), black, delta);
      sum += apply_rows_screlu<false>((black ? acc.black : acc.white).data(), nullptr,
                                      (black ? from_acc.black : from_acc.white).data(),
                                      delta, weights);
    }
    return sum;
  }

  static inline void compute_metadata(Level &level) noexcept {
    const int16_t wking = get_lsb(level.pieces[Pieces::WKing]);
    const int16_t bking = get_lsb(level.pieces[Pieces::BKing]);
    level.w_bucket = static_cast<int16_t>(KingBucketTable[wking]);
    level.b_bucket = static_cast<int16_t>(KingBucketTable[bking ^ 56]);
  }

  static inline void piece_rows(const PieceSet &from, const PieceSet &to, size_t bucket, bool black,
                                RowDelta &delta) noexcept {
    const int16_t *F = g_nnue->feature_v.data();
    for (int16_t piece = Pieces::WPawn; piece <= Pieces::BKing; ++piece) {
      const uint64_t diff = from[piece] ^ to[piece];
      if (!diff) continue;
      uint64_t removed = from[piece] & diff, added = to[piece] & diff;
      while (removed) {
        const auto idx = feature_indices(piece, pop_lsb(removed), bucket, bucket);
        delta.sub[delta.n_sub++] = F + (black ? idx.second : idx.first) * LAYER1_SIZE;
      }
      while (added) {
        const auto idx = feature_indices(piece, pop_lsb(added), bucket, bucket);
        delta.add[delta.n_add++] = F + (black ? idx.second : idx.first) * LAYER1_SIZE;
      }
    }
  }

  static inline void piece_rows_both(const PieceSet &from, const PieceSet &to,
                                     size_t w_bucket, size_t b_bucket,
                                     RowDelta &w_delta, RowDelta &b_delta) noexcept {
    const int16_t *F = g_nnue->feature_v.data();
    for (int16_t piece = Pieces::WPawn; piece <= Pieces::BKing; ++piece) {
      const uint64_t diff = from[piece] ^ to[piece];
      if (!diff) continue;
      uint64_t removed = from[piece] & diff, added = to[piece] & diff;
      while (removed) {
        const auto [w_idx, b_idx] = feature_indices(piece, pop_lsb(removed), w_bucket, b_bucket);
        w_delta.sub[w_delta.n_sub++] = F + w_idx * LAYER1_SIZE;
        b_delta.sub[b_delta.n_sub++] = F + b_idx * LAYER1_SIZE;
      }
      while (added) {
        const auto [w_idx, b_idx] = feature_indices(piece, pop_lsb(added), w_bucket, b_bucket);
        w_delta.add[w_delta.n_add++] = F + w_idx * LAYER1_SIZE;
        b_delta.add[b_delta.n_add++] = F + b_idx * LAYER1_SIZE;
      }
    }
  }

  inline RefreshEntry &get_refresh_entry(bool black, size_t bucket) noexcept {
    if (!m_refresh) {
      m_refresh = std::make_unique<RefreshEntry[]>(2 * KING_BUCKETS);
      for (size_t i = 0; i < 2 * KING_BUCKETS; ++i)
        std::copy_n(g_nnue->feature_bias.data(), LAYER1_SIZE, m_refresh[i].acc.begin());
    }
    return m_refresh[(black ? KING_BUCKETS : 0) + bucket];
  }

  // Builds one perspective of the current level through the refresh cache.
  inline void refresh_side(bool black) noexcept {
    const Level &level = m_levels[m_idx];
    const size_t bucket = black ? level.b_bucket : level.w_bucket;
    auto &entry = get_refresh_entry(black, bucket);
    RowDelta delta;
    piece_rows(entry.pieces, level.pieces, bucket, black, delta);
    detail_nnue::apply_rows_impl<64, -1, -1>(entry.acc.data(), entry.acc.data(), delta);
    entry.pieces = level.pieces;
    auto &acc = m_accumulator_stack[m_idx];
    std::copy_n(entry.acc.begin(), LAYER1_SIZE, (black ? acc.black : acc.white).begin());
  }

  inline int32_t refresh_side_and_screlu(bool black, const int16_t *weights) noexcept {
    const Level &level = m_levels[m_idx];
    const size_t bucket = black ? level.b_bucket : level.w_bucket;
    auto &entry = get_refresh_entry(black, bucket);
    RowDelta delta;
    piece_rows(entry.pieces, level.pieces, bucket, black, delta);
    auto &acc = m_accumulator_stack[m_idx];
    const int32_t sum = apply_rows_screlu<true>(
        entry.acc.data(), (black ? acc.black : acc.white).data(), entry.acc.data(), delta,
        weights);
    entry.pieces = level.pieces;
    return sum;
  }
};
