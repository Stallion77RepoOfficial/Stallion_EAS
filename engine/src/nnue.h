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

#if defined(__ARM_NEON) || defined(__aarch64__)
#include <arm_neon.h>
#define STALLION_SIMD_NEON 1
#elif defined(__AVX2__)
#include <immintrin.h>
#define STALLION_SIMD_AVX2 1
#elif defined(__SSE2__)
#include <emmintrin.h>
#define STALLION_SIMD_SSE2 1
#endif

constexpr size_t INPUT_SIZE = NNUE_INPUT_SIZE;
constexpr size_t LAYER1_SIZE = NNUE_HIDDEN_SIZE;
static_assert(LAYER1_SIZE > 0 && LAYER1_SIZE % 64 == 0);
using NNUE_AccumulatorValue = int16_t;
using NNUE_WideValue = int32_t;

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

constexpr size_t OUTPUT_BUCKETS = NNUE_OUTPUT_BUCKETS;
constexpr size_t DEEP_SLICE = NNUE_DEEP_SLICE;
constexpr size_t L2_INPUT_SIZE = NNUE_L2_INPUT_SIZE;
constexpr size_t L2_SIZE = NNUE_L2_SIZE;
constexpr size_t L3_SIZE = NNUE_L3_SIZE;
static_assert(DEEP_SLICE % 32 == 0 && DEEP_SLICE <= LAYER1_SIZE);
static_assert(L2_INPUT_SIZE == DEEP_SLICE * 2 && L2_INPUT_SIZE % 32 == 0);
static_assert(L2_SIZE == 16 && L3_SIZE == 32);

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

inline std::unique_ptr<NNUE_Params> g_nnue_data = nullptr;

inline const NNUE_Params *g_nnue = nullptr;
inline bool g_nnue_output_products_fit_i16 = false;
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
  if constexpr (std::endian::native == std::endian::little) {
    auto copy_section = [&](void *dst, size_t bytes) noexcept {
      std::memcpy(dst, data + offset, bytes);
      offset += bytes;
    };
    copy_section(net->feature_v.data(), sizeof(net->feature_v));
    copy_section(net->feature_bias.data(), sizeof(net->feature_bias));
    copy_section(net->output_v.data(), sizeof(net->output_v));
    copy_section(net->output_bias.data(), sizeof(net->output_bias));
    if (is_v2) {
      copy_section(net->l2_w.data(), sizeof(net->l2_w));
      copy_section(net->l2_b.data(), sizeof(net->l2_b));
      copy_section(net->l3_w.data(), sizeof(net->l3_w));
      copy_section(net->l3_b.data(), sizeof(net->l3_b));
      copy_section(net->l4_w.data(), sizeof(net->l4_w));
    }
  } else {
    auto read_i16 = [&]() {
      uint16_t u = uint16_t(data[offset]) | (uint16_t(data[offset + 1]) << 8);
      offset += 2;
      int16_t v;
      std::memcpy(&v, &u, sizeof(v));
      return v;
    };
    auto read_i32 = [&]() {
      uint32_t u = uint32_t(data[offset]) | (uint32_t(data[offset + 1]) << 8) |
                   (uint32_t(data[offset + 2]) << 16) | (uint32_t(data[offset + 3]) << 24);
      offset += 4;
      int32_t v;
      std::memcpy(&v, &u, sizeof(v));
      return v;
    };
    auto read_i8 = [&]() {
      int8_t v;
      std::memcpy(&v, data + offset, 1);
      offset += 1;
      return v;
    };
    for (auto &v : net->feature_v) v = read_i16();
    for (auto &v : net->feature_bias) v = read_i16();
    for (auto &weights : net->output_v) for (auto &v : weights) v = read_i16();
    for (auto &v : net->output_bias) v = read_i16();
    if (is_v2) {
      for (auto &bkt : net->l2_w)
        for (auto &chk : bkt)
          for (auto &row : chk)
            for (auto &v : row) v = read_i8();
      for (auto &bkt : net->l2_b)
        for (auto &v : bkt) v = read_i32();
      for (auto &bkt : net->l3_w)
        for (auto &row : bkt)
          for (auto &v : row) v = read_i8();
      for (auto &bkt : net->l3_b)
        for (auto &v : bkt) v = read_i32();
      for (auto &bkt : net->l4_w)
        for (auto &v : bkt) v = read_i16();
    }
  }
  return net;
}

// Prove representation safety for these coefficients, including all 64 squares
// and add-before-subtract incremental updates. No coefficient is clipped.
inline bool nnue_arithmetic_fits(const NNUE_Params &net) noexcept {
  for (size_t bucket = 0; bucket < NNUE_KING_BUCKETS; ++bucket) {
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
  g_nnue_output_products_fit_i16 = std::all_of(
      net->output_v.begin(), net->output_v.end(), [](const auto &weights) {
        return std::all_of(weights.begin(), weights.end(),
                           [](int16_t w) { return w >= -128 && w <= 128; });
      });
  g_nnue_data = std::move(net);
  g_nnue = g_nnue_data.get();
  return true;
}

constexpr inline std::pair<size_t, size_t> feature_indices(int16_t piece, int16_t sq, size_t w_bucket, size_t b_bucket) noexcept {
  assert(piece >= Pieces::WPawn && piece <= Pieces::BKing && sq >= 0 && sq < 64 &&
         w_bucket < NNUE_KING_BUCKETS && b_bucket < NNUE_KING_BUCKETS);
  constexpr size_t color_stride = NNUE_FEATURES_PER_COLOR;
  constexpr size_t piece_stride = NNUE_FEATURES_PER_PIECE;

  const size_t base = static_cast<size_t>((piece >> 1) - 1);
  const size_t color = static_cast<size_t>(piece & 1);

  const size_t whiteIdx = w_bucket * NNUE_FEATURES_PER_KING_BUCKET + color * color_stride + base * piece_stride + static_cast<size_t>(sq);
  const size_t blackIdx = b_bucket * NNUE_FEATURES_PER_KING_BUCKET + (color ^ 1) * color_stride + base * piece_stride + static_cast<size_t>(sq ^ 56);

  return {whiteIdx, blackIdx};
}

struct alignas(64) Accumulator {
  alignas(64) std::array<NNUE_AccumulatorValue, LAYER1_SIZE> white;
  alignas(64) std::array<NNUE_AccumulatorValue, LAYER1_SIZE> black;

  Accumulator() = default;
  Accumulator(const Accumulator &other) noexcept {
    std::memcpy(white.data(), other.white.data(), sizeof(white));
    std::memcpy(black.data(), other.black.data(), sizeof(black));
  }
  Accumulator &operator=(const Accumulator &other) noexcept {
    if (this != &other) {
      std::memcpy(white.data(), other.white.data(), sizeof(white));
      std::memcpy(black.data(), other.black.data(), sizeof(black));
    }
    return *this;
  }
};

constexpr inline int32_t screlu(int16_t x) noexcept {
  const int32_t clipped = std::clamp<int32_t>(x, SCRELU_MIN, SCRELU_MAX);
  return clipped * clipped;
}

#ifndef STALLION_NNUE_FUSED_TILE
#if defined(STALLION_SIMD_NEON)
#define STALLION_NNUE_FUSED_TILE 32
#else
#define STALLION_NNUE_FUSED_TILE 64
#endif
#endif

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
  constexpr size_t HalfChunks = DEEP_SLICE / 4;
  static_assert(DEEP_SLICE % 32 == 0 && NChunks % 8 == 0 && L3_SIZE % 8 == 0);
  alignas(64) uint16_t nnz_idx[NChunks + 8];
  size_t nnz_cnt = 0;

#if !defined(STALLION_NNUE_SCALAR_DEEP) && defined(STALLION_SIMD_NEON) && defined(__aarch64__)
  static_assert(std::endian::native == std::endian::little);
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

#elif !defined(STALLION_NNUE_SCALAR_DEEP) && defined(STALLION_SIMD_AVX2)
  static_assert(std::endian::native == std::endian::little);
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

// Un-scaled SCReLU dot product for one perspective; callers must ensure all
// products x * w fit int16 and the total sum fits int32.
inline int32_t screlu_side_i16(const int16_t *values,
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
#if defined(__aarch64__)
    hi = vmlal_high_s16(hi, x, p);
#else
    hi = vmlal_s16(hi, vget_high_s16(x), vget_high_s16(p));
#endif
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

inline int32_t screlu_flatten(const std::array<int16_t, LAYER1_SIZE> &us,
                              const std::array<int16_t, LAYER1_SIZE> &them,
                              const std::array<int16_t, LAYER1_SIZE * 2> &weights) noexcept {
  if (g_nnue_output_products_fit_i16) {
    return (screlu_side_i16(us.data(), weights.data()) +
            screlu_side_i16(them.data(), weights.data() + LAYER1_SIZE)) / QA;
  }
#if defined(STALLION_SIMD_NEON)
  int32x4_t us_low = vdupq_n_s32(0), us_high = vdupq_n_s32(0);
  int32x4_t them_low = vdupq_n_s32(0), them_high = vdupq_n_s32(0);
  const int16x8_t zero = vdupq_n_s16(0), maximum = vdupq_n_s16(255);
  for (size_t i = 0; i < LAYER1_SIZE; i += 8) {
    const auto add = [&](const int16_t *values, const int16_t *coefficients,
                         int32x4_t &low, int32x4_t &high) {
      const int16x8_t x = vminq_s16(vmaxq_s16(vld1q_s16(values), zero), maximum);
      const int16x8_t w = vld1q_s16(coefficients);
      low = vaddq_s32(low, vmulq_s32(vmull_s16(vget_low_s16(x), vget_low_s16(x)), vmovl_s16(vget_low_s16(w))));
      high = vaddq_s32(high, vmulq_s32(vmull_s16(vget_high_s16(x), vget_high_s16(x)), vmovl_s16(vget_high_s16(w))));
    };
    add(us.data() + i, weights.data() + i, us_low, us_high);
    add(them.data() + i, weights.data() + LAYER1_SIZE + i, them_low, them_high);
  }
  // The loader bounds every positive/negative sum, including these subsets.
  const int32x4_t sum = vaddq_s32(vaddq_s32(us_low, us_high), vaddq_s32(them_low, them_high));
  return vaddvq_s32(sum) / QA;
#elif defined(STALLION_SIMD_AVX2)
  const __m256i zero = _mm256_setzero_si256();
  const __m256i maximum = _mm256_set1_epi16(SCRELU_MAX);
  __m256i us_lo = _mm256_setzero_si256(), us_hi = _mm256_setzero_si256();
  __m256i them_lo = _mm256_setzero_si256(), them_hi = _mm256_setzero_si256();
  const auto add_wide = [&](const int16_t *values, const int16_t *coefficients,
                            __m256i &acc_lo, __m256i &acc_hi) noexcept {
    const __m256i raw = _mm256_loadu_si256(reinterpret_cast<const __m256i *>(values));
    const __m256i w = _mm256_loadu_si256(reinterpret_cast<const __m256i *>(coefficients));
    const __m256i x = _mm256_min_epi16(_mm256_max_epi16(raw, zero), maximum);
    const __m256i x_lo = _mm256_cvtepi16_epi32(_mm256_castsi256_si128(x));
    const __m256i x_hi = _mm256_cvtepi16_epi32(_mm256_extracti128_si256(x, 1));
    const __m256i w_lo = _mm256_cvtepi16_epi32(_mm256_castsi256_si128(w));
    const __m256i w_hi = _mm256_cvtepi16_epi32(_mm256_extracti128_si256(w, 1));
    acc_lo = _mm256_add_epi32(acc_lo, _mm256_mullo_epi32(_mm256_mullo_epi32(x_lo, x_lo), w_lo));
    acc_hi = _mm256_add_epi32(acc_hi, _mm256_mullo_epi32(_mm256_mullo_epi32(x_hi, x_hi), w_hi));
  };
  for (size_t i = 0; i < LAYER1_SIZE; i += 16) {
    add_wide(us.data() + i, weights.data() + i, us_lo, us_hi);
    add_wide(them.data() + i, weights.data() + LAYER1_SIZE + i, them_lo, them_hi);
  }
  const __m256i total = _mm256_add_epi32(_mm256_add_epi32(us_lo, us_hi),
                                         _mm256_add_epi32(them_lo, them_hi));
  return detail_nnue::hsum256_epi32(total) / QA;
#else
  int32_t sum = 0;
  for (size_t i = 0; i < LAYER1_SIZE; ++i) {
    sum += screlu(us[i]) * weights[i];
    sum += screlu(them[i]) * weights[LAYER1_SIZE + i];
  }
  return sum / QA;
#endif
}

// Pieces of one position, one bitboard per piece code (2..13).
using PieceSet = std::array<uint64_t, 14>;

inline PieceSet piece_set(const BoardState &position) noexcept {
  PieceSet pieces{};
  for (int16_t piece = Pieces::WPawn; piece <= Pieces::BKing; ++piece)
    pieces[piece] = position.colors_bb[piece & 1] & position.pieces_bb[piece >> 1];
  return pieces;
}

// Feature rows to add to and subtract from one accumulator perspective.
struct RowDelta {
  const int16_t *add[NNUE_FEATURE_SLOTS];
  const int16_t *sub[NNUE_FEATURE_SLOTS];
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
#if defined(__aarch64__)
      acc[lo_i + 1] = vmlal_high_s16(acc[lo_i + 1], x, p);
#else
      acc[lo_i + 1] = vmlal_s16(acc[lo_i + 1], vget_high_s16(x), vget_high_s16(p));
#endif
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
  return screlu_side_i16(Dual ? aux_out : out, weights);
#endif
}

}  // namespace detail_nnue

// Every partial update is covered by nnue_arithmetic_fits(), including aliasing.
inline void apply_rows(int16_t *out, const int16_t *in, const RowDelta &delta) noexcept {
#if defined(STALLION_SIMD_AVX2) || defined(__aarch64__)
  constexpr size_t Tile = (LAYER1_SIZE % 128 == 0) ? 128 : 64;
#else
  constexpr size_t Tile = 64;
#endif
  if (delta.n_add == 1 && delta.n_sub == 1) {
    detail_nnue::apply_rows_impl<Tile, 1, 1>(out, in, delta);
  } else if (delta.n_add == 1 && delta.n_sub == 2) {
    detail_nnue::apply_rows_impl<Tile, 1, 2>(out, in, delta);
  } else if (delta.n_add == 2 && delta.n_sub == 2) {
    detail_nnue::apply_rows_impl<Tile, 2, 2>(out, in, delta);
  } else {
    detail_nnue::apply_rows_impl<Tile, -1, -1>(out, in, delta);
  }
}

template <bool Dual>
inline int32_t apply_rows_screlu_dispatch(int16_t *out, int16_t *aux_out,
                                          const int16_t *in, const RowDelta &delta,
                                          const int16_t *weights) noexcept {
  constexpr size_t Tile = STALLION_NNUE_FUSED_TILE;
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

inline int32_t apply_rows_and_screlu_i16(int16_t *out, const int16_t *in,
                                         const RowDelta &delta,
                                         const int16_t *weights) noexcept {
  return apply_rows_screlu_dispatch<false>(out, nullptr, in, delta, weights);
}

inline int32_t apply_rows_dual_and_screlu_i16(int16_t *cache_io, int16_t *acc_out,
                                              const RowDelta &delta,
                                              const int16_t *weights) noexcept {
  return apply_rows_screlu_dispatch<true>(cache_io, acc_out, cache_io, delta, weights);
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
  // accumulator built for that bucket with the pieces it
  // holds. Each entry is always self-consistent, so it is neither copied nor
  // reset.
  struct RefreshEntry {
    alignas(64) std::array<NNUE_AccumulatorValue, LAYER1_SIZE> acc;
    PieceSet pieces{};
  };

  alignas(64) Accumulator m_accumulator_stack[MaxSearchDepth];
  Level m_levels[MaxSearchDepth];
  int16_t m_idx = 0;
  bool m_initialized = false;
  std::unique_ptr<RefreshEntry[]> m_refresh;

  NNUE_State() = default;
  NNUE_State(const NNUE_State &other) noexcept { *this = other; }
  NNUE_State &operator=(const NNUE_State &other) noexcept {
    if (this != &other) {
      m_idx = other.m_idx;
      m_initialized = other.m_initialized;
      std::copy_n(other.m_levels, m_idx + 1, m_levels);
      for (int16_t level = 0; level <= m_idx; ++level)
        if (m_levels[level].accumulator == level)
          m_accumulator_stack[level] = other.m_accumulator_stack[level];
    }
    return *this;
  }

  inline void reset_nnue(const BoardState &position) noexcept {
    if (!g_nnue) std::exit(EXIT_FAILURE);
    m_idx = 0;
    m_initialized = true;
    Level &level = m_levels[0];
    level.pieces = piece_set(position);
    compute_metadata(level);
    refresh_side(false);
    refresh_side(true);
    level.accumulator = 0;
  }

  inline void push() noexcept {
    if (!g_nnue || !m_initialized || m_idx >= MaxSearchDepth - 1) std::exit(EXIT_FAILURE);
    ++m_idx;
    m_levels[m_idx].accumulator = -1;
  }

  inline void pop() noexcept {
    if (!g_nnue || !m_initialized || m_idx <= 0) std::exit(EXIT_FAILURE);
    --m_idx;
  }

  inline int32_t evaluate(const BoardState &position) noexcept {
    if (!g_nnue || !m_initialized) std::exit(EXIT_FAILURE);
    const int16_t piece_count = pop_count(position.colors_bb[0] | position.colors_bb[1]);
    if (piece_count < 2) std::exit(EXIT_FAILURE);
    const bool white = position.color == Colors::White;
    const size_t b = static_cast<size_t>(std::clamp<int16_t>(
        (piece_count - 1) / 2, 0, static_cast<int16_t>(OUTPUT_BUCKETS) - 1));
    Level &now = m_levels[m_idx];
    NNUE_WideValue output = 0;

    if (now.accumulator < 0 && g_nnue_output_products_fit_i16) {
      now.pieces = piece_set(position);
      int16_t ancestor = m_idx - 1;
      while (m_levels[ancestor].accumulator < 0) --ancestor;
      const Level &from = m_levels[ancestor];
      if (now.pieces == from.pieces) {
        now.w_bucket = from.w_bucket;
        now.b_bucket = from.b_bucket;
        now.accumulator = from.accumulator;
        const auto &acc = m_accumulator_stack[now.accumulator];
        output = screlu_flatten(white ? acc.white : acc.black,
                                white ? acc.black : acc.white,
                                g_nnue->output_v[b]);
      } else {
        compute_metadata(now);
        const int16_t *const out_v = g_nnue->output_v[b].data();
        const int16_t *const w_weights = white ? out_v : (out_v + LAYER1_SIZE);
        const int16_t *const b_weights = white ? (out_v + LAYER1_SIZE) : out_v;
        const auto &from_acc = m_accumulator_stack[from.accumulator];
        auto &acc = m_accumulator_stack[m_idx];
        if (now.w_bucket == from.w_bucket && now.b_bucket == from.b_bucket) {
          RowDelta w_delta, b_delta;
          piece_rows_both(from.pieces, now.pieces, static_cast<size_t>(now.w_bucket),
                          static_cast<size_t>(now.b_bucket), w_delta, b_delta);
          const int32_t w_sum = apply_rows_and_screlu_i16(
              acc.white.data(), from_acc.white.data(), w_delta, w_weights);
          const int32_t b_sum = apply_rows_and_screlu_i16(
              acc.black.data(), from_acc.black.data(), b_delta, b_weights);
          output = (w_sum + b_sum) / QA;
        } else {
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
            int16_t *const dst = (black ? acc.black : acc.white).data();
            const int16_t *const src = (black ? from_acc.black : from_acc.white).data();
            sum += apply_rows_and_screlu_i16(dst, src, delta, weights);
          }
          output = sum / QA;
        }
        now.accumulator = m_idx;
      }
    } else {
      update(position);
      const auto &acc = m_accumulator_stack[m_levels[m_idx].accumulator];
      output = screlu_flatten(white ? acc.white : acc.black,
                              white ? acc.black : acc.white,
                              g_nnue->output_v[b]);
    }

    if (g_nnue->has_deep_head) {
      const auto &acc = m_accumulator_stack[m_levels[m_idx].accumulator];
      output += eval_deep_head(white ? acc.white.data() : acc.black.data(),
                               white ? acc.black.data() : acc.white.data(), b);
    }

    return static_cast<int32_t>(std::clamp<NNUE_WideValue>(
        (output + g_nnue->output_bias[b]) * SCALE / QAB, -MaxEval, MaxEval));
  }

private:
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
      m_refresh = std::make_unique<RefreshEntry[]>(2 * NNUE_KING_BUCKETS);
      for (size_t i = 0; i < 2 * NNUE_KING_BUCKETS; ++i)
        std::copy_n(g_nnue->feature_bias.data(), LAYER1_SIZE, m_refresh[i].acc.begin());
    }
    return m_refresh[(black ? NNUE_KING_BUCKETS : 0) + bucket];
  }

  // Builds one perspective of the current level through the refresh cache.
  inline void refresh_side(bool black) noexcept {
    const Level &level = m_levels[m_idx];
    const size_t bucket = black ? level.b_bucket : level.w_bucket;
    auto &entry = get_refresh_entry(black, bucket);
    RowDelta delta;
    piece_rows(entry.pieces, level.pieces, bucket, black, delta);
    apply_rows(entry.acc.data(), entry.acc.data(), delta);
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
    const int32_t sum = apply_rows_dual_and_screlu_i16(
        entry.acc.data(), (black ? acc.black : acc.white).data(), delta, weights);
    entry.pieces = level.pieces;
    return sum;
  }

  inline void update(const BoardState &position) noexcept {
    Level &now = m_levels[m_idx];
    if (now.accumulator >= 0) return;
    now.pieces = piece_set(position);
    int16_t ancestor = m_idx - 1;
    while (m_levels[ancestor].accumulator < 0) --ancestor;
    const Level &from = m_levels[ancestor];
    const auto &from_acc = m_accumulator_stack[from.accumulator];
    auto &acc = m_accumulator_stack[m_idx];
    if (now.pieces == from.pieces) {
      now.w_bucket = from.w_bucket;
      now.b_bucket = from.b_bucket;
      now.accumulator = from.accumulator;
      return;
    }
    compute_metadata(now);
    if (now.w_bucket == from.w_bucket && now.b_bucket == from.b_bucket) {
      RowDelta w_delta, b_delta;
      piece_rows_both(from.pieces, now.pieces, static_cast<size_t>(now.w_bucket),
                      static_cast<size_t>(now.b_bucket), w_delta, b_delta);
      apply_rows(acc.white.data(), from_acc.white.data(), w_delta);
      apply_rows(acc.black.data(), from_acc.black.data(), b_delta);
      now.accumulator = m_idx;
      return;
    }
    for (const bool black : {false, true}) {
      const int16_t bucket = black ? now.b_bucket : now.w_bucket;
      if (bucket != (black ? from.b_bucket : from.w_bucket)) {
        refresh_side(black);
        continue;
      }
      RowDelta delta;
      piece_rows(from.pieces, now.pieces, static_cast<size_t>(bucket), black, delta);
      if (black) {
        apply_rows(acc.black.data(), from_acc.black.data(), delta);
      } else {
        apply_rows(acc.white.data(), from_acc.white.data(), delta);
      }
    }
    now.accumulator = m_idx;
  }
};
