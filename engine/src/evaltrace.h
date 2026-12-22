#pragma once

#include "search.h"

inline std::atomic<bool> evaltrace_cancelled{false};

// Prints as JSON which leaf a quiescence search from fresh tables takes its score
// from. A second search without the trace has to give the same result.
inline void evaltrace(const Position &position, ThreadInfo &ti, uint64_t node_limit) {
  ti.root_color = position.color;
  ti.time_manager = TimeManager();
  ti.max_nodes_searched = node_limit;
  thread_data.pondering = false;
  const auto prepare = [&] {
    new_game(ti);
    ti.seldepth = 0;
    ti.time_checks = 0;
    ti.nnue_state.reset_nnue(position);
    thread_data.stop = false;
    if (evaltrace_cancelled) thread_data.stop = true;
  };
  prepare();

  std::array<Move, MaxMoves> legal;
  const bool in_check = get_checkers(position) != 0ULL;
  const bool terminal = legal_movegen(position, legal.data()) == 0;
  const int raw = in_check ? ScoreNone : eval(position, ti);
  const int corrected = in_check ? ScoreNone : correct_eval(position, ti, raw);

  qtrace = {};
  int value = in_check ? -MateScore : 0;
  if (terminal) {
    qtrace.rows[0] = {{}, export_fen(position), "terminal"};
  } else {
    value = qsearch<true>(-MateScore, MateScore, position, ti);
  }
  const bool stopped = thread_data.stop;
  const uint64_t nodes = ti.nodes;
  const int seldepth = ti.seldepth;

  int reference = ScoreNone;
  if (!evaltrace_cancelled) {
    prepare();
    reference = terminal ? value : qsearch(-MateScore, MateScore, position, ti);
  }
  const bool verified = !evaltrace_cancelled && reference == value && nodes == ti.nodes &&
                        stopped == thread_data.stop;

  const QTraceRow &row = qtrace.rows[0];
  const bool uses_nnue = std::string_view(row.kind) == "stand_pat";
  Position leaf = position;
  std::string line;
  for (const Move move : row.line) {
    line += (line.empty() ? "\"" : ",\"") + internal_to_uci(move) + '"';
    make_move(leaf, move);
  }
  int captures = 0, safe_captures = 0, checking_captures = 0;
  if (uses_nnue) {
    const CheckInfo check_info = build_check_info(leaf);
    const int count = legal_movegen(leaf, legal.data());
    for (int i = 0; i < count; ++i) {
      if (!is_cap(leaf, legal[i])) continue;
      ++captures;
      safe_captures += SEE(leaf, legal[i], 0);
      checking_captures += gives_check(leaf, legal[i], check_info);
    }
  }

  const auto json_bool = [](bool v) { return v ? "true" : "false"; };
  const auto json_int = [](int v) {
    return v == ScoreNone ? std::string("null") : std::to_string(v);
  };
  const auto json_cp = [](int v) {
    return std::abs(v) >= MateThreshold ? std::string("null")
                                        : std::to_string(v * 100 / NormalizationFactor);
  };
  uci_printf("info string evaltrace {\"version\":1,\"static_raw\":%s,\"static_cp\":%s,"
             "\"corrected_raw\":%s,\"corrected_cp\":%s,\"q_raw\":%s,\"q_cp\":%s,"
             "\"reference_q_raw\":%s,\"trace_verified\":%s,\"cancelled\":%s,"
             "\"in_check\":%s,\"complete\":%s,\"truncated\":%s,\"nodes\":%" PRIu64 ","
             "\"seldepth\":%d,\"searched_moves\":%" PRIu64 ",\"delta_pruned\":%" PRIu64 ","
             "\"pv\":[%s],\"leaf\":{\"fen\":\"%s\",\"kind\":\"%s\",\"uses_nnue\":%s,"
             "\"raw\":%s,\"corrected_raw\":%s,\"legal_captures\":%d,"
             "\"non_losing_captures\":%d,\"checking_captures\":%d}}\n",
             json_int(raw).c_str(), json_cp(raw).c_str(), json_int(corrected).c_str(),
             json_cp(corrected).c_str(), json_int(value).c_str(), json_cp(value).c_str(),
             json_int(reference).c_str(), json_bool(verified), json_bool(evaltrace_cancelled),
             json_bool(in_check), json_bool(verified && !stopped && !qtrace.truncated),
             json_bool(qtrace.truncated), nodes, seldepth, qtrace.searched_moves,
             qtrace.delta_pruned, line.c_str(), row.leaf_fen.c_str(), row.kind,
             json_bool(uses_nnue), json_int(row.leaf_raw).c_str(),
             json_int(row.leaf_corrected).c_str(), captures, safe_captures, checking_captures);
}
