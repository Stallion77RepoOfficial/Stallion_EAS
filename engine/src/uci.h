#pragma once

#include "book.h"
#include "evaltrace.h"

#include <algorithm>
#include <cctype>
#include <chrono>
#include <cmath>
#include <cstdlib>
#include <filesystem>
#include <fstream>
#include <functional>
#include <istream>
#include <iterator>
#include <memory>
#include <mutex>
#include <sstream>
#include <string>
#include <string_view>
#include <thread>
#include <utility>
#include <variant>
#include <vector>

// Folder of the executable; config.ini and a relative BookPath start here.
inline std::filesystem::path engine_directory;

namespace detail_uci {

inline std::string to_lower(std::string text) {
  for (char &ch : text) ch = static_cast<char>(std::tolower(static_cast<unsigned char>(ch)));
  return text;
}

inline std::string trim(const std::string &text) {
  constexpr const char *kBlanks = " \t\r";
  const size_t first = text.find_first_not_of(kBlanks);
  if (first == std::string::npos) return {};
  return text.substr(first, text.find_last_not_of(kBlanks) - first + 1);
}

struct Range {
  int lo = 0;
  int hi = 0;
};

// A UCI option and the variable that holds its value.
struct UciOption {
  std::string name;
  std::variant<int *, bool *, std::string *> value;
  Range range{};
  void (*changed)() = nullptr;  // for values that must not only be stored

  std::string text() const {
    if (const auto number = std::get_if<int *>(&value)) return std::to_string(**number);
    if (const auto flag = std::get_if<bool *>(&value)) return **flag ? "true" : "false";
    const std::string &line = *std::get<std::string *>(value);
    return line.empty() ? "<empty>" : line;
  }

  std::string declaration() const {
    static constexpr const char *kTypes[] = {"spin", "check", "string"};
    std::string line =
        "option name " + name + " type " + kTypes[value.index()] + " default " + text();
    if (std::holds_alternative<int *>(value)) {
      line += " min " + std::to_string(range.lo) + " max " + std::to_string(range.hi);
    }
    return line;
  }

  // Limits numbers to the range and ignores text that is not a value of the option.
  void assign(const std::string &input) const {
    if (const auto number = std::get_if<int *>(&value)) {
      int64_t parsed = 0;
      if (parse_int(input, parsed)) {
        **number = static_cast<int>(std::clamp<int64_t>(parsed, range.lo, range.hi));
      }
    } else if (const auto flag = std::get_if<bool *>(&value)) {
      const std::string word = to_lower(input);
      if (word == "true" || word == "false") **flag = word == "true";
    } else {
      *std::get<std::string *>(value) = input == "<empty>" ? "" : input;
    }
  }
};

inline void resize_hash() { TT.resize(settings.hash_mb); }

inline void configure_worker_threads() {
  thread_data.shutdown_pool();
  for (int id = 1; id < settings.threads; ++id) {
    ThreadInfo &worker = *thread_data.thread_infos.emplace_back(std::make_unique<ThreadInfo>());
    worker.thread_id = static_cast<uint16_t>(id);
    thread_data.threads.emplace_back(worker_thread_loop, std::ref(worker));
  }
}

inline void reload_tablebases() {
  tb_free();
  if (!settings.use_syzygy || settings.syzygy_path.empty()) return;
  tb_init(settings.syzygy_path.c_str());
  if (!TB_LARGEST) std::exit(EXIT_FAILURE);
}

inline void reload_opening_book() {
  opening_book.clear();
  if (!settings.use_opening_book || settings.book_path.empty()) return;
  if (!opening_book.load(engine_directory / settings.book_path)) std::exit(EXIT_FAILURE);
}

inline std::vector<UciOption> build_options() {
  std::vector<UciOption> options{
      {"Hash", &settings.hash_mb, {1, 131072}, resize_hash},
      {"Threads", &settings.threads, {1, 1024}, configure_worker_threads},
      {"MultiPV", &settings.multipv, {1, MaxMoves}},
      {"UCI_Chess960", &settings.chess960},
      {"UCI_LimitStrength", &settings.limit_strength},
      {"UCI_Elo", &settings.elo, {MinUciElo, MaxUciElo}},
      {"MaxMoveTime", &settings.max_move_time, {0, 10000}},
      {"MoveOverhead", &settings.move_overhead, {0, 1000}},
      {"Ponder", &settings.ponder},
      {"MaxDepth", &settings.max_depth, {0, MaxRootDepth}},
      {"MaxNodes", &settings.max_nodes, {0, INT32_MAX}},
      {"UseSyzygy", &settings.use_syzygy, {}, reload_tablebases},
      {"SyzygyPath", &settings.syzygy_path, {}, reload_tablebases},
      {"SyzygyProbeDepth", &settings.syzygy_probe_depth, {1, 64}},
      {"SyzygyProbeLimit", &settings.syzygy_probe_limit, {1, 7}},
      {"Syzygy50MoveRule", &settings.syzygy_50_move_rule},
      {"UseOpeningBook", &settings.use_opening_book, {}, reload_opening_book},
      {"BookPath", &settings.book_path, {}, reload_opening_book},
      {"BookDepthLimit", &settings.book_depth_limit, {0, 50}},
      {"BookMinWeight", &settings.book_min_weight, {0, 1000}},
      {"PonderTimeFactor", &settings.ponder_time_factor, {0, 200}},
  };

#define STALLION_ADD_TUNABLE(name, value, lo, hi) \
  options.push_back({#name, &name, {lo, hi}, &name == &LMRBase || &name == &LMRRatio ? init_LMR : nullptr});
  STALLION_EVAL_TUNABLES(STALLION_ADD_TUNABLE)
  for (const auto &[group, values] :
       {std::pair{std::string("SeeVal"), &SeeValues}, {std::string("MatVal"), &MaterialValues}}) {
    options.push_back({group + "Pawn", &(*values)[PieceTypes::Pawn], {20, 300}});
    options.push_back({group + "Knight", &(*values)[PieceTypes::Knight], {100, 1000}});
    options.push_back({group + "Bishop", &(*values)[PieceTypes::Bishop], {100, 1000}});
    options.push_back({group + "Rook", &(*values)[PieceTypes::Rook], {200, 1500}});
    options.push_back({group + "Queen", &(*values)[PieceTypes::Queen], {400, 2500}});
  }
  STALLION_SEARCH_TUNABLES(STALLION_ADD_TUNABLE)
#undef STALLION_ADD_TUNABLE

  return options;
}

// Option names are not case sensitive.
inline const UciOption *find_option(const std::vector<UciOption> &options,
                                    const std::string &name) {
  const std::string key = to_lower(name);
  for (const UciOption &option : options) {
    if (to_lower(option.name) == key) return &option;
  }
  return nullptr;
}

// Reads "Name = value" lines and # comments. Any other line, an unknown name or
// a value that the option does not take ends the engine.
inline void load_config(const std::vector<UciOption> &options) {
  const std::filesystem::path path = engine_directory / "config.ini";
  if (!std::filesystem::exists(path)) return;

  std::ifstream file(path);
  std::string line;
  while (std::getline(file, line)) {
    line = trim(line);
    if (line.empty() || line.front() == '#') continue;
    const size_t equals = line.find('=');
    if (equals == std::string::npos) std::exit(EXIT_FAILURE);
    const std::string value = trim(line.substr(equals + 1));
    const UciOption *const option = find_option(options, trim(line.substr(0, equals)));
    if (!option) std::exit(EXIT_FAILURE);
    option->assign(value);
    if (to_lower(option->text()) != to_lower(value)) std::exit(EXIT_FAILURE);
  }
  if (!file.eof()) std::exit(EXIT_FAILURE);
}

// setoption name <name> value <value>
inline void handle_setoption(std::istringstream &args, const std::vector<UciOption> &options) {
  std::string token, name, value;
  args >> token;
  while (args >> token && token != "value") name += (name.empty() ? "" : " ") + token;
  std::getline(args, value);

  const UciOption *const option = find_option(options, name);
  if (!option) return;
  const std::string before = option->text();
  option->assign(trim(value));
  if (option->changed && option->text() != before) option->changed();
}

// position startpos|fen <fen> [moves ...]; an invalid command changes nothing.
inline void handle_position(std::istringstream &args, Position &pos, ThreadInfo &ti) {
  std::string kind, token, fen;
  args >> kind;
  while (args >> token && token != "moves") fen += token + ' ';
  if (kind == "startpos" && fen.empty()) {
    fen = StartFen;
  } else if (kind != "fen") {
    return;
  }

  Position start;
  if (!set_board(start, fen)) return;
  Position cursor = start;
  std::vector<Move> moves;
  while (args >> token) {
    moves.push_back(uci_to_internal(cursor, token));
    if (moves.back() == MoveNone) return;
    make_move(cursor, moves.back());
  }

  pos = start;
  ti.game_ply = 0;
  for (const Move move : moves) record_and_make_move(pos, ti, move);
}

// Nodes that make a search about as strong as the requested rating.
inline uint64_t elo_node_limit(int elo) noexcept {
  const double share = (elo - MinUciElo) / static_cast<double>(MaxUciElo - MinUciElo);
  return static_cast<uint64_t>(std::llround(64.0 * std::pow(10.0, share * 3.8)));
}

// Sets up the search that a go command asks for. Returns false if the opening
// book has already answered it.
inline bool handle_go(std::istringstream &args, const Position &pos, ThreadInfo &ti,
                      bool interactive) {
  if (settings.use_syzygy && !TB_LARGEST) std::exit(EXIT_FAILURE);
  if (settings.use_opening_book && !opening_book.is_loaded()) std::exit(EXIT_FAILURE);

  ti.start_time = std::chrono::steady_clock::now();
  ti.best_move_stable = false;
  ti.infinite_search = false;
  ti.root_moves.clear();
  ti.root_moves_limited = false;
  bool ponder = false;

  // The initial values stand for limits that are not given.
  int64_t wtime = -1, btime = -1, winc = 0, binc = 0, moves_to_go = 0, move_time = -1;
  int64_t depth = MaxRootDepth, nodes = INT64_MAX, mate = 0;
  const struct {
    std::string_view name;
    int64_t &value;
    int64_t lo;
    int64_t hi;
  } numbers[] = {
      {"wtime", wtime, 0, INT32_MAX},           {"btime", btime, 0, INT32_MAX},
      {"winc", winc, 0, INT32_MAX},             {"binc", binc, 0, INT32_MAX},
      {"movestogo", moves_to_go, 0, INT32_MAX}, {"movetime", move_time, 1, INT32_MAX},
      {"depth", depth, 1, MaxRootDepth},        {"nodes", nodes, 1, INT64_MAX},
      {"mate", mate, 1, MaxRootDepth / 2},
  };
  for (std::string token; args >> token;) {
    const auto number = std::find_if(std::begin(numbers), std::end(numbers),
                                     [&](const auto &item) { return item.name == token; });
    if (number != std::end(numbers)) {
      int64_t parsed = 0;
      if (args >> token && parse_int(token, parsed)) {
        number->value = std::clamp(parsed, number->lo, number->hi);
      }
    } else if (token == "infinite") {
      ti.infinite_search = true;
    } else if (token == "ponder") {
      ponder = settings.ponder;
    } else if (token == "searchmoves") {
      ti.root_moves_limited = true;
    } else if (ti.root_moves_limited) {
      const Move move = uci_to_internal(pos, token);
      if (move != MoveNone && !find_root_move(ti, move)) ti.root_moves.push_back({move, 0});
    }
  }
  const int64_t clock = pos.color == Colors::White ? wtime : btime;
  const int64_t increment = pos.color == Colors::White ? winc : binc;

  // Nobody can stop a search that was started from the command line.
  const bool ends_itself = depth < MaxRootDepth || nodes < INT64_MAX || mate > 0 ||
                           move_time >= 0 || clock >= 0;
  if (!interactive && (ti.infinite_search || ponder || !ends_itself)) std::exit(EXIT_FAILURE);

  if (!ti.root_moves_limited && !ti.infinite_search && !ponder) {
    const Move move = opening_book.pick(pos);
    if (move != MoveNone) {
      uci_printf("bestmove %s\n", internal_to_uci(move).c_str());
      return false;
    }
  }

  ti.mate_search = static_cast<int>(mate);
  ti.max_iter_depth = static_cast<int>(mate > 0 ? std::min(depth, mate * 2) : depth);
  if (settings.max_depth > 0) ti.max_iter_depth = std::min(ti.max_iter_depth, settings.max_depth);

  ti.max_nodes_searched = static_cast<uint64_t>(nodes);
  if (settings.max_nodes > 0) {
    ti.max_nodes_searched = std::min<uint64_t>(ti.max_nodes_searched, settings.max_nodes);
  }
  if (settings.limit_strength && !ti.infinite_search) {
    ti.max_nodes_searched = std::min(ti.max_nodes_searched, elo_node_limit(settings.elo));
  }

  TimeManager &limits = ti.time_manager;
  limits = TimeManager();
  if (!ti.infinite_search) {
    // Keep back what the way to the GUI may cost, but at most a tenth.
    const auto usable = [](int64_t time) {
      return static_cast<uint64_t>(
          std::max<int64_t>(1, time - std::min<int64_t>(settings.move_overhead, time / 10)));
    };
    if (move_time >= 0) {
      limits.set(usable(move_time), usable(move_time));
    } else if (clock >= 0) {
      limits.plan_clock(usable(clock), static_cast<uint64_t>(increment),
                        static_cast<int>(moves_to_go), pos.fullmove);
    }
    if (settings.max_move_time > 0) {
      const uint64_t cap = static_cast<uint64_t>(settings.max_move_time);
      limits.set(std::min(limits.opt_time, cap), std::min(limits.hard_limit, cap));
    }
  }
  limits.adaptive = move_time < 0 && limits.hard_limit != UnlimitedTime;

  thread_data.ponder_hit_time = -1;
  thread_data.pondering = ponder;
  return true;
}

inline void handle_ponderhit() {
  if (!thread_data.pondering) return;
  thread_data.ponder_hit_time = std::chrono::duration_cast<std::chrono::milliseconds>(
                                    std::chrono::steady_clock::now().time_since_epoch())
                                    .count();
  {
    std::lock_guard<std::mutex> lock(thread_data.control_mutex);
    thread_data.pondering = false;
  }
  thread_data.control_cv.notify_all();
}

inline void print_eval(const Position &pos, ThreadInfo &ti) {
  ti.nnue_state.reset_nnue(pos);
  const int raw = ti.nnue_state.evaluate(pos);
  uci_printf("NNUE raw: %d (eval: %d cp)\n", raw, raw * 100 / NormalizationFactor);
}

// Used share of the first thousand buckets, in permille.
inline void print_hashfull() {
  int used = 0;
  for (size_t i = 0; i < 1000; ++i) {
    for (const TTSlot &slot : TT.buckets[i].entries) {
      used += slot.data.load(std::memory_order_relaxed) != 0ULL;
    }
  }
  uci_printf("info hashfull %d\n", used / BucketEntries);
}

// Gives the move to the other side, which is not possible in check.
inline void flip_side(Position &pos) noexcept {
  if (get_checkers(pos)) return;
  pos.color ^= 1;
  pos.ep_square = SquareNone;
  calculate(pos);
}

// Runs one search at a time next to the command loop.
class SearchThread {
  std::thread thread_;

 public:
  template <typename Task>
  void start(Task task) {
    evaltrace_cancelled = false;
    thread_data.emit_output = true;
    thread_data.stop = false;
    thread_ = std::thread(std::move(task));
  }

  void join() {
    if (thread_.joinable()) thread_.join();
  }

  // Ends a running search, which answers only if output is still wanted.
  void halt(bool emit_output) {
    evaltrace_cancelled = true;
    {
      std::lock_guard<std::mutex> lock(thread_data.control_mutex);
      thread_data.emit_output = emit_output;
      thread_data.stop = true;
    }
    thread_data.control_cv.notify_all();
    join();
  }
};

}  // namespace detail_uci

// Reads UCI commands until "quit" or the end of the input. A search that is still
// running then is waited for, unless a GUI could have stopped it.
inline void uci(std::istream &input, bool interactive) {
  using namespace detail_uci;

  const std::vector<UciOption> options = build_options();
  load_config(options);
  resize_hash();
  configure_worker_threads();
  reload_tablebases();
  reload_opening_book();
  init_LMR();

  std::string banner = "id name Stallion EAS NNUE\nid author LegendOfCompiling\n";
  for (const UciOption &option : options) banner += option.declaration() + '\n';

  const auto main_info = std::make_unique<ThreadInfo>();
  ThreadInfo &ti = *main_info;
  Position position;
  set_board(position, StartFen);
  SearchThread search;

  const struct {
    std::string_view name;
    bool ends_search;
    std::function<void(std::istringstream &)> run;
  } commands[] = {
      {"uci", false, [&](auto &) { uci_printf("%suciok\n", banner.c_str()); }},
      {"isready", false, [&](auto &) { uci_printf("readyok\n"); }},
      {"stop", false, [&](auto &) { search.halt(true); }},
      {"ponderhit", false, [&](auto &) { handle_ponderhit(); }},
      {"setoption", true, [&](auto &args) { handle_setoption(args, options); }},
      {"ucinewgame", true,
       [&](auto &) {
         new_game(ti);
         opening_book.new_game();
         set_board(position, StartFen);
         ti.game_ply = 0;
       }},
      {"position", true, [&](auto &args) { handle_position(args, position, ti); }},
      {"go", true,
       [&](auto &args) {
         if (handle_go(args, position, ti, interactive)) {
           search.start([&] { search_position(position, ti); });
         }
       }},
      {"evaltrace", true,
       [&](auto &args) {
         uint64_t nodes = 32768;
         std::string name, value;
         if (args >> name && !(name == "nodes" && args >> value && parse_int(value, nodes) && nodes)) {
           uci_printf("info string evaltrace {\"error\":\"positive nodes required\"}\n");
           return;
         }
         search.start([&, nodes] { evaltrace(position, ti, nodes); });
       }},
      {"eval", true, [&](auto &) { print_eval(position, ti); }},
      {"d", true,
       [&](auto &) {
         print_board(position);
         uci_printf("Fen: %s\n", export_fen(position).c_str());
       }},
      {"flip", true, [&](auto &) { flip_side(position); }},
      {"hashfull", true, [&](auto &) { print_hashfull(); }},
  };

  for (std::string line; std::getline(input, line);) {
    std::istringstream args(line);
    std::string name;
    args >> name;
    if (name == "quit") break;
    for (const auto &command : commands) {
      if (command.name != name) continue;
      if (command.ends_search) search.halt(false);
      command.run(args);
    }
  }
  if (!interactive) search.join();
  search.halt(false);
}
