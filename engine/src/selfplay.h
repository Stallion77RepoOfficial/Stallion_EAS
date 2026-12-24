#pragma once

#include "sbin_format.h"
#include "search.h"

#include <algorithm>
#include <chrono>
#include <cstdlib>
#include <exception>
#include <filesystem>
#include <fstream>
#include <iostream>
#include <iterator>
#include <random>
#include <stdexcept>
#include <string>
#include <string_view>
#include <unordered_map>
#include <unordered_set>
#include <variant>
#include <vector>

namespace detail_selfplay {

struct Options {
  uint64_t games = 100;
  uint64_t nodes = 1000;
  uint64_t seed = 1;
  uint64_t stride = 1;       // distance between the seeds of two games
  uint64_t max_moves = 160;  // longer games have no result and are dropped
  int depth = MaxRootDepth;
  int opening_min = 4;       // random moves of each side before the first search
  int opening_max = 8;
  double random_chance = 0;  // share of searched moves replaced by random ones
  std::string output;
  std::string book;          // starting positions, one FEN per line
};

inline Options parse_options(const std::vector<std::string> &args) {
  Options options;
  const struct {
    std::string_view name;
    std::variant<uint64_t *, int *, double *, std::string *> value;
  } known[] = {
      {"--games", &options.games},
      {"--nodes", &options.nodes},
      {"--seed", &options.seed},
      {"--stride", &options.stride},
      {"--max-moves", &options.max_moves},
      {"--depth", &options.depth},
      {"--opening-min", &options.opening_min},
      {"--opening-max", &options.opening_max},
      {"--random-chance", &options.random_chance},
      {"--output", &options.output},
      {"--book", &options.book},
  };
  const auto read = [](const std::string &text, auto *value) {
    using Value = std::remove_pointer_t<decltype(value)>;
    if constexpr (std::is_same_v<Value, std::string>) {
      *value = text;
      return true;
    } else if constexpr (std::is_same_v<Value, double>) {
      char *end = nullptr;
      *value = std::strtod(text.c_str(), &end);
      return !text.empty() && *end == '\0';
    } else {
      return parse_int(text, *value);
    }
  };

  for (size_t i = 1; i < args.size(); i += 2) {
    const auto option = std::find_if(std::begin(known), std::end(known),
                                     [&](const auto &item) { return item.name == args[i]; });
    if (option == std::end(known)) throw std::runtime_error("unknown option " + args[i]);
    if (i + 1 == args.size() ||
        !std::visit([&](auto *value) { return read(args[i + 1], value); }, option->value)) {
      throw std::runtime_error("invalid value for " + args[i]);
    }
  }
  if (!options.games || !options.nodes || !options.stride || !options.max_moves ||
      options.max_moves > INT32_MAX || options.depth < 1 || options.depth > MaxRootDepth ||
      options.opening_min < 0 || options.opening_min > options.opening_max ||
      options.opening_max > INT32_MAX / 2 || options.random_chance < 0 ||
      options.random_chance > 1 || options.output.empty()) {
    throw std::runtime_error("invalid options");
  }
  return options;
}

inline std::vector<std::string> read_lines(const std::string &path) {
  std::ifstream file(path);
  std::vector<std::string> lines;
  for (std::string line; std::getline(file, line);) {
    if (!line.empty()) lines.push_back(line);
  }
  if (lines.empty()) throw std::runtime_error("no positions in " + path);
  return lines;
}

struct Game {
  std::vector<PackedPosition> records;
  std::vector<size_t> random;  // records after which a random move was played
  int result = -1;  // label for White, or -1 if the game was not finished
  const char *reason = "";
};

// Result and reason of a position in which the game is over.
inline bool is_over(const Position &pos, int legal_count, unsigned repetitions, Game &game) {
  if (legal_count == 0 && get_checkers(pos)) {
    game.result = pos.color == Colors::White ? 0 : 65535;
    game.reason = "mate";
  } else if (legal_count == 0) {
    game.result = 32768;
    game.reason = "stalemate";
  } else if (material_draw(pos) || pos.halfmoves >= 100 || repetitions >= 3) {
    game.result = 32768;
    game.reason = "draw";
  }
  return game.result >= 0;
}

struct Totals {
  uint64_t completed = 0;
  uint64_t discarded = 0;
  uint64_t positions = 0;
  uint64_t searches = 0;
  uint64_t searched_nodes = 0;
};

inline Game play_game(const Options &options, const std::vector<std::string> &book,
                      uint64_t seed, ThreadInfo &ti, Totals &totals) {
  std::mt19937_64 rng(seed);
  new_game(ti);
  ti.game_ply = 0;
  Position pos;
  if (!set_board(pos, book.empty() ? StartFen : book[rng() % book.size()])) {
    throw std::runtime_error("invalid starting position");
  }
  uint64_t random_plies = 0;
  if (book.empty()) {
    random_plies = 2 * static_cast<uint64_t>(std::uniform_int_distribution<int>(
                           options.opening_min, options.opening_max)(rng));
  }

  Game game;
  std::unordered_map<uint64_t, unsigned> repetitions;
  std::unordered_set<uint64_t> recorded;
  for (uint64_t ply = 0;; ++ply) {
    std::array<Move, MaxMoves> legal;
    const int count = legal_movegen(pos, legal.data());
    if (is_over(pos, count, ++repetitions[pos.zobrist_key], game)) return game;
    if (ply == options.max_moves * 2) return game;
    if (ply < random_plies) {
      record_and_make_move(pos, ti, legal[rng() % count]);
      continue;
    }

    thread_data.stop = false;
    search_position(pos, ti);
    ++totals.searches;
    totals.searched_nodes += ti.nodes;

    const int score = ti.best_scores[0];
    if (score != ScoreNone && recorded.insert(pos.zobrist_key).second) {
      const int cp = std::abs(score) < MateThreshold ? score : (score > 0 ? 2000 : -2000);
      PackedPosition &record = game.records.emplace_back(pack_position(pos));
      record.eval = pos.color == Colors::White ? cp : -cp;
    }
    const bool random_move =
        std::generate_canonical<double, 53>(rng) < options.random_chance;
    if (random_move && !game.records.empty()) game.random.push_back(game.records.size() - 1);
    record_and_make_move(pos, ti, random_move ? legal[rng() % count] : ti.best_moves[0]);
  }
}

}  // namespace detail_selfplay

// Writes the positions of games of the engine against itself, searched exactly as
// in UCI games, and reports the totals as JSON. The .games file names the seed,
// first record, record count, result and end of every game, and the records of
// that game, counted from 0, after which a random move was played.
inline int selfplay(const std::vector<std::string> &args) {
  using namespace detail_selfplay;
  try {
    const Options options = parse_options(args);
    std::vector<std::string> book;
    if (!options.book.empty()) book = read_lines(options.book);

    const std::string partial = options.output + ".partial";
    if (std::filesystem::exists(options.output) || std::filesystem::exists(partial)) {
      throw std::runtime_error("output already exists");
    }
    std::ofstream dataset, index;
    dataset.exceptions(std::ios::failbit | std::ios::badbit);
    index.exceptions(std::ios::failbit | std::ios::badbit);
    dataset.open(partial, std::ios::binary);
    index.open(partial + ".games");
    const SbinHeader header;
    dataset.write(reinterpret_cast<const char *>(&header), sizeof(header));

    init_LMR();
    TT.resize(16);
    thread_data.emit_output = false;
    const auto ti = std::make_unique<ThreadInfo>();
    ti->max_iter_depth = options.depth;
    ti->max_nodes_searched = options.nodes;

    const auto start = std::chrono::steady_clock::now();
    Totals totals;
    for (uint64_t number = 0; number < options.games; ++number) {
      const uint64_t seed = options.seed + number * options.stride;
      Game game = play_game(options, book, seed, *ti, totals);
      if (game.result < 0 || game.records.empty()) {
        ++totals.discarded;
        continue;
      }
      for (PackedPosition &record : game.records) record.wdl = record.stored_wdl = game.result;
      dataset.write(reinterpret_cast<const char *>(game.records.data()),
                    static_cast<std::streamsize>(game.records.size() * sizeof(PackedPosition)));
      index << seed << ' ' << totals.positions << ' ' << game.records.size() << ' '
            << game.result << ' ' << game.reason;
      for (const size_t record : game.random) index << ' ' << record;
      index << '\n';
      totals.positions += game.records.size();
      ++totals.completed;
    }
    dataset.close();
    index.close();
    std::filesystem::rename(partial, options.output);
    std::filesystem::rename(partial + ".games", options.output + ".games");

    const double seconds =
        std::chrono::duration<double>(std::chrono::steady_clock::now() - start).count();
    std::cout << "{\"cp_units\":\"nnue_raw\",\"completed\":" << totals.completed
              << ",\"discarded\":" << totals.discarded << ",\"positions\":" << totals.positions
              << ",\"searches\":" << totals.searches
              << ",\"searched_nodes\":" << totals.searched_nodes << ",\"seconds\":" << seconds
              << ",\"positions_per_second\":" << totals.positions / seconds << "}\n";
    return EXIT_SUCCESS;
  } catch (const std::exception &error) {
    std::cerr << "selfplay: " << error.what() << '\n';
    return EXIT_FAILURE;
  }
}
