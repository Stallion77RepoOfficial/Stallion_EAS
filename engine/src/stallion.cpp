#include "selfplay.h"
#include "uci.h"

#include <cstdlib>
#include <exception>
#include <filesystem>
#include <iostream>
#include <sstream>
#include <string>
#include <vector>

#if defined(__APPLE__)
#include <mach-o/dyld.h>
#elif defined(_WIN32)
#include <windows.h>
#endif

static std::filesystem::path executable_directory() {
#if defined(__APPLE__)
  uint32_t size = 0;
  _NSGetExecutablePath(nullptr, &size);
  std::vector<char> path(size);
  _NSGetExecutablePath(path.data(), &size);
  const std::filesystem::path executable = path.data();
#elif defined(_WIN32)
  std::vector<wchar_t> path(32768);
  GetModuleFileNameW(nullptr, path.data(), static_cast<DWORD>(path.size()));
  const std::filesystem::path executable = path.data();
#else
  const std::filesystem::path executable = "/proc/self/exe";
#endif
  return std::filesystem::canonical(executable).parent_path();
}

// Without arguments the engine talks UCI. "selfplay" generates training data, and
// any other arguments form one UCI command.
int main(int argc, char *argv[]) {
  try {
    engine_directory = executable_directory();
    if (!load_embedded_nnue()) return EXIT_FAILURE;

    const std::vector<std::string> args(argv + 1, argv + argc);
    if (args.empty()) {
      uci(std::cin, true);
      return EXIT_SUCCESS;
    }
    if (args[0] == "selfplay") return selfplay(args);

    std::string command;
    for (const std::string &arg : args) command += arg + ' ';
    std::istringstream input(command);
    uci(input, false);
    return EXIT_SUCCESS;
  } catch (const std::exception &) {
    return EXIT_FAILURE;
  }
}
