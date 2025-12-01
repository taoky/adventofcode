#ifndef AOC_UTILS_H
#define AOC_UTILS_H

#include <filesystem>
#include <string>

namespace aoc {

std::string read_file(const std::filesystem::path &filepath);
std::filesystem::path default_input_path(int day);

} // namespace aoc

#endif // AOC_UTILS_H
