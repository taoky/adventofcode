#ifndef AOC_UTILS_H
#define AOC_UTILS_H

#include <filesystem>
#include <string>
#include <vector>

namespace aoc {

std::string read_file(const std::filesystem::path &filepath);
std::filesystem::path default_input_path(int day);
std::vector<std::string> split_by(std::string_view str, char delimiter) noexcept;

} // namespace aoc

#endif // AOC_UTILS_H
