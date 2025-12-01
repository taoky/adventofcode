#include "aoc/utils.h"

#include <fstream>
#include <iomanip>
#include <limits>
#include <sstream>
#include <stdexcept>
#include <string>
#include <string_view>
#include <vector>

namespace aoc {

std::string read_file(const std::filesystem::path &filepath) {
  std::ifstream in(filepath, std::ios::binary);
  if (!in) {
    throw std::runtime_error("Could not open file: " + filepath.string());
  }
  const auto file_size = std::filesystem::file_size(filepath);
  std::string contents;
  contents.resize(static_cast<std::size_t>(file_size));
  if (contents.size() > static_cast<std::size_t>(std::numeric_limits<std::streamsize>::max())) {
    throw std::runtime_error("File is too large to read into memory: " + filepath.string());
  }
  in.read(contents.data(), static_cast<std::streamsize>(contents.size()));
  if (!in) {
    throw std::runtime_error("Error reading file: " + filepath.string());
  }
  return contents;
}

std::filesystem::path default_input_path(int day) {
  if (day < 0) {
    throw std::runtime_error("Day must be positive");
  }
  std::ostringstream oss;
  oss << "inputs/day" << std::setfill('0') << std::setw(2) << day << ".txt";
  return std::filesystem::path{oss.str()};
}

std::vector<std::string> split_by(std::string_view str, char delimiter) noexcept {
  std::vector<std::string> parts;
  std::size_t start = 0;
  while (true) {
    const auto end = str.find(delimiter, start);
    if (end == std::string_view::npos) {
      parts.emplace_back(str.substr(start));
      break;
    }
    parts.emplace_back(str.substr(start, end - start));
    start = end + 1;
  }
  return parts;
}

} // namespace aoc
