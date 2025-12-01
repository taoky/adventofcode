#include "aoc/day_registry.h"

#include <algorithm>
#include <numeric>
#include <sstream>
#include <string>
#include <string_view>
#include <vector>

namespace {

std::vector<int> parse_numbers(std::string_view input) {
  std::vector<int> numbers;
  std::istringstream stream{std::string(input)};
  std::string line;
  while (std::getline(stream, line)) {
    if (line.empty()) {
      continue;
    }
    numbers.push_back(std::stoi(line));
  }
  return numbers;
}

std::string solve_part1(std::string_view input) { return "example answer"; }

std::string solve_part2(std::string_view input) { return "example answer"; }

} // namespace

REGISTER_DAY(1, solve_part1, solve_part2);
