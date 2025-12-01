#include "aoc/day_registry.h"
#include "aoc/utils.h"

#include <algorithm>
#include <numeric>
#include <sstream>
#include <string>
#include <string_view>
#include <vector>

namespace {

const int TOTAL_LEN = 100;

std::string solve_part1(std::string_view input) {
  int point = 50;
  int ans = 0;
  for (const std::string &line : aoc::split_by(input, '\n')) {
    if (line.empty()) {
      continue;
    }
    char direction = line[0];
    int value = std::stoi(line.substr(1));
    if (direction == 'L') {
      point -= value;
      while (point < 0) {
        point += TOTAL_LEN;
      }
    } else {
      point += value;
      while (point >= TOTAL_LEN) {
        point -= TOTAL_LEN;
      }
    }
    if (point == 0) {
      ans += 1;
    }
  }
  return std::to_string(ans);
}

std::string solve_part2(std::string_view input) { return "example"; }

} // namespace

REGISTER_DAY(1, solve_part1, solve_part2);
