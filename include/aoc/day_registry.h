#ifndef AOC_DAY_REGISTRY_H
#define AOC_DAY_REGISTRY_H

#include <string>
#include <string_view>
#include <vector>

namespace aoc {

using Solver = std::string (*)(std::string_view input);

struct DayEntry {
  Solver part1;
  Solver part2;
};

void register_day(int day, Solver part1, Solver part2);
const DayEntry *find_day(int day);
std::vector<int> registered_days();

class DayRegistration {
public:
  DayRegistration(int day, Solver part1, Solver part2);
};

} // namespace aoc

#define AOC_UNIQUE_DAY_NAME(counter) AOC_UNIQUE_DAY_NAME_IMPL(counter)
#define AOC_UNIQUE_DAY_NAME_IMPL(counter) aoc_day_registration_##counter

#define REGISTER_DAY(day, part1, part2)                                                                                \
  static const ::aoc::DayRegistration AOC_UNIQUE_DAY_NAME(__COUNTER__)(day, part1, part2)

#endif // AOC_DAY_REGISTRY_H
