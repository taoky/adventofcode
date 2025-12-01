#include "aoc/day_registry.h"

#include <map>

namespace {

using Registry = std::map<int, aoc::DayEntry>;

Registry &day_registry() {
  static Registry registry;
  return registry;
}

} // namespace

namespace aoc {

void register_day(int day, Solver part1, Solver part2) {
  day_registry()[day] = DayEntry{.part1 = part1, .part2 = part2};
}

const DayEntry *find_day(int day) {
  const auto &registry = day_registry();
  const auto it = registry.find(day);
  if (it == registry.end()) {
    return nullptr;
  }
  return &it->second;
}

std::vector<int> registered_days() {
  const auto &registry = day_registry();
  std::vector<int> days;
  days.reserve(registry.size());
  for (const auto &entry : registry) {
    days.push_back(entry.first);
  }
  return days;
}

DayRegistration::DayRegistration(int day, Solver part1, Solver part2) { register_day(day, part1, part2); }

} // namespace aoc
