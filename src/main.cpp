#include "aoc/day_registry.h"
#include "aoc/utils.h"

#include <charconv>
#include <filesystem>
#include <iomanip>
#include <iostream>
#include <optional>
#include <sstream>
#include <stdexcept>
#include <string>
#include <string_view>
#include <vector>

namespace {

void print_usage(std::string_view program_name) {
  std::cerr << "Usage: " << program_name << " <day> [part] [input_path]\n"
            << "   or: " << program_name << " --list\n";
}

int parse_number(std::string_view text, std::string_view label) {
  int value = 0;
  const auto *begin = text.data();
  const auto *end = begin + text.size();
  const auto result = std::from_chars(begin, end, value);
  if (result.ec != std::errc{} || result.ptr != end) {
    throw std::runtime_error("Invalid " + std::string(label) + ": " + std::string(text));
  }
  return value;
}

std::string format_day_label(int day) {
  std::ostringstream oss;
  oss << "Day " << std::setfill('0') << std::setw(2) << day;
  return oss.str();
}

void list_known_days() {
  const auto days = aoc::registered_days();
  if (days.empty()) {
    std::cout << "No days have been registered yet.\n";
    return;
  }
  std::cout << "Registered days:";
  for (const int day : days) {
    std::cout << ' ' << std::setfill('0') << std::setw(2) << day;
  }
  std::cout << '\n';
}

} // namespace

int main(int argc, char **argv) {
  try {
    if (argc < 2) {
      print_usage(argv[0]);
      return 1;
    }

    const std::string_view command = argv[1];
    if (command == "--list" || command == "-l") {
      list_known_days();
      return 0;
    }

    const int day = parse_number(command, "day");
    std::optional<int> part;
    if (argc >= 3) {
      part = parse_number(argv[2], "part");
      if (*part != 1 && *part != 2) {
        throw std::runtime_error("Part must be either 1 or 2");
      }
    }

    const std::filesystem::path input_path = argc >= 4 ? std::filesystem::path(argv[3]) : aoc::default_input_path(day);

    if (!std::filesystem::exists(input_path)) {
      throw std::runtime_error("Input file not found: " + input_path.string());
    }

    const auto *entry = aoc::find_day(day);
    if (entry == nullptr) {
      throw std::runtime_error("Day " + std::to_string(day) + " has not been registered");
    }

    const std::string input = aoc::read_file(input_path);
    const auto run_part = [&](int part_id) {
      const auto solver = part_id == 1 ? entry->part1 : entry->part2;
      if (solver == nullptr) {
        throw std::runtime_error(format_day_label(day) + " part " + std::to_string(part_id) + " is not implemented");
      }
      const std::string result = solver(input);
      std::cout << format_day_label(day) << " part " << part_id << ": " << result << '\n';
    };

    if (part.has_value()) {
      run_part(*part);
    } else {
      run_part(1);
      run_part(2);
    }
    return 0;
  } catch (const std::exception &ex) {
    std::cerr << "Error: " << ex.what() << '\n';
    return 1;
  }
}
