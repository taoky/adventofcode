# Advent of Code C++ Skeleton

This repository contains a Meson-based C++23 starter workspace for solving [Advent of Code](https://adventofcode.com) puzzles. It provides a single CLI binary that discovers and runs registered day implementations, along with a reproducible development environment powered by Nix and a few quality-of-life integrations (clang-format, clang-tidy, include-what-you-use).

## Getting started

1. Install Nix and enable the `flakes` feature.
2. Enter the shell that bundles clang, Meson, Ninja, `clang-format`, `clang-tidy`, and `include-what-you-use`:

   ```bash
   nix develop
   ```

   > The lock file is intentionally omitted. Run `nix flake lock` if you want to pin `nixpkgs` immediately.

3. Configure and build with Meson:

   ```bash
   meson setup build
   meson compile -C build
   ```

4. Run a solution (defaults to `inputs/dayXX.txt` and executes both parts):

   ```bash
   ./build/adventofcode 1
   ./build/adventofcode 2 1 inputs/day02-sample.txt
   ./build/adventofcode --list   # print all registered days
   ```

5. Execute the smoke test (`meson test -C build`) which ensures the binary can list registered days.

## Project layout

- `include/aoc` – shared headers (`day_registry.h`, `utils.h`).
- `src` – CLI entry point plus shared infrastructure (`day_registry.cpp`, `utils.cpp`).
- `days` – one translation unit per AoC day; each registers itself via the `REGISTER_DAY` macro.
- `inputs` – puzzle inputs (`inputs/dayXX.txt` by default).

## Adding a new day

1. Create `days/dayXX.cpp` (copy `days/day01.cpp` as a reference).
2. Implement two functions with the signature `std::string(std::string_view)` and register them:

   ```cpp
   #include "aoc/day_registry.h"

   std::string solve_part1(std::string_view input) { /* ... */ }
   std::string solve_part2(std::string_view input) { /* ... */ }

   REGISTER_DAY(5, solve_part1, solve_part2);
   ```

3. Put your input under `inputs/dayXX.txt` or pass a custom path on the command line.

The build automatically adds every `days/*.cpp` file, so no extra Meson changes are needed as you add more puzzles.

## Quality tooling

- `meson compile -C build format` – format all sources/headers via `clang-format`.
- `meson compile -C build clang-tidy` – run clang-tidy for every translation unit using the generated `compile_commands.json`.
- `meson compile -C build iwyu` – run `iwyu_tool` over the project (requires `include-what-you-use` to be installed).

All relevant configuration lives in `.clang-format` and `.clang-tidy`.

## Pre-commit hooks

The repo ships with a `.pre-commit-config.yaml` that runs `clang-format`, `clang-tidy`, `cppcheck`, `cpplint`, and `include-what-you-use`. Enable it after entering the Nix shell:

```bash
pre-commit install
```

> The linting hooks rely on `build/compile_commands.json`, so make sure `meson setup build` has already run before invoking them (either manually or via `pre-commit run --all-files`).
