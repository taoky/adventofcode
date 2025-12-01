project(
  'adventofcode',
  'cpp',
  version : '0.1',
  meson_version : '>= 1.3.0',
  default_options : [
    'warning_level=3',
    'cpp_std=c++23',
    'b_ndebug=if-release',
  ],
)

inc = include_directories('include')

dependencies = []

core_sources = files(
  'src/day_registry.cpp',
  'src/main.cpp',
  'src/utils.cpp',
)

header_files = files(
  'include/aoc/day_registry.h',
  'include/aoc/utils.h',
)

python3 = find_program('python3', 'python', required : false)
day_sources = []
if python3.found()
  day_glob_cmd = 'import glob; print("\\n".join(sorted(glob.glob("days/*.cpp"))))'
  day_list = run_command(python3, '-c', day_glob_cmd, check : true).stdout().strip()
  if day_list != ''
    foreach path : day_list.split('\n')
      day_sources += files(path)
    endforeach
  endif
else
  warning('Python not found; please add new day sources to meson.build manually.')
endif
source_files = core_sources + day_sources

exe = executable(
  'adventofcode',
  source_files,
  include_directories : inc,
  install : true,
  dependencies : dependencies,
)

test('list-days', exe, args : ['--list'])

clang_format = find_program('clang-format', required : false)
if clang_format.found()
  run_target('format', command : [clang_format, '-i'] + source_files + header_files)
endif

clang_tidy = find_program('clang-tidy', required : false)
if clang_tidy.found()
  run_target('clang-tidy', command : [clang_tidy, '-p', meson.current_build_dir()] + source_files)
endif

iwyu_tool = find_program('iwyu_tool.py', 'iwyu_tool', required : false)
if iwyu_tool.found()
  run_target('iwyu', command : [iwyu_tool, '-p', meson.current_build_dir()])
endif
