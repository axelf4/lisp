cmake_minimum_required(VERSION 3.31)
project(lisp C)

list(APPEND CMAKE_MODULE_PATH "${CMAKE_CURRENT_SOURCE_DIR}/cmake")

include(CheckCSourceRuns)
include(CheckIPOSupported)
include(CheckUnwindTablesGenerated)
include(GNUInstallDirs)
include(CTest)
find_package(LTTngUST 2.14.0)
find_package(cmocka 1.1.0)

set(CMAKE_C_STANDARD 23)
set(CMAKE_C_STANDARD_REQUIRED ON)

check_c_source_runs("#include <stdlib.h>
int main() { void *ptr = &&foo; goto *ptr; return EXIT_FAILURE; foo: }"
  HAVE_COMPUTED_GOTO)
check_c_source_runs([[int main() { register int x __asm__ ("rbp");
  __asm__ volatile ("xor %%ebp, %%ebp" : "=r" (x)); }]] HAVE_GENERAL_PURPOSE_RBP)
if(NOT HAVE_GENERAL_PURPOSE_RBP)
  set(preserve_frame_pointer TRUE)
endif()
check_unwind_tables_generated(HAVE_UNWIND_TABLES)
if(NOT (HAVE_UNWIND_TABLES AND CMAKE_C_COMPILER_ID STREQUAL "GNU"))
  set(default_use_sjlj TRUE)
endif()

set(LG_PAGE "Detect" CACHE STRING "Explicit log2 page size; \"Detect\" or \"Dynamic\".")
option(USE_SJLJ "Use setjmp/longjmp exception handling." ${default_use_sjlj})
option(WITH_JIT "Enable just-in-time compilation." ON)
option(PRESERVE_FRAME_POINTER "Disable RBP usage as a general-purpose register."
  ${preserve_frame_pointer})
option(WITH_TRACING "Enable tracing instrumentation." ${LTTngUST_FOUND})
option(WITH_CHECKPOINT_RESTORE "Enable checkpoint/restore." ${LINUX})
option(WITH_FUZZ "Enable building fuzzers.")

check_ipo_supported(RESULT ipo_supported)
if(ipo_supported)
  set(CMAKE_INTERPROCEDURAL_OPTIMIZATION_RELEASE TRUE)
endif()

add_compile_definitions(_POSIX_C_SOURCE=200809L)
if(CMAKE_C_COMPILER_ID STREQUAL "GNU")
  add_compile_options(-masm=intel -Wall -Wextra -Wpedantic
    -Wnull-dereference -Wcast-align=strict -Wwrite-strings -Wformat=2)
endif()

if(LG_PAGE STREQUAL "Detect")
  set(_source "#include <stdbit.h>
#include <stdio.h>
#include <unistd.h>
int main() { printf(\"%u\", stdc_trailing_zeros((size_t) sysconf(_SC_PAGESIZE))); }")
  try_run(GETPAGESIZE_EXITCODE GETPAGESIZE_COMPILED
    SOURCE_FROM_VAR "src.c" _source RUN_OUTPUT_VARIABLE LG_PAGE)
  if(NOT (GETPAGESIZE_COMPILED AND GETPAGESIZE_EXITCODE EQUAL 0))
    message(FATAL_ERROR "Failed to detect page size.")
  endif()
endif()

if(WITH_CHECKPOINT_RESTORE)
  add_library(restore MODULE src/criu.c)
  target_compile_definitions(restore PRIVATE IS_RESTORER_DSO)
  target_compile_options(restore PRIVATE -ffreestanding)
  target_link_options(restore PRIVATE -nostdlib)

  install(TARGETS restore LIBRARY DESTINATION ${CMAKE_INSTALL_LIBDIR} NAMELINK_SKIP)
endif()

add_executable(lisp_codegen EXCLUDE_FROM_ALL src/lisp_codegen.c)
target_include_directories(lisp_codegen PRIVATE include)
add_custom_command(
  OUTPUT ${PROJECT_BINARY_DIR}/lisp_generated.h
  COMMAND lisp_codegen ${PROJECT_BINARY_DIR}/lisp_generated.h
  DEPENDS lisp_codegen VERBATIM CODEGEN)

add_library(lisplib OBJECT src/gc.c src/lisp.c src/lread.c src/vm.c src/rope.c src/util.c
  $<$<CONFIG:Release>:${PROJECT_BINARY_DIR}/lisp_generated.h>
  $<$<BOOL:${WITH_JIT}>:src/jit.c>
  $<$<BOOL:${WITH_CHECKPOINT_RESTORE}>:src/criu.c>
  $<$<BOOL:${WITH_TRACING}>:src/lisp_tracepoint.c>)
target_compile_definitions(lisplib PUBLIC
  $<IF:$<STREQUAL:${LG_PAGE},Dynamic>,,LG_PAGE=${LG_PAGE}>
  $<$<CONFIG:Release>:LISP_GENERATED_FILE="${PROJECT_BINARY_DIR}/lisp_generated.h">
  ENABLE_JIT=$<BOOL:${WITH_JIT}>
  ENABLE_CHECKPOINT_RESTORE=$<BOOL:${WITH_CHECKPOINT_RESTORE}>)
target_compile_definitions(lisplib PRIVATE
  HAVE_COMPUTED_GOTO=$<BOOL:${HAVE_COMPUTED_GOTO}>
  PRESERVE_FRAME_POINTER=$<BOOL:${PRESERVE_FRAME_POINTER}>
  ENABLE_TRACING=$<BOOL:${WITH_TRACING}>
  LIBRESTORE_SO="${CMAKE_INSTALL_FULL_LIBDIR}/${CMAKE_SHARED_LIBRARY_PREFIX}restore${CMAKE_SHARED_LIBRARY_SUFFIX}"
  USE_SJLJ=$<BOOL:${USE_SJLJ}>)
target_include_directories(lisplib PUBLIC include)
target_include_directories(lisplib PRIVATE src)
target_link_libraries(lisplib PRIVATE $<$<BOOL:${WITH_TRACING}>:LTTng::UST>)
set_target_properties(lisplib PROPERTIES PUBLIC_HEADER include/lisp.h)

if(USE_SJLJ AND CMAKE_C_COMPILER_ID STREQUAL "GNU")
  target_compile_options(lisplib PUBLIC -fno-exceptions -fno-asynchronous-unwind-tables)
endif()

add_executable(lisp src/main.c)
target_compile_definitions(lisp PRIVATE DATADIR="${CMAKE_INSTALL_DATADIR}")
target_link_libraries(lisp lisplib)

if(BUILD_TESTING)
  add_test(NAME lisp_test COMMAND lisp --script ${CMAKE_CURRENT_SOURCE_DIR}/test/test.lisp)

  add_executable(unittest test/test.c src/phf.c)
  target_include_directories(unittest PRIVATE src)
  target_link_libraries(unittest cmocka::cmocka lisplib)
  add_test(NAME unittest COMMAND unittest)

  add_executable(heap_fuzz test/heap_fuzz.c)
  target_include_directories(heap_fuzz PRIVATE include src)
  add_test(NAME heap_fuzz COMMAND heap_fuzz)

  function(add_fuzzer target corpus_dir unit_test_name)
    target_include_directories(${target} PRIVATE src)
    target_link_libraries(${target} lisplib)
    if(WITH_FUZZ)
      set_target_properties(${target} PROPERTIES LINK_FLAGS "-fsanitize=fuzzer")
    else()
      target_sources(${target} PRIVATE test/fuzz_main.c)
      target_link_libraries(${target} cmocka::cmocka)
      file(GLOB corpus ${corpus_dir}/*)
      get_target_property(test_name ${target} NAME)
      add_test(NAME ${test_name} COMMAND ${target} ${corpus} COMMAND_EXPAND_LISTS)
    endif()
  endfunction()

  add_executable(lread_fuzz test/lread_fuzz.c)
  add_fuzzer(lread_fuzz test/lread_corpus lread_test)
endif()

install(TARGETS lisplib lisp)
install(FILES lisp-gdb.py TYPE BIN RENAME $<TARGET_FILE_NAME:lisp>-gdb.py)
install(FILES lisp.1 DESTINATION ${CMAKE_INSTALL_MANDIR}/man1)
install(DIRECTORY lisp TYPE DATA)
