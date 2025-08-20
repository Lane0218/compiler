cmake_minimum_required(VERSION 3.19)

# cmake_policy(SET CMP0135 OLD)

set(CMAKE_DISABLE_IN_SOURCE_BUILD ON)
set(CMAKE_EXPORT_COMPILE_COMMANDS ON)

project(compiler
  VERSION 0.0.0.1
  DESCRIPTION "The SysY language compiler"
  LANGUAGES CXX
)

set(CMAKE_CXX_STANDARD 17 CACHE STRING "C++ standard to conform to")
set(CMAKE_CXX_STANDARD_REQUIRED YES)
set(CMAKE_CXX_EXTENSIONS OFF)

set(CMAKE_BUILD_TYPE "Debug")

# Set output directories
set(CMAKE_ARCHIVE_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/lib)
set(CMAKE_LIBRARY_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/lib)
set(CMAKE_RUNTIME_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/bin)

# ANTLR
set(ANTLR_EXECUTABLE "${CMAKE_SOURCE_DIR}/antlr/antlr-4.13.2-complete.jar")
set(ANTLR_RUNTIME "${CMAKE_SOURCE_DIR}/antlr/antlr4-runtime-4.13.2")

# Add ANTLR4 runtime
include_directories(${ANTLR_RUNTIME}/runtime/src)
link_directories(${ANTLR_RUNTIME}/build/runtime)

# Add include directories
include_directories(${CMAKE_SOURCE_DIR}/include/ir)
include_directories(${CMAKE_SOURCE_DIR}/include/ir/passes)
include_directories(${CMAKE_SOURCE_DIR}/include/ir/passes/loop)
include_directories(${CMAKE_SOURCE_DIR}/include/ir/analysis)
include_directories(${CMAKE_SOURCE_DIR}/include/mir)
include_directories(${CMAKE_SOURCE_DIR}/include/mir/passes)
include_directories(${CMAKE_SOURCE_DIR}/include/target)
include_directories(${CMAKE_SOURCE_DIR}/include/target/arm)
include_directories(${CMAKE_SOURCE_DIR}/include/utils)
include_directories(${CMAKE_SOURCE_DIR}/include/visitor)
include_directories(${CMAKE_SOURCE_DIR}/include/runtime)
include_directories(${CMAKE_SOURCE_DIR}/include)
include_directories(${CMAKE_BINARY_DIR}/src)

# Add subdirectories
add_subdirectory(src)

# Add runtime library
add_subdirectory(src/runtime)