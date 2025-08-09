# Utils module - 基础工具库
project(utils)

set(UTILS_SOURCES
    StringUtils.cpp
    BitVector.cpp
    Graph.cpp
    Debug.cpp
    Register.cpp
    # ParallelRuntime.c
)

set(UTILS_HEADERS
    ${CMAKE_SOURCE_DIR}/include/utils/StringUtils.h
    ${CMAKE_SOURCE_DIR}/include/utils/BitVector.h
    ${CMAKE_SOURCE_DIR}/include/utils/Graph.h
    ${CMAKE_SOURCE_DIR}/include/utils/Debug.h
    ${CMAKE_SOURCE_DIR}/include/utils/Error.h
    ${CMAKE_SOURCE_DIR}/include/utils/Register.h
    ${CMAKE_SOURCE_DIR}/include/utils/ParallelRuntime.h
)

# 创建静态库
add_library(utils STATIC ${UTILS_SOURCES} ${UTILS_HEADERS})

# 设置包含目录
target_include_directories(utils
    PUBLIC ${CMAKE_SOURCE_DIR}/include
    PRIVATE ${CMAKE_CURRENT_SOURCE_DIR}
)

# 链接pthread库（用于并行运行时）
find_package(Threads REQUIRED)
target_link_libraries(utils PRIVATE Threads::Threads)

# 编译选项
target_compile_options(utils PRIVATE
    -Wall -Wextra -Wpedantic
    $<$<CONFIG:Debug>:-g -O0>
    $<$<CONFIG:Release>:-O3 -DNDEBUG>
)

# 设置库属性
set_target_properties(utils PROPERTIES
    ARCHIVE_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/lib
    POSITION_INDEPENDENT_CODE ON
)
