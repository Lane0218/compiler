# Mir module - MIR层
project(mir)

set(MIR_SOURCES
    MIR.cpp
    MIRBuilder.cpp
    MIRPass.cpp
    MIROptimizer.cpp
    MIRUtils.cpp
)

set(MIR_HEADERS
    ${CMAKE_SOURCE_DIR}/include/mir/MIR.h
    ${CMAKE_SOURCE_DIR}/include/mir/MIRBuilder.h
    ${CMAKE_SOURCE_DIR}/include/mir/MIRPass.h
    ${CMAKE_SOURCE_DIR}/include/mir/MIROptimizer.h
    ${CMAKE_SOURCE_DIR}/include/mir/MIRUtils.h
)

# 创建静态库
add_library(mir STATIC ${MIR_SOURCES} ${MIR_HEADERS})

# 设置包含目录
target_include_directories(mir 
    PUBLIC ${CMAKE_SOURCE_DIR}/include
    PRIVATE ${CMAKE_CURRENT_SOURCE_DIR}
)

# 添加MIR优化Pass子目录
add_subdirectory(passes)

# 链接依赖库
target_link_libraries(mir 
    PUBLIC utils ir mir_passes
)

# 编译选项
target_compile_options(mir PRIVATE
    -Wall -Wextra -Wpedantic
    $<$<CONFIG:Debug>:-g -O0>
    $<$<CONFIG:Release>:-O3 -DNDEBUG>
)

# 设置库属性
set_target_properties(mir PROPERTIES
    ARCHIVE_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/lib
    POSITION_INDEPENDENT_CODE ON
)
