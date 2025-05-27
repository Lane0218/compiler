# Target module - 目标架构支持
project(target)

set(TARGET_SOURCES
    TargetInfo.cpp
    TargetRegistry.cpp
)

set(TARGET_HEADERS
    ${CMAKE_SOURCE_DIR}/include/target/TargetInfo.h
    ${CMAKE_SOURCE_DIR}/include/target/TargetRegistry.h
)

# 创建静态库
add_library(target STATIC ${TARGET_SOURCES} ${TARGET_HEADERS})

# 设置包含目录
target_include_directories(target 
    PUBLIC ${CMAKE_SOURCE_DIR}/include
    PRIVATE ${CMAKE_CURRENT_SOURCE_DIR}
)

# 链接依赖库
target_link_libraries(target 
    PUBLIC codegen utils
)

# 添加ARM目标子目录
add_subdirectory(arm)

# 链接ARM目标库
target_link_libraries(target PUBLIC arm_target)

# 编译选项
target_compile_options(target PRIVATE
    -Wall -Wextra -Wpedantic
    $<$<CONFIG:Debug>:-g -O0>
    $<$<CONFIG:Release>:-O3 -DNDEBUG>
)

# 设置库属性
set_target_properties(target PROPERTIES
    ARCHIVE_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/lib
    POSITION_INDEPENDENT_CODE ON
)
