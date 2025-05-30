# Codegen module - MIR层
project(codegen)

set(CODEGEN_SOURCES
    MIR.cpp
    MIRBuilder.cpp
    MIRPass.cpp
    MIROptimizer.cpp
    MIRUtils.cpp
)

set(CODEGEN_HEADERS
    ${CMAKE_SOURCE_DIR}/include/codegen/MIR.h
    ${CMAKE_SOURCE_DIR}/include/codegen/MIRBuilder.h
    ${CMAKE_SOURCE_DIR}/include/codegen/MIRPass.h
    ${CMAKE_SOURCE_DIR}/include/codegen/MIROptimizer.h
    ${CMAKE_SOURCE_DIR}/include/codegen/MIRUtils.h
)

# 创建静态库
add_library(codegen STATIC ${CODEGEN_SOURCES} ${CODEGEN_HEADERS})

# 设置包含目录
target_include_directories(codegen 
    PUBLIC ${CMAKE_SOURCE_DIR}/include
    PRIVATE ${CMAKE_CURRENT_SOURCE_DIR}
)

# 添加MIR优化Pass子目录
add_subdirectory(passes)

# 链接依赖库
target_link_libraries(codegen 
    PUBLIC utils ir mir_passes
)

# 编译选项
target_compile_options(codegen PRIVATE
    -Wall -Wextra -Wpedantic
    $<$<CONFIG:Debug>:-g -O0>
    $<$<CONFIG:Release>:-O3 -DNDEBUG>
)

# 设置库属性
set_target_properties(codegen PROPERTIES
    ARCHIVE_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/lib
    POSITION_INDEPENDENT_CODE ON
)
