# IR module - 中间表示和优化
project(ir)

set(IR_SOURCES
    IR.cpp
    IRPass.cpp
    IRPassManager.cpp
    IROptimizer.cpp
    IRUtils.cpp
)

set(IR_HEADERS
    ${CMAKE_SOURCE_DIR}/include/ir/IR.h
    ${CMAKE_SOURCE_DIR}/include/ir/IRBuilder.h
    ${CMAKE_SOURCE_DIR}/include/ir/range.h
    ${CMAKE_SOURCE_DIR}/include/ir/IRPass.h
    ${CMAKE_SOURCE_DIR}/include/ir/IRPassManager.h
    ${CMAKE_SOURCE_DIR}/include/ir/IROptimizer.h
    ${CMAKE_SOURCE_DIR}/include/ir/IRUtils.h
)

# 创建静态库
add_library(ir STATIC ${IR_SOURCES} ${IR_HEADERS})

# 设置包含目录
target_include_directories(ir 
    PUBLIC ${CMAKE_SOURCE_DIR}/include
    PRIVATE ${CMAKE_CURRENT_SOURCE_DIR}
)

# 链接依赖库
target_link_libraries(ir 
    PUBLIC utils
)

# 添加IR优化Pass子目录
add_subdirectory(passes)

# 添加IR分析子目录
add_subdirectory(analysis)

# 链接IR优化Pass库
target_link_libraries(ir PUBLIC ir_passes ir_analysis)

# 编译选项
target_compile_options(ir PRIVATE
    -Wall -Wextra -Wpedantic
    $<$<CONFIG:Debug>:-g -O0>
    $<$<CONFIG:Release>:-O3 -DNDEBUG>
)

# IR特定编译定义
target_compile_definitions(ir PRIVATE
    IR_OPTIMIZATION_ENABLED=1
)

# 设置库属性
set_target_properties(ir PROPERTIES
    ARCHIVE_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/lib
    POSITION_INDEPENDENT_CODE ON
)
