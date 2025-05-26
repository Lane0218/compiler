# IR module - 中间表示
project(ir)

set(IR_SOURCES
    IR.cpp
)

set(IR_HEADERS
    ${CMAKE_SOURCE_DIR}/include/ir/IR.h
    ${CMAKE_SOURCE_DIR}/include/ir/IRBuilder.h
    ${CMAKE_SOURCE_DIR}/include/ir/range.h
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

# 编译选项
target_compile_options(ir PRIVATE
    -Wall -Wextra -Wpedantic
    $<$<CONFIG:Debug>:-g -O0>
    $<$<CONFIG:Release>:-O3 -DNDEBUG>
)

# 设置库属性
set_target_properties(ir PROPERTIES
    ARCHIVE_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/lib
    POSITION_INDEPENDENT_CODE ON
)
