# Visitor module - 访问者模式实现
project(visitor)

set(VISITOR_SOURCES
    SysYDecl.cpp
    SysYExp.cpp
    SysYIRGenerator.cpp
    SysYStmt.cpp
)

set(VISITOR_HEADERS
    ${CMAKE_SOURCE_DIR}/include/visitor/SymbolTable.h
    ${CMAKE_SOURCE_DIR}/include/visitor/SysYFormatter.h
    ${CMAKE_SOURCE_DIR}/include/visitor/SysYIRGenerator.h
)

# 创建静态库
add_library(visitor STATIC ${VISITOR_SOURCES} ${VISITOR_HEADERS})

# 设置包含目录
target_include_directories(visitor 
    PUBLIC ${CMAKE_SOURCE_DIR}/include
    PRIVATE ${CMAKE_CURRENT_SOURCE_DIR}
)

# 链接依赖库
target_link_libraries(visitor 
    PUBLIC 
        ir              # IR层
        utils           # 工具库
        antlr4_sysy 
        antlr4-runtime
)

# 编译选项
target_compile_options(visitor PRIVATE
    -Wall -Wextra -Wpedantic
    $<$<CONFIG:Debug>:-g -O0>
    $<$<CONFIG:Release>:-O3 -DNDEBUG>
)

# 设置库属性
set_target_properties(visitor PROPERTIES
    ARCHIVE_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/lib
    POSITION_INDEPENDENT_CODE ON
)
