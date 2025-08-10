# IR Analysis module - IR分析Pass
project(ir_analysis)

set(IR_ANALYSIS_SOURCES
    IRLivenessAnalysis.cpp
    DominatorTree.cpp
    LoopAnalysis.cpp
    # ParallelizabilityAnalysis.cpp  # 暂时禁用，等待修复编译错误
)

set(IR_ANALYSIS_HEADERS
    ${CMAKE_SOURCE_DIR}/include/ir/analysis/DominatorTree.h
    ${CMAKE_SOURCE_DIR}/include/ir/analysis/IRLivenessAnalysis.h
    ${CMAKE_SOURCE_DIR}/include/ir/analysis/LoopAnalysis.h
    ${CMAKE_SOURCE_DIR}/include/ir/passes/Parallelization/ParallelizabilityAnalysis.h
)

# 创建静态库
add_library(ir_analysis STATIC ${IR_ANALYSIS_SOURCES} ${IR_ANALYSIS_HEADERS})

# 设置包含目录
target_include_directories(ir_analysis 
    PUBLIC ${CMAKE_SOURCE_DIR}/include
    PRIVATE ${CMAKE_CURRENT_SOURCE_DIR}
)

# 链接依赖库
target_link_libraries(ir_analysis 
    PUBLIC utils
)

# 编译选项
target_compile_options(ir_analysis PRIVATE
    -Wall -Wextra -Wpedantic
    $<$<CONFIG:Debug>:-g -O0>
    $<$<CONFIG:Release>:-O3 -DNDEBUG>
)

# 设置库属性
set_target_properties(ir_analysis PROPERTIES
    ARCHIVE_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/lib
    POSITION_INDEPENDENT_CODE ON
) 