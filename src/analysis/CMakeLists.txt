# Analysis module - 分析Pass
project(analysis)

set(ANALYSIS_SOURCES
    AnalysisPass.cpp
    LivenessAnalysis.cpp
    IRLivenessAnalysis.cpp
    DataFlowAnalysis.cpp
    InterferenceGraph.cpp
    ControlFlowGraph.cpp
)

set(ANALYSIS_HEADERS
    ${CMAKE_SOURCE_DIR}/include/analysis/AnalysisPass.h
    ${CMAKE_SOURCE_DIR}/include/analysis/LivenessAnalysis.h
    ${CMAKE_SOURCE_DIR}/include/analysis/IRLivenessAnalysis.h
    ${CMAKE_SOURCE_DIR}/include/analysis/DataFlowAnalysis.h
    ${CMAKE_SOURCE_DIR}/include/analysis/InterferenceGraph.h
    ${CMAKE_SOURCE_DIR}/include/analysis/ControlFlowGraph.h
)

# 创建静态库
add_library(analysis STATIC ${ANALYSIS_SOURCES} ${ANALYSIS_HEADERS})

# 设置包含目录
target_include_directories(analysis 
    PUBLIC ${CMAKE_SOURCE_DIR}/include
    PRIVATE ${CMAKE_CURRENT_SOURCE_DIR}
)

# 链接依赖库
target_link_libraries(analysis 
    PUBLIC mir utils
)

# 编译选项
target_compile_options(analysis PRIVATE
    -Wall -Wextra -Wpedantic
    $<$<CONFIG:Debug>:-g -O0>
    $<$<CONFIG:Release>:-O3 -DNDEBUG>
)

# 设置库属性
set_target_properties(analysis PROPERTIES
    ARCHIVE_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/lib
    POSITION_INDEPENDENT_CODE ON
)
