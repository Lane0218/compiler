# ARM Target module - ARM架构实现
project(arm_target)

set(ARM_SRCS
    ARM.cpp
    ARMAsmPrinter.cpp
    ARMInstrSelect.cpp
    ARMInstruction.cpp
    ARMInstructionSet.cpp
    # 新的两阶段优化架构
    ARMOptimizationManager.cpp
    ARMPreRegAllocOptimizer.cpp
    ARMPostRegAllocOptimizer.cpp
    # 寄存器分配前优化Pass
    passes/preOpt/ARMPreRegAllocInstructionCombining.cpp
    passes/preOpt/ARMInstructionScheduling.cpp
    # 寄存器分配后优化Pass
    passes/postOpt/ARMPostRegAllocInstructionCombining.cpp
    passes/postOpt/ARMLoopPrefetchOptimization.cpp
    # 分析和寄存器分配模块（保留）
    passes/analysis/ARMAnalysisInfo.cpp
    passes/analysis/ARMControlFlowAnalysis.cpp
    passes/analysis/ARMLivenessAnalysis.cpp
    passes/ARMRegisterAllocator.cpp
)

add_library(arm_target STATIC ${ARM_SRCS})
target_link_libraries(arm_target mir utils)

# 编译选项
target_compile_options(arm_target PRIVATE
    -Wall -Wextra -Wpedantic
    $<$<CONFIG:Debug>:-g -O0>
    $<$<CONFIG:Release>:-O3 -DNDEBUG>
)

# ARM特定编译定义
target_compile_definitions(arm_target PRIVATE
    ARM_TARGET_ENABLED=1
    TARGET_ARM=1
)

# 设置库属性
set_target_properties(arm_target PROPERTIES
    ARCHIVE_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/lib
    POSITION_INDEPENDENT_CODE ON
)
