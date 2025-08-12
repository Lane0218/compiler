# 机器级中间表示(MIR)优化Pass的构建文件
# 负责构建所有MIR级别的代码优化模块
# MIR Optimization Passes
project(mir_passes)

set(MIR_PASS_SOURCES
    DeadMachineInstructionElimination.cpp
    MachineConstantFolding.cpp
    MachinePeephole.cpp
    MachineBlockMerging.cpp
    RegisterCoalescing.cpp
    ExpressionDecomposition.cpp
    GlobalArrayAccessOptimization.cpp
)

set(MIR_PASS_HEADERS
    ${CMAKE_SOURCE_DIR}/include/mir/passes/DeadMachineInstructionElimination.h
    ${CMAKE_SOURCE_DIR}/include/mir/passes/MachineConstantFolding.h
    ${CMAKE_SOURCE_DIR}/include/mir/passes/MachinePeephole.h
    ${CMAKE_SOURCE_DIR}/include/mir/passes/MachineBlockMerging.h
    ${CMAKE_SOURCE_DIR}/include/mir/passes/RegisterCoalescing.h
    ${CMAKE_SOURCE_DIR}/include/mir/passes/ExpressionDecomposition.h
    ${CMAKE_SOURCE_DIR}/include/mir/passes/GlobalArrayAccessOptimization.h
)

# 创建静态库
add_library(mir_passes STATIC ${MIR_PASS_SOURCES} ${MIR_PASS_HEADERS})

# 设置包含目录
target_include_directories(mir_passes 
    PUBLIC ${CMAKE_SOURCE_DIR}/include
    PRIVATE ${CMAKE_CURRENT_SOURCE_DIR}
)

# 链接依赖库
target_link_libraries(mir_passes 
    PUBLIC utils
    # 注意：不能链接mir库，因为mir库会链接mir_passes，会造成循环依赖
    # 所以mir_passes只能使用mir的头文件，不能链接mir库
)

# 编译选项
target_compile_options(mir_passes PRIVATE
    -Wall -Wextra -Wpedantic
    $<$<CONFIG:Debug>:-g -O0>
    $<$<CONFIG:Release>:-O3 -DNDEBUG>
)

# MIR Pass特定编译定义
target_compile_definitions(mir_passes PRIVATE
    MIR_PASSES_ENABLED=1
    MIR_OPTIMIZATION_LEVEL_MAX=3
)

# 设置库属性
set_target_properties(mir_passes PROPERTIES
    ARCHIVE_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/lib
    POSITION_INDEPENDENT_CODE ON
)

# 为每个优化级别定义不同的Pass组合
target_compile_definitions(mir_passes PRIVATE
    MIR_O1_PASSES="ExpressionDecomposition,MachinePeephole"
    MIR_O2_PASSES="ExpressionDecomposition,DeadMachineInstructionElimination,MachinePeephole,MachineConstantFolding"
    MIR_O3_PASSES="ExpressionDecomposition,DeadMachineInstructionElimination,MachinePeephole,MachineConstantFolding,MachineBlockMerging,RegisterCoalescing"
)
