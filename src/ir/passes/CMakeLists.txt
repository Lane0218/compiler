# IR Optimization Passes
project(ir_passes)

set(IR_PASSES_SOURCES
    DeadCodeElimination.cpp
    CommonSubexpressionElimination.cpp
    FunctionInlining.cpp
    MemoryOptimization.cpp
    SimplifyInstructions.cpp
    Mem2Reg.cpp
    IRUtils.cpp
    SCCP.cpp
    ConstantPropagation.cpp
    SimplifyCFG.cpp
    ArrayStoreToLoad.cpp
    GlobalLoadStoreOptimization.cpp
    TailRecursionElimination.cpp
    # 添加原本在loop目录下的文件
    LoopLICM.cpp
    LoopStrengthReduction.cpp
    LoopOptimization.cpp
    LoopUnrolling.cpp
    LoopInterchange.cpp
    # 添加并行化Pass（暂时禁用有编译错误的文件）
    Parallelization/LoopSimplify.cpp
    Parallelization/LoopBodyExtract.cpp
    Parallelization/LoopParallel.cpp
    Parallelization/LoopSplit.cpp
)

set(IR_PASSES_HEADERS
    ${CMAKE_SOURCE_DIR}/include/ir/passes/DeadCodeElimination.h
    ${CMAKE_SOURCE_DIR}/include/ir/passes/CommonSubexpressionElimination.h
    ${CMAKE_SOURCE_DIR}/include/ir/passes/Mem2Reg.h
    ${CMAKE_SOURCE_DIR}/include/ir/passes/SCCP.h
    ${CMAKE_SOURCE_DIR}/include/ir/passes/ConstantPropagation.h
    ${CMAKE_SOURCE_DIR}/include/ir/passes/IRUtils.h
    ${CMAKE_SOURCE_DIR}/include/ir/passes/FunctionInlining.h
    ${CMAKE_SOURCE_DIR}/include/ir/passes/MemoryOptimization.h
    ${CMAKE_SOURCE_DIR}/include/ir/passes/SimplifyInstructions.h
    ${CMAKE_SOURCE_DIR}/include/ir/passes/SimplifyCFG.h
    ${CMAKE_SOURCE_DIR}/include/ir/passes/ArrayStoreToLoad.h
    ${CMAKE_SOURCE_DIR}/include/ir/passes/GlobalLoadStoreOptimization.h
    ${CMAKE_SOURCE_DIR}/include/ir/passes/TailRecursionElimination.h
    # 添加原本在loop目录下的头文件
    ${CMAKE_SOURCE_DIR}/include/ir/passes/LoopLICM.h
    ${CMAKE_SOURCE_DIR}/include/ir/passes/LoopStrengthReduction.h
    ${CMAKE_SOURCE_DIR}/include/ir/passes/LoopOptimization.h
    ${CMAKE_SOURCE_DIR}/include/ir/passes/LoopInterchange.h
    # 添加并行化Pass头文件（暂时禁用有编译错误的文件）
    ${CMAKE_SOURCE_DIR}/include/ir/passes/Parallelization/LoopSimplify.h
    ${CMAKE_SOURCE_DIR}/include/ir/passes/Parallelization/LoopBodyExtract.h
    ${CMAKE_SOURCE_DIR}/include/ir/passes/Parallelization/LoopSplit.h
    ${CMAKE_SOURCE_DIR}/include/ir/passes/Parallelization/LoopParallel.h  # 暂时禁用
)

set(IR_PASSES_SOURCES
    ${IR_PASSES_SOURCES}
    ${CMAKE_SOURCE_DIR}/src/ir/passes/DeadCodeElimination.cpp
    ${CMAKE_SOURCE_DIR}/src/ir/passes/CommonSubexpressionElimination.cpp
    ${CMAKE_SOURCE_DIR}/src/ir/passes/Mem2Reg.cpp
    ${CMAKE_SOURCE_DIR}/src/ir/passes/SCCP.cpp
    ${CMAKE_SOURCE_DIR}/include/ir/passes/Parallelization/LoopParallel.h  # 暂时禁用
)

# 创建静态库
add_library(ir_passes STATIC ${IR_PASSES_SOURCES} ${IR_PASSES_HEADERS})

# 设置包含目录
target_include_directories(ir_passes 
    PUBLIC ${CMAKE_SOURCE_DIR}/include
    PRIVATE ${CMAKE_CURRENT_SOURCE_DIR}
)

# 链接依赖库
target_link_libraries(ir_passes 
    PUBLIC utils ir_analysis
    # 注意：不能链接ir库，因为ir库会链接ir_passes，会造成循环依赖
    # 所以ir_passes只能使用ir的头文件，不能链接ir库
)

# 编译选项
target_compile_options(ir_passes PRIVATE
    -Wall -Wextra -Wpedantic
    $<$<CONFIG:Debug>:-g -O0>
    $<$<CONFIG:Release>:-O3 -DNDEBUG>
)

# IR Pass特定编译定义
target_compile_definitions(ir_passes PRIVATE
    IR_PASSES_ENABLED=1
    IR_OPTIMIZATION_LEVEL_MAX=3
)

# 设置库属性
set_target_properties(ir_passes PROPERTIES
    ARCHIVE_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/lib
    POSITION_INDEPENDENT_CODE ON
)

# 为每个优化级别定义不同的Pass组合
target_compile_definitions(ir_passes PRIVATE
    IR_O1_PASSES="ConstantFolding,DeadCodeElimination,SimplifyInstructions"
    IR_O2_PASSES="ConstantFolding,DeadCodeElimination,SimplifyInstructions,CommonSubexpressionElimination,MemoryOptimization"
    IR_O3_PASSES="ConstantFolding,DeadCodeElimination,SimplifyInstructions,CommonSubexpressionElimination,MemoryOptimization,FunctionInlining,LoopOptimization"
)
