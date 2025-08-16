project(compiler)

# add all src files in current directory
aux_source_directory(. SRC_FILES)

# 首先添加 ANTLR 生成器，因为其他库都依赖它
add_subdirectory(antlr4)

# 添加其他库
add_subdirectory(utils)
add_subdirectory(ir)
add_subdirectory(mir)
add_subdirectory(target)
add_subdirectory(visitor)

# 添加主程序
add_executable(compiler ${SRC_FILES})

# 设置包含目录
include_directories(${CMAKE_SOURCE_DIR}/include/ir)
include_directories(${CMAKE_SOURCE_DIR}/include/mir)
include_directories(${CMAKE_SOURCE_DIR}/include/target)
include_directories(${CMAKE_SOURCE_DIR}/include/target/arm)
include_directories(${CMAKE_SOURCE_DIR}/include/utils)
include_directories(${CMAKE_SOURCE_DIR}/include/visitor)
include_directories(${CMAKE_SOURCE_DIR}/include)

target_link_libraries(compiler PUBLIC
    antlr4_sysy
    antlr4-runtime
    target           # 目标架构支持
    mir              # MIR层
    utils            # 工具库
    ir               # IR层
    visitor          # 访问者
    sysy_runtime     # 并行运行时库
)
add_dependencies(compiler
    antlr4_sysy
    target           # 目标架构支持
    mir              # MIR层
    utils            # 工具库
    ir               # IR层
    visitor          # 访问者
    sysy_runtime     # 并行运行时库
)