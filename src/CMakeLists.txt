project(compiler)

# add all src files in current directory
aux_source_directory(. SRC_FILES)

# 首先添加 ANTLR 生成器，因为其他库都依赖它
add_subdirectory(antlr4)

# 添加其他库
add_subdirectory(utils)
add_subdirectory(ir)
add_subdirectory(codegen)
add_subdirectory(analysis)
add_subdirectory(target)
add_subdirectory(backend)
add_subdirectory(visitor)

# 添加主程序
add_executable(compiler ${SRC_FILES})

# 设置包含目录
include_directories(${CMAKE_SOURCE_DIR}/include)

target_link_libraries(compiler PUBLIC 
    antlr4_sysy
    antlr4-runtime
    backend          # 后端主控制
    target           # 目标架构支持
    analysis         # 分析Pass
    codegen          # MIR层
    utils            # 工具库
    ir               # IR层
    visitor          # 访问者
)
add_dependencies(compiler 
    antlr4_sysy    
    backend          # 后端主控制
    target           # 目标架构支持
    analysis         # 分析Pass
    codegen          # MIR层
    utils            # 工具库
    ir               # IR层
    visitor          # 访问者
)