# Backend module - 后端主控制
project(backend)

set(BACKEND_SOURCES
    Backend.cpp
    TargetMachine.cpp
    CodeGenerator.cpp
    RegisterAllocator.cpp
    InstructionSelector.cpp
    PassManager.cpp
)

set(BACKEND_HEADERS
    ${CMAKE_SOURCE_DIR}/include/backend/Backend.h
    ${CMAKE_SOURCE_DIR}/include/backend/TargetMachine.h
    ${CMAKE_SOURCE_DIR}/include/backend/CodeGenerator.h
    ${CMAKE_SOURCE_DIR}/include/backend/RegisterAllocator.h
    ${CMAKE_SOURCE_DIR}/include/backend/InstructionSelector.h
    ${CMAKE_SOURCE_DIR}/include/backend/PassManager.h
)

# 创建静态库
add_library(backend STATIC ${BACKEND_SOURCES} ${BACKEND_HEADERS})

# 设置包含目录
target_include_directories(backend 
    PUBLIC ${CMAKE_SOURCE_DIR}/include
    PRIVATE ${CMAKE_CURRENT_SOURCE_DIR}
)

# 链接依赖库 (按依赖顺序)
target_link_libraries(backend 
    PUBLIC 
        target          # 目标架构支持
        analysis        # 分析Pass
        codegen         # MIR层
        utils           # 工具库
        ir              # IR层
)

# 编译选项
target_compile_options(backend PRIVATE
    -Wall -Wextra -Wpedantic
    $<$<CONFIG:Debug>:-g -O0>
    $<$<CONFIG:Release>:-O3 -DNDEBUG>
)

# 后端特定编译定义
target_compile_definitions(backend PRIVATE
    BACKEND_VERSION_MAJOR=1
    BACKEND_VERSION_MINOR=0
)

# 设置库属性
set_target_properties(backend PROPERTIES
    ARCHIVE_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/lib
    POSITION_INDEPENDENT_CODE ON
)
