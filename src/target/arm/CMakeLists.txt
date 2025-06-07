# ARM Target module - ARM架构实现
project(arm_target)

set(ARM_TARGET_SOURCES
    ARMTargetMachine.cpp
    ARMInstructionSet.cpp
    ARMRegisterInfo.cpp
    ARMCodeGen.cpp
    ARMInstrSelect.cpp
    ARMAsmPrinter.cpp
    ARMCallingConv.cpp
    ARMRegisterAllocator.cpp
    ARMInstruction.cpp
)

set(ARM_TARGET_HEADERS
    ${CMAKE_SOURCE_DIR}/include/target/arm/ARMTargetMachine.h
    ${CMAKE_SOURCE_DIR}/include/target/arm/ARMInstructionSet.h
    ${CMAKE_SOURCE_DIR}/include/target/arm/ARMRegisterInfo.h
    ${CMAKE_SOURCE_DIR}/include/target/arm/ARMCodeGen.h
    ${CMAKE_SOURCE_DIR}/include/target/arm/ARMInstrSelect.h
    ${CMAKE_SOURCE_DIR}/include/target/arm/ARMAsmPrinter.h
    ${CMAKE_SOURCE_DIR}/include/target/arm/ARMCallingConv.h
    ${CMAKE_SOURCE_DIR}/include/target/arm/ARMRegisterAllocator.h
    ${CMAKE_SOURCE_DIR}/include/target/arm/ARMInstruction.h
)

# 创建静态库
add_library(arm_target STATIC ${ARM_TARGET_SOURCES} ${ARM_TARGET_HEADERS})

# 设置包含目录
target_include_directories(arm_target 
    PUBLIC ${CMAKE_SOURCE_DIR}/include
    PRIVATE ${CMAKE_CURRENT_SOURCE_DIR}
)

# 链接依赖库
target_link_libraries(arm_target 
    PUBLIC mir utils
)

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
