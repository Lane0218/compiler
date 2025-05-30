# Target architecture support module
project(target)

# 添加ARM目标架构子目录
add_subdirectory(arm)

# 创建静态库 - 将STATIC改为INTERFACE
add_library(target INTERFACE)

# 设置包含目录 - 使用INTERFACE关键字
target_include_directories(target 
    INTERFACE ${CMAKE_SOURCE_DIR}/include
)

# 链接依赖库 - 使用INTERFACE关键字
target_link_libraries(target 
    INTERFACE utils codegen arm_target
)

# 设置库属性 - 为INTERFACE库适配属性
set_target_properties(target PROPERTIES
    POSITION_INDEPENDENT_CODE ON
)
