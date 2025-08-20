# 运行时库构建配置
cmake_minimum_required(VERSION 3.16)

# 创建运行时静态库
add_library(sysy_runtime STATIC
    ParallelRuntime.cpp
    memset.cpp
    Lookup.cpp
)

# 设置包含目录
target_include_directories(sysy_runtime PUBLIC 
    ${CMAKE_SOURCE_DIR}/include/runtime
)

# 编译选项 - 高性能优化
target_compile_options(sysy_runtime PRIVATE 
    -O3 
    -DNDEBUG
    -fno-stack-protector 
    -fomit-frame-pointer
    -march=native
    -mtune=native
    -ffp-contract=on
    -w  # 抑制警告，因为这是第三方代码
)

# C++标准
target_compile_features(sysy_runtime PRIVATE cxx_std_17)

# 链接系统库
target_link_libraries(sysy_runtime PRIVATE 
    pthread  # 虽然我们用clone，但可能需要一些pthread符号
)

# 设置库属性
set_target_properties(sysy_runtime PROPERTIES
    ARCHIVE_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/lib
    POSITION_INDEPENDENT_CODE ON
)

# 安装配置（可选）
install(TARGETS sysy_runtime
    ARCHIVE DESTINATION lib
    LIBRARY DESTINATION lib
)

install(FILES 
    ${CMAKE_SOURCE_DIR}/include/runtime/ParallelRuntime.h
    DESTINATION include/runtime
)
