project(sysy)

# add all src files in current directory
aux_source_directory(. SRC_FILES)

# 首先添加 ANTLR 生成器，因为其他库都依赖它
add_subdirectory(antlr4)

# 添加其他库
add_subdirectory(backend)
add_subdirectory(ir)
add_subdirectory(visitor)

# 添加主程序
add_executable(sysyc ${SRC_FILES})
target_include_directories(sysyc PUBLIC 
    ${CMAKE_SOURCE_DIR}/include
    ${CMAKE_BINARY_DIR}/src
)
target_link_libraries(sysyc PUBLIC 
    antlr4_sysy
    backend
    ir
    visitor
    antlr4-runtime
)
add_dependencies(sysyc antlr4_sysy backend ir visitor)