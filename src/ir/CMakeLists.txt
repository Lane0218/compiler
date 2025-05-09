project(ir)
# include_directories(${CMAKE_CURRENT_SOURCE_DIR}) 
aux_source_directory(. IR_SRC_FILES)

# Add IR library
add_library(ir
    IR.cpp
    ${CMAKE_SOURCE_DIR}/include/ir/IR.h
)

# Set include directories
target_include_directories(ir PUBLIC 
    ${CMAKE_SOURCE_DIR}/include
    ${CMAKE_BINARY_DIR}/src
)

# Set dependencies
target_link_libraries(ir PUBLIC antlr4_sysy antlr4-runtime)
add_dependencies(ir antlr4_sysy)

