project(visitor)
aux_source_directory(. VISITOR_SRC_FILES)
# include_directories(${CMAKE_CURRENT_SOURCE_DIR}) 
add_library(visitor
    SysYDecl.cpp
    SysYExp.cpp
    SysYIRGenerator.cpp
    SysYStmt.cpp
)

target_include_directories(visitor PUBLIC ${CMAKE_SOURCE_DIR}/include ${CMAKE_BINARY_DIR}/src)
set_target_properties(visitor PROPERTIES COMPILE_FLAGS "-g")
target_link_libraries(visitor PUBLIC antlr4_sysy antlr4-runtime)
add_dependencies(visitor antlr4_sysy)
