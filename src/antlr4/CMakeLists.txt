# Set ANTLR generated files directory
set(ANTLR_GEN_DIR ${CMAKE_CURRENT_BINARY_DIR})

# Add custom command to generate ANTLR files
add_custom_command(
    OUTPUT 
        ${ANTLR_GEN_DIR}/SysYBaseVisitor.cpp
        ${ANTLR_GEN_DIR}/SysYBaseVisitor.h
        ${ANTLR_GEN_DIR}/SysYParser.cpp
        ${ANTLR_GEN_DIR}/SysYParser.h
        ${ANTLR_GEN_DIR}/SysYVisitor.h
        ${ANTLR_GEN_DIR}/SysYLexer.cpp
        ${ANTLR_GEN_DIR}/SysYLexer.h
    COMMAND java -jar ${ANTLR_EXECUTABLE} 
        -Dlanguage=Cpp 
        -visitor 
        -o ${ANTLR_GEN_DIR} 
        ${CMAKE_CURRENT_SOURCE_DIR}/SysY.g4
    DEPENDS ${CMAKE_CURRENT_SOURCE_DIR}/SysY.g4
)

# Add custom target for ANTLR generation
add_custom_target(antlr4_sysy_gen
    DEPENDS 
        ${ANTLR_GEN_DIR}/SysYBaseVisitor.cpp
        ${ANTLR_GEN_DIR}/SysYBaseVisitor.h
        ${ANTLR_GEN_DIR}/SysYParser.cpp
        ${ANTLR_GEN_DIR}/SysYParser.h
        ${ANTLR_GEN_DIR}/SysYVisitor.h
        ${ANTLR_GEN_DIR}/SysYLexer.cpp
        ${ANTLR_GEN_DIR}/SysYLexer.h
)

# Create library for ANTLR generated files
add_library(antlr4_sysy
    ${ANTLR_GEN_DIR}/SysYBaseVisitor.cpp
    ${ANTLR_GEN_DIR}/SysYBaseVisitor.h
    ${ANTLR_GEN_DIR}/SysYParser.cpp
    ${ANTLR_GEN_DIR}/SysYParser.h
    ${ANTLR_GEN_DIR}/SysYVisitor.h
    ${ANTLR_GEN_DIR}/SysYLexer.cpp
    ${ANTLR_GEN_DIR}/SysYLexer.h
)

# Set dependencies and properties
add_dependencies(antlr4_sysy antlr4_sysy_gen)
target_include_directories(antlr4_sysy PUBLIC 
    ${ANTLR_GEN_DIR}
    ${CMAKE_SOURCE_DIR}/include
    ${ANTLR_RUNTIME}/runtime/src
)
target_link_libraries(antlr4_sysy PUBLIC ${ANTLR_RUNTIME}/build/runtime/libantlr4-runtime.a)