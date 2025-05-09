project(backend)
# include_directories(${CMAKE_CURRENT_SOURCE_DIR}) 
aux_source_directory(. BACKEND_SRC_FILES)

add_library(backend
    Backend.cpp
    ${CMAKE_SOURCE_DIR}/include/backend/Backend.h
)

# Set include directories
target_include_directories(backend PUBLIC 
    ${CMAKE_SOURCE_DIR}/include
    ${CMAKE_BINARY_DIR}/src
)

# Set dependencies
target_link_libraries(backend PUBLIC antlr4_sysy antlr4-runtime)
add_dependencies(backend antlr4_sysy)

