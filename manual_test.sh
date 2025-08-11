#!/bin/bash

echo "=== Manual Test Script ==="
echo "Testing the loop unrolling fix for float loops"
echo

# Test 1: Check if compiler exists
echo "1. Checking if compiler exists..."
if [ -f "./build/bin/compiler" ]; then
    echo "   ✓ Compiler found"
else
    echo "   ✗ Compiler not found"
    exit 1
fi

# Test 2: Try to compile the problematic file
echo "2. Testing compilation of 95_float.sy..."
echo "   Command: ./build/bin/compiler -s opt-ir testdata/functional/95_float.sy"
echo "   Expected: Should not crash with segmentation fault"
echo

# Test 3: Try our simple float loop test
echo "3. Testing simple float loop..."
echo "   Command: ./build/bin/compiler -s opt-ir test_float_loop.sy"
echo "   Expected: Should handle float loops properly"
echo

echo "=== Manual Test Commands ==="
echo "Please run these commands manually in the terminal:"
echo
echo "# Rebuild the project first:"
echo "cd build && make -j4 && cd .."
echo
echo "# Test 1: Original problematic file"
echo "./build/bin/compiler -s opt-ir testdata/functional/95_float.sy"
echo
echo "# Test 2: Simple float loop"
echo "./build/bin/compiler -s opt-ir test_float_loop.sy"
echo
echo "Expected results:"
echo "- No segmentation faults or 'Aborted (core dumped)'"
echo "- Should see debug messages about float loop handling"
echo "- Programs should compile successfully"
