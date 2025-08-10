#!/bin/bash

echo "Testing loop unrolling fix for float loops..."

# 重新编译项目
echo "Rebuilding project..."
cd build
make -j4 2>&1
if [ $? -ne 0 ]; then
    echo "Build failed, trying ninja..."
    ninja 2>&1
fi
cd ..

# 测试原来会崩溃的命令
echo "Testing the command that previously crashed..."
echo "Running: ./build/bin/compiler -s opt-ir testdata/functional/95_float.sy"

# 使用timeout来避免无限等待
timeout 30s ./build/bin/compiler -s opt-ir testdata/functional/95_float.sy 2>&1
exit_code=$?

if [ $exit_code -eq 0 ]; then
    echo "SUCCESS: Command completed without crash!"
elif [ $exit_code -eq 124 ]; then
    echo "TIMEOUT: Command timed out (may be hanging)"
elif [ $exit_code -eq 139 ]; then
    echo "SEGFAULT: Command still crashes with segmentation fault"
else
    echo "ERROR: Command failed with exit code $exit_code"
fi

echo "Test completed."
