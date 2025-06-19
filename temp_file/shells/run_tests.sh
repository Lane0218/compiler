#!/bin/bash

cd ./build || exit

# 新增：确保日志目录存在
mkdir -p ../temp_file/log/ir_log

log_file="../temp_file/log/ir_log/test_results.log"

> "$log_file"

total=0
passed=0
failed=0

sy_files=($(find ../testdata -name "*.sy"))

if [ ${#sy_files[@]} -eq 0 ]; then
    echo "No .sy files found!"
    exit 1
fi

for test_file in "${sy_files[@]}"; do
    ((total++))
    test_file_abs_path=$(realpath "$test_file")
    if ./bin/compiler -s ir "$test_file_abs_path"> /dev/null 2>&1; then
        echo "✅ Passed: $test_file_abs_path" | tee -a "$log_file"
        ((passed++))
    else
        echo "❌ Failed: $test_file_abs_path" | tee -a "$log_file"
        ((failed++))
    fi
done

echo "========== Test Summary ==========" | tee -a "$log_file"
echo "Total tests : $total" | tee -a "$log_file"
echo "Passed      : $passed" | tee -a "$log_file"
echo "Failed      : $failed" | tee -a "$log_file"
echo "==================================" | tee -a "$log_file"
echo "Full log in: $log_file"
