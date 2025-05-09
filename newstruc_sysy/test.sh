#!/bin/bash
#!!!!!!!此脚本应在haha/sysy目录下运行!!!!!!!
#!!!!!!!结果文件在haha/sysy/build目录下!!!!!!!

cd ./build || exit

log_file="test_result.log"

> "$log_file"

total=0
passed=0
failed=0

# 指定要测试的单个文件
test_file="../testdata/h_performance/h-5-02.sy"

if [ ! -f "$test_file" ]; then
    echo "文件不存在: $test_file"
    exit 1
fi

((total++))
test_file_abs_path=$(realpath "$test_file")

if ./bin/sysyc -s ir "$test_file_abs_path" > /dev/null 2>&1; then
    echo "✅ Passed: $test_file_abs_path" | tee -a "$log_file"
    ((passed++))
else
    echo "❌ Failed: $test_file_abs_path" | tee -a "$log_file"
    ((failed++))
fi

echo "========== Test Summary ==========" | tee -a "$log_file"
echo "Total tests : $total" | tee -a "$log_file"
echo "Passed      : $passed" | tee -a "$log_file"
echo "Failed      : $failed" | tee -a "$log_file"
echo "==================================" | tee -a "$log_file"
echo "Full log in: $log_file"
