#!/bin/bash
# 用法：./test_arm.sh 测试文件（.sy）
#bash temp_file/shells/test_arm.sh classtest/mytest/simple.sy
input_sy="$1"
base_name=$(basename "${input_sy%.*}")  # 只取文件名，不带路径和后缀

./build/bin/compiler "$input_sy" --emit-ir --enable-ir-opt -o "test_results/${base_name}.s" -l "test_results/${base_name}.log"
aarch64-linux-gnu-gcc -static -o "test_results/${base_name}" "test_results/${base_name}.s"
qemu-aarch64 "test_results/${base_name}"
ret=$?
echo -e "${ret}"
rm -f "test_results/${base_name}"