#!/bin/bash
# 用法：cat input.in | ./test_arm.sh
# 用于编译已生成的汇编文件temp_file/test_results/test_output.s并执行

# 确保temp_file/test_results目录存在
mkdir -p temp_file/test_results

# 编译汇编文件为可执行文件
aarch64-linux-gnu-gcc \
    -static \
    -march=armv8-a \
    -I./sylib \
    -o "temp_file/test_results/test_output" \
    "temp_file/test_results/test_output.s" \
    ./sylib/sylib.c 2>/dev/null

# 检查编译是否成功
if [ $? -ne 0 ]; then
    echo "汇编编译失败"
    exit 1
fi

# 执行程序，将标准输入传递给程序（如果有）
qemu-aarch64 "temp_file/test_results/test_output"
ret=$?
echo -e "${ret}"

# 清理临时文件
rm -f "temp_file/test_results/test_output"