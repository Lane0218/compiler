#!/bin/bash
# 用法：cat input.in | ./test_arm.sh
# 用于编译已生成的汇编文件temp_file/test_results/test_output.s并执行

# 确保temp_file/test_results目录存在
mkdir -p temp_file/test_results

# 超时设置（秒）
LINK_TIMEOUT=10
EXEC_TIMEOUT=10

# 编译汇编文件为可执行文件，捕获错误信息
link_error_file=$(mktemp)
timeout $LINK_TIMEOUT aarch64-linux-gnu-gcc \
    -static \
    -march=armv8-a \
    -I./sylib \
    -o "temp_file/test_results/test_output" \
    "temp_file/test_results/test_output.s" \
    ./sylib/sylib.c 2>"$link_error_file"

link_exit_code=$?

# 检查链接是否成功
if [ $link_exit_code -eq 124 ]; then
    echo "LINK_TIMEOUT"
    rm -f "$link_error_file"
    exit 1
elif [ $link_exit_code -ne 0 ]; then
    # 检查是否是段错误
    if grep -q "Segmentation fault\|segmentation fault\|SIGSEGV" "$link_error_file"; then
        echo "LINK_SEGFAULT"
    else
        echo "LINK_FAILED"
    fi
    rm -f "$link_error_file"
    exit 1
fi

rm -f "$link_error_file"

# 执行程序，将标准输入传递给程序（如果有），分别捕获stdout和stderr
exec_error_file=$(mktemp)
exec_output_file=$(mktemp)

if [ -t 0 ]; then
    # 没有输入数据
    timeout $EXEC_TIMEOUT qemu-aarch64-static "temp_file/test_results/test_output" >"$exec_output_file" 2>"$exec_error_file"
else
    # 有输入数据
    timeout $EXEC_TIMEOUT qemu-aarch64-static "temp_file/test_results/test_output" >"$exec_output_file" 2>"$exec_error_file"
fi

exec_exit_code=$?

# 检查执行结果
if [ $exec_exit_code -eq 124 ]; then
    echo "EXEC_TIMEOUT"
    rm -f "$exec_error_file" "$exec_output_file" "temp_file/test_results/test_output"
    exit 1
elif [ $exec_exit_code -eq 139 ] || grep -q "Segmentation fault\|segmentation fault\|SIGSEGV" "$exec_error_file"; then
    echo "EXEC_SEGFAULT"
    rm -f "$exec_error_file" "$exec_output_file" "temp_file/test_results/test_output"
    exit 1
fi

# 将stderr内容（排除时间统计信息）输出到stderr，供test_script.sh记录到日志
grep -v "^TOTAL:" "$exec_error_file" >&2
rm -f "$exec_error_file"

# 输出程序的stdout内容 + 退出码，合并为一行用于比较
{
    cat "$exec_output_file"
    echo "$exec_exit_code"
} | tr -d '\r' | tr -d '\n'
rm -f "$exec_output_file"

# 清理临时文件
rm -f "temp_file/test_results/test_output"