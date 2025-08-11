#!/bin/bash

# 调试单个测试用例
syfile="testdata/functional/00_main.sy"
basename="00_main"
outfile="testdata/functional/00_main.out"

echo "=== 调试测试用例: $basename ==="

# 1. 编译
echo "1. 编译..."
./build/bin/compiler "$syfile" --enable-ir-opt --no-output-dir -o temp_file/test_results/${basename}_test_output.s > /dev/null 2>&1
compile_exit_code=$?
echo "编译退出码: $compile_exit_code"

if [ $compile_exit_code -ne 0 ]; then
    echo "编译失败!"
    exit 1
fi

# 2. 链接
echo "2. 链接..."
if ! aarch64-linux-gnu-gcc \
    -static \
    -march=armv8-a \
    -I./sylib \
    -o "temp_file/test_results/${basename}_test_output" \
    "temp_file/test_results/${basename}_test_output.s" \
    ./sylib/sylib.c 2>/dev/null; then
    echo "链接失败!"
    exit 1
fi

# 3. 执行
echo "3. 执行..."
actual_output_file="temp_file/test_results/${basename}.actual"
qemu-aarch64-static "temp_file/test_results/${basename}_test_output" > "$actual_output_file" 2>"temp_file/test_results/${basename}_stderr.tmp"
return_code=$?
echo "程序退出码: $return_code"

# 4. 添加返回码
echo "4. 添加返回码到输出..."
echo "$return_code" >> "$actual_output_file"

# 5. 标准化
echo "5. 标准化处理..."
actual_normalized="temp_file/test_results/${basename}.actual.norm"
expected_normalized="temp_file/test_results/${basename}.expected.norm"

sed 's/[[:space:]]*$//' "$actual_output_file" | tr -d '\r' > "$actual_normalized"
sed 's/[[:space:]]*$//' "$outfile" | tr -d '\r' > "$expected_normalized"

# 6. 比较
echo "6. 比较结果..."
echo "实际输出:"
cat "$actual_output_file" | hexdump -C
echo "期望输出:"
cat "$outfile" | hexdump -C

echo "标准化后实际输出:"
cat "$actual_normalized" | hexdump -C
echo "标准化后期望输出:"
cat "$expected_normalized" | hexdump -C

python3 ./temp_file/shells/cmp.py --f1 "$actual_normalized" --f2 "$expected_normalized"
comparison_result=$?
echo "比较结果: $comparison_result (1=相同, 0=不同)"

if [ $comparison_result -eq 1 ]; then
    echo "✅ 测试通过!"
else
    echo "❌ 测试失败!"
fi
