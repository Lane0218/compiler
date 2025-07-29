#!/bin/bash
# 用法：bash debug_this_s.sh <path/to/input.s>
# 示例：bash debug_this_s.sh 60_sort_test6/60_sort_test6.opt.s

if [ $# -ne 1 ]; then
    echo "❌ 用法: bash $0 <path/to/file.s>"
    exit 1
fi

input_s="$1"

if [ ! -f "$input_s" ]; then
    echo "❌ 找不到文件: $input_s"
    exit 1
fi

# 获取目录和输出路径
s_dir=$(dirname "$input_s")
s_base=$(basename "$input_s" .s)
output_exec="$s_dir/${s_base}.out"

# 编译 .s 文件为静态、带调试符号的可执行文件
echo "🔨 正在编译 $input_s ..."
aarch64-linux-gnu-gcc -g -static -march=armv8-a -I./sylib -o "$output_exec" "$input_s" ./sylib/sylib.c

if [ $? -ne 0 ]; then
    echo "❌ 编译失败"
    exit 1
fi

echo -e "\n✅ 编译完成！可执行文件位于：$output_exec"

# 提示如何调试
echo -e "\n📌 调试步骤："
echo "➊ 运行 QEMU（监听端口 1234）:"
echo "   qemu-aarch64 -g 1234 $output_exec"
echo ""
echo "➋ 在另一个终端运行 GDB:"
echo "   gdb-multiarch $output_exec"
echo "   (gdb) target remote localhost:1234"
echo "   (gdb) b main"
echo "   (gdb) c"
echo ""
