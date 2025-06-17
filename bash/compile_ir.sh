#!/bin/bash
# ./compile_ir.sh testdata/h_functional/02_ret_in_block.sy
# 检查参数
if [ $# -lt 1 ]; then
    echo "用法: $0 <输入文件>"
    echo "示例: $0 test.ll 或 $0 test.sy"
    exit 1
fi

INPUT_FILE=$1
IR_FILE="${INPUT_FILE%.*}.ll"
WHOLE_IR_FILE="${INPUT_FILE%.*}_with_runtime.ll"
S_FILE="${INPUT_FILE%.*}.s"
EXECUTABLE="${INPUT_FILE%.*}"

# 如果是.sy文件，先编译成IR
if [[ "$INPUT_FILE" == *.sy ]]; then
    echo "正在编译SysY文件到IR..."
    # 暂时去掉重定向，查看完整输出
    ./build/bin/compiler "$INPUT_FILE" -s ir | sed -n '/===== EXIT visitCompUnit =====/,$p' | grep -v "\[" | grep -v "^Visiting" | grep -v "^  " > "$IR_FILE"
    if [ $? -ne 0 ]; then
        echo "错误: SysY编译失败"
        exit 1
    fi
    echo "IR文件已生成: $IR_FILE"
fi

# 检查IR文件是否存在
if [ ! -f "$IR_FILE" ]; then
    echo "错误: IR文件 '$IR_FILE' 不存在"
    exit 1
fi

# 合并运行时库
echo "正在合并运行时库..."
cat "./sylib/sylib.ll" "$IR_FILE" > "$WHOLE_IR_FILE" 2>/dev/null
if [ $? -ne 0 ]; then
    echo "错误: 合并运行时库失败"
    exit 1
fi
echo "已合并运行时库: $WHOLE_IR_FILE"

# 使用llc将IR编译为汇编
echo "正在生成汇编文件..."
llc -march=x86-64 "$WHOLE_IR_FILE" -o "$S_FILE" 2>/dev/null
if [ $? -ne 0 ]; then
    echo "错误: 生成汇编文件失败"
    exit 1
fi
echo "汇编文件已生成: $S_FILE"

# 编译生成可执行文件
echo "正在生成可执行文件..."
gcc -no-pie "$S_FILE" -o "$EXECUTABLE" 2>/dev/null
if [ $? -ne 0 ]; then
    echo "错误: 生成可执行文件失败"
    exit 1
fi
echo "可执行文件已生成: $EXECUTABLE"

# 运行可执行文件
echo "运行程序..."
./"$EXECUTABLE"
echo "程序返回值: $?" 