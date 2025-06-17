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
DEBUG_LOG="${INPUT_FILE%.*}.log"
OUTPUT_FILE="${INPUT_FILE%.*}.o"
EXECUTABLE="${INPUT_FILE%.*}"

# 如果是.sy文件，先编译成IR
if [[ "$INPUT_FILE" == *.sy ]]; then
    echo "正在编译SysY文件到IR..."
    # 生成IR文件，将调试信息输出到日志文件
    ./build/bin/compiler "$INPUT_FILE" -s ir -d -l "$DEBUG_LOG" > "$IR_FILE"
    if [ $? -ne 0 ]; then
        echo "错误: SysY编译失败"
        echo "请查看调试日志: $DEBUG_LOG"
        exit 1
    fi
    echo "IR文件已生成: $IR_FILE"
    echo "调试日志已保存: $DEBUG_LOG"
    
    # 检查IR文件是否为空
    if [ ! -s "$IR_FILE" ]; then
        echo "错误: 生成的IR文件为空"
        exit 1
    fi
fi

# 检查IR文件是否存在
if [ ! -f "$IR_FILE" ]; then
    echo "错误: IR文件 '$IR_FILE' 不存在"
    exit 1
fi

# 合并运行时库
echo "正在合并运行时库..."
cat "./sylib/sylib.ll" "$IR_FILE" > "${IR_FILE%.*}_with_runtime.ll"
if [ $? -ne 0 ]; then
    echo "错误: 合并运行时库失败"
    exit 1
fi
IR_FILE="${IR_FILE%.*}_with_runtime.ll"

# 使用llc将IR编译为目标文件
echo "正在将IR编译为目标文件..."
llc -filetype=obj "$IR_FILE" -o "$OUTPUT_FILE"

if [ $? -ne 0 ]; then
    echo "错误: IR编译失败"
    exit 1
fi

# 链接生成可执行文件
echo "正在链接生成可执行文件..."
clang "$OUTPUT_FILE" -o "$EXECUTABLE"

if [ $? -ne 0 ]; then
    echo "错误: 链接失败"
    exit 1
fi

echo "编译成功！"
echo "可执行文件: $EXECUTABLE"

# 运行可执行文件
echo "运行程序..."
./"$EXECUTABLE"
echo "程序返回值: $?" 