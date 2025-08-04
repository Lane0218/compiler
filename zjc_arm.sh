#!/bin/bash

# =============================================
# 检查命令行参数
# =============================================
if [ $# -lt 1 ]; then
    echo "用法: $0 <测试文件路径> [--skip-compile]"
    echo "示例: $0 testdata/functional/11_add2.sy"
    echo "      $0 testdata/functional/11_add2.sy --skip-compile"
    echo ""
    echo "选项:"
    echo "  --skip-compile    跳过编译阶段，直接使用现有汇编代码进行测试"
    exit 1
fi

# 获取测试文件路径和选项
TEST_FILE="$1"
SKIP_COMPILE=false

# 检查是否有 --skip-compile 参数
if [ "$2" = "--skip-compile" ]; then
    SKIP_COMPILE=true
fi

# 从测试文件路径提取基础文件名（不包含路径和后缀）
BASE_NAME=$(basename "$TEST_FILE" .sy)
DIR_NAME=$(dirname "$TEST_FILE")
OUTPUT_DIR="./${BASE_NAME}"

# 确保输出目录存在
mkdir -p "$OUTPUT_DIR"

# =============================================
# 复制源文件和预期输出文件到输出目录
# =============================================

# 复制源文件
if [ -f "$TEST_FILE" ]; then
    cp "$TEST_FILE" "$OUTPUT_DIR/"
else
    echo -e "❌ ${COLOR_ERROR}源文件不存在: $TEST_FILE${COLOR_RESET}"
    exit 1
fi

# 复制预期输出文件（如果存在）
EXPECTED_OUTPUT="${DIR_NAME}/${BASE_NAME}.out"
if [ -f "$EXPECTED_OUTPUT" ]; then
    cp "$EXPECTED_OUTPUT" "$OUTPUT_DIR/"
fi

# 复制输入文件（如果存在）
EXPECTED_INPUT="${DIR_NAME}/${BASE_NAME}.in"
if [ -f "$EXPECTED_INPUT" ]; then
    cp "$EXPECTED_INPUT" "$OUTPUT_DIR/"
fi

# =============================================
# 配置项（可自定义颜色）
# =============================================
LOG_FILE="${OUTPUT_DIR}/${BASE_NAME}.log"
OUTPUT_ASM="${OUTPUT_DIR}/${BASE_NAME}.opt.s"
OUTPUT_BIN="${OUTPUT_DIR}/${BASE_NAME}"
OUTPUT_IR="${OUTPUT_DIR}/${BASE_NAME}.opt.ir"  # 新增IR文件路径

# ANSI颜色代码
COLOR_RESET="\033[0m"
COLOR_BOLD="\033[1m"
COLOR_SUCCESS="\033[1;32m"  # 粗体绿色
COLOR_WARNING="\033[1;33m"  # 粗体黄色
COLOR_ERROR="\033[1;31m"    # 粗体红色
COLOR_INFO="\033[1;34m"     # 粗体蓝色
COLOR_DEBUG="\033[0;36m"    # 青色

# =============================================
# 初始化清理
# =============================================
rm -f "$LOG_FILE" "$OUTPUT_BIN" > /dev/null 2>&1

# =============================================
# 编译阶段（启用优化）
# =============================================
if [ "$SKIP_COMPILE" = true ]; then
    if [ ! -f "$OUTPUT_ASM" ]; then
        echo -e "❌ ${COLOR_ERROR}汇编文件不存在: $OUTPUT_ASM${COLOR_RESET}"
        echo -e "💡 请先运行一次不带 --skip-compile 参数的编译，或手动创建汇编文件"
        exit 1
    fi
else
    # 修改编译命令：添加IR文件输出选项
     if ./build/bin/compiler --enable-all-opt "$TEST_FILE" -v > "$LOG_FILE" 2>&1
    then
       echo -e "✅ ${COLOR_SUCCESS}编译成功${COLOR_RESET}"
    else
       echo -e "❌ ${COLOR_ERROR}编译失败"
       exit 1
    fi
fi

# =============================================
# 交叉编译阶段
# =============================================
if aarch64-linux-gnu-gcc \
    -static \
    -march=armv8-a \
    -I./sylib \
    -o "$OUTPUT_BIN" \
    "$OUTPUT_ASM" \
    ./sylib/sylib.c
then
    echo -e "✅ ${COLOR_SUCCESS}链接成功${COLOR_RESET}"
else
    echo -e "❌ ${COLOR_ERROR}链接失败${COLOR_RESET}"
    exit 1
fi

# =============================================
# 执行测试
# =============================================

# 捕获程序输出和返回码
ACTUAL_OUTPUT_FILE="${OUTPUT_DIR}/${BASE_NAME}.actual"
if [ -f "${OUTPUT_DIR}/${BASE_NAME}.in" ]; then
    # 如果有输入文件，使用输入文件
    qemu-aarch64 "$OUTPUT_BIN" < "${OUTPUT_DIR}/${BASE_NAME}.in" > "$ACTUAL_OUTPUT_FILE" 2>/dev/null
else
    # 没有输入文件，直接运行
    qemu-aarch64 "$OUTPUT_BIN" > "$ACTUAL_OUTPUT_FILE" 2>/dev/null
fi
RETURN_CODE=$?

# 将返回码追加到输出文件
echo "$RETURN_CODE" >> "$ACTUAL_OUTPUT_FILE"

# =============================================
# 结果对比
# =============================================
EXPECTED_OUTPUT_FILE="${OUTPUT_DIR}/${BASE_NAME}.out"
COMPARISON_RESULT=0  # 初始化为失败状态
if [ -f "$EXPECTED_OUTPUT_FILE" ]; then
    # 创建标准化的临时文件进行对比
    ACTUAL_NORMALIZED="${OUTPUT_DIR}/${BASE_NAME}.actual.norm"
    EXPECTED_NORMALIZED="${OUTPUT_DIR}/${BASE_NAME}.expected.norm"

    # 标准化处理：去除行尾空白，统一换行符
    sed 's/[[:space:]]*$//' "$ACTUAL_OUTPUT_FILE" | tr -d '\r' > "$ACTUAL_NORMALIZED"
    sed 's/[[:space:]]*$//' "$EXPECTED_OUTPUT_FILE" | tr -d '\r' > "$EXPECTED_NORMALIZED"

    # 使用项目中的 cmp.py 进行对比（注意：cmp.py返回1表示相同，0表示不同）
    python3 ./temp_file/shells/cmp.py --f1 "$ACTUAL_NORMALIZED" --f2 "$EXPECTED_NORMALIZED"
    COMPARISON_RESULT=$?

    # 无论结果如何，都显示预期输出和实际输出
    echo -e "${COLOR_INFO}预期输出:${COLOR_RESET}"
    cat "$EXPECTED_OUTPUT_FILE" | sed 's/^/  /'
    echo -e "\n${COLOR_INFO}实际输出:${COLOR_RESET}"
    cat "$ACTUAL_OUTPUT_FILE" | sed 's/^/  /'
    echo ""

    # 根据对比结果显示测试状态
    if [ $COMPARISON_RESULT -eq 1 ]; then
        echo -e "✅ ${COLOR_SUCCESS}测试通过！${COLOR_RESET}"
    else
        echo -e "❌ ${COLOR_ERROR}测试失败！${COLOR_RESET}"
    fi

    rm -f "$ACTUAL_NORMALIZED" "$EXPECTED_NORMALIZED"
else
    echo -e "${COLOR_INFO}实际输出:${COLOR_RESET}"
    cat "$ACTUAL_OUTPUT_FILE" | sed 's/^/  /'
fi

# =============================================
# 新增：测试失败时使用LLVM重新编译IR
# =============================================
if [ $COMPARISON_RESULT -ne 1 ] && [ -f "$OUTPUT_IR" ]; then
    echo -e "\n${COLOR_INFO}尝试使用LLVM重新编译IR文件为ARM64...${COLOR_RESET}"
    
    # 使用llc编译IR文件为ARM64指令集
    LLC_OUTPUT_ASM="${OUTPUT_DIR}/llvm-ir.s"
    if llc "$OUTPUT_IR" -mtriple=aarch64-linux-gnu -o "$LLC_OUTPUT_ASM" > /dev/null 2>&1; then
        echo -e "✅ ${COLOR_SUCCESS}LLVM编译成功（ARM64），生成: $LLC_OUTPUT_ASM${COLOR_RESET}"
        
        # 链接生成可执行文件
        LLC_OUTPUT_BIN="${OUTPUT_DIR}/${BASE_NAME}-llvm"
        if aarch64-linux-gnu-gcc \
            -static \
            -march=armv8-a \
            -I./sylib \
            -o "$LLC_OUTPUT_BIN" \
            "$LLC_OUTPUT_ASM" \
            ./sylib/sylib.c
        then
            # 执行测试
            ACTUAL_LLVM_OUTPUT_FILE="${OUTPUT_DIR}/${BASE_NAME}.actual.llvm"
            if [ -f "${OUTPUT_DIR}/${BASE_NAME}.in" ]; then
                qemu-aarch64 "$LLC_OUTPUT_BIN" < "${OUTPUT_DIR}/${BASE_NAME}.in" > "$ACTUAL_LLVM_OUTPUT_FILE" 2>/dev/null
            else
                qemu-aarch64 "$LLC_OUTPUT_BIN" > "$ACTUAL_LLVM_OUTPUT_FILE" 2>/dev/null
            fi
            RETURN_CODE_LLVM=$?
            echo "$RETURN_CODE_LLVM" >> "$ACTUAL_LLVM_OUTPUT_FILE"
            
            # 显示LLVM编译后的输出
            echo -e "\n${COLOR_INFO}LLVM重新编译后的实际输出:${COLOR_RESET}"
            cat "$ACTUAL_LLVM_OUTPUT_FILE" | sed 's/^/  /'
            
            # 比较LLVM输出与预期输出
            if [ -f "$EXPECTED_OUTPUT_FILE" ]; then
                # 标准化处理
                ACTUAL_LLVM_NORMALIZED="${OUTPUT_DIR}/${BASE_NAME}.actual.llvm.norm"
                EXPECTED_NORMALIZED="${OUTPUT_DIR}/${BASE_NAME}.expected.norm"
                
                sed 's/[[:space:]]*$//' "$ACTUAL_LLVM_OUTPUT_FILE" | tr -d '\r' > "$ACTUAL_LLVM_NORMALIZED"
                sed 's/[[:space:]]*$//' "$EXPECTED_OUTPUT_FILE" | tr -d '\r' > "$EXPECTED_NORMALIZED"
                
                # 使用cmp.py进行对比
                python3 ./temp_file/shells/cmp.py --f1 "$ACTUAL_LLVM_NORMALIZED" --f2 "$EXPECTED_NORMALIZED"
                LLC_COMPARISON_RESULT=$?
                
                if [ $LLC_COMPARISON_RESULT -eq 1 ]; then
                    echo -e "✅ ${COLOR_SUCCESS}LLVM重新编译后测试通过！${COLOR_RESET}"
                else
                    echo -e "❌ ${COLOR_ERROR}LLVM重新编译后测试仍失败！${COLOR_RESET}"
                fi
                
                rm -f "$ACTUAL_LLVM_NORMALIZED"
            fi
        else
            echo -e "❌ ${COLOR_ERROR}LLVM生成文件链接失败${COLOR_RESET}"
        fi
    else
        echo -e "❌ ${COLOR_ERROR}LLVM编译失败${COLOR_RESET}"
        # 显示详细的LLVM错误信息
        echo "尝试显示详细错误信息："
        llc "$OUTPUT_IR" -mtriple=aarch64-linux-gnu -o "$LLC_OUTPUT_ASM"
    fi
elif [ $COMPARISON_RESULT -ne 1 ] && [ ! -f "$OUTPUT_IR" ]; then
    echo -e "${COLOR_WARNING}IR文件不存在，无法使用LLVM重新编译${COLOR_RESET}"
fi


# =============================================
# 清理资源
# =============================================
rm -f "$OUTPUT_BIN" "$ACTUAL_OUTPUT_FILE"
