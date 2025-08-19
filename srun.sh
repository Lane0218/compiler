#!/bin/bash

# =============================================
# 性能测试相关函数
# =============================================

# 从缓存中获取GCC基准时间
get_gcc_benchmark_time() {
    local basename="$1"

    # 检查缓存文件中是否已有该测试用例的数据
    if [ -f "$GCC_CACHE_FILE" ] && grep -q "^$basename:" "$GCC_CACHE_FILE"; then
        # 从缓存中读取时间
        local cached_time=$(grep "^$basename:" "$GCC_CACHE_FILE" | cut -d: -f2)
        echo "$cached_time"
        return 0
    else
        echo "NOT_FOUND"
        return 1
    fi
}

# =============================================
# GCC汇编生成函数
# =============================================

# 生成GCC汇编代码
generate_gcc_assembly() {
    local syfile="$1"
    local output_asm="$2"
    local basename="$3"

    local gcc_temp_dir=$(mktemp -d)
    local temp_c_file="$gcc_temp_dir/temp.c"

    echo -e "${COLOR_INFO}正在生成GCC汇编代码...${COLOR_RESET}"

    # 创建临时C文件，添加必要的函数声明和修复语法
    {
        echo '#include <stdio.h>'
        echo '#include <sys/time.h>'
        echo 'int getint();'
        echo 'void putint(int a);'
        echo 'void putch(int a);'
        echo 'void _sysy_starttime(int lineno);'
        echo 'void _sysy_stoptime(int lineno);'
        echo '#define starttime() _sysy_starttime(__LINE__)'
        echo '#define stoptime() _sysy_stoptime(__LINE__)'
        echo ''
        # 将const声明转换为#define（支持等号前后的空格）
        sed -e 's/const int \([A-Za-z_][A-Za-z0-9_]*\) *=\s*\([0-9]*\);/#define \1 \2/' \
            -e 's/const float \([A-Za-z_][A-Za-z0-9_]*\) *=\s*\([0-9.]*\);/#define \1 \2/' "$syfile"
    } > "$temp_c_file"

    # 使用ARM交叉编译器生成汇编代码
    if aarch64-linux-gnu-gcc -O2 -static -march=armv8-a -I./sylib -S -o "$output_asm" "$temp_c_file" 2>/dev/null; then
        echo -e "✅ ${COLOR_SUCCESS}GCC汇编生成成功: $output_asm${COLOR_RESET}"
        rm -rf "$gcc_temp_dir"
        return 0
    else
        echo -e "❌ ${COLOR_ERROR}GCC汇编生成失败${COLOR_RESET}"
        rm -rf "$gcc_temp_dir"
        return 1
    fi
}

# =============================================
# 检查命令行参数
# =============================================
if [ $# -lt 1 ]; then
    echo "用法: $0 <测试文件路径> [--skip-compile] [--skip-gcc-asm]"
    echo "示例: $0 testdata/functional/11_add2.sy"
    echo "      $0 testdata/functional/11_add2.sy --skip-compile"
    echo "      $0 testdata/functional/11_add2.sy --skip-gcc-asm"
    echo "      $0 testdata/functional/11_add2.sy --skip-compile --skip-gcc-asm"
    echo ""
    echo "选项:"
    echo "  --skip-compile    跳过编译阶段，直接使用现有汇编代码进行测试"
    echo "  --skip-gcc-asm    跳过GCC汇编生成阶段"
    exit 1
fi

# 获取测试文件路径和选项
TEST_FILE="$1"
SKIP_COMPILE=false
SKIP_GCC_ASM=false

# 检查命令行参数
shift
while [[ $# -gt 0 ]]; do
    case $1 in
        --skip-compile)
            SKIP_COMPILE=true
            shift
            ;;
        --skip-gcc-asm)
            SKIP_GCC_ASM=true
            shift
            ;;
        *)
            echo "未知选项: $1"
            exit 1
            ;;
    esac
done

# 从测试文件路径提取基础文件名（不包含路径和后缀）
BASE_NAME=$(basename "$TEST_FILE" .sy)
DIR_NAME=$(dirname "$TEST_FILE")

# 提取testdata后的目录结构（与编译器逻辑保持一致）
if [[ "$TEST_FILE" == testdata/* ]]; then
    # 提取testdata/之后的路径部分
    RELATIVE_PATH="${TEST_FILE#testdata/}"
    # 提取目录部分（如performance、functional等）
    TEST_CATEGORY=$(dirname "$RELATIVE_PATH")
    OUTPUT_DIR="./${TEST_CATEGORY}/${BASE_NAME}"
else
    # 如果不是testdata下的文件，保持原有逻辑
    OUTPUT_DIR="./${BASE_NAME}"
fi

# 检测是否为性能测试用例
IS_PERFORMANCE_TEST=false
if [[ "$TEST_FILE" == *"/performance/"* ]]; then
    IS_PERFORMANCE_TEST=true
fi

# 确保输出目录存在
mkdir -p "$OUTPUT_DIR"

# GCC缓存文件路径
GCC_CACHE_FILE="temp_file/test_results/gcc_performance_cache.txt"
mkdir -p temp_file/test_results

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
GCC_ASM="${OUTPUT_DIR}/gcc_${BASE_NAME}_opt.s"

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
# GCC汇编生成阶段
# =============================================
if [ "$SKIP_GCC_ASM" = false ]; then
    if ! generate_gcc_assembly "$TEST_FILE" "$GCC_ASM" "$BASE_NAME"; then
        echo -e "${COLOR_WARNING}警告: GCC汇编生成失败，继续执行其他步骤${COLOR_RESET}"
    fi
else
    if [ -f "$GCC_ASM" ]; then
        echo -e "${COLOR_INFO}跳过GCC汇编生成，使用现有文件: $GCC_ASM${COLOR_RESET}"
    else
        echo -e "${COLOR_WARNING}警告: 跳过GCC汇编生成，但文件不存在: $GCC_ASM${COLOR_RESET}"
    fi
fi

# =============================================
# 编译阶段（启用优化）
# =============================================
if [ "$SKIP_COMPILE" = true ]; then
    if [ ! -f "$OUTPUT_ASM" ]; then
        echo -e "❌ ${COLOR_ERROR}汇编文件不存在: $OUTPUT_ASM${COLOR_RESET}"
        echo -e "💡 请先运行一次不带 --skip-compile 参数的编译，或手动创建汇编文件"
        exit 1
    fi
    echo -e "${COLOR_INFO}跳过编译，使用现有汇编文件: $OUTPUT_ASM${COLOR_RESET}"
else
    # 清理旧的汇编文件，确保使用最新编译结果
    if [ -f "$OUTPUT_ASM" ]; then
        echo -e "${COLOR_INFO}清理旧的汇编文件: $OUTPUT_ASM${COLOR_RESET}"
        rm -f "$OUTPUT_ASM"
    fi

    # 清理旧的汇编文件，确保使用最新编译结果
    if [ -f "$OUTPUT_ASM" ]; then
        echo -e "${COLOR_INFO}清理旧的汇编文件: $OUTPUT_ASM${COLOR_RESET}"
        rm -f "$OUTPUT_ASM"
    fi

    if ./build/bin/compiler --enable-all-opt "$TEST_FILE" -v > "$LOG_FILE" 2>&1
    then
       echo -e "✅ ${COLOR_SUCCESS}编译成功${COLOR_RESET}"
    else
       echo -e "❌ ${COLOR_ERROR}编译失败${COLOR_RESET}"
       exit 1
    fi
fi

# =============================================
# 清理旧的可执行文件
# =============================================
if [ -f "$OUTPUT_BIN" ]; then
    echo -e "${COLOR_INFO}清理旧的可执行文件: $OUTPUT_BIN${COLOR_RESET}"
    rm -f "$OUTPUT_BIN"
fi

# =============================================
# 清理旧的可执行文件
# =============================================
if [ -f "$OUTPUT_BIN" ]; then
    echo -e "${COLOR_INFO}清理旧的可执行文件: $OUTPUT_BIN${COLOR_RESET}"
    rm -f "$OUTPUT_BIN"
fi

# =============================================
# 交叉编译阶段
# =============================================
RUNTIME_OBJ="${OUTPUT_DIR}/ParallelRuntime.o"

# 编译C++运行时
RUNTIME_COMPILE_LOG="${OUTPUT_DIR}/runtime_compile.log"
if ! aarch64-linux-gnu-g++ -c -static -march=armv8-a -I. -I./include -o "$RUNTIME_OBJ" ./src/runtime/ParallelRuntime.cpp 2>"$RUNTIME_COMPILE_LOG"; then
    echo -e "❌ ${COLOR_ERROR}C++运行时编译失败${COLOR_RESET}"
    echo -e "${COLOR_ERROR}错误信息:${COLOR_RESET}"
    cat "$RUNTIME_COMPILE_LOG" | sed 's/^/  /'
    rm -f "$RUNTIME_OBJ" "$RUNTIME_COMPILE_LOG"
    exit 1
fi

# 链接最终可执行文件
LINK_LOG="${OUTPUT_DIR}/link.log"
if ! aarch64-linux-gnu-g++ \
    -static \
    -march=armv8-a \
    -I./sylib \
    -o "$OUTPUT_BIN" \
    "$OUTPUT_ASM" \
    ./sylib/sylib_arm.o \
    "$RUNTIME_OBJ" 2>"$LINK_LOG"; then
    echo -e "❌ ${COLOR_ERROR}链接失败${COLOR_RESET}"
    echo -e "${COLOR_ERROR}错误信息:${COLOR_RESET}"
    cat "$LINK_LOG" | sed 's/^/  /'
    rm -f "$RUNTIME_OBJ" "$LINK_LOG"
    exit 1
fi

echo -e "✅ ${COLOR_SUCCESS}链接成功${COLOR_RESET}"
rm -f "$RUNTIME_OBJ" "$RUNTIME_COMPILE_LOG" "$LINK_LOG"

# =============================================
# 执行测试
# =============================================

# 捕获程序输出和返回码
ACTUAL_OUTPUT_FILE="${OUTPUT_DIR}/${BASE_NAME}.actual"

# 性能测试需要测量时间
if [ "$IS_PERFORMANCE_TEST" = true ]; then
    # 性能测试：测量执行时间
    START_TIME=$(date +%s.%N)
    if [ -f "${OUTPUT_DIR}/${BASE_NAME}.in" ]; then
        # 如果有输入文件，使用输入文件
        qemu-aarch64-static "$OUTPUT_BIN" < "${OUTPUT_DIR}/${BASE_NAME}.in" 2>/dev/null | grep -v "^Timer@" | grep -v "^TOTAL:" > "$ACTUAL_OUTPUT_FILE"
        RETURN_CODE=${PIPESTATUS[0]}
    else
        # 没有输入文件，直接运行
        qemu-aarch64-static "$OUTPUT_BIN" 2>/dev/null | grep -v "^Timer@" | grep -v "^TOTAL:" > "$ACTUAL_OUTPUT_FILE"
        RETURN_CODE=${PIPESTATUS[0]}
    fi
    END_TIME=$(date +%s.%N)
    OUR_EXECUTION_TIME=$(echo "$END_TIME - $START_TIME" | bc -l)
else
    # 功能测试：不测量时间
    if [ -f "${OUTPUT_DIR}/${BASE_NAME}.in" ]; then
        # 如果有输入文件，使用输入文件
        qemu-aarch64-static "$OUTPUT_BIN" < "${OUTPUT_DIR}/${BASE_NAME}.in" 2>/dev/null | grep -v "^Timer@" | grep -v "^TOTAL:" > "$ACTUAL_OUTPUT_FILE"
        RETURN_CODE=${PIPESTATUS[0]}
    else
        # 没有输入文件，直接运行
        qemu-aarch64-static "$OUTPUT_BIN" 2>/dev/null | grep -v "^Timer@" | grep -v "^TOTAL:" > "$ACTUAL_OUTPUT_FILE"
        RETURN_CODE=${PIPESTATUS[0]}
    fi
fi

# 将返回码追加到输出文件
echo "$RETURN_CODE" >> "$ACTUAL_OUTPUT_FILE"

# =============================================
# 结果对比
# =============================================
EXPECTED_OUTPUT_FILE="${OUTPUT_DIR}/${BASE_NAME}.out"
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

    # 根据对比结果显示测试状态
    if [ $COMPARISON_RESULT -eq 1 ]; then
        echo -e "✅ ${COLOR_SUCCESS}测试通过${COLOR_RESET}"

        # 如果是性能测试且输出正确，进行性能分析
        if [ "$IS_PERFORMANCE_TEST" = true ]; then
            echo ""
            echo -e "${COLOR_INFO}====== 性能分析 ======${COLOR_RESET}"

            # 从缓存中获取GCC基准时间
            GCC_TIME=$(get_gcc_benchmark_time "$BASE_NAME")

            if [ "$GCC_TIME" = "NOT_FOUND" ]; then
                echo -e "${COLOR_WARNING}未找到GCC基准数据，请先运行: ./bench.sh -g${COLOR_RESET}"
                echo -e "${COLOR_INFO}我们编译器执行时间: ${COLOR_RESET}${OUR_EXECUTION_TIME}s"
            else
                # 计算性能得分：100 / (我们的时间 / GCC时间)
                PERFORMANCE_SCORE=$(echo "scale=2; 100 / ($OUR_EXECUTION_TIME / $GCC_TIME)" | bc -l)

                # 输出格式与bench.sh保持一致
                echo -e "${COLOR_SUCCESS}✅ ${BASE_NAME}\t\t\t(我们: ${OUR_EXECUTION_TIME}s, GCC: ${GCC_TIME}s, 得分: ${PERFORMANCE_SCORE})${COLOR_RESET}"
            fi
            echo -e "${COLOR_INFO}========================${COLOR_RESET}"
        fi
    else
        echo -e "❌ ${COLOR_ERROR}测试失败！${COLOR_RESET}"
        echo ""
        echo -e "${COLOR_INFO}====== 测试结果对比 ======${COLOR_RESET}"
        echo -e "${COLOR_INFO}预期输出:${COLOR_RESET}"
        cat "$EXPECTED_OUTPUT_FILE" | sed 's/^/  /'
        echo ""
        echo -e "${COLOR_INFO}实际输出:${COLOR_RESET}"
        cat "$ACTUAL_OUTPUT_FILE" | sed 's/^/  /'
        echo -e "${COLOR_INFO}========================${COLOR_RESET}"
    fi

    rm -f "$ACTUAL_NORMALIZED" "$EXPECTED_NORMALIZED"
else
    echo -e "${COLOR_INFO}实际输出:${COLOR_RESET}"
    cat "$ACTUAL_OUTPUT_FILE" | sed 's/^/  /'
fi

# =============================================
# 显示生成的文件信息
# =============================================
echo ""
echo -e "${COLOR_INFO}====== 生成的文件 ======${COLOR_RESET}"
echo -e "${COLOR_INFO}输出目录: ${COLOR_RESET}$OUTPUT_DIR"

if [ -f "$OUTPUT_ASM" ]; then
    echo -e "${COLOR_INFO}我们的汇编: ${COLOR_RESET}$OUTPUT_ASM"
fi

if [ -f "$GCC_ASM" ]; then
    echo -e "${COLOR_INFO}GCC汇编: ${COLOR_RESET}$GCC_ASM"
fi

if [ -f "$LOG_FILE" ]; then
    echo -e "${COLOR_INFO}编译日志: ${COLOR_RESET}$LOG_FILE"
fi

echo -e "${COLOR_INFO}========================${COLOR_RESET}"

# =============================================
# 清理资源（调试时暂时保留文件）
# =============================================
 rm -f "$OUTPUT_BIN" "$ACTUAL_OUTPUT_FILE"
