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
echo -e "\n${COLOR_INFO}📁 复制相关文件到输出目录...${COLOR_RESET}"

# 复制源文件
if [ -f "$TEST_FILE" ]; then
    cp "$TEST_FILE" "$OUTPUT_DIR/"
    echo -e "  ✅ ${COLOR_SUCCESS}已复制源文件: ${BASE_NAME}.sy${COLOR_RESET}"
else
    echo -e "  ❌ ${COLOR_ERROR}源文件不存在: $TEST_FILE${COLOR_RESET}"
fi

# 复制预期输出文件（如果存在）
EXPECTED_OUTPUT="${DIR_NAME}/${BASE_NAME}.out"
if [ -f "$EXPECTED_OUTPUT" ]; then
    cp "$EXPECTED_OUTPUT" "$OUTPUT_DIR/"
    echo -e "  ✅ ${COLOR_SUCCESS}已复制预期输出: ${BASE_NAME}.out${COLOR_RESET}"
else
    echo -e "  ℹ️  ${COLOR_INFO}预期输出文件不存在: ${BASE_NAME}.out${COLOR_RESET}"
fi

# 复制输入文件（如果存在）
EXPECTED_INPUT="${DIR_NAME}/${BASE_NAME}.in"
if [ -f "$EXPECTED_INPUT" ]; then
    cp "$EXPECTED_INPUT" "$OUTPUT_DIR/"
    echo -e "  ✅ ${COLOR_SUCCESS}已复制输入文件: ${BASE_NAME}.in${COLOR_RESET}"
else
    echo -e "  ℹ️  ${COLOR_INFO}输入文件不存在: ${BASE_NAME}.in${COLOR_RESET}"
fi

# =============================================
# 配置项（可自定义颜色）
# =============================================
LOG_FILE="${OUTPUT_DIR}/${BASE_NAME}.log"
OUTPUT_ASM="${OUTPUT_DIR}/${BASE_NAME}.opt.s"
OUTPUT_BIN="${OUTPUT_DIR}/${BASE_NAME}"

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
echo -e "\n${COLOR_INFO}⏳ 初始化测试环境...${COLOR_RESET}"
rm -f "$LOG_FILE" "$OUTPUT_BIN" > /dev/null 2>&1
echo -e "  ✅ 已清理历史文件"

# =============================================
# 编译阶段（启用优化）
# =============================================
if [ "$SKIP_COMPILE" = true ]; then
    echo -e "\n${COLOR_INFO}🔧 跳过编译阶段，使用现有汇编代码...${COLOR_RESET}"
    if [ ! -f "$OUTPUT_ASM" ]; then
        echo -e "  ❌ ${COLOR_ERROR}汇编文件不存在: $OUTPUT_ASM${COLOR_RESET}"
        echo -e "  💡 请先运行一次不带 --skip-compile 参数的编译，或手动创建汇编文件"
        exit 1
    fi
    echo -e "  ✅ ${COLOR_SUCCESS}使用现有汇编代码: $OUTPUT_ASM${COLOR_RESET}"
else
    echo -e "\n${COLOR_INFO}🔧 编译测试文件 ($TEST_FILE)...${COLOR_RESET}"
    if ./build/bin/compiler --enable-all-opt "$TEST_FILE" -v > "$LOG_FILE" 2>&1
    then
       echo -e "  ✅ ${COLOR_SUCCESS}编译成功${COLOR_RESET}"
    else
       echo -e "  ❌ ${COLOR_ERROR}编译失败！请检查日志: $LOG_FILE${COLOR_RESET}"
       exit 1
    fi
fi

# =============================================
# 交叉编译阶段
# =============================================
echo -e "\n${COLOR_INFO}🔗 交叉编译汇编文件...${COLOR_RESET}"
if aarch64-linux-gnu-gcc \
    -static \
    -march=armv8-a \
    -I./sylib \
    -o "$OUTPUT_BIN" \
    "$OUTPUT_ASM" \
    ./sylib/sylib.c
then
    echo -e "  ✅ ${COLOR_SUCCESS}链接成功${COLOR_RESET}"
else
    echo -e "  ❌ ${COLOR_ERROR}链接失败！${COLOR_RESET}"
    exit 1
fi

# =============================================
# 执行测试
# =============================================
echo -e "\n${COLOR_INFO}🚀 执行测试程序...${COLOR_RESET}"
qemu-aarch64 "$OUTPUT_BIN"
RETURN_CODE=$?

echo -e "${RETURN_CODE}"

# =============================================
# 清理资源
# =============================================
echo -e "\n${COLOR_INFO}🧹 清理资源...${COLOR_RESET}"
rm -f "$OUTPUT_BIN"
echo -e "  ✅ 清理完成"
