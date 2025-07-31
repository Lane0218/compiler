#!/bin/bash

# =============================================
# 配置项（可自定义颜色）
# =============================================
TEST_FILE="testdata/functional/11_add2.sy"
LOG_FILE="./06_const_var_defn2/06_const_var_defn2.log"
OUTPUT_ASM="./06_const_var_defn2/06_const_var_defn2.s"
OUTPUT_BIN="./06_const_var_defn2/06_const_var_defn2"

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
echo -e "${COLOR_INFO}⏳ 初始化测试环境...${COLOR_RESET}"
rm -f "$LOG_FILE" "$OUTPUT_BIN" > /dev/null 2>&1
echo -e "  ✅ 已清理历史文件"

# =============================================
# 编译阶段（启用IR优化）
# =============================================
echo -e "\n${COLOR_INFO}🔧 编译测试文件 ($TEST_FILE)...${COLOR_RESET}"
if ./build/bin/compiler --enable-all-opt "$TEST_FILE" -v > /dev/null 2>&1
then
    echo -e "  ✅ ${COLOR_SUCCESS}编译成功${COLOR_RESET}"
else
    echo -e "  ❌ ${COLOR_ERROR}编译失败！请检查日志: $LOG_FILE${COLOR_RESET}"
fi

# =============================================
# 交叉编译阶段
# =============================================
echo -e "\n${COLOR_INFO}🔗 交叉编译汇编文件...${COLOR_RESET}"
if aarch64-linux-gnu-gcc \
    -static \
    -o "$OUTPUT_BIN" \
    "$OUTPUT_ASM" \
    > /dev/null 2>&1
then
    echo -e "  ✅ ${COLOR_SUCCESS}链接成功${COLOR_RESET}"
else
    echo -e "  ❌ ${COLOR_ERROR}链接失败！${COLOR_RESET}"
fi

# =============================================
# 执行测试
# =============================================
echo -e "\n${COLOR_INFO}🚀 执行测试程序...${COLOR_RESET}"
qemu-aarch64 "$OUTPUT_BIN"
RETURN_CODE=$?

# 结果颜色处理
# if [ $RETURN_CODE -eq 0 ]; then
#     RESULT_COLOR=${COLOR_SUCCESS}
#     RESULT_ICON="✅"
# else
#     RESULT_COLOR=${COLOR_ERROR}
#     RESULT_ICON="❌"
# fi

# =============================================
# 输出结果
# =============================================
# echo -e "\n${COLOR_BOLD}📊 测试结果:${COLOR_RESET}"
# echo -e "  ${RESULT_ICON} 退出代码: ${RESULT_COLOR}${RETURN_CODE}${COLOR_RESET}"
echo -e "  ${RETURN_CODE}"


# =============================================
# 清理资源
# =============================================
echo -e "\n${COLOR_INFO}🧹 清理资源...${COLOR_RESET}"
rm -f "$OUTPUT_ASM"
echo -e "  ✅ 清理完成"

# exit $RETURN_CODE
