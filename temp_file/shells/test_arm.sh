# #!/bin/bash

# # 增加错误处理
# set -e  # 遇到错误立即退出脚本
# trap 'echo -e "${RED}发生错误，清理临时文件${NC}"; cleanup' ERR

# # 定义颜色
# RED='\033[0;31m'
# GREEN='\033[0;32m'
# YELLOW='\033[0;33m'
# BLUE='\033[0;34m'
# PURPLE='\033[0;35m'
# CYAN='\033[0;36m'
# NC='\033[0m' # No Color

# # 是否保留临时文件
# KEEP_TEMP=false
# # 是否显示详细信息
# VERBOSE=false

# # 处理命令行参数
# while [[ $# -gt 0 ]]; do
#   case $1 in
#     --keep-temp)
#       KEEP_TEMP=true
#       shift
#       ;;
#     --verbose)
#       VERBOSE=true
#       shift
#       ;;
#     *)
#       shift
#       ;;
#   esac
# done

# # 定义清理函数
# cleanup() {
#     if [ "$KEEP_TEMP" != "true" ]; then
#         echo -e "${YELLOW}清理临时文件...${NC}"
#         rm -f temp_output.s test_output.o test_main.o test_main.c
#         [ -f ./test_arm ] && rm ./test_arm
#     else
#         echo -e "${YELLOW}保留临时文件用于调试...${NC}"
#     fi
# }

# # 检查必要工具是否存在
# echo -e "${CYAN}======= 步骤1: 环境检查 =======${NC}"
# for cmd in aarch64-linux-gnu-as aarch64-linux-gnu-gcc qemu-aarch64; do
#     if ! command -v $cmd &> /dev/null; then
#         echo -e "${RED}错误: 缺少必要工具 $cmd${NC}"
#         echo -e "${YELLOW}请安装 ARM64 交叉编译工具链: sudo apt install gcc-aarch64-linux-gnu qemu-user${NC}"
#         exit 1
#     fi
#     echo -e "${GREEN}✓ 已安装: $cmd${NC}"
# done

# # 检查汇编文件是否存在
# if [ ! -f "test_output.s" ]; then
#     echo -e "${RED}错误：找不到test_output.s文件${NC}"
#     exit 1
# fi

# echo -e "${CYAN}======= 步骤2: 分析汇编文件 =======${NC}"
# # 检查汇编文件内容
# if [ "$VERBOSE" = "true" ]; then
#     echo -e "${PURPLE}汇编文件内容:${NC}"
#     cat test_output.s
# fi

# # 查找main标签
# if grep -q "\.global main" test_output.s; then
#     MAIN_FUNC="main"
#     echo -e "${GREEN}✓ 检测到main函数${NC}"
# else
#     echo -e "${RED}错误：找不到main函数${NC}"
#     exit 1
# fi

# # 统计并显示一些统计信息
# echo -e "${BLUE}汇编文件分析:${NC}"

# # 统计重复的main标签
# MAIN_COUNT=$(grep -c "^$MAIN_FUNC:" test_output.s)
# echo -e "  - main标签出现次数: $MAIN_COUNT"

# # 统计ret指令
# RET_COUNT=$(grep -c "ret" test_output.s)
# echo -e "  - ret指令出现次数: $RET_COUNT"

# # 统计size声明
# SIZE_COUNT=$(grep -c "\.size $MAIN_FUNC, \.-$MAIN_FUNC" test_output.s)
# echo -e "  - .size声明次数: $SIZE_COUNT"

# # 统计函数序言和尾声
# PROLOGUE_COUNT=$(grep -c "函数序言" test_output.s)
# EPILOGUE_COUNT=$(grep -c "函数尾声" test_output.s)
# echo -e "  - 函数序言次数: $PROLOGUE_COUNT, 函数尾声次数: $EPILOGUE_COUNT"

# echo -e "${CYAN}======= 步骤3: 创建临时汇编文件 =======${NC}"
# # 创建一个临时的汇编文件，将main函数重命名为asm_main，并修复重复的ret指令
# # 修改汇编文件，将函数主体中带有MIR注释的ret替换为nop指令，保留函数尾声中的ret
# awk '
#     /^[ \t]*ret.*MIR:/ {
#         # 替换具有MIR注释的ret指令为一个空操作指令nop
#         gsub(/ret/, "nop");
#         print $0;
#         next;
#     }
#     {print $0}  # 输出所有其他行
# ' test_output.s > temp_fix.s

# # 然后将main重命名为asm_main
# sed 's/\.global main/.global asm_main/g; s/\.type main, %function/.type asm_main, %function/g; s/^main:/asm_main:/g; s/\.size main, \.-main/.size asm_main, .-asm_main/g' temp_fix.s > temp_output.s

# # 删除临时文件
# rm -f temp_fix.s

# if [ "$VERBOSE" = "true" ]; then
#     echo -e "${PURPLE}优化后的汇编代码:${NC}"
#     cat temp_output.s
# fi

# echo -e "${GREEN}✓ 已创建临时汇编文件${NC}"

# echo -e "${CYAN}======= 步骤4: 创建C主程序 =======${NC}"
# # 创建简单的C主程序，使用基本C库功能
# cat > test_main.c << 'EOC'
# #include <stdio.h>

# // 声明汇编中的函数，重命名为asm_main
# extern int asm_main(void);

# int main() {
#     int result = asm_main();
#     printf("%d\n", result);
#     return 0;
# }
# EOC
# echo -e "${GREEN}✓ 已创建主程序文件${NC}"

# echo -e "${CYAN}======= 步骤5: 编译ARM汇编 =======${NC}"
# # 编译ARM汇编
# aarch64-linux-gnu-as -o test_output.o temp_output.s || { echo -e "${RED}汇编编译失败${NC}"; cleanup; exit 1; }
# echo -e "${GREEN}✓ 汇编文件编译成功${NC}"

# echo -e "${CYAN}======= 步骤6: 编译C主程序 =======${NC}"
# # 编译C主程序
# aarch64-linux-gnu-gcc -c -o test_main.o test_main.c || { echo -e "${RED}C编译失败${NC}"; cleanup; exit 1; }
# echo -e "${GREEN}✓ C主程序编译成功${NC}"

# echo -e "${CYAN}======= 步骤7: 链接程序 =======${NC}"
# # 链接 - 创建一个可以由qemu-user执行的可执行文件
# aarch64-linux-gnu-gcc -o test_arm test_main.o test_output.o -static-libgcc || { echo -e "${RED}链接失败${NC}"; cleanup; exit 1; }
# echo -e "${GREEN}✓ 链接成功${NC}"

# # 显示生成的可执行文件信息
# echo -e "${PURPLE}生成的可执行文件信息:${NC}"
# file test_arm
# echo -e "${PURPLE}文件大小: $(ls -lh test_arm | awk '{print $5}')${NC}"

# echo -e "${CYAN}======= 步骤8: 执行程序 =======${NC}"
# # 使用qemu直接执行
# echo -e "${PURPLE}程序输出:${NC}"
# qemu-aarch64 -L /usr/aarch64-linux-gnu ./test_arm || { echo -e "${RED}执行失败: $?${NC}"; cleanup; exit 1; }

# # 执行清理
# if [ "$KEEP_TEMP" != "true" ]; then
#     cleanup
# fi

# echo -e "${GREEN}====== 测试完成 ======${NC}"

# # 定义颜色
# RED='\033[0;31m'
# GREEN='\033[0;32m'
# CYAN='\033[0;36m'
# PURPLE='\033[0;35m'
# NC='\033[0m' # 无色

# echo -e "${CYAN}======= 步骤1: 编译ARM汇编为可执行文件 =======${NC}"
# aarch64-linux-gnu-gcc -static -o test_output ./test_output.s
# if [ $? -eq 0 ]; then
#     echo -e "${GREEN}✓ 编译成功，生成 test_output 可执行文件${NC}"
# else
#     echo -e "${RED}✗ 编译失败${NC}"
#     exit 1
# fi

# echo -e "${CYAN}======= 步骤2: 使用QEMU运行可执行文件 =======${NC}"
# echo -e "${PURPLE}程序输出:${NC}"
# qemu-aarch64 ./test_output
# ret=$?
# echo -e "${CYAN}${ret}${NC}"

# echo -e "${CYAN}======= 步骤3: 删除可执行文件 =======${NC}"
# rm -f test_output
# if [ $? -eq 0 ]; then
#     echo -e "${GREEN}✓ 已删除 test_output 可执行文件${NC}"
# else
#     echo -e "${RED}✗ 删除 test_output 失败${NC}"
# fi

aarch64-linux-gnu-gcc -static -o ./test_results/test_output_iropt ./test_results/test_output_iropt.s
qemu-aarch64 ./test_results/test_output_iropt
ret=$?
echo -e "${ret}"
rm -f ./test_results/test_output_iropt