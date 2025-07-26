#!/bin/bash

# 颜色定义
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[0;33m'
BLUE='\033[0;34m'
NC='\033[0m' # No Color

# 符号定义
CHECK_MARK='\u2714'
CROSS_MARK='\u2718'

# 设置总结日志文件
SUMMARY_LOG="temp_file/test_results/00_all_summary.log"

# 确保测试结果目录存在
mkdir -p temp_file/test_results

# 清空已有的总结日志文件
> "$SUMMARY_LOG"

# 向终端输出带颜色的文本，向日志文件输出无颜色文本
log_echo() {
    # 终端输出（带颜色）
    echo -e "$1"
    
    # 创建无颜色的版本写入日志文件
    local log_content="$1"
    
    # 直接用纯文本版本替代有颜色版本，而不是用sed替换
    case "$log_content" in
        *"${GREEN}${CHECK_MARK}"*)
            log_content="[PASS]${log_content#*${CHECK_MARK}}"
            log_content=${log_content//${GREEN}/}
            log_content=${log_content//${NC}/}
            ;;
        *"${RED}${CROSS_MARK}"*)
            log_content="[FAIL]${log_content#*${CROSS_MARK}}"
            log_content=${log_content//${RED}/}
            log_content=${log_content//${NC}/}
            ;;
        *"${YELLOW}${CROSS_MARK}"*)
            log_content="[SKIP]${log_content#*${CROSS_MARK}}"
            log_content=${log_content//${YELLOW}/}
            log_content=${log_content//${NC}/}
            ;;
        *"${BLUE}"*)
            log_content=${log_content//${BLUE}/}
            log_content=${log_content//${NC}/}
            ;;
    esac
    
    echo "$log_content" >> "$SUMMARY_LOG"
}

# 写入日志文件标题
echo "=============================================" >> "$SUMMARY_LOG"
echo "          SysY编译器测试结果摘要" >> "$SUMMARY_LOG"
echo "=============================================" >> "$SUMMARY_LOG"
echo "运行日期: $(date)" >> "$SUMMARY_LOG"
echo "=============================================" >> "$SUMMARY_LOG"
echo "" >> "$SUMMARY_LOG"

log_echo "${BLUE}====== 开始测试 testdata 中的所有 .sy 文件 ======${NC}"

# 统计变量
total=0
passed=0
failed=0
skipped=0
timeout_count=0

# 超时设置（秒）
TIMEOUT_SECONDS=10

# 递归查找所有.sy文件的函数
find_and_test_syfiles() {
    local dir="$1"
    # 遍历目录下的所有.sy文件
    for syfile in "$dir"/*.sy; do
        # 确保文件存在（防止通配符未匹配任何文件）
        if [ ! -f "$syfile" ]; then
            continue
        fi
        
        # 获取文件名（不含路径和扩展名）
        basename=$(basename "$syfile" .sy)
        dirname=$(dirname "$syfile")
        outfile="${dirname}/${basename}.out"
        infile="${dirname}/${basename}.in"
        logfile="temp_file/test_results/${basename}.log"
        
        # 检查对应的.out文件是否存在
        if [ ! -f "$outfile" ]; then
            log_echo "${YELLOW}${CROSS_MARK} 跳过: $basename (找不到输出文件)${NC}"
            skipped=$((skipped + 1))
            continue
        fi
        
        total=$((total + 1))

        # 编译.sy文件，使用timeout命令限制时间，输出重定向到log文件
        timeout $TIMEOUT_SECONDS ./build/bin/compiler "$syfile" --enable-ir-opt --no-output-dir -o temp_file/test_results/test_output.s > "$logfile" 2>&1
        compile_exit_code=$?

        if [ $compile_exit_code -eq 124 ]; then
            # timeout命令返回124表示超时
            log_echo "${YELLOW}${CROSS_MARK} $basename (编译超时 > ${TIMEOUT_SECONDS}s)${NC}"
            echo "编译超时: 超过 ${TIMEOUT_SECONDS} 秒" >> "$logfile"
            timeout_count=$((timeout_count + 1))
            failed=$((failed + 1))
            continue
        elif [ $compile_exit_code -ne 0 ]; then
            log_echo "${RED}${CROSS_MARK} $basename (编译失败)${NC}"
            # log_echo "详细信息请查看: $logfile"
            failed=$((failed + 1))
            continue
        fi
        
        # 检查是否存在对应的输入文件，使用timeout限制运行时间
        if [ -f "$infile" ]; then
            # 使用输入文件运行测试，追加输出到log文件
            result=$(timeout $TIMEOUT_SECONDS bash -c "cat '$infile' | ./temp_file/shells/test_arm.sh 2>> '$logfile'" | tail -n 1)
            run_exit_code=${PIPESTATUS[0]}
        else
            # 不使用输入文件直接运行测试，追加输出到log文件
            result=$(timeout $TIMEOUT_SECONDS ./temp_file/shells/test_arm.sh 2>> "$logfile" | tail -n 1)
            run_exit_code=$?
        fi

        # 检查运行是否超时
        if [ $run_exit_code -eq 124 ]; then
            log_echo "${YELLOW}${CROSS_MARK} $basename (运行超时 > ${TIMEOUT_SECONDS}s)${NC}"
            echo "运行超时: 超过 ${TIMEOUT_SECONDS} 秒" >> "$logfile"
            timeout_count=$((timeout_count + 1))
            failed=$((failed + 1))
            continue
        fi
        
        # 获取预期输出
        expected=$(cat "$outfile" | tr -d '\r' | tr -d '\n')
        
        # 比较结果
        if [ "$result" = "$expected" ]; then
            log_echo "${GREEN}${CHECK_MARK} $basename${NC}"
            passed=$((passed + 1))
        else
            log_echo "${RED}${CROSS_MARK} $basename (结果不匹配)${NC}"
            echo "  预期: $expected" >> "$logfile"
            echo "  实际: $result" >> "$logfile"
            # log_echo "详细信息请查看: $logfile"
            failed=$((failed + 1))
        fi
    done

    # 递归处理子目录
    for subdir in "$dir"/*/; do
        if [ -d "$subdir" ]; then
            find_and_test_syfiles "$subdir"
        fi
    done
}

# 开始递归查找和测试
find_and_test_syfiles "testdata"

# 清理临时汇编文件
rm -f temp_file/test_results/test_output.s
rm -f temp_file/test_results/test_output

# 输出总结
log_echo "${BLUE}====== 测试完成 ======${NC}"
log_echo "总共测试: $total"
log_echo "${GREEN}通过: $passed${NC}"
log_echo "${RED}失败: $failed${NC}"
log_echo "${YELLOW}跳过: $skipped${NC}"
if [ $timeout_count -gt 0 ]; then
    log_echo "${YELLOW}超时: $timeout_count (超过 ${TIMEOUT_SECONDS}s)${NC}"
fi
log_echo "所有测试日志保存在: temp_file/test_results/"

# 添加漂亮的摘要信息到日志文件
echo "" >> "$SUMMARY_LOG"
echo "=============================================" >> "$SUMMARY_LOG"
echo "测试统计:" >> "$SUMMARY_LOG"
echo "--------------------------------------------" >> "$SUMMARY_LOG"
echo "总共测试: $total 个测试用例" >> "$SUMMARY_LOG"
echo "通过:    $passed" >> "$SUMMARY_LOG"
echo "失败:    $failed" >> "$SUMMARY_LOG"
echo "跳过:    $skipped" >> "$SUMMARY_LOG"
if [ $timeout_count -gt 0 ]; then
    echo "超时:    $timeout_count (超过 ${TIMEOUT_SECONDS}s)" >> "$SUMMARY_LOG"
fi
echo "=============================================" >> "$SUMMARY_LOG"
echo "" >> "$SUMMARY_LOG"
echo "测试完成时间: $(date)" >> "$SUMMARY_LOG"

# 保存测试统计信息到CSV文件
CSV_FILE="test_statistics.csv"
CURRENT_TIME=$(date '+%Y-%m-%d %H:%M:%S')

# 如果CSV文件不存在，创建并添加表头
if [ ! -f "$CSV_FILE" ]; then
    echo "测试时间,总共测试,通过,失败,跳过,超时" > "$CSV_FILE"
fi

# 添加当前测试结果到CSV文件
echo "$CURRENT_TIME,$total,$passed,$failed,$skipped,$timeout_count" >> "$CSV_FILE"

log_echo "${BLUE}测试统计已保存到: $CSV_FILE${NC}"