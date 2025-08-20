#!/bin/bash

# 常量传播优化测试脚本
# 编译、运行并验证常量传播测试用例的正确性

set -e

# 颜色定义
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
CYAN='\033[0;36m'
NC='\033[0m'

TEST_DIR="tests/cp_tests"
RESULTS_DIR="cp_test_results"

mkdir -p "$RESULTS_DIR"

echo -e "${BLUE}=== 常量传播优化测试 ===${NC}"
echo

# 检查编译器
if [ ! -f "./build/bin/compiler" ]; then
    echo -e "${YELLOW}编译器不存在，正在编译...${NC}"
    ./compile.sh
fi

# 测试用例和预期结果
declare -A expected_results=(
    ["basic_constant_prop"]="352"
    ["control_flow_cp"]="240"
    ["array_global_cp"]="1610"
    ["function_cp"]="195"
    ["complex_control_flow"]="200"
    ["edge_cases_cp"]="792"
)

# 统计变量
total_tests=0
passed_tests=0

echo -e "${CYAN}测试用例预期结果:${NC}"
for test_name in "${!expected_results[@]}"; do
    echo "  $test_name: ${expected_results[$test_name]}"
done
echo

# 运行每个测试用例
for test_name in "${!expected_results[@]}"; do
    test_file="$TEST_DIR/${test_name}.sy"
    expected_output="${expected_results[$test_name]}"
    
    if [ ! -f "$test_file" ]; then
        echo -e "${RED}测试文件不存在: $test_file${NC}"
        continue
    fi
    
    echo -e "${BLUE}测试: $test_name${NC}"
    total_tests=$((total_tests + 1))
    
    # 使用srunir.sh编译和运行
    log_file="$RESULTS_DIR/${test_name}.log"
    if ./srunir.sh "$test_file" > "$log_file" 2>&1; then
        echo -e "${GREEN}  ✓ 编译和运行成功${NC}"
        
        # 检查生成的文件
        output_dir="${test_name}"
        if [ -d "$output_dir" ]; then
            # 清理旧的结果目录（如果存在）
            result_dir="$RESULTS_DIR/$test_name"
            if [ -d "$result_dir" ]; then
                rm -rf "$result_dir"
            fi
            # 移动结果到结果目录
            mv "$output_dir" "$RESULTS_DIR/"
            
            # 检查输出文件
            actual_file="$result_dir/${test_name}.out"
            if [ -f "$actual_file" ]; then
                # 读取实际输出（第一行是程序输出，最后一行是返回码）
                actual_output=$(head -1 "$actual_file" 2>/dev/null || echo "")
                actual_return_code=$(tail -1 "$actual_file" 2>/dev/null || echo "1")
                
                echo "    预期输出: $expected_output"
                echo "    实际输出: $actual_output"
                echo "    返回码: $actual_return_code"
                
                # 验证结果
                if [ "$actual_output" = "$expected_output" ] && [ "$actual_return_code" = "0" ]; then
                    echo -e "${GREEN}  ✓ 程序输出正确${NC}"
                    passed_tests=$((passed_tests + 1))
                else
                    echo -e "${RED}  ✗ 程序输出不正确${NC}"
                    if [ "$actual_output" != "$expected_output" ]; then
                        echo -e "${RED}    输出值不匹配${NC}"
                    fi
                    if [ "$actual_return_code" != "0" ]; then
                        echo -e "${RED}    程序异常退出 (返回码: $actual_return_code)${NC}"
                    fi
                fi
            else
                echo -e "${RED}  ✗ 输出文件不存在${NC}"
            fi
        else
            echo -e "${RED}  ✗ 输出目录不存在${NC}"
        fi
    else
        echo -e "${RED}  ✗ 编译或运行失败${NC}"
        echo "    错误信息:"
        tail -5 "$log_file" | sed 's/^/      /'
    fi
    
    echo
done

# 生成测试报告
echo -e "${BLUE}=== 测试结果 ===${NC}"
echo "总测试数: $total_tests"
echo -e "通过测试: ${GREEN}$passed_tests${NC}"
echo -e "失败测试: ${RED}$((total_tests - passed_tests))${NC}"

if [ $total_tests -gt 0 ]; then
    success_rate=$(echo "scale=1; $passed_tests * 100 / $total_tests" | bc -l 2>/dev/null || echo "0")
    echo "成功率: ${success_rate}%"
fi

echo
if [ $passed_tests -eq $total_tests ]; then
    echo -e "${GREEN}🎉 所有常量传播测试通过！${NC}"
    exit 0
else
    echo -e "${RED}❌ 有 $((total_tests - passed_tests)) 个测试失败${NC}"
    exit 1
fi
