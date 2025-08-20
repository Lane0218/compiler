#!/bin/bash

# 常量传播优化分析脚本
# 分析常量传播的优化效果

set -e

# 颜色定义
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
CYAN='\033[0;36m'
NC='\033[0m'

RESULTS_DIR="cp_test_results"

echo -e "${BLUE}=== 常量传播优化分析 ===${NC}"
echo

if [ ! -d "$RESULTS_DIR" ]; then
    echo -e "${RED}错误: 结果目录不存在，请先运行 ./test_constant_propagation.sh${NC}"
    exit 1
fi

# 分析函数：检查IR文件中的常量传播效果
analyze_ir_optimization() {
    local test_name="$1"
    local result_dir="$RESULTS_DIR/$test_name"
    
    echo -e "${CYAN}=== 分析 $test_name ===${NC}"
    
    # 检查原始IR和优化后IR
    local original_ir="$result_dir/${test_name}.ir"
    local optimized_ir="$result_dir/${test_name}.opt.ir"
    
    if [ -f "$original_ir" ] && [ -f "$optimized_ir" ]; then
        echo "  IR文件对比:"
        
        # 统计原始IR中的指令
        local orig_total=$(grep -c "%" "$original_ir" 2>/dev/null || echo "0")
        local orig_load=$(grep -c " load " "$original_ir" 2>/dev/null || echo "0")
        local orig_store=$(grep -c " store " "$original_ir" 2>/dev/null || echo "0")
        local orig_add=$(grep -c " add " "$original_ir" 2>/dev/null || echo "0")
        local orig_mul=$(grep -c " mul " "$original_ir" 2>/dev/null || echo "0")
        local orig_alloca=$(grep -c " alloca " "$original_ir" 2>/dev/null || echo "0")
        
        # 统计优化后IR中的指令
        local opt_total=$(grep -c "%" "$optimized_ir" 2>/dev/null || echo "0")
        local opt_load=$(grep -c " load " "$optimized_ir" 2>/dev/null || echo "0")
        local opt_store=$(grep -c " store " "$optimized_ir" 2>/dev/null || echo "0")
        local opt_add=$(grep -c " add " "$optimized_ir" 2>/dev/null || echo "0")
        local opt_mul=$(grep -c " mul " "$optimized_ir" 2>/dev/null || echo "0")
        local opt_alloca=$(grep -c " alloca " "$optimized_ir" 2>/dev/null || echo "0")
        
        echo "    原始IR: 总指令=$orig_total, load=$orig_load, store=$orig_store, add=$orig_add, mul=$orig_mul, alloca=$orig_alloca"
        echo "    优化IR: 总指令=$opt_total, load=$opt_load, store=$opt_store, add=$opt_add, mul=$opt_mul, alloca=$opt_alloca"
        
        # 计算优化效果
        if [ "$orig_total" -gt 0 ]; then
            local reduction=$((orig_total - opt_total))
            local reduction_percent=$(echo "scale=1; $reduction * 100 / $orig_total" | bc -l 2>/dev/null || echo "0")
            echo "    指令减少: $reduction ($reduction_percent%)"
        fi
        
        # 检查常量折叠效果
        local orig_constants=$(grep -c "i32 [0-9]" "$original_ir" 2>/dev/null || echo "0")
        local opt_constants=$(grep -c "i32 [0-9]" "$optimized_ir" 2>/dev/null || echo "0")
        echo "    常量数量: 原始=$orig_constants, 优化=$opt_constants"
        
        # 检查是否有明显的常量传播
        if [ "$opt_load" -lt "$orig_load" ]; then
            echo -e "${GREEN}    ✓ Load指令减少，可能有常量传播${NC}"
        fi
        
        if [ "$opt_add" -lt "$orig_add" ] || [ "$opt_mul" -lt "$orig_mul" ]; then
            echo -e "${GREEN}    ✓ 算术指令减少，可能有常量折叠${NC}"
        fi
        
        if [ "$opt_alloca" -lt "$orig_alloca" ]; then
            echo -e "${GREEN}    ✓ Alloca指令减少，变量被优化掉${NC}"
        fi
        
    else
        echo -e "${YELLOW}  IR文件不完整，跳过分析${NC}"
    fi
    
    # 检查编译日志中的优化信息
    local log_file="$RESULTS_DIR/${test_name}.log"
    if [ -f "$log_file" ]; then
        echo "  编译日志分析:"
        
        # 查找常量传播相关的日志
        local cp_mentions=$(grep -c -i "constant.*propagat\|常量传播\|constant.*fold\|常量折叠" "$log_file" 2>/dev/null || echo "0")
        if [ "$cp_mentions" -gt 0 ]; then
            echo -e "${GREEN}    ✓ 发现 $cp_mentions 处常量传播相关日志${NC}"
            grep -i "constant.*propagat\|常量传播\|constant.*fold\|常量折叠" "$log_file" | head -3 | sed 's/^/      /'
        else
            echo -e "${YELLOW}    ! 未发现明显的常量传播日志${NC}"
        fi
        
        # 查找优化相关的错误或警告
        local errors=$(grep -c -i "error\|错误" "$log_file" 2>/dev/null || echo "0")
        local warnings=$(grep -c -i "warning\|警告" "$log_file" 2>/dev/null || echo "0")
        
        if [ "$errors" -gt 0 ]; then
            echo -e "${RED}    ⚠ 发现 $errors 个错误${NC}"
        fi
        
        if [ "$warnings" -gt 0 ]; then
            echo -e "${YELLOW}    ⚠ 发现 $warnings 个警告${NC}"
        fi
    fi
    
    echo
}

# 分析所有测试用例
for result_dir in "$RESULTS_DIR"/*; do
    if [ -d "$result_dir" ]; then
        test_name=$(basename "$result_dir")
        analyze_ir_optimization "$test_name"
    fi
done

# 生成总结报告
echo -e "${BLUE}=== 常量传播优化总结 ===${NC}"

total_tests=0
successful_optimizations=0
total_instruction_reduction=0

for result_dir in "$RESULTS_DIR"/*; do
    if [ -d "$result_dir" ]; then
        test_name=$(basename "$result_dir")
        total_tests=$((total_tests + 1))
        
        original_ir="$result_dir/${test_name}.ir"
        optimized_ir="$result_dir/${test_name}.opt.ir"
        
        if [ -f "$original_ir" ] && [ -f "$optimized_ir" ]; then
            orig_total=$(grep -c "%" "$original_ir" 2>/dev/null || echo "0")
            opt_total=$(grep -c "%" "$optimized_ir" 2>/dev/null || echo "0")
            
            if [ "$opt_total" -lt "$orig_total" ]; then
                successful_optimizations=$((successful_optimizations + 1))
                reduction=$((orig_total - opt_total))
                total_instruction_reduction=$((total_instruction_reduction + reduction))
            fi
        fi
    fi
done

echo "总测试数: $total_tests"
echo "有优化效果的测试: $successful_optimizations"
echo "总指令减少数: $total_instruction_reduction"

if [ $total_tests -gt 0 ]; then
    optimization_rate=$(echo "scale=1; $successful_optimizations * 100 / $total_tests" | bc -l 2>/dev/null || echo "0")
    avg_reduction=$(echo "scale=1; $total_instruction_reduction / $total_tests" | bc -l 2>/dev/null || echo "0")
    
    echo "优化成功率: ${optimization_rate}%"
    echo "平均指令减少数: $avg_reduction"
fi

echo
if [ $successful_optimizations -gt 0 ]; then
    echo -e "${GREEN}✅ 常量传播优化正常工作！${NC}"
else
    echo -e "${YELLOW}⚠️ 常量传播优化效果不明显${NC}"
fi

echo -e "${CYAN}建议:${NC}"
echo "1. 检查常量传播pass是否正确启用"
echo "2. 确认常量折叠功能是否实现"
echo "3. 验证跨基本块的常量传播是否工作"
echo "4. 检查函数间常量传播的实现"
