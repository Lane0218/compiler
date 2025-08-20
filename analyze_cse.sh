#!/bin/bash

# CSE优化效果分析脚本
# 详细分析CSE优化的效果和正确性

set -e

# 颜色定义
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
CYAN='\033[0;36m'
NC='\033[0m'

RESULTS_DIR="cse_test_results"

echo -e "${BLUE}=== CSE优化效果分析 ===${NC}"
echo

if [ ! -d "$RESULTS_DIR" ]; then
    echo -e "${RED}错误: 结果目录不存在，请先运行 ./test_cse.sh${NC}"
    exit 1
fi

# 分析函数：检查IR文件中的CSE效果
analyze_ir_file() {
    local ir_file="$1"
    local test_name="$2"
    
    if [ ! -f "$ir_file" ]; then
        echo -e "${RED}  IR文件不存在: $ir_file${NC}"
        return
    fi
    
    echo -e "${CYAN}分析 $test_name 的IR文件:${NC}"
    
    # 统计各种指令
    local total_insts=$(grep -c "%" "$ir_file" 2>/dev/null || echo "0")
    local add_insts=$(grep -c " add " "$ir_file" 2>/dev/null || echo "0")
    local sub_insts=$(grep -c " sub " "$ir_file" 2>/dev/null || echo "0")
    local mul_insts=$(grep -c " mul " "$ir_file" 2>/dev/null || echo "0")
    local div_insts=$(grep -c " div " "$ir_file" 2>/dev/null || echo "0")
    local load_insts=$(grep -c " load " "$ir_file" 2>/dev/null || echo "0")
    local store_insts=$(grep -c " store " "$ir_file" 2>/dev/null || echo "0")
    local gep_insts=$(grep -c " getelementptr " "$ir_file" 2>/dev/null || echo "0")
    local and_insts=$(grep -c " and " "$ir_file" 2>/dev/null || echo "0")
    local or_insts=$(grep -c " or " "$ir_file" 2>/dev/null || echo "0")
    local xor_insts=$(grep -c " xor " "$ir_file" 2>/dev/null || echo "0")
    local shl_insts=$(grep -c " shl " "$ir_file" 2>/dev/null || echo "0")
    local ashr_insts=$(grep -c " ashr " "$ir_file" 2>/dev/null || echo "0")
    
    echo "  总指令数: $total_insts"
    echo "  算术指令:"
    echo "    add: $add_insts, sub: $sub_insts, mul: $mul_insts, div: $div_insts"
    echo "  内存指令:"
    echo "    load: $load_insts, store: $store_insts, getelementptr: $gep_insts"
    echo "  位运算指令:"
    echo "    and: $and_insts, or: $or_insts, xor: $xor_insts, shl: $shl_insts, ashr: $ashr_insts"
    
    # 检查是否有明显的重复模式（简单启发式）
    echo "  重复模式检查:"
    
    # 检查重复的add指令
    local add_patterns=$(grep " add " "$ir_file" | sort | uniq -c | awk '$1 > 1 {count++} END {print count+0}')
    if [ "$add_patterns" -gt 0 ]; then
        echo -e "    ${YELLOW}发现 $add_patterns 个重复的add模式${NC}"
    fi
    
    # 检查重复的load指令
    local load_patterns=$(grep " load " "$ir_file" | sort | uniq -c | awk '$1 > 1 {count++} END {print count+0}')
    if [ "$load_patterns" -gt 0 ]; then
        echo -e "    ${YELLOW}发现 $load_patterns 个重复的load模式${NC}"
    fi
    
    echo
}

# 分析日志文件中的CSE信息
analyze_log_file() {
    local log_file="$1"
    local test_name="$2"
    
    if [ ! -f "$log_file" ]; then
        echo -e "${RED}  日志文件不存在: $log_file${NC}"
        return
    fi
    
    echo -e "${CYAN}分析 $test_name 的编译日志:${NC}"
    
    # 提取CSE相关信息
    local cse_start=$(grep -c "开始公共子表达式消除" "$log_file" 2>/dev/null || echo "0")
    local cse_eliminations=$(grep -c "消除重复表达式" "$log_file" 2>/dev/null || echo "0")
    local cse_total=$(grep "总共消除了" "$log_file" | tail -1 | grep -o '[0-9]\+' | head -1 || echo "0")
    local cse_cross_bb=$(grep -c "跨基本块消除重复表达式" "$log_file" 2>/dev/null || echo "0")
    local cse_blocked=$(grep -c "跨基本块CSE被阻止" "$log_file" 2>/dev/null || echo "0")
    
    echo "  CSE Pass执行次数: $cse_start"
    echo "  单次消除记录: $cse_eliminations"
    echo "  总消除数量: $cse_total"
    echo "  跨基本块消除: $cse_cross_bb"
    echo "  被阻止的跨BB优化: $cse_blocked"
    
    # 显示具体的CSE消除信息
    if [ "$cse_eliminations" -gt 0 ]; then
        echo "  具体消除的表达式:"
        grep "消除重复表达式" "$log_file" | sed 's/^/    /' | head -10
        if [ "$cse_eliminations" -gt 10 ]; then
            echo "    ... (还有 $((cse_eliminations - 10)) 个)"
        fi
    fi
    
    echo
}

# 比较优化前后的效果（如果有的话）
compare_optimization() {
    local test_name="$1"
    local result_dir="$RESULTS_DIR/$test_name"
    
    echo -e "${CYAN}优化效果对比 - $test_name:${NC}"
    
    # 这里可以添加更复杂的对比逻辑
    # 比如运行未优化版本进行对比
    
    local ir_file="$result_dir/$test_name.opt.ir"
    if [ -f "$ir_file" ]; then
        local total_insts=$(grep -c "%" "$ir_file" 2>/dev/null || echo "0")
        echo "  优化后总指令数: $total_insts"
        
        # 估算CSE可能节省的指令数
        local log_file="$result_dir.log"
        local eliminated=$(grep "总共消除了" "$log_file" | tail -1 | grep -o '[0-9]\+' | head -1 || echo "0")
        if [ "$eliminated" -gt 0 ]; then
            local estimated_original=$((total_insts + eliminated))
            local reduction_percent=$(echo "scale=2; $eliminated * 100 / $estimated_original" | bc -l 2>/dev/null || echo "0")
            echo "  估算原始指令数: $estimated_original"
            echo "  CSE消除指令数: $eliminated"
            echo "  指令减少比例: ${reduction_percent}%"
        fi
    fi
    
    echo
}

# 主分析循环
for result_dir in "$RESULTS_DIR"/*; do
    if [ -d "$result_dir" ]; then
        test_name=$(basename "$result_dir")
        log_file="$result_dir.log"
        ir_file="$result_dir/$test_name.opt.ir"
        
        echo -e "${BLUE}=== 分析测试: $test_name ===${NC}"
        
        analyze_log_file "$log_file" "$test_name"
        analyze_ir_file "$ir_file" "$test_name"
        compare_optimization "$test_name"
        
        echo -e "${BLUE}================================${NC}"
        echo
    fi
done

# 生成总结报告
echo -e "${GREEN}=== 总结报告 ===${NC}"

total_eliminations=0
total_tests=0

for result_dir in "$RESULTS_DIR"/*; do
    if [ -d "$result_dir" ]; then
        total_tests=$((total_tests + 1))
        log_file="$result_dir.log"
        if [ -f "$log_file" ]; then
            eliminated=$(grep "总共消除了" "$log_file" | tail -1 | grep -o '[0-9]\+' | head -1 || echo "0")
            total_eliminations=$((total_eliminations + eliminated))
        fi
    fi
done

echo "总测试数: $total_tests"
echo "总CSE消除数: $total_eliminations"
if [ $total_tests -gt 0 ]; then
    avg_eliminations=$(echo "scale=2; $total_eliminations / $total_tests" | bc -l 2>/dev/null || echo "0")
    echo "平均每测试消除数: $avg_eliminations"
fi

echo -e "${GREEN}分析完成！${NC}"
