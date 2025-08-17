#!/bin/bash

echo "=========================================="
echo "    并行化分析测试脚本"
echo "=========================================="

# 测试用例目录
TEST_DIR="test_parallelization"

# 检查测试目录是否存在
if [ ! -d "$TEST_DIR" ]; then
    echo "错误：测试目录 $TEST_DIR 不存在"
    exit 1
fi

# 编译项目
echo "=== 编译项目 ==="
./compile.sh
if [ $? -ne 0 ]; then
    echo "错误：编译失败"
    exit 1
fi

echo ""
echo "=== 开始测试并行化分析 ==="

# 测试用例列表和预期结果
declare -A test_cases=(
    ["simple_parallel.c"]="简单可并行循环 - 预期：可并行化"
    ["loop_carried_dep.c"]="循环携带依赖 - 预期：不可并行化"
    ["nested_loop.c"]="嵌套循环 - 预期：外层可并行，内层不并行"
    ["reduction.c"]="归约操作 - 预期：归约并行策略"
)

# 运行每个测试用例
for test_file in "${!test_cases[@]}"; do
    echo ""
    echo "=========================================="
    echo "测试: $test_file"
    echo "说明: ${test_cases[$test_file]}"
    echo "=========================================="
    
    test_path="$TEST_DIR/$test_file"
    
    if [ ! -f "$test_path" ]; then
        echo "警告：测试文件 $test_path 不存在，跳过"
        continue
    fi
    
    echo "运行: ./run.sh $test_path"
    echo ""
    
    # 运行测试并过滤并行化分析相关的输出
    ./run.sh "$test_path" 2>&1 | grep -A 50 -B 5 "ParallelizabilityAnalysis"
    
    echo ""
    echo "----------------------------------------"
done

echo ""
echo "=========================================="
echo "    测试完成"
echo "=========================================="
echo ""
echo "请检查上述输出中的并行化分析结果："
echo "1. 基础分析是否正确识别了循环特征"
echo "2. 嵌套循环关系是否正确构建"
echo "3. 并行化决策是否符合预期"
echo "4. 依赖分析是否准确"
