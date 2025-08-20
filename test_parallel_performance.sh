#!/bin/bash

# 并行化性能验证脚本
# 对比启用和禁用LoopParallelPass的性能差异

TEST_CASE="testdata/performance/matmul1.sy"
INPUT_FILE="testdata/performance/matmul1.in"
EXPECTED_OUTPUT="testdata/performance/matmul1.out"

echo "=========================================="
echo "并行化性能验证测试"
echo "测试用例: $TEST_CASE"
echo "=========================================="

# 清理之前的结果
rm -rf ./parallel_test_results
mkdir -p ./parallel_test_results

echo ""
echo "步骤1: 编译当前版本（启用并行化）"
echo "----------------------------------------"
./compile.sh
if [ $? -ne 0 ]; then
    echo "❌ 编译失败"
    exit 1
fi
cp ./build/bin/compiler ./parallel_test_results/compiler_with_parallel

echo ""
echo "步骤2: 禁用LoopParallelPass并重新编译"
echo "----------------------------------------"
# 备份原始文件
cp src/ir/IROptimizer.cpp src/ir/IROptimizer.cpp.backup

# 禁用LoopParallelPass
sed -i 's/passManager->addPass(std::make_unique<LoopParallelPass>());/\/\/ passManager->addPass(std::make_unique<LoopParallelPass>()); \/\/ 临时禁用用于性能对比/' src/ir/IROptimizer.cpp

./compile.sh
if [ $? -ne 0 ]; then
    echo "❌ 编译失败"
    # 恢复原始文件
    mv src/ir/IROptimizer.cpp.backup src/ir/IROptimizer.cpp
    exit 1
fi
cp ./build/bin/compiler ./parallel_test_results/compiler_without_parallel

# 恢复原始文件
mv src/ir/IROptimizer.cpp.backup src/ir/IROptimizer.cpp

echo ""
echo "步骤3: 性能测试"
echo "----------------------------------------"

# 测试函数
run_test() {
    local compiler_path=$1
    local test_name=$2
    local output_dir="./parallel_test_results/${test_name}"

    echo "测试: $test_name"
    mkdir -p "$output_dir"

    # 编译测试用例生成汇编代码
    echo "  编译中..."
    cd "$output_dir"
    $compiler_path --enable-all-opt "$TEST_CASE" > compile.log 2>&1
    if [ $? -ne 0 ]; then
        echo "  ❌ 编译失败"
        cat compile.log
        cd - > /dev/null
        return 1
    fi

    # 查找生成的汇编文件
    asm_file=$(find . -name "*.opt.s" | head -1)
    if [ -z "$asm_file" ]; then
        echo "  ❌ 找不到生成的汇编文件"
        cd - > /dev/null
        return 1
    fi

    # 使用gcc编译汇编文件
    echo "  链接中..."
    gcc -o test_program "$asm_file" -L../../../build/lib -lsysy_runtime -lm > link.log 2>&1
    if [ $? -ne 0 ]; then
        echo "  ❌ 链接失败"
        cat link.log
        cd - > /dev/null
        return 1
    fi

    cd - > /dev/null
    
    # 运行测试（3次取平均）
    echo "  运行测试（3次）..."
    total_time=0
    for i in {1..3}; do
        echo "    第${i}次运行..."
        start_time=$(date +%s.%N)
        timeout 60s "$output_dir/test_program" < "$INPUT_FILE" > "$output_dir/output_$i.txt" 2>&1
        exit_code=$?
        end_time=$(date +%s.%N)
        
        if [ $exit_code -eq 124 ]; then
            echo "    ⚠️  超时（60秒）"
            return 1
        elif [ $exit_code -ne 0 ]; then
            echo "    ❌ 运行失败（退出码: $exit_code）"
            return 1
        fi
        
        # 验证输出正确性
        if [ -f "$EXPECTED_OUTPUT" ]; then
            if ! diff -q "$output_dir/output_$i.txt" "$EXPECTED_OUTPUT" > /dev/null; then
                echo "    ❌ 输出不正确"
                echo "    预期输出:"
                head -5 "$EXPECTED_OUTPUT"
                echo "    实际输出:"
                head -5 "$output_dir/output_$i.txt"
                return 1
            fi
        fi
        
        run_time=$(echo "$end_time - $start_time" | bc)
        echo "    运行时间: ${run_time}s"
        total_time=$(echo "$total_time + $run_time" | bc)
    done
    
    avg_time=$(echo "scale=3; $total_time / 3" | bc)
    echo "  ✅ 平均运行时间: ${avg_time}s"
    echo "$avg_time" > "$output_dir/avg_time.txt"
    return 0
}

# 运行测试
echo ""
echo "测试1: 启用并行化版本"
run_test "./parallel_test_results/compiler_with_parallel" "with_parallel"
with_parallel_success=$?

echo ""
echo "测试2: 禁用并行化版本"
run_test "./parallel_test_results/compiler_without_parallel" "without_parallel"
without_parallel_success=$?

echo ""
echo "步骤4: 结果分析"
echo "----------------------------------------"

if [ $with_parallel_success -eq 0 ] && [ $without_parallel_success -eq 0 ]; then
    with_time=$(cat ./parallel_test_results/with_parallel/avg_time.txt)
    without_time=$(cat ./parallel_test_results/without_parallel/avg_time.txt)
    
    echo "📊 性能对比结果:"
    echo "  启用并行化:  ${with_time}s"
    echo "  禁用并行化:  ${without_time}s"
    
    # 计算加速比
    speedup=$(echo "scale=3; $without_time / $with_time" | bc)
    improvement=$(echo "scale=1; ($without_time - $with_time) / $without_time * 100" | bc)
    
    echo "  加速比:      ${speedup}x"
    echo "  性能提升:    ${improvement}%"
    
    if (( $(echo "$speedup > 1.1" | bc -l) )); then
        echo "🎉 并行化有效！获得了显著加速"
    elif (( $(echo "$speedup > 1.0" | bc -l) )); then
        echo "✅ 并行化有轻微加速"
    else
        echo "⚠️  并行化没有加速，可能存在问题"
    fi
else
    echo "❌ 测试失败，无法进行性能对比"
fi

echo ""
echo "详细结果保存在: ./parallel_test_results/"
echo "=========================================="
