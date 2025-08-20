#!/bin/bash

# 简化的并行化性能验证脚本
# 使用srun.sh对比启用和禁用LoopParallelPass的性能差异

TEST_CASE="testdata/performance/matmul1.sy"

echo "=========================================="
echo "并行化性能验证测试"
echo "测试用例: $TEST_CASE"
echo "=========================================="

# 清理之前的结果
rm -rf ./parallel_simple_results
mkdir -p ./parallel_simple_results

echo ""
echo "步骤1: 测试当前版本（启用并行化）"
echo "----------------------------------------"

echo "运行测试（3次）..."
total_time_parallel=0
success_count_parallel=0

for i in {1..3}; do
    echo "  第${i}次运行..."
    
    # 使用srun.sh运行测试
    start_time=$(date +%s.%N)
    timeout 120s ./srun.sh "$TEST_CASE" > "./parallel_simple_results/parallel_run_$i.txt" 2>&1
    exit_code=$?
    end_time=$(date +%s.%N)
    
    if [ $exit_code -eq 124 ]; then
        echo "    ⚠️  超时（120秒）"
        continue
    elif [ $exit_code -ne 0 ]; then
        echo "    ❌ 运行失败（退出码: $exit_code）"
        continue
    fi
    
    # 检查是否测试通过（忽略ANSI颜色代码）
    if grep -q "测试通过" "./parallel_simple_results/parallel_run_$i.txt"; then
        # 尝试提取性能信息
        performance_line=$(grep "我们:" "./parallel_simple_results/parallel_run_$i.txt" | head -1)
        if [ -n "$performance_line" ]; then
            # 从性能行中提取时间
            our_time=$(echo "$performance_line" | sed -n 's/.*我们: \([0-9.]*\)s.*/\1/p')
            if [ -n "$our_time" ]; then
                echo "    运行时间: ${our_time}s"
                total_time_parallel=$(echo "$total_time_parallel + $our_time" | bc)
                success_count_parallel=$((success_count_parallel + 1))
            else
                # 使用wall clock时间
                run_time=$(echo "$end_time - $start_time" | bc)
                echo "    运行时间: ${run_time}s (wall clock)"
                total_time_parallel=$(echo "$total_time_parallel + $run_time" | bc)
                success_count_parallel=$((success_count_parallel + 1))
            fi
        else
            run_time=$(echo "$end_time - $start_time" | bc)
            echo "    运行时间: ${run_time}s (wall clock)"
            total_time_parallel=$(echo "$total_time_parallel + $run_time" | bc)
            success_count_parallel=$((success_count_parallel + 1))
        fi
    else
        echo "    ❌ 测试失败"
    fi
done

if [ $success_count_parallel -eq 0 ]; then
    echo "❌ 启用并行化版本测试失败"
    exit 1
fi

avg_time_parallel=$(echo "scale=3; $total_time_parallel / $success_count_parallel" | bc)
echo "✅ 启用并行化平均时间: ${avg_time_parallel}s (基于 $success_count_parallel 次成功运行)"

echo ""
echo "步骤2: 禁用LoopParallelPass并测试"
echo "----------------------------------------"

# 备份原始文件
cp src/ir/IROptimizer.cpp src/ir/IROptimizer.cpp.backup

# 禁用LoopParallelPass
sed -i 's/passManager->addPass(std::make_unique<LoopParallelPass>());/\/\/ passManager->addPass(std::make_unique<LoopParallelPass>()); \/\/ 临时禁用用于性能对比/' src/ir/IROptimizer.cpp

echo "重新编译..."
./compile.sh > /dev/null 2>&1
if [ $? -ne 0 ]; then
    echo "❌ 编译失败"
    mv src/ir/IROptimizer.cpp.backup src/ir/IROptimizer.cpp
    exit 1
fi

echo "运行测试（3次）..."
total_time_serial=0
success_count_serial=0

for i in {1..3}; do
    echo "  第${i}次运行..."
    
    # 使用srun.sh运行测试
    start_time=$(date +%s.%N)
    timeout 120s ./srun.sh "$TEST_CASE" > "./parallel_simple_results/serial_run_$i.txt" 2>&1
    exit_code=$?
    end_time=$(date +%s.%N)
    
    if [ $exit_code -eq 124 ]; then
        echo "    ⚠️  超时（120秒）"
        continue
    elif [ $exit_code -ne 0 ]; then
        echo "    ❌ 运行失败（退出码: $exit_code）"
        continue
    fi
    
    # 检查是否测试通过（忽略ANSI颜色代码）
    if grep -q "测试通过" "./parallel_simple_results/serial_run_$i.txt"; then
        # 尝试提取性能信息
        performance_line=$(grep "我们:" "./parallel_simple_results/serial_run_$i.txt" | head -1)
        if [ -n "$performance_line" ]; then
            # 从性能行中提取时间
            our_time=$(echo "$performance_line" | sed -n 's/.*我们: \([0-9.]*\)s.*/\1/p')
            if [ -n "$our_time" ]; then
                echo "    运行时间: ${our_time}s"
                total_time_serial=$(echo "$total_time_serial + $our_time" | bc)
                success_count_serial=$((success_count_serial + 1))
            else
                # 使用wall clock时间
                run_time=$(echo "$end_time - $start_time" | bc)
                echo "    运行时间: ${run_time}s (wall clock)"
                total_time_serial=$(echo "$total_time_serial + $run_time" | bc)
                success_count_serial=$((success_count_serial + 1))
            fi
        else
            run_time=$(echo "$end_time - $start_time" | bc)
            echo "    运行时间: ${run_time}s (wall clock)"
            total_time_serial=$(echo "$total_time_serial + $run_time" | bc)
            success_count_serial=$((success_count_serial + 1))
        fi
    else
        echo "    ❌ 测试失败"
    fi
done

# 恢复原始文件
mv src/ir/IROptimizer.cpp.backup src/ir/IROptimizer.cpp

# 重新编译回原始版本
echo "恢复原始版本..."
./compile.sh > /dev/null 2>&1

if [ $success_count_serial -eq 0 ]; then
    echo "❌ 禁用并行化版本测试失败"
    exit 1
fi

avg_time_serial=$(echo "scale=3; $total_time_serial / $success_count_serial" | bc)
echo "✅ 禁用并行化平均时间: ${avg_time_serial}s (基于 $success_count_serial 次成功运行)"

echo ""
echo "步骤3: 结果分析"
echo "----------------------------------------"

echo "📊 性能对比结果:"
echo "  启用并行化:  ${avg_time_parallel}s"
echo "  禁用并行化:  ${avg_time_serial}s"

# 计算加速比
speedup=$(echo "scale=3; $avg_time_serial / $avg_time_parallel" | bc)
improvement=$(echo "scale=1; ($avg_time_serial - $avg_time_parallel) / $avg_time_serial * 100" | bc)

echo "  加速比:      ${speedup}x"
echo "  性能提升:    ${improvement}%"

if (( $(echo "$speedup > 1.1" | bc -l) )); then
    echo "🎉 并行化有效！获得了显著加速"
elif (( $(echo "$speedup > 1.0" | bc -l) )); then
    echo "✅ 并行化有轻微加速"
else
    echo "⚠️  并行化没有加速，可能存在问题或测试用例不适合并行化"
fi

echo ""
echo "详细结果保存在: ./parallel_simple_results/"
echo "=========================================="
