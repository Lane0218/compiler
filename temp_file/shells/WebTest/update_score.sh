#!/bin/bash

# 性能分数更新脚本
# 自动解析HTML文件并计算性能分数

echo "🚀 性能分数更新脚本"
echo "============================================================"

# 检查是否在WebTest目录
if [[ ! $(basename "$PWD") == "WebTest" ]]; then
    echo "⚠️  请在WebTest目录下运行此脚本"
    echo "当前目录: $PWD"
    exit 1
fi

# 检查必要文件
echo "🔍 检查必要文件..."
missing_files=()

for file in "result.html" "parse_test_results.py" "calculate_performance_score.py" "test_times_dict.json"; do
    if [[ ! -f "$file" ]]; then
        missing_files+=("$file")
    fi
done

if [[ ${#missing_files[@]} -gt 0 ]]; then
    echo "❌ 缺少必要文件: ${missing_files[*]}"
    echo ""
    echo "💡 请确保以下文件存在:"
    echo "  - result.html (测试结果HTML文件)"
    echo "  - parse_test_results.py (HTML解析脚本)"
    echo "  - calculate_performance_score.py (分数计算脚本)"
    echo "  - test_times_dict.json (满分时间数据)"
    exit 1
fi

echo "✅ 所有必要文件都存在"

# 备份旧结果
echo ""
echo "📦 备份旧结果文件..."
for file in "test_times.json" "performance_score.json"; do
    if [[ -f "$file" ]]; then
        cp "$file" "$file.backup"
        echo "已备份 $file -> $file.backup"
    fi
done

# 步骤1: 解析HTML文件
echo ""
echo "============================================================"
echo "🔄 步骤1: 解析HTML文件，提取实际运行时间"
echo "============================================================"

if python parse_test_results.py result.html --stats; then
    echo "✅ HTML解析成功"
else
    echo "❌ HTML解析失败，请检查result.html文件格式"
    exit 1
fi

# 步骤2: 计算性能分数
echo ""
echo "============================================================"
echo "🔄 步骤2: 计算性能分数"
echo "============================================================"

if python calculate_performance_score.py; then
    echo "✅ 性能分数计算成功"
else
    echo "❌ 性能分数计算失败"
    exit 1
fi

# 显示最终结果
echo ""
echo "============================================================"
echo "🏆 更新完成！"
echo "============================================================"

if [[ -f "performance_score.json" ]]; then
    # 提取最终分数（简单方法）
    final_score=$(python -c "
import json
try:
    with open('performance_score.json', 'r') as f:
        data = json.load(f)
    print(f\"{data['summary']['arithmetic_mean']:.3f}\")
except:
    print('N/A')
")
    
    echo "🎉 新的性能分数: $final_score"
    echo "📄 详细结果已保存到: performance_score.json"
    echo "📊 实际运行时间已保存到: test_times.json"
else
    echo "⚠️  无法找到结果文件"
fi

echo ""
echo "✨ 脚本执行完成！"
