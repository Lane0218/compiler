#!/usr/bin/env python33
"""
性能分数更新脚本
自动解析HTML文件并计算性能分数
"""

import os
import sys
import subprocess
import json
from pathlib import Path


def run_command(command, description):
    """运行命令并显示结果"""
    print(f"\n{'='*60}")
    print(f"🔄 {description}")
    print(f"{'='*60}")
    
    try:
        result = subprocess.run(command, shell=True, capture_output=True, text=True)
        
        if result.stdout:
            print(result.stdout)
        
        if result.stderr:
            print(f"⚠️  警告/错误信息:")
            print(result.stderr)
        
        if result.returncode != 0:
            print(f"❌ 命令执行失败，返回码: {result.returncode}")
            return False
        
        return True
    
    except Exception as e:
        print(f"❌ 执行命令时出错: {e}")
        return False


def check_files():
    """检查必要文件是否存在"""
    required_files = [
        "result.html",
        "parse_test_results.py", 
        "calculate_performance_score.py",
        "test_times_dict.json"
    ]
    
    missing_files = []
    for file in required_files:
        if not os.path.exists(file):
            missing_files.append(file)
    
    if missing_files:
        print(f"❌ 缺少必要文件: {', '.join(missing_files)}")
        return False
    
    print("✅ 所有必要文件都存在")
    return True


def show_score_summary():
    """显示分数汇总"""
    try:
        with open('performance_score.json', 'r', encoding='utf-8') as f:
            data = json.load(f)
        
        summary = data.get('summary', {})
        final_score = summary.get('arithmetic_mean', 0)
        
        print(f"\n{'='*60}")
        print(f"🏆 最终性能分数汇总")
        print(f"{'='*60}")
        print(f"📊 最终性能分数: {final_score:.3f}")
        print(f"📈 总测试用例数: {summary.get('total_tests', 0)}")
        print(f"✅ AC测试用例数: {summary.get('ac_tests', 0)}")
        print(f"❌ WA测试用例数: {summary.get('wa_tests', 0)}")
        print(f"📉 最低分数: {summary.get('min_score', 0):.3f}")
        print(f"📈 最高分数: {summary.get('max_score', 0):.3f}")
        print(f"{'='*60}")
        
        return final_score
    
    except Exception as e:
        print(f"❌ 读取分数结果时出错: {e}")
        return None


def backup_old_results():
    """备份旧的结果文件"""
    backup_files = ['test_times.json', 'performance_score.json']
    
    for file in backup_files:
        if os.path.exists(file):
            backup_name = f"{file}.backup"
            try:
                os.rename(file, backup_name)
                print(f"📦 已备份 {file} -> {backup_name}")
            except Exception as e:
                print(f"⚠️  备份 {file} 失败: {e}")


def main():
    """主函数"""
    print("🚀 性能分数更新脚本")
    print("=" * 60)
    
    # 检查当前目录
    current_dir = os.getcwd()
    if not current_dir.endswith('WebTest'):
        print("⚠️  请在WebTest目录下运行此脚本")
        print(f"当前目录: {current_dir}")
        sys.exit(1)
    
    # 检查必要文件
    if not check_files():
        print("\n💡 请确保以下文件存在:")
        print("  - result.html (测试结果HTML文件)")
        print("  - parse_test_results.py (HTML解析脚本)")
        print("  - calculate_performance_score.py (分数计算脚本)")
        print("  - test_times_dict.json (满分时间数据)")
        sys.exit(1)
    
    # 备份旧结果
    backup_old_results()
    
    # 步骤1: 解析HTML文件
    success = run_command(
        "python3 parse_test_results.py result.html --stats",
        "解析HTML文件，提取实际运行时间"
    )
    
    if not success:
        print("❌ HTML解析失败，请检查result.html文件格式")
        sys.exit(1)
    
    # 步骤2: 计算性能分数
    success = run_command(
        "python3 calculate_performance_score.py",
        "计算性能分数"
    )
    
    if not success:
        print("❌ 性能分数计算失败")
        sys.exit(1)
    
    # 显示最终结果
    final_score = show_score_summary()
    
    if final_score is not None:
        print(f"\n🎉 更新完成！新的性能分数: {final_score:.3f}")
        print(f"📄 详细结果已保存到: performance_score.json")
    else:
        print("⚠️  无法读取最终分数")


if __name__ == "__main__":
    main()
