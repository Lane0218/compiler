#!/usr/bin/env python3
"""
HTML测试结果解析器
解析HTML文件中的测试用例时间数据，生成名字-时间的字典
"""

import re
import json
from pathlib import Path
from typing import Dict, Optional
import argparse


def parse_html_test_results(html_file_path: str) -> Dict[str, float]:
    """
    解析HTML文件中的测试用例时间数据
    
    Args:
        html_file_path: HTML文件路径
        
    Returns:
        Dict[str, float]: 测试用例名称到运行时间的映射
    """
    test_results = {}
    
    try:
        with open(html_file_path, 'r', encoding='utf-8') as f:
            html_content = f.read()
    except FileNotFoundError:
        print(f"错误: 找不到文件 {html_file_path}")
        return {}
    except Exception as e:
        print(f"错误: 读取文件时出错 - {e}")
        return {}
    
    # 查找Performance部分到Compile Log部分之间的内容
    performance_sections = re.findall(
        r'<h3>Performance</h3>(.*?)<!-- Compile Log 部分 -->',
        html_content,
        re.DOTALL
    )
    
    if not performance_sections:
        print("警告: 未找到Performance部分")
        return {}
    
    print(f"找到 {len(performance_sections)} 个Performance部分")
    
    # 解析每个Performance部分中的测试用例
    for section in performance_sections:
        # 查找表格行，匹配测试用例数据
        # 匹配模式: <td>序号</td><td>测试名称</td><td class="result-ac/wa">AC/WA</td><td>时间</td>
        rows = re.findall(
            r'<tr>\s*<td>\d+</td>\s*<td>([^<]+)</td>\s*<td[^>]*class="result-([^"]+)"[^>]*>.*?</td>\s*<td>([0-9.-]+)</td>',
            section,
            re.DOTALL
        )

        for test_name, result_class, time_str in rows:
            test_name = test_name.strip()
            try:
                if result_class == "ac":  # AC (Accepted)
                    time_value = float(time_str)
                    # 将0.00时间设置为0.005
                    if abs(time_value - 0.0) < 1e-9:
                        time_value = 0.005
                        print(f"  修正: {test_name} 从 0.0 改为 0.005秒")
                    print(f"解析: {test_name} -> {time_value}秒 (AC)")
                else:  # WA, TLE, RE等其他状态
                    time_value = -1.0
                    print(f"解析: {test_name} -> {time_value}秒 ({result_class.upper()})")

                test_results[test_name] = time_value
            except ValueError:
                print(f"警告: 无法解析时间值 '{time_str}' for test '{test_name}'")
                continue
    
    return test_results


def save_results_to_json(results: Dict[str, float], output_file: str = "test_times.json"):
    """
    将结果保存为JSON文件
    
    Args:
        results: 测试结果字典
        output_file: 输出文件名
    """
    try:
        with open(output_file, 'w', encoding='utf-8') as f:
            json.dump(results, f, ensure_ascii=False, indent=2)
        print(f"结果已保存到 {output_file}")
    except Exception as e:
        print(f"错误: 保存文件时出错 - {e}")


def save_results_to_csv(results: Dict[str, float], output_file: str = "test_times.csv"):
    """
    将结果保存为CSV文件
    
    Args:
        results: 测试结果字典
        output_file: 输出文件名
    """
    try:
        import csv
        with open(output_file, 'w', newline='', encoding='utf-8') as f:
            writer = csv.writer(f)
            writer.writerow(['测试用例名称', '运行时间(秒)'])
            for test_name, time_value in sorted(results.items()):
                writer.writerow([test_name, time_value])
        print(f"结果已保存到 {output_file}")
    except Exception as e:
        print(f"错误: 保存CSV文件时出错 - {e}")


def print_statistics(results: Dict[str, float]):
    """
    打印统计信息
    
    Args:
        results: 测试结果字典
    """
    if not results:
        print("没有找到测试结果")
        return
    
    times = list(results.values())
    print(f"\n=== 统计信息 ===")
    print(f"测试用例总数: {len(results)}")
    print(f"总运行时间: {sum(times):.3f}秒")
    print(f"平均运行时间: {sum(times)/len(times):.3f}秒")
    print(f"最短运行时间: {min(times):.3f}秒")
    print(f"最长运行时间: {max(times):.3f}秒")
    
    # 找出最快和最慢的测试用例
    fastest_test = min(results.items(), key=lambda x: x[1])
    slowest_test = max(results.items(), key=lambda x: x[1])
    
    print(f"最快测试用例: {fastest_test[0]} ({fastest_test[1]:.3f}秒)")
    print(f"最慢测试用例: {slowest_test[0]} ({slowest_test[1]:.3f}秒)")


def main():
    parser = argparse.ArgumentParser(description='解析HTML测试结果文件')
    parser.add_argument('html_file', help='HTML文件路径')
    parser.add_argument('--json', '-j', action='store_true', help='保存为JSON格式')
    parser.add_argument('--csv', '-c', action='store_true', help='保存为CSV格式')
    parser.add_argument('--output', '-o', help='输出文件名（不包含扩展名）')
    parser.add_argument('--stats', '-s', action='store_true', help='显示统计信息')
    
    args = parser.parse_args()
    
    # 解析HTML文件
    results = parse_html_test_results(args.html_file)
    
    if not results:
        print("未找到任何测试结果")
        return
    
    # 确定输出文件名
    base_name = args.output if args.output else "test_times"
    
    # 保存结果为JSON格式
    save_results_to_json(results, f"{base_name}.json")
    
    # 显示统计信息
    if args.stats:
        print_statistics(results)
    
    print(f"\n解析完成，共找到 {len(results)} 个测试用例")


if __name__ == "__main__":
    main()
