#!/usr/bin/env python3
"""
性能测试分数计算器
根据满分时间和实际运行时间计算性能分数
"""

import json
import math
from typing import Dict, Tuple


def load_test_data(perfect_times_file: str, actual_times_file: str) -> Tuple[Dict[str, float], Dict[str, float]]:
    """
    加载测试数据
    
    Args:
        perfect_times_file: 满分时间JSON文件路径
        actual_times_file: 实际运行时间JSON文件路径
        
    Returns:
        Tuple[Dict[str, float], Dict[str, float]]: (满分时间字典, 实际时间字典)
    """
    with open(perfect_times_file, 'r', encoding='utf-8') as f:
        perfect_times = json.load(f)
    
    with open(actual_times_file, 'r', encoding='utf-8') as f:
        actual_times = json.load(f)
    
    return perfect_times, actual_times


def calculate_single_score(perfect_time: float, actual_time: float) -> float:
    """
    计算单个测试用例的分数

    Args:
        perfect_time: 满分时间
        actual_time: 实际运行时间

    Returns:
        float: 单用例得分
    """
    # 规则1: WA用例记为1分
    if actual_time < 0:
        return 1.0

    # 规则2: 单用例得分为满分时间/我们的时间*100，不再有保底1分
    if actual_time == 0:
        # 避免除零错误
        return 100.0

    score = (perfect_time / actual_time) * 100
    return score


def calculate_performance_score(perfect_times: Dict[str, float], actual_times: Dict[str, float]) -> Dict:
    """
    计算性能测试总分数
    
    Args:
        perfect_times: 满分时间字典
        actual_times: 实际运行时间字典
        
    Returns:
        Dict: 包含详细分数信息的字典
    """
    scores = {}
    valid_scores = []
    
    # 找到共同的测试用例
    common_tests = set(perfect_times.keys()) & set(actual_times.keys())
    
    if not common_tests:
        print("警告: 没有找到共同的测试用例")
        return {"geometric_mean": 0.0, "scores": {}, "summary": {}}
    
    print(f"找到 {len(common_tests)} 个共同的测试用例")
    print("=" * 80)
    
    # 计算每个测试用例的分数
    for test_name in sorted(common_tests):
        perfect_time = perfect_times[test_name]
        actual_time = actual_times[test_name]
        
        score = calculate_single_score(perfect_time, actual_time)
        scores[test_name] = score
        valid_scores.append(score)
        
        # 显示详细信息
        if actual_time < 0:
            status = "WA"
            detail = f"WA用例"
        else:
            status = "AC"
            detail = f"{perfect_time:.3f}s / {actual_time:.3f}s * 100 = {score:.3f}"
        
        print(f"{test_name:25} | {status:2} | {score:8.3f} | {detail}")
    
    # 规则3: 计算算术平均值
    if valid_scores:
        arithmetic_mean = sum(valid_scores) / len(valid_scores)
    else:
        arithmetic_mean = 0.0
    
    # 统计信息
    wa_count = sum(1 for test_name in common_tests if actual_times[test_name] < 0)
    ac_count = len(common_tests) - wa_count

    summary = {
        "total_tests": len(common_tests),
        "wa_tests": wa_count,
        "ac_tests": ac_count,
        "min_score": min(valid_scores) if valid_scores else 0,
        "max_score": max(valid_scores) if valid_scores else 0,
        "arithmetic_mean": arithmetic_mean
    }
    
    return {
        "arithmetic_mean": arithmetic_mean,
        "scores": scores,
        "summary": summary
    }


def print_summary(result: Dict):
    """打印汇总信息"""
    summary = result["summary"]
    
    print("\n" + "=" * 80)
    print("性能测试分数汇总")
    print("=" * 80)
    print(f"总测试用例数:     {summary['total_tests']}")
    print(f"AC测试用例数:     {summary['ac_tests']}")
    print(f"WA测试用例数:     {summary['wa_tests']}")
    print(f"最低分数:         {summary['min_score']:.3f}")
    print(f"最高分数:         {summary['max_score']:.3f}")
    print(f"算术平均分:       {summary['arithmetic_mean']:.3f}")
    print("=" * 80)
    print(f"最终性能分数: {summary['arithmetic_mean']:.3f}")


def save_results(result: Dict, output_file: str = "performance_score.json"):
    """保存结果到JSON文件"""
    with open(output_file, 'w', encoding='utf-8') as f:
        json.dump(result, f, ensure_ascii=False, indent=2)
    print(f"\n详细结果已保存到: {output_file}")


def main():
    """主函数"""
    print("性能测试分数计算器")
    print("=" * 80)
    
    # 文件路径
    perfect_times_file = "test_times_dict.json"  # 满分时间
    actual_times_file = "test_times.json"        # 实际运行时间
    
    try:
        # 加载数据
        perfect_times, actual_times = load_test_data(perfect_times_file, actual_times_file)
        
        print(f"满分时间数据: {len(perfect_times)} 个测试用例")
        print(f"实际时间数据: {len(actual_times)} 个测试用例")
        print()
        
        # 计算分数
        result = calculate_performance_score(perfect_times, actual_times)
        
        # 显示汇总
        print_summary(result)
        
        # 保存结果
        save_results(result)
        
    except FileNotFoundError as e:
        print(f"错误: 找不到文件 - {e}")
        print("请确保以下文件存在:")
        print(f"  - {perfect_times_file} (满分时间数据)")
        print(f"  - {actual_times_file} (实际运行时间数据)")
    except Exception as e:
        print(f"计算过程中出现错误: {e}")


if __name__ == "__main__":
    main()
