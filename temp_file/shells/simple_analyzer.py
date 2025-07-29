#!/usr/bin/env python3
"""
简化版测试结果分析器
不依赖外部库，专门用于分析编译器项目的测试日志
"""

import os
import re
import json
import argparse
from datetime import datetime

class SimpleTestAnalyzer:
    """简化版测试结果分析器"""
    
    def __init__(self, base_path=None):
        # 如果没有指定base_path，使用项目根目录
        if base_path is None:
            script_dir = os.path.dirname(os.path.abspath(__file__))
            self.base_path = os.path.dirname(os.path.dirname(script_dir))
        else:
            self.base_path = base_path
        
        # 设置项目相关的目录
        self.temp_file_dir = os.path.join(self.base_path, "temp_file")
        self.testlog_dir = os.path.join(self.temp_file_dir, "testLOG")
        self.cmp_log_dir = os.path.join(self.temp_file_dir, "log", "cmp_log")
        self.results_dir = os.path.join(self.temp_file_dir, "analysis_results")
        
        # 确保结果目录存在
        os.makedirs(self.results_dir, exist_ok=True)
    
    def find_latest_log_file(self):
        """查找最新的测试日志文件"""
        if not os.path.exists(self.testlog_dir):
            return None
        
        log_files = [f for f in os.listdir(self.testlog_dir) if f.startswith('data_') and f.endswith('.log')]
        
        if not log_files:
            return None
        
        # 选择最新的日志文件
        latest_log = max(log_files, key=lambda x: os.path.getmtime(os.path.join(self.testlog_dir, x)))
        return os.path.join(self.testlog_dir, latest_log)
    
    def parse_test_log(self, log_file):
        """解析测试日志文件"""
        results = {
            'total': 0,
            'passed': 0,
            'failed': 0,
            'details': [],
            'failed_cases': []
        }
        
        try:
            with open(log_file, 'r', encoding='utf-8', errors='ignore') as f:
                content = f.read()
            
            # 解析成功和失败的测试用例
            lines = content.split('\n')
            for line in lines:
                line = line.strip()
                
                # 匹配成功的测试用例
                if '：执行结果相同' in line:
                    case_name = line.split('：')[0]
                    results['details'].append({
                        'case': case_name,
                        'status': 'PASS',
                        'message': '执行结果相同'
                    })
                    results['passed'] += 1
                    results['total'] += 1
                
                # 匹配失败的测试用例
                elif '：执行结果不同' in line:
                    case_name = line.split('：')[0]
                    results['details'].append({
                        'case': case_name,
                        'status': 'FAIL',
                        'message': '执行结果不同'
                    })
                    results['failed_cases'].append(case_name)
                    results['failed'] += 1
                    results['total'] += 1
            
            # 解析统计信息
            success_match = re.search(r'成功转换:\s*(\d+)', content)
            fail_match = re.search(r'转换失败:\s*(\d+)', content)
            total_match = re.search(r'总文件数:\s*(\d+)', content)
            
            if success_match and fail_match and total_match:
                results['compile_stats'] = {
                    'success': int(success_match.group(1)),
                    'failed': int(fail_match.group(1)),
                    'total': int(total_match.group(1))
                }
        
        except Exception as e:
            print(f"解析日志文件失败: {e}")
        
        return results
    
    def analyze_failed_cases(self):
        """分析失败的测试用例"""
        failed_analysis = []
        
        if not os.path.exists(self.cmp_log_dir):
            return failed_analysis
        
        for case_dir in os.listdir(self.cmp_log_dir):
            case_path = os.path.join(self.cmp_log_dir, case_dir)
            if os.path.isdir(case_path):
                case_info = {'case': case_dir, 'files': []}
                
                for file in os.listdir(case_path):
                    file_path = os.path.join(case_path, file)
                    if os.path.isfile(file_path):
                        case_info['files'].append(file)
                
                failed_analysis.append(case_info)
        
        return failed_analysis
    
    def generate_report(self, results, failed_analysis):
        """生成分析报告"""
        timestamp = datetime.now().strftime("%Y%m%d_%H%M%S")
        report_file = os.path.join(self.results_dir, f"test_analysis_{timestamp}.txt")
        
        with open(report_file, 'w', encoding='utf-8') as f:
            f.write("编译器测试结果分析报告\n")
            f.write("=" * 50 + "\n\n")
            
            f.write(f"分析时间: {datetime.now().strftime('%Y-%m-%d %H:%M:%S')}\n")
            f.write(f"项目路径: {self.base_path}\n\n")
            
            # 总体统计
            f.write("总体测试结果:\n")
            f.write("-" * 30 + "\n")
            f.write(f"总测试用例数: {results['total']}\n")
            f.write(f"通过用例数: {results['passed']}\n")
            f.write(f"失败用例数: {results['failed']}\n")
            if results['total'] > 0:
                pass_rate = (results['passed'] / results['total']) * 100
                f.write(f"通过率: {pass_rate:.2f}%\n")
            f.write("\n")
            
            # 编译统计
            if 'compile_stats' in results:
                stats = results['compile_stats']
                f.write("编译统计:\n")
                f.write("-" * 30 + "\n")
                f.write(f"编译成功: {stats['success']}\n")
                f.write(f"编译失败: {stats['failed']}\n")
                f.write(f"总文件数: {stats['total']}\n\n")
            
            # 失败用例详情
            if results['failed_cases']:
                f.write("失败用例列表:\n")
                f.write("-" * 30 + "\n")
                for case in results['failed_cases']:
                    f.write(f"- {case}\n")
                f.write("\n")
            
            # 失败用例分析
            if failed_analysis:
                f.write("失败用例详细分析:\n")
                f.write("-" * 30 + "\n")
                for case_info in failed_analysis:
                    f.write(f"用例: {case_info['case']}\n")
                    f.write(f"相关文件: {', '.join(case_info['files'])}\n")
                    f.write(f"详细路径: {os.path.join(self.cmp_log_dir, case_info['case'])}\n\n")
            
            # 详细测试结果
            f.write("详细测试结果:\n")
            f.write("-" * 30 + "\n")
            for detail in results['details']:
                f.write(f"{detail['case']}: {detail['status']} - {detail['message']}\n")
        
        return report_file
    
    def generate_json_report(self, results, failed_analysis):
        """生成JSON格式的报告"""
        timestamp = datetime.now().strftime("%Y%m%d_%H%M%S")
        json_file = os.path.join(self.results_dir, f"test_analysis_{timestamp}.json")
        
        report_data = {
            'timestamp': datetime.now().isoformat(),
            'project_path': self.base_path,
            'summary': {
                'total': results['total'],
                'passed': results['passed'],
                'failed': results['failed'],
                'pass_rate': (results['passed'] / results['total'] * 100) if results['total'] > 0 else 0
            },
            'compile_stats': results.get('compile_stats', {}),
            'failed_cases': results['failed_cases'],
            'failed_analysis': failed_analysis,
            'details': results['details']
        }
        
        with open(json_file, 'w', encoding='utf-8') as f:
            json.dump(report_data, f, ensure_ascii=False, indent=2)
        
        return json_file
    
    def run_analysis(self):
        """运行完整分析"""
        print("=== 编译器测试结果分析 ===")
        print(f"项目根目录: {self.base_path}")
        print(f"结果输出目录: {self.results_dir}")
        
        # 查找最新的日志文件
        log_file = self.find_latest_log_file()
        if not log_file:
            print("错误: 未找到测试日志文件")
            print(f"请确保在 {self.testlog_dir} 目录中有测试日志文件")
            print("运行 full_test.sh 或 single_test.sh 生成测试日志")
            return False
        
        print(f"使用日志文件: {log_file}")
        
        # 解析测试日志
        results = self.parse_test_log(log_file)
        print(f"解析完成: 总计 {results['total']} 个测试用例")
        
        # 分析失败用例
        failed_analysis = self.analyze_failed_cases()
        print(f"失败用例分析: {len(failed_analysis)} 个失败用例")
        
        # 生成报告
        txt_report = self.generate_report(results, failed_analysis)
        json_report = self.generate_json_report(results, failed_analysis)
        
        print(f"\n报告已生成:")
        print(f"  文本报告: {txt_report}")
        print(f"  JSON报告: {json_report}")
        
        # 显示摘要
        print(f"\n测试结果摘要:")
        print(f"  总用例数: {results['total']}")
        print(f"  通过: {results['passed']}")
        print(f"  失败: {results['failed']}")
        if results['total'] > 0:
            pass_rate = (results['passed'] / results['total']) * 100
            print(f"  通过率: {pass_rate:.2f}%")
        
        return True

def main():
    parser = argparse.ArgumentParser(description='简化版编译器测试结果分析器')
    parser.add_argument('--base-path', type=str, help='指定项目根目录路径')
    
    args = parser.parse_args()
    analyzer = SimpleTestAnalyzer(base_path=args.base_path)
    
    success = analyzer.run_analysis()
    exit(0 if success else 1)

if __name__ == '__main__':
    main()
