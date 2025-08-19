#!/usr/bin/env python3
"""
列表数据解析器
解析测试用例列表数据，提取测试用例名称和满分时间
"""

import json
import pickle
from typing import Dict


def parse_test_list_data(data_text: str) -> Dict[str, float]:
    """
    解析测试用例列表数据
    
    Args:
        data_text: 包含测试用例数据的文本
        
    Returns:
        Dict[str, float]: 测试用例名称到满分时间的映射
    """
    test_times = {}
    
    lines = data_text.strip().split('\n')
    
    for line in lines:
        if not line.strip():
            continue
            
        # 按制表符或多个空格分割
        parts = line.split('\t')
        if len(parts) < 5:
            # 如果制表符分割不够，尝试按空格分割
            parts = line.split()
        
        if len(parts) >= 5:
            try:
                # 第2列是测试用例名称，第3列是结果状态，第5列是满分时间
                test_name = parts[1].strip()
                result_status = parts[2].strip()
                time_str = parts[4].strip()

                # 检查测试结果状态
                if result_status == "通过":
                    time_value = float(time_str)
                    # 将0.00时间设置为0.005
                    if abs(time_value - 0.0) < 1e-9:
                        time_value = 0.005
                        print(f"  修正: {test_name} 从 0.0 改为 0.005秒")
                    print(f"解析: {test_name} -> {time_value}秒 (通过)")
                else:
                    # 未通过的测试用例记录为-1
                    time_value = -1.0
                    print(f"解析: {test_name} -> {time_value}秒 (未通过: {result_status})")

                test_times[test_name] = time_value
                
            except (ValueError, IndexError) as e:
                print(f"警告: 无法解析行 '{line}' - {e}")
                continue
    
    return test_times


def save_as_json(data: Dict[str, float], filename: str = "test_times_dict.json"):
    """保存为JSON格式"""
    # 手动格式化以确保0.005正确显示
    with open(filename, 'w', encoding='utf-8') as f:
        f.write("{\n")
        items = sorted(data.items())
        for i, (test_name, time_value) in enumerate(items):
            comma = "," if i < len(items) - 1 else ""
            if time_value == 0.005:
                f.write(f'  "{test_name}": 0.005{comma}\n')
            else:
                f.write(f'  "{test_name}": {time_value}{comma}\n')
        f.write("}")
    print(f"JSON字典已保存到: {filename}")





def print_statistics(data: Dict[str, float]):
    """打印统计信息"""
    if not data:
        print("没有找到测试数据")
        return
    
    # 分离通过和未通过的测试用例
    passed_tests = {k: v for k, v in data.items() if v >= 0}
    failed_tests = {k: v for k, v in data.items() if v < 0}
    
    print(f"\n=== 统计信息 ===")
    print(f"总测试用例数: {len(data)}")
    print(f"通过测试用例数: {len(passed_tests)}")
    print(f"未通过测试用例数: {len(failed_tests)}")
    
    if passed_tests:
        times = list(passed_tests.values())
        print(f"\n通过测试用例的满分时间统计:")
        print(f"  总满分时间: {sum(times):.2f}秒")
        print(f"  平均满分时间: {sum(times)/len(times):.2f}秒")
        print(f"  最短满分时间: {min(times):.2f}秒")
        print(f"  最长满分时间: {max(times):.2f}秒")
        
        # 找出最快和最慢的测试用例
        fastest_test = min(passed_tests.items(), key=lambda x: x[1])
        slowest_test = max(passed_tests.items(), key=lambda x: x[1])
        
        print(f"  最快测试用例: {fastest_test[0]} ({fastest_test[1]:.2f}秒)")
        print(f"  最慢测试用例: {slowest_test[0]} ({slowest_test[1]:.2f}秒)")
    
    if failed_tests:
        print(f"\n未通过的测试用例:")
        for test_name in sorted(failed_tests.keys()):
            print(f"  {test_name}")


def main():
    # 测试数据
    test_data = """1	01_mm1	通过	38.25	4.64	不队/ 剑桥大学
2	01_mm2	通过	34.01	4.11	0x676e616c63/ 电子科技大学
3	01_mm3	通过	25.46	3.14	不队/ 剑桥大学
4	03_sort1	通过	4.93	0.88	Compiler_vs_Bugs/ 复旦大学
5	03_sort2	通过	77.78	10.96	Compiler_vs_Bugs/ 复旦大学
6	03_sort3	通过	0.66	0.09	Compiler_vs_Bugs/ 复旦大学
7	04_spmv1	通过	20.68	6.31	不队/ 剑桥大学
8	04_spmv2	通过	11.60	3.97	不队/ 剑桥大学
9	04_spmv3	通过	14.83	2.37	不队/ 剑桥大学
10	crypto-1	通过	27.30	1.73	Compiler_vs_Bugs/ 复旦大学
11	crypto-2	通过	22.39	1.42	Compiler_vs_Bugs/ 复旦大学
12	crypto-3	通过	29.61	1.88	Compiler_vs_Bugs/ 复旦大学
13	fft0	通过	25.30	4.95	0x676e616c63/ 电子科技大学
14	fft1	通过	53.62	10.65	0x676e616c63/ 电子科技大学
15	fft2	通过	0.13	0.02	0x676e616c63/ 电子科技大学
16	gameoflife-gosper	通过	126.30	16.15	0x676e616c63/ 电子科技大学
17	gameoflife-oscillator	通过	111.49	13.70	0x676e616c63/ 电子科技大学
18	gameoflife-p61glidergun	通过	109.39	14.00	0x676e616c63/ 电子科技大学
19	h-1-01	通过	169.77	47.16	0x676e616c63/ 电子科技大学
20	h-1-02	通过	14.34	4.05	0x676e616c63/ 电子科技大学
21	h-1-03	通过	80.83	22.57	0x676e616c63/ 电子科技大学
22	h-10-01	通过	0.12	0.01	0x676e616c63/ 电子科技大学
23	h-10-02	通过	56.84	0.83	0x676e616c63/ 电子科技大学
24	h-11-01	未通过	-1.00	6.57	0x676e616c63/ 电子科技大学
25	h-12-01	通过	73.37	4.91	0x676e616c63/ 电子科技大学
26	h-13-01	通过	32.19	2.15	0x676e616c63/ 电子科技大学
27	h-14-01	通过	131.39	8.80	0x676e616c63/ 电子科技大学
28	h-2-01	通过	54.63	0.00	不队/ 剑桥大学
29	h-2-02	通过	53.56	0.00	不队/ 剑桥大学
30	h-2-03	通过	65.83	0.00	不队/ 剑桥大学
31	h-4-01	通过	14.90	3.35	不队/ 剑桥大学
32	h-4-02	通过	49.13	10.39	不队/ 剑桥大学
33	h-4-03	通过	91.33	20.49	不队/ 剑桥大学
34	h-5-01	通过	41.37	23.98	不队/ 剑桥大学
35	h-5-02	通过	41.82	24.40	不队/ 剑桥大学
36	h-5-03	通过	41.39	24.03	不队/ 剑桥大学
37	h-7-01	通过	1.15	0.50	0x676e616c63/ 电子科技大学
38	h-8-01	通过	66.93	12.38	Compiler_vs_Bugs/ 复旦大学
39	h-8-02	通过	67.22	12.36	不队/ 剑桥大学
40	h-8-03	通过	66.71	12.39	不队/ 剑桥大学
41	h-9-01	通过	2.13	0.01	0x676e616c63/ 电子科技大学
42	h-9-02	通过	23.40	0.01	0x676e616c63/ 电子科技大学
43	h-9-03	通过	0.50	0.00	0x676e616c63/ 电子科技大学
44	if-combine1	通过	0.15	0.00	不队/ 剑桥大学
45	if-combine2	通过	48.28	0.00	不队/ 剑桥大学
46	if-combine3	通过	80.42	0.00	不队/ 剑桥大学
47	matmul1	通过	85.00	4.31	0x676e616c63/ 电子科技大学
48	matmul2	通过	84.29	4.31	0x676e616c63/ 电子科技大学
49	matmul3	通过	84.30	4.32	0x676e616c63/ 电子科技大学
50	shuffle0	通过	14.16	7.45	不队/ 剑桥大学
51	shuffle1	通过	17.39	9.89	Compiler_vs_Bugs/ 复旦大学
52	shuffle2	通过	0.14	0.10	不队/ 剑桥大学
53	sl1	通过	72.23	4.07	0x676e616c63/ 电子科技大学
54	sl2	通过	21.65	1.35	0x676e616c63/ 电子科技大学
55	sl3	通过	9.20	0.58	0x676e616c63/ 电子科技大学
56	sort_search	通过	2.24	0.51	Compiler_vs_Bugs/ 复旦大学
57	transpose0	通过	8.88	3.38	不队/ 剑桥大学
58	transpose1	通过	12.99	3.95	不队/ 剑桥大学
59	transpose2	通过	19.82	7.44	不队/ 剑桥大学"""
    
    print("开始解析测试用例列表数据...")
    
    # 解析数据
    test_times = parse_test_list_data(test_data)
    
    if not test_times:
        print("未找到任何测试数据")
        return
    
    # 保存为JSON格式
    save_as_json(test_times, "test_times_dict.json")

    # 显示统计信息
    print_statistics(test_times)

    print(f"\n解析完成，共找到 {len(test_times)} 个测试用例")
    print("\n使用方法:")
    print("import json")
    print("with open('test_times_dict.json', 'r') as f:")
    print("    data = json.load(f)")
    print("print(data['01_mm1'])  # 获取测试用例时间")


if __name__ == "__main__":
    main()
