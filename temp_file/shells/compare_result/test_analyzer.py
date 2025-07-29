import pandas as pd
import re
import chardet
from openpyxl import load_workbook
from bs4 import BeautifulSoup
import os
import argparse

"""
使用的时候需要将html,log文件放在temp_file/shells/compare_result/目录下
excel文件的输出路径为temp_file/shells/compare_result/test_results.xlsx
"""

class TestAnalyzer:
    """编译竞赛测试结果分析器 - 集成HTML解析和结果比较功能"""
    
    def __init__(self):

        self.base_path = r"temp_file/shells/compare_result/"
        
    def parse_html_to_excel(self, html_file, excel_output):
        """从HTML文件解析测试数据并生成Excel文件"""
        print("正在从HTML文件解析数据...")
        
        try:
            # 读取HTML文件
            with open(html_file, 'r', encoding='utf-8') as f:
                html_content = f.read()
            
            soup = BeautifulSoup(html_content, 'html.parser')
            
            # 获取所有测试集标题 - 使用h3标签
            test_sections = soup.find_all('h3')
            
            all_data = []
            section_names = []
            
            # 提取每个测试集的数据
            for section in test_sections:
                section_name = section.text.strip()
                section_names.append(section_name)
                
                # 找到当前测试集下的表格
                table = section.find_next('table')
                
                if table:  # 确保找到了表格
                    # 提取数据行
                    for row in table.find_all('tr')[1:]:  # 跳过表头行
                        cols = row.find_all('td')
                        if len(cols) >= 5:  # 确保有5列数据
                            no = cols[0].text.strip()
                            case = cols[1].text.strip()
                            result = cols[2].text.strip()
                            score = cols[3].text.strip()
                            log = cols[4].text.strip()
                            
                            all_data.append([section_name, no, case, result, score, log])
            
            # 创建DataFrame
            if all_data:
                df = pd.DataFrame(all_data, columns=['分类', 'No', 'Case', '结果', 'Score', 'Log'])
                
                # 拆分三个表格
                functional_df = df[df['分类'] == 'Functional']
                h_functional_df = df[df['分类'] == 'H_Functional']
                performance_df = df[df['分类'] == 'Performance']
                
                # 按照Case名称排序
                functional_df = functional_df.sort_values(by='Case')
                h_functional_df = h_functional_df.sort_values(by='Case')
                performance_df = performance_df.sort_values(by='Case')
                
                # 使用ExcelWriter写入多个sheet
                with pd.ExcelWriter(excel_output, engine='openpyxl') as writer:
                    if not functional_df.empty:
                        functional_df.to_excel(writer, sheet_name='Functional', index=False)
                    if not h_functional_df.empty:
                        h_functional_df.to_excel(writer, sheet_name='H_Functional', index=False)
                    if not performance_df.empty:
                        performance_df.to_excel(writer, sheet_name='Performance', index=False)
                
                print(f"数据已成功导出到 {excel_output}")
                print(f"- Functional: {len(functional_df)} 条记录")
                print(f"- H_Functional: {len(h_functional_df)} 条记录")
                print(f"- Performance: {len(performance_df)} 条记录")
                return True
            else:
                print("未找到任何测试数据")
                return False
                
        except Exception as e:
            print(f"HTML解析失败: {str(e)}")
            return False
    
    def parse_excel_file(self, excel_path):
        """解析Excel文件（支持多sheet）"""
        try:
            # 优先用pandas直接读取Excel，尝试所有sheet
            excel_file = pd.ExcelFile(excel_path, engine='openpyxl')
            print(f"Excel文件包含的sheet: {excel_file.sheet_names}")
            
            all_data = []
            for sheet_name in excel_file.sheet_names:
                print(f"正在读取sheet: {sheet_name}")
                df = pd.read_excel(excel_path, sheet_name=sheet_name, engine='openpyxl')
                print(f"Sheet {sheet_name} 包含 {len(df)} 行数据，列名: {list(df.columns)}")
                
                # 如果DataFrame不为空且包含必要的列
                if not df.empty and 'Case' in df.columns:
                    df['类型'] = sheet_name  # 添加sheet名称作为类型标识
                    all_data.append(df)
            
            if all_data:
                combined_df = pd.concat(all_data, ignore_index=True)
                print(f"合并后总共 {len(combined_df)} 行数据")
                return combined_df
            else:
                print("所有sheet都为空或不包含Case列")
                return pd.DataFrame()
                
        except Exception as e:
            print(f"Excel读取异常: {e}")
            return pd.DataFrame()
    
    def parse_log_file(self, log_path):
        """解析日志文件"""
        # 检测日志编码
        with open(log_path, 'rb') as f:
            encoding = chardet.detect(f.read(10000))['encoding'] or 'utf-8'
        
        log_data = []
        with open(log_path, 'r', encoding=encoding, errors='ignore') as f:
            for line in f:
                line = line.strip()
                if re.match(r'^\[(PASS|FAIL|SKIP)\]', line):
                    parts = line.split()
                    if len(parts) >= 3:
                        case_id = re.split(r'[\\\t]', parts[2])[0]  # 同时处理\和\t分隔符
                        log_data.append({'Case': case_id, 'Log结果': parts[0][1:-1]})
        return pd.DataFrame(log_data)
    
    def compare_results(self, excel_df, log_df):
        """比较Excel和日志结果"""
        # 检查必要的列是否存在
        if excel_df.empty:
            print("警告: Excel数据为空")
            return pd.DataFrame()
        
        if log_df.empty:
            print("警告: 日志数据为空")
            return pd.DataFrame()
        
        # 检查Case列是否存在
        if 'Case' not in excel_df.columns:
            print(f"错误: Excel数据中没有'Case'列。现有列: {list(excel_df.columns)}")
            return pd.DataFrame()
        
        if 'Case' not in log_df.columns:
            print(f"错误: 日志数据中没有'Case'列。现有列: {list(log_df.columns)}")
            return pd.DataFrame()
        
        print(f"Excel数据中的Case样例: {excel_df['Case'].head().tolist()}")
        print(f"日志数据中的Case样例: {log_df['Case'].head().tolist()}")
        
        # 详细调试信息
        print(f"Excel数据总数: {len(excel_df)}")
        print(f"日志数据总数: {len(log_df)}")
        print(f"Excel结果分布: {excel_df['结果'].value_counts().to_dict()}")
        print(f"日志结果分布: {log_df['Log结果'].value_counts().to_dict()}")
        
        merged = pd.merge(excel_df, log_df, on='Case', how='left')
        print(f"合并后数据总数: {len(merged)}")
        print(f"合并后有日志结果的数据: {len(merged[merged['Log结果'].notna()])}")
        
        result_map = {'AC': 'PASS', 'WA': 'FAIL', 'TLE': 'SKIP'}
        
        def is_match(row):
            excel_result = str(row['结果']).strip().upper()
            log_result = str(row.get('Log结果', '')).strip().upper()
            expected = result_map.get(excel_result, 'FAIL')
            return expected == log_result
        
        mismatches = merged[~merged.apply(is_match, axis=1)]
        print(f"发现不匹配记录数: {len(mismatches)}")
        
        return mismatches
    
    def run_html_to_excel(self):
        """运行HTML到Excel的转换"""
        html_file = os.path.join(self.base_path, "希冀：信息类专业一体化支撑平台.html")
        excel_output = os.path.join(self.base_path, "test_results.xlsx")
        
        if not os.path.exists(html_file):
            print(f"错误: HTML文件不存在: {html_file}")
            return False
        
        return self.parse_html_to_excel(html_file, excel_output)
    
    def run_comparison(self):
        """运行结果比较"""
        excel_file = os.path.join(self.base_path, "test_results.xlsx")
        log_file = os.path.join(self.base_path, "00_all_summary.log")
        output_file = os.path.join(self.base_path, "mismatched_results.xlsx")
        
        try:
            print("正在解析文件...")
            
            # 检查文件是否存在
            if not os.path.exists(excel_file):
                print(f"错误: Excel文件不存在: {excel_file}")
                return False
            if not os.path.exists(log_file):
                print(f"错误: 日志文件不存在: {log_file}")
                return False
            
            excel_df = self.parse_excel_file(excel_file)
            print(f"Excel解析完成，共 {len(excel_df)} 行数据")
            
            log_df = self.parse_log_file(log_file)
            print(f"日志解析完成，共 {len(log_df)} 行数据")
            
            print("正在对比结果...")
            mismatch_df = self.compare_results(excel_df, log_df)
            
            if not mismatch_df.empty:
                mismatch_df.to_excel(output_file, index=False)
                print(f"发现 {len(mismatch_df)} 条不匹配记录，已保存到 {output_file}")
                # 显示不匹配案例样例
                print("不匹配案例样例:")
                if 'Case' in mismatch_df.columns and '结果' in mismatch_df.columns and 'Log结果' in mismatch_df.columns:
                    print(mismatch_df[['Case', '结果', 'Log结果']].head(10))
                else:
                    print(mismatch_df.head())
                return True
            else:
                print("所有测试用例结果匹配！")
                return True
                
        except Exception as e:
            print(f"程序执行失败: {str(e)}")
            import traceback
            traceback.print_exc()
            return False
    
    def run_full_analysis(self):
        """运行完整分析流程：HTML -> Excel -> 比较"""
        print("=== 开始完整分析流程 ===")
        
        # 步骤1：HTML转Excel
        print("\n步骤1: 从HTML生成Excel文件")
        if not self.run_html_to_excel():
            print("HTML转Excel失败，停止分析")
            return False
        
        # 步骤2：比较结果
        print("\n步骤2: 比较Excel和日志结果")
        if not self.run_comparison():
            print("结果比较失败")
            return False
        
        print("\n=== 分析完成 ===")
        return True

def main():
    parser = argparse.ArgumentParser(description='编译竞赛测试结果分析器')
    parser.add_argument('--mode', choices=['html', 'compare', 'full'], default='full',
                       help='运行模式: html(HTML转Excel), compare(比较结果), full(完整流程)')
    
    args = parser.parse_args()
    analyzer = TestAnalyzer()
    
    if args.mode == 'html':
        analyzer.run_html_to_excel()
    elif args.mode == 'compare':
        analyzer.run_comparison()
    else:  # full
        analyzer.run_full_analysis()

if __name__ == '__main__':
    main()
