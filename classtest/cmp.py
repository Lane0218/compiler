import argparse
import re

parser=argparse.ArgumentParser()
parser.add_argument("--f1",type=str,default ="")
parser.add_argument("--f2",type=str,default ="")

args=parser.parse_args()
F1=open(args.f1,'r')
F2=open(args.f2,'r')
r1=F1.readlines()
r2=F2.readlines()
F1.close()
F2.close()

# 更彻底的空白符处理
def normalize_content(lines):
    # 1. 去除每行的首尾空白符
    lines = [x.strip() for x in lines]
    # 2. 过滤空行
    lines = [x for x in lines if x]
    # 3. 将所有内容连接成一个字符串
    content = "".join(lines)
    # 4. 将所有空白符（空格、制表符、换行符等）替换为单个空格
    content = re.sub(r'\s+', ' ', content)
    # 5. 去除首尾空格
    content = content.strip()
    return content

s1 = normalize_content(r1)
s2 = normalize_content(r2)

# 调试输出
print(f"[调试] 文件1内容: '{s1}'")
print(f"[调试] 文件2内容: '{s2}'")
print(f"[调试] 是否相等: {s1 == s2}")

exit(s1 == s2)