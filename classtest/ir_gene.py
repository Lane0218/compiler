import argparse
import os
import subprocess
import signal

parser=argparse.ArgumentParser()
parser.add_argument("--d",type=str,default ="")
parser.add_argument("--emit-opt-ir", action="store_true", help="Generate optimized IR")
parser.add_argument("--timeout", type=int, default=180, help="Timeout in seconds for each file processing")
args=parser.parse_args()
dirname=args.d

# 适配 classtest 目录结构
D_name = "./classtest/testdata/" + dirname + "/" if dirname else "./classtest/testdata/"
irD_name = "./classtest/testlog/ir/" + dirname + "/" if dirname else "./classtest/testlog/ir/"
lgD_name = "./classtest/testlog/log/" + dirname + "/" if dirname else "./classtest/testlog/log/"
file_name = "./classtest/testlog/ir_" + (dirname if dirname else "all") + ".sh"
sysy_name = "./build/bin/compiler"
control = "--emit-opt-ir -o" if args.emit_opt_ir else "--emit-ir -o"

os.makedirs(os.path.dirname(file_name), exist_ok=True)
os.makedirs(irD_name, exist_ok=True)
os.makedirs(lgD_name, exist_ok=True)

str_list=[sysy_name,"",control,"","-d -l",""]

f_list=os.listdir(D_name)
f_list.sort()
final_list=[]
for i in f_list:
    if(i[-3:]==".sy"):
        final_list.append(i[:-3])

timeout_files = []  # 记录超时的文件
error_files=[]

for file in final_list:
    # 构建命令
    str_list[1]=D_name+file+".sy"
    str_list[3]=irD_name+file+".ir"
    str_list[5]=lgD_name+file+".log"
    command = " ".join(str_list)
    
    try:
        # 执行命令并设置超时
        process = subprocess.Popen(command, shell=True, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, preexec_fn=os.setsid)
        process.wait(timeout=args.timeout)
        
        # 检查.ir文件是否生成
        ir_file = irD_name+file+".ir"
        if os.path.exists(ir_file):
            print(f"✓ {ir_file}")
        else:
            error_files.append(ir_file)
    
    except subprocess.TimeoutExpired:
        # 如果超时，终止进程组
        os.killpg(os.getpgid(process.pid), signal.SIGTERM)
        print(f"⚠ {file}.sy 处理超时（>{args.timeout}秒），已跳过")
        timeout_files.append(file)
        continue

# 写入命令到脚本文件（只写入未超时的文件）
with open(file_name, "w") as F:
    for file in final_list:
        if file not in timeout_files:
            str_list[1]=D_name+file+".sy"
            str_list[3]=irD_name+file+".ir"
            str_list[5]=lgD_name+file+".log"
            STR=" ".join(str_list)+"\n"
            F.write(STR)

print(f"\n{dirname if dirname else '全部'} 测试集处理完成！")
if timeout_files:
    print(f"超时文件列表：{', '.join(f'{f}.sy' for f in timeout_files)}")
if len(error_files):
    count=1
    print("警告！IR生成错误：")
    for ef in error_files:
        print("\t[ERR%d]:%s"%(count,ef))
        count+=1
print("\n")