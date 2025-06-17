import argparse
import os

parser=argparse.ArgumentParser()
parser.add_argument("--d",type=str,default ="")
parser.add_argument("--emit-opt-ir", action="store_true", help="Generate optimized IR")
args=parser.parse_args()
dirname=args.d

D_name="./testdata/"+dirname+"/"
irD_name="./my_mid/my_ir/"+dirname+"/"
lgD_name="./log/cplog/"+dirname+"/"
file_name="./my_mid/my_ir/sh/ir_"+dirname+".sh"
sysy_name="./build/bin/compiler"
control="--emit-opt-ir -o" if args.emit_opt_ir else "--emit-ir -o"

# 创建必要的目录
os.makedirs(os.path.dirname(file_name), exist_ok=True)
os.makedirs(irD_name, exist_ok=True)
os.makedirs(lgD_name, exist_ok=True)

str_list=[sysy_name,"",control,"","-d -l",""]

F=open(file_name,"w")
f_list=os.listdir(D_name)
f_list.sort()
final_list=[]
for i in f_list:
    if(i[-3:]==".sy"):
        final_list.append(i[:-3])
for file in final_list:
    str_list[1]=D_name+file+".sy"
    str_list[3]=irD_name+file+".ir"
    str_list[5]=lgD_name+file+".log"
    STR=" ".join(str_list)+"\n"
    F.write(STR)
F.close()