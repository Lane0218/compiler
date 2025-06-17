python3 ./ir_gene.py --d=functional --emit-opt-ir

bash ./my_mid/my_ir/sh/ir_functional.sh > /dev/null 2>&1

python3 ./ir_gene.py --d=h_functional --emit-opt-ir

bash ./my_mid/my_ir/sh/ir_h_functional.sh > /dev/null 2>&1

python3 ./ir_gene.py --d=performance --emit-opt-ir

bash ./my_mid/my_ir/sh/ir_performance.sh > /dev/null 2>&1

python3 ./ir_gene.py --d=h_performance --emit-opt-ir

bash ./my_mid/my_ir/sh/ir_h_performance.sh > /dev/null 2>&1