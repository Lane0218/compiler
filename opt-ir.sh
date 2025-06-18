#!/bin/bash

# 设置测试目录
FUNCTIONAL_DIR="my_mid/my_ir/functional"
H_FUNCTIONAL_DIR="my_mid/my_ir/h_functional"
PERFORMANCE_DIR="my_mid/my_ir/performance"

echo "开始生成优化后的 IR 文件..."

# 生成 functional 测试集的优化 IR
python3 ./ir_gene.py --d=functional --emit-opt-ir


bash ./my_mid/my_ir/sh/ir_functional.sh > /dev/null 2>&1

# 生成 h_functional 测试集的优化 IR
python3 ./ir_gene.py --d=h_functional --emit-opt-ir


bash ./my_mid/my_ir/sh/ir_h_functional.sh > /dev/null 2>&1

# 生成 performance 测试集的优化 IR
python3 ./ir_gene.py --d=performance --emit-opt-ir


bash ./my_mid/my_ir/sh/ir_performance.sh > /dev/null 2>&1

echo "IR 文件生成完成！"