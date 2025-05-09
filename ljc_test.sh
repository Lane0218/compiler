#!/bin/bash

# 显示当前步骤的辅助函数
step() {
    echo -e "\n\033[1;36m>>> 步骤 $1: $2\033[0m"  # 青色加粗文字
}

# 第一步：配置项目
step 1 "CMake 配置项目"
cmake -S . -B build || { echo -e "\033[1;31m✗ 配置失败\033[0m"; exit 1; }
echo -e "\033[1;32m✓ 配置成功\033[0m"

# 第二步：构建项目
step 2 "构建项目"
cmake --build build || { echo -e "\033[1;31m✗ 构建失败\033[0m"; exit 1; }
echo -e "\033[1;32m✓ 构建成功\033[0m"

# 第三步：运行程序
step 3 "运行程序"
# ./build/bin/sysyc -s ir mytest/while.sy || { echo -e "\033[1;31m✗ 运行失败\033[0m"; exit 1; }
./build/bin/sysyc -s ir /home/ljcwsl/sysy-dev/testdata/functional/49_if_complex_expr.sy || { echo -e "\033[1;31m✗ 运行失败\033[0m"; exit 1; }
echo -e "\033[1;32m✓ 运行成功\033[0m"

echo -e "\n\033[1;35m所有步骤执行完成 ✔\033[0m"