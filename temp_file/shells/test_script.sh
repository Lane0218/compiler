#!/bin/bash

# 颜色定义
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[0;33m'
BLUE='\033[0;34m'
NC='\033[0m' # No Color

echo -e "${BLUE}====== 开始测试 classtest/testdata 中的所有 .sy 文件 ======${NC}"

# 统计变量
total=0
passed=0
failed=0

# 遍历classtest/testdata目录下的所有.sy文件
for syfile in classtest/testdata/*.sy; do
    # 获取文件名（不含路径和扩展名）
    basename=$(basename "$syfile" .sy)
    outfile="classtest/testdata/${basename}.out"
    
    # 检查对应的.out文件是否存在
    if [ ! -f "$outfile" ]; then
        echo -e "${YELLOW}警告: 找不到输出文件 $outfile，跳过测试 $basename${NC}"
        continue
    fi
    
    echo -e "${BLUE}正在测试: ${basename}${NC}"
    total=$((total + 1))
    
    # 编译.sy文件（屏蔽编译器输出）
    echo -e "  编译..."
    ./build/bin/compiler "$syfile" --enable-ir-opt -o test_output.s > /dev/null 2>&1
    
    if [ $? -ne 0 ]; then
        echo -e "${RED}  编译失败: $basename${NC}"
        failed=$((failed + 1))
        continue
    fi
    
    # 执行测试脚本获取返回值
    echo -e "  执行测试..."
    result=$(./temp_file/shells/test_arm.sh | tail -n 1)
    
    # 获取预期输出
    expected=$(cat "$outfile" | tr -d '\r' | tr -d '\n')
    
    # 比较结果
    if [ "$result" = "$expected" ]; then
        echo -e "${GREEN}  通过: $basename${NC}"
        echo -e "    预期: $expected"
        echo -e "    实际: $result"
        passed=$((passed + 1))
    else
        echo -e "${RED}  失败: $basename${NC}"
        echo -e "    预期: $expected"
        echo -e "    实际: $result"
        failed=$((failed + 1))
    fi
    
    echo ""
done

# 输出总结
echo -e "${BLUE}====== 测试完成 ======${NC}"
echo -e "总共测试: $total"
echo -e "${GREEN}通过: $passed${NC}"
echo -e "${RED}失败: $failed${NC}"