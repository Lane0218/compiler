#!/bin/bash

# 单文件编译器测试流程脚本
# 功能：对单个测试文件执行从opt-ir生成到最终结果对比的完整流程
# 使用方法：bash ./temp_file/shells/single_test.sh <test_file.sy>
# 例如：bash ./temp_file/shells/single_test.sh ./testdata/functional/21_if_test2.sy

# 设置颜色
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
NC='\033[0m' # No Color

# 检查参数
if [ $# -ne 1 ]; then
    echo -e "${RED}用法: $0 <test_file.sy>${NC}"
    echo -e "${YELLOW}例如: $0 ./testdata/functional/21_if_test2.sy${NC}"
    exit 1
fi

TEST_FILE="$1"

# 检查文件是否存在
if [ ! -f "$TEST_FILE" ]; then
    echo -e "${RED}错误: 文件 $TEST_FILE 不存在${NC}"
    exit 1
fi

# 获取文件信息
BASENAME=$(basename "$TEST_FILE" .sy)
DIRNAME=$(dirname "$TEST_FILE")

# 判断测试类型
if [[ "$DIRNAME" == *"functional"* ]]; then
    TEST_TYPE="functional"
elif [[ "$DIRNAME" == *"h_functional"* ]]; then
    TEST_TYPE="h_functional"
elif [[ "$DIRNAME" == *"performance"* ]]; then
    TEST_TYPE="performance"
else
    echo -e "${RED}错误: 无法识别测试类型，请确保文件在 functional、h_functional 或 performance 目录中${NC}"
    exit 1
fi

echo -e "${BLUE}========================================${NC}"
echo -e "${BLUE}    单文件编译器测试流程开始${NC}"
echo -e "${BLUE}    测试文件: ${YELLOW}$TEST_FILE${NC}"
echo -e "${BLUE}    测试类型: ${YELLOW}$TEST_TYPE${NC}"
echo -e "${BLUE}========================================${NC}"

# 创建必要的目录
mkdir -p "temp_file/my_mid/my_ir/$TEST_TYPE"
mkdir -p "temp_file/my_mid/whole_ir/$TEST_TYPE"
mkdir -p "temp_file/my_mid/my_s/$TEST_TYPE"
mkdir -p "temp_file/my_mid/my_exe/$TEST_TYPE"
mkdir -p "temp_file/log/s_log/$TEST_TYPE"
mkdir -p "temp_file/log/e_log/$TEST_TYPE"
mkdir -p "temp_file/log/r_log/$TEST_TYPE"
mkdir -p "temp_file/log/cmp_log"
mkdir -p "temp_file/testLOG"

# 步骤1: 生成优化后的IR文件
echo -e "\n${YELLOW}步骤1: 生成优化后的IR文件...${NC}"
IR_FILE="temp_file/my_mid/my_ir/$TEST_TYPE/$BASENAME.ir"
LOG_FILE="temp_file/log/cplog/$TEST_TYPE/$BASENAME.log"

# 创建日志目录
mkdir -p "temp_file/log/cplog/$TEST_TYPE"

# 直接调用编译器生成IR
COMPILER="./build/bin/compiler"
if [ ! -f "$COMPILER" ]; then
    echo -e "${RED}错误: 编译器 $COMPILER 不存在，请先编译项目${NC}"
    exit 1
fi

# 生成优化后的IR
if timeout 180 "$COMPILER" "$TEST_FILE" -s opt-ir --enable-ir-opt --no-output-dir -o "$IR_FILE" -d -l "$LOG_FILE" 1>/dev/null 2>/dev/null; then
    if [ -f "$IR_FILE" ]; then
        echo -e "${GREEN}✓ IR文件生成完成: $IR_FILE${NC}"
        # 删除成功的日志文件
        rm -f "$LOG_FILE"
    else
        echo -e "${RED}错误: IR文件 $IR_FILE 未生成${NC}"
        exit 1
    fi
else
    echo -e "${RED}错误: IR文件生成失败，查看日志: $LOG_FILE${NC}"
    exit 1
fi

# 步骤2: 合并sylib.ll和IR文件
echo -e "\n${YELLOW}步骤2: 合并sylib.ll和IR文件...${NC}"
HEADER_FILE="./sylib/sylib.ll"
WHOLE_IR_FILE="temp_file/my_mid/whole_ir/$TEST_TYPE/$BASENAME.ir"

# 过滤掉IR文件中的函数声明，避免与sylib.ll中的定义冲突
# 只保留define开头的函数定义和其他非declare语句
FILTERED_IR_FILE="temp_file/my_mid/whole_ir/$TEST_TYPE/${BASENAME}_filtered.ir"
grep -v "^declare.*@\(getint\|getch\|getfloat\|getarray\|getfarray\|putint\|putch\|putfloat\|putarray\|putfarray\|putf\|_sysy_starttime\|_sysy_stoptime\)" "$IR_FILE" > "$FILTERED_IR_FILE"

# 合并文件
cat "$HEADER_FILE" "$FILTERED_IR_FILE" > "$WHOLE_IR_FILE"

# 清理临时文件
rm -f "$FILTERED_IR_FILE"

echo -e "${GREEN}✓ 文件合并完成: $WHOLE_IR_FILE${NC}"

# 步骤3: 将IR文件转换为汇编文件
echo -e "\n${YELLOW}步骤3: 将IR文件转换为汇编文件...${NC}"
S_FILE="temp_file/my_mid/my_s/$TEST_TYPE/$BASENAME.s"
LOG_FILE="temp_file/log/s_log/$TEST_TYPE/$BASENAME.log"
if llc -march=x86-64 "$WHOLE_IR_FILE" -o "$S_FILE" 1>/dev/null 2>"$LOG_FILE"; then
    rm -f "$LOG_FILE"
    echo -e "${GREEN}✓ IR到汇编转换完成: $S_FILE${NC}"
else
    echo -e "${RED}错误: IR到汇编转换失败，查看日志: $LOG_FILE${NC}"
    exit 1
fi

# 步骤4: 将汇编文件编译为可执行文件
echo -e "\n${YELLOW}步骤4: 将汇编文件编译为可执行文件...${NC}"
EXE_FILE="temp_file/my_mid/my_exe/$TEST_TYPE/$BASENAME.exe"
LOG_FILE="temp_file/log/e_log/$TEST_TYPE/$BASENAME.log"
if gcc "$S_FILE" -o "$EXE_FILE" -L./sylib/ -lsysy -no-pie 1>/dev/null 2>"$LOG_FILE"; then
    rm -f "$LOG_FILE"
    echo -e "${GREEN}✓ 汇编到可执行文件编译完成: $EXE_FILE${NC}"
else
    echo -e "${RED}错误: 汇编到可执行文件编译失败，查看日志: $LOG_FILE${NC}"
    exit 1
fi

# 步骤5: 运行可执行文件
echo -e "\n${YELLOW}步骤5: 运行可执行文件...${NC}"
ulimit -s 65536
RLOG_FILE="temp_file/log/r_log/$TEST_TYPE/$BASENAME.rlog"
INPUT_FILE="testdata/$TEST_TYPE/$BASENAME.in"

if [ -f "$INPUT_FILE" ]; then
    ./"$EXE_FILE" > "$RLOG_FILE" < "$INPUT_FILE"
else
    ./"$EXE_FILE" > "$RLOG_FILE"
fi
echo -n "$?" >> "$RLOG_FILE"
echo -e "${GREEN}✓ 可执行文件运行完成: $RLOG_FILE${NC}"

# 步骤6: 比较运行结果
echo -e "\n${YELLOW}步骤6: 比较运行结果...${NC}"
OUTPUT_FILE="testdata/$TEST_TYPE/$BASENAME.out"

if [ ! -f "$OUTPUT_FILE" ]; then
    echo -e "${YELLOW}警告: 期望输出文件 $OUTPUT_FILE 不存在，跳过比较${NC}"
    echo -e "\n${BLUE}实际输出结果：${NC}"
    cat "$RLOG_FILE"
else
    # 显示输出结果对比
    echo -e "\n${BLUE}========== 输出结果对比 ==========${NC}"
    echo -e "${BLUE}标准输出 ($OUTPUT_FILE):${NC}"
    cat "$OUTPUT_FILE"
    echo -e "\n${BLUE}您的输出 ($RLOG_FILE):${NC}"
    cat "$RLOG_FILE"
    echo -e "${BLUE}=================================${NC}"

    python3 temp_file/shells/cmp.py --f1 "$RLOG_FILE" --f2 "$OUTPUT_FILE"
    if [ $? -eq 1 ]; then
        echo -e "\n${GREEN}✓ 测试通过：执行结果相同${NC}"
        # 清理成功的比较日志
        rm -rf "./temp_file/log/cmp_log/$BASENAME"
    else
        echo -e "\n${RED}✗ 测试失败：执行结果不同${NC}"

        # 创建详细的比较日志
        CMP_DIR="./temp_file/log/cmp_log/$BASENAME"
        mkdir -p "$CMP_DIR"

        # 复制相关文件到比较目录
        [ -f "$TEST_FILE" ] && cp "$TEST_FILE" "$CMP_DIR/"
        [ -f "$IR_FILE" ] && cp "$IR_FILE" "$CMP_DIR/"
        [ -f "$OUTPUT_FILE" ] && cp "$OUTPUT_FILE" "$CMP_DIR/"
        [ -f "$RLOG_FILE" ] && cp "$RLOG_FILE" "$CMP_DIR/"
        [ -f "$INPUT_FILE" ] && cp "$INPUT_FILE" "$CMP_DIR/"

        echo -e "${YELLOW}相关文件已复制到: $CMP_DIR${NC}"
    fi
fi

echo -e "\n${BLUE}========================================${NC}"
echo -e "${BLUE}    单文件编译器测试流程结束${NC}"
echo -e "${BLUE}========================================${NC}"
