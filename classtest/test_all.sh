#!/bin/bash

# set -e  # 已注释，防止遇到错误中断

HEADER_FILE="./sylib/sylib.ll"
SYLIB_C="./sylib/sylib.c"
TESTDIR="classtest/testdata"
LOGDIR="classtest/testlog"
IRDIR="$LOGDIR/ir"
WHOLEIRDIR="$LOGDIR/whole_ir"
SDIR="$LOGDIR/s"
EXEDIR="$LOGDIR/exe"
RLOGDIR="$LOGDIR/rlog"
FRESH="temp_file/shells/fresh.sh"
IRGEN="classtest/ir_gene.py"
LLC="llc"
GCC="gcc"
TIMEOUT="timeout 10s"

RED='\033[0;31m'
GREEN='\033[0;32m'
NC='\033[0m'

mkdir -p "$IRDIR" "$WHOLEIRDIR" "$SDIR" "$EXEDIR" "$RLOGDIR"

# 解析参数，支持 --mode=stdout 或 --mode=retval
MODE="stdout"
for arg in "$@"; do
    case $arg in
        --mode=retval)
            MODE="retval"
            ;;
        --mode=stdout)
            MODE="stdout"
            ;;
    esac
done

echo -e "\n========== 阶段1：全量编译和清理 =========="
#bash "$FRESH"

echo -e "\n========== 阶段2：批量生成 IR =========="
python3 "$IRGEN" --d="" --timeout 60

echo -e "\n========== 阶段3：拼接 sylib.ll，生成 whole.ir =========="
shopt -s nullglob
for ir in "$IRDIR"/*.ir; do
    name=$(basename "${ir%.ir}")
    # 跳过空文件或不含 main 的文件
    if [ ! -s "$ir" ] || ! grep -q "define.*@main" "$ir"; then
        echo "跳过无效IR: $ir"
        continue
    fi
    cat "$HEADER_FILE" "$ir" > "$WHOLEIRDIR/$name.whole.ir"
done
shopt -u nullglob
# 删除多余的 *.whole.ir 文件（如果有）
rm -f "$WHOLEIRDIR"/'*.whole.ir'

echo -e "\n========== 阶段4：llc 批量生成 .s =========="
for wholeir in "$WHOLEIRDIR"/*.whole.ir; do
    name=$(basename "${wholeir%.whole.ir}")
    if ! $LLC "$wholeir" -o "$SDIR/$name.s"; then
        echo -e "${RED}llc生成汇编失败: $name${NC}"
        continue
    fi
done

echo -e "\n========== 阶段5：gcc 批量生成 .exe =========="
for s in "$SDIR"/*.s; do
    name=$(basename "${s%.s}")
    # 检查是否有 main
    if ! grep -q "main" "$s"; then
        echo -e "${RED}$name.s 无 main，跳过${NC}"
        continue
    fi
    if ! $GCC -no-pie "$s" -o "$EXEDIR/$name.exe"; then
        echo -e "${RED}gcc链接失败: $name${NC}"
        continue
    fi
done

echo -e "\n========== 阶段6：运行所有 .exe =========="
for exe in "$EXEDIR"/*.exe; do
    name=$(basename "${exe%.exe}")
    in="$TESTDIR/$name.in"
    rlog="$RLOGDIR/$name.rlog"
    echo "【调试】即将运行 $exe"
    if [ "$MODE" = "retval" ]; then
        if [ -f "$in" ]; then
            $TIMEOUT "$exe" < "$in" > /dev/null 2>&1
        else
            $TIMEOUT "$exe" > /dev/null 2>&1
        fi
        ret=$?
        echo "【调试】$exe 返回值 $ret"
        echo $ret > "$rlog"
    else
        if [ -f "$in" ]; then
            $TIMEOUT "$exe" < "$in" > "$rlog" 2>/dev/null
        else
            $TIMEOUT "$exe" > "$rlog" 2>/dev/null
        fi
        ret=$?
        echo "【调试】$exe 返回值 $ret"
    fi
done

echo -e "\n========== 阶段7：对比输出 =========="
for rlog in "$RLOGDIR"/*.rlog; do
    name=$(basename "${rlog%.rlog}")
    out="$TESTDIR/$name.out"
    if [ -f "$out" ]; then
        if [ "$MODE" = "retval" ]; then
            if diff -wB "$out" "$rlog" > /dev/null; then
                echo -e "==== 测试 ${GREEN}$name${NC} ====${GREEN}返回值正确${NC}"
            else
                echo -e "==== 测试 ${RED}$name${NC} ====${RED}返回值错误${NC}"
                diff -u "$out" "$rlog"
            fi
        else
            if diff -wB "$out" "$rlog" > /dev/null; then
                echo -e "==== 测试 ${GREEN}$name${NC} ====${GREEN}输出正确${NC}"
            else
                echo -e "==== 测试 ${RED}$name${NC} ====${RED}输出错误${NC}"
                diff -u "$out" "$rlog"
            fi
        fi
    else
        echo -e "==== 测试 $name ===="
${RED}没有标准输出文件${NC}"
    fi
done

echo -e "\n${GREEN}全部测试完成，详细日志见 $LOGDIR${NC}\n" 