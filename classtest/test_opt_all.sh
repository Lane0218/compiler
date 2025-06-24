#!/bin/bash

# ====== 新增：自动检查并创建所需目录 ======
for dir in classtest/testlog/ir classtest/testlog/whole_ir classtest/testlog/s classtest/testlog/exe classtest/testlog/rlog; do
    if [ ! -d "$dir" ]; then
        echo "缺少目录: $dir，正在创建..."
        mkdir -p "$dir"
    else
        echo "目录已存在: $dir"
    fi
done
# ====== 目录检查结束 ======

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
bash "$FRESH"

echo -e "\n========== 阶段2：批量生成 IR =========="
python3 "$IRGEN" --d="" --timeout 60 --emit-opt-ir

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
    
    # 记录开始时间（纳秒）
    start_time=$(date +%s%N)
    # 运行程序并获取返回值
    if [ -f "$in" ]; then
        $TIMEOUT "$exe" < "$in" > /dev/null 2>&1
    else
        $TIMEOUT "$exe" > /dev/null 2>&1
    fi
    ret=$?
    # 记录结束时间（纳秒）
    end_time=$(date +%s%N)
    duration_ms=$(( (end_time - start_time) / 1000000 ))
    echo "【调试】$exe 返回值 $ret, 运行时长 ${duration_ms} ms"
    
    # 将返回值写入.rlog文件
    echo $ret > "$rlog"
done

echo -e "\n========== 阶段7：对比输出 =========="
for rlog in "$RLOGDIR"/*.rlog; do
    name=$(basename "${rlog%.rlog}")
    out="$TESTDIR/$name.out"
    if [ -f "$out" ]; then
        # 只对比返回值和.out内容
        if diff -q "$rlog" "$out" > /dev/null; then
            echo -e "==== 测试 ${GREEN}$name${NC} ====${GREEN}正确${NC}"
        else
            echo -e "==== 测试 ${RED}$name${NC} ====${RED}错误${NC}"
            echo "  [调试] rlog内容: $(cat $rlog)  期望: $(cat $out)"
        fi
    else
        echo -e "==== 测试 $name ====${RED}没有标准输出文件${NC}"
    fi
done

echo -e "\n${GREEN}全部测试完成，详细日志见 $LOGDIR${NC}\n"