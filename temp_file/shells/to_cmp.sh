DEFAULT_DIR="functional"
DEFAULT_FILE="00_main.s"

# 初始化变量
tsub_dir="$DEFAULT_DIR"
target_file="${DEFAULT_FILE%.sy}"

RED='\033[0;31m'
GREEN='\033[0;32m'
NC='\033[0m' # No Color

# 用法说明函数
usage() {
    echo -e "用法: $0 [-d 目录] [-f 源文件.sy]"
    echo -e "选项:"
    echo -e "  -d  指定工作目录 (默认: 当前目录)"
    echo -e "  -f  指定要编译的.s文件 (默认: main.s)"
    exit 1
}

# 参数解析
while getopts ":d:f:" opt; do
    case $opt in
        d)
            tsub_dir="$OPTARG"
            ;;
        f)
            target_file="${OPTARG%.sy}"
            ;;
        \?)
            echo -e "无效选项: -$OPTARG" >&2
            usage
            ;;
        :)
            echo -e "选项 -$OPTARG 需要参数" >&2
            usage
            ;;
    esac
done

ir_dir="./temp_file/my_mid/my_ir/$tsub_dir"
s_dir="./temp_file/my_mid/my_s/$tsub_dir"
exe_dir="./temp_file/my_mid/my_exe/$tsub_dir"
elog_dir="./temp_file/log/e_log/$tsub_dir"
rlog_dir="./temp_file/log/r_log/$tsub_dir"
out_dir="./testdata/$tsub_dir"

ir_file="$ir_dir/$target_file.ir"
s_file="$s_dir/$target_file.s"
exe_file="$exe_dir/$target_file.exe"
elog_file="$elog_dir/$target_file.elog"
rlog_file="$rlog_dir/$target_file.rlog"
out_file="$out_dir/$target_file.out"
in_file="$out_dir/$target_file.in"
sy_file="$out_dir/$target_file.sy"

# 验证目录存在
if [ ! -d "$s_dir" ]; then
    echo -e "${RED}错误: 目录 $s_dir 不存在${NC}" 
    exit 1
fi
if [ ! -d "$exe_dir" ]; then
    echo -e "${RED}错误: 目录 $exe_dir 不存在${NC}" 
    exit 1
fi
if [ ! -d "$elog_dir" ]; then
    echo -e "${RED}错误: 目录 $elog_dir 不存在${NC}" 
    exit 1
fi
if [ ! -d "$rlog_dir" ]; then
    echo -e "${RED}错误: 目录 $rlog_dir 不存在${NC}" 
    exit 1
fi
if [ ! -d "$out_dir" ]; then
    echo -e "${RED}错误: 目录 $out_dir 不存在${NC}" 
    exit 1
fi


if [ ! -f "$s_file" ]; then
    echo -e "${RED}错误: 文件 $s_file 不存在${NC}" 
    exit 1
fi

# 打印配置信息
echo -e "工作目录:${GREEN} \n $s_dir\n $exe_dir\n $out_dir${NC}"
echo -e "执行文件:${GREEN} \n $s_file${NC}"
echo -e "过程文件:${GREEN} \n $exe_file${NC}"
echo -e "日志文件:${GREEN} \n $elog_file\n $rlog_file${NC}"
echo -e "目标文件:${GREEN} \n $out_file${NC}"


# ========================
echo -e "\n"
if [ -f "$exe_file" ]; then
    rm -f "$exe_file"
    echo -e "已移除文件：$exe_file"
fi
if [ -f "$elog_file" ]; then
    rm -f "$elog_file"
    echo -e "已移除文件：$elog_file"
fi
echo -e "生成exe：gcc -no-pie $s_file -o $exe_file"
gcc  $s_file -o $exe_file -L./sylib -lsysy >/dev/null 2>&1
if [ -f "$exe_file" ]; then
    echo -e "${GREEN}成功生成文件：$exe_file${NC}"
else
    echo -e "${RED}文件生成失败！<$exe_file>${NC}"
    exit 1
fi


echo -e "\n"
if [ -f "$rlog_file" ]; then
    rm -f "$rlog_file"
    echo -e "已移除文件：$rlog_file"
fi
if [ -f "$in_file" ]; then
    echo -e "有输入执行：$exe_file > $rlog_file < $in_file"
    $exe_file > $rlog_file < $in_file
else
    echo -e "无输入执行：$exe_file > $rlog_file"
    $exe_file > $rlog_file
fi
echo $? >> $rlog_file
if [ -f "$rlog_file" ]; then
    echo -e "${GREEN}成功运行exe：$exe_file${NC}"
else
    echo -e "${RED}文件运行失败！<$exe_file>${NC}"
    exit 1
fi


echo -e "\n"
if [ ! -f "$out_file" ]; then
    echo -e "${RED}对比目标丢失：$out_file${NC}"
    exit 1
fi
cmp_dir="./temp_file/log/cmp_log/$target_file"
python3 ./temp_file/shells/cmp.py --f1 "$rlog_file" --f2 "$out_file"
if [ $? -eq 1 ]; then
    echo -e "${GREEN}$exe_file：执行结果相同${NC}"
    if [ -d "$cmp_dir" ]; then
        rm -rf "$cmp_dir"
        echo -e "${GREEN}纠错文件夹已移除：$cmp_dir"
    fi
    exit 0
else
    echo -e "${RED}$exe_file：执行结果不同${NC}"
    if [ ! -d "$cmp_dir" ]; then
        mkdir -p "$cmp_dir"
    fi
    errlog_file="$cmp_dir/err.log"
    echo  "$exe_file：执行结果不同" > $errlog_file
    echo "[正确结果]:$out_file" | tee -a $errlog_file
    cat "$out_file" | tee -a $errlog_file
    echo "[你的结果]:$rlog_file:" | tee -a $errlog_file
    cat "$rlog_file" | tee -a $errlog_file
    echo "[对应.sy文件]: $sy_file" | tee -a $errlog_file
    echo "[对应.ir文件]: $ir_file" | tee -a $errlog_file
    # === 新增：将相关文件复制到 cmp_log 子文件夹 ===
    [ -f "$sy_file" ] && cp "$sy_file" "$cmp_dir/"
    [ -f "$ir_file" ] && cp "$ir_file" "$cmp_dir/"
    [ -f "$out_file" ] && cp "$out_file" "$cmp_dir/"
    [ -f "$rlog_file" ] && cp "$rlog_file" "$cmp_dir/"
    exit 1
fi


# ========================


