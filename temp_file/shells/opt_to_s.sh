DEFAULT_DIR="functional"
DEFAULT_FILE="00_main.sy"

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
    echo -e "  -f  指定要编译的.sy文件 (默认: main.sy)"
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
sy_dir="./testdata/$tsub_dir"
ir_dir="./temp_file/my_mid/my_ir/$tsub_dir"
whole_dir="./temp_file/my_mid/whole_ir/$tsub_dir"
log_dir="./temp_file/log/cplog/$tsub_dir"
slog_dir="./temp_file/log/s_log/$tsub_dir"
s_dir="./temp_file/my_mid/my_s/$tsub_dir"

sy_file="$sy_dir/$target_file.sy"
ir_file="$ir_dir/$target_file.ir"
whole_file="$whole_dir/$target_file.ir"
log_file="$log_dir/$target_file.log"
slog_file="$slog_dir/$target_file.log"
s_file="$s_dir/$target_file.s"

# 验证目录存在
if [ ! -d "$sy_dir" ]; then
    echo -e "${RED}错误: 目录 $sy_dir 不存在${NC}" 
    exit 1
fi
if [ ! -d "$ir_dir" ]; then
    echo -e "${RED}错误: 目录 $ir_dir 不存在${NC}" 
    exit 1
fi
if [ ! -d "$whole_dir" ]; then
    echo -e "${RED}错误: 目录 $whole_dir 不存在${NC}" 
    exit 1
fi
if [ ! -d "$log_dir" ]; then
    echo -e "${RED}错误: 目录 $log_dir 不存在${NC}" 
    exit 1
fi
if [ ! -d "$slog_dir" ]; then
    echo -e "${RED}错误: 目录 $slog_dir 不存在${NC}" 
    exit 1
fi
if [ ! -d "$s_dir" ]; then
    echo -e "${RED}错误: 目录 $s_dir 不存在${NC}" 
    exit 1
fi



if [ ! -f "$sy_file" ]; then
    echo -e "${RED}错误: 文件 $sy_file 不存在${NC}" 
    exit 1
fi

# 打印配置信息
echo -e "工作目录:${GREEN} \n $sy_dir\n $ir_dir\n $whole_dir\n $s_dir${NC}"
echo -e "编译文件:${GREEN} \n $sy_file${NC}"
echo -e "过程文件:${GREEN} \n $ir_file\n $whole_file${NC}"
echo -e "日志文件:${GREEN} \n $log_file\n $slog_file${NC}"
echo -e "目标文件:${GREEN} \n $sy_file${NC}"


# ========================
echo -e "\n"
if [ -f "$ir_file" ]; then
    rm -f "$ir_file"
    echo -e "已移除文件：$ir_file"
fi
if [ -f "$log_file" ]; then
    rm -f "$log_file"
    echo -e "已移除文件：$log_file"
fi
echo -e "生成IR：./build/bin/compiler $sy_file --emit-opt-ir -o $ir_file -d -l $log_file"
./build/bin/compiler $sy_file --emit-ir -o $ir_file -d -l $log_file >/dev/null 2>&1
if [ -f "$ir_file" ]; then
    echo -e "${GREEN}成功生成文件：$ir_file${NC}"
else
    echo -e "${RED}文件生成失败！<$ir_file>${NC}"
    exit 1
fi


echo -e "\n"
if [ -f "$whole_file" ]; then
    rm -f "$whole_file"
    echo -e "已移除文件：$whole_file"
fi
echo -e "合并IR：cat ./sylib/sylib.ll $ir_file > $whole_file"
cat ./sylib/sylib.ll $ir_file > $whole_file
if [ -f "$whole_file" ]; then
    echo -e "${GREEN}成功合并IR：$whole_file${NC}"
else
    echo -e "${RED}文件合并失败！<$whole_file>${NC}"
    exit 1
fi


echo -e "\n"
if [ -f "$s_file" ]; then
    rm -f "$s_file"
    echo -e "已移除文件：$s_file"
fi
if [ -f "$slog_file" ]; then
    rm -f "$slog_file"
    echo -e "已移除文件：$slog_file"
fi
echo -e "转换汇编文件：llc -march=x86-64 $whole_file -o $s_file 1>/dev/null 2>$slog_file"
llc -march=x86-64 $whole_file -o $s_file 1>/dev/null 2>$slog_file
if [ -f "$s_file" ]; then
    echo -e "${GREEN}成功生成汇编文件：$s_file${NC}"
    rm -f $slog_file
else
    echo -e "${RED}汇编文件生成失败！<$s_file>${NC}"
    exit 1
fi


# ========================

echo -e "编译完成!"
