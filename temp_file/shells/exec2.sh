#!/bin/bash
SOURCE_DIR="temp_file/my_mid/my_s"
OUTPUT_DIR="temp_file/my_mid/my_exe"
LOG_DIR="temp_file/log/e_log"
SUBDIRS=("functional" "h_functional" "performance")

# 设置颜色
RED='\033[0;31m'
GREEN='\033[0;32m'
NC='\033[0m' # No Color

# 确保所有必要的目录存在
mkdir -p "$OUTPUT_DIR"
mkdir -p "$LOG_DIR"

tmpfile1=$(mktemp) 
tmpfile2=$(mktemp) 
tmpfile3=$(mktemp) 

for subdir in "${SUBDIRS[@]}"; do
    source_subdir="$SOURCE_DIR/$subdir"
    output_subdir="$OUTPUT_DIR/$subdir"
    log_subdir="$LOG_DIR/$subdir"
    
    # 为每个子目录创建输出目录和日志目录
    mkdir -p "$output_subdir"
    mkdir -p "$log_subdir"
    
    echo "处理目录: $source_subdir → $output_subdir"
    find "$source_subdir" -maxdepth 1 -type f -name "*.s" -print0 | while IFS= read -r -d $'\0' source_file; do

        filename=$(basename "$source_file")
        
        # 替换后缀名: .s → .exe
        output_filename="${filename%.s}.exe"
        output_file="$output_subdir/$output_filename"

        log_filename="${filename%.s}.log"
        log_file="$log_subdir/$log_filename"
        
        # 运行 gcc 命令并检查结果
        if gcc "$source_file" -o "$output_file" -L./sylib/ -lsysy -no-pie 1>/dev/null 2>"$log_file"; then
            # 测试通过，删除日志文件
            rm -f "$log_file"
            echo -e "${GREEN}  已转换: $source_file → $output_file${NC}"
            echo 1 >> $tmpfile1
        else
            # 测试失败，保留日志文件并输出错误信息
            echo -e "${RED}  错误: 转换失败: $source_file${NC}"
            echo -e "${RED}  查看日志: $log_file${NC}"
            echo 1 >> $tmpfile2
        fi
        echo 1 >> $tmpfile3
    done
done


successful_conversions=$(wc -l < "$tmpfile1")
failed_conversions=$(wc -l < "$tmpfile2")
t_files=$(wc -l < "$tmpfile3")
rm "$tmpfile1"
rm "$tmpfile2"
rm "$tmpfile3"

echo "操作完成! 所有.s文件已转换为可执行文件并输出到 $OUTPUT_DIR 目录"
echo -e "\n转换统计:"
echo -e "${GREEN}成功转换: $successful_conversions${NC}"
echo -e "${RED}转换失败: $failed_conversions${NC}"
echo -e "${GREEN}总文件数: $t_files${NC}"