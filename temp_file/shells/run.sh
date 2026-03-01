#!/bin/bash
# 本脚本会将栈大小设置为64MB（ulimit -s 65536），如需使用系统默认栈大小请注释掉下一行
ulimit -s 65536
SOURCE_DIR="temp_file/my_mid/my_exe"
LOG_DIR="temp_file/log/r_log"
INPUT_DIR="testdata"
SUBDIRS=("functional" "h_functional" "performance")

# 确保日志目录存在
mkdir -p "$LOG_DIR"

for subdir in "${SUBDIRS[@]}"; do
    source_subdir="$SOURCE_DIR/$subdir"
    log_subdir="$LOG_DIR/$subdir"
    input_subdir="$INPUT_DIR/$subdir"
    
    # 为每个子目录创建日志目录
    mkdir -p "$log_subdir"
    
    echo "处理目录: $source_subdir → $log_subdir"
    find "$source_subdir" -maxdepth 1 -type f -name "*.exe" -print0 | while IFS= read -r -d $'\0' source_file; do

        filename=$(basename "$source_file")

        log_filename="${filename%.exe}.rlog"
        log_file="$log_subdir/$log_filename"

        input_filename="${filename%.exe}.in"
        input_file="$input_subdir/$input_filename"

        if test -e "$input_file";then
        ./"$source_file" > "$log_file" < "$input_file"
        else
        ./"$source_file" > "$log_file"
        fi
        echo -n "$?" >> "$log_file"
        echo "  已执行: $source_file → $log_file"
    done
done 

echo "操作完成! 所有可执行文件执行完毕，记录保存在 $LOG_DIR 目录"
