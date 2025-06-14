#!/bin/bash
SOURCE_DIR="my_mid/my_exe"
LOG_DIR="log/r_log"
SUBDIRS=("functional" "h_functional" "performance" "h_performance")

# 确保日志目录存在
mkdir -p "$LOG_DIR"

for subdir in "${SUBDIRS[@]}"; do
    source_subdir="$SOURCE_DIR/$subdir"
    log_subdir="$LOG_DIR/$subdir"
    
    # 为每个子目录创建日志目录
    mkdir -p "$log_subdir"
    
    echo "处理目录: $source_subdir → $log_subdir"
    find "$source_subdir" -maxdepth 1 -type f -name "*.exe" -print0 | while IFS= read -r -d $'\0' source_file; do

        filename=$(basename "$source_file")

        log_filename="${filename%.exe}.rlog"
        log_file="$log_subdir/$log_filename"
        
        # 运行程序并保存输出
        ./"$source_file" > "$log_file"
        # 直接追加退出码，不添加额外的换行符
        echo -n "$?" >> "$log_file"
        
        echo "  已执行: $source_file → $log_file"
    done
done

echo "操作完成! 所有可执行文件执行完毕，记录保存在 $LOG_DIR 目录"
