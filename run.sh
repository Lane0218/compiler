#!/bin/bash
SOURCE_DIR="my_mid/my_exe"
LOG_DIR="log/r_log"
SUBDIRS=("functional" "h_functional" "performance" "h_performance")


for subdir in "${SUBDIRS[@]}"; do
    source_subdir="$SOURCE_DIR/$subdir"
    log_subdir="$LOG_DIR/$subdir"
    
    echo "处理目录: $source_subdir → $log_subdir"
    find "$source_subdir" -maxdepth 1 -type f -name "*.exe" -print0 | while IFS= read -r -d $'\0' source_file; do

        filename=$(basename "$source_file")

        log_filename="${filename%.exe}.rlog"
        log_file="$log_subdir/$log_filename"
        
        ./"$source_file" >"$log_file"
        echo $? >"$log_file"
        
        echo "  已执行: $source_file → $log_file"
    done
done

echo "操作完成! 所有可执行文件执行完毕，记录保存在 $LOG_DIR 目录"
