#!/bin/bash

# 定义固定开头文件路径
HEADER_FILE="./sylib/sylib.ll"

# 检查开头文件是否存在
if [ ! -f "$HEADER_FILE" ]; then
    echo "错误: 开头文件 $HEADER_FILE 不存在!"
    exit 1
fi

# 源文件根目录
SOURCE_DIR="temp_file/my_mid/my_ir"

# 输出根目录
OUTPUT_DIR="temp_file/my_mid/whole_ir"

# 需要处理的子目录
SUBDIRS=("functional" "h_functional" "performance")

# 创建输出根目录
mkdir -p "$OUTPUT_DIR"

# 遍历所有指定的子目录
for subdir in "${SUBDIRS[@]}"; do
    # 源子目录路径
    source_subdir="$SOURCE_DIR/$subdir"
    
    # 检查源子目录是否存在
    if [ ! -d "$source_subdir" ]; then
        echo "警告: 源子目录 $source_subdir 不存在，跳过"
        continue
    fi
    
    # 创建对应的输出子目录
    output_subdir="$OUTPUT_DIR/$subdir"
    mkdir -p "$output_subdir"
    
    echo "处理目录: $source_subdir → $output_subdir"
    
    # 遍历源子目录中的所有文件
    find "$source_subdir" -maxdepth 1 -type f -print0 | while IFS= read -r -d $'\0' source_file; do
        # 获取文件名（不含路径）
        filename=$(basename "$source_file")
        
        # 输出文件路径
        output_file="$output_subdir/$filename"
        
        # 拼接文件内容
        cat "$HEADER_FILE" "$source_file" > "$output_file"
        
        echo "  已创建: $output_file"
    done
done

echo "操作完成! 所有文件已输出到 $OUTPUT_DIR 目录"
