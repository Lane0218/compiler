#!/bin/bash
SOURCE_DIR="temp_file/log/r_log"
OUTPUT_DIR="testdata"
SUBDIRS=("functional" "h_functional" "performance")

timestamp=$(date +"%Y%m%d_%H%M%S")
log_filename="data_${timestamp}.log"

# 确保所有必要的目录存在
mkdir -p "$OUTPUT_DIR"
mkdir -p "$SOURCE_DIR"
mkdir -p "./temp_file/testLOG"

# 为每个子目录创建目录
for subdir in "${SUBDIRS[@]}"; do
    mkdir -p "$SOURCE_DIR/$subdir"
    mkdir -p "$OUTPUT_DIR/$subdir"
done

tmpfile=$(mktemp) 
total_n=198

for subdir in "${SUBDIRS[@]}"; do
    source_subdir="$SOURCE_DIR/$subdir"
    output_subdir="$OUTPUT_DIR/$subdir"
    
    echo "[chdir]处理目录: $source_subdir → $output_subdir" >> "./temp_file/testLOG/$log_filename"
    find "$source_subdir" -maxdepth 1 -type f -name "*.rlog" -print0 | while IFS= read -r -d $'\0' source_file; do

        filename=$(basename "$source_file")
        
        # 替换后缀名: .rlog → .out
        output_filename="${filename%.rlog}.out"
        output_file="$output_subdir/$output_filename"
        
        if [ ! -f "$output_file" ]; then
            echo -e "${YELLOW}跳过: $output_file 不存在${NC}" >> "./temp_file/testLOG/$log_filename"
            continue
        fi
        
        # 只去除换行符后比较
        if diff -q <(tr -d '\n' < "$source_file") <(tr -d '\n' < "$output_file") >/dev/null; then
            echo "$filename：执行结果相同" >> "./temp_file/testLOG/$log_filename"
            echo "1" >> "$tmpfile" 
        else
            echo "$filename：执行结果不同" >> "./temp_file/testLOG/$log_filename"
        fi
    done
done

total=$(wc -l < "$tmpfile")
rm "$tmpfile"  # 删除临时文件

echo "执行正确比例：$total/$total_n" >> "./temp_file/testLOG/$log_filename"
cat "./temp_file/testLOG/$log_filename"