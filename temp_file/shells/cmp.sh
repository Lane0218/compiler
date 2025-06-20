#!/bin/bash
# 清空 cmp_log 目录下所有内容（不删除自身目录）
rm -rf /home/lianyi/compiler-2025-spring/haha/sysy/temp_file/log/cmp_log/*

SOURCE_DIR="temp_file/log/r_log"
OUTPUT_DIR="testdata"
SUBDIRS=("functional" "h_functional" "performance")

timestamp=$(date +"%Y%m%d_%H%M%S")
log_filename="data_${timestamp}.log"

# 确保所有必要的目录存在
mkdir -p "$OUTPUT_DIR"
mkdir -p "$SOURCE_DIR"
mkdir -p "./temp_file/testLOG"
RED='\033[0;31m'
GREEN='\033[0;32m'
NC='\033[0m' # No Color

# 为每个子目录创建目录
for subdir in "${SUBDIRS[@]}"; do
    mkdir -p "$SOURCE_DIR/$subdir"
    mkdir -p "$OUTPUT_DIR/$subdir"
done

tmpfile1=$(mktemp) 
tmpfile2=$(mktemp) 
tmpfile3=$(mktemp) 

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
        python3 temp_file/shells/cmp.py --f1 "$source_file" --f2 "$output_file"
        # 只去除换行符后比较
        if [ $? -eq 1 ]; then
            echo "$filename：执行结果相同" >> "./temp_file/testLOG/$log_filename"
            base_name="${filename%.rlog}"
            cmp_dir="./temp_file/log/cmp_log/$base_name"
            if [ -d "$cmp_dir" ]; then
                rm -rf "$cmp_dir"
            fi
            echo "1" >> "$tmpfile1" 
        else
            # 彩色输出（红色）
            RED='\033[0;31m'
            NC='\033[0m'
            # 获取.sy和.ir文件路径
            base_name="${filename%.rlog}"
            sy_path=$(find ./testdata ./classtest -name "$base_name.sy" | head -n 1)
            ir_path=$(find ./temp_file/my_mid ./classtest -name "$base_name.ir" | head -n 1)
            # 获取.in文件路径
            in_path=$(find ./testdata ./classtest -name "$base_name.in" | head -n 1)
            # 打印到日志文件
            echo -e "${RED}$filename：执行结果不同${NC}" | tee -a "./temp_file/testLOG/$log_filename"
            echo "[正确结果 .out] ($output_file):" | tee -a "./temp_file/testLOG/$log_filename"
            cat "$output_file" | tee -a "./temp_file/testLOG/$log_filename"
            echo "[你的结果 .rlog] ($source_file):" | tee -a "./temp_file/testLOG/$log_filename"
            cat "$source_file" | tee -a "./temp_file/testLOG/$log_filename"
            echo "[对应.sy文件] $sy_path" | tee -a "./temp_file/testLOG/$log_filename"
            echo "[对应.ir文件] $ir_path" | tee -a "./temp_file/testLOG/$log_filename"
            echo "[对应.in文件] $in_path" | tee -a "./temp_file/testLOG/$log_filename"
            # === 新增：将相关文件复制到 cmp_log 子文件夹 ===
            cmp_dir="./temp_file/log/cmp_log/$base_name"
            mkdir -p "$cmp_dir"
            [ -f "$sy_path" ] && cp "$sy_path" "$cmp_dir/"
            [ -f "$ir_path" ] && cp "$ir_path" "$cmp_dir/"
            [ -f "$output_file" ] && cp "$output_file" "$cmp_dir/"
            [ -f "$source_file" ] && cp "$source_file" "$cmp_dir/"
            [ -f "$in_path" ] && cp "$in_path" "$cmp_dir/"
            echo "1" >> "$tmpfile2" 
        fi
        echo "1" >> "$tmpfile3" 
    done
done

successful_conversions=$(wc -l < "$tmpfile1")
failed_conversions=$(wc -l < "$tmpfile2")
t_files=$(wc -l < "$tmpfile3")
rm "$tmpfile1"
rm "$tmpfile2"
rm "$tmpfile3"

echo "操作完成! 所有文件比较完毕"
echo -e "\n运行结果统计:"
echo -e "${GREEN}成功转换: $successful_conversions${NC}"
echo -e "${RED}转换失败: $failed_conversions${NC}"
echo -e "${GREEN}总文件数: $t_files${NC}"