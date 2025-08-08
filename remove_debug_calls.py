#!/usr/bin/env python3
"""
脚本用于删除代码中的info、debug、verbose级别的调试调用
"""

import os
import re
import shutil
import subprocess
import sys
from pathlib import Path

# 需要删除的调试宏模式
DEBUG_PATTERNS = [
    r'^\s*DEBUG_INFO\s*\([^)]*\)\s*;\s*$',
    r'^\s*DEBUG_DEBUG\s*\([^)]*\)\s*;\s*$',
    r'^\s*DEBUG_VERBOSE\s*\([^)]*\)\s*;\s*$',
    r'^\s*DEBUG_INFO_CAT\s*\([^)]*\)\s*;\s*$',
    r'^\s*DEBUG_DEBUG_CAT\s*\([^)]*\)\s*;\s*$',
    r'^\s*DEBUG_VERBOSE_CAT\s*\([^)]*\)\s*;\s*$',
    # 注释掉的调试调用
    r'^\s*//\s*DEBUG_INFO\s*\([^)]*\)\s*;\s*$',
    r'^\s*//\s*DEBUG_DEBUG\s*\([^)]*\)\s*;\s*$',
    r'^\s*//\s*DEBUG_VERBOSE\s*\([^)]*\)\s*;\s*$',
    r'^\s*//\s*DEBUG_INFO_CAT\s*\([^)]*\)\s*;\s*$',
    r'^\s*//\s*DEBUG_DEBUG_CAT\s*\([^)]*\)\s*;\s*$',
    r'^\s*//\s*DEBUG_VERBOSE_CAT\s*\([^)]*\)\s*;\s*$'
]

# 编译的正则表达式
compiled_patterns = [re.compile(pattern, re.MULTILINE) for pattern in DEBUG_PATTERNS]

def format_file(file_path):
    """使用clang-format格式化文件"""
    try:
        subprocess.run(['clang-format', '-i', str(file_path)], check=True, capture_output=True)
        return True
    except (subprocess.CalledProcessError, FileNotFoundError):
        print(f"Warning: Could not format {file_path} with clang-format")
        return False

def backup_file(file_path, backup_dir):
    """备份文件到指定目录"""
    backup_path = backup_dir / file_path.name
    counter = 1
    while backup_path.exists():
        stem = file_path.stem
        suffix = file_path.suffix
        backup_path = backup_dir / f"{stem}_{counter}{suffix}"
        counter += 1
    
    shutil.copy2(file_path, backup_path)
    print(f"Backed up {file_path} to {backup_path}")
    return backup_path

def remove_debug_calls(file_path):
    """删除文件中的调试调用"""
    try:
        with open(file_path, 'r', encoding='utf-8') as f:
            content = f.read()

        original_content = content
        lines = content.split('\n')
        new_lines = []
        removed_count = 0
        i = 0

        while i < len(lines):
            line = lines[i]
            should_remove = False

            # 检查单行调试调用
            for pattern in compiled_patterns:
                if pattern.match(line):
                    should_remove = True
                    removed_count += 1
                    print(f"  Removing line: {line.strip()}")
                    break

            # 检查多行调试调用
            if not should_remove:
                # 检查是否是多行调试调用的开始（包括注释掉的）
                debug_start_patterns = [
                    r'^\s*(DEBUG_INFO|DEBUG_DEBUG|DEBUG_VERBOSE|DEBUG_INFO_CAT|DEBUG_DEBUG_CAT|DEBUG_VERBOSE_CAT)\s*\(',
                    r'^\s*//\s*(DEBUG_INFO|DEBUG_DEBUG|DEBUG_VERBOSE|DEBUG_INFO_CAT|DEBUG_DEBUG_CAT|DEBUG_VERBOSE_CAT)\s*\(',
                ]

                for start_pattern in debug_start_patterns:
                    match = re.match(start_pattern, line)
                    if match:
                        # 找到多行调用的结束
                        paren_count = line.count('(') - line.count(')')
                        multiline_content = [line]
                        j = i + 1

                        while j < len(lines) and paren_count > 0:
                            next_line = lines[j]
                            multiline_content.append(next_line)
                            paren_count += next_line.count('(') - next_line.count(')')
                            j += 1

                        # 检查完整的多行调用是否以分号结尾
                        full_call = ' '.join(line.strip() for line in multiline_content).strip()
                        if full_call.endswith(';'):
                            should_remove = True
                            removed_count += 1
                            print(f"  Removing multiline debug call:")
                            for mc_line in multiline_content:
                                print(f"    {mc_line.strip()}")
                            i = j - 1  # 跳过已处理的行
                        break

            if not should_remove:
                new_lines.append(line)

            i += 1

        if removed_count > 0:
            new_content = '\n'.join(new_lines)
            with open(file_path, 'w', encoding='utf-8') as f:
                f.write(new_content)
            print(f"  Removed {removed_count} debug calls from {file_path}")
            return True
        else:
            print(f"  No debug calls found in {file_path}")
            return False

    except Exception as e:
        print(f"Error processing {file_path}: {e}")
        return False

def compile_check():
    """运行编译检查"""
    try:
        result = subprocess.run(['./compile.sh'], 
                              capture_output=True, 
                              text=True, 
                              timeout=300)
        if result.returncode == 0:
            print("✓ Compilation successful")
            return True
        else:
            print("✗ Compilation failed:")
            print(result.stdout)
            print(result.stderr)
            return False
    except subprocess.TimeoutExpired:
        print("✗ Compilation timeout")
        return False
    except Exception as e:
        print(f"✗ Compilation error: {e}")
        return False

def find_files_with_debug_calls(root_dirs):
    """查找包含调试调用的文件"""
    files_with_debug = []

    # 更广泛的搜索模式
    debug_search_patterns = [
        r'DEBUG_INFO\s*\(',
        r'DEBUG_DEBUG\s*\(',
        r'DEBUG_VERBOSE\s*\(',
        r'DEBUG_INFO_CAT\s*\(',
        r'DEBUG_DEBUG_CAT\s*\(',
        r'DEBUG_VERBOSE_CAT\s*\(',
        r'//\s*DEBUG_INFO\s*\(',
        r'//\s*DEBUG_DEBUG\s*\(',
        r'//\s*DEBUG_VERBOSE\s*\(',
        r'//\s*DEBUG_INFO_CAT\s*\(',
        r'//\s*DEBUG_DEBUG_CAT\s*\(',
        r'//\s*DEBUG_VERBOSE_CAT\s*\(',
    ]

    compiled_search_patterns = [re.compile(pattern) for pattern in debug_search_patterns]

    for root_dir in root_dirs:
        for file_path in Path(root_dir).rglob('*.cpp'):
            if 'Debug.cpp' in str(file_path):
                continue
            try:
                with open(file_path, 'r', encoding='utf-8') as f:
                    content = f.read()
                    for pattern in compiled_search_patterns:
                        if pattern.search(content):
                            files_with_debug.append(file_path)
                            break
            except Exception as e:
                print(f"Error reading {file_path}: {e}")

        for file_path in Path(root_dir).rglob('*.h'):
            if 'Debug.h' in str(file_path):
                continue
            try:
                with open(file_path, 'r', encoding='utf-8') as f:
                    content = f.read()
                    for pattern in compiled_search_patterns:
                        if pattern.search(content):
                            files_with_debug.append(file_path)
                            break
            except Exception as e:
                print(f"Error reading {file_path}: {e}")

    return files_with_debug

def main():
    # 设置路径
    root_path = Path('.')
    backup_dir = root_path / 'backup_debug_removal'
    backup_dir.mkdir(exist_ok=True)
    
    # 要处理的目录
    target_dirs = ['include', 'src']
    
    print("=== Debug Call Removal Script ===")
    print(f"Target directories: {target_dirs}")
    print(f"Backup directory: {backup_dir}")
    
    # 查找包含调试调用的文件
    print("\n1. Finding files with debug calls...")
    files_to_process = find_files_with_debug_calls(target_dirs)
    
    if not files_to_process:
        print("No files with debug calls found.")
        return
    
    print(f"Found {len(files_to_process)} files with debug calls:")
    for f in files_to_process:
        print(f"  - {f}")
    
    # 初始编译检查
    print("\n2. Initial compilation check...")
    if not compile_check():
        print("Initial compilation failed. Please fix compilation errors first.")
        return
    
    # 处理每个文件
    print(f"\n3. Processing {len(files_to_process)} files...")
    
    for i, file_path in enumerate(files_to_process, 1):
        print(f"\n--- Processing file {i}/{len(files_to_process)}: {file_path} ---")
        
        # 备份文件
        backup_path = backup_file(file_path, backup_dir)
        
        # 格式化文件
        print("  Formatting file...")
        format_file(file_path)
        
        # 删除调试调用
        print("  Removing debug calls...")
        modified = remove_debug_calls(file_path)
        
        if modified:
            # 编译检查
            print("  Running compilation check...")
            if compile_check():
                print(f"  ✓ Successfully processed {file_path}")
            else:
                print(f"  ✗ Compilation failed after processing {file_path}")
                print(f"  Restoring from backup...")
                shutil.copy2(backup_path, file_path)
                print(f"  File restored from {backup_path}")
        else:
            print(f"  No changes made to {file_path}")
    
    print("\n=== Summary ===")
    print(f"Processed {len(files_to_process)} files")
    print(f"Backups stored in: {backup_dir}")
    print("Final compilation check...")
    if compile_check():
        print("✓ All changes applied successfully!")
    else:
        print("✗ Final compilation failed. Check the logs above.")

if __name__ == "__main__":
    main()
