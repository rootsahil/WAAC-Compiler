#!/bin/bash

# Directories
valid_dir="src/test/loop-examples"
output_dir=""

# Check if the valid directory exists
if [ ! -d "$valid_dir" ]; then
  echo "Directory $valid_dir does not exist."
  exit 1
fi

declare -a test_names
declare -a cycles_no_opt
declare -a cycles_opt
declare -a ipc_no_opt
declare -a ipc_opt
declare -a speedups

# Initialize counters
success_count=0
failure_count=0
test_failed=0

# Function to extract IPC and cycle count using llvm-mca
analyze_with_llvm_mca() {
    local asm_file=$1
    local result
    result=$(llvm-mca -mtriple=aarch64 -mcpu=cortex-a72 "$asm_file" 2>/dev/null)

    # Extract Total Cycles and IPC from the llvm-mca output
    local cycles=$(echo "$result" | grep -m 1 "Total Cycles" | awk '{print $3}')
    local ipc=$(echo "$result" | grep -m 1 "IPC" | awk '{print $2}')

    echo "$cycles $ipc"
}

# Function to compile, execute, and check results
process_valid_tests() {
  for file in $(find "$valid_dir" -type f -name "*.wacc"); do
    filename=$(basename -- "$file")
    filename_no_ext="${filename%.wacc}"
    asm_file="$filename_no_ext.s"
    asm_file_opt="$filename_no_ext.opt.s"

    echo "Processing file: $file"
    echo "========== Processing $file ==========" 

    # Compile with optimization (peephole)
    if ! ./compile "$file" --optimise-loop --printAssembly --printAnalysis -Wnone ; then
      echo "❌ Optimized compilation failed for $file" 
      failure_count=$((failure_count + 1))
      test_failed=1
      continue
    fi

    # Analyze optimized assembly
    if [ -f "$asm_file" ]; then
      read -r cycles_opt_val ipc_opt_val <<< $(analyze_with_llvm_mca "$asm_file")
    else
      echo "❌ Optimized assembly not found for $file"
      failure_count=$((failure_count + 1))
      test_failed=1
      continue
    fi

    # Compile without optimization
    if ! ./compile "$file"  --optimise-none --printAssembly --printAnalysis -Wnone ; then
      echo "❌ Compilation failed for $file" 
      failure_count=$((failure_count + 1))
      test_failed=1
      continue
    fi

    # Analyze non-optimized assembly
    if [ -f "$asm_file" ]; then
      read -r cycles_no_opt_val ipc_no_opt_val <<< $(analyze_with_llvm_mca "$asm_file")
    else
      echo "❌ Non-optimized assembly not found for $file"
      failure_count=$((failure_count + 1))
      test_failed=1
      continue
    fi

    # Calculate speedup based on cycle counts
    speedup=$(bc -l <<< "scale=2; $cycles_no_opt_val / $cycles_opt_val")

    # Append results
    test_names+=("$filename_no_ext")
    cycles_no_opt+=("$cycles_no_opt_val")
    cycles_opt+=("$cycles_opt_val")
    ipc_no_opt+=("$ipc_no_opt_val")
    ipc_opt+=("$ipc_opt_val")
    speedups+=("$speedup")

    success_count=$((success_count + 1))

    echo -e "=== Analysis ==="
    echo "Cycles (No Opt): $cycles_no_opt_val, IPC (No Opt): $ipc_no_opt_val"
    echo "Cycles (Opt):    $cycles_opt_val, IPC (Opt):    $ipc_opt_val"
    echo "Speedup (Cycles): $speedup"
  done
}

# Run the tests
process_valid_tests

echo -e "\n===================== Performance Summary ====================="
printf "%-20s %-15s %-15s %-15s %-15s %-10s\n" \
       "Test File" "Cycles (No Opt)" "Cycles (Opt)" "IPC (No Opt)" "IPC (Opt)" "Speedup"
echo "-------------------------------------------------------------------------------------"

for i in "${!test_names[@]}"; do
    printf "%-20s %-15s %-15s %-15s %-15s %-10s\n" \
        "${test_names[$i]}" "${cycles_no_opt[$i]}" "${cycles_opt[$i]}" \
        "${ipc_no_opt[$i]}" "${ipc_opt[$i]}" "${speedups[$i]}"
done

echo "====================================================================================="

# Print summary
echo "✅ Successful Tests: $success_count"
echo "❌ Failed Tests: $failure_count"
exit $test_failed
