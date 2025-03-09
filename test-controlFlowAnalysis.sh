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
declare -a times_no_opt
declare -a times_opt
declare -a speedups

# Initialize counters
success_count=0
failure_count=0
test_failed=0  # Track failures affecting pass/fail
num_samples=20  # Number of times each test runs

get_average_time() {
    local exec_file=$1
    local total_time=0

    for ((i=0; i<num_samples; i++)); do
        start_time=$(date +%s%N)
        qemu-aarch64 -L /usr/aarch64-linux-gnu/ "$exec_file" > /dev/null 2>&1
        end_time=$(date +%s%N)

        exec_time=$(( (end_time - start_time) / 1000000 ))  # Convert nanoseconds to milliseconds
        total_time=$((total_time + exec_time))
    done

    echo $((total_time / num_samples))  # Return the mean execution time
}


# Function to compile, execute, and check results
process_valid_tests() {
  for file in $(find "$valid_dir" -type f -name "*.wacc"); do
    filename=$(basename -- "$file")
    filename_no_ext="${filename%.wacc}"
    asm_file="$filename_no_ext.s"
    exec_file="$filename_no_ext.out"
    exec_file_opt="$filename_no_ext.opt.out"
    log_file="$output_dir/${filename_no_ext}_results.log"

    echo "Processing file: $file"
    echo "========== Processing $file ==========" 

    # Extract expected exit code from comment (# Exit: 255)
    expected_exit_code=$(sed -n '/# Exit:/!b;n;s/# //p' "$file")
    expected_exit_code=${expected_exit_code:-0}  # Default to 0 if not specified

    expected_output=$(awk '/# Output/{flag=1; next} /^#/ && flag{print substr($0, 3); next} !/^#/{flag=0}' "$file")

    # Run the compiler without optimization
    if ! ./compile "$file"; then
      echo "❌ Compilation failed for $file" 
      failure_count=$((failure_count + 1))
      test_failed=1
      continue
    fi

    # Ensure the assembly file was created
    if [ ! -f "$asm_file" ]; then
      echo "❌ Compilation did not produce $asm_file" 
      failure_count=$((failure_count + 1))
      test_failed=1
      continue
    fi

    # Assemble and link the program (non-optimized)
    aarch64-linux-gnu-gcc -o "$exec_file" -z noexecstack -march=armv8-a "$asm_file" 
    if [ $? -ne 0 ]; then
      echo "❌ Assembly failed for $file" 
      failure_count=$((failure_count + 1))
      test_failed=1
      continue
    fi

    # Run without optimization and time execution
    exec_time_no_opt=$(get_average_time "$exec_file")

    echo -e "=== Non-Optimized Execution ===\nTime: ${exec_time_no_opt}ms\nOutput:\n$actual_output\n" 

    # Compile with optimization (pass a flag to enable optimizations)
    if ! ./compile "$file" --optimize-controlFlow; then
      echo "❌ Optimized compilation failed for $file" 
      failure_count=$((failure_count + 1))
      test_failed=1
      continue
    fi

    # Ensure optimized assembly file exists
    if [ ! -f "$asm_file" ]; then
      echo "❌ Optimized compilation did not produce $asm_file" 
      failure_count=$((failure_count + 1))
      test_failed=1
      continue
    fi

    # Assemble and link the optimized program
    aarch64-linux-gnu-gcc -o "$exec_file_opt" -z noexecstack -march=armv8-a "$asm_file" 2>> output.log
    if [ $? -ne 0 ]; then
      echo "❌ Optimized assembly failed for $file" 
      failure_count=$((failure_count + 1))
      test_failed=1
      continue
    fi

    # Run optimized execution and time it
    exec_time_opt=$(get_average_time "$exec_file_opt")

    echo -e "=== Optimized Execution ===\nTime: ${exec_time_opt}ms\nOutput:\n$actual_output_opt\n" 

    # Compare expected and actual exit codes
    exit_code_match=1
    if [[ "$actual_exit_code" -eq "$expected_exit_code" ]]; then
      echo "✅ Success: $file (Exit code $expected_exit_code as expected)" 
    else
      echo "❌ Failure: $file (Expected exit code $expected_exit_code, got $actual_exit_code)"
      failure_count=$((failure_count + 1))
      test_failed=1
      exit_code_match=0
    fi

    # Compare expected and actual output
    output_match=1
    if [[ "$actual_output" == "$expected_output" || -z "$expected_output" ]]; then
      echo "✅ Output matches expected output." 
    else
      echo "❌ Output mismatch:" 
      echo -e "Expected:\n$expected_output\nGot:\n$actual_output\n"
      failure_count=$((failure_count + 1))
      test_failed=1
      output_match=0
    fi

    # Compare execution times
    speedup=$(bc -l <<< "scale=2; $exec_time_no_opt / $exec_time_opt")
    echo -e "Execution Time (Non-Optimized): ${exec_time_no_opt}ms"
    echo -e "Execution Time (Optimized): ${exec_time_opt}ms"
    echo "Speedup (no_opt / opt): $speedup" 

    if [[ "$exit_code_match" -eq 1 && "$output_match" -eq 1 ]]; then
      success_count=$((success_count + 1))
    fi

    test_names+=("$filename_no_ext")
    times_no_opt+=("$exec_time_no_opt")
    times_opt+=("$exec_time_opt")
    speedups+=("$speedup")
    # echo "Results saved to: $log_file"
  done
}

# Run the tests
process_valid_tests

echo -e "\n===================== Performance Summary ====================="
printf "%-20s %-15s %-15s %-10s\n" "Test File" "Non-Optimized" "Optimized" "Speedup"
echo "--------------------------------------------------------------"

for i in "${!test_names[@]}"; do
    printf "%-20s %-15s %-15s %-10s\n" "${test_names[$i]}" "${times_no_opt[$i]}ms" "${times_opt[$i]}ms" "${speedups[$i]}"
done

echo "=============================================================="


# Print summary
echo "✅ Successful Tests: $success_count"
echo "❌ Failed Tests: $failure_count"
exit $test_failed
