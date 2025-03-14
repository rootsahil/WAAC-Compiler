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
test_failed=0
num_samples=5  # Number of samples for averaging

# Measure execution time using /usr/bin/time
measure_time() {
    local exec_file=$1
    local total_time=0

    for ((i=0; i<num_samples; i++)); do
        # Correct redirection for accurate capture
        /usr/bin/time -f "%e" qemu-aarch64 -L /usr/aarch64-linux-gnu/ "$exec_file" > /dev/null 2> time_output.txt

        # Read the captured result properly
        read -r exec_time < time_output.txt

        # Convert time to milliseconds for consistency
        exec_time_ms=$(awk "BEGIN {print int($exec_time * 1000)}")

        total_time=$((total_time + exec_time_ms))
    done

    # Return averaged value
    echo "$((total_time / num_samples))"
}

# Function to compile, execute, and check results
process_valid_tests() {
    for file in $(find "$valid_dir" -type f -name "*.wacc"); do
        filename=$(basename -- "$file")
        filename_no_ext="${filename%.wacc}"
        asm_file="$filename_no_ext.s"
        exec_file="$filename_no_ext.out"
        exec_file_opt="$filename_no_ext.opt.out"

        echo "Processing file: $file"
        echo "========== Processing $file ==========" 

        # Compile without optimization
        if ! ./compile "$file" --optimise-none; then
            echo "❌ Compilation failed for $file"
            failure_count=$((failure_count + 1))
            test_failed=1
            continue
        fi

        # Assemble and link (non-optimized)
        aarch64-linux-gnu-gcc -o "$exec_file" -z noexecstack -march=armv8-a "$asm_file"
        if [ $? -ne 0 ]; then
            echo "❌ Assembly failed for $file"
            failure_count=$((failure_count + 1))
            test_failed=1
            continue
        fi

        # Measure execution time (non-optimized)
        exec_time_no_opt=$(measure_time "$exec_file")

        echo -e "=== Non-Optimized Execution ===\nTime: ${exec_time_no_opt}ms\n"

        # Compile with optimization
        if ! ./compile "$file" --optimize-loop; then
            echo "❌ Optimized compilation failed for $file"
            failure_count=$((failure_count + 1))
            test_failed=1
            continue
        fi

        # Assemble and link (optimized)
        aarch64-linux-gnu-gcc -o "$exec_file_opt" -z noexecstack -march=armv8-a "$asm_file"
        if [ $? -ne 0 ]; then
            echo "❌ Optimized assembly failed for $file"
            failure_count=$((failure_count + 1))
            test_failed=1
            continue
        fi

        # Measure optimized execution time
        exec_time_opt=$(measure_time "$exec_file_opt")

        echo -e "=== Optimized Execution ===\nTime: ${exec_time_opt}ms\n"

        # Calculate speedup
        speedup=$(bc -l <<< "scale=2; $exec_time_no_opt / $exec_time_opt")
        echo "Speedup (no_opt / opt): $speedup"

        success_count=$((success_count + 1))

        # Save results
        test_names+=("$filename_no_ext")
        times_no_opt+=("$exec_time_no_opt")
        times_opt+=("$exec_time_opt")
        speedups+=("$speedup")
    done
}

# Run the tests
process_valid_tests

echo -e "\n===================== Performance Summary ====================="
printf "%-20s %-15s %-15s %-10s\n" \
       "Test File" "Time (No Opt)" "Time (Opt)" "Speedup"
echo "--------------------------------------------------------------"

for i in "${!test_names[@]}"; do
    printf "%-20s %-15s %-15s %-10s\n" \
        "${test_names[$i]}" "${times_no_opt[$i]}ms" "${times_opt[$i]}ms" "${speedups[$i]}"
done

echo "=============================================================="
echo "Sample Size: $num_samples"

# Print summary
echo "✅ Successful Tests: $success_count"
echo "❌ Failed Tests: $failure_count"
exit $test_failed
