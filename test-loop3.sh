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
declare -a avg_rss_no_opt
declare -a avg_rss_opt
declare -a peak_rss_no_opt
declare -a peak_rss_opt

# Initialize counters
success_count=0
failure_count=0
test_failed=0
num_samples=3  # Number of samples for averaging

# Measure memory using ps
measure_memory() {
    local exec_file=$1
    local total_avg_rss=0
    local total_peak_rss=0

    for ((i=0; i<num_samples; i++)); do
        # Start the program in the background
        qemu-aarch64 -L /usr/aarch64-linux-gnu/ "$exec_file" > /dev/null 2>&1 &
        pid=$!

        peak_rss=0
        rss_samples=0
        total_rss=0

        # Continuously monitor the memory usage
        while kill -0 "$pid" 2>/dev/null; do
            rss=$(ps -p "$pid" -o rss= | awk '{print $1}')
            if [ -n "$rss" ]; then
                total_rss=$((total_rss + rss))
                rss_samples=$((rss_samples + 1))
                if [ "$rss" -gt "$peak_rss" ]; then
                    peak_rss=$rss
                fi
            fi
            sleep 0.01  # Sample every 10ms
        done

        # Calculate average RSS for this run
        avg_rss=0
        if [ "$rss_samples" -gt 0 ]; then
            avg_rss=$((total_rss / rss_samples))
        fi

        total_avg_rss=$((total_avg_rss + avg_rss))
        total_peak_rss=$((total_peak_rss + peak_rss))
    done

    echo "$((total_avg_rss / num_samples)) $((total_peak_rss / num_samples))"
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

        # Compile without optimization
        if ! ./compile "$file" --optimise-none; then
            echo "❌ Compilation failed for $file"
            failure_count=$((failure_count + 1))
            test_failed=1
            continue
        fi

        # Assemble and link (non-optimized)
        aarch64-linux-gnu-gcc -o "$exec_file" -z noexecstack -march=armv8-a "$asm_file"

        # Measure memory (non-optimized)
        read -r avg_rss_no_opt_run peak_rss_no_opt_run <<< $(measure_memory "$exec_file")
        echo -e "=== Non-Optimized ===\nAvg RSS: ${avg_rss_no_opt_run}KB\nPeak RSS: ${peak_rss_no_opt_run}KB\n"

        # Compile with optimization
        if ! ./compile "$file" --optimize-loop; then
            echo "❌ Optimized compilation failed for $file"
            failure_count=$((failure_count + 1))
            test_failed=1
            continue
        fi

        # Assemble and link (optimized)
        aarch64-linux-gnu-gcc -o "$exec_file_opt" -z noexecstack -march=armv8-a "$asm_file"

        # Measure memory (optimized)
        read -r avg_rss_opt_run peak_rss_opt_run <<< $(measure_memory "$exec_file_opt")
        echo -e "=== Optimized ===\nAvg RSS: ${avg_rss_opt_run}KB\nPeak RSS: ${peak_rss_opt_run}KB\n"

        success_count=$((success_count + 1))

        # Save results
        test_names+=("$filename_no_ext")
        avg_rss_no_opt+=("$avg_rss_no_opt_run")
        avg_rss_opt+=("$avg_rss_opt_run")
        peak_rss_no_opt+=("$peak_rss_no_opt_run")
        peak_rss_opt+=("$peak_rss_opt_run")
    done
}

# Run the tests
process_valid_tests

echo -e "\n===================== Memory Usage Summary ====================="
printf "%-20s %-15s %-15s %-15s %-15s\n" \
       "Test File" "Avg RSS (No Opt)" "Avg RSS (Opt)" "Peak RSS (No Opt)" "Peak RSS (Opt)"
echo "----------------------------------------------------------------------------"

for i in "${!test_names[@]}"; do
    printf "%-20s %-15s %-15s %-15s %-15s\n" \
        "${test_names[$i]}" "${avg_rss_no_opt[$i]}KB" "${avg_rss_opt[$i]}KB" \
        "${peak_rss_no_opt[$i]}KB" "${peak_rss_opt[$i]}KB"
done

echo "================================================================"

# Print summary
echo "✅ Successful Tests: $success_count"
echo "❌ Failed Tests: $failure_count"
exit $test_failed
