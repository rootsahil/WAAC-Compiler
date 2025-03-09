#!/bin/bash

# Directories
valid_dir="src/test/wacc-examples/valid/array"
output_dir=""

# Ensure output directory exists
# mkdir -p "$output_dir"

# Check if the valid directory exists
if [ ! -d "$valid_dir" ]; then
  echo "Directory $valid_dir does not exist."
  exit 1
fi

# Initialize counters
success_count=0
failure_count=0
test_failed=0  # Track failures affecting pass/fail

# Function to compile, emulate, and check exit codes
process_valid_tests() {
  # rm -rf "$output_dir"/*
  for file in $(find "$valid_dir" -type f -name "*.wacc"); do
    filename=$(basename -- "$file")
    filename_no_ext="${filename%.wacc}"
    asm_file="$filename_no_ext.s"
    exec_file="$filename_no_ext.out"

    echo "Processing file: $file"

    # Extract expected exit code from comment (# 255)
    expected_exit_code=$(sed -n '/# Exit:/!b;n;s/# //p' "$file") # (grep -Pzo '# Exit:\s# \d+' "$file" | sed -n 's/# Exit:\s# \([0-9]\+\)/\1/p')
    expected_exit_code=${expected_exit_code:-0}  # Default to 0 if not specified

    expected_output=$(awk '/# Output/{flag=1; next} /^#/ && flag{print substr($0, 3); next} !/^#/{flag=0}' "$file")

    # Run the compiler to generate the assembly file
    if ! ./compile "$file"; then
      echo "❌ Compilation failed for $file"
      failure_count=$((failure_count + 1))
      test_failed=1
    fi

    # Ensure the assembly file was actually created
    if [ ! -f "$asm_file" ]; then
      echo -e "❌ Compilation did not produce $asm_file\n"
      failure_count=$((failure_count + 1))
      test_failed=1
      continue
    fi

    # Assemble and link the program
    aarch64-linux-gnu-gcc -o "$exec_file" -z noexecstack -march=armv8-a "$asm_file" 2>> output.log
    if [ $? -ne 0 ]; then
      echo -e "❌ Assembly failed for $file\n"
      failure_count=$((failure_count + 1))
      test_failed=1
      continue
    fi

    # Run the executable using QEMU
    actual_output=$(qemu-aarch64 -L /usr/aarch64-linux-gnu/ "$exec_file" 2>&1)
    actual_exit_code=$?
    echo "$actual_output"
    

    # Compare expected and actual exit codes
    exit_code_match=1
    if [[ "$actual_exit_code" -eq "$expected_exit_code" ]]; then
      echo -e "✅ Success: $file (Exit code $expected_exit_code as expected)"
    else
      echo -e "❌ Failure: $file (Expected exit code $expected_exit_code, got $?)"
      failure_count=$((failure_count + 1))
      test_failed=1
      exit_code_match=0
    fi

    # Compare expected and actual output (if expected output exists)
    output_match=1
    if [[ "$actual_output" == "$expected_output" || -z "$expected_output" ]]; then
      echo -e "✅ Output matches expected output."
    else
      echo -e "❌ Output mismatch:\nExpected:\n$expected_output\nGot:\n$actual_output"
      failure_count=$((failure_count + 1))
      test_failed=1
      output_match=0
    fi

    if [[ "$exit_code_match" -eq 1 && "$output_match" -eq 1 ]]; then
      success_count=$((success_count + 1))
    fi
  done
}

# Run the process
process_valid_tests

# Print results
echo "✅ Files exited correctly: $success_count"
echo "❌ Files exited incorrectly: $failure_count"

# Exit with failure only if tests failed
exit $test_failed
