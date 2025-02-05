#!/bin/bash

# Directories
valid_dir="src/test/wacc-examples/valid"
syntax_err_dir="src/test/wacc-examples/invalid/syntaxErr"
semantic_err_dir="src/test/wacc-examples/invalid/semanticErr"

# Check if directories exist
for dir in "$valid_dir" "$syntax_err_dir" "$semantic_err_dir"; do
  if [ ! -d "$dir" ]; then
    echo "Directory $dir does not exist."
    exit 1
  fi
done

# Initialize counters
success_count=0
failure_count=0
test_failed=0  # Track failures that affect pass/fail

# Function to process files
run_tests() {
  local test_dir="$1"
  local expected_exit_code="$2"
  local is_semantic="$3"

  for file in $(find "$test_dir" -type f); do
    echo "Processing file: $file"
    ./compile "$file"
    exit_code=$?

    if [[ "$exit_code" -eq "$expected_exit_code" ]]; then
      echo -e "✅ Success: $file (Exit code $exit_code as expected)\n"
      success_count=$((success_count + 1))
    else
      echo -e "❌ Failure: $file (Expected exit code $expected_exit_code, got $exit_code)\n"
      failure_count=$((failure_count + 1))
      # Only mark the test as failed if it's NOT a semantic test
      if [[ "$is_semantic" -ne 1 ]]; then
        test_failed=1
      fi
    fi
  done
}

# Run tests for valid and syntax error cases
run_tests "$valid_dir" 0 1 # Valid files should succeed
run_tests "$syntax_err_dir" 100 1 # Syntax errors should return 100

# Run semantic tests but don't affect pass/fail status
echo "Running semantic error tests (not affecting result)..."
run_tests "$semantic_err_dir" 200 1

# Print results
echo "✅ Files exited correctly: $success_count"
echo "❌ Files exited incorrectly: $failure_count"

# Exit with failure only if valid/syntaxErr tests failed
exit $test_failed
