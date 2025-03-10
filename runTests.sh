#!/bin/bash
# Usage:
#   ./runTests.sh [--opt]
#
# If --opt is given, we compile with optimizations.
# Otherwise, we compile normally.

OPT_FLAG=""
if [[ "$1" == "--opt" ]]; then
  OPT_FLAG="--opt"
  echo "Compiling all tests with optimization ON."
else
  echo "Compiling all tests without optimization."
fi

# Directory containing tests
TEST_DIR="src/test/wacc/dead-code"
OUTPUT_DIR="test-results"

# Ensure the output directory exists
mkdir -p "$OUTPUT_DIR"

# Loop over each test file in dead-code/
for waccFile in $TEST_DIR/test*.wacc; do  # 🔥 FIXED: Removed quotes so wildcard expands
  if [[ ! -f "$waccFile" ]]; then
    echo "No test files found in $TEST_DIR!"
    exit 1
  fi

  baseName=$(basename "$waccFile" .wacc)
  logFile="$OUTPUT_DIR/${baseName}_results.log"

  echo "--------------------------------"
  echo "Compiling $waccFile"

  # Compile and store output in a log file
  ./compile "$waccFile" $OPT_FLAG | tee "$logFile"

  echo "Results saved in $logFile"
done

echo "✅ All tests completed. Logs saved in $OUTPUT_DIR/"
