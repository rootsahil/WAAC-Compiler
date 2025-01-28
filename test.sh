#!/bin/bash

# Directory containing files
dir="src/test/wacc-examples/valid"

# Check if the directory exists
if [ ! -d "$dir" ]; then
  echo "Directory $dir does not exist."
  exit 1
fi

# Initialize counters
success_count=0
failure_count=0

# Traverse all files and process them
for file in $(find "$dir" -type f); do
  echo "Processing file: $file"  # Debugging output
  ./compile "$file"
  exit_code=$?
  
  if [ "$exit_code" -eq 0 ]; then
    echo "Success: $file"
    success_count=$((success_count + 1))  # Increment success_count
  else
    echo "Failure: $file with exit code $exit_code"
    failure_count=$((failure_count + 1))  # Increment failure_count
  fi
done

for file in $(find "src/test/wacc-examples/invalid/syntaxErr" -type f); do
  echo "Processing file: $file"  # Debugging output
  ./compile "$file"
  exit_code=$?
  
  if [ "$exit_code" -eq 0 ]; then
    echo "Failure: $file with exit code $exit_code"
    failure_count=$((failure_count + 1))  # Increment failure_count
  else
    echo "Success: $file"
    success_count=$((success_count + 1))  # Increment success_count
  fi
done

# Print results
echo "Files exited with 0: $success_count"
echo "Files exited with non-zero: $failure_count"