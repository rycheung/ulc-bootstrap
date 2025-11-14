#!/bin/bash
# Compile all .ulc files in the examples directory
# Usage: ./compile-examples.sh

set -e

echo "Starting compilation of examples..."

# Define directories
SOURCE_DIR="examples/sources"
OUTPUT_DIR="examples"

# Check if source directory exists
if [ ! -d "$SOURCE_DIR" ]; then
    echo "Error: Source directory $SOURCE_DIR does not exist"
    exit 1
fi

# Counters
SUCCESS_COUNT=0
FAIL_COUNT=0

# Iterate through all .ulc files
for file in "$SOURCE_DIR"/*.ulc; do
    if [ ! -f "$file" ]; then
        echo "Warning: No .ulc files found"
        continue
    fi
    
    # Get filename without extension
    basename=$(basename "$file" .ulc)
    output_file="$OUTPUT_DIR/$basename.sexpr"
    
    echo ""
    echo "Compiling: $(basename "$file")..."
    
    # Run compilation command using compiler0-exe
    if stack run compiler0-exe -- "$file" -o "$output_file"; then
        echo "✓ Success: $(basename "$file") -> $basename.sexpr"
        ((SUCCESS_COUNT++))
    else
        echo "✗ Failed: $(basename "$file")"
        ((FAIL_COUNT++))
    fi
done

echo ""
echo "================================"
echo "Compilation complete!"
echo "Success: $SUCCESS_COUNT"
echo "Failed: $FAIL_COUNT"
echo "================================"

if [ $FAIL_COUNT -gt 0 ]; then
    exit 1
fi

