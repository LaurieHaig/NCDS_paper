#!/bin/bash

FILE="all_chips_combined_wide.txt"

# 1. Extract column numbers for all R2_* columns
r2_cols=$(head -n 1 "$FILE" | tr '\t' '\n' | nl -ba | awk '/^.*R2_/{print $1}')

echo "R2 columns found: $r2_cols"
echo ""

# 2. Loop through each R2 column and compute summary
for col in $r2_cols; do
    echo "Summary for column number $col:"
    
    awk -F'\t' -v col="$col" '
        NR > 1 && $col != "NA" {
            x = $col
            if (min == "" || x < min) min = x
            if (max == "" || x > max) max = x
            sum += x
            n++
        }
        END {
            if (n > 0) {
                mean = sum / n
                printf("  N:      %d\n  Min:    %f\n  Max:    %f\n  Mean:   %f\n\n",
                       n, min, max, mean)
            } else {
                print "  All values NA\n"
            }
        }
    ' "$FILE"
done
