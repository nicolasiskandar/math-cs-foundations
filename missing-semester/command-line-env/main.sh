#!/usr/bin/env bash

runs=0

while true; do
    runs=$((runs + 1))

    ./random.sh &>>output.txt

    status=$?

    if [ "$status" -ne 0 ]; then
        break
    fi
done

echo "Failed after $runs runs (exit code: $status)"
