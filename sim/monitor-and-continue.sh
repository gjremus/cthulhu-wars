#!/bin/bash
# Monitor DS generation and continue automation when complete

cd /Users/gremus/claude-projects/cthulhu-wars/sim

echo "Waiting for DS generation to complete..."

# Wait for SimRunner to finish
while ps aux | grep -q "[S]imRunner"; do
    sleep 30
done

echo "DS generation complete!"
echo ""
echo "Converting traces..."
python3 convert-to-traces.py
rm -rf win-logs

echo ""
echo "Starting full automation..."
./auto-complete-and-train.sh
