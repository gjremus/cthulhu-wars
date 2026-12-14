#!/bin/bash
# Generate 200k game bot corpus with trace verification
set -e

cd /Users/gremus/claude-projects/cthulhu-wars/sim

echo "================================"
echo "200K BOT CORPUS GENERATION"
echo "================================"
echo ""
echo "Build: fork/main-build (bubastis-v2.4.155)"
echo "Version: Cthulhu Wars Expansions - 1.22.8"
echo "Target: 200,000 total games"
echo "Already have: 10,000 baseline games"
echo "Remaining: 190,000 games"
echo ""
echo "Strategy: Random faction mix, each faction ~73k appearances"
echo "Expected wins per faction: 10k-20k (all exceed 10k target)"
echo ""

# Verify baseline traces exist
BASELINE_TRACES=$(ls traces/*.trace 2>/dev/null | wc -l | tr -d ' ')
echo "Baseline traces: $BASELINE_TRACES files"

if [ "$BASELINE_TRACES" -lt "10000" ]; then
    echo "ERROR: Expected 10000 baseline traces, found $BASELINE_TRACES"
    exit 1
fi

echo "✓ Baseline verified"
echo ""

# Run 190k more games in 10k batches
BATCH_SIZE=10000
START_BATCH=2
END_BATCH=20  # 2-20 = 19 batches * 10k = 190k

for BATCH in $(seq $START_BATCH $END_BATCH); do
    GAMES_DONE=$((($BATCH - 1) * $BATCH_SIZE))
    GAMES_START=$(($GAMES_DONE + 1))
    GAMES_END=$(($GAMES_DONE + $BATCH_SIZE))

    echo "========================================"
    echo "BATCH $BATCH: Games $GAMES_START-$GAMES_END"
    echo "========================================"
    echo ""

    # Run batch
    LOG_FILE="/tmp/corpus-batch-${BATCH}.log"

    echo "Running $BATCH_SIZE games..."
    sbt -error "runMain cws.SimRunner 4 $BATCH_SIZE --save-all" > "$LOG_FILE" 2>&1

    # Count wins from this batch
    echo ""
    echo "Batch $BATCH results:"
    grep "GAME|" "$LOG_FILE" | grep -o "winner=[^|]*" | cut -d= -f2 | grep -v "," | sort | uniq -c | sort -rn

    # Convert to traces
    echo ""
    echo "Converting to .trace format..."
    python3 convert-to-traces.py >> "$LOG_FILE" 2>&1

    # CRITICAL: Verify traces
    EXPECTED_TRACES=$(($GAMES_END))
    ACTUAL_TRACES=$(ls traces/*.trace 2>/dev/null | wc -l | tr -d ' ')

    echo ""
    echo "Trace verification: $ACTUAL_TRACES / $EXPECTED_TRACES"

    if [ "$ACTUAL_TRACES" -lt "$EXPECTED_TRACES" ]; then
        echo "*** ERROR: Missing traces! Expected $EXPECTED_TRACES, found $ACTUAL_TRACES ***"
        echo "*** STOPPING - investigate trace generation ***"
        exit 1
    fi

    echo "✓ Traces verified"
    echo ""

    # Every 5 batches, show cumulative win distribution
    if [ $(($BATCH % 5)) -eq 0 ]; then
        echo ""
        echo "========================================"
        echo "CUMULATIVE WIN DISTRIBUTION (through batch $BATCH)"
        echo "========================================"
        cat /tmp/corpus-batch-*.log | grep "GAME|" | grep -o "winner=[^|]*" | cut -d= -f2 | grep -v "," | sort | uniq -c | sort -rn
        echo ""
    fi
done

echo ""
echo "========================================"
echo "200K CORPUS GENERATION COMPLETE"
echo "========================================"
echo ""

# Final verification
FINAL_TRACES=$(ls traces/*.trace 2>/dev/null | wc -l | tr -d ' ')
echo "Final trace count: $FINAL_TRACES files"

if [ "$FINAL_TRACES" -lt "200000" ]; then
    echo "ERROR: Expected 200000 traces, found $FINAL_TRACES"
    exit 1
fi

echo "✓ All traces verified"
echo ""

# Final win distribution
echo "========================================"
echo "FINAL WIN DISTRIBUTION"
echo "========================================"
cat /tmp/corpus-batch-*.log /tmp/bot-corpus-10k-MAIN.log | grep "GAME|" | grep -o "winner=[^|]*" | cut -d= -f2 | grep -v "," | sort | uniq -c | sort -rn

echo ""
echo "SUCCESS: 200k game corpus ready for training"
echo "Traces location: /Users/gremus/claude-projects/cthulhu-wars/sim/traces/"
