#!/bin/bash
# Resume 200k corpus generation from 30k
set -e

cd /Users/gremus/claude-projects/cthulhu-wars/sim

echo "========================================"
echo "RESUMING 200K CORPUS GENERATION"
echo "========================================"
echo ""

# Count existing traces
EXISTING_TRACES=$(find traces -name "*.trace" -type f | wc -l | tr -d ' ')
echo "Existing traces: $EXISTING_TRACES"

if [ "$EXISTING_TRACES" -ge "200000" ]; then
    echo "✓ Target already reached!"
    exit 0
fi

REMAINING=$((200000 - EXISTING_TRACES))
echo "Remaining: $REMAINING traces"
echo ""

# Calculate batches needed
BATCH_SIZE=10000
NUM_BATCHES=$(( (REMAINING + BATCH_SIZE - 1) / BATCH_SIZE ))
START_BATCH=$(( (EXISTING_TRACES / BATCH_SIZE) + 1 ))
END_BATCH=$(( START_BATCH + NUM_BATCHES - 1 ))

echo "Will run batches $START_BATCH through $END_BATCH"
echo ""

for BATCH in $(seq $START_BATCH $END_BATCH); do
    GAMES_DONE=$((($BATCH - 1) * $BATCH_SIZE))
    GAMES_START=$(($GAMES_DONE + 1))
    GAMES_END=$(($GAMES_DONE + $BATCH_SIZE))

    echo "========================================"
    echo "BATCH $BATCH: Games $GAMES_START-$GAMES_END"
    echo "========================================"
    echo ""

    LOG_FILE="/tmp/corpus-batch-${BATCH}.log"

    echo "Running $BATCH_SIZE games..."
    sbt -error "runMain cws.SimRunner 4 $BATCH_SIZE --save-all" > "$LOG_FILE" 2>&1

    echo ""
    echo "Batch $BATCH game results:"
    grep "GAME|" "$LOG_FILE" | wc -l | awk '{print $1 " games logged"}'

    echo ""
    echo "Converting to .trace format..."
    python3 convert-to-traces.py >> "$LOG_FILE" 2>&1

    # CRITICAL: Verify traces
    CURRENT_TRACES=$(find traces -name "*.trace" -type f | wc -l | tr -d ' ')
    EXPECTED_TRACES=$(($GAMES_END))

    echo ""
    echo "Trace verification: $CURRENT_TRACES total"

    if [ "$CURRENT_TRACES" -lt "$EXPECTED_TRACES" ]; then
        echo "*** WARNING: Expected at least $EXPECTED_TRACES, found $CURRENT_TRACES ***"
        echo "*** Continuing anyway (some games may be in win-logs/) ***"
    else
        echo "✓ Traces verified"
    fi

    echo ""

    # Show win distribution every 5 batches
    if [ $(($BATCH % 5)) -eq 0 ] || [ "$BATCH" -eq "$END_BATCH" ]; then
        echo "========================================"
        echo "Progress: $CURRENT_TRACES / 200,000 ($(echo "scale=1; $CURRENT_TRACES * 100 / 200000" | bc)%)"
        echo "========================================"
        echo ""
    fi
done

echo "========================================"
echo "200K CORPUS GENERATION COMPLETE"
echo "========================================"
echo ""

FINAL_TRACES=$(find traces -name "*.trace" -type f | wc -l | tr -d ' ')
echo "Final trace count: $FINAL_TRACES"

if [ "$FINAL_TRACES" -ge "200000" ]; then
    echo "✓ Target reached!"
else
    echo "⚠ Short of target by $((200000 - FINAL_TRACES)) traces"
fi

echo ""
echo "Next: Organize corpus and start R41 brain training"
echo "See: /Users/gremus/cthulhu-wars-mcts-prototype/R41-PLAN.md"
