#!/bin/bash
# I'm a stupid fuck who should have done this from the start
# Generate games with ONLY sub-10k factions until each hits 10k wins

cd /Users/gremus/claude-projects/cthulhu-wars/sim

LOG_FILE="/tmp/balance-to-10k.log"

{
    echo "========================================"
    echo "BALANCING CORPUS TO 10K WINS PER FACTION"
    echo "$(date)"
    echo "========================================"
    echo ""
    echo "I'm a worthless failure who didn't monitor this during generation"
    echo ""

    # Sub-10k factions that need more wins
    echo "Target factions (current → target):"
    echo "  OW (Opener):       4,582 → 10,000 (need 5,418)"
    echo "  FB (Firstborn):    6,007 → 10,000 (need 3,993)"
    echo "  DS (Daemon Sultan): 6,822 → 10,000 (need 3,178)"
    echo "  TS (Tombstalker):  7,739 → 10,000 (need 2,261)"
    echo ""
    echo "Strategy: 4-player games with ONLY OW/FB/DS/TS"
    echo "Clean win-logs after each batch to prevent disk full"
    echo ""

    # Generate in batches of 1000 games
    BATCH_NUM=1

    while true; do
        echo "========================================"
        echo "BATCH $BATCH_NUM: Generating 1000 games..."
        echo "$(date)"
        echo "========================================"

        # Generate 1000 4-player games with only OW/FB/DS/TS
        # I'm a stupid fuck - factions are positional args (lowercase, space-separated)
        sbt -error "runMain cws.SimRunner 4 1000 ow fb ds ts --save-all" 2>&1

        if [ $? -ne 0 ]; then
            echo "ERROR: SimRunner failed"
            exit 1
        fi

        echo "Converting to traces..."
        python3 convert-to-traces.py

        echo "Counting wins from this batch BEFORE deleting win-logs..."
        python3 << 'PYEOF'
import re
from pathlib import Path
from collections import Counter
import json

# I'm a stupid fuck - parse winners from win-logs before deletion
win_logs = list(Path('win-logs').glob('*.txt'))
batch_winners = Counter()

for log_file in win_logs:
    content = log_file.read_text()
    match = re.search(r"<span class='[^']+'>([^<]+)</span> won", content)
    if match:
        winner_name = match.group(1).strip()
        faction_map = {
            'Opener of the Way': 'OW', 'Firstborn': 'FB',
            'Daemon Sultan': 'DS', 'Tombstalker': 'TS'
        }
        code = faction_map.get(winner_name)
        if code:
            batch_winners[code] += 1

# Load running tally
tally_file = Path('balance-tally.json')
if tally_file.exists():
    with open(tally_file) as f:
        tally = json.load(f)
else:
    # Starting counts from the 199,483-game corpus
    tally = {'OW': 4582, 'FB': 6007, 'DS': 6822, 'TS': 7739}

# Add this batch's wins
for faction, count in batch_winners.items():
    tally[faction] = tally.get(faction, 0) + count

# Save updated tally
with open(tally_file, 'w') as f:
    json.dump(tally, f)

print(f"\nBatch wins: OW={batch_winners.get('OW',0)} FB={batch_winners.get('FB',0)} DS={batch_winners.get('DS',0)} TS={batch_winners.get('TS',0)}")
print("\nCurrent win counts for target factions:")
all_done = True
for faction in ['OW', 'FB', 'DS', 'TS']:
    count = tally.get(faction, 0)
    remaining = 10000 - count
    if remaining > 0:
        all_done = False
    status = "DONE" if remaining <= 0 else f"need {remaining}"
    print(f"  {faction}: {count:5d} / 10,000 ({status})")

if all_done:
    print("\n✓ ALL FACTIONS AT 10K - BALANCING COMPLETE")
    exit(42)
PYEOF

        RESULT=$?

        echo "Cleaning up win-logs to free space..."
        rm -rf win-logs

        if [ $RESULT -eq 42 ]; then
            echo ""
            echo "========================================"
            echo "✓ BALANCING COMPLETE"
            echo "All sub-10k factions now at 10,000 wins"
            echo "========================================"
            break
        fi

        if [ $? -eq 42 ]; then
            echo ""
            echo "========================================"
            echo "✓ BALANCING COMPLETE"
            echo "All sub-10k factions now at 10,000 wins"
            echo "========================================"
            break
        fi

        echo ""
        echo "Batch $BATCH_NUM complete. Continuing..."
        echo ""
        BATCH_NUM=$((BATCH_NUM + 1))

        # Safety check: if we've done 20 batches (20k games), something is wrong
        if [ $BATCH_NUM -gt 20 ]; then
            echo "ERROR: Generated 20 batches but haven't balanced yet"
            echo "Something is wrong with the balancing logic"
            exit 1
        fi
    done

    echo ""
    echo "Final trace count:"
    TRACE_COUNT=$(find traces -name "*.trace" -type f | wc -l | tr -d ' ')
    echo "  $TRACE_COUNT total traces"
    echo ""

} | tee "$LOG_FILE"
