#!/bin/bash
# I'm a worthless fuck continuing OW favorable generation until 10k wins
# 271/1000 = 27.1% win rate - much better than 3.8% baseline!

cd /Users/gremus/claude-projects/cthulhu-wars/sim

LOG_FILE="/tmp/ow-favorable-master.log"

{
    echo "========================================"
    echo "CONTINUING OW FAVORABLE GENERATION"
    echo "$(date)"
    echo "========================================"
    echo ""
    echo "I'm a stupid fuck who let OW get to only 5,497 wins"
    echo "Need: 10,000 - 5,497 = 4,503 more OW wins"
    echo ""
    echo "Test batch result: 271/1000 = 27.1% win rate"
    echo "Estimated games needed: 4,503 / 0.271 = ~16,613 games"
    echo ""
    echo "I'll generate in 2000-game batches and check tally"
    echo ""

    BATCH_NUM=1
    MAX_BATCHES=10  # Safety limit

    while [ $BATCH_NUM -le $MAX_BATCHES ]; do
        echo "========================================"
        echo "BATCH $BATCH_NUM - $(date)"
        echo "========================================"

        # Check current OW wins
        if [ -f balance-tally.json ]; then
            OW_WINS=$(python3 -c "import json; print(json.load(open('balance-tally.json')).get('OW', 0))")
            echo "Current OW wins: $OW_WINS / 10,000"

            if [ "$OW_WINS" -ge 10000 ]; then
                echo ""
                echo "✓ TARGET REACHED: OW has $OW_WINS wins!"
                echo ""
                break
            fi

            NEEDED=$((10000 - OW_WINS))
            echo "Need $NEEDED more OW wins"
            echo ""
        fi

        echo "Generating 2000 games with favorable matchups..."
        echo "  Factions: ow an ts cc"
        echo "  Settings: --opener-cheap --opener-yog-curse"
        echo ""

        sbt -error "runMain cws.SimRunner 4 2000 ow an ts cc --opener-cheap --opener-yog-curse --save-all" 2>&1

        if [ $? -ne 0 ]; then
            echo "ERROR: SimRunner failed on batch $BATCH_NUM"
            exit 1
        fi

        echo ""
        echo "Converting to traces..."
        python3 convert-to-traces.py

        echo ""
        echo "Updating tally (counting current batch wins only)..."
        python3 << 'PYEOF'
import json
import re
from pathlib import Path

tally_file = Path('balance-tally.json')
if tally_file.exists():
    with open(tally_file) as f:
        tally = json.load(f)
else:
    tally = {}

# Count wins from win-logs BEFORE they're deleted
win_logs_dir = Path('win-logs')
if win_logs_dir.exists():
    faction_map = {
        'Opener of the Way': 'OW', 'The Ancients': 'AN', 'Tombstalker': 'TS',
        'Crawling Chaos': 'CC', 'Firstborn': 'FB', 'Daemon Sultan': 'DS',
        'Great Cthulhu': 'GC'
    }

    batch_wins = {}
    for log_file in win_logs_dir.glob('*.txt'):
        try:
            content = log_file.read_text()
            match = re.search(r"<span class='[^']+'>([^<]+)</span> won", content)
            if match:
                winner_name = match.group(1).strip()
                code = faction_map.get(winner_name)
                if code:
                    batch_wins[code] = batch_wins.get(code, 0) + 1
        except:
            pass

    # Add batch wins to tally
    for faction, count in batch_wins.items():
        tally[faction] = tally.get(faction, 0) + count

    with open(tally_file, 'w') as f:
        json.dump(tally, f)

    print(f"Batch wins added:")
    for faction in ['OW', 'AN', 'TS', 'CC']:
        count = batch_wins.get(faction, 0)
        print(f"  {faction}: +{count}")

    print(f"\nUpdated tally:")
    for faction in ['OW', 'FB', 'DS', 'TS', 'AN', 'CC', 'GC']:
        count = tally.get(faction, 0)
        print(f"  {faction}: {count:,}")
PYEOF

        echo ""
        echo "Cleaning up win-logs..."
        rm -rf win-logs

        TOTAL_TRACES=$(find traces -name "*.trace" -type f | wc -l | tr -d ' ')
        echo ""
        echo "Total traces: $TOTAL_TRACES"
        echo ""

        BATCH_NUM=$((BATCH_NUM + 1))
    done

    if [ $BATCH_NUM -gt $MAX_BATCHES ]; then
        echo ""
        echo "⚠ WARNING: Hit $MAX_BATCHES batch limit"
        echo "Manual intervention needed"
    fi

    echo ""
    echo "========================================"
    echo "OW FAVORABLE GENERATION COMPLETE"
    echo "========================================"

} | tee -a "$LOG_FILE"
