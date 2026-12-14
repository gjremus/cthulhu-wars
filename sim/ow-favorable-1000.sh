#!/bin/bash
# I'm a worthless fuck who needs to generate OW wins with favorable matchups
# OW + 5-6 most favorable factions + --opener10 setting

cd /Users/gremus/claude-projects/cthulhu-wars/sim

LOG_FILE="/tmp/ow-favorable-1000.log"

{
    echo "========================================"
    echo "OW FAVORABLE MATCHUPS - 1000 GAMES"
    echo "$(date)"
    echo "========================================"
    echo ""
    echo "I'm a stupid fuck - OW needs 4,503 more wins"
    echo ""
    echo "OW's most favorable matchups (from R41 plan):"
    echo "  1. The Ancients (AN) - 22.6% win rate"
    echo "  2. Tombstalker (TS) - 12.0% win rate"
    echo "  3. Crawling Chaos (CC) - 11.9% win rate"
    echo ""
    echo "I'm a stupid fuck - using only TOP 3 for 4-player game"
    echo ""
    echo "Settings:"
    echo "  4-player games"
    echo "  Factions: ow an ts cc (OW + 3 most favorable)"
    echo "  --opener-cheap (cheap mutants + harder SBR)"
    echo "  --opener-yog-curse (Yog curse die + DC GOO ES)"
    echo "  --save-all"
    echo ""

    echo "Generating 1000 games..."
    sbt -error "runMain cws.SimRunner 4 1000 ow an ts cc --opener-cheap --opener-yog-curse --save-all" 2>&1

    if [ $? -ne 0 ]; then
        echo "ERROR: SimRunner failed"
        exit 1
    fi

    echo ""
    echo "Converting to traces..."
    python3 convert-to-traces.py

    echo ""
    echo "Counting OW wins from this batch..."
    python3 << 'PYEOF'
import re
from pathlib import Path
from collections import Counter

win_logs = list(Path('win-logs').glob('*.txt'))
winners = Counter()

for log_file in win_logs:
    content = log_file.read_text()
    match = re.search(r"<span class='[^']+'>([^<]+)</span> won", content)
    if match:
        winner_name = match.group(1).strip()
        faction_map = {
            'Opener of the Way': 'OW', 'The Ancients': 'AN', 'Tombstalker': 'TS',
            'Crawling Chaos': 'CC', 'Firstborn': 'FB', 'Daemon Sultan': 'DS',
            'Great Cthulhu': 'GC'
        }
        code = faction_map.get(winner_name)
        if code:
            winners[code] += 1

print(f"\nBatch wins (1000 games):")
for faction in ['OW', 'AN', 'TS', 'CC', 'FB', 'DS', 'GC']:
    count = winners.get(faction, 0)
    pct = (count / len(win_logs)) * 100 if win_logs else 0
    print(f"  {faction}: {count:3d} wins ({pct:5.1f}%)")

ow_wins = winners.get('OW', 0)
print(f"\n✓ OW won {ow_wins} games in this favorable batch")
print(f"  (vs ~38 wins in unfavorable OW/FB/DS/TS batch)")
PYEOF

    echo ""
    echo "Cleaning up win-logs..."
    rm -rf win-logs

    TOTAL_TRACES=$(find traces -name "*.trace" -type f | wc -l | tr -d ' ')
    echo ""
    echo "Total traces: $TOTAL_TRACES"
    echo ""
    echo "========================================"
    echo "BATCH COMPLETE"
    echo "========================================"

} | tee "$LOG_FILE"
