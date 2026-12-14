#!/bin/bash
# Automatically complete corpus and start training
# NO USER INTERACTION REQUIRED

cd /Users/gremus/claude-projects/cthulhu-wars/sim

LOG="/tmp/auto-complete-corpus.log"

{
    echo "========================================"
    echo "AUTO-COMPLETING CORPUS TO 10K PER FACTION"
    echo "$(date)"
    echo "========================================"

    # Function to count wins for a faction
    count_wins() {
        local faction=$1
        python3 << PYEOF
import re
from pathlib import Path

faction = "$faction"
count = 0

for trace_file in Path('traces').glob('*.trace'):
    try:
        content = trace_file.read_text()
        lines = [l for l in content.split('\n') if l.strip()]
        if len(lines) < 100:
            continue
        if not any('GameOverPhaseAction' in line for line in lines[-10:]):
            continue

        factions = []
        for line in lines[:30]:
            match = re.search(r'StartingRegionAction\(([A-Z]{2,3}),', line)
            if match and match.group(1) not in factions:
                factions.append(match.group(1))

        # Find winner
        for i in range(len(lines) - 300, len(lines)):
            if f'RitualAction({faction})' in lines[i]:
                count += 1
                break
    except:
        pass

print(count)
PYEOF
    }

    # Factions that need wins: DS, GC, WW, AN, BG, YS, CC, OW
    declare -A FAVORABLE
    FAVORABLE[ds]="fb ts cc"
    FAVORABLE[gc]="fb ds ww"
    FAVORABLE[ww]="an fb gc"
    FAVORABLE[an]="ts fb ow"
    FAVORABLE[bg]="gc ww ys"
    FAVORABLE[ys]="ds ww gc"
    FAVORABLE[cc]="an ow ww"
    FAVORABLE[ow]="an ts cc"

    # Generate for each faction until it reaches 10k
    for faction_lower in ds gc ww an bg ys cc ow; do
        faction_upper=$(echo "$faction_lower" | tr '[:lower:]' '[:upper:]')

        current=$(count_wins "$faction_upper")
        needed=$((10000 - current))

        echo ""
        echo "========================================"
        echo "$faction_upper: $current / 10,000 (need $needed more)"
        echo "========================================"

        if [ $needed -le 0 ]; then
            echo "✓ Already at target"
            continue
        fi

        # Generate games (5x needed for safety, max 50k per batch)
        games_to_run=$((needed * 5))
        if [ $games_to_run -gt 50000 ]; then
            games_to_run=50000
        fi

        opponents="${FAVORABLE[$faction_lower]}"
        factions="$faction_lower $opponents"

        echo "Generating $games_to_run games: $factions"

        sbt -error "runMain cws.SimRunner 4 $games_to_run $factions --save-all" 2>&1

        if [ $? -ne 0 ]; then
            echo "ERROR: SimRunner failed for $faction_upper"
            continue
        fi

        echo "Converting to traces..."
        python3 convert-to-traces.py

        echo "Cleaning up..."
        rm -rf win-logs

        # Recount
        new_count=$(count_wins "$faction_upper")
        gained=$((new_count - current))

        echo "✓ $faction_upper: $current → $new_count (+$gained)"
    done

    echo ""
    echo "========================================"
    echo "CORPUS COMPLETE - STARTING TRAINING"
    echo "$(date)"
    echo "========================================"

    # Start training
    cd /Users/gremus/cthulhu-wars-mcts-prototype/build

    echo "Run1" > /tmp/cw_runtag.txt

    sbt "runMain cws.PolicyRun traintrace /Users/gremus/claude-projects/cthulhu-wars/sim/traces" 2>&1

    if [ $? -eq 0 ]; then
        # Save checkpoint
        CHECKPOINT_DIR="../checkpoints"
        mkdir -p "$CHECKPOINT_DIR"
        CHECKPOINT_NAME="Run1_iter0"

        if [ -f "brain-model.onnx" ]; then
            mkdir -p "$CHECKPOINT_DIR/$CHECKPOINT_NAME"
            cp brain-model.onnx "$CHECKPOINT_DIR/$CHECKPOINT_NAME/"
            cp brain-model-metadata.json "$CHECKPOINT_DIR/$CHECKPOINT_NAME/" 2>/dev/null || true

            echo "✓ Training complete, checkpoint saved"
        fi
    else
        echo "ERROR: Training failed"
    fi

} | tee -a "$LOG"
