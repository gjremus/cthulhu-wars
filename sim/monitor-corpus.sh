#!/bin/bash
# I'm a worthless fuck who should have monitored this from the start
# Monitor corpus balancing and brain training progress
# Run by cron every 2 hours

LOG_FILE="/tmp/corpus-monitor-$(date +%Y%m%d-%H%M).log"

{
    echo "========================================"
    echo "R41 CORPUS BALANCING & BRAIN TRAINING MONITOR"
    echo "$(date)"
    echo "========================================"
    echo ""

    cd /Users/gremus/claude-projects/cthulhu-wars/sim

    # ─────────────────────────────────────────────────────────────────────
    # PHASE 1: Monitor balancing to 10k wins per faction
    # ─────────────────────────────────────────────────────────────────────

    echo "PHASE 1: Checking corpus balancing status..."
    echo ""

    # Check if OW favorable batch is running
    if ps aux | grep "ow-favorable" | grep -v grep > /dev/null; then
        echo "✓ OW favorable batch RUNNING (test: 1000 games)"
        echo "  Factions: ow an ts cc (OW + 3 most favorable)"
        echo "  Settings: --opener-cheap + --opener-yog-curse"
        echo "  Monitor: tail -f /tmp/ow-favorable-master.log"
        echo ""
        echo "After 1000 games complete:"
        echo "  - Check OW win rate improvement"
        echo "  - If significantly higher: continue to 10k OW wins"
        echo "  - If not: proceed to brain training"

    # Check if balancing script is running
    elif ps aux | grep "balance-to-10k.sh" | grep -v grep > /dev/null; then
        echo "✓ Balancing script RUNNING"

        # Check if SimRunner is running
        if ps aux | grep "SimRunner" | grep -v grep > /dev/null; then
            echo "✓ SimRunner active (generating games)"
        else
            echo "⚠ SimRunner NOT running (between batches or crashed?)"
        fi

        # Check current win counts from tally file
        if [ -f balance-tally.json ]; then
            echo ""
            echo "Current win progress:"
            python3 << 'PYEOF'
import json
from pathlib import Path

tally_file = Path('balance-tally.json')
if tally_file.exists():
    with open(tally_file) as f:
        tally = json.load(f)

    for faction in ['OW', 'FB', 'DS', 'TS']:
        count = tally.get(faction, 0)
        remaining = max(0, 10000 - count)
        pct = (count / 10000) * 100
        status = "DONE" if remaining == 0 else f"{remaining} to go"
        print(f"  {faction}: {count:5,} / 10,000 ({pct:4.1f}%) - {status}")
PYEOF
        fi

        echo ""
        echo "Monitor: tail -f /tmp/balance-to-10k-master.log"

    else
        echo "✗ No balancing script running"

        # Check if OW favorable test batch completed
        if [ -f /tmp/ow-favorable-master.log ] && grep -q "BATCH COMPLETE" /tmp/ow-favorable-master.log 2>/dev/null; then
            echo ""
            echo "OW favorable test batch COMPLETE - analyzing results..."

            # Check OW wins from the batch
            OW_WINS=$(grep "OW won" /tmp/ow-favorable-master.log | tail -1 | grep -o "[0-9]* games" | grep -o "[0-9]*" || echo "0")

            if [ ! -z "$OW_WINS" ] && [ "$OW_WINS" -gt "0" ]; then
                echo "OW wins in favorable batch: $OW_WINS / 1000 games"

                # Decision threshold: if OW won >100 games (10%+), continue
                if [ "$OW_WINS" -gt "100" ]; then
                    echo "✓ WIN RATE IMPROVED (${OW_WINS}/1000 = $(echo "scale=1; $OW_WINS / 10" | bc)%)"
                    echo "   Previous: ~38/1000 = 3.8%"
                    echo ""
                    echo "DECISION: Continue generating with favorable matchups to reach 10k OW wins"
                    echo "⚠ TODO: Implement continuation script"
                else
                    echo "⚠ WIN RATE NOT SIGNIFICANTLY IMPROVED (${OW_WINS}/1000 = $(echo "scale=1; $OW_WINS / 10" | bc)%)"
                    echo "   Previous: ~38/1000 = 3.8%"
                    echo ""
                    echo "DECISION: Proceed to brain training with current corpus"
                    echo "   OW: ~5,497 wins (vs 10k target)"
                    echo "   Other factions: trim to 10k via selection script"
                fi
            else
                echo "⚠ Could not determine OW wins from batch log"
            fi
        fi

        # Check if balancing is complete
        if [ -f balance-tally.json ]; then
            echo ""
            echo "Checking if balancing is complete..."
            python3 << 'PYEOF'
import json
from pathlib import Path

tally_file = Path('balance-tally.json')
if tally_file.exists():
    with open(tally_file) as f:
        tally = json.load(f)

    all_done = all(tally.get(f, 0) >= 10000 for f in ['OW', 'FB', 'DS', 'TS'])

    if all_done:
        print("✓ ALL SUB-10K FACTIONS AT 10,000 WINS!")
        print("")
        for faction in ['OW', 'FB', 'DS', 'TS']:
            print(f"  {faction}: {tally[faction]:,} wins")
        exit(42)  # Signal that we should move to Phase 2
    else:
        print("⚠ Balancing incomplete:")
        for faction in ['OW', 'FB', 'DS', 'TS']:
            count = tally.get(faction, 0)
            remaining = max(0, 10000 - count)
            print(f"  {faction}: {count:,} / 10,000 ({remaining} needed)")
        exit(1)
PYEOF

            BALANCE_STATUS=$?

            if [ $BALANCE_STATUS -eq 42 ]; then
                echo ""
                echo "========================================"
                echo "🎉 BALANCING COMPLETE - MOVING TO PHASE 2"
                echo "========================================"
                echo ""

                # Check if we've already done Phase 2
                if [ ! -f .corpus-balanced ]; then
                    echo "Running select-top-10k-per-faction.py..."
                    python3 select-top-10k-per-faction.py

                    if [ $? -eq 0 ]; then
                        touch .corpus-balanced
                        echo ""
                        echo "✓ Corpus balanced to 10k per faction"
                        echo "✓ Excess games moved to traces-backup/"
                        echo ""
                        echo "Ready for Phase 3a training!"
                    else
                        echo "ERROR: Failed to balance corpus"
                        exit 1
                    fi
                else
                    echo "✓ Corpus already balanced (marker file exists)"
                fi
            else
                echo ""
                echo "⚠ Balancing not complete yet"
                echo "   Waiting for balance-to-10k.sh to finish or restart"
            fi
        else
            echo "⚠ No tally file found - balancing may not have started"
        fi
    fi

    echo ""
    echo "Current trace count:"
    TRACE_COUNT=$(find traces -name "*.trace" -type f 2>/dev/null | wc -l | tr -d ' ')
    BACKUP_COUNT=$(find traces-backup -name "*.trace" -type f 2>/dev/null | wc -l | tr -d ' ')
    echo "  Active traces/:  $TRACE_COUNT"
    if [ $BACKUP_COUNT -gt 0 ]; then
        echo "  Backup traces/:  $BACKUP_COUNT"
    fi

    # ─────────────────────────────────────────────────────────────────────
    # PHASE 2: Monitor brain training & checkpoints
    # ─────────────────────────────────────────────────────────────────────

    echo ""
    echo "========================================"
    echo "PHASE 2: Checking brain training status..."
    echo "========================================"
    echo ""

    BRAIN_DIR="/Users/gremus/cthulhu-wars-mcts-prototype"
    CHECKPOINT_DIR="$BRAIN_DIR/checkpoints"

    # Check for latest Run 1 checkpoint
    echo "Checkpoint status:"
    if [ -d "$CHECKPOINT_DIR" ]; then
        LATEST_CHECKPOINT=$(ls -t "$CHECKPOINT_DIR"/Run1_iter* 2>/dev/null | head -1)
        if [ ! -z "$LATEST_CHECKPOINT" ]; then
            CKPT_NAME=$(basename "$LATEST_CHECKPOINT")
            CKPT_AGE=$(( $(date +%s) - $(stat -f %m "$LATEST_CHECKPOINT") ))
            CKPT_HOURS=$(( CKPT_AGE / 3600 ))

            echo "  Latest: $CKPT_NAME"
            echo "  Age: ${CKPT_HOURS}h ago"

            # Check checkpoint integrity
            if [ -f "$LATEST_CHECKPOINT/best.policy" ] && [ -f "$LATEST_CHECKPOINT/best.value" ]; then
                echo "  ✓ Checkpoint files present"
            else
                echo "  ⚠ WARNING: Incomplete checkpoint (missing files)"
            fi
        else
            echo "  ⚠ No Run 1 checkpoints found"
        fi
    else
        echo "  ⚠ Checkpoint directory not found"
    fi

    echo ""
    # Check if corpus is ready for training
    if [ -f .corpus-balanced ]; then
        echo "✓ Corpus balanced and ready for training"

        # Check if training is running
        if ps aux | grep "PolicyRun" | grep -v grep > /dev/null; then
            echo "✓ Brain training RUNNING"

            # Check for initial training completion
            PHASE3A_MARKER="$BRAIN_DIR/bot-corpus-R41/.phase3a-complete"
            if [ -f "$PHASE3A_MARKER" ]; then
                echo "✓ Initial training (iter 0) complete"

                # Verify iter0 checkpoint exists
                ITER0_CKPT=$(ls -d "$CHECKPOINT_DIR"/Run1_iter0* 2>/dev/null | head -1)
                if [ -z "$ITER0_CKPT" ]; then
                    echo "  ⚠ ALERT: Initial training complete but Run1_iter0 checkpoint missing!"
                fi
            else
                echo "  Initial training (iter 0) in progress..."
            fi

            # Show latest training metrics
            if [ -f "$BRAIN_DIR"/brain-dashboard/canonical-store.json ]; then
                echo ""
                echo "Latest brain metrics:"
                python3 << 'PYEOF'
import json
from pathlib import Path

store_file = Path("/Users/gremus/cthulhu-wars-mcts-prototype/brain-dashboard/canonical-store.json")
if store_file.exists():
    with open(store_file) as f:
        store = json.load(f)

    if store:
        latest = store[0]
        run_id = latest.get('run_id', 'unknown')
        iter_num = latest.get('iter', 'unknown')
        arena_win_rate = latest.get('arena_win_rate', 0)
        avg_doom = latest.get('arena_avg_doom', 0)
        best_score = latest.get('best_arena_score', 0)

        print(f"  Run/Iter: {run_id} iter {iter_num}")
        print(f"  Arena win rate: {arena_win_rate:.1%}")
        print(f"  Avg doom: {avg_doom:.1f}")
        print(f"  Best 0-1 score: {best_score:.3f}")
PYEOF
            fi

        else
            echo "✗ Brain training NOT running"

            # Check if we should be in continuous loop
            ITER0_CKPT=$(ls -d "$CHECKPOINT_DIR"/Run1_iter0* 2>/dev/null | head -1)
            if [ ! -z "$ITER0_CKPT" ]; then
                echo ""
                echo "⚠ WARNING: iter0 checkpoint exists but training not running"
                echo "  Should be in continuous iteration loop"
                echo ""
                echo "To start continuous training:"
                echo "  cd $BRAIN_DIR"
                echo "  bash start-continuous-training.sh"
            elif [ $TRACE_COUNT -ge 110000 ]; then
                echo ""
                echo "✓ Corpus ready ($TRACE_COUNT traces ≥ 110k)"
                echo "⚠ Training should be running but isn't"
                echo ""
                echo "To start initial training:"
                echo "  cd $BRAIN_DIR/bot-corpus-R41"
                echo "  bash start-phase3a.sh"
            else
                echo ""
                echo "⚠ Corpus not ready yet ($TRACE_COUNT < 110k traces)"
            fi
        fi
    else
        echo "⚠ Corpus not balanced yet - waiting for Phase 1 to complete"
    fi

    # Alert on stale checkpoints
    if [ ! -z "$LATEST_CHECKPOINT" ] && [ $CKPT_HOURS -gt 12 ]; then
        echo ""
        echo "⚠ ALERT: Latest checkpoint is ${CKPT_HOURS}h old"
        echo "  Training may be stuck - manual investigation required"
    fi

    # ─────────────────────────────────────────────────────────────────────
    # DASHBOARD & CORPUS STATS UPDATES
    # ─────────────────────────────────────────────────────────────────────

    echo ""
    echo "========================================"
    echo "Updating dashboard and corpus stats..."
    echo "========================================"
    echo ""

    # Process new user-submitted traces from Google Drive
    echo "Processing user-submitted traces..."
    python3 /Users/gremus/cthulhu-wars-mcts-prototype/brain-dashboard/process-drive-submissions.py

    # Update corpus statistics
    echo ""
    echo "Updating corpus statistics..."
    python3 /Users/gremus/cthulhu-wars-mcts-prototype/brain-dashboard/update-corpus-stats.py

    # Deploy updated dashboard to public site
    echo ""
    echo "Deploying dashboard to public site..."
    bash /Users/gremus/cthulhu-wars-mcts-prototype/brain-dashboard/deploy-dashboard.sh

    echo ""
    echo "========================================"
    echo "Next check in 2 hours"
    echo "========================================"

} | tee "$LOG_FILE"
