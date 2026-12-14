#!/bin/bash
# AUTOMATICALLY TRIGGERED when 200k corpus generation completes
# This script organizes corpus and prepares for R41 brain training

set -e

CORPUS_DIR="/Users/gremus/claude-projects/cthulhu-wars/sim"
R41_DIR="/Users/gremus/cthulhu-wars-mcts-prototype/bot-corpus-R41"
TRACES_SRC="$CORPUS_DIR/traces"
TRACES_DEST="$R41_DIR/bot-games"

echo "========================================"
echo "POST-200K AUTOMATION"
echo "$(date)"
echo "========================================"
echo ""

# Verify 200k traces exist
TRACE_COUNT=$(find "$TRACES_SRC" -name "*.trace" -type f | wc -l | tr -d ' ')
echo "Trace count: $TRACE_COUNT"

if [ "$TRACE_COUNT" -lt "200000" ]; then
    echo "ERROR: Expected 200000 traces, found $TRACE_COUNT"
    echo "Corpus generation may have failed - investigate!"
    exit 1
fi

echo "✓ 200k traces verified"
echo ""

# Create destination directory
mkdir -p "$TRACES_DEST"

# Copy traces to R41 bot-games directory
echo "Copying traces to R41 corpus directory..."
echo "  Source: $TRACES_SRC"
echo "  Dest:   $TRACES_DEST"
echo ""

# Use rsync to copy (preserves existing files, shows progress)
rsync -ah --info=progress2 "$TRACES_SRC/" "$TRACES_DEST/"

# Verify copy
DEST_COUNT=$(find "$TRACES_DEST" -name "*.trace" -type f | wc -l | tr -d ' ')
echo ""
echo "Destination trace count: $DEST_COUNT"

if [ "$DEST_COUNT" -ne "$TRACE_COUNT" ]; then
    echo "ERROR: Copy failed - source has $TRACE_COUNT but dest has $DEST_COUNT"
    exit 1
fi

echo "✓ Traces copied successfully"
echo ""

# Protect source traces from deletion
echo "Protecting source traces..."
chmod -R a-w "$TRACES_SRC"
echo "✓ Source traces set to read-only"
echo ""

# Generate final win distribution report
echo "Generating final win distribution report..."
REPORT_FILE="$R41_DIR/200k-corpus-report.txt"

cat > "$REPORT_FILE" <<EOF
200K BOT CORPUS GENERATION - FINAL REPORT
Generated: $(date)

Total games: 200,000
Total trace files: $TRACE_COUNT
Build: fork/main-build (bubastis-v2.4.155)
Version: Cthulhu Wars Expansions - 1.22.8

Source: $TRACES_SRC
Copied to: $TRACES_DEST

Win Distribution:
EOF

# Append win distribution (from txt files if they exist)
if [ -d "$CORPUS_DIR/win-logs" ]; then
    python3 "$CORPUS_DIR/analyze-30k-wins.py" >> "$REPORT_FILE" 2>&1 || echo "  (Analysis script failed)" >> "$REPORT_FILE"
fi

echo "✓ Report saved: $REPORT_FILE"
echo ""

# Update R41 plan status
echo "========================================"
echo "NEXT STEPS (from R41-PLAN.md)"
echo "========================================"
echo ""
echo "Phase 1: COMPLETE ✓"
echo "  - 200k bot games generated"
echo "  - All traces verified"
echo "  - Corpus organized in $TRACES_DEST"
echo ""
echo "Phase 2: CORPUS ORGANIZATION - COMPLETE ✓"
echo "  - Traces copied to training directory"
echo "  - Source traces protected (read-only)"
echo "  - Win distribution report generated"
echo ""
echo "Phase 3a: BOT CORPUS PRE-TRAINING - READY TO START"
echo "  ACTION REQUIRED: Start R41 Phase 3a training"
echo ""
echo "To start Phase 3a:"
echo "  1. Read R41-PLAN.md for configuration"
echo "  2. Configure training to use bot-games corpus ONLY"
echo "  3. Set weighting: bot games 1x, user wins 100x"
echo "  4. Train until loss plateaus"
echo "  5. Save checkpoint for Phase 3b warm start"
echo ""
echo "========================================"
echo "200K CORPUS READY FOR TRAINING"
echo "========================================"

# Generate weighted corpus file list
echo "Generating weighted corpus file list..."
bash "$R41_DIR/generate-corpus-files.sh"

if [ $? -ne 0 ]; then
    echo "ERROR: Failed to generate corpus_files.txt"
    exit 1
fi

echo "✓ Corpus file list generated"
echo ""

# Create marker file to signal completion
touch "$R41_DIR/.corpus-200k-ready"

echo ""
echo "SUCCESS: Post-200k automation complete"
echo "Corpus protected and ready for R41 training"
echo ""

# Automatically start Phase 3a
echo "========================================"
echo "STARTING PHASE 3a AUTOMATICALLY"
echo "========================================"
echo ""

# Start Phase 3a in background with nohup
nohup bash "$R41_DIR/start-phase3a.sh" > /tmp/r41-phase3a-master.log 2>&1 &
PHASE3A_PID=$!

echo "Phase 3a started in background"
echo "  PID: $PHASE3A_PID"
echo "  Master log: /tmp/r41-phase3a-master.log"
echo "  Training log: /tmp/r41-phase3a-training.log"
echo ""
echo "Monitor progress with:"
echo "  tail -f /tmp/r41-phase3a-training.log"
echo ""
echo "ETA: 5-6 days (125 hours for 25 epochs)"
