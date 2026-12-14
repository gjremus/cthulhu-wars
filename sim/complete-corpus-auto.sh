#!/bin/bash
# Complete corpus to exactly 10k wins per faction, then start training

set -e

cd /Users/gremus/claude-projects/cthulhu-wars/sim

echo "=========================================="
echo "CORPUS COMPLETION AUTOMATION"
echo "=========================================="
echo ""

# Wait for DS generation if still running
if ps aux | grep -q "[S]imRunner"; then
    echo "Waiting for DS generation (50k games) to complete..."
    while ps aux | grep -q "[S]imRunner"; do
        sleep 60
    done
    echo "✓ DS generation complete"
    echo ""

    # Convert traces
    echo "Converting traces..."
    python3 convert-to-traces.py
    rm -rf win-logs
    echo "✓ Traces converted"
    echo ""
fi

# Recount all wins
echo "Recounting wins after DS generation..."
python3 parse-final-state.py
echo ""

# Read current counts using Python (more portable than bash associative arrays)
echo "Reading current win counts..."
python3 << 'EOF'
with open('final-win-counts.txt') as f:
    for line in f:
        if ':' in line:
            faction, count = line.strip().split(':')
            faction = faction.strip()
            count = count.strip()
            if faction in ['OW', 'FB', 'DS', 'TS', 'GC', 'SL', 'CC', 'BG', 'YS', 'WW', 'AN']:
                print(f"{faction} {count}")
EOF

# Generate missing wins using Python to calculate needs
python3 << 'PYTHON_EOF'
import subprocess
import sys

# Read current counts
current_wins = {}
with open('final-win-counts.txt') as f:
    for line in f:
        if ':' in line:
            faction, count = line.strip().split(':')
            faction = faction.strip()
            count = int(count.strip())
            if faction in ['OW', 'FB', 'DS', 'TS', 'GC', 'SL', 'CC', 'BG', 'YS', 'WW', 'AN']:
                current_wins[faction] = count

print("\nCurrent win counts:")
for faction in ['OW', 'FB', 'DS', 'TS', 'GC', 'SL', 'CC', 'BG', 'YS', 'WW', 'AN']:
    count = current_wins.get(faction, 0)
    status = "✓" if count >= 10000 else f"need {10000 - count}"
    print(f"  {faction}: {count:5} {status}")

print("\n" + "="*70)
print("GENERATING MISSING WINS")
print("="*70)

# Generation queue: (faction, matchup, multiplier)
generation_queue = [
    ('AN', 'an ww fb gc', 5),
    ('TS', 'ts fb ds cc', 5),
    ('BG', 'bg fb sl ww', 4),
    ('YS', 'ys fb sl an', 4),
    ('GC', 'gc fb ds ww', 4),
    ('CC', 'cc ds fb ts', 4),
    ('OW', 'ow fb bg cc', 3),
]

for faction, matchup, multiplier in generation_queue:
    count = current_wins.get(faction, 0)
    if count < 10000:
        needed = 10000 - count
        games = needed * multiplier
        print(f"\nGenerating {games} games for {faction} (need {needed} wins)...")
        cmd = f'sbt -error "runMain cws.SimRunner 4 {games} {matchup} --save-all"'
        result = subprocess.run(cmd, shell=True)
        if result.returncode != 0:
            print(f"ERROR: Generation failed for {faction}")
            sys.exit(1)

        subprocess.run(['python3', 'convert-to-traces.py'])
        subprocess.run(['rm', '-rf', 'win-logs'])
        print(f"✓ {faction} generation complete")
PYTHON_EOF

# Final recount
echo "=========================================="
echo "FINAL RECOUNT"
echo "=========================================="
echo ""
python3 parse-final-state.py
echo ""

# Select top 10k wins per faction by doom differential
echo "=========================================="
echo "SELECTING TOP 10K WINS PER FACTION"
echo "=========================================="
echo ""

python3 << 'PYTHON_EOF'
import re
from pathlib import Path
from collections import defaultdict

def parse_final_state(lines):
    """Parse final state to get doom/spellbook counts."""
    if len(lines) < 100:
        return None, {}, {}

    game_over_idx = None
    for i in range(len(lines) - 1, max(0, len(lines) - 20), -1):
        if 'GameOverPhaseAction' in lines[i]:
            game_over_idx = i
            break

    if game_over_idx is None:
        return None, {}, {}

    factions = []
    for line in lines[:30]:
        match = re.search(r'StartingRegionAction\(([A-Z]{2,3}),', line)
        if match:
            faction = match.group(1)
            if faction not in factions:
                factions.append(faction)

    if not factions:
        return None, {}, {}

    doom_counts = {f: 0 for f in factions}
    sb_counts = {f: 0 for f in factions}

    for line in lines:
        for faction in factions:
            if f'DoomAction({faction})' in line:
                doom_counts[faction] += 1
            match = re.search(rf'RitualAction\({faction}, (\d+),', line)
            if match:
                doom_counts[faction] += int(match.group(1))
            if f'SpellbookAction({faction},' in line:
                sb_counts[faction] += 1

    # Determine winner
    high_doom_factions = [f for f in factions if doom_counts[f] >= 30]
    if len(high_doom_factions) == 1:
        winner = high_doom_factions[0]
    elif len(high_doom_factions) > 1:
        winner = max(high_doom_factions, key=lambda f: doom_counts[f])
    else:
        six_sb_factions = [f for f in factions if sb_counts[f] >= 6]
        if len(six_sb_factions) == 1:
            winner = six_sb_factions[0]
        elif len(six_sb_factions) > 1:
            winner = max(six_sb_factions, key=lambda f: doom_counts[f])
        else:
            if doom_counts:
                max_doom = max(doom_counts.values())
                winners = [f for f in factions if doom_counts[f] == max_doom]
                if len(winners) == 1:
                    winner = winners[0]
                else:
                    winner = max(winners, key=lambda f: sb_counts[f])
            else:
                return None, {}, {}

    return winner, doom_counts, sb_counts

print("Scoring all traces by doom differential...")

traces_dir = Path('traces')
all_traces = list(traces_dir.glob('*.trace'))

# Parse all traces and score by doom differential
faction_games = defaultdict(list)

for trace_file in all_traces:
    try:
        content = trace_file.read_text()
        lines = [l for l in content.split('\n') if l.strip()]

        winner, doom_dict, sb_dict = parse_final_state(lines)

        if winner and doom_dict:
            # Calculate doom differential (winner doom - avg opponent doom)
            opponent_dooms = [d for f, d in doom_dict.items() if f != winner]
            if opponent_dooms:
                avg_opponent_doom = sum(opponent_dooms) / len(opponent_dooms)
                doom_diff = doom_dict[winner] - avg_opponent_doom

                faction_games[winner].append((doom_diff, trace_file))
    except:
        continue

print("\nSelecting top 10k per faction by doom differential...")

backup_dir = Path('backup-excess-wins')
backup_dir.mkdir(exist_ok=True)

for faction in ['OW', 'FB', 'DS', 'TS', 'GC', 'SL', 'CC', 'BG', 'YS', 'WW', 'AN']:
    games = faction_games[faction]

    if len(games) <= 10000:
        print(f"  {faction}: {len(games)} wins (keeping all)")
        continue

    # Sort by doom differential (descending)
    games.sort(reverse=True, key=lambda x: x[0])

    # Keep top 10k
    keep = games[:10000]
    backup = games[10000:]

    print(f"  {faction}: {len(games)} wins → keeping 10k, backing up {len(backup)}")

    # Move excess to backup
    for _, trace_file in backup:
        trace_file.rename(backup_dir / trace_file.name)

print(f"\n✓ Top 10k selection complete")
print(f"  Excess traces moved to: {backup_dir}")
PYTHON_EOF

echo ""

# Final verification count
echo "=========================================="
echo "FINAL VERIFICATION"
echo "=========================================="
echo ""
python3 parse-final-state.py

# Check if we have exactly 10k per faction
python3 << 'PYTHON_EOF'
all_good = True
with open('final-win-counts.txt') as f:
    for line in f:
        if ':' in line:
            faction, count = line.strip().split(':')
            faction = faction.strip()
            count = int(count.strip())
            if faction in ['OW', 'FB', 'DS', 'TS', 'GC', 'SL', 'CC', 'BG', 'YS', 'WW', 'AN']:
                if count < 9900 or count > 10100:
                    print(f"ERROR: {faction} has {count} wins (expected ~10k)")
                    all_good = False

if all_good:
    print("\n✓ Corpus verified: all factions at ~10k wins")
    exit(0)
else:
    print("\n✗ Corpus verification failed")
    exit(1)
PYTHON_EOF

if [ $? -eq 0 ]; then
    echo ""
    echo "=========================================="
    echo "STARTING RUN 1 ITER 0 TRAINING"
    echo "=========================================="
    echo ""

    cd /Users/gremus/cthulhu-wars-mcts-prototype/build

    # Start training
    echo "Starting PolicyRun in traintrace mode..."
    echo "Training on 110k traces (10k per faction)..."
    echo ""

    sbt "runMain cws.PolicyRun traintrace /Users/gremus/claude-projects/cthulhu-wars/sim/traces"

    echo ""
    echo "✓ Training complete"
    echo ""
    echo "Checkpoint saved to: /Users/gremus/cthulhu-wars-mcts-prototype/checkpoints/Run1_iter0/"
else
    echo ""
    echo "Corpus verification failed. Training not started."
    exit 1
fi
