#!/usr/bin/env python3
"""
Adaptive bot corpus generation - 200k games targeting 10k wins per faction.

Strategy:
1. Heavily weight LOW win-rate factions early (OW, FB, TS, DS, AN)
2. Pair them with opponents they beat most often (from matchup analysis)
3. Track running win counts and adjust faction mix on-the-fly
4. Converge all factions to 10k wins across ~200k total games
"""

import subprocess
import re
import sys
from collections import defaultdict
from pathlib import Path

# Target wins per faction
TARGET_WINS = 10000

# 11 factions
FACTIONS = [
    'Great Cthulhu',
    'Crawling Chaos',
    'Black Goat',
    'Yellow Sign',
    'Sleeper',
    'Windwalker',
    'Opener of the Way',
    'The Ancients',
    'Tombstalker',
    'Firstborn',
    'Daemon Sultan'
]

# Favorable opponent matchups for low-win factions (from analysis)
FAVORABLE_OPPONENTS = {
    'Opener of the Way': ['The Ancients', 'Tombstalker', 'Crawling Chaos', 'Daemon Sultan', 'Firstborn'],
    'Firstborn': ['Opener of the Way', 'Tombstalker', 'Crawling Chaos', 'Daemon Sultan', 'The Ancients'],
    'Tombstalker': ['Opener of the Way', 'Firstborn', 'The Ancients', 'Daemon Sultan', 'Windwalker'],
    'Daemon Sultan': ['Firstborn', 'Tombstalker', 'Crawling Chaos', 'Opener of the Way', 'Yellow Sign'],
    'The Ancients': ['Tombstalker', 'Firstborn', 'Opener of the Way', 'Windwalker', 'Daemon Sultan'],
}

# Faction abbreviations for SimRunner
FACTION_ABBREV = {
    'Great Cthulhu': 'GC',
    'Crawling Chaos': 'CC',
    'Black Goat': 'BG',
    'Yellow Sign': 'YS',
    'Sleeper': 'SL',
    'Windwalker': 'WW',
    'Opener of the Way': 'OW',
    'The Ancients': 'AN',
    'Tombstalker': 'TS',
    'Firstborn': 'FB',
    'Daemon Sultan': 'DS'
}

def load_baseline_wins():
    """Load baseline win counts from 10k run."""
    wins = {f: 0 for f in FACTIONS}

    log_path = Path('/tmp/bot-corpus-10k-MAIN.log')
    if log_path.exists():
        with open(log_path, 'r') as f:
            for line in f:
                if not line.startswith('GAME|'):
                    continue
                match = re.search(r'winner=([^|]+)', line)
                if match:
                    winner = match.group(1)
                    if winner in wins and ',' not in winner:  # Skip ties
                        wins[winner] += 1

    return wins

def select_factions_adaptive(win_counts):
    """
    Select 4 factions for next game based on how far each is from target.
    Heavily weight low-win factions and their favorable opponents.
    """
    # Calculate priority score (higher = needs more wins)
    priorities = {}
    for f in FACTIONS:
        remaining = TARGET_WINS - win_counts[f]
        if remaining <= 0:
            priorities[f] = 0
        else:
            # Priority proportional to remaining wins needed
            priorities[f] = remaining

    # Select primary faction (highest priority)
    sorted_factions = sorted(priorities.items(), key=lambda x: x[1], reverse=True)
    primary = sorted_factions[0][0]

    selected = [primary]

    # If primary has favorable opponents defined, weight them heavily
    if primary in FAVORABLE_OPPONENTS:
        candidates = FAVORABLE_OPPONENTS[primary][:]
        # Filter to only those still needing wins
        candidates = [c for c in candidates if priorities.get(c, 0) > 0]

        # Add up to 3 favorable opponents
        for opponent in candidates[:3]:
            if opponent not in selected:
                selected.append(opponent)
                if len(selected) == 4:
                    break

    # Fill remaining slots with highest priority factions not yet selected
    for faction, priority in sorted_factions:
        if faction not in selected and priority > 0:
            selected.append(faction)
            if len(selected) == 4:
                break

    # If still need more (all at target), just pick randomly from remaining
    while len(selected) < 4:
        for f in FACTIONS:
            if f not in selected:
                selected.append(f)
                break

    return selected[:4]

def run_game_batch(factions, batch_size, run_tag):
    """Run a batch of games with specific faction mix."""
    abbrevs = [FACTION_ABBREV[f] for f in factions]

    cmd = [
        'sbt', '-error',
        f'runMain cws.SimRunner 4 {batch_size} --factions {",".join(abbrevs)} --save-all'
    ]

    print(f"Running {batch_size} games: {', '.join(factions)}")

    result = subprocess.run(
        cmd,
        cwd='/Users/gremus/claude-projects/cthulhu-wars/sim',
        capture_output=True,
        text=True
    )

    # Parse results
    wins_this_batch = defaultdict(int)
    for line in result.stdout.split('\n'):
        if line.startswith('GAME|'):
            match = re.search(r'winner=([^|]+)', line)
            if match:
                winner = match.group(1)
                if ',' not in winner:  # Skip ties
                    wins_this_batch[winner] += 1

    return wins_this_batch

def verify_traces_exist(expected_count):
    """Verify trace files are being created."""
    traces_dir = Path('/Users/gremus/claude-projects/cthulhu-wars/sim/traces')
    if not traces_dir.exists():
        return False, 0

    trace_files = list(traces_dir.glob('*.trace'))
    actual_count = len(trace_files)

    return actual_count >= expected_count, actual_count

def main():
    print("=" * 80)
    print("ADAPTIVE CORPUS GENERATION - 200k games, 10k wins per faction")
    print("=" * 80)

    # Load baseline
    win_counts = load_baseline_wins()

    print("\nStarting win counts (from 10k baseline):")
    for f in sorted(win_counts.items(), key=lambda x: x[1]):
        remaining = TARGET_WINS - f[1]
        print(f"  {f[0]:25s}: {f[1]:5d} wins ({remaining:5d} remaining)")

    # Verify baseline traces exist
    success, count = verify_traces_exist(10000)
    if not success:
        print(f"\nERROR: Expected 10000 baseline traces, found {count}")
        return 1
    print(f"\n✓ Verified {count} baseline trace files exist")

    total_games = 10000  # Already have baseline
    batch_size = 1000  # Run 1000 games at a time
    target_games = 200000

    batch_num = 1

    while total_games < target_games:
        print(f"\n{'=' * 80}")
        print(f"BATCH {batch_num}: Games {total_games + 1}-{total_games + batch_size}")
        print(f"{'=' * 80}")

        # Select factions adaptively
        selected_factions = select_factions_adaptive(win_counts)

        print("\nCurrent status:")
        for f in selected_factions:
            remaining = TARGET_WINS - win_counts[f]
            print(f"  {f:25s}: {win_counts[f]:5d} wins ({remaining:5d} remaining)")

        # Run batch
        batch_wins = run_game_batch(selected_factions, batch_size, f'batch{batch_num}')

        # Update counts
        for faction, wins in batch_wins.items():
            win_counts[faction] += wins

        total_games += batch_size

        print(f"\nBatch {batch_num} results:")
        for f in selected_factions:
            batch_w = batch_wins.get(f, 0)
            print(f"  {f:25s}: +{batch_w:4d} wins (total: {win_counts[f]:5d})")

        # Verify traces every 10 batches
        if batch_num % 10 == 0:
            success, count = verify_traces_exist(total_games)
            if not success:
                print(f"\n*** WARNING: Expected {total_games} traces, found {count} ***")
            else:
                print(f"\n✓ Verified {count} trace files exist")

        batch_num += 1

    print(f"\n{'=' * 80}")
    print(f"GENERATION COMPLETE: {total_games} games")
    print(f"{'=' * 80}")

    print("\nFinal win counts:")
    for f in sorted(win_counts.items(), key=lambda x: x[1]):
        pct = (f[1] / TARGET_WINS * 100) if TARGET_WINS > 0 else 0
        print(f"  {f[0]:25s}: {f[1]:5d} wins ({pct:5.1f}%)")

    # Final trace verification
    print("\nFinal trace verification...")
    success, count = verify_traces_exist(total_games)
    if success:
        print(f"✓ SUCCESS: {count} trace files verified")
    else:
        print(f"✗ ERROR: Expected {total_games} traces, found {count}")
        return 1

    # Convert any remaining .txt files to .trace
    print("\nConverting any remaining .txt files to .trace format...")
    subprocess.run(
        ['python3', 'convert-to-traces.py'],
        cwd='/Users/gremus/claude-projects/cthulhu-wars/sim'
    )

    return 0

if __name__ == '__main__':
    sys.exit(main())
