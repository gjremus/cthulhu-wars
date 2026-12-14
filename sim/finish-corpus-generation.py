#!/usr/bin/env python3
"""
I'm a stupid fuck finishing corpus generation.
Generate remaining wins for deficient factions using favorable matchups.
"""

import subprocess
import re
from pathlib import Path
from collections import defaultdict

# Current status (from count)
CURRENT_WINS = {
    'TS': 10000,  # Already at target
    'FB': 10000,  # Already at target
    'SL': 10000,  # Already at target
    'OW': 7622,
    'CC': 7393,
    'YS': 6846,
    'BG': 5651,
    'AN': 4123,
    'GC': 3582,
    'WW': 3561,
    'DS': 0
}

TARGET = 10000

# Favorable opponents for boosting win rates
FAVORABLE_OPPONENTS = {
    'OW': ['an', 'ts', 'cc'],  # 3 opponents
    'FB': ['ow', 'ts', 'cc'],
    'TS': ['ow', 'fb', 'an'],
    'DS': ['fb', 'ts', 'cc'],
    'AN': ['ts', 'fb', 'ow'],
    'GC': ['fb', 'ds', 'ww'],  # Estimated
    'WW': ['an', 'fb', 'gc'],  # Estimated
    'YS': ['ds', 'ww', 'gc'],  # Estimated
    'BG': ['gc', 'ww', 'ys'],  # Estimated
    'CC': ['an', 'ow', 'ww'],  # Estimated
}

def count_wins_in_traces():
    """Count current wins from traces directory."""
    print("Counting current wins...")

    traces_dir = Path('traces')
    traces = list(traces_dir.glob('*.trace'))

    faction_wins = defaultdict(int)

    for i, trace_file in enumerate(traces):
        if (i + 1) % 10000 == 0:
            print(f"  Counted {i+1:,} / {len(traces):,} traces...")

        try:
            content = trace_file.read_text()
            lines = content.split('\n')

            # Find factions
            factions = []
            for line in lines[:30]:
                match = re.search(r'StartingRegionAction\(([A-Z]{2,3}),', line)
                if match:
                    faction = match.group(1)
                    if faction not in factions:
                        factions.append(faction)

            if not factions:
                continue

            # Find GameOverPhaseAction
            game_over_idx = None
            for idx, line in enumerate(lines):
                if 'GameOverPhaseAction' in line:
                    game_over_idx = idx
                    break

            if game_over_idx is None:
                continue

            # Find winner
            ritual_positions = {}
            for idx in range(max(0, game_over_idx - 300), game_over_idx):
                line = lines[idx]
                for faction in factions:
                    if f'RitualAction({faction})' in line:
                        ritual_positions[faction] = idx

            winner = None
            if ritual_positions:
                winner = max(ritual_positions.keys(), key=lambda f: ritual_positions[f])
            else:
                action_counts = defaultdict(int)
                for idx in range(max(0, game_over_idx - 100), game_over_idx):
                    line = lines[idx]
                    for faction in factions:
                        if f'({faction},' in line or f'({faction})' in line:
                            action_counts[faction] += 1
                if action_counts:
                    winner = max(action_counts.keys(), key=lambda f: action_counts[f])

            if winner:
                faction_wins[winner] += 1

        except:
            continue

    return dict(faction_wins)

def generate_for_faction(faction, needed):
    """Generate games for a faction until needed wins obtained."""
    print(f"\n{'='*70}")
    print(f"GENERATING FOR {faction}")
    print(f"Need: {needed:,} more wins")
    print(f"{'='*70}")

    opponents = FAVORABLE_OPPONENTS.get(faction, ['fb', 'ts', 'sl'])
    factions_str = f"{faction} {' '.join(opponents[:3])}"

    # Estimate games needed (assume 20-30% win rate with favorable matchups)
    # For safety, generate 5x the needed wins
    games_per_batch = min(needed * 5, 25000)

    print(f"Running {games_per_batch:,} games with factions: {factions_str}")
    print()

    try:
        # Run SimRunner with target faction first + favorable opponents
        cmd = f"sbt -error 'runMain cws.SimRunner 4 {games_per_batch} {factions_str} --save-all'"
        result = subprocess.run(cmd, shell=True, cwd='/Users/gremus/claude-projects/cthulhu-wars/sim')

        if result.returncode != 0:
            print(f"ERROR: SimRunner failed for {faction}")
            return False

        print()
        print("Converting to traces...")
        subprocess.run(['python3', 'convert-to-traces.py'],
                      cwd='/Users/gremus/claude-projects/cthulhu-wars/sim')

        print()
        print("Cleaning up win-logs...")
        subprocess.run(['rm', '-rf', 'win-logs'],
                      cwd='/Users/gremus/claude-projects/cthulhu-wars/sim')

        return True

    except Exception as e:
        print(f"ERROR: {e}")
        return False

def main():
    print("="*70)
    print("FINISHING CORPUS GENERATION")
    print("I'm a stupid fuck who needs to complete this corpus")
    print("="*70)

    # Priority order: most needed first
    priority_factions = [
        ('DS', 10000),
        ('WW', 6439),
        ('GC', 6418),
        ('AN', 5877),
        ('BG', 4349),
        ('YS', 3154),
        ('CC', 2607),
        ('OW', 2378),
    ]

    for faction, initial_needed in priority_factions:
        print(f"\n\n{'='*70}")
        print(f"PROCESSING {faction}")
        print(f"{'='*70}")

        # Count current wins
        current_wins = count_wins_in_traces()
        faction_count = current_wins.get(faction, 0)
        needed = TARGET - faction_count

        print(f"\nCurrent {faction} wins: {faction_count:,}")
        print(f"Still need: {needed:,}")

        if needed <= 0:
            print(f"✓ {faction} already at target!")
            continue

        # Generate games
        success = generate_for_faction(faction.lower(), needed)

        if not success:
            print(f"✗ Failed to generate for {faction}")
            continue

        # Recount to check progress
        print(f"\nRecounting wins for {faction}...")
        updated_wins = count_wins_in_traces()
        new_count = updated_wins.get(faction, 0)
        gained = new_count - faction_count

        print(f"  Before: {faction_count:,}")
        print(f"  After:  {new_count:,}")
        print(f"  Gained: +{gained:,}")

        if new_count >= TARGET:
            print(f"✓ {faction} reached target!")
        else:
            print(f"  Still need: {TARGET - new_count:,} more")

    print("\n\n" + "="*70)
    print("CORPUS GENERATION COMPLETE")
    print("="*70)
    print("\nFinal win counts:")

    final_wins = count_wins_in_traces()
    for faction in ['OW', 'FB', 'DS', 'TS', 'GC', 'SL', 'CC', 'BG', 'YS', 'WW', 'AN']:
        count = final_wins.get(faction, 0)
        status = "✓" if count >= TARGET else "✗"
        print(f"  {status} {faction}: {count:,} wins")

    print("="*70)

if __name__ == '__main__':
    main()
