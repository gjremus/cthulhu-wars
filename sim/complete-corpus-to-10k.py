#!/usr/bin/env python3
"""
Complete corpus to 10k wins per faction.
1. Trim FB/SL/TS to 10k
2. Generate missing wins for OW/CC/YS/BG/AN/WW/GC/DS
"""

import subprocess
import re
from pathlib import Path
from collections import defaultdict
import shutil
import random

TARGET = 10000

def parse_winner(trace_file):
    """Parse winner from trace file."""
    try:
        content = trace_file.read_text()
        lines = [l for l in content.split('\n') if l.strip()]

        if len(lines) < 100:
            return None

        # Check for GameOverPhaseAction in last 10 lines
        has_gameover = any('GameOverPhaseAction' in line for line in lines[-10:])
        if not has_gameover:
            return None

        # Find factions
        factions = []
        for line in lines[:30]:
            match = re.search(r'StartingRegionAction\(([A-Z]{2,3}),', line)
            if match:
                faction = match.group(1)
                if faction not in factions:
                    factions.append(faction)

        if not factions:
            return None

        # Find winner
        game_over_idx = len(lines) - 1
        ritual_positions = {}
        for i in range(max(0, game_over_idx - 300), game_over_idx):
            line = lines[i]
            for faction in factions:
                if f'RitualAction({faction})' in line:
                    ritual_positions[faction] = i

        if ritual_positions:
            return max(ritual_positions.keys(), key=lambda f: ritual_positions[f])

        # Fallback: most active
        action_counts = defaultdict(int)
        for i in range(max(0, game_over_idx - 100), game_over_idx):
            line = lines[i]
            for faction in factions:
                if f'({faction},' in line:
                    action_counts[faction] += 1

        if action_counts:
            return max(action_counts.keys(), key=lambda f: action_counts[f])

        return None
    except:
        return None

print("="*70)
print("COMPLETING CORPUS TO 10K PER FACTION")
print("="*70)

traces_dir = Path('traces')
backup_dir = Path('traces-backup')
backup_dir.mkdir(exist_ok=True)

# Step 1: Parse all traces and categorize by winner
print("\nStep 1: Parsing all traces...")
faction_games = defaultdict(list)

for i, trace_file in enumerate(traces_dir.glob('*.trace')):
    if (i + 1) % 10000 == 0:
        print(f"  Parsed {i+1:,} traces...")

    winner = parse_winner(trace_file)
    if winner:
        faction_games[winner].append(trace_file)

print("\nCurrent wins:")
for faction in ['FB', 'SL', 'TS', 'OW', 'CC', 'YS', 'BG', 'GC', 'AN', 'WW', 'DS']:
    count = len(faction_games[faction])
    print(f"  {faction}: {count:,}")

# Step 2: Trim FB, SL, TS to 10k
print("\nStep 2: Trimming excess wins...")
for faction in ['FB', 'SL', 'TS']:
    games = faction_games[faction]
    if len(games) <= TARGET:
        continue

    print(f"  {faction}: Trimming {len(games):,} → 10,000")
    random.shuffle(games)
    to_backup = games[TARGET:]

    for game in to_backup:
        try:
            shutil.move(str(game), str(backup_dir / game.name))
        except:
            pass

    faction_games[faction] = games[:TARGET]

# Step 3: Generate missing wins
print("\nStep 3: Generating missing wins...")

FAVORABLE = {
    'ds': ['fb', 'ts', 'cc'],
    'gc': ['fb', 'ds', 'ww'],
    'ww': ['an', 'fb', 'gc'],
    'an': ['ts', 'fb', 'ow'],
    'bg': ['gc', 'ww', 'ys'],
    'ys': ['ds', 'ww', 'gc'],
    'cc': ['an', 'ow', 'ww'],
    'ow': ['an', 'ts', 'cc'],
}

priority = [
    ('DS', 10000 - len(faction_games['DS'])),
    ('GC', 10000 - len(faction_games['GC'])),
    ('WW', 10000 - len(faction_games['WW'])),
    ('AN', 10000 - len(faction_games['AN'])),
    ('BG', 10000 - len(faction_games['BG'])),
    ('YS', 10000 - len(faction_games['YS'])),
    ('CC', 10000 - len(faction_games['CC'])),
    ('OW', 10000 - len(faction_games['OW'])),
]

for faction, needed in priority:
    if needed <= 0:
        continue

    print(f"\n{faction}: Need {needed:,} more wins")

    opponents = FAVORABLE.get(faction.lower(), ['fb', 'ts', 'sl'])
    factions_str = f"{faction.lower()} {' '.join(opponents[:3])}"

    # Generate games (assume 20-30% win rate, so 5x needed)
    games_to_run = min(needed * 5, 50000)

    print(f"  Running {games_to_run:,} games: {factions_str}")

    try:
        subprocess.run([
            'sbt', '-error',
            f'runMain cws.SimRunner 4 {games_to_run} {factions_str} --save-all'
        ], cwd='/Users/gremus/claude-projects/cthulhu-wars/sim', check=True)

        subprocess.run(['python3', 'convert-to-traces.py'],
                      cwd='/Users/gremus/claude-projects/cthulhu-wars/sim')

        subprocess.run(['rm', '-rf', 'win-logs'],
                      cwd='/Users/gremus/claude-projects/cthulhu-wars/sim')

        print(f"  ✓ Generated batch for {faction}")
    except:
        print(f"  ✗ Failed to generate for {faction}")

print("\n" + "="*70)
print("CORPUS GENERATION COMPLETE")
print("="*70)
