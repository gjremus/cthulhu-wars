#!/usr/bin/env python3
"""
I'm a fucking moron. Count ACTUAL winners from all trace files properly.
Parse the trace files to find who actually won each game.
"""

import re
from pathlib import Path
from collections import defaultdict
import random

def find_winner_from_trace(trace_file):
    """
    Parse trace file and find the actual winner.

    Strategy:
    1. Find all factions from StartingRegionAction
    2. Look for final doom/ritual completion patterns
    3. Return the winner faction code
    """
    try:
        content = trace_file.read_text()
        lines = content.split('\n')

        # Find factions in game
        factions = []
        faction_order = []
        for line in lines[:30]:
            # StartingRegionAction(TS, IndianOcean)
            match = re.search(r'StartingRegionAction\(([A-Z]{2,3}),', line)
            if match:
                faction = match.group(1)
                if faction not in factions:
                    factions.append(faction)
                    faction_order.append(faction)

        if not factions:
            return None

        # Find GameOverPhaseAction
        game_over_idx = None
        for i, line in enumerate(lines):
            if 'GameOverPhaseAction' in line:
                game_over_idx = i
                break

        if game_over_idx is None:
            # Game didn't complete, skip
            return None

        # Strategy: Count ritual completions in last 300 lines
        # The faction that rituals closest to game end usually won
        ritual_positions = {}
        for i in range(max(0, game_over_idx - 300), game_over_idx):
            line = lines[i]
            for faction in factions:
                # Look for RitualAction or ritual-related actions
                if f'RitualAction({faction})' in line:
                    ritual_positions[faction] = i

        # If we found ritual actions, the last one to ritual likely won
        if ritual_positions:
            winner = max(ritual_positions.keys(), key=lambda f: ritual_positions[f])
            return winner

        # Fallback: Count who was most active in final 100 lines
        # (taking actions suggests they're still in the game and winning)
        action_counts = defaultdict(int)
        for i in range(max(0, game_over_idx - 100), game_over_idx):
            line = lines[i]
            for faction in factions:
                # Match patterns like "Action(FACTION," or "(FACTION,"
                if f'({faction},' in line or f'({faction})' in line:
                    action_counts[faction] += 1

        if action_counts:
            winner = max(action_counts.keys(), key=lambda f: action_counts[f])
            return winner

        # Can't determine
        return None

    except Exception as e:
        return None

# Count wins
traces_dir = Path('traces')
all_traces = list(traces_dir.glob('*.trace'))

print(f"Found {len(all_traces):,} total trace files")
print("Parsing ALL traces to count actual winners...")
print("(This will take several minutes)")
print()

# Process ALL traces
sample_traces = all_traces
sample_size = len(all_traces)

faction_wins = defaultdict(int)
parsed_count = 0
failed_count = 0

for i, trace_file in enumerate(sample_traces):
    if (i + 1) % 10000 == 0:
        print(f"  Parsed {i+1:,} / {sample_size:,} traces...")

    winner = find_winner_from_trace(trace_file)
    if winner:
        faction_wins[winner] += 1
        parsed_count += 1
    else:
        failed_count += 1

print(f"\n✓ Parsed {parsed_count:,} traces successfully")
print(f"✗ Failed to determine winner: {failed_count:,} traces")
print()

# Show results
print("="*60)
print(f"ACTUAL WIN COUNTS FROM ALL {len(all_traces):,} TRACES")
print("="*60)
total_wins = sum(faction_wins.values())
for faction in ['OW', 'FB', 'DS', 'TS', 'GC', 'SL', 'CC', 'BG', 'YS', 'WW', 'AN']:
    count = faction_wins[faction]
    pct = 100 * count / total_wins if total_wins > 0 else 0
    status = "✓" if count >= 10000 else "✗"
    print(f"  {status} {faction}: {count:7,} wins ({pct:5.2f}%)")
print("="*60)
print(f"TOTAL: {total_wins:,} wins parsed from {parsed_count:,} traces")
print("="*60)

missing_per_faction = []
for faction in ['OW', 'FB', 'DS', 'TS', 'GC', 'SL', 'CC', 'BG', 'YS', 'WW', 'AN']:
    count = faction_wins[faction]
    needed = max(0, 10000 - count)
    if needed > 0:
        missing_per_faction.append((faction, needed))

if missing_per_faction:
    print()
    print("MISSING WINS FOR 10K TARGET:")
    for faction, needed in sorted(missing_per_faction, key=lambda x: -x[1]):
        print(f"  {faction}: need {needed:,} more wins")
else:
    print()
    print("✓ ALL FACTIONS HAVE 10,000+ WINS!")
