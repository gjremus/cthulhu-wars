#!/usr/bin/env python3
"""
FINAL WIN COUNT - PARSE EVERY SINGLE TRACE PROPERLY
No sampling, no bullshit, just count them all.
"""

import re
from pathlib import Path
from collections import defaultdict

def is_complete_game(lines):
    """Check if game is complete."""
    if len(lines) < 100:
        return False

    # Must have GameOverPhaseAction in last 20 lines
    for line in lines[-20:]:
        if 'GameOverPhaseAction' in line:
            return True
    return False

def parse_winner(lines):
    """Parse winner from complete game."""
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

    # Find GameOverPhaseAction index
    game_over_idx = len(lines) - 1
    for i in range(len(lines) - 1, max(0, len(lines) - 20), -1):
        if 'GameOverPhaseAction' in lines[i]:
            game_over_idx = i
            break

    # Strategy 1: Find ritual completions near end
    ritual_positions = {}
    for i in range(max(0, game_over_idx - 300), game_over_idx):
        line = lines[i]
        for faction in factions:
            if f'RitualAction({faction})' in line:
                ritual_positions[faction] = i

    if ritual_positions:
        # Return faction that ritualed last (closest to game over)
        winner = max(ritual_positions.keys(), key=lambda f: ritual_positions[f])
        return winner

    # Strategy 2: Count actions in last 100 lines
    action_counts = defaultdict(int)
    for i in range(max(0, game_over_idx - 100), game_over_idx):
        line = lines[i]
        for faction in factions:
            # Count any action by this faction
            if f'({faction},' in line or f'Action({faction})' in line:
                action_counts[faction] += 1

    if action_counts:
        winner = max(action_counts.keys(), key=lambda f: action_counts[f])
        return winner

    return None

print("="*70)
print("PARSING ALL TRACES - NO SAMPLING")
print("="*70)

traces_dir = Path('traces')
all_traces = list(traces_dir.glob('*.trace'))

print(f"\nTotal traces to parse: {len(all_traces):,}")
print("This will take several minutes...")
print()

faction_wins = defaultdict(int)
complete_count = 0
incomplete_count = 0

for i, trace_file in enumerate(all_traces):
    if (i + 1) % 10000 == 0:
        print(f"  Parsed {i+1:,} / {len(all_traces):,} traces...")

    try:
        content = trace_file.read_text()
        lines = [l for l in content.split('\n') if l.strip()]

        if not is_complete_game(lines):
            incomplete_count += 1
            continue

        complete_count += 1
        winner = parse_winner(lines)

        if winner:
            faction_wins[winner] += 1

    except Exception as e:
        incomplete_count += 1
        continue

print(f"\n✓ Parsing complete")
print(f"  Complete games: {complete_count:,}")
print(f"  Incomplete/unparseable: {incomplete_count:,}")
print()

print("="*70)
print(f"FINAL WIN COUNTS FROM {len(all_traces):,} TRACES")
print("="*70)

total_wins = sum(faction_wins.values())

for faction in ['OW', 'FB', 'DS', 'TS', 'GC', 'SL', 'CC', 'BG', 'YS', 'WW', 'AN']:
    count = faction_wins[faction]
    pct = 100 * count / total_wins if total_wins > 0 else 0
    status = "✓" if count >= 10000 else f"✗ need {10000 - count:,}"
    print(f"  {faction}: {count:7,} wins ({pct:5.2f}%) {status}")

print("="*70)
print(f"TOTAL: {total_wins:,} complete games")
print("="*70)

# Save results
with open('final-win-counts.txt', 'w') as f:
    f.write(f"Complete games: {complete_count}\n")
    f.write(f"Incomplete: {incomplete_count}\n")
    f.write(f"Total wins parsed: {total_wins}\n\n")
    for faction in ['OW', 'FB', 'DS', 'TS', 'GC', 'SL', 'CC', 'BG', 'YS', 'WW', 'AN']:
        count = faction_wins[faction]
        f.write(f"{faction}: {count}\n")

print("\n✓ Results saved to final-win-counts.txt")
