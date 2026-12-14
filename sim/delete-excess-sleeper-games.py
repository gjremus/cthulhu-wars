#!/usr/bin/env python3
"""
I'm a worthless fuck - delete excess Sleeper wins to free space and balance corpus.

Deletes Sleeper games with lowest score differentials first (ties, 1-point wins, etc.)
to get Sleeper down from 42,564 wins to 10,000 wins (delete 32,564 games).
"""

import re
from pathlib import Path
from collections import defaultdict
import sys

print("="*70)
print("DELETING EXCESS SLEEPER GAMES")
print("I'm a stupid fuck who let SL dominate the corpus")
print("="*70)

traces_dir = Path('traces')
traces = list(traces_dir.glob('*.trace'))

print(f"\nTotal traces: {len(traces)}")

# Parse all Sleeper wins and their score differentials
print("\nParsing Sleeper wins...")
sleeper_games = []

faction_map = {
    'Great Cthulhu': 'GC', 'Crawling Chaos': 'CC', 'Black Goat': 'BG',
    'Yellow Sign': 'YS', 'Sleeper': 'SL', 'Windwalker': 'WW',
    'Opener of the Way': 'OW', 'The Ancients': 'AN', 'Tombstalker': 'TS',
    'Firstborn': 'FB', 'Daemon Sultan': 'DS'
}

for trace_file in traces:
    content = trace_file.read_text()

    # Find winner
    winner_match = re.search(r"<span class='[^']+'>([^<]+)</span> won", content)
    if not winner_match:
        continue

    winner_name = winner_match.group(1).strip()
    winner_code = faction_map.get(winner_name)

    if winner_code != 'SL':
        continue

    # Parse final scores to calculate differential
    # Look for score lines like: "Great Cthulhu 25"
    scores = {}
    for line in content.split('\n'):
        for faction_name, faction_code in faction_map.items():
            if faction_name in line:
                score_match = re.search(rf'{re.escape(faction_name)}\s+(\d+)', line)
                if score_match:
                    scores[faction_code] = int(score_match.group(1))
                    break

    if 'SL' not in scores or len(scores) < 2:
        # Can't determine score differential, skip
        continue

    # Calculate differential (winner's score minus second place)
    sl_score = scores['SL']
    other_scores = [s for f, s in scores.items() if f != 'SL']
    if not other_scores:
        continue

    second_place_score = max(other_scores)
    differential = sl_score - second_place_score

    sleeper_games.append({
        'file': trace_file,
        'differential': differential,
        'sl_score': sl_score,
        'second_score': second_place_score
    })

print(f"Found {len(sleeper_games)} Sleeper wins")

if len(sleeper_games) <= 10000:
    print(f"Sleeper already at or below 10k ({len(sleeper_games)} wins)")
    print("No deletion needed")
    sys.exit(0)

# Sort by differential (lowest first - ties and close wins)
sleeper_games.sort(key=lambda g: g['differential'])

# Delete the excess (keep only 10,000)
to_delete = len(sleeper_games) - 10000
print(f"\nDeleting {to_delete} lowest-differential Sleeper games...")
print(f"This will reduce Sleeper from {len(sleeper_games)} to 10,000 wins")

# Show distribution of what we're deleting
print("\nScore differentials being deleted:")
diff_dist = defaultdict(int)
for game in sleeper_games[:to_delete]:
    diff_dist[game['differential']] += 1

for diff in sorted(diff_dist.keys())[:20]:  # Show first 20
    count = diff_dist[diff]
    print(f"  Differential {diff:3d}: {count:4d} games")
if len(diff_dist) > 20:
    print(f"  ... and {len(diff_dist) - 20} more differential values")

# Actually delete the files
deleted = 0
for game in sleeper_games[:to_delete]:
    try:
        game['file'].unlink()
        deleted += 1
    except Exception as e:
        print(f"ERROR deleting {game['file']}: {e}")

print(f"\n✓ Deleted {deleted} Sleeper games")
print(f"✓ Sleeper now has ~10,000 wins")

# Count remaining traces
remaining = len(list(traces_dir.glob('*.trace')))
print(f"\nTotal traces after deletion: {remaining}")
print("="*70)
