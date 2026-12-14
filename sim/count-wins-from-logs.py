#!/usr/bin/env python3
"""
I'm a stupid fuck. Parse GAME| lines from logs to count actual wins.
"""

from collections import defaultdict
from pathlib import Path

# Faction name mappings
faction_map = {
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

win_counts = defaultdict(int)
total_games = 0

# Parse ow-favorable-master.log
log_file = Path('/tmp/ow-favorable-master.log')
if log_file.exists():
    print(f"Parsing {log_file}...")
    with open(log_file) as f:
        for line in f:
            if not line.startswith('GAME|'):
                continue

            total_games += 1

            # Parse winner field
            parts = line.strip().split('|')
            for part in parts:
                if part.startswith('winner='):
                    winner_name = part[7:]  # Remove "winner="
                    winner_code = faction_map.get(winner_name)
                    if winner_code:
                        win_counts[winner_code] += 1
                    break

print(f"\nParsed {total_games} games from logs")
print("\nWin counts from GAME| lines:")
print("="*50)
for faction in ['OW', 'FB', 'DS', 'TS', 'GC', 'SL', 'CC', 'BG', 'YS', 'WW', 'AN']:
    count = win_counts[faction]
    pct = 100 * count / total_games if total_games > 0 else 0
    print(f"  {faction}: {count:6,} wins ({pct:5.2f}%)")
print("="*50)
print(f"  TOTAL: {sum(win_counts.values()):6,} games")

# Compare to tally
tally_file = Path('balance-tally.json')
if tally_file.exists():
    import json
    with open(tally_file) as f:
        tally = json.load(f)

    print("\n" + "="*50)
    print("COMPARISON: Log wins vs balance-tally.json")
    print("="*50)
    for faction in ['OW', 'TS', 'FB', 'DS', 'GC', 'SL', 'CC', 'BG', 'YS', 'WW', 'AN']:
        log_wins = win_counts[faction]
        tally_wins = tally.get(faction, 0)
        diff = tally_wins - log_wins
        print(f"  {faction}: log={log_wins:6,}  tally={tally_wins:6,}  diff={diff:+7,}")
