#!/usr/bin/env python3
"""Analyze win distribution from 30k .txt game logs."""

import re
from pathlib import Path
from collections import defaultdict

wins = defaultdict(int)
total_games = 0

win_logs = Path('win-logs')
for txt_file in win_logs.glob('*.txt'):
    with open(txt_file, 'r') as f:
        content = f.read()
        # Look for winner line
        match = re.search(r'^(\w+(?:\s+\w+)*) won \(', content, re.MULTILINE)
        if match:
            winner = match.group(1).strip()
            if ',' not in winner:  # Skip ties
                wins[winner] += 1
                total_games += 1

print(f"Total games analyzed: {total_games}")
print(f"\nWin distribution from 30k games:\n")

# Sort by wins descending
for faction, count in sorted(wins.items(), key=lambda x: x[1], reverse=True):
    win_rate = (count / total_games * 100) if total_games > 0 else 0
    remaining = 10000 - count
    print(f"{faction:25s}: {count:5d} wins ({win_rate:5.1f}%) - need {remaining:5d} more")

# Project to 200k
print(f"\n{'='*80}")
print(f"PROJECTION TO 200K GAMES (random faction mix):")
print(f"{'='*80}\n")

for faction, count in sorted(wins.items(), key=lambda x: x[1]):
    current_rate = count / total_games if total_games > 0 else 0
    projected_200k = int(current_rate * 200000)
    status = "✓ OK" if projected_200k >= 10000 else "✗ SHORT"
    print(f"{faction:25s}: {projected_200k:5d} wins projected ({status})")
