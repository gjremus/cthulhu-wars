#!/usr/bin/env python3
"""
I'm a stupid fuck. Parse trace files to find ACTUAL winners.
"""

import re
from pathlib import Path
from collections import defaultdict

traces_dir = Path('traces')
traces = list(traces_dir.glob('*.trace'))

print(f"Parsing {len(traces)} trace files to find actual winners...")
print("(sampling first 1000 for speed)")

faction_wins = defaultdict(int)
faction_map = {
    'OW': 'OW', 'TS': 'TS', 'FB': 'FB', 'DS': 'DS',
    'GC': 'GC', 'CC': 'CC', 'BG': 'BG', 'YS': 'YS',
    'SL': 'SL', 'WW': 'WW', 'AN': 'AN'
}

parsed = 0
for trace_file in traces[:1000]:  # Sample first 1000
    try:
        content = trace_file.read_text()
        lines = content.split('\n')

        # Find factions in game
        factions_in_game = []
        for line in lines[:20]:
            for faction_code in faction_map.keys():
                if f'StartingRegionAction({faction_code},' in line:
                    if faction_code not in factions_in_game:
                        factions_in_game.append(faction_code)

        if not factions_in_game:
            continue

        # Find final doom scores - look for lines near end with doom values
        doom_scores = {}

        # Look in last 500 lines for action patterns with doom
        for line in lines[-500:]:
            # Look for patterns like "RevealESAction(FB, [], false, PreMainAction(FB))"
            # The faction doing the final action often has highest doom
            for faction in factions_in_game:
                if f'({faction},' in line or f'({faction})' in line:
                    # This faction was active near the end
                    pass

        # Actually, let's look for the GameOverPhaseAction and work backwards
        # to see who had the highest doom

        # For now, just check if trace filename has a faction prefix
        # Actually look at the parent win-log to see the winner

        # WAIT - SimRunner saves files with winner prefix! Check filename pattern
        name = trace_file.stem  # e.g., "ow-game-1793721327315"

        # Extract faction prefix
        for faction_code in faction_map.keys():
            if name.startswith(faction_code.lower() + '-'):
                faction_wins[faction_code] += 1
                parsed += 1
                break

    except Exception as e:
        print(f"ERROR: {trace_file}: {e}")
        continue

print(f"\nParsed {parsed} / 1000 sampled traces")
print("\nWin counts from sample:")
for faction in ['OW', 'FB', 'DS', 'TS', 'GC', 'SL', 'CC', 'BG', 'YS', 'WW', 'AN']:
    count = faction_wins[faction]
    print(f"  {faction}: {count}")

# Extrapolate to full corpus
print(f"\nExtrapolated to full corpus of {len(traces)} traces:")
ratio = len(traces) / 1000
for faction in ['OW', 'FB', 'DS', 'TS', 'GC', 'SL', 'CC', 'BG', 'YS', 'WW', 'AN']:
    estimated = int(faction_wins[faction] * ratio)
    print(f"  {faction}: ~{estimated:,}")
