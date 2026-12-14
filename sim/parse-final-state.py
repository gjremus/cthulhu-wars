#!/usr/bin/env python3
"""
Parse final game state from traces to find winner by doom/spellbooks.
Winner = faction with 30+ doom OR 6 spellbooks OR who ritualed last.
"""

import re
from pathlib import Path
from collections import defaultdict

def parse_final_state(lines):
    """
    Parse final game state from trace.
    Returns: (winner, doom_dict, sb_dict, method)
    """
    if len(lines) < 100:
        return None, {}, {}, "too_short"

    # Must have GameOverPhaseAction
    game_over_idx = None
    for i in range(len(lines) - 1, max(0, len(lines) - 20), -1):
        if 'GameOverPhaseAction' in lines[i]:
            game_over_idx = i
            break

    if game_over_idx is None:
        return None, {}, {}, "no_gameover"

    # Find factions
    factions = []
    for line in lines[:30]:
        match = re.search(r'StartingRegionAction\(([A-Z]{2,3}),', line)
        if match:
            faction = match.group(1)
            if faction not in factions:
                factions.append(faction)

    if not factions:
        return None, {}, {}, "no_factions"

    # Parse doom accumulation throughout game
    doom_counts = {f: 0 for f in factions}
    sb_counts = {f: 0 for f in factions}

    # Track doom actions
    for line in lines:
        # DoomAction increases doom by 1
        for faction in factions:
            if f'DoomAction({faction})' in line:
                doom_counts[faction] += 1

        # RitualAction gives doom (amount in the action)
        for faction in factions:
            match = re.search(rf'RitualAction\({faction}, (\d+),', line)
            if match:
                doom_counts[faction] += int(match.group(1))

        # SpellbookAction
        for faction in factions:
            if f'SpellbookAction({faction},' in line:
                sb_counts[faction] += 1

    # Determine winner
    # Rule 1: 30+ doom wins
    high_doom_factions = [f for f in factions if doom_counts[f] >= 30]
    if len(high_doom_factions) == 1:
        return high_doom_factions[0], doom_counts, sb_counts, "30_doom"
    elif len(high_doom_factions) > 1:
        # Multiple at 30+, highest wins
        winner = max(high_doom_factions, key=lambda f: doom_counts[f])
        return winner, doom_counts, sb_counts, "highest_doom"

    # Rule 2: 6 spellbooks wins
    six_sb_factions = [f for f in factions if sb_counts[f] >= 6]
    if len(six_sb_factions) == 1:
        return six_sb_factions[0], doom_counts, sb_counts, "6_spellbooks"
    elif len(six_sb_factions) > 1:
        # Multiple at 6 SB, highest doom wins
        winner = max(six_sb_factions, key=lambda f: doom_counts[f])
        return winner, doom_counts, sb_counts, "6_sb_tiebreak"

    # Rule 3: Highest doom wins
    if doom_counts:
        max_doom = max(doom_counts.values())
        winners = [f for f in factions if doom_counts[f] == max_doom]
        if len(winners) == 1:
            return winners[0], doom_counts, sb_counts, "highest_doom"
        else:
            # Tied doom, use spellbooks as tiebreaker
            winner = max(winners, key=lambda f: sb_counts[f])
            return winner, doom_counts, sb_counts, "doom_tie_sb_break"

    return None, doom_counts, sb_counts, "no_winner_found"

print("="*70)
print("PARSING ALL TRACES FOR FINAL DOOM/SPELLBOOK STATE")
print("="*70)

traces_dir = Path('traces')
all_traces = list(traces_dir.glob('*.trace'))

print(f"\nTotal traces: {len(all_traces):,}")
print("Parsing...\n")

faction_wins = defaultdict(int)
complete_count = 0
incomplete_count = 0
methods = defaultdict(int)

for i, trace_file in enumerate(all_traces):
    if (i + 1) % 10000 == 0:
        print(f"  Parsed {i+1:,} / {len(all_traces):,} traces...")

    try:
        content = trace_file.read_text()
        lines = [l for l in content.split('\n') if l.strip()]

        winner, doom, sb, method = parse_final_state(lines)

        if winner:
            faction_wins[winner] += 1
            complete_count += 1
            methods[method] += 1
        else:
            incomplete_count += 1

    except Exception as e:
        incomplete_count += 1
        continue

print(f"\n✓ Complete")
print(f"  Complete games: {complete_count:,}")
print(f"  Incomplete: {incomplete_count:,}")
print()

print("="*70)
print(f"FINAL WIN COUNTS ({len(all_traces):,} traces)")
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

print("\nWin conditions used:")
for method, count in sorted(methods.items(), key=lambda x: -x[1]):
    pct = 100 * count / total_wins if total_wins > 0 else 0
    print(f"  {method}: {count:,} ({pct:.1f}%)")

# Save results
with open('final-win-counts.txt', 'w') as f:
    f.write(f"Total traces parsed: {len(all_traces)}\n")
    f.write(f"Complete games: {complete_count}\n")
    f.write(f"Incomplete: {incomplete_count}\n\n")
    for faction in ['OW', 'FB', 'DS', 'TS', 'GC', 'SL', 'CC', 'BG', 'YS', 'WW', 'AN']:
        count = faction_wins[faction]
        f.write(f"{faction}: {count}\n")

print("\n✓ Results saved to final-win-counts.txt")
