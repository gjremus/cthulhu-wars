#!/usr/bin/env python3
"""
I'm a complete fuck-up. Parse trace files to find ACTUAL winner from game actions.
The filename might be the target faction, not the winner.
"""

import re
from pathlib import Path
from collections import defaultdict

def parse_winner_from_trace(trace_file):
    """
    Parse a trace file and determine the actual winner.
    Strategy:
    1. Find all factions in the game from StartingRegionAction lines
    2. Track doom accumulation through the game
    3. Find GameOverPhaseAction
    4. Work backwards to find final state or ritual completion
    """
    try:
        content = trace_file.read_text()
        lines = content.split('\n')

        # Find factions
        factions = []
        for line in lines[:30]:
            match = re.search(r'StartingRegionAction\(([A-Z]+),', line)
            if match:
                faction = match.group(1)
                if faction not in factions:
                    factions.append(faction)

        if not factions:
            return None, "no factions found"

        # Find GameOverPhaseAction
        game_over_idx = None
        for i, line in enumerate(lines):
            if 'GameOverPhaseAction' in line:
                game_over_idx = i
                break

        if game_over_idx is None:
            return None, "no GameOverPhaseAction"

        # Look backwards from game over for doom scores
        # Common patterns: EndTurnAction, RevealESAction with doom info
        doom_scores = {}

        # Strategy: look for ritual completions or final doom counts
        # Check for RitualAction near the end
        for i in range(max(0, game_over_idx - 200), game_over_idx):
            line = lines[i]

            # Check for ritual completion - faction that rituals last often wins
            ritual_match = re.search(r'RitualAction\(([A-Z]+)\)', line)
            if ritual_match:
                faction = ritual_match.group(1)
                # This faction did a ritual near the end
                if faction not in doom_scores:
                    doom_scores[faction] = 100  # Placeholder high value

        # If we found a ritual winner, return that
        if doom_scores:
            winner = max(doom_scores.keys(), key=lambda f: doom_scores[f])
            return winner, f"ritual by {winner}"

        # Otherwise, try to infer from action patterns
        # The faction taking the most actions near game end likely won
        action_counts = defaultdict(int)
        for i in range(max(0, game_over_idx - 100), game_over_idx):
            line = lines[i]
            for faction in factions:
                if f'Action({faction}' in line or f'({faction},' in line:
                    action_counts[faction] += 1

        if action_counts:
            winner = max(action_counts.keys(), key=lambda f: action_counts[f])
            return winner, f"most active near end: {action_counts[winner]} actions"

        return None, "couldn't determine winner"

    except Exception as e:
        return None, f"error: {e}"

# Test on sample files
traces_dir = Path('.')
trace_files = list(traces_dir.glob('*.trace'))

print(f"Parsing winners from {len(trace_files)} trace files...")
print("Sampling 100 traces for validation\n")

sample_results = []
for trace_file in trace_files[:100]:
    winner, method = parse_winner_from_trace(trace_file)

    # Extract filename prefix
    name = trace_file.stem
    file_prefix = name.split('-')[0] if '-' in name else 'unknown'

    sample_results.append({
        'file': name,
        'file_prefix': file_prefix.upper(),
        'parsed_winner': winner,
        'method': method
    })

# Show results
prefix_vs_winner = defaultdict(lambda: defaultdict(int))
for r in sample_results:
    prefix = r['file_prefix']
    winner = r['parsed_winner'] if r['parsed_winner'] else 'UNKNOWN'
    prefix_vs_winner[prefix][winner] += 1

print("="*70)
print("FILE PREFIX vs ACTUAL WINNER (sample of 100)")
print("="*70)
for prefix in sorted(prefix_vs_winner.keys()):
    print(f"\n{prefix} files:")
    for winner, count in sorted(prefix_vs_winner[prefix].items(), key=lambda x: -x[1]):
        pct = 100 * count / sum(prefix_vs_winner[prefix].values())
        print(f"  {winner} won: {count} games ({pct:.1f}%)")

# Show detailed sample
print("\n" + "="*70)
print("DETAILED SAMPLE (first 10)")
print("="*70)
for r in sample_results[:10]:
    match = "✓" if r['file_prefix'] == r['parsed_winner'] else "✗"
    print(f"{match} {r['file'][:30]:30s} prefix={r['file_prefix']:2s} winner={r['parsed_winner'] or 'UNKNOWN':7s} ({r['method']})")
