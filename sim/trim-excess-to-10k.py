#!/usr/bin/env python3
"""
I'm a stupid fuck. Trim TS, FB, SL to exactly 10k wins by doom differential.
Keep highest differentials (best wins), move rest to backup.
"""

import re
from pathlib import Path
from collections import defaultdict
import shutil

def parse_winner_and_doom(trace_file):
    """Parse winner and calculate doom differential."""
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
            return None, 0

        # Find GameOverPhaseAction
        game_over_idx = None
        for i, line in enumerate(lines):
            if 'GameOverPhaseAction' in line:
                game_over_idx = i
                break

        if game_over_idx is None:
            return None, 0

        # Find winner
        ritual_positions = {}
        for i in range(max(0, game_over_idx - 300), game_over_idx):
            line = lines[i]
            for faction in factions:
                if f'RitualAction({faction})' in line:
                    ritual_positions[faction] = i

        winner = None
        if ritual_positions:
            winner = max(ritual_positions.keys(), key=lambda f: ritual_positions[f])
        else:
            action_counts = defaultdict(int)
            for i in range(max(0, game_over_idx - 100), game_over_idx):
                line = lines[i]
                for faction in factions:
                    if f'({faction},' in line or f'({faction})' in line:
                        action_counts[faction] += 1
            if action_counts:
                winner = max(action_counts.keys(), key=lambda f: action_counts[f])

        if not winner:
            return None, 0

        # Parse doom scores for differential calculation
        # Look for EndTurnAction lines near game over which often have doom context
        doom_scores = {}

        # Search backwards from game over to find final doom values
        # Look for patterns in last 50 lines before game over
        for i in range(max(0, game_over_idx - 50), game_over_idx):
            line = lines[i]
            # Try to extract doom values from various action patterns
            for faction in factions:
                if faction not in doom_scores:
                    # Pattern: "doom=XX" or "doom:XX" near faction name
                    if faction in line or f'({faction}' in line:
                        doom_match = re.search(r'doom[=:]\s*(\d+)', line, re.IGNORECASE)
                        if doom_match:
                            doom_scores[faction] = int(doom_match.group(1))

        # If still missing doom scores, try parsing from game state dumps
        if len(doom_scores) < len(factions):
            # Look for patterns like "FB doom 25" or "Firstborn: 25 doom"
            for i in range(max(0, game_over_idx - 100), game_over_idx):
                line = lines[i]
                for faction in factions:
                    if faction not in doom_scores:
                        # Try various doom patterns
                        patterns = [
                            rf'{faction}\s+doom\s+(\d+)',
                            rf'{faction}.*?(\d+)\s+doom',
                            rf'doom.*?{faction}.*?(\d+)',
                        ]
                        for pattern in patterns:
                            match = re.search(pattern, line, re.IGNORECASE)
                            if match:
                                doom_scores[faction] = int(match.group(1))
                                break

        # Calculate differential
        if winner in doom_scores and len(doom_scores) >= 2:
            winner_doom = doom_scores[winner]
            other_dooms = [d for f, d in doom_scores.items() if f != winner]
            if other_dooms:
                second_place = max(other_dooms)
                differential = winner_doom - second_place
                return winner, differential

        # Default differential if we can't parse doom
        return winner, 0

    except Exception:
        return None, 0


print("="*70)
print("TRIMMING TS, FB, SL TO EXACTLY 10K WINS")
print("I'm a stupid fuck who needs to select the best games")
print("="*70)

traces_dir = Path('traces')
backup_dir = Path('traces-backup')
backup_dir.mkdir(exist_ok=True)

all_traces = list(traces_dir.glob('*.trace'))
print(f"\nTotal traces: {len(all_traces):,}")

# Parse all traces
print("\nParsing all traces to find winners and doom differentials...")

faction_games = defaultdict(list)

for i, trace_file in enumerate(all_traces):
    if (i + 1) % 10000 == 0:
        print(f"  Parsed {i+1:,} / {len(all_traces):,} traces...")

    winner, differential = parse_winner_and_doom(trace_file)

    if winner:
        faction_games[winner].append({
            'file': trace_file,
            'differential': differential
        })

print(f"\n✓ Parsed all traces")

# Show counts
print("\nWins per faction:")
for faction in ['TS', 'FB', 'SL']:
    count = len(faction_games[faction])
    to_remove = max(0, count - 10000)
    print(f"  {faction}: {count:,} wins (will remove {to_remove:,})")

# Trim each faction
factions_to_trim = ['TS', 'FB', 'SL']
total_moved = 0

for faction in factions_to_trim:
    games = faction_games[faction]
    if len(games) <= 10000:
        continue

    print(f"\n{faction}: Trimming {len(games):,} → 10,000")

    # Sort by differential (highest first = best wins)
    games.sort(key=lambda g: g['differential'], reverse=True)

    # Keep top 10k, move rest to backup
    to_keep = games[:10000]
    to_backup = games[10000:]

    print(f"  Moving {len(to_backup):,} lowest-differential games to backup...")
    for i, game in enumerate(to_backup):
        if (i + 1) % 1000 == 0:
            print(f"    Moved {i+1:,} / {len(to_backup):,}...")
        try:
            dest = backup_dir / game['file'].name
            shutil.move(str(game['file']), str(dest))
            total_moved += 1
        except Exception as e:
            print(f"    ERROR: {e}")

    # Show differential stats
    kept_diffs = [g['differential'] for g in to_keep]
    backup_diffs = [g['differential'] for g in to_backup]

    kept_min = min(kept_diffs) if kept_diffs else 0
    kept_max = max(kept_diffs) if kept_diffs else 0
    kept_avg = sum(kept_diffs) / len(kept_diffs) if kept_diffs else 0

    backup_min = min(backup_diffs) if backup_diffs else 0
    backup_max = max(backup_diffs) if backup_diffs else 0
    backup_avg = sum(backup_diffs) / len(backup_diffs) if backup_diffs else 0

    print(f"  Kept 10k:   diff {kept_min:3d} to {kept_max:3d} (avg {kept_avg:.1f})")
    print(f"  Backed up:  diff {backup_min:3d} to {backup_max:3d} (avg {backup_avg:.1f})")

print("\n" + "="*70)
print(f"✓ TRIMMING COMPLETE")
print(f"  Moved {total_moved:,} excess games to backup")
print("="*70)

# Final count
remaining = len(list(traces_dir.glob('*.trace')))
backed_up = len(list(backup_dir.glob('*.trace')))
print(f"\nFinal counts:")
print(f"  traces/:        {remaining:,} games")
print(f"  traces-backup/: {backed_up:,} games")
print("="*70)
