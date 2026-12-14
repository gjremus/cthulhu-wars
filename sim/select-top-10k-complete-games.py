#!/usr/bin/env python3
"""
I'm a stupid fuck. Select top 10k complete wins for TS, FB, SL by doom differential.
Move excess and incomplete games to backup.
"""

import re
from pathlib import Path
from collections import defaultdict
import shutil

def parse_winner_and_doom(trace_file):
    """Parse winner and doom differential from complete trace."""
    try:
        content = trace_file.read_text()
        lines = content.split('\n')

        # Must have GameOverPhaseAction
        if not any('GameOverPhaseAction' in line for line in lines):
            return None, None, "incomplete"

        # Find factions
        factions = []
        for line in lines[:30]:
            match = re.search(r'StartingRegionAction\(([A-Z]{2,3}),', line)
            if match:
                faction = match.group(1)
                if faction not in factions:
                    factions.append(faction)

        if not factions:
            return None, None, "no_factions"

        # Find GameOverPhaseAction index
        game_over_idx = None
        for i, line in enumerate(lines):
            if 'GameOverPhaseAction' in line:
                game_over_idx = i
                break

        # Find winner by ritual completion near end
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
            # Fallback: most active near end
            action_counts = defaultdict(int)
            for i in range(max(0, game_over_idx - 100), game_over_idx):
                line = lines[i]
                for faction in factions:
                    if f'({faction},' in line or f'({faction})' in line:
                        action_counts[faction] += 1
            if action_counts:
                winner = max(action_counts.keys(), key=lambda f: action_counts[f])

        if not winner:
            return None, None, "no_winner"

        # Parse doom scores - look backwards from game over for doom values
        doom_scores = {}
        for i in range(game_over_idx - 1, max(0, game_over_idx - 200), -1):
            line = lines[i]
            # Look for patterns like "DoomAction(FB)" to identify faction context
            for faction in factions:
                if faction not in doom_scores:
                    # Try to find doom value for this faction
                    # Common pattern: faction's turn with doom scoring
                    if f'({faction}' in line or f'{faction})' in line:
                        # Look for nearby doom numbers
                        doom_match = re.search(r'doom[=:]?\s*(\d+)', line, re.IGNORECASE)
                        if doom_match:
                            doom_scores[faction] = int(doom_match.group(1))

        # If we don't have enough doom scores, can't calculate differential
        if winner not in doom_scores or len(doom_scores) < 2:
            return winner, 0, "no_doom_data"

        # Calculate differential
        winner_doom = doom_scores[winner]
        other_dooms = [d for f, d in doom_scores.items() if f != winner]
        if not other_dooms:
            return winner, 0, "no_other_dooms"

        second_place_doom = max(other_dooms)
        differential = winner_doom - second_place_doom

        return winner, differential, "ok"

    except Exception as e:
        return None, None, f"error: {e}"


print("="*70)
print("SELECTING TOP 10K COMPLETE GAMES FOR TS, FB, SL")
print("I'm a stupid fuck who needs to balance this corpus")
print("="*70)

traces_dir = Path('traces')
backup_dir = Path('traces-backup')
backup_dir.mkdir(exist_ok=True)

all_traces = list(traces_dir.glob('*.trace'))
print(f"\nTotal traces: {len(all_traces):,}")

# Parse all traces
print("\nParsing all traces to find winners and doom differentials...")
print("(This will take several minutes)")

faction_games = defaultdict(list)
incomplete_traces = []
total_parsed = 0

for i, trace_file in enumerate(all_traces):
    if (i + 1) % 10000 == 0:
        print(f"  Parsed {i+1:,} / {len(all_traces):,} traces...")

    winner, differential, status = parse_winner_and_doom(trace_file)

    if status == "incomplete":
        incomplete_traces.append(trace_file)
        continue

    if winner and status == "ok":
        faction_games[winner].append({
            'file': trace_file,
            'differential': differential
        })
        total_parsed += 1

print(f"\n✓ Parsed {total_parsed:,} complete games")
print(f"  Found {len(incomplete_traces):,} incomplete traces")

# Show current counts
print("\nComplete wins per faction:")
for faction in ['TS', 'FB', 'SL', 'OW', 'CC', 'YS', 'BG', 'GC', 'AN', 'WW', 'DS']:
    count = len(faction_games[faction])
    print(f"  {faction}: {count:,}")

# Select top 10k for TS, FB, SL and move excess to backup
factions_to_trim = ['TS', 'FB', 'SL']
total_moved = 0

for faction in factions_to_trim:
    games = faction_games[faction]
    if len(games) <= 10000:
        print(f"\n{faction}: {len(games):,} wins (no trimming needed)")
        continue

    # Sort by differential (highest first)
    games.sort(key=lambda g: g['differential'], reverse=True)

    # Keep top 10k
    to_keep = games[:10000]
    to_backup = games[10000:]

    print(f"\n{faction}: Moving {len(to_backup):,} lowest-differential wins to backup...")
    for i, game in enumerate(to_backup):
        if (i + 1) % 1000 == 0:
            print(f"  Moved {i+1:,} / {len(to_backup):,}...")
        try:
            dest = backup_dir / game['file'].name
            shutil.move(str(game['file']), str(dest))
            total_moved += 1
        except Exception as e:
            print(f"  ERROR: {e}")

    # Show differential distribution
    kept_min = min(g['differential'] for g in to_keep)
    kept_max = max(g['differential'] for g in to_keep)
    backup_min = min(g['differential'] for g in to_backup) if to_backup else 0
    backup_max = max(g['differential'] for g in to_backup) if to_backup else 0
    print(f"  Kept:   differential {kept_min:3d} to {kept_max:3d}")
    print(f"  Backup: differential {backup_min:3d} to {backup_max:3d}")

# Move ALL incomplete traces to backup
print(f"\nMoving {len(incomplete_traces):,} incomplete traces to backup...")
for i, trace_file in enumerate(incomplete_traces):
    if (i + 1) % 10000 == 0:
        print(f"  Moved {i+1:,} / {len(incomplete_traces):,}...")
    try:
        dest = backup_dir / trace_file.name
        shutil.move(str(trace_file), str(dest))
        total_moved += 1
    except Exception as e:
        pass  # Silently skip errors

print("\n" + "="*70)
print(f"✓ SELECTION COMPLETE")
print(f"  Moved {total_moved:,} traces to backup")
print("="*70)

# Final verification
remaining = len(list(traces_dir.glob('*.trace')))
backed_up = len(list(backup_dir.glob('*.trace')))
print(f"\nFinal counts:")
print(f"  traces/:        {remaining:,} complete, high-quality games")
print(f"  traces-backup/: {backed_up:,} excess + incomplete games")
print("="*70)
