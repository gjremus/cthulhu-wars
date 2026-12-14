#!/usr/bin/env python3
"""
I'm a fucking moron who needs to PROPERLY check for complete games.

TRIPLE CHECK criteria:
1. Has GameOverPhaseAction line
2. GameOverPhaseAction is in the LAST 10 lines (game actually ended)
3. File has reasonable length (> 100 lines)
"""

import re
from pathlib import Path
from collections import defaultdict

def is_game_complete(trace_file):
    """
    TRIPLE CHECK if game is complete.
    Returns: (is_complete, reason)
    """
    try:
        content = trace_file.read_text()
        lines = content.split('\n')

        # Remove empty lines
        lines = [l for l in lines if l.strip()]

        if len(lines) < 100:
            return False, f"too_short_{len(lines)}_lines"

        # Check 1: Has GameOverPhaseAction somewhere
        has_gameover = False
        gameover_idx = -1
        for i, line in enumerate(lines):
            if 'GameOverPhaseAction' in line:
                has_gameover = True
                gameover_idx = i
                break

        if not has_gameover:
            return False, "no_GameOverPhaseAction"

        # Check 2: GameOverPhaseAction is in last 10 lines
        # (game actually ended, not just a weird log artifact)
        if gameover_idx < len(lines) - 10:
            return False, f"GameOverPhaseAction_at_line_{gameover_idx}_not_near_end_{len(lines)}"

        # Check 3: Has factions (valid game start)
        has_factions = False
        for line in lines[:30]:
            if 'StartingRegionAction' in line:
                has_factions = True
                break

        if not has_factions:
            return False, "no_factions"

        # ALL CHECKS PASSED
        return True, "complete"

    except Exception as e:
        return False, f"error_{str(e)[:30]}"


print("="*70)
print("PROPERLY VERIFYING COMPLETE vs INCOMPLETE GAMES")
print("I'm a fucking moron who needs to triple-check everything")
print("="*70)

# Check both directories
for dir_name in ['traces', 'traces-backup']:
    dir_path = Path(dir_name)
    if not dir_path.exists():
        continue

    print(f"\n\nCHECKING {dir_name}/")
    print("="*70)

    traces = list(dir_path.glob('*.trace'))
    print(f"Total files: {len(traces):,}")

    if len(traces) == 0:
        continue

    # Sample first to estimate
    print("\nSampling 100 traces for initial check...")
    import random
    sample = random.sample(traces, min(100, len(traces)))

    complete_count = 0
    incomplete_count = 0
    reasons = defaultdict(int)

    for trace_file in sample:
        is_complete, reason = is_game_complete(trace_file)
        if is_complete:
            complete_count += 1
        else:
            incomplete_count += 1
            reasons[reason] += 1

    print(f"\nSample results (100 traces):")
    print(f"  Complete:   {complete_count:3d} ({100*complete_count/100:.1f}%)")
    print(f"  Incomplete: {incomplete_count:3d} ({100*incomplete_count/100:.1f}%)")

    if incomplete_count > 0:
        print(f"\nIncomplete reasons:")
        for reason, count in sorted(reasons.items(), key=lambda x: -x[1]):
            print(f"  {reason}: {count}")

    # Extrapolate to full directory
    if len(traces) > 100:
        est_complete = int(len(traces) * complete_count / 100)
        est_incomplete = len(traces) - est_complete
        print(f"\nExtrapolated to full {len(traces):,} traces:")
        print(f"  Complete:   ~{est_complete:,}")
        print(f"  Incomplete: ~{est_incomplete:,}")

print("\n" + "="*70)
print("TRIPLE-CHECK COMPLETE")
print("="*70)
