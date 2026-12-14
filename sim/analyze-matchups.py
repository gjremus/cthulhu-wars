#!/usr/bin/env python3
"""
Analyze which opponents each faction wins against most frequently.
Used to optimize faction matchups for corpus generation.
"""

import sys
from collections import defaultdict
from pathlib import Path

def parse_game_log(log_path):
    """Parse game log and return matchup win matrix."""
    wins_against = defaultdict(lambda: defaultdict(int))
    total_appearances = defaultdict(int)

    with open(log_path, 'r') as f:
        for line in f:
            if not line.startswith('GAME|'):
                continue

            parts = dict(item.split('=') for item in line.strip().split('|')[1:] if '=' in item)

            winner = parts.get('winner', '')
            factions_str = parts.get('factions', '')

            # Skip ties/multi-winner games
            if ',' in winner:
                continue

            factions = [f.strip() for f in factions_str.split(',')]

            # Count appearances
            for f in factions:
                total_appearances[f] += 1

            # Count wins against each opponent
            if winner in factions:
                for opponent in factions:
                    if opponent != winner:
                        wins_against[winner][opponent] += 1

    return wins_against, total_appearances

def main():
    log_path = Path('/tmp/bot-corpus-10k-MAIN.log')

    if not log_path.exists():
        print(f"Error: {log_path} not found")
        return 1

    wins_against, total_appearances = parse_game_log(log_path)

    # Priority factions (low win rate)
    priority = [
        'Opener of the Way',
        'Firstborn',
        'Tombstalker',
        'Daemon Sultan',
        'The Ancients',
        'Great Cthulhu',
        'Windwalker'
    ]

    print("=" * 80)
    print("MATCHUP ANALYSIS - Who do low-win factions beat?")
    print("=" * 80)

    for faction in priority:
        if faction not in wins_against:
            continue

        total_wins = sum(wins_against[faction].values())
        total_games = total_appearances[faction]
        win_rate = (total_wins / total_games * 100) if total_games > 0 else 0

        print(f"\n{faction}: {total_wins} wins in {total_games} games ({win_rate:.1f}%)")
        print("-" * 80)

        # Sort opponents by win count
        opponents = sorted(wins_against[faction].items(), key=lambda x: x[1], reverse=True)

        for opponent, count in opponents:
            pct = (count / total_wins * 100) if total_wins > 0 else 0
            print(f"  vs {opponent:25s}: {count:4d} wins ({pct:5.1f}%)")

    print("\n" + "=" * 80)
    print("RECOMMENDED OPPONENT WEIGHTS for adaptive generation:")
    print("=" * 80)

    for faction in priority[:5]:  # Top 5 lowest
        if faction not in wins_against:
            continue
        opponents = sorted(wins_against[faction].items(), key=lambda x: x[1], reverse=True)[:3]
        print(f"\n{faction}: focus on {', '.join(o[0] for o in opponents)}")

    return 0

if __name__ == '__main__':
    sys.exit(main())
