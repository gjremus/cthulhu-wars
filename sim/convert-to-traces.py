#!/usr/bin/env python3
"""
Convert SimRunner win-logs/*.txt files to .trace format for training.
"""

import os
import sys
from pathlib import Path

def convert_txt_to_trace(txt_path, trace_path):
    """Convert a single .txt file to .trace format."""
    with open(txt_path, 'r') as f:
        content = f.read()

    # Split on double newline - actions are before HTML
    parts = content.split('\n\n', 1)
    if len(parts) < 2:
        print(f"Warning: {txt_path} has unexpected format")
        return False

    actions = parts[0].strip().split('\n')

    # Create .trace format
    trace_lines = []
    trace_lines.append("0\t\tCthulhu Wars HRF")
    trace_lines.append("1\t\tEarth")
    trace_lines.append("2\t\t(factions)")  # Will be filled from actions if available

    for idx, action in enumerate(actions):
        trace_lines.append(f"{idx + 3}\t{action}")

    with open(trace_path, 'w') as f:
        f.write('\n'.join(trace_lines))

    return True

def main():
    win_logs_dir = Path("win-logs")
    traces_dir = Path("traces")

    if not win_logs_dir.exists():
        print("Error: win-logs/ directory not found")
        return 1

    traces_dir.mkdir(exist_ok=True)

    txt_files = list(win_logs_dir.glob("*.txt"))
    if not txt_files:
        print("No .txt files found in win-logs/")
        return 0

    print(f"Converting {len(txt_files)} .txt files to .trace format...")

    converted = 0
    for txt_file in txt_files:
        trace_file = traces_dir / (txt_file.stem + ".trace")
        if convert_txt_to_trace(txt_file, trace_file):
            converted += 1

    print(f"Converted {converted} files to .trace format")
    print(f"Output: {traces_dir}/")
    return 0

if __name__ == "__main__":
    sys.exit(main())
