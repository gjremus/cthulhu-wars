#!/bin/bash
# I'm a stupid fuck generating the remaining wins to complete the corpus

cd /Users/gremus/claude-projects/cthulhu-wars/sim

LOG_FILE="/tmp/generate-remaining-wins.log"

{
    echo "========================================"
    echo "GENERATING REMAINING WINS FOR CORPUS"
    echo "$(date)"
    echo "========================================"
    echo ""

    # Factions that need more wins (in order of most needed)
    # DS: 10,000, WW: 6,439, GC: 6,418, AN: 5,877, BG: 4,349, YS: 3,154, CC: 2,607, OW: 2,378

    FACTIONS=("ds" "ww" "gc" "an" "bg" "ys" "cc" "ow")
    NEEDED=(10000 6439 6418 5877 4349 3154 2607 2378)

    # Faction codes for SimRunner
    declare -A FACTION_CODES
    FACTION_CODES["ds"]="ds"
    FACTION_CODES["ww"]="ww"
    FACTION_CODES["gc"]="gc"
    FACTION_CODES["an"]="an"
    FACTION_CODES["bg"]="bg"
    FACTION_CODES["ys"]="ys"
    FACTION_CODES["cc"]="cc"
    FACTION_CODES["ow"]="ow"

    # Generate in batches of 5000 games per faction
    for i in "${!FACTIONS[@]}"; do
        faction="${FACTIONS[$i]}"
        needed="${NEEDED[$i]}"
        faction_code="${FACTION_CODES[$faction]}"

        echo ""
        echo "========================================"
        echo "GENERATING FOR $(echo $faction | tr '[:lower:]' '[:upper:]')"
        echo "$(date)"
        echo "Need: $needed wins"
        echo "========================================"

        # Estimate games needed (assuming ~15-25% win rate depending on faction)
        # For safety, generate 5x the needed wins in games
        games_to_run=$((needed * 5))

        # Cap at 50k games per batch for safety
        if [ $games_to_run -gt 50000 ]; then
            games_to_run=50000
        fi

        echo "Generating $games_to_run games with $faction_code as target..."
        echo ""

        # Run SimRunner with target faction + 3 random other factions
        # Use --save-all to save every game (not just wins)
        sbt -error "runMain cws.SimRunner 4 $games_to_run $faction_code --save-all" 2>&1

        if [ $? -ne 0 ]; then
            echo "ERROR: SimRunner failed for $faction"
            continue
        fi

        echo ""
        echo "Converting to traces..."
        python3 convert-to-traces.py

        echo ""
        echo "Cleaning up win-logs..."
        rm -rf win-logs

        echo ""
        echo "Current trace count:"
        find traces -name "*.trace" -type f | wc -l

        echo ""
        echo "✓ Batch complete for $faction"
        echo ""
    done

    echo ""
    echo "========================================"
    echo "GENERATION COMPLETE"
    echo "$(date)"
    echo "========================================"
    echo ""
    echo "Running final win count..."
    python3 count-all-wins-properly.py

} | tee -a "$LOG_FILE"
