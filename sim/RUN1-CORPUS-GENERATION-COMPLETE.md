# Run 1 - TchoTcho Leng Brain Training Corpus

## Status: GENERATION IN PROGRESS (DS Phase)

**Date Started:** November 17, 2026  
**Target:** 10,000 wins per faction (110,000 total games)  
**Current Progress:** DS generation (50k games) running, then 7 more factions

---

## Current Win Counts (as of last parse)

```
Total traces parsed: 354,483
Complete games: 140,639
Incomplete: 213,844

OW:   1,964 wins ( 1.40%) ✗ need 8,036
FB:  66,441 wins (47.24%) ✓ trim to 10k
DS:       0 wins ( 0.00%) ✗ need 10,000
TS:   7,360 wins ( 5.23%) ✗ need 2,640
GC:   4,675 wins ( 3.32%) ✗ need 5,325
SL:  22,108 wins (15.72%) ✓ trim to 10k
CC:   4,314 wins ( 3.07%) ✗ need 5,686
BG:   5,411 wins ( 3.85%) ✗ need 4,589
YS:   4,982 wins ( 3.54%) ✗ need 5,018
WW:  14,937 wins (10.62%) ✓ trim to 10k
AN:   8,447 wins ( 6.01%) ✗ need 1,553
```

---

## Automation Status

**Script Running:** `complete-corpus-auto.sh` (PID: 25272)  
**Log File:** `corpus-completion.log`  
**Dashboard:** `/Users/gremus/claude-projects/cthulhu-wars-tools/admin/brain-status.json`

### Generation Queue (after DS completes)

1. **AN:** 1,553 wins needed → ~7,765 games (matchup: an+ww+fb+gc)
2. **TS:** 2,640 wins needed → ~13,200 games (matchup: ts+fb+ds+cc)
3. **BG:** 4,589 wins needed → ~18,356 games (matchup: bg+fb+sl+ww)
4. **YS:** 5,018 wins needed → ~20,072 games (matchup: ys+fb+sl+an)
5. **GC:** 5,325 wins needed → ~21,300 games (matchup: gc+fb+ds+ww)
6. **CC:** 5,686 wins needed → ~22,744 games (matchup: cc+ds+fb+ts)
7. **OW:** 8,036 wins needed → ~24,108 games (matchup: ow+fb+bg+cc)

### Trimming Phase

After generation, trim excess wins:
- **FB:** 66,441 → 10,000 (remove 56,441 lowest doom-differential wins)
- **SL:** 22,108 → 10,000 (remove 12,108 lowest doom-differential wins)
- **WW:** 14,937 → 10,000 (remove 4,937 lowest doom-differential wins)

**Selection Criteria:** Top 10k wins per faction by doom differential  
(winner doom - average opponent doom)

---

## Trace Files Location

**Directory:** `/Users/gremus/claude-projects/cthulhu-wars/sim/traces/`  
**Current Size:** ~58GB  
**File Count:** ~354,483 traces  
**Format:** Plain text action sequences

### Trace File Format

Each trace file contains:
- Game initialization (StartingRegionAction with factions)
- Action sequence (numbered lines)
- DoomAction(FACTION) - adds 1 doom
- RitualAction(FACTION, N, ...) - adds N doom
- SpellbookAction(FACTION, ...) - adds 1 spellbook
- GameOverPhaseAction - marks complete game

### Winner Determination Rules

1. **30+ Doom:** Faction with 30+ doom wins (highest if multiple)
2. **6 Spellbooks:** Faction with 6 spellbooks wins (doom tiebreaker)
3. **Highest Doom:** Faction with highest doom wins (spellbook tiebreaker)

---

## Scripts and Tools

### Core Scripts

#### `parse-final-state.py`
Parses all trace files to determine winners by doom/spellbook counts.
- Counts DoomAction, RitualAction, SpellbookAction throughout game
- Verifies GameOverPhaseAction in last 20 lines
- Outputs faction win counts to `final-win-counts.txt`

**Usage:**
```bash
cd /Users/gremus/claude-projects/cthulhu-wars/sim
python3 parse-final-state.py
```

#### `complete-corpus-auto.sh`
Main automation script that:
1. Waits for DS generation to complete
2. Converts traces and recounts wins
3. Generates missing wins for each faction
4. Selects top 10k per faction by doom differential
5. Trims excess wins (FB, SL, WW)
6. Verifies final corpus (110k total)
7. Starts Run 1 Iter 0 training

**Status:** Running in background (monitor with `tail -f corpus-completion.log`)

#### `convert-to-traces.py`
Converts win-logs/ output from SimRunner to .trace files in traces/ directory.

**Usage:**
```bash
cd /Users/gremus/claude-projects/cthulhu-wars/sim
python3 convert-to-traces.py
```

---

## Brain Training Pipeline

### Phase 1: Generating Traces ✓ (IN PROGRESS)
- Generate 10k wins per faction (110k total)
- Select top wins by doom differential
- **Script:** `complete-corpus-auto.sh`

### Phase 2: Initial Training (Run1_iter0)
- Train brain on 110k bot traces
- Save checkpoint: `/Users/gremus/cthulhu-wars-mcts-prototype/checkpoints/Run1_iter0/`
- **Command:**
```bash
cd /Users/gremus/cthulhu-wars-mcts-prototype/build
sbt "runMain cws.PolicyRun traintrace /Users/gremus/claude-projects/cthulhu-wars/sim/traces"
```

### Phase 3: Brain Playing
- Brain plays games using current policy
- Generate traces for learning
- **Command:**
```bash
sbt "runMain cws.PolicyRun braingames <num_games> <checkpoint_path>"
```

### Phase 4: Iterative Training
- Train on brain-generated traces
- Save checkpoints: `Run1_iter1`, `Run1_iter2`, etc.
- Monitor performance vs bot baseline

---

## Checkpoint Management

**Location:** `/Users/gremus/cthulhu-wars-mcts-prototype/checkpoints/`

### Naming Convention
- **Run1_iter0:** Initial training on bot corpus
- **Run1_iter1:** First iterative training on brain traces
- **Run1_iterN:** Subsequent iterations

### Checkpoint Contents
- Policy network weights
- Value network weights (if applicable)
- Training metadata
- Performance metrics

---

## To Resume on Another Machine

### 1. Clone Repository
```bash
git clone <repo-url>
cd cthulhu-wars/sim
```

### 2. Check Corpus Status
```bash
python3 parse-final-state.py
cat final-win-counts.txt
```

### 3. Resume Generation (if needed)
```bash
# Check if automation is running
ps aux | grep complete-corpus-auto

# If not running, check log
tail -100 corpus-completion.log

# Resume automation
./complete-corpus-auto.sh
```

### 4. Monitor Progress
```bash
# Watch corpus completion
tail -f corpus-completion.log

# Check dashboard status
cat brain-status.json

# Count current wins
python3 parse-final-state.py
```

### 5. Start Training (after corpus complete)
```bash
cd /Users/gremus/cthulhu-wars-mcts-prototype/build
sbt "runMain cws.PolicyRun traintrace /Users/gremus/claude-projects/cthulhu-wars/sim/traces"
```

---

## Important Files

### Configuration
- `sim/brain-status.json` - Dashboard status
- `sim/final-win-counts.txt` - Current win counts
- `sim/corpus-completion.log` - Automation log

### Scripts
- `sim/parse-final-state.py` - Parse traces for winners
- `sim/complete-corpus-auto.sh` - Main automation
- `sim/convert-to-traces.py` - Convert logs to traces

### Game Data
- `sim/traces/` - All trace files (~58GB, regeneratable)
- `sim/win-logs/` - Raw SimRunner output (deleted after conversion)

---

## SimRunner Command Reference

### Generate Games
```bash
cd /Users/gremus/claude-projects/cthulhu-wars/sim
sbt "runMain cws.SimRunner <players> <games> <faction1> <faction2> <faction3> <faction4> --save-all"
```

**Example:** Generate 10k games with DS
```bash
sbt "runMain cws.SimRunner 4 10000 ds fb ts cc --save-all"
```

### Favorable Matchups
- **DS:** ds+fb+ts+cc
- **OW:** ow+fb+bg+cc
- **CC:** cc+ds+fb+ts
- **GC:** gc+fb+ds+ww
- **YS:** ys+fb+sl+an
- **BG:** bg+fb+sl+ww
- **TS:** ts+fb+ds+cc
- **AN:** an+ww+fb+gc

---

## Known Issues

### Trace Files Too Large for Git
The 354,483 trace files (~58GB) are too large for git.

**Solution:** Traces are excluded from git via `.gitignore`. To regenerate:
1. Run SimRunner with appropriate faction matchups
2. Convert logs: `python3 convert-to-traces.py`
3. Parse wins: `python3 parse-final-state.py`

### DS Generation Status
Currently running 50k games (ds+fb+ts+cc matchup).  
Check status: `ps aux | grep SimRunner`

---

## Dashboard Integration

**Admin Site:** `cwo.freeddns.org/admin.html`  
**Status File:** `/Users/gremus/claude-projects/cthulhu-wars-tools/admin/brain-status.json`

### Status Fields
```json
{
  "current_run": {
    "run_name": "Run 1",
    "phase": "Generating Traces | Initial Training | Brain Playing | Iterative Training",
    "progress": "<faction>: <wins>/<target> | games <current>/<total>",
    "details": "Human-readable status"
  },
  "performance": {
    "win_rate": "N/A during corpus generation | X.X% during training",
    "avg_doom": "N/A during corpus generation | XX.X during training"
  },
  "performance_history": []
}
```

---

## Next Steps (Automated)

1. ✓ DS generation (50k games) - RUNNING
2. ⏳ Convert DS traces and recount wins
3. ⏳ Generate missing wins for 7 factions (~127k games)
4. ⏳ Select top 10k per faction by doom differential
5. ⏳ Trim excess (FB, SL, WW)
6. ⏳ Verify corpus: 110k traces (10k per faction)
7. ⏳ Start Run 1 Iter 0 training
8. ⏳ Save Run1_iter0 checkpoint
9. ⏳ Begin Brain Playing phase

---

## Contact & Support

**Project:** TchoTcho Leng Brain Training  
**Goal:** Develop reinforcement learning brain for Cthulhu Wars bots  
**Target Factions:** BB, TT, FBE, DC (after extensibility phase)

**Current Focus:** Complete bot corpus for initial training foundation
