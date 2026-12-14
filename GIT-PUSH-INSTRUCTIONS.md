# Git Push Instructions for Run 1 Corpus Generation

## Status: COMMITS READY, MANUAL PUSH REQUIRED

Both repositories have been committed locally but need manual push due to authentication issues.

---

## Repository 1: Brain Prototype (PUSHED ✓)

**Location:** `/Users/gremus/cthulhu-wars-mcts-prototype`  
**Remote:** https://github.com/gjremus/cthulhu-wars-mcts-prototype.git  
**Status:** ✓ Already pushed successfully

### Commit Details
- **Commit:** 083de576
- **Message:** "Add Run 1 corpus generation documentation and checkpoint management"
- **Files:**
  - CHECKPOINTS-README.md (new)
  - Various Run 41 documentation files
  - Arena traces and training metrics
  - 22,160 files changed, 28M+ insertions

---

## Repository 2: Cthulhu Wars Sim (NEEDS PUSH)

**Location:** `/Users/gremus/claude-projects/cthulhu-wars`  
**Branch:** `run1-corpus-generation`  
**Remote:** `fork` → https://github.com/gjremus/cthulhu-wars.git  
**Status:** ⚠️ Committed locally, manual push required

### Commit Details
- **Commit:** 3c7f938f
- **Message:** "Add Run 1 corpus generation system and documentation"
- **Files Added (33 total):**
  - sim/RUN1-CORPUS-GENERATION-COMPLETE.md
  - sim/parse-final-state.py
  - sim/complete-corpus-auto.sh
  - sim/convert-to-traces.py
  - sim/final-win-counts.txt
  - sim/brain-status.json
  - sim/*.py (corpus generation scripts)
  - sim/*.sh (automation scripts)
  - .gitignore (excludes 58GB traces)

### Push Command

```bash
cd /Users/gremus/claude-projects/cthulhu-wars

# Option 1: If you have SSH keys set up
git remote set-url fork git@github.com:gjremus/cthulhu-wars.git
git push fork run1-corpus-generation

# Option 2: Use HTTPS with credential helper
git push fork run1-corpus-generation

# Option 3: Create PR via GitHub web interface
# 1. Navigate to: https://github.com/gjremus/cthulhu-wars
# 2. GitHub should detect the branch and offer to create PR
```

### Authentication
Push using the configured git remote:
```bash
git push fork run1-corpus-generation
```

---

## What Was Committed

### Brain Prototype Repository
1. **CHECKPOINTS-README.md**
   - Complete documentation of all training checkpoints
   - Naming conventions and checkpoint structure
   - Loading/promoting instructions
   - Run 1-40 history

2. **Run 41 Documentation**
   - Automation completion
   - Dashboard integration
   - Phase 3A preparation
   - Plan audit

3. **Training Artifacts**
   - Current checkpoint updates
   - Arena traces from R40-iter2
   - Dashboard export data
   - Prediction history

### Cthulhu Wars Sim Repository
1. **RUN1-CORPUS-GENERATION-COMPLETE.md**
   - Complete instructions for resuming on new machine
   - Current win counts (140,639 games parsed)
   - Automation status and queue
   - Script documentation
   - SimRunner command reference

2. **Core Scripts**
   - `parse-final-state.py` - Parses traces for winners
   - `complete-corpus-auto.sh` - Main automation (generation → training)
   - `convert-to-traces.py` - Converts win-logs to traces

3. **Supporting Scripts**
   - Corpus balancing and verification
   - Win counting and selection
   - Monitoring and continuation
   - Matchup analysis

4. **Data Files**
   - `final-win-counts.txt` - Current state (354,483 traces parsed)
   - `brain-status.json` - Dashboard integration
   - `balance-tally.json` - Win balance tracking

5. **.gitignore**
   - Excludes 58GB trace files (regeneratable)
   - Excludes win-logs, backups, temp files
   - Keeps scripts and documentation

---

## For Another Machine to Resume

### Step 1: Clone Repositories

```bash
# Brain prototype (already pushed)
git clone https://github.com/gjremus/cthulhu-wars-mcts-prototype.git

# Main repo (after push)
git clone https://github.com/gjremus/cthulhu-wars.git
cd cthulhu-wars
git checkout run1-corpus-generation
```

### Step 2: Check Corpus Status

```bash
cd cthulhu-wars/sim
python3 parse-final-state.py
cat final-win-counts.txt
tail -50 corpus-completion.log
```

### Step 3: Resume Automation (if needed)

```bash
# Check if automation is running
ps aux | grep complete-corpus-auto

# If not running, resume
./complete-corpus-auto.sh
```

### Step 4: Monitor Progress

```bash
# Watch logs
tail -f corpus-completion.log

# Check dashboard
cat brain-status.json
```

---

## Trace Files (NOT in Git)

**Location:** `/Users/gremus/claude-projects/cthulhu-wars/sim/traces/`  
**Size:** ~58GB  
**Count:** ~354,483 files  
**Status:** Excluded from git (too large)

### Why Not in Git?
- 58GB is too large for git repositories
- Traces are regeneratable from scripts
- Would slow down clone/pull operations significantly

### How to Regenerate
Traces can be regenerated using the documented process:

```bash
cd /Users/gremus/claude-projects/cthulhu-wars/sim

# Generate games for specific faction
sbt "runMain cws.SimRunner 4 <num_games> <f1> <f2> <f3> <f4> --save-all"

# Convert to traces
python3 convert-to-traces.py

# Count wins
python3 parse-final-state.py
```

See `RUN1-CORPUS-GENERATION-COMPLETE.md` for complete regeneration instructions.

---

## Current Automation Status

**Script:** `complete-corpus-auto.sh` (PID: 25272)  
**Log:** `corpus-completion.log`  
**Phase:** Waiting for DS generation (50k games)

**Remaining Work:**
1. DS generation completes
2. Convert DS traces and recount
3. Generate missing wins (7 factions)
4. Trim excess wins (FB, SL, WW)
5. Verify 110k corpus
6. Start Run 1 Iter 0 training

**Timeline:** Estimated 100+ hours for full corpus generation + training

---

## Next Steps

1. **Push Cthulhu Wars repo:**
   ```bash
   cd /Users/gremus/claude-projects/cthulhu-wars
   git remote set-url fork git@github.com:gjremus/cthulhu-wars.git
   git push fork run1-corpus-generation
   ```

2. **Verify automation continues:**
   ```bash
   tail -f /Users/gremus/claude-projects/cthulhu-wars/sim/corpus-completion.log
   ```

3. **On new machine:**
   - Clone both repos
   - Check corpus status
   - Resume automation if needed

---

## Summary

✓ Brain prototype: Committed and pushed  
⚠️ Cthulhu Wars sim: Committed locally, needs manual push  
⚠️ Traces: Not in git (58GB, regeneratable)  
✓ Documentation: Complete instructions for resuming  
✓ Automation: Running, will complete unattended

**Everything needed to resume on another machine is committed and documented.**
