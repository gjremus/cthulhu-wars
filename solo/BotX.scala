package cws

import hrf.colmat._


case class Evaluation(weight : Int, desc : String)
case class ActionEval(action : Action, evaluations : $[Evaluation])

// ─────────────────────────────────────────────────────────────────────────────
// [2026-06-02 v2] Per-turn gate-occupation switch tracker — second attempt.
//
// User report (live game cwo.freeddns.org/BB/play/hcbrkuxrewgixsdb): TT/BB bot
// still loops by abandoning and re-controlling a gate forever, even with v1
// (BotGateLockout + per-faction eval-level penalties). Root cause of v1's
// failure: the eval-level -1,000,000 penalty was ADDED to evaluations alongside
// existing +1,000,000 "always control gate" scores, producing a sortByAbs tie
// where the +1M still won the lexicographic compareEL tiebreak. The lockout
// signaled "don't" but the eval said "definitely yes" and the eval won.
//
// v2 fix: filter candidate actions BEFORE evaluation. Once the lockout has
// recorded one ControlGate switch OR one AbandonGate at (faction, turn, region),
// every subsequent ControlGateAction-as-switch and AbandonGateAction at that
// same (faction, region) this turn is REMOVED from the candidate list entirely.
// Score arithmetic can no longer override the block — the action simply isn't
// offered to the picker. Mirrors the prior FB/TS Bug 45 / "infinite gate
// control swap" fix style (BotFB.scala / BotTS.scala) which used a single
// strong negative score with no competing positive baseline.
//
// Source: ~/Google Drive/My Drive/Personal/Games/Cthulhu Wars/Tombstalker,
// Library, Firstborn, and Daemon Sultan fixes and rollback guide.md, section
// "Gate Diplomacy Fix (BotFB.scala)" lines 2739-2742, and BotTS.scala line
// 1673-1699 ("Round 8 Bug 69" comment block).
//
// Keyed by (Faction, gameTurn, Region). Reset when the faction's turn rolls.
// ─────────────────────────────────────────────────────────────────────────────
object BotGateLockout {
    private var switches : scala.collection.mutable.Map[(Faction, Int, Region), Int] =
        scala.collection.mutable.Map()

    def switchCount(f : Faction, turn : Int, r : Region) : Int =
        switches.getOrElse((f, turn, r), 0)

    def recordSwitch(f : Faction, turn : Int, r : Region) : Unit = {
        val k = (f, turn, r)
        switches(k) = switches.getOrElse(k, 0) + 1
        // Trace breadcrumb: lets us diagnose any future loop from server logs.
        println("[BotGateLockout] recordSwitch faction=" + f + " turn=" + turn +
            " region=" + r + " count=" + switches(k))
    }

    def isLocked(f : Faction, turn : Int, r : Region) : Boolean =
        switchCount(f, turn, r) >= 1

    // Drop entries from prior turns to keep the map bounded.
    def gc(currentTurn : Int) : Unit =
        switches = switches.filter { case ((_, t, _), _) => t >= currentTurn }
}

// ─────────────────────────────────────────────────────────────────────────────
// TB Tentacle-move-per-turn lockout (2026-11-09).
//
// Creator report (game "Sacrifice against Space" / "Curse and decay"): TB's
// bot was moving multiple Tentacles (up to 8 in one turn) via repeated
// MoveSelectAction picks inside a single Move action loop, wasting Power
// instead of using Thousand Writhing Maws to recruit. The creator's standing
// instruction is TB should never move more than 1 Tentacle in a turn. Same
// shape of fix as BotGateLockout above: filter candidate MoveSelectActions
// BEFORE evaluation once a Tentacle has already moved this turn, rather than
// relying on a score penalty that competing lines could outrank.
// ─────────────────────────────────────────────────────────────────────────────
object BotTBTentacleMoveLockout {
    private var movedThisTurn : scala.collection.mutable.Map[(Faction, Int), Int] =
        scala.collection.mutable.Map()

    def count(f : Faction, turn : Int) : Int =
        movedThisTurn.getOrElse((f, turn), 0)

    def recordMove(f : Faction, turn : Int) : Unit = {
        val k = (f, turn)
        movedThisTurn(k) = movedThisTurn.getOrElse(k, 0) + 1
    }

    def isLocked(f : Faction, turn : Int) : Boolean =
        count(f, turn) >= 1

    def gc(currentTurn : Int) : Unit =
        movedThisTurn = movedThisTurn.filter { case ((_, t), _) => t >= currentTurn }
}

// ─────────────────────────────────────────────────────────────────────────────
// TB Cadavolyte-move-per-turn lockout (2026-11-10).
//
// Creator report (game "Catastrophe through Blindness", rowId 987): same
// "too much movement in one action" complaint as the Tentacle lockout above,
// this time for Cadavolytes. Same shape of fix: filter candidate Cadavolyte
// MoveActions BEFORE evaluation once one has already moved this turn.
// ─────────────────────────────────────────────────────────────────────────────
object BotTBCadavolyteMoveLockout {
    private var movedThisTurn : scala.collection.mutable.Map[(Faction, Int), Int] =
        scala.collection.mutable.Map()

    def count(f : Faction, turn : Int) : Int =
        movedThisTurn.getOrElse((f, turn), 0)

    def recordMove(f : Faction, turn : Int) : Unit = {
        val k = (f, turn)
        movedThisTurn(k) = movedThisTurn.getOrElse(k, 0) + 1
    }

    def isLocked(f : Faction, turn : Int) : Boolean =
        count(f, turn) >= 1

    def gc(currentTurn : Int) : Unit =
        movedThisTurn = movedThisTurn.filter { case ((_, t), _) => t >= currentTurn }
}

// ─────────────────────────────────────────────────────────────────────────────
// TB exclusive-Move lockout (2026-11-13).
//
// Creator report (game "Doom versus Colour", rowId 1005): at action 465-468 the
// bot bundled two Shudde M'ell Segment moves, one Cadavolyte move, and one Head
// move into a single Move turn (one MoveDoneAction). The creator's standing,
// repeated instruction (also restated for this game: "Dont move cadavolytes or
// tentacles in same action as moving other units") is stronger than the existing
// BotTBTentacleMoveLockout/BotTBCadavolyteMoveLockout above: those only cap each
// of Tentacle and Cadavolyte to 1 move per turn, but do nothing to stop either
// of them from being combined with a Shudde M'ell Head/Segment move (or any
// other unit) in that same turn. This lockout makes a Tentacle or Cadavolyte
// move and any OTHER unit's move mutually exclusive within one turn: whichever
// kind moves first locks out the other kind for the rest of the turn.
// ─────────────────────────────────────────────────────────────────────────────
object BotTBExclusiveMoveLockout {
    private var exclusiveMoved : scala.collection.mutable.Map[(Faction, Int), Boolean] =
        scala.collection.mutable.Map()
    private var otherMoved : scala.collection.mutable.Map[(Faction, Int), Boolean] =
        scala.collection.mutable.Map()

    def isExclusiveClass(uc : UnitClass) : Boolean = uc == Tentacle || uc == Cadavolyte

    def otherLocked(f : Faction, turn : Int) : Boolean =
        exclusiveMoved.getOrElse((f, turn), false)

    def exclusiveLocked(f : Faction, turn : Int) : Boolean =
        otherMoved.getOrElse((f, turn), false)

    def recordExclusiveMove(f : Faction, turn : Int) : Unit =
        exclusiveMoved((f, turn)) = true

    def recordOtherMove(f : Faction, turn : Int) : Unit =
        otherMoved((f, turn)) = true

    def gc(currentTurn : Int) : Unit = {
        exclusiveMoved = exclusiveMoved.filter { case ((_, t), _) => t >= currentTurn }
        otherMoved = otherMoved.filter { case ((_, t), _) => t >= currentTurn }
    }
}

// The engine offers a Summon as SummonFromPoolAction or SummonFromVelvetFanAction (split on
// 2026-08-14), but the bots' scoring is written for SummonAction. Score the split actions as the
// Summon they are; without this no bot ever Summons a Monster. The action itself is not changed.
object BotActions {
    def forScoring(a : Action) : Action = a.unwrap match {
        case SummonFromPoolAction(f, uc, r) => SummonAction(f, uc, r)
        case SummonFromVelvetFanAction(f, uc, r) => SummonAction(f, uc, r)
        case _ => a
    }
}

class BotX[F <: Faction](ge : Game => GameEvaluation[F]) {
    def sortByAbs(a : $[Int]) : $[Int] =
        a.sortBy(v => -v.abs)

    def compareEL(aaa : $[Int], bbb : $[Int]) : Int =
        (aaa, bbb) match {
            case (a :: aa, b :: bb) => (a == b).?(compareEL(aa, bb)).|((a > b).?(1).|(-1))
            case (0 :: _, Nil) => 0
            case (Nil, 0 :: _) => 0
            case (a :: _, Nil) => (a > 0).?(1).|(-1)
            case (Nil, b :: _) => (0 > b).?(1).|(-1)
            case (Nil, Nil) => 0
        }

    def compare(a : ActionEval, b : ActionEval) = compareEL(sortByAbs(a.evaluations./(_.weight)), sortByAbs(b.evaluations./(_.weight))) > 0

    def ask(actions : $[Action], error : Double)(game : Game) : Action =
        askE(Explode.explode(game, actions), error)(game)

    def askE(all : $[Action], error : Double)(game : Game) : Action = {
        val actions = DreamlandsBots.adjust(ShaggaiBots.adjust(PrimevalBots.adjust(all)(game))(game))(game)

        if (actions.num == 1)
            return actions.head

        val ev = ge(game)

        // [2026-06-02 v2] Candidate-level lockout filter. Once this faction has
        // already changed gate occupation OR abandoned a gate this turn at a
        // region, drop every ControlGateAction-as-switch and AbandonGateAction
        // for that (faction, region) from the candidate set. Prevents the
        // endless ControlGate↔AbandonGate (and ControlGate-A ↔ ControlGate-B)
        // swap loop. This sits ABOVE the evaluation step so no faction-eval
        // scoring (e.g. BotTT's +1,000,000 default) can override it.
        val filtered : $[Action] = {
            implicit val g : Game = game
            BotGateLockout.gc(game.turn)
            actions.%(a => a.unwrap match {
                case ControlGateAction(f, r, u, _) if f == ev.self && BotGateLockout.isLocked(f, game.turn, r) =>
                    val currentlyOnGate = f.at(r).%(_.onGate)
                    val isSwitch = currentlyOnGate.any && !currentlyOnGate.exists(_.ref == u)
                    if (isSwitch) {
                        println("[BotGateLockout] FILTER drop ControlGate switch f=" + f +
                            " r=" + r + " u=" + u + " turn=" + game.turn)
                        false
                    } else true
                case AbandonGateAction(f, r, _) if f == ev.self && BotGateLockout.isLocked(f, game.turn, r) =>
                    println("[BotGateLockout] FILTER drop AbandonGate f=" + f +
                        " r=" + r + " turn=" + game.turn)
                    false
                // TB Tentacle-move-per-turn lockout (2026-11-09, re-fixed 2026-11-09):
                // once TB has moved one Tentacle this turn, drop every further
                // candidate that would move another Tentacle, so the bot can still
                // move a non-Tentacle unit but cannot pick a second Tentacle in the
                // same turn.
                // Re-fix note: the original match was on MoveSelectAction (the "pick
                // a unit" step), but MoveSelectAction is Soft and Explode.explode
                // auto-performs every Soft action before this filter (or scoring)
                // ever runs -- so by the time the candidate list reaches here, every
                // MoveSelectAction has already been replaced by the MoveAction(s) for
                // each of its destinations. The filter was checking for an action
                // type that could never survive to this point, same dead-Soft-action
                // bug class as the Psychic Shriek (v2.548) and Writhing Maws (v2.557)
                // fixes. Confirmed live: game "Failure through blindness" (server
                // gameId 980) still moved 2 Tentacles in one turn under v2.562.
                // Matching on the surviving MoveAction leaf instead.
                case MoveAction(f, u, _, _, _) if f == TB && f == ev.self &&
                        u.uclass == Tentacle && BotTBTentacleMoveLockout.isLocked(f, game.turn) =>
                    println("[BotTBTentacleMoveLockout] FILTER drop Tentacle move f=" + f +
                        " u=" + u + " turn=" + game.turn)
                    false
                // TB Cadavolyte-move-per-turn lockout (2026-11-10): same shape as
                // the Tentacle lockout above, see BotTBCadavolyteMoveLockout.
                case MoveAction(f, u, _, _, _) if f == TB && f == ev.self &&
                        u.uclass == Cadavolyte && BotTBCadavolyteMoveLockout.isLocked(f, game.turn) =>
                    println("[BotTBCadavolyteMoveLockout] FILTER drop Cadavolyte move f=" + f +
                        " u=" + u + " turn=" + game.turn)
                    false
                // TB exclusive-Move lockout (2026-11-13): a Tentacle/Cadavolyte move
                // and any other unit's move are mutually exclusive within one turn.
                case MoveAction(f, u, _, _, _) if f == TB && f == ev.self &&
                        BotTBExclusiveMoveLockout.isExclusiveClass(u.uclass) &&
                        BotTBExclusiveMoveLockout.exclusiveLocked(f, game.turn) =>
                    println("[BotTBExclusiveMoveLockout] FILTER drop exclusive-class move f=" + f +
                        " u=" + u + " turn=" + game.turn + " (another unit already moved this turn)")
                    false
                case MoveAction(f, u, _, _, _) if f == TB && f == ev.self &&
                        !BotTBExclusiveMoveLockout.isExclusiveClass(u.uclass) &&
                        BotTBExclusiveMoveLockout.otherLocked(f, game.turn) =>
                    println("[BotTBExclusiveMoveLockout] FILTER drop other-unit move f=" + f +
                        " u=" + u + " turn=" + game.turn + " (a tentacle/cadavolyte already moved this turn)")
                    false
                case _ => true
            })
        }
        // Safety: if the filter would empty the candidate list (shouldn't happen
        // because AdjustGateControlAction always offers a Done/Cancel path), fall
        // back to the unfiltered list to avoid a hard crash.
        val safeActions = if (filtered.any) filtered else actions
        if (safeActions.num == 1)
            return safeActions.head

        // Merge faction-specific scores with Library map scores (BotMaps)
        val mapScores = BotMaps.eval(safeActions, ev.self)(game).groupBy(_._1).view.mapValues(_./(t => Evaluation(t._2, t._3))).toMap
        val eas = safeActions./(a => ActionEval(a, ev.eval(BotActions.forScoring(a)) ++ mapScores.getOrElse(a, $)))
        Bot3.lastEval = eas

        val o = eas.sortWith(compare)

        if (ev.self == TB) {
            println(s"[TB-TRACE-TOPACTIONS] turn=${game.turn} top3=${o.take(3).map(ae => (ae.action, ae.evaluations.map(e => (e.weight, e.desc))))}")
        }

        if (ev.self == CC && o.num > 1) {
            val top = o.head.action
            val descs = o./~(_.evaluations./(_.desc)).distinct

            descs.foreach { d =>
                val t = o./(ae => ActionEval(ae.action, ae.evaluations.%(_.desc != d))).sortWith(compare).head.action
                Stats.triggerI(ev.self, d, t != top)
            }
        }

        var v = o
        val e = error * (1 - 2.0 /:/ safeActions.num)

        if (e > 0)
            while (random() < e) {
                v = v.drop(1)

                if (v.none)
                    v = o
            }

        val chosen = v.head

        // [2026-06-02 v2] Track gate-occupation events per turn. ControlGateAction
        // (when it's an actual switch) AND AbandonGateAction both burn the
        // lockout. The candidate filter at the top of askE drops every
        // subsequent ControlGateAction-as-switch / AbandonGateAction at the
        // same (faction, region) once recorded.
        {
            implicit val g : Game = game
            chosen.action.unwrap match {
                case ControlGateAction(f, r, u, _) if f == ev.self =>
                    val currentlyOnGate = f.at(r).%(_.onGate)
                    val isSwitch = currentlyOnGate.any && !currentlyOnGate.exists(_.ref == u)
                    if (isSwitch) {
                        BotGateLockout.gc(game.turn)
                        BotGateLockout.recordSwitch(f, game.turn, r)
                    }
                case AbandonGateAction(f, r, _) if f == ev.self =>
                    BotGateLockout.gc(game.turn)
                    BotGateLockout.recordSwitch(f, game.turn, r)
                case _ =>
            }

            // TB Tentacle-move-per-turn lockout (2026-11-09): burn the lockout
            // the moment the bot actually picks a Tentacle to move. Re-fix
            // 2026-11-09: match the surviving MoveAction leaf, not the Soft
            // MoveSelectAction step that Explode.explode already consumed
            // (see the matching filter fix above for the full explanation).
            chosen.action.unwrap match {
                case MoveAction(f, u, _, _, _) if f == TB && f == ev.self && u.uclass == Tentacle =>
                    BotTBTentacleMoveLockout.gc(game.turn)
                    BotTBTentacleMoveLockout.recordMove(f, game.turn)
                case MoveAction(f, u, _, _, _) if f == TB && f == ev.self && u.uclass == Cadavolyte =>
                    BotTBCadavolyteMoveLockout.gc(game.turn)
                    BotTBCadavolyteMoveLockout.recordMove(f, game.turn)
                case _ =>
            }

            // TB exclusive-Move lockout (2026-11-13): record which "side" moved
            // first this turn so the filter above can lock out the other side.
            chosen.action.unwrap match {
                case MoveAction(f, u, _, _, _) if f == TB && f == ev.self =>
                    BotTBExclusiveMoveLockout.gc(game.turn)
                    if (BotTBExclusiveMoveLockout.isExclusiveClass(u.uclass))
                        BotTBExclusiveMoveLockout.recordExclusiveMove(f, game.turn)
                    else
                        BotTBExclusiveMoveLockout.recordOtherMove(f, game.turn)
                case _ =>
            }
        }

        chosen.action
    }

    def eval(game : Game, actions : $[Action]) : $[ActionEval] = {
        val ev = ge(game)
        actions./{ a => ActionEval(a, ev.eval(BotActions.forScoring(a))) }
    }
}


abstract class GameEvaluation[F <: Faction](val self : F)(implicit game : Game) {
    val others = game.factions.%(_ != self)

    // [2026-05-22] Opt #1 — cache per-decision invariants (user-requested).
    // BotX constructs a fresh GameEvaluation per askE call (~50 candidates per
    // decision). The implicit RegionClassify / UnitClassify below close over
    // these vals, so r.allies / r.foes / r.gate / r.ownGate / r.enemyGate
    // become O(1) lookups instead of repeated linear scans of self.units and
    // others.units. Read-only snapshot — game state never mutates during eval.
    val _selfAtRegion : scala.collection.Map[Region, $[UnitFigure]] = self.units.groupBy(_.region)
    val _factionAtRegion : scala.collection.Map[(Faction, Region), $[UnitFigure]] = {
        val m = scala.collection.mutable.Map[(Faction, Region), $[UnitFigure]]()
        game.factions.foreach { f =>
            f.units.groupBy(_.region).foreach { case (r, us) => m((f, r)) = us }
        }
        m
    }
    val _gatesSet : scala.collection.Set[Region] = game.gates.toSet
    val _factionGatesSet : scala.collection.Map[Faction, scala.collection.Set[Region]] =
        game.factions.map(f => f -> f.gates.toSet).toMap

    def _at(f : Faction, r : Region) : $[UnitFigure] = _factionAtRegion.getOrElse((f, r), Nil)

    implicit class SelfFactionClassify(val f : F) {
        def realDoom = self.doom + self.es./(_.value).sum
    }

    implicit class FactionClassify(val f : Faction) {
        def exists = game.players.contains(f)
        def aprxDoom = {
            val base = f.doom + (f.es.num * 1.67).round.toInt
            val tomePen = if (game.factions.has(TS) && f != TS) game.cursedTomesOwned.get(f).|(Nil).count { case (_, fd) => fd } else 0
            base - tomePen
        }
        def maxDoom = f.doom + min(6, f.es.num) * 3 + max(0, f.es.num - 6) * 2
        def count(uc : UnitClass) = f.all(uc).num
        def allSB = f.hasAllSB
        def numSB = f.spellbooks.num
        def blind(current : Faction) = willActBeforeFaction(current, f)
    }

    implicit class FactionListClassify(val l : $[Faction]) {
        def active = l.%(_.active)
    }

    val power = self.power
    def realDoom = self.doom + self.es./(_.value).sum
    def need(rq : Requirement) = self.needs(rq)
    def have(sb : Spellbook) = self.has(sb)
    def can(sb : Spellbook) = self.can(sb)
    def have(uc : UnitClass) = self.has(uc)
    def units(uc : UnitClass) = self.units(uc)
    def allSB = self.allSB
    def numSB = self.numSB
    def oncePerRound = self.oncePerRound

    // ─────────────────────────────────────────────────────────────────────
    // Round 9: Firstborn-awareness helpers. When FB is in the game, all other
    // bots should avoid (or heavily de-score) moving units into:
    //   1. Regions with a crater (FB Devil's Mark crater = gate-blocker and
    //      bad juju for anything that lingers there).
    //   2. Regions containing FB Revenants/Ghatanothoa AND FB has Cyclopean
    //      Gaze active — the unit will be immediately pained out.
    //
    // For multi-unit movement (Undulate, Arctic Wind, Screaming Dead, etc.)
    // the movement is only worth it if at least 3 units SURVIVE the CG pains
    // (one pain per FB Rev/Ghato source in the destination region).
    // See OTHER_BOTS_FB_STRATEGY.md for the full rules.
    // ─────────────────────────────────────────────────────────────────────
    val fbInGame = game.factions.has(FB)
    val fbHasCG = fbInGame && FB.has(CyclopeanGaze) && !FB.oncePerGame.has(CyclopeanGaze)
    def isFBGazeRegion(r : Region) : Boolean =
        fbInGame && (FB.at(r, Ghatanothoa).any || FB.at(r, RevenantOfKnaa).any)
    def fbGazeSourceCount(r : Region) : Int =
        if (!fbInGame) 0
        else FB.at(r, Ghatanothoa).num + FB.at(r, RevenantOfKnaa).num
    def hasFBCrater(r : Region) : Boolean =
        fbInGame && game.fbCraters.has(r)
    // True when gate control at r is blocked by Shadow Pharaoh, Custodian, or Librarian.
    def gateControlBlocked(r : Region) : Boolean =
        game.factions.exists(f2 => f2.allInPlay.%(_.uclass == ShadowPharaoh).exists(_.region == r)) ||
        game.custodianRegion.has(r) ||
        game.librarianRegion.has(r)

    // Single-unit move: block if destination has ANY CG defender.
    def fbMoveAvoidance(r : Region) : |[(Int, String)] = {
        if (hasFBCrater(r)) |((-7000, "avoid FB crater region"))
        else if (fbHasCG && isFBGazeRegion(r)) |((-7000, "avoid FB CG region (1 unit <= defenders)"))
        else None
    }
    // Multi-unit move: block only if total movers <= CG defender count.
    // If movers > defenders, enough units survive — allow the move.
    def fbMultiMoveAvoidance(r : Region, movers : Int) : |[(Int, String)] = {
        if (hasFBCrater(r)) |((-7000, "avoid multi-move into FB crater region"))
        else if (fbHasCG && isFBGazeRegion(r)) {
            val defenders = fbGazeSourceCount(r)
            if (movers <= defenders) |((-7000, "multi-move blocked: movers(" + movers + ") <= CG defenders(" + defenders + ")"))
            else None
        }
        else None
    }

    // ─────────────────────────────────────────────────────────────────────
    // TB-awareness helper (owner-confirmed 2026-10-31, Q6 in Burrowers
    // Beneath's Current Tasks doc). Once Burrowers Beneath has 6+ of its 8
    // spellbooks, their Tentacles become a real threat per the owner's
    // ruling: a bot should never move its own Great Old One alone (no other
    // own unit also in that Area) into an Area containing a TB Tentacle.
    // Mirrors the FB Cyclopean-Gaze-awareness pattern above; GOO-specific,
    // since ordinary units passing through a Tentacle Area are not at risk.
    // ─────────────────────────────────────────────────────────────────────
    val tbInGame = game.factions.has(TB)
    val tbTentacleThreat = tbInGame && TB.numSB >= 6
    def hasTBTentacle(r : Region) : Boolean = tbInGame && TB.at(r, Tentacle).any

    // Moving own GOO alone into a Tentacle Area once the threat is active.
    // (Region.allies, defined below, is relative to this bot's own faction.)
    def tbGOOMoveAvoidance(u : UnitFigure, r : Region) : |[(Int, String)] = {
        if (tbTentacleThreat && u.goo && hasTBTentacle(r) && _selfAtRegion.getOrElse(r, Nil).none)
            |((-6000, "avoid stranding own GOO alone with a 6-SB TB Tentacle"))
        else None
    }
    // Overload for call sites that only have the UnitClass being moved (e.g.
    // special per-faction teleport-style move actions), not a full UnitFigure.
    def tbGOOMoveAvoidance(uc : UnitClass, r : Region) : |[(Int, String)] = {
        if (tbTentacleThreat && uc.isGOO && hasTBTentacle(r) && _selfAtRegion.getOrElse(r, Nil).none)
            |((-6000, "avoid stranding own GOO alone with a 6-SB TB Tentacle"))
        else None
    }
    // Multi-unit carry/undulate-style move: the GOO is escorted if any OTHER
    // own unit is moving along with it (escortMovers >= 1) or already at the
    // destination. Only block when the GOO would truly arrive alone.
    def tbGOOMultiMoveAvoidance(u : UnitFigure, r : Region, escortMovers : Int) : |[(Int, String)] = {
        if (tbTentacleThreat && u.goo && hasTBTentacle(r) && escortMovers < 1 && _selfAtRegion.getOrElse(r, Nil).none)
            |((-6000, "avoid stranding own GOO alone with a 6-SB TB Tentacle (no escort)"))
        else None
    }

    implicit class RegionClassify(val r : Region) {
        def empty = allies.none && foes.none
        def allies = _selfAtRegion.getOrElse(r, Nil)
        def foes = others./~(f => _at(f, r))
        def of(f : Faction) = _at(f, r)
        def str(f : Faction) = f.strength(of(f), self)
        def ownStr = str(self)
        def gate = _gatesSet.contains(r)
        def noGate = !gate
        def ownGate = _factionGatesSet.getOrElse(self, Set.empty).contains(r)
        def enemyGate = others.exists(f => _factionGatesSet.getOrElse(f, Set.empty).contains(r))
        def chaosGate = game.chaosGateRegions.has(r)
        def freeGate = gate && !ownGate && !enemyGate && !chaosGate && !game.gateUnheld(r)
        def controllers = (ownGate || enemyGate).??(owner.at(r).%(_.canControlGate))
        def gateOf(f : Faction) = _factionGatesSet.getOrElse(f, Set.empty).contains(r)
        def owner = game.factions.%(_.gates.contains(r)).single.get
        def capturers = allies.goos.none.??(others.%(f => _at(f, r).goos.any || (allies.monsterly.none && _at(f, r).monsterly.%(_.canCapture).any)))
        def desecrated = game.desecrated.contains(r)
        // Cursed Slumber is not on the map and has no neighbours; asking the map for them crashed the Sleeper bot
        def near : $[Region] = r.glyph.onMap.??(r.connected)
        def near2 = near./~(_.connected).but(r).%!(near.has)
        def near012 = near./~(_.connected).distinct
        def ocean = r.glyph == Ocean
        /* Check if unaccompanied cultist for given faction at risk of capture in this region */
        def riskyForCultists(f : Faction) = (allies ++ foes).%!(_.cultist).%!(_.faction == f).any
        /* Distance to specified faction unit type */
        def distanceTo(f : Faction, u : UnitType) = f.all(u)./(uf => game.board.distance(r, uf.region)).minOr(999)
        /* Distance from this region to Pole region opposite WW start location */
        def distanceToWWOppPole : Int = WW.exists.?(game.board.distance(r, game.board.starting(WW).but(game.starting(WW)).only)).|(999)
    }

    implicit class UnitListClassify(val us : $[UnitFigure]) {
        def active = us.%(_.active)
    }

    implicit class UnitClassify(val u : UnitFigure) {
        def active = u.faction.active
        def is(uc : UnitClass) = u.uclass == uc
        def ally = u.faction == self
        def foe = u.faction != self
        def friends = _at(u.faction, u.region).%(_ != u)
        def enemies = game.factions.%(_ != u.faction)./~(f => _at(f, u.region))
        def ownGate = u.region.ownGate
        def enemyGate = u.region.enemyGate
        def gateController = u.region.gate && u.region.controllers.contains(u)
        def gateKeeper = gateController && friends.%(_.canControlGate).none
        def defender = ownGate && (u.monster || u.terror || u.goo) && friends.monsterly.none
        def protector = (u.monster || u.terror || u.goo) && friends.cultists.any && friends.monsterly.none
        def preventsCaptureM = u.monsterly && friends.cultists.any && friends.monsterly.none && friends.goos.none && enemies.monsterly.any
        def preventsCaptureG = u.goo && friends.cultists.any && friends.goos.none && enemies.goos.any
        def prevents = preventsCaptureM || preventsCaptureG
        def preventsActiveCaptureM = u.monsterly && friends.cultists.any && friends.monsterly.none && friends.goos.none && enemies.monsterly.active.any
        def pretender = u.cultist && !capturable && enemyGate
        def shield = friends.goos.any
        def capturable = u.cultist && capturers.active.any
        def capturers = u.region.capturers
        def vulnerableM = u.cultist && friends.goos.none && friends.monsterly.none
        def vulnerableG = u.cultist && friends.goos.none
    }

    implicit def unitRefToUnitClassify(r : UnitRef) : UnitClassify = UnitClassify(r)

    def maxEnemyPower = others./(_.power).max

    def adjustedOwnStrengthForCosmicUnity(ownStr : Int, allies : $[UnitFigure], foes : $[UnitFigure], opponent : Faction) : Int = {
        val hasDaoloth = foes.exists(_.uclass == Daoloth)
        if (!hasDaoloth) return ownStr

        val allyGOOs = allies.filter(_.uclass.isGOO)
        if (allyGOOs.none) return ownStr

        val nyogthas = allies.filter(_.uclass == Nyogtha)
        val nyogthaReduction : Int = if (nyogthas.any) nyogthas.head.faction.strength(nyogthas, opponent) else 0

        val perGOOStrengths : $[Int] = allyGOOs.map(u => u.faction.strength($(u), opponent))
        val strongestGOOStr = perGOOStrengths.foldLeft(0)(math.max)

        val reduction = math.max(nyogthaReduction, strongestGOOStr)
        math.max(0, ownStr - reduction)
    }

    def active = others.%(_.active)

    def canSummon(u : UnitClass) = self.gates.%(r => power >= self.summonCost(u, r)).any && self.pool(u).any
    def canRitual = self.acted.not && power >= game.ritualCost

    def otherOceanGates = others./(_.gates.%(_.glyph == Ocean).any).any

    def instantDeathNow = game.ritualTrack(game.ritualMarker) == 999 || game.factions.%(_.doom >= 30).any
    def instantDeathNext = game.ritualTrack(game.ritualMarker) != 999 && game.ritualTrack(game.ritualMarker + 1) == 999

    def ritualsTillInstantDeath : Int = {
        val track = game.ritualTrack
        var i = game.ritualMarker
        var count = 0
        while (i < track.length && track(i) != 999) { i += 1; count += 1 }
        count
    }

    def instantDeathImminent : Boolean = {
        val remaining = ritualsTillInstantDeath
        if (remaining == 0) return true
        remaining <= game.factions.num
    }

    def doomPhaseTurnsRemaining : Int = {
        if (!game.doomPhase) return 0
        val facs = game.factions
        val playerCount = facs.num
        val firstIdx = facs.indexOf(game.first)
        val selfIdx = facs.indexOf(self)
        if (selfIdx < 0 || firstIdx < 0) return 0
        var count = 0
        var i = (selfIdx + 1) % playerCount
        while (i != firstIdx && count < playerCount) { count += 1; i = (i + 1) % playerCount }
        count
    }

    def instantDeathImminentForDM : Boolean = {
        val remaining = ritualsTillInstantDeath
        if (remaining == 0) return true
        val playerCount = game.factions.num
        val doomLeft = if (game.doomPhase) doomPhaseTurnsRemaining else playerCount
        (doomLeft + playerCount) >= remaining
    }

    def validGatesForRitual : $[Region] = {
        self.gates.filter { r =>
            val filthHere = game.factions.exists { other =>
                other != self &&
                other.has(TheBrood) &&
                other.at(r).exists(_.uclass == Filth)
            }
            !filthHere
        }
    }

    def maxDoomGain = validGatesForRitual.num + self.goos.num * 3
    def aprxDoomGain = validGatesForRitual.num + self.goos.num * 1.666

    def willActBeforeFaction(current : Faction, f : Faction) : Boolean = {
        if (power == 0)
            return false

        if (current == self)
            return power > 1 && f.power == 0

        if (current == f)
            return !f.allSB

        return factions.indexOf(f) > factions.indexOf(self)
    }

    /* Check if  WW could position lone cultist with no protector at opposite pole within specified turns */
    def wwLoneCultistPolarGate(turns : Int) : Boolean = {
        if (WW.exists && WW.needs(OppositeGate) && WW.active) {
            val oppPole = game.board.starting(WW).but(game.starting(WW)).head
            val cd = oppPole.distanceTo(WW, Cultist)
            val pd = min(oppPole.distanceTo(WW, Monster), oppPole.distanceTo(WW, GOO)) // Should consider Terror here as well?
            !oppPole.riskyForCultists(WW) && cd <= turns && WW.power >= cd && pd > cd
       }
        else
            false
    }

    def ofinale(f : Faction) = (3 * f.doom + 6 * f.gates.num + 5 * (f.es.num + (f match {
        case GC =>
            var p = f.power

            if (f.has(Cthulhu))
                p += 4

            p / 4

        case BG =>
            var p = f.power

            if (f.has(ShubNiggurath))
                p += 8

            if (p < 8)
                0
            else
                2

        case CC =>
            var p = f.power

            if (f.has(Nyarlathotep))
                p += 10

            if (p < 10)
                0
            else
                1 + min(p - 10, game.factions.%(_ != f)./(_.goos.num).sum * 2)

        case YS =>
            var p = f.power

            if (f.has(KingInYellow))
                p += 4

            if (f.has(Hastur))
                p += 10

            if (p < 4)
                0
            else
            if (p < 14)
                1
            else
                2 + (p - 14) / 2

        case SL =>
            var p = f.power

            if (f.has(Tsathoggua))
                p += 8

            if (p < 8)
                0
            else
            if (p < 12)
                1
            else
            if (p < 16)
                2
            else
                3

        case WW =>
            var p = f.power

            if (f.has(RhanTegoth))
                p += 6

            if (f.has(Ithaqua))
                p += 6

            val e = f.needs(AnytimeGainElderSigns).?(3).|(0)

            if (p < 6)
                0 + e
            else
            if (p < 12)
                1 + e
            else
                2 + e

        case OW =>
            var p = f.power

            if (f.has(YogSothoth))
                p += 6

            if (p < 6)
                0
            else
                1

        case AN =>
            var p = f.power

            if (p < 6)
                0
            else
                1

        case TS =>
            var p = f.power

            if (f.has(Glaaki))
                p += 8

            // TombHerds provide free power via Shepherd; Hecatomb multiplies that into doom
            if (f.has(Hecatomb))
                p += math.min(4, f.onMap(TombHerd).num) * 2

            p / 4

        // Round 8 (FB): same pattern as GC — Ghatanothoa is FB's GOO and acts
        // as a power-generating engine via Writhe / Eye Opens / etc. Without
        // this case, FB falls into `case _ => 0` and the bots under-estimate
        // FB's endgame doom potential, allowing FB to ritual unopposed.
        case FB =>
            var p = f.power

            if (f.has(Ghatanothoa))
                p += 4

            p / 4

        // Daemon Sultan (DS)
        case DS =>
            var p = f.power

            if (f.has(AvatarSynthesis))
                p += 8

            if (p < 6)
                0
            else
                1

        // Round 9 (BB): mirror TS pattern — BB's Doom curve via Bastet rituals
        // (Catabolism/Syzygy) is similar to TT's mid-tier engine. Without this
        // case, BB falls into `case _ => 0` and bots under-estimate BB's
        // endgame doom potential, allowing BB to ritual unopposed.
        case BB =>
            var p = f.power

            if (f.has(Bastet))
                p += 6

            p / 4

        case _ =>
            0

    }))) >= 30 * 3

    def eval(a : Action) : $[Evaluation]

    // ────────────────────────────────────────────────────────────────────────
    // Round 8 (FB): Default scoring for the three FB-prompted choices that
    // get asked of *non-FB* factions:
    //
    //   1. FBCyclopeanGazePainUnitAction      — pick which of OUR units gets
    //                                           painted (relocated by CG).
    //   2. FBCyclopeanGazeKillChoiceAction    — pick which of OUR units to
    //                                           lose when CG has no legal pain
    //                                           destination.
    //   3. FBTheEyeOpensChooseCultistAction   — pick which cultist to lose to
    //                                           Eye Opens.
    //
    // Each non-FB bot calls `fbPromptedEvals(a)` from its eval and merges the
    // returned scores into its result. BotFB has its own custom logic for the
    // same actions and does NOT call this helper.
    //
    // Strategy: protect valuable units (GOOs, HighPriest, gate keepers,
    // monsters), prefer to sacrifice cheap/expendable off-gate units. Mirrors
    // BotFB's `FBCyclopeanGazeKillChoiceAction` "don't sacrifice valuable"
    // logic but applied from the painted faction's point of view.
    // ────────────────────────────────────────────────────────────────────────
    def fbPromptedEvals(a : Action) : $[Evaluation] = {
        var r : $[Evaluation] = $
        def add(w : Int, d : String) { r +:= Evaluation(w, d) }

        a.unwrap match {
            case FBCyclopeanGazePainUnitAction(_, _, uRef, _, _, _, _, _) =>
                val u = game.unit(uRef)
                if (u.goo)                              add(-5000, "don't pain own GOO")
                if (u.uclass == HighPriest)             add(-3000, "don't pain own HP")
                if (u.gateKeeper)                       add(-2000, "don't pain own gate keeper")
                if (u.monster)                          add(-1000, "avoid painting own monster")
                if (u.is(Acolyte) && !u.region.ownGate) add( 1000, "pain off-gate acolyte")
                if (u.cultist && !u.region.ownGate)     add(  500, "pain off-gate cultist")
                add(0, "default CG pain target")

            case FBCyclopeanGazeKillChoiceAction(_, _, killRef, _, _, _, _, _) =>
                val k = game.unit(killRef)
                if (k.goo)                              add(-5000, "don't sacrifice own GOO to CG")
                if (k.uclass == HighPriest)             add(-3000, "don't sacrifice own HP to CG")
                if (k.gateKeeper)                       add(-2000, "don't sacrifice own gate keeper to CG")
                if (k.monster)                          add(-1500, "avoid sacrificing own monster to CG")
                if (k.is(Acolyte) && !k.region.ownGate) add( 1000, "sacrifice off-gate acolyte to CG")
                if (k.cultist && !k.region.ownGate)     add(  500, "sacrifice off-gate cultist to CG")
                add(0, "default CG kill choice")

            case FBTheEyeOpensChooseCultistAction(_, _, _, uRef, _) =>
                val u = game.unit(uRef)
                if (u.uclass == HighPriest)             add(-2000, "don't sacrifice HP to eye opens")
                if (u.region.ownGate)                   add(-1500, "keep gate keeper from eye opens")
                if (u.is(Acolyte) && !u.region.ownGate) add( 1000, "lose off-gate acolyte to eye opens")
                add(0, "default eye opens cultist choice")

            // DC Proselytize NEW FLOW (owner spec 2026-08): when DC has chosen to
            // drag from us and we have a CHOICE of which cultist, pick the least
            // valuable — keep High Priests and gate keepers, give up cheap off-gate
            // Acolytes. Mirrors the Eye Opens / CG-kill preference above.
            case DCProselytizeDragAction(_, _, _, cRef, _, _) =>
                val u = game.unit(cRef)
                if (u.uclass == HighPriest)             add(-2000, "don't give up HP to Proselytize")
                if (u.region.ownGate)                   add(-1500, "keep gate keeper from Proselytize")
                if (u.is(Acolyte) && !u.region.ownGate) add( 1000, "give up off-gate acolyte to Proselytize")
                if (u.cultist && !u.region.ownGate)     add(  500, "give up off-gate cultist to Proselytize")
                add(0, "default Proselytize drag choice")

            // ────────────────────────────────────────────────────────────
            // The Invasion (TI): score the two cross-faction prompts that get
            // asked of TI's ENEMIES (self = the enemy being asked, never TI
            // itself — the engine routes these through that enemy's OWN bot,
            // so BotTI.scala can never see them; see BotTI.scala's file
            // header). Mirrors the DC Proselytize precedent immediately above
            // — a faction's own action reaching into another faction's bot.
            //
            //   1. TIBloodOfferingOfferAction / TIBloodOfferingDeclineAction —
            //      offer one of OUR eligible Cultists to TI for a share of an
            //      Elder Sign's Doom. A real trade: we gain Doom now, TI gains
            //      a captured Cultist (progress toward its own Requirement 4)
            //      and might use it against a rival, not us. Only worth it
            //      when the ES value is meaningfully bigger than the Cultist
            //      we're giving up, and never worth handing over a gatekeeper.
            //   2. TIEntropySiphonAskAction — Thousand-Forms-style multi-round
            //      negotiation (rebuilt 2026-11-06, creator reversal of the
            //      original one-shot design): how much Power to offer this
            //      round toward the collective enemy demand, or refuse (-1)
            //      to drop out of the forum. If the forum's offers end up
            //      covering the full demand, every offering enemy actually
            //      loses that Power; if the negotiation fails (time runs out
            //      or the forum can no longer cover it), the WHOLE demand
            //      converts to a Doom penalty that only bites players AHEAD
            //      of TI on Doom — so refusing/offering 0 only costs us if we
            //      are ahead on Doom and the rest of the forum also refuses.
            // ────────────────────────────────────────────────────────────
            case TIBloodOfferingPickSignAction(who, i, _, drawn, _) =>
                val esValue = drawn(i).value
                val eligible = who.cultists.%(u => u.uclass.canBeCaptured(u)).%(_.uclass != MindParasiteCultist)
                val cheapestCost = eligible./(_.uclass.cost).min
                add(esValue * 150 - cheapestCost * 200, "pick which Elder Sign to offer for via Blood Offering")

            case TIBloodOfferingOfferAction(who, ur, i, _, drawn, _) =>
                val u = game.unit(ur)
                val esValue = drawn(i).value
                if (u.gateKeeper)                       add(-3000, "don't offer our gate keeper to TI's Blood Offering")
                if (u.uclass.utype != Cultist)           add(-100000, "only Cultists are eligible for Blood Offering")
                add(esValue * 150 - u.uclass.cost * 200, "trade a Cultist for Doom via Blood Offering")

            case TIBloodOfferingDeclineAction(who, _, _, _) =>
                add(100, "decline TI's Blood Offering: baseline, beats a bad offer")

            case TIEntropySiphonAskAction(total, offers, _, _, who, n, _) =>
                val aheadOfTI = who.doom > TI.doom
                if (total < n + offers./(_.n).sum)     add(-6*6*6*6*6*6, "dont overpay entropy siphon's demand")
                if (n == -1 && !aheadOfTI)              add((4*4*4*4*4*4 * Math.random()).round.toInt, "refuse - not ahead of TI on doom, the doom penalty can't reach us")
                if (n == -1 && aheadOfTI)                add((2*4*4*4*4*4 * Math.random()).round.toInt, "refuse entropy siphon, risk the doom penalty")
                if (n == 0)                              add((3*3*3*3*3*3 * Math.random()).round.toInt, "offer 0 toward entropy siphon")
                if (n > 0 && aheadOfTI)                  add((2*3*3*3*3*3 * Math.random()).round.toInt, "offer power toward entropy siphon to avoid the doom penalty")
                if (n > 0 && !aheadOfTI)                 add((3*3*3*3*2*2 * Math.random()).round.toInt, "offer a little toward entropy siphon")

            // ────────────────────────────────────────────────────────────
            // The Burrowers Beneath (TB): score the cross-faction prompts asked
            // of TB's ENEMIES (self = the enemy being asked, never TB itself —
            // the engine rebinds "self" to the affected enemy partway through
            // these actions' chains, so BotTB.scala never sees them). Mirrors
            // the FB Cyclopean Gaze precedent above — a faction's own ability
            // reaching into another faction's bot. Without these cases every
            // enemy bot fell through to the generic "-1000 unknown" fallback,
            // which ties across every candidate and picks almost at random.
            //
            //   1. TBPsychicShriekRetreatUnitAction — which of OUR units
            //      retreats next (only offered among units that currently
            //      have a legal destination; order can starve a later unit
            //      of its own destination). Protect valuable units, retreat
            //      cheap/off-gate ones first.
            //   2. TBPsychicShriekRetreatDestAction — where that unit goes.
            //      Prefer our own gate, then any free gate, avoid landing on
            //      enemies.
            //   3. TBEnsnareRelocatePickAction — which of OUR units gets
            //      pulled into TB's Head area (only matters when the roll
            //      can't move everyone). Protect valuable units the same way.
            // ────────────────────────────────────────────────────────────
            case TBPsychicShriekRetreatUnitAction(_, _, uRef, _, _, _, _) =>
                val u = game.unit(uRef)
                if (u.goo)                              add(-5000, "don't retreat own GOO first under TB Psychic Shriek")
                if (u.uclass == HighPriest)              add(-3000, "don't retreat own HP first under TB Psychic Shriek")
                if (u.gateKeeper)                        add(-2000, "don't retreat own gate keeper first under TB Psychic Shriek")
                if (u.monster)                           add(-1000, "avoid retreating own monster first under TB Psychic Shriek")
                if (u.is(Acolyte) && !u.region.ownGate)  add( 1000, "retreat off-gate acolyte first under TB Psychic Shriek")
                if (u.cultist && !u.region.ownGate)      add(  500, "retreat off-gate cultist first under TB Psychic Shriek")
                add(0, "default TB psychic shriek retreat-unit choice")

            case TBPsychicShriekRetreatDestAction(_, _, _, dest, _, _, _, _) =>
                if (dest.ownGate)  add(1000, "TB psychic shriek retreat to own gate")
                if (dest.freeGate) add(800, "TB psychic shriek retreat to free gate")
                if (dest.foes.any) add(-800, "avoid retreating into enemy-occupied area under TB psychic shriek")
                add(0, "default TB psychic shriek retreat-dest choice")

            case TBEnsnareRelocatePickAction(_, _, uRef, _, _, _, _, _) =>
                val u = game.unit(uRef)
                if (u.goo)                              add(-5000, "don't send own GOO to TB's Ensnare head area")
                if (u.uclass == HighPriest)              add(-3000, "don't send own HP to TB's Ensnare head area")
                if (u.gateKeeper)                        add(-2000, "don't send own gate keeper to TB's Ensnare head area")
                if (u.monster)                           add(-1000, "avoid sending own monster to TB's Ensnare head area")
                if (u.is(Acolyte) && !u.region.ownGate)  add( 1000, "send off-gate acolyte to TB's Ensnare head area")
                if (u.cultist && !u.region.ownGate)      add(  500, "send off-gate cultist to TB's Ensnare head area")
                add(0, "default TB ensnare relocate-pick choice")

            case _ =>
        }

        r
    }
}
