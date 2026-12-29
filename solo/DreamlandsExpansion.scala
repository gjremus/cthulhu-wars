package cws

import hrf.colmat._
import html._

// ══════════════════════════════════════════════════════════════════════════════
// DREAMLANDS MAP — Citadels, the Bhole, Zoogs
//
//  • The Bhole (1) and the Zoogs (6) are Units of two neutral factions, built like
//    The Watcher (game.neutrals). They are nobody's enemy, but anyone may Battle them.
//  • End of each Doom Phase: the Bhole acts first, then the Zoogs appear
//    (DreamlandsDoomAction -> DreamlandsBholeAction -> DreamlandsZoogAction).
//  • While Zoogs are in an Area nobody Controls its Gate or Lord's Shadow
//    (game.zoogsIn, game.gateUnheld). Yog-Sothoth is not affected.
//  • A player who Controls Gates in all four Citadel Areas of one board wins at once.
//    Game.internalPerform and Game.performContinue ask citadelWin, so every change of
//    Control is seen, whoever caused it.
//  • Battle rules are in Battle.scala: look for BholeFaction, ZoogFaction, versusWild.
//
// State: only the figures' own Areas. Reserve = out of play. Nothing is stored here, and
// every hook does nothing when board.isDreamlandsMap is false.
// ══════════════════════════════════════════════════════════════════════════════

case object BholeUnit extends UnitClass("Bhole", Terror, 0) {
    override def canMove(u : UnitFigure)(implicit game : Game) : Boolean = false
    override def canBeMoved(u : UnitFigure)(implicit game : Game) : Boolean = false
    override def canBattle(u : UnitFigure)(implicit game : Game) : Boolean = true
    override def canCapture(u : UnitFigure)(implicit game : Game) : Boolean = false
    override def canBeCaptured(u : UnitFigure)(implicit game : Game) : Boolean = false
    override def canControlGate(u : UnitFigure)(implicit game : Game) : Boolean = false
    override def canBeRecruited(f : Faction)(implicit game : Game) : Boolean = false
    override def canBeSummoned(f : Faction)(implicit game : Game) : Boolean = false
}

case object ZoogUnit extends UnitClass("Zoog", Monster, 0) {
    override def canMove(u : UnitFigure)(implicit game : Game) : Boolean = false
    override def canBeMoved(u : UnitFigure)(implicit game : Game) : Boolean = true
    override def canBattle(u : UnitFigure)(implicit game : Game) : Boolean = true
    override def canCapture(u : UnitFigure)(implicit game : Game) : Boolean = false
    override def canBeCaptured(u : UnitFigure)(implicit game : Game) : Boolean = false
    override def canControlGate(u : UnitFigure)(implicit game : Game) : Boolean = false
    override def canBeRecruited(f : Faction)(implicit game : Game) : Boolean = false
    override def canBeSummoned(f : Faction)(implicit game : Game) : Boolean = false
}

case object BholeFaction extends NeutralFaction {
    def name = "The Bhole"
    def short = "BH"
    def style = "nt"

    override def abilities = $
    override def baseLibrary = $
    override def requirements(options : $[GameOption]) = $

    val allUnits = $(BholeUnit)

    def strength(units : $[UnitFigure], opponent : Faction)(implicit game : Game) : Int =
        neutralStrength(units, opponent) + units(BholeUnit).not(Zeroed).num * 6
}

case object ZoogFaction extends NeutralFaction {
    def name = "The Zoogs"
    def short = "ZG"
    def style = "nt"

    override def abilities = $
    override def baseLibrary = $
    override def requirements(options : $[GameOption]) = $

    val allUnits = 6.times(ZoogUnit)

    def strength(units : $[UnitFigure], opponent : Faction)(implicit game : Game) : Int =
        neutralStrength(units, opponent)
}

// End of the Doom Phase. `then` is whatever follows it.
case class DreamlandsDoomAction(then : ForcedAction) extends ForcedAction
case class DreamlandsBholeAction(roll : Int, then : ForcedAction) extends ForcedAction
case class DreamlandsZoogsAction(then : ForcedAction) extends ForcedAction
case class DreamlandsZoogAction(roll : Int, rolled : $[Int], then : ForcedAction) extends ForcedAction

// Necrophagy against Zoogs: a Ghoul takes the reflected Pain.
case class DreamlandsGhoulRetreatAction(self : Faction, u : UnitRef, r : Region) extends ForcedAction

object DreamlandsExpansion extends Expansion {
    private val bholeName = "The Bhole".styled("nt")
    private val zoogsName = "The Zoogs".styled("nt")
    private val shadowName = "Lord's Shadow".styled(TI)

    // ── WORKING CHOICES (the wiki does not settle these; change them only here) ──

    // A Bhole that shares its Area with only Yog-Sothoth or only a Lord's Shadow treats it
    // as a Gate: it acts there and does not roll.
    def bholeSeesGate(r : Region)(implicit game : Game) : Boolean =
        game.gates.has(r) || yogs(r).any || game.tiLordsShadowRegions.has(r)

    // Nobody, The Invasion included, Controls a Lord's Shadow in an Area with Zoogs.
    val zoogsCoverShadows : Boolean = true

    // Building a Gate in an Area with Zoogs is allowed. Nobody Controls it until they leave.
    val buildAmongZoogs : Boolean = true

    // (Tcho-Tcho's requirement 4 accepts any Controlled Gate: isDreamlandsMap in FactionTT.scala.)

    // ── Queries ────────────────────────────────────────────────────────────
    def wild(f : Faction) : Boolean = f == BholeFaction || f == ZoogFaction

    def citadels(implicit game : Game) : $[Region] =
        (game.board.underworldCitadels.values.$ ++ game.board.surfaceCitadels.values.$).distinct

    private def halves(implicit game : Game) : $[(String, $[Region])] = $(
        ("Underworld", game.board.underworldCitadels.values.$.distinct),
        ("Surface", game.board.surfaceCitadels.values.$.distinct)
    )

    private def yogs(r : Region)(implicit game : Game) : $[UnitFigure] =
        factions./~(_.unitGate).%(_.region == r)

    // Control of a Gate in an Area right now: Yog-Sothoth, a Lord's Shadow, or a built Gate
    // with its Controlling Unit on it.
    def controlsGateIn(f : Faction, r : Region)(implicit game : Game) : Boolean =
        f.unitGate.exists(_.region == r) ||
        game.tiShadowController(r).has(f) ||
        (game.gates.has(r) && f.gates.has(r) && f.at(r).exists(_.onGate) && game.gateUnheld(r).not)

    def citadelWin(implicit game : Game) : |[Continue] =
        if (game.board.isDreamlandsMap.not)
            None
        else {
            val wins = halves./~{ case (name, l) => (l.num == 4).??(factions.%(f => l.forall(r => controlsGateIn(f, r)))./(f => (f, name))) }

            if (wins.none)
                None
            else {
                wins.foreach { case (f, name) =>
                    f.log("Controls Gates in all four Citadel Areas of the", name, "and wins")
                }
                |(GameOver(wins.map(_._1).distinct))
            }
        }

    // ── Changes ────────────────────────────────────────────────────────────
    private def put(u : UnitFigure, r : Region)(implicit game : Game) {
        game.fbSuppressCGForPlacement = true
        u.region = r
        game.fbSuppressCGForPlacement = false
        u.onGate = false
        u.health = Alive
    }

    // Everyone loses Control of the Gate and the Lord's Shadow in an Area with Zoogs. The Area
    // does not go into `abandoned`, so Control is regained the normal way once they are gone.
    def stripZoogGate(r : Region)(implicit game : Game) {
        if (game.zoogsIn(r))
            factions.foreach { f =>
                val shadowOnly = f == TI && game.tiLordsShadowRegions.has(r) && f.at(r).%(_.onGate).none

                if (f.gates.has(r) && (shadowOnly.not || zoogsCoverShadows)) {
                    f.gates = f.gates.but(r)
                    f.log("had to Abandon the", shadowOnly.?(shadowName).|("Gate"), "in", r, "to", zoogsName)
                }

                f.at(r).%(u => u.onGate && u.uclass != YogSothoth).foreach(_.onGate = false)
            }
    }

    def stripZoogGates()(implicit game : Game) {
        if (game.board.isDreamlandsMap)
            ZoogFaction.units./(_.region).distinct.%(_.onMap).foreach(stripZoogGate)
    }

    // A Zoog Moved to a non-Citadel Area is Eliminated.
    def cullZoogs()(implicit game : Game) {
        if (game.board.isDreamlandsMap)
            ZoogFaction.units.%(_.region.onMapOrMoon).%!(u => citadels.has(u.region)).foreach { u =>
                log(u, "was", "Eliminated".styled("kill"), "in", u.region, "outside the Citadels")
                game.eliminate(u)
            }
    }

    // The Bhole destroys every Gate in its Area and Eliminates the Controlling Units.
    private def attack(r : Region)(implicit game : Game) {
        val yog = yogs(r)
        val gate = game.gates.has(r)
        val keepers = factions./~(_.at(r).%(_.onGate)).diff(yog)

        // Before the Gate is touched: The Invasion is paid only for a Shadow it Controls.
        // Portents without a Shadow are not affected.
        if (game.tiLordsShadowRegions.has(r))
            game.tiGateDestroyed(r, bholeName, craterRule = true)

        if (gate || keepers.any)
            log(bholeName, "destroyed the Gate in", r)
        else
        if (yog.none && game.tiLordsShadowRegions.has(r).not && factions.exists(_.gates.has(r)).not)
            log(bholeName, "found no Gate in", r)

        (keepers ++ yog).foreach { u =>
            log(u, "was", "Eliminated".styled("kill"), "by", bholeName)
            game.eliminate(u)
        }

        // Every record of a Gate in this Area.
        factions.foreach { f =>
            f.gates = f.gates.but(r)
            f.abandoned = f.abandoned.but(r)
            f.at(r).foreach(_.onGate = false)
        }
        game.gates = game.gates.but(r)
        game.chaosGateRegions = game.chaosGateRegions.but(r)
        game.csPrismaticWellRegions = game.csPrismaticWellRegions.but(r)
        game.tbSBR4Gates = game.tbSBR4Gates.but(r)
        if (game.azathothAwakenGateRegion.has(r))
            game.azathothAwakenGateRegion = None

        if (game.setup.has(YS))
            YSExpansion.awardPassion()
    }

    private def zoogsOut(implicit game : Game) : $[UnitFigure] =
        ZoogFaction.units.%(_.region == ZoogFaction.reserve)

    // ── Hooks ──────────────────────────────────────────────────────────────
    override def afterAction()(implicit game : Game) {
        cullZoogs()
        stripZoogGates()
    }

    def perform(action : Action, soft : VoidGuard)(implicit game : Game) : Continue = action @@ {
        case StartAction =>
            game.board.bholeStartArea.foreach(r => BholeFaction.units.foreach(put(_, r)))
            UnknownContinue

        // ── The Bhole ──────────────────────────────────────────────────────
        case DreamlandsDoomAction(then) =>
            val bhole = BholeFaction.units.only
            val home = game.board.bholeStartArea.get

            if (bhole.region.onMap.not) {
                put(bhole, home)
                log("A new", "Bhole".styled("nt"), "appeared in", home)
                attack(home)
                Force(DreamlandsZoogsAction(then))
            }
            else
            if (bholeSeesGate(bhole.region)) {
                attack(bhole.region)
                Force(DreamlandsZoogsAction(then))
            }
            else
                RollD6(_ => bholeName + " moves to a Citadel", x => DreamlandsBholeAction(x, then))

        case DreamlandsBholeAction(roll, then) =>
            val r = game.board.underworldCitadels(roll)

            put(BholeFaction.units.only, r)
            log(bholeName, "rolled", "[" + roll.styled("power") + "]", "and moved to", r)
            attack(r)

            Force(DreamlandsZoogsAction(then))

        // ── Zoogs ──────────────────────────────────────────────────────────
        case DreamlandsZoogsAction(then) =>
            val n = zoogsOut.num

            if (n == 0)
                Force(then)
            else
                RollD6(_ => "Zoog die (1 of " + n + ")", x => DreamlandsZoogAction(x, $, then))

        case DreamlandsZoogAction(roll, rolled, then) =>
            val all = rolled :+ roll
            val out = zoogsOut

            if (all.num < out.num)
                RollD6(_ => "Zoog die (" + (all.num + 1) + " of " + out.num + ")", x => DreamlandsZoogAction(x, all, then))
            else {
                log("Zoog dice:", all./(_.styled("power")).mkString(" "))

                out.zip(all).foreach { case (u, n) => put(u, game.board.surfaceCitadels(n)) }

                all./(game.board.surfaceCitadels).distinct.foreach { r =>
                    val n = all.count(x => game.board.surfaceCitadels(x) == r)
                    log(n.styled("highlight"), "Zoog".s(n).styled("nt"), "appeared in", r)
                }

                stripZoogGates()

                Force(then)
            }

        // ── Necrophagy ─────────────────────────────────────────────────────
        case DreamlandsGhoulRetreatAction(self, u, r) =>
            game.battle.get.retreat(u, r)
            log(u, "retreated to", r)
            Force(BattleProceedAction(PostBattlePhase))

        case _ => UnknownContinue
    }
}

// Bot help for every bot (BotX.askE and Bot3.askE). No effect on other maps. The bots
// themselves never attack neutral Units, so the few Battles worth it are chosen here.
object DreamlandsBots {
    private def halves(implicit game : Game) : $[$[Region]] =
        $(game.board.underworldCitadels.values.$.distinct, game.board.surfaceCitadels.values.$.distinct)

    private def held(f : Faction, l : $[Region])(implicit game : Game) : Int =
        l.count(r => DreamlandsExpansion.controlsGateIn(f, r))

    // Controlling this Area as well would give f all four Citadels of a board.
    private def lastCitadel(f : Faction, r : Region)(implicit game : Game) : Boolean =
        halves.exists(l => l.num == 4 && l.has(r) && l.but(r).forall(c => DreamlandsExpansion.controlsGateIn(f, c)))

    private def keeper(f : Faction, r : Region)(implicit game : Game) : Boolean = f.at(r).exists(_.canControlGate)

    private def wins(a : Action)(implicit game : Game) : Boolean = a.unwrap match {
        case ControlGateAction(f, r, _, _) => lastCitadel(f, r)
        case BuildGateAction(f, r) => lastCitadel(f, r) && keeper(f, r) && game.gateControlBlockers(r).none
        case _ => false
    }

    // Battles worth more than anything the bots would do instead, best first.
    private def urgency(a : Action)(implicit game : Game) : Int = a.unwrap match {
        // Clear Zoogs off a Gate this bot can take.
        case AttackAction(f, r, ZoogFaction, _) if game.gates.has(r) && keeper(f, r) && f.strength(f.at(r), ZoogFaction) >= 2 * ZoogFaction.at(r).num =>
            lastCitadel(f, r).?(1000).|(100)
        // Drive the Bhole off this bot's own Gate.
        case AttackAction(f, r, BholeFaction, _) if f.gates.has(r) && f.at(r).num >= 4 && f.strength(f.at(r), BholeFaction) >= 6 =>
            50
        // An enemy is one Citadel from winning.
        case AttackAction(f, r, e, _) if e.real && f.strength(f.at(r), e) >= e.strength(e.at(r), f) && f.strength(f.at(r), e) >= 2 &&
            halves.exists(l => l.has(r) && held(e, l) >= 3 && DreamlandsExpansion.controlsGateIn(e, r)) =>
            500 + f.strength(f.at(r), e)
        case _ => 0
    }

    private def pointless(a : Action)(implicit game : Game) : Boolean = a.unwrap match {
        case AttackAction(_, _, f, _) => DreamlandsExpansion.wild(f)
        case AvatarAction(_, _, _, f) => DreamlandsExpansion.wild(f)
        // Nobody would Control it, or it is destroyed at the end of the Doom Phase.
        case BuildGateAction(_, r) => game.zoogsIn(r) || BholeFaction.at(r).any
        case TIPortendAction(r) => game.zoogsIn(r) || BholeFaction.at(r).any
        case ChaosGateSBPlaceAction(_, r) => game.zoogsIn(r) || BholeFaction.at(r).any
        case CreateGateWithWallAction(_, r) => game.zoogsIn(r) || BholeFaction.at(r).any
        case AnimateMatterMoveAction(_, _, r) => game.zoogsIn(r) || BholeFaction.at(r).any
        case BeyondOneAction(f, o, _, r) => (game.zoogsIn(r) || BholeFaction.at(r).any) && f.gates.has(o)
        case _ => false
    }

    def adjust(actions : $[Action])(implicit game : Game) : $[Action] =
        if (game.board.isDreamlandsMap.not || actions.num < 2)
            actions
        else {
            val win = actions.%(wins)
            val battles = actions.%(a => urgency(a) > 0)

            if (win.any)
                win.take(1)
            else
            if (battles.any)
                $(battles.maxBy(urgency))
            else {
                val kept = actions.%(a => pointless(a).not)

                if (kept.any) kept else actions
            }
        }
}
