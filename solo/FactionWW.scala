package cws

import hrf.colmat._

import html._


case object Wendigo extends FactionUnitClass(WW, "Wendigo", Monster, 1)
case object GnophKeh extends FactionUnitClass(WW, "Gnoph-Keh", Monster, 4)
case object RhanTegoth extends FactionUnitClass(WW, "Rhan Tegoth", GOO, 6)
case object Ithaqua extends FactionUnitClass(WW, "Ithaqua", GOO, 6)

// FACTION POWER — use .has(), NOT blocked by Moonbeast or Elder Thing
case object Hibernate extends FactionSpellbook(WW, "Hibernate")
// GOO UNIQUE POWER — use .has(), blocked by Elder Thing, NOT by Moonbeast
case object Eternal extends FactionSpellbook(WW, "Eternal") with BattleSpellbook
// GOO UNIQUE POWER — use .has(), blocked by Elder Thing, NOT by Moonbeast
case object Ferox extends FactionSpellbook(WW, "Ferox")

// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object Cannibalism extends FactionSpellbook(WW, "Cannibalism") with BattleSpellbook
// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object Howl extends FactionSpellbook(WW, "Howl") with BattleSpellbook
// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object Berserkergang extends FactionSpellbook(WW, "Berserkergang") with BattleSpellbook
// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object ArcticWind extends FactionSpellbook(WW, "Arctic Wind")
// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object IceAge extends FactionSpellbook(WW, "Ice Age")
// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object Herald extends FactionSpellbook(WW, "Herald of the Outer Gods")

case object FirstPlayer extends Requirement("Starting Player")
case object OppositeGate extends Requirement("Opposite Gate")
case object AnotherFactionAllSpellbooks extends Requirement("Another Faction All Spellbooks")
case object AnytimeGainElderSigns extends Requirement("Anytime Spellbook")
case object AwakenRhanTegoth extends Requirement("Awaken Rhan Tegoth")
case object AwakenIthaqua extends Requirement("Awaken Ithaqua")


case object WW extends Faction { f =>
    def name = "Windwalker"
    def short = "WW"
    def style = "ww"

    override def abilities = $(Hibernate, Eternal, Ferox)
    override def baseLibrary = $(Cannibalism, Howl, Berserkergang, ArcticWind, IceAge, Herald)
    override def requirements(options : $[GameOption]) = $(FirstPlayer, OppositeGate, AnotherFactionAllSpellbooks, AnytimeGainElderSigns, AwakenRhanTegoth, AwakenIthaqua)

    val allUnits =
        1.times(Ithaqua) ++
        1.times(RhanTegoth) ++
        4.times(GnophKeh) ++
        4.times(Wendigo) ++
        6.times(Acolyte)

    override def awakenCost(u : UnitClass, r : Region)(implicit game : Game) = u @@ {
        case RhanTegoth => game.board.starting(f).has(r).?(6)
        case Ithaqua => (game.board.starting(f).has(r) && game.allGates.has(r) && game.neverAwakened(f, AwakenRhanTegoth).not).?(6)
    }

    override def summonCost(u : UnitClass, r : Region)(implicit game : Game) = u @@ {
        case GnophKeh => f.pool(GnophKeh).num
        case _ => u.cost
    }

    def strength(units : $[UnitFigure], opponent : Faction)(implicit game : Game) : Int =
        units(Wendigo).num * 1 +
        units(GnophKeh).num * 3 +
        units(RhanTegoth).not(Zeroed).num * 3 +
        units(Ithaqua).not(Zeroed).num * ((opponent.doom + 1) / 2) +
        neutralStrength(units, opponent)
}


case class HibernateMainAction(self : Faction, n : Int) extends OptionFactionAction(Hibernate.styled(self) + " for extra " + n.power) with MainQuestion

case class IceAgeMainAction(self : WW, l : $[Region]) extends OptionFactionAction(IceAge) with MainQuestion with Soft
case class IceAgeAction(self : WW, r : Region) extends BaseFactionAction("" + IceAge + " region", r)

case class ArcticWindAction(self : WW, o : Region, u : UnitRef, r : Region) extends ForcedAction

case class AnytimeGainElderSignsMainAction(self : WW) extends OptionFactionAction("Anytime Spellbook".styled(self)) with MainQuestion with Soft with PowerNeutral
case class AnytimeGainElderSignsDoomAction(self : WW) extends OptionFactionAction("Anytime Spellbook".styled(self)) with DoomQuestion with Soft with PowerNeutral
// Truly-anytime entry: injected into every menu via Game.extraActions (like View Elder Signs /
// Unspeakable Oath), so WW can take its Anytime Spellbook in any phase and out of turn.
case class AnytimeGainElderSignsOutOfTurnAction(self : WW) extends BaseFactionAction("Anytime Spellbook".styled(self), "Anytime Spellbook".styled(self)) with Soft
case class AnytimeGainElderSignsAction(self : WW, n : Int, next : ForcedAction) extends BaseFactionAction("Anytime Spellbook".styled(self), "Get spellbook and " + n.es) with OutOfTurn


object WWExpansion extends Expansion {
    override def triggers()(implicit game : Game) {
        val f = WW
        val o = game.board.starting(f).but(game.starting(f)).only
        f.satisfyIf(OppositeGate, "Gate exists in " + o.name, game.allGates.has(o))
    }

    def perform(action : Action, soft : VoidGuard)(implicit game : Game) = action @@ {
        // ACTIONS
        case MainAction(f : WW) if f.active.not =>
            implicit val asking = Asking(f)

            game.reveals(f)

            if (f.needs(AnytimeGainElderSigns))
                if (f.doom + f.es./(_.value).sum + f.enemies.%(_.hasAllSB).num.upTo(3) * 3 >= 30)
                    if (f.unfulfilled.num == 1 || f.enemies.%(_.hasAllSB).none)
                        + AnytimeGainElderSignsMainAction(f)

            + NextPlayerAction(f).as("Skip")

            asking

        case MainAction(f : WW) if f.acted =>
            implicit val asking = Asking(f)

            game.controls(f)

            if (f.hasAllSB)
                game.battles(f)

            game.reveals(f)

            if (f.needs(AnytimeGainElderSigns))
                if (f.doom + f.es./(_.value).sum + f.enemies.%(_.hasAllSB).num.upTo(3) * 3 >= 30)
                    if (f.unfulfilled.num == 1 || f.enemies.%(_.hasAllSB).none)
                        + AnytimeGainElderSignsMainAction(f)

            + NextPlayerAction(f).as("Skip")

            asking

        case MainAction(f : WW) =>
            implicit val asking = Asking(f)

            if (f.can(Hibernate))
                // Nov 2026: The Watcher (NeutralFaction, excluded from f.enemies) is a distinct
                // enemy GOO type too when awake/on-board — count it alongside the normal factions.
                + HibernateMainAction(f, min(f.power, f.enemies./~(_.goos.distinctBy(_.uclass)).num + (game.board.isYuggothMap && TheWatcherFaction.goos.any).??(1)))

            game.moves(f)

            game.captures(f)

            game.recruits(f)

            game.battles(f)

            game.controls(f)

            game.builds(f)

            game.summons(f)

            game.awakens(f)

            game.independents(f)

            if (f.needs(AnytimeGainElderSigns))
                + AnytimeGainElderSignsMainAction(f)

            if (f.can(IceAge))
                areas.%(r => f.iceAge.?(_ == r).not).%(f.affords(1)).some.foreach { l =>
                    + IceAgeMainAction(f, l)
                }

            game.neutralSpellbooks(f)

            game.libraryActions(f)

            game.highPriests(f)

            game.reveals(f)

            game.endTurn(f)(f.battled.any)

            asking

        // AWAKEN
        case AwakenedAction(self, RhanTegoth, r, cost) =>
            self.satisfy(AwakenRhanTegoth, "Awaken Rhan Tegoth")

            EndAction(self)

        case AwakenedAction(self, Ithaqua, r, cost) =>
            if (game.gates.has(r) || game.tiLordsShadowRegions.has(r)) {
                // The Invasion (TI): a Lord's Shadow or Portent Area in `r` is tracked
                // separately from the bare global gate list (game.gates never includes
                // Lord's Shadow regions — see FactionTI.scala's creation sites). The one
                // canonical hook grants the destruction reward and cleans up TI's tracking
                // sets; it MUST run before the gate lists below are stripped.
                game.tiGateDestroyed(r, Ithaqua.styled(self))

                game.gates :-= r
                game.chaosGateRegions = game.chaosGateRegions.but(r)

                factions.foreach { e =>
                    e.gates :-= r
                    e.at(r).foreach(_.onGate = false)
                }

                self.log("destroyed gate in", r)
            }
            else {
                val u = factions./~(_.unitGate).%(_.region == r).only

                game.tiFuryFilter(self, $(u)).foreach { u =>
                    game.eliminate(u)

                    self.log("eliminated", u, "in", r)
                }
            }

            self.satisfy(AwakenIthaqua, "Awaken Ithaqua")

            EndAction(self)

        // HIBERNATE
        case HibernateMainAction(self, n) =>
            self.power += n
            self.hibernating = true
            self.active = false
            self.log("hibernated", (n != 0).??("for extra " + n.power))
            EndAction(self)

        // ICE AGE
        case IceAgeMainAction(self, l) =>
            Ask(self).each(l)(r => IceAgeAction(self, r)).cancel

        case IceAgeAction(self, r) =>
            self.power -= 1
            self.iceAge = |(r)
            game.anyIceAge = true
            self.payTax(r)

            // Round 8 Bug 33/54: record Ice Age region for Cyclopean Gaze.
            // Ice Age places a token without moving WW units (snapshot delta = 0),
            // but CG should fire if the region has FB Revenants/Ghatanothoa and WW units.
            // Recorded here (not in FBExpansion) because WWExpansion handles IceAgeAction
            // before FBExpansion in the expansion dispatch order.
            // Bug 54: now appends to the unified fbCyclopeanGazeActionRegions list.
            if (game.factions.has(FB))
                game.fbCyclopeanGazeActionRegions :+= r

            self.log("started", IceAge, "in", r)
            EndAction(self)

        // ARCTIC WIND
        case MovedAction(self : WW, u, o, r) if u.uclass == Ithaqua && self.can(ArcticWind) && r.glyph != MoonGlyph =>
            Ask(self)
                .each(self.at(o).not(Moved).%(_.canMove).sortA)(u => ArcticWindAction(self, o, u, r).as(u.ref.full, "from", o)(ArcticWind, "to", r))
                .done(MoveContinueAction(self, true))

        case ArcticWindAction(self, o, u, r) =>
            u.region = r
            u.onGate = false
            u.add(Moved)
            log(u, "followed with", ArcticWind)
            MovedAction(self, self.goo(Ithaqua), o, r)

        // ANYTIME
        case AnytimeGainElderSignsMainAction(self) =>
            Ask(self).add(AnytimeGainElderSignsAction(self, min(3, self.enemies.%(_.hasAllSB).num), PreMainAction(self))).cancel

        case AnytimeGainElderSignsDoomAction(self) =>
            Ask(self).add(AnytimeGainElderSignsAction(self, min(3, self.enemies.%(_.hasAllSB).num), DoomAction(self))).cancel

        case AnytimeGainElderSignsOutOfTurnAction(self) =>
            println("[WW-ANYTIME] OOT-entry by " + self + " needs=" + self.needs(AnytimeGainElderSigns) + " unfulfilled=" + self.unfulfilled.num + " sb=" + self.spellbooks.num + " lib=" + self.library.num)
            Ask(self).add(AnytimeGainElderSignsAction(self, min(3, self.enemies.%(_.hasAllSB).num), OutOfTurnReturn)).cancel

        case AnytimeGainElderSignsAction(self, n, next) =>
            println("[WW-ANYTIME] gain BEGIN n=" + n + " nextIsOOT=" + (next == OutOfTurnReturn) + " unfulfilled=" + self.unfulfilled.num + " sb=" + self.spellbooks.num + " lib=" + self.library.num)
            self.satisfy(AnytimeGainElderSigns, "Anytime Spellbook", n)
            next match {
                case OutOfTurnReturn =>
                    // OUT OF TURN: do NOT route through CheckSpellbooksAction here. Its award ask
                    // attaches an OutOfTurnRefresh that wedges the out-of-turn flow (observed live:
                    // menus died right after "-> CheckSpellbooksAction"). Instead offer the book
                    // choice directly (a plain Ask renders fine out of turn) and grant via
                    // SpellbookAction, returning through OutOfTurnReturn (DragonAscending shape).
                    val bs = (self.library.%!(self.has) ++ game.neutralSpellbooks).diff(self.ignorePerInstant)
                    println("[WW-ANYTIME] OOT award: offering " + bs.num + " book(s)")
                    if (bs.num == 0) Force(OutOfTurnReturn)
                    else Ask(self).each(bs)(b => SpellbookAction(self, b, OutOfTurnReturn))
                case _ =>
                    println("[WW-ANYTIME] in-turn -> CheckSpellbooksAction(next)")
                    CheckSpellbooksAction(next)
            }

        // ...
        case _ => UnknownContinue
    }
}
