package cws

import hrf.colmat._

import html._


case object UnMan extends FactionUnitClass(AN, "Un-Man", Monster, 3)
case object Reanimated extends FactionUnitClass(AN, "Reanimated", Monster, 4) {
    def alone(u : UnitFigure)(implicit game : Game) = u.faction.can(Brainless) && u.faction.at(u.region).not(Reanimated).none
    override def canMove(u : UnitFigure)(implicit game : Game) = alone(u).not
    override def canBattle(u : UnitFigure)(implicit game : Game) = alone(u).not
    override def canCapture(u : UnitFigure)(implicit game : Game) = alone(u).not
}
case object Yothan extends FactionUnitClass(AN, "Yothan", Terror, 6)
case object Cathedral extends FactionUnitClass(AN, "Cathedral", Building, 4) {
    override def canMove(u : UnitFigure)(implicit game : Game) : Boolean = false
    override def canBeMoved(u : UnitFigure)(implicit game : Game) : Boolean = false
    override def canCapture(u : UnitFigure)(implicit game : Game) : Boolean = u.faction.can(HolyGround)
    // A Cathedral is a BUILDING, not a combatant Unit, until Holy Ground is earned.
    // (With Holy Ground it counts as a GOO Unit only in the Action Phase — but every
    // battle happens in the Action Phase, so gating on HolyGround alone is correct here.)
    // Without this override canBattle defaults to true, which let a pre-Holy-Ground
    // Cathedral both enable an "attack" on its own and be pulled into battle as a
    // phantom combatant. See also the BattleStart exemption in Battle.scala.
    override def canBattle(u : UnitFigure)(implicit game : Game) : Boolean = u.faction.can(HolyGround)
}

// FACTION POWER — use .has(), NOT blocked by Moonbeast or Elder Thing
case object Dematerialization extends FactionSpellbook(AN, "Dematerialization")

// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object Festival extends FactionSpellbook(AN, "Festival")
// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object Brainless extends FactionSpellbook(AN, "Brainless")
// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object Extinction extends FactionSpellbook(AN, "Extinction")
// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object UnholyGround extends FactionSpellbook(AN, "Unholy Ground") with BattleSpellbook
// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object Consecration extends FactionSpellbook(AN, "Consecration")
// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object WorshipServices extends FactionSpellbook(AN, "Worship Services")

// ALT ANCIENTS spellbooks (replacements for UnholyGround, Consecration, WorshipServices)
case object HolyGround extends FactionSpellbook(AN, "Holy Ground")
case object Sanguinessence extends FactionSpellbook(AN, "Sanguinessence")
case object Crusade extends FactionSpellbook(AN, "Crusade")

case object CathedralWW extends Requirement("Cathedral in Area with ||| Glyph")
case object CathedralOO extends Requirement("Cathedral in Area with (*) Glyph")
case object CathedralAA extends Requirement("Cathedral in Area with /^\\ Glyph")
case object CathedralNG extends Requirement("Cathedral in Area without Glyph")
case object GiveWorstMonster extends Requirement("Give enemies lowest cost monster")
case object GiveBestMonster extends Requirement("Give enemies highest cost monster")


case object AN extends Faction { f =>
    def name = "The Ancients"
    def short = "AN"
    def style = "an"

    val extinct = Extinct(f)

    override def abilities = $(Dematerialization)
    override def baseLibrary = $(Festival, Brainless, Extinction, UnholyGround, Consecration, WorshipServices)
    override def requirements(options : $[GameOption]) = $(CathedralAA, CathedralOO, CathedralWW, CathedralNG, GiveWorstMonster, GiveBestMonster)

    def cathedralCost(r : Region)(implicit game : Game) : Int = 1 + game.board.connected(r).intersect(game.cathedrals).any.??(2)

    // ── Cathedral = Building, not Unit (until Holy Ground) ──────────────────────
    // Single source of truth for "does an AN Cathedral currently count as a Unit?".
    // Per the Holy Ground card, a Cathedral only becomes a (GOO) Unit while Holy
    // Ground is earned AND only during the Action Phase; otherwise it is a Building
    // and must be ignored by anything that reasons about "units in an area" (battle
    // participation, "area with No Units", unit-targeting effects, etc.).
    def cathedralCountsAsUnit(implicit game : Game) : Boolean = AN.can(HolyGround) && game.inActionPhase
    // True for any figure that counts as a Unit right now — i.e. everything except a
    // Cathedral that is currently just a Building. Only AN has Building-type figures,
    // so this is a no-op (always true) for every other faction's units.
    def figureIsUnit(u : UnitFigure)(implicit game : Game) : Boolean =
        // FM Screaming Wall is a Building-only Building (never a Unit) — same treatment as a
        // dormant Cathedral, so it does not block Pain retreats (reports r_PJ07n_Fq).
        if (u.uclass == ScreamingWall) false else (u.uclass != Cathedral || cathedralCountsAsUnit)
    // A faction's figures in a region that currently count as Units — i.e. dropping any
    // AN Cathedral that is still just a Building. For every non-AN faction (and for AN once
    // Holy Ground is earned in the Action Phase) this is exactly f.at(r), so callers can use
    // it in "units in area" / unit-targeting contexts as a strict no-op except for a dormant
    // Cathedral. Only AN has Building figures, so no other faction's units are ever dropped.
    def unitsAt(f : Faction, r : Region)(implicit game : Game) : $[UnitFigure] = f.at(r).%(u => figureIsUnit(u))

    val allUnits =
        4.times(Cathedral) ++
        3.times(Yothan) ++
        3.times(Reanimated) ++
        3.times(UnMan) ++
        6.times(Acolyte)

    override def summonCost(u : UnitClass, r : Region)(implicit game : Game) = u match {
        case UnMan => f.can(Festival).?(0).|(3)
        case Reanimated => f.can(Brainless).?(1).|(4)
        case Yothan => f.can(Extinction).?(3).|(6)
        case _ => u.cost
    }

    override def canAwakenIGOO(r : Region)(implicit game : Game) : Boolean = this.gates.has(r) && game.cathedrals.num == 4

    def strength(units : $[UnitFigure], opponent : Faction)(implicit game : Game) : Int =
        units(Reanimated).num * 2 +
        units(Yothan).num * 7 +
        neutralStrength(units, opponent)
}


case class GiveWorstMonsterMainAction(self : AN) extends OptionFactionAction("Give enemies lowest cost monster") with MainQuestion
case class GiveWorstMonsterContinueAction(self : AN, rest : $[Faction]) extends ForcedAction
case class GiveWorstMonsterSelectMonsterAction(self : Faction, f : AN, uc : UnitClass, l : $[Region], rest : $[Faction]) extends BaseFactionAction("Summon monster for free", uc.styled(self))
case class GiveWorstMonsterAskAction(self : Faction, f : AN, uc : UnitClass, r : Region, rest : $[Faction]) extends BaseFactionAction("Summon a " + uc + " for free at", r)

case class GiveBestMonsterMainAction(self : AN) extends OptionFactionAction("Give enemies highest cost monster") with MainQuestion
case class GiveBestMonsterContinueAction(self : AN, l : $[Faction]) extends ForcedAction
case class GiveBestMonsterSelectMonsterAction(self : Faction, f : AN, uc : UnitClass, l : $[Region], rest : $[Faction]) extends BaseFactionAction("Summon monster for free", uc.styled(self))
case class GiveBestMonsterAskAction(self : Faction, f : AN, uc : UnitClass, r : Region, rest : $[Faction]) extends BaseFactionAction("Summon a " + uc + " for free at", r)

case class BuildCathedralMainAction(self : AN, l : $[Region]) extends OptionFactionAction("Build " + "Cathedral".styled(AN)) with MainQuestion with Soft
case class BuildCathedralAction(self : AN, r : Region) extends BaseFactionAction(implicit g => "Build cathedral" + g.forNPowerWithTax(r, self, AN.cathedralCost(r)) + " in", r)

case class FestivalUnManSummonAction(self : AN, f : Faction) extends BaseFactionAction("UnMen".styled(AN) + " gave power to another faction", "" + f + " gets " + 1.power)

case class DematerializationDoomAction(self : Faction) extends OptionFactionAction(Dematerialization) with DoomQuestion with Soft with PowerNeutral
case class DematerializationFromRegionAction(self : Faction, o : Region) extends BaseFactionAction("" + Dematerialization + " from", o) with Soft
case class DematerializationToRegionAction(self : Faction, o : Region, r : Region) extends BaseFactionAction("" + Dematerialization + " from " + o + " to", r) with Soft
case class DematerializationMoveUnitAction(self : Faction, o : Region, r : Region, uc : UnitClass) extends BaseFactionAction("" + Dematerialization + " from " + o + " to " + r, uc.styled(self))
case class DematerializationDoneAction(self : Faction) extends BaseFactionAction(None, "Done")


object ANExpansion extends Expansion {
    override def eliminate(u : UnitFigure)(implicit game : Game) {
        if (u.uclass == Cathedral) {
            game.cathedrals = game.cathedrals.but(u.region)
        }
        if (u.uclass == Yothan && u.faction.can(Extinction)) {
            u.region = AN.extinct
            u.state = $
            log(Yothan, "was removed from the game permanently due to", Extinction)
        }
    }

    def perform(action : Action, soft : VoidGuard)(implicit game : Game) = action @@ {
        // DOOM
        case DoomAction(f : AN) =>
            implicit val asking = Asking(f)

            game.rituals(f)

            if (f.can(Dematerialization))
                + DematerializationDoomAction(f)

            game.reveals(f)

            game.highPriests(f)

            game.hires(f)

            game.recruitsWhateley(f)

            game.motherOfMonsters(f)

            game.doomDone(f)

            asking

        // ACTIONS
        case MainAction(f : AN) if f.active.not =>
            UnknownContinue

        case MainAction(f : AN) if f.acted =>
            UnknownContinue

        case MainAction(f : AN) =>
            implicit val asking = Asking(f)

            game.moves(f)

            game.captures(f)

            game.recruits(f)

            game.battles(f)

            game.controls(f)

            game.builds(f)

            if (game.cathedrals.num < 4)
                areas.%(r => game.cathedrals.forall(c => game.board.glyphKind(c) != game.board.glyphKind(r))).%(r => f.at(r).%(_.canControlGate).any).%(r => f.affords(AN.cathedralCost(r))(r)).some.foreach { l =>
                     + BuildCathedralMainAction(f, l)
                }

            game.summons(f)

            game.awakens(f)

            game.independents(f)

            if (f.needs(GiveWorstMonster))
                + GiveWorstMonsterMainAction(f)

            if (f.needs(GiveBestMonster))
                + GiveBestMonsterMainAction(f)

            game.neutralSpellbooks(f)

            game.libraryActions(f)

            game.highPriests(f)

            game.reveals(f)

            game.endTurn(f)(f.battled.any)

            asking

        // BUILD CATHEDRAL
        case BuildCathedralMainAction(self, locations) =>
            Ask(self).each(locations.sortBy(self.taxIn))(r => BuildCathedralAction(self, r)).cancel

        case BuildCathedralAction(self, r) =>
            self.power -= AN.cathedralCost(r)
            self.payTax(r)
            game.cathedrals :+= r
            self.place(Cathedral, r)
            self.log("built a cathedral in", r)
            game.board.glyphKind(r) match {
                case GlyphAA => self.satisfy(CathedralAA, "Cathedral in /^\\ ".trim)
                case GlyphOO => self.satisfy(CathedralOO, "Cathedral in (*)")
                case GlyphWW => self.satisfy(CathedralWW, "Cathedral in |||")
                case _ => self.satisfy(CathedralNG, "Cathedral in no-glyph Area")
            }
            // Round 8 Bug 54: building a cathedral is a zero-delta action (no unit movement),
            // so it doesn't trigger CG via the snapshot delta. Register it as a CG edge case.
            if (game.factions.has(FB))
                game.fbCyclopeanGazeActionRegions :+= r
            EndAction(self)

        // GIVE WORST MONSTER
        case GiveWorstMonsterMainAction(self) =>
            self.satisfy(GiveWorstMonster, "Enemies got lowest cost monster")
            self.log("allowed enemy factions to summon their lowest cost monster for free")
            Force(GiveWorstMonsterContinueAction(self, self.enemies))

        case GiveWorstMonsterContinueAction(self, Nil) =>
            EndAction(self)

        case GiveWorstMonsterContinueAction(self, e :: rest) => {
            val monsters = e.pool.monsters./(_.uclass).distinct
            // Bug 33 fix (user-reported): SBR text says "their gate" — does NOT
            // say "on the map". The Moon (MoonGlyph) is in-play but not on-map,
            // and is a controlled gate. Use .inPlay to include the Moon.
            val gates = e.allGates.inPlay.distinct

            if (monsters.none) {
                e.log("had no monsters available")
                Force(GiveWorstMonsterContinueAction(self, rest))
            }
            else
            if (gates.none) {
                e.log("had no controlled gates")
                Force(GiveWorstMonsterContinueAction(self, rest))
            }
            else {
                val minCost = monsters./(_.cost).min
                val ucs = monsters.%(_.cost == minCost)

                Ask(e).each(ucs)(uc => GiveWorstMonsterSelectMonsterAction(e, self, uc, gates, rest))
            }
        }

        case GiveWorstMonsterSelectMonsterAction(self, f, uc, l, rest) =>
            Ask(self).each(l)(r => GiveWorstMonsterAskAction(self, f, uc, r, rest))

        case GiveWorstMonsterAskAction(self, f, uc, r, rest) =>
            // Round 9 bug fix (user-reported): AN SBR-forced summons are a
            // game-level effect, not an action IN a region. CG must NOT fire
            // against EITHER the receiving faction (they didn't choose) OR
            // AN (they didn't target a region). Suppress the CG append via
            // the universal setter hook while placing, and update the
            // receiving faction's snapshot so the delta-check sees no change.
            game.fbSuppressCGForPlacement = true
            self.place(uc, r)
            game.fbSuppressCGForPlacement = false
            self.log("summoned", uc, "in", r, "for free")
            if (game.factions.has(FB)) {
                val currentCount = self.at(r).%(_.uclass.utype != Building).num
                game.fbCyclopeanGazeSnapshot += (self, r) -> currentCount
            }
            Force(GiveWorstMonsterContinueAction(f, rest))

        // GIVE BEST MONSTER
        case GiveBestMonsterMainAction(self) =>
            self.satisfy(GiveBestMonster, "Enemies got highest cost monster")
            self.log("allowed enemy factions to summon their highest cost monster for free")
            Force(GiveBestMonsterContinueAction(self, self.enemies))

        case GiveBestMonsterContinueAction(self, Nil) =>
            EndAction(self)

        case GiveBestMonsterContinueAction(self, e :: rest) => {
            val monsters = e.pool.monsters./(_.uclass).distinct
            // Bug 33 fix (user-reported): SBR text says "their gate" — does NOT
            // say "on the map". The Moon (MoonGlyph) is in-play but not on-map,
            // and is a controlled gate. Use .inPlay to include the Moon.
            val gates = e.allGates.inPlay.distinct

            if (monsters.none) {
                e.log("had no monsters available")
                Force(GiveBestMonsterContinueAction(self, rest))
            }
            else
            if (gates.none) {
                e.log("had no controlled gates")
                Force(GiveBestMonsterContinueAction(self, rest))
            }
            else {
                val maxCost = monsters./(_.cost).max
                val ucs = monsters.%(_.cost == maxCost)

                Ask(e).each(ucs)(uc => GiveBestMonsterSelectMonsterAction(e, self, uc, gates, rest))
            }
        }

        case GiveBestMonsterSelectMonsterAction(self, f, uc, l, rest) =>
            Ask(self).each(l)(r => GiveBestMonsterAskAction(self, f, uc, r, rest))

        case GiveBestMonsterAskAction(self, f, uc, r, rest) =>
            // Round 9 bug fix (user-reported): same as GiveWorstMonsterAsk —
            // game-level SBR effect, neither receiver nor AN should trigger CG.
            game.fbSuppressCGForPlacement = true
            self.place(uc, r)
            game.fbSuppressCGForPlacement = false
            self.log("summoned", uc, "in", r, "for free")
            if (game.factions.has(FB)) {
                val currentCount = self.at(r).%(_.uclass.utype != Building).num
                game.fbCyclopeanGazeSnapshot += (self, r) -> currentCount
            }
            Force(GiveBestMonsterContinueAction(f, rest))

        // SUMMONING UN-MAN WITH FESTIVAL
        case SummonedAction(self : AN, uc, r, l) if uc == UnMan && self.can(Festival) =>
            Ask(self).each(self.enemies)(f => FestivalUnManSummonAction(self, f))

        case FestivalUnManSummonAction(self, f) =>
            f.power += 1
            f.log("got", 1.power, "from", Festival)
            EndAction(self)

        // DEMATERIALIZATION
        case DematerializationDoomAction(self) =>
            // Moon and Mantle count as normal regions: may dematerialize a unit FROM either.
            val origins = areas.%(r => self.at(r).any) ++ (game.factions.has(BB) && self.at(BB.moon).any).??($(BB.moon)) ++ (game.tbMantleInPlay && self.at(TB.mantle).any).??($(TB.mantle))
            Ask(self).each(origins)(r => DematerializationFromRegionAction(self, r)).cancel

        case DematerializationFromRegionAction(self, o) =>
            // ...and TO the Moon or Mantle (both are adjacent to all regions for arrival).
            val destinations = areas.but(o) ++ (game.factions.has(BB) && o != BB.moon).??($(BB.moon)) ++ (game.tbMantleInPlay && o != TB.mantle).??($(TB.mantle))
            Ask(self).each(destinations)(r => DematerializationToRegionAction(self, o, r)).cancel

        case DematerializationToRegionAction(self, o, d) =>
            Ask(self).each(self.at(o).%(_.canBeMoved))(u => DematerializationMoveUnitAction(self, o, d, u.uclass)).cancel

        case DematerializationMoveUnitAction(self, o, d, uc) =>
            val u = self.at(o).one(uc)
            u.region = d
            u.onGate = false
            self.log("sent", uc.styled(self), "from", o, "to", d, "with", Dematerialization)
            Ask(self).each(self.at(o).%(_.canMove))(u => DematerializationMoveUnitAction(self, o, d, u.uclass)).add(DematerializationDoneAction(self))

        case DematerializationDoneAction(self) =>
            self.oncePerTurn :+= Dematerialization
            game.demCaseMap = areas.map(r => r -> 0).toMap
            CheckSpellbooksAction(DoomAction(self))

        // ...
        case _ => UnknownContinue
    }
}
