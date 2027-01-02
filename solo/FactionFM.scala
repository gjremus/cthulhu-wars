package cws

import hrf.colmat._
import html._

// ============================================================================
// FLESHMASON (FM) — Homebrew designer faction
// Designer ID: dcylxgn1wkqs, owner: zehk
// Faction color #f3c8c8 (pale pink), style "fm".
// Building-focused faction centered on the Screaming Wall.
// ============================================================================


// ── UNITS ───────────────────────────────────────────────────────────────────
case object BoneSculptor   extends FactionUnitClass(FM, "Bone Sculptor",   Monster,  FMValues.BoneSculptor_cost)
case object MuscleStitcher extends FactionUnitClass(FM, "Muscle Stitcher", Monster,  FMValues.MuscleStitcher_cost)
case object BodyArchitect  extends FactionUnitClass(FM, "Body Architect",  Terror,   FMValues.BodyArchitect_cost)
case object ScreamingWall  extends FactionUnitClass(FM, "Screaming Wall",  Building, FMValues.ScreamingWall_cost) {
    override def canMove(u : UnitFigure)(implicit game : Game) : Boolean = false
    override def canBattle(u : UnitFigure)(implicit game : Game) : Boolean = false
}


// ── SPELLBOOKS ──────────────────────────────────────────────────────────────
case object CrumblingYawp     extends FactionSpellbook(FM, "Crumbling Yawp")
case object HymnOfSuffering   extends FactionSpellbook(FM, "Hymn of Suffering")
case object TerrifyingShriek  extends FactionSpellbook(FM, "Terrifying Shriek") with BattleSpellbook
case object TendonFlaying     extends FactionSpellbook(FM, "Tendon Flaying")
case object BlueprintsInBlood extends FactionSpellbook(FM, "Blueprints in Blood")
case object MannedBattlements extends FactionSpellbook(FM, "Manned Battlements")
case object FrenzyingAdze     extends FactionSpellbook(FM, "Frenzying Adze")

// FM Unit Ability — Spiteful Chisel (Post-Battle, part of Screaming Wall).
// Declared as a FactionSpellbook so it can be used as a once-per-action marker
// (oncePerAction requires Spellbook type), even though it's not an actual SB.
case object SpitefulChisel extends FactionSpellbook(FM, "Spiteful Chisel")


// ── SPELLBOOK REQUIREMENTS ──
// Every number below comes from FMValues (solo/faction-values/fm.json) - change it there.────────────────────────────────────────────────
case object CrumblingYawpReq     extends Requirement("Roll " + FMValues.CrumblingYawpReq_dice + " or more dice in a single Combat")
case object HymnOfSufferingReq   extends Requirement("Your Units in play have " + FMValues.HymnOfSufferingReq_combat + " or more Combat")
case object TerrifyingShriekReq  extends Requirement("The Screaming Wall is in Areas with " + FMValues.TerrifyingShriekReq_glyphs + " of the 3 Glyph types")
case object TendonFlayingReq     extends Requirement("As an Action, Pay " + FMValues.TendonFlayingReq_power + " Power, minus one for each Screaming Wall or Body Architect in play")
case object BlueprintsInBloodReq extends Requirement("Have " + FMValues.BlueprintsInBloodReq_walls + " Screaming Walls in Play")
case object MannedBattlementsReq extends Requirement("Have " + FMValues.MannedBattlementsReq_walls + " Screaming Walls in Play")


// ============================================================================
// FLESHMASON (FM) FACTION OBJECT
// ============================================================================
case object FM extends Faction { f =>
    def name  = "Fleshmason"
    def short = "FM"
    def style = "fm"

    override def abilities = $(FrenzyingAdze)
    override def baseLibrary   = $(CrumblingYawp, HymnOfSuffering, TerrifyingShriek, TendonFlaying, BlueprintsInBlood, MannedBattlements)
    override def requirements(options : $[GameOption]) =
        $(CrumblingYawpReq, HymnOfSufferingReq, TerrifyingShriekReq, TendonFlayingReq, BlueprintsInBloodReq, MannedBattlementsReq)

    val allUnits =
        FMValues.Acolyte_count.times(Acolyte)                ++
        FMValues.BoneSculptor_count.times(BoneSculptor)      ++
        FMValues.MuscleStitcher_count.times(MuscleStitcher)  ++
        FMValues.BodyArchitect_count.times(BodyArchitect)    ++
        FMValues.ScreamingWall_count.times(ScreamingWall)

    def strength(units : $[UnitFigure], opponent : Faction)(implicit game : Game) : Int = {
        units.%(u => u.uclass.utype == Monster || u.uclass.utype == Terror).not(Zeroed)./(u => FMExpansion.combatOf(u.uclass)).sum +
        neutralStrength(units, opponent) +
        FMExpansion.strengthBonus(units, opponent)
    }
}


// ── ACTION CASE CLASSES ─────────────────────────────────────────────────────
case class CreateScreamingWallMainAction(self : Faction)
    extends OptionFactionAction(("Create " + ScreamingWall.name).styled(FM)) with MainQuestion with Soft
case class CreateScreamingWallAction(self : Faction, r : Region)
    extends BaseFactionAction(("Create " + ScreamingWall.name).styled(FM) + " in", r)

case class CreateGateWithWallMainAction(self : Faction, l : $[Region])
    extends OptionFactionAction(("Create Gate with " + ScreamingWall.name).styled(FM)) with MainQuestion with Soft
case class CreateGateWithWallAction(self : Faction, r : Region)
    extends BaseFactionAction(("Create Gate with " + ScreamingWall.name).styled(FM) + " in", r)

case class CrumblingYawpMainAction(self : Faction)
    extends OptionFactionAction(CrumblingYawp.styled(FM)) with DoomQuestion with Soft
case class CrumblingYawpSkipAction(self : Faction)
    extends OptionFactionAction(("Skip " + CrumblingYawp.name).styled(FM)) with DoomQuestion with Soft
case class CrumblingYawpOption1Action(self : Faction)
    extends OptionFactionAction(implicit g => {
        val count = g.board.regions.count(r => g.gates.contains(r) && g.factions.find(_.gates.has(r)).exists(_ != FM) && FMExpansion.hasScreamingWall(r)(g)) * FMValues.CrumblingYawp_powerPerArea
        CrumblingYawp.styled(FM) + ": Gain " + count + " Power"
    }) with DoomQuestion
case class CrumblingYawpOption2Action(self : Faction)
    extends OptionFactionAction(implicit g => {
        val walls = FM.gates./~(r => FM.at(r).%(_.uclass == ScreamingWall)).num
        val es = (walls + 1) / 2
        CrumblingYawp.styled(FM) + ": Destroy " + walls + " Screaming Wall" + (walls != 1).??("s") + ", Gain " + es + " Elder Sign" + (es != 1).??("s")
    }) with DoomQuestion

case class TerrifyingShriekApplyAction(self : Faction, preBattle : Boolean)
    extends ForcedAction

case class TendonFlayingMainAction(self : Faction, stitchers : $[UnitRef])
    extends ForcedAction with PowerNeutral with Soft {
    override def question(implicit game : Game) = TendonFlaying.styled(FM)
}
case class TendonFlayingChoiceAction(self : Faction, stitcher : UnitRef, remaining : $[UnitRef], availableOptions : $[Int])
    extends ForcedAction with PowerNeutral with Soft {
    override def question(implicit game : Game) = TendonFlaying.styled(FM)
}
case class TendonFlayingOption1Action(self : Faction, stitcher : UnitRef, remaining : $[UnitRef], availableOptions : $[Int])
    extends OptionFactionAction("Gain " + FMValues.TendonFlaying_option1Power + " Power (option 1)") with PowerNeutral { def question(implicit game : Game) = TendonFlaying.styled(FM) }
case class TendonFlayingOption2Action(self : Faction, stitcher : UnitRef, remaining : $[UnitRef], availableOptions : $[Int])
    extends OptionFactionAction("Gain " + FMValues.TendonFlaying_option2Power + " Power (option 2)") with PowerNeutral { def question(implicit game : Game) = TendonFlaying.styled(FM) }
case class TendonFlayingOption3Action(self : Faction, stitcher : UnitRef, remaining : $[UnitRef], availableOptions : $[Int])
    extends OptionFactionAction("Gain " + FMValues.TendonFlaying_option3Doom + " Doom") with PowerNeutral { def question(implicit game : Game) = TendonFlaying.styled(FM) }

case class MannedBattlementsMainAction(self : Faction)
    extends OptionFactionAction(MannedBattlements.styled(FM)) with MainQuestion with Soft
case class MannedBattlementsSkipAction(self : Faction)
    extends OptionFactionAction("Skip") with MainQuestion with Soft
case class MannedBattlementsAreaAction(self : Faction, source : Region)
    extends BaseFactionAction(MannedBattlements.styled(FM), source) with Soft
case class MannedBattlementsUnitPickAction(self : Faction, source : Region, picked : $[UnitRef], remaining : $[UnitRef])
    extends ForcedAction with PowerNeutral with Soft {
    override def question(implicit game : Game) = MannedBattlements.styled(FM)
}
case class MannedBattlementsUnitDoneAction(self : Faction, source : Region, units : $[UnitRef])
    extends OptionFactionAction("Done") with PowerNeutral { def question(implicit game : Game) = MannedBattlements.styled(FM) }
case class MannedBattlementsDestPickAction(self : Faction, source : Region, units : $[UnitRef])
    extends ForcedAction with PowerNeutral with Soft {
    override def question(implicit game : Game) = MannedBattlements.styled(FM)
}
case class MannedBattlementsDestAction(self : Faction, source : Region, units : $[UnitRef], dest : Region)
    extends BaseFactionAction(MannedBattlements.styled(FM), implicit g => "" + dest + ShaggaiExpansion.lossNote(FMExpansion.contiguousWallGroup(source, false)(g).has(dest).not))
case class MannedBattlementsSeparatelyAction(self : Faction, source : Region, units : $[UnitRef], destinations : $[Region])
    extends OptionFactionAction("Move separately") with More {
    override def question(implicit game : Game) = MannedBattlements.styled(FM)
}
case class MannedBattlementsUnitPickDestAction(self : Faction, source : Region, unit : UnitRef, remaining : $[UnitRef], destinations : $[Region])
    extends ForcedAction with Soft {
    override def question(implicit game : Game) = MannedBattlements.styled(FM)
}
case class MannedBattlementsUnitMoveAction(self : Faction, source : Region, unit : UnitRef, remaining : $[UnitRef], destinations : $[Region], dest : Region)
    extends BaseFactionAction(MannedBattlements.styled(FM), implicit g => "" + dest + ShaggaiExpansion.lossNote(FMExpansion.contiguousWallGroup(source, false)(g).has(dest).not))

case class SpitefulChiselMainAction(self : Faction, enemyFaction : Faction)
    extends ForcedAction with PowerNeutral with Soft {
    override def question(implicit game : Game) = "Spiteful Chisel".styled(FM)
}
case class SpitefulChiselReturnAction(self : Faction, enemyFaction : Faction)
    extends OptionFactionAction("Return Acolyte") with PowerNeutral { def question(implicit game : Game) = "Spiteful Chisel".styled(FM) }
case class SpitefulChiselSkipAction(self : Faction)
    extends OptionFactionAction("Skip") with PowerNeutral { def question(implicit game : Game) = "Spiteful Chisel".styled(FM) }

case class TendonFlayingReqMainAction(self : Faction, cost : Int)
    extends BaseFactionAction(("Pay " + cost + " Power").styled(FM), "Confirm")


// ============================================================================
// FLESHMASON (FM) EXPANSION
// ============================================================================
object FMExpansion extends Expansion {

    // Combat dice per unit type. Read from FMValues (faction-values/fm.json) so combat
    // can be changed separately from cost. Defaults equal the old cost-as-combat rule.
    def combatOf(uc : UnitClass) : Int = uc match {
        case BoneSculptor   => FMValues.BoneSculptor_combat
        case MuscleStitcher => FMValues.MuscleStitcher_combat
        case BodyArchitect  => FMValues.BodyArchitect_combat
        case other          => other.cost
    }

    def screamingWallsInPlay(implicit game : Game) : Int = {
        val actualWalls = FM.units.count(u => u.uclass == ScreamingWall && u.region.onMap)
        val architectSubstitutes = if (FM.has(BlueprintsInBlood))
            game.board.regions.count(r => !FM.at(r).exists(_.uclass == ScreamingWall) && FM.at(r).exists(_.uclass == BodyArchitect))
        else 0
        actualWalls + architectSubstitutes
    }

    // r_m7oDqZy3: a Body Architect (Blueprints in Blood substitute) must not block building the real Wall
    def hasActualScreamingWall(r : Region)(implicit game : Game) : Boolean = FM.at(r).exists(_.uclass == ScreamingWall)

    def hasScreamingWall(r : Region)(implicit game : Game) : Boolean = {
        val hasActualWall = FM.at(r).exists(_.uclass == ScreamingWall)
        val hasArchitectSubstitute = FM.has(BlueprintsInBlood) && FM.at(r).exists(_.uclass == BodyArchitect) && !hasActualWall
        hasActualWall || hasArchitectSubstitute
    }

    // Manned Battlements (Bug 540): "contiguous" Screaming Walls means Areas with a
    // Screaming Wall (or Blueprints in Blood substitute) that chain together through
    // board adjacency ONLY via other wall-bearing Areas — e.g. A-B-C-D are all one
    // contiguous group if each neighbors the next, even though D never directly
    // neighbors A. A wall Area with no wall-bearing neighbor is its own isolated
    // group of one and has no legal Manned Battlements destination. BFS outward from
    // `start`, only stepping into Areas that themselves have a Screaming Wall.
    def contiguousWallGroup(start : Region, cross : Boolean = false)(implicit game : Game) : $[Region] = {
        var visited : $[Region] = $(start)
        var frontier : $[Region] = $(start)
        while (frontier.any) {
            val next = frontier./~(x => x.connected ++ cross.??(ShaggaiExpansion.skipStep(x))).distinct.%(hasScreamingWall).%!(visited.has)
            visited = visited ++ next
            frontier = next
        }
        visited
    }

    def strengthBonus(units : $[UnitFigure], opponent : Faction)(implicit game : Game) : Int = {
        if (!game.setup.has(FM)) return 0
        game.battle match {
            case None => 0
            case Some(b) if b.attacker != FM => 0
            case Some(b) if !hasScreamingWall(b.arena) => 0
            case Some(b) => screamingWallsInPlay
        }
    }

    // Frenzying Adze borrowed by another faction (Sleeper Ancient Sorcery, r_QeLExlTU):
    // "If you are the Attacker in an Area with the Screaming Wall, increase your Combat by
    // the number of Screaming Walls in play." strengthBonus above only covers FM itself.
    def borrowedAdzeBonus(f : Faction)(implicit game : Game) : Int = {
        if (!game.setup.has(FM) || f == FM || !f.has(FrenzyingAdze)) return 0
        game.battle match {
            case Some(b) if b.attacker == f && hasScreamingWall(b.arena) => screamingWallsInPlay
            case _ => 0
        }
    }

    override def triggers()(implicit game : Game) {
        if (!game.setup.has(FM)) return
        val f = FM

        val totalCombat = f.units.filter(_.region.onMap).filter(u => u.uclass.utype == Monster || u.uclass.utype == Terror)./(u => combatOf(u.uclass)).sum
        f.satisfyIf(HymnOfSufferingReq, HymnOfSufferingReq.text, totalCombat >= FMValues.HymnOfSufferingReq_combat)

        val wallRegions = FM.units.filter(u => u.uclass == ScreamingWall && u.region.onMap).map(_.region)
        val distinctGlyphs = wallRegions.map(game.board.glyphKind).%(g => g == GlyphAA || g == GlyphOO || g == GlyphWW).distinct
        f.satisfyIf(TerrifyingShriekReq, TerrifyingShriekReq.text, distinctGlyphs.num >= FMValues.TerrifyingShriekReq_glyphs)

        // TendonFlayingReq is NOT auto-satisfied by having enough walls in play.
        // It requires the player to actively choose to pay Power during MainAction.
        // The requirement is only satisfied AFTER the player performs TendonFlayingReqMainAction.

        f.satisfyIf(BlueprintsInBloodReq, BlueprintsInBloodReq.text, screamingWallsInPlay >= FMValues.BlueprintsInBloodReq_walls)
        f.satisfyIf(MannedBattlementsReq, MannedBattlementsReq.text, screamingWallsInPlay >= FMValues.MannedBattlementsReq_walls)
    }

    def perform(action : Action, soft : VoidGuard)(implicit game : Game) = action @@ {

        case StartingRegionAction(f : FM.type, r) =>
            if (game.board.hasGlyph(r, GlyphWW) || game.board.hasGlyph(r, GlyphOO)) {
                (1 to FMValues.ScreamingWall_setupCount).foreach { _ =>
                    if (f.pool.%(_.uclass == ScreamingWall).any && !hasScreamingWall(r)) {
                        f.place(ScreamingWall, r)
                        f.log("placed", ScreamingWall.styled(FM), "in", r, "(setup)")
                    }
                }
            }
            UnknownContinue

        case DoomAction(f : FM.type) =>
            implicit val asking = Asking(f)
            val justRitualed = f.acted  // f.acted=true only after performing a ritual in this doom phase
            game.rituals(f)
            if (justRitualed && f.can(CrumblingYawp) && !f.oncePerAction.has(CrumblingYawp)) {
                // r_kHww-86n: show Crumbling Yawp's two options directly in the Doom
                // menu after a Ritual, instead of behind an intermediate button. The
                // recorded decision is still Option1/Option2 (both non-Soft); the
                // dropped CrumblingYawpMainAction was Soft/unrecorded, so replays of
                // existing games are unaffected. (MainAction handler kept below.)
                + CrumblingYawpOption1Action(f)
                + CrumblingYawpOption2Action(f)
                + CrumblingYawpSkipAction(f)
            }
            game.reveals(f)
            game.highPriests(f)
            game.hires(f)
            game.recruitsWhateley(f)
            game.motherOfMonsters(f)
            game.doomDone(f)
            asking

        case CrumblingYawpMainAction(self) =>
            Ask(self).add(CrumblingYawpOption1Action(self)).add(CrumblingYawpOption2Action(self)).add(CrumblingYawpSkipAction(self))

        case CrumblingYawpSkipAction(self) =>
            self.oncePerAction :+= CrumblingYawp
            Force(DoomAction(self))

        case CrumblingYawpOption1Action(self) =>
            val areas = game.board.regions.filter(r => game.gates.contains(r) && game.factions.find(_.gates.has(r)).exists(_ != FM) && hasScreamingWall(r))
            val power = areas.num * FMValues.CrumblingYawp_powerPerArea
            if (power > 0) {
                self.power += power
                self.log(CrumblingYawp.styled(FM) + ": gained", power.power)
            } else {
                self.log(CrumblingYawp.styled(FM) + ": no eligible areas")
            }
            self.oncePerAction :+= CrumblingYawp
            Force(DoomAction(self))

        case CrumblingYawpOption2Action(self) =>
            val walls = FM.gates./~(r => FM.at(r).%(_.uclass == ScreamingWall))
            val count = walls.num
            val es = (count + 1) / 2
            if (count > 0) {
                walls.foreach(w => game.eliminate(w))
                self.es ++= es.times(ElderSign(0))
                self.log(CrumblingYawp.styled(FM) + ": destroyed", count, "Screaming Wall" + (count != 1).??("s") + ", gained", es.es)
            } else {
                self.log(CrumblingYawp.styled(FM) + ": no Screaming Walls at Controlled Gates")
            }
            self.oncePerAction :+= CrumblingYawp
            Force(DoomAction(self))

        case AfterPowerGatherAction if game.setup.has(FM) && FM.can(HymnOfSuffering) && !FM.oncePerAction.has(HymnOfSuffering) =>
            FM.oncePerAction :+= HymnOfSuffering
            // Hymn of Suffering: +Power for each Start Area (of a player IN THE GAME)
            // containing both an FM Acolyte and the Screaming Wall. `game.starting`
            // holds one start Region per faction in the setup, so an absent faction's
            // printed start area never counts. Do NOT widen this to all board regions
            // (regression 43cd3af3) — that paid Power for absent players' start areas.
            val power = game.starting.values.$.count(r => FM.at(r).exists(_.uclass == Acolyte) && hasScreamingWall(r)) * FMValues.HymnOfSuffering_powerPerArea
            if (power > 0) {
                FM.power += power
                FM.log(HymnOfSuffering.styled(FM) + ": gained", power.power)
            }
            UnknownContinue

        case MainAction(f : FM.type) if f.active.not =>
            UnknownContinue

        case MainAction(f : FM.type) if f.acted =>
            UnknownContinue

        case MainAction(f : FM.type) =>
            implicit val asking = Asking(f)

            game.moves(f)
            game.captures(f)
            game.recruits(f)
            game.battles(f)
            game.controls(f)
            game.builds(f)
            game.summons(f)
            game.awakens(f)
            game.independents(f)

            val wallAreas = game.board.regions.filter { r =>
                f.at(r).cultists.any && f.pool.%(_.uclass == ScreamingWall).any && !hasActualScreamingWall(r)
            }
            if (f.power >= FMValues.ScreamingWall_createCost && wallAreas.any)
                + CreateScreamingWallMainAction(f)

            val gateWallAreas = game.board.regions.nex.filter { r =>
                !game.gates.contains(r) && !hasActualScreamingWall(r) && f.at(r).%(_.canControlGate).any
            }.%(r => f.affords(FMValues.GateWithWall_cost)(r))
            if (f.power >= FMValues.GateWithWall_cost && f.pool.%(_.uclass == ScreamingWall).any && gateWallAreas.any)
                + CreateGateWithWallMainAction(f, gateWallAreas)

            if (f.can(MannedBattlements) && f.power >= FMValues.MannedBattlements_cost) {
                val sourceAreas = game.board.regions.filter(r => hasScreamingWall(r) && f.at(r).any)
                if (sourceAreas.any)
                    + MannedBattlementsMainAction(f)
            }

            val wallCount = screamingWallsInPlay
            val cost = math.max(0, FMValues.TendonFlayingReq_power - wallCount)
            if (f.needs(TendonFlayingReq) && f.power >= cost)
                + TendonFlayingReqMainAction(f, cost)

            game.neutralSpellbooks(f)
            game.libraryActions(f)
            game.highPriests(f)
            game.reveals(f)

            game.endTurn(f)(f.battled.any || game.nexed.any)

            asking

        case CreateScreamingWallMainAction(self) =>
            val wallAreas = game.board.regions.filter { r =>
                self.at(r).cultists.any && self.pool.%(_.uclass == ScreamingWall).any && !hasActualScreamingWall(r)
            }
            Ask(self).each(wallAreas)(r => CreateScreamingWallAction(self, r)).cancel

        case CreateScreamingWallAction(self, r) =>
            self.power -= FMValues.ScreamingWall_createCost
            val wall = self.pool.%(_.uclass == ScreamingWall).head
            self.place(ScreamingWall, r)
            self.log("created", ScreamingWall.styled(FM), "in", r)
            EndAction(self)

        case CreateGateWithWallMainAction(self, locations) =>
            Ask(self).each(locations)(r => CreateGateWithWallAction(self, r)).cancel

        case CreateGateWithWallAction(self, r) =>
            self.power -= FMValues.GateWithWall_cost
            game.gates :+= r
            val wall = self.pool.%(_.uclass == ScreamingWall).head
            self.place(ScreamingWall, r)
            // Place the cultist that paid for the action on the gate
            val cultist = self.at(r).%(_.canControlGate).head
            cultist.onGate = true
            self.log("created a gate with", ScreamingWall.styled(FM), "in", r, "(placed", cultist.uclass.styled(FM), "on gate)")
            game.coverGate(r)
            EndAction(self)

        case MannedBattlementsMainAction(self) =>
            val sourceAreas = game.board.regions.filter(r => hasScreamingWall(r) && self.at(r).any)
            Ask(self).each(sourceAreas)(r => MannedBattlementsAreaAction(self, r)).add(MannedBattlementsSkipAction(self))

        case MannedBattlementsSkipAction(self) =>
            Force(MainAction(self))

        case MannedBattlementsAreaAction(self, source) =>
            // Manned Battlements moves "other units" — units besides whichever one is acting
            // as the Screaming Wall there. With Blueprints in Blood, exactly one Body Architect
            // substitutes as the Wall in an Area that lacks an actual one (see hasScreamingWall);
            // any additional Body Architects in that Area are ordinary units and remain movable.
            val hasActualWall = self.at(source).exists(_.uclass == ScreamingWall)
            val wallSubstitute =
                if (!hasActualWall && self.has(BlueprintsInBlood)) self.at(source).%(_.uclass == BodyArchitect).headOption
                else None
            val units = self.at(source).%(_.uclass != ScreamingWall).%(u => wallSubstitute.forall(_.ref != u.ref))./(_.ref)
            Force(MannedBattlementsUnitPickAction(self, source, $, units))

        case MannedBattlementsUnitPickAction(self, source, picked, remaining) =>
            implicit val asking = Asking(self)
            remaining.foreach { ur =>
                val u = game.unit(ur)
                + MannedBattlementsUnitPickAction(self, source, picked :+ ur, remaining.but(ur))
                    .as("Add " + u.full)
            }
            if (picked.any)
                + MannedBattlementsUnitDoneAction(self, source, picked)
            + CancelAction
            asking

        case MannedBattlementsUnitDoneAction(self, source, units) =>
            Force(MannedBattlementsDestPickAction(self, source, units))

        // Destinations = every OTHER Area in source's contiguous Screaming Wall group
        // (BFS via contiguousWallGroup — see FMExpansion). This is the Bug 540 fix:
        // the group chains through any wall-bearing Area (A-B-C-D are all one group
        // if each neighbors the next, even though D never directly neighbors A), not
        // just source's immediate neighbors, and no longer requires FM to already have
        // units standing there.
        case MannedBattlementsDestPickAction(self, source, units) =>
            val destAreas = contiguousWallGroup(source, true).but(source)
            if (destAreas.none)
                // Bug 542: CancelAction is a leaf Ask() menu option (handled specially only
                // when it's the TOP-LEVEL action passed into Game.performContinue), not a
                // legal Force(...) target - Force feeds straight into internalPerform's
                // action @@ { case ... } pattern match, which has no case for bare
                // CancelAction, so this crashed with scala.MatchError whenever source's
                // Screaming Wall had no wall-bearing neighbor (an isolated 1-Area group,
                // e.g. a wall built in a region with no adjacent wall). Return to MainAction
                // instead, matching the idiom used elsewhere (e.g. IGOOs.scala) for "nothing
                // to do here, bail out to the main menu" with a Force.
                Force(MainAction(self))
            else if (destAreas.num == 1 || units.num == 1)
                Ask(self).each(destAreas)(r => MannedBattlementsDestAction(self, source, units, r)).cancel
            else
                // Pain-menu pattern: default "move all to..." plus a "move separately" option.
                Ask(self).each(destAreas)(r => MannedBattlementsDestAction(self, source, units, r))
                    .add(MannedBattlementsSeparatelyAction(self, source, units, destAreas)).cancel

        case MannedBattlementsDestAction(self, source, units, dest) =>
            self.power -= FMValues.MannedBattlements_cost
            units.foreach { ur =>
                val u = game.unit(ur)
                u.region = dest
                u.onGate = false
                // No Moved tag: Moved is only cleared by MoveDoneAction (the Move
                // Action), so tagging here left the units unmovable for the rest of
                // the game (bug r_O0K21pmz).
            }
            self.log(MannedBattlements.styled(FM) + ": moved", units.num, "units from", source, "to", dest)
            // Manned Battlements is a full Main Action (design + bugHistory 24/31): it must
            // consume the action. Then(MainAction(self)) re-opened the main menu and granted
            // a second action.
            EndAction(self)

        // "Move separately" — pay the cost once up front (same as moving all units
        // together), then ask destination-per-unit, one at a time, like RetreatSeparatelyAction.
        case MannedBattlementsSeparatelyAction(self, source, units, destinations) =>
            self.power -= FMValues.MannedBattlements_cost
            Force(MannedBattlementsUnitPickDestAction(self, source, units.head, units.tail, destinations))

        case MannedBattlementsUnitPickDestAction(self, source, unit, remaining, destinations) =>
            Ask(self).each(destinations)(r => MannedBattlementsUnitMoveAction(self, source, unit, remaining, destinations, r))

        case MannedBattlementsUnitMoveAction(self, source, unit, remaining, destinations, dest) =>
            val u = game.unit(unit)
            u.region = dest
            u.onGate = false
            // No Moved tag (bug r_O0K21pmz) - see MannedBattlementsDestAction.
            self.log(MannedBattlements.styled(FM) + ": moved", u.full, "from", source, "to", dest)
            if (remaining.any)
                Force(MannedBattlementsUnitPickDestAction(self, source, remaining.head, remaining.tail, destinations))
            else
                // Final unit of a "move separately" Manned Battlements: end the action, do
                // not re-open the main menu (bugHistory 31 — extra action granted).
                EndAction(self)

        case TendonFlayingReqMainAction(self, cost) =>
            self.power -= cost
            self.log("paid", cost.power, "for", TendonFlaying.styled(FM), "requirement")
            self.satisfy(TendonFlayingReq, TendonFlayingReq.text)
            EndAction(self)

        case BuildGateAction(f : FM.type, r) if game.setup.has(FM) =>
            f.power -= FMValues.BuildGate_cost
            game.gates :+= r
            f.log("built a gate in", r)
            game.coverGate(r)
            Then(MainAction(f))

        case TendonFlayingMainAction(self, stitchers) =>
            if (stitchers.isEmpty)
                UnknownContinue
            else
                Then(TendonFlayingChoiceAction(self, stitchers.head, stitchers.drop(1), $(1, 2, 3)))

        case TendonFlayingChoiceAction(self, stitcher, remaining, availableOptions) =>
            val ask = Ask(self)
            var result = ask
            if (availableOptions.has(1))
                result = result.add(TendonFlayingOption1Action(self, stitcher, remaining, availableOptions))
            if (availableOptions.has(2))
                result = result.add(TendonFlayingOption2Action(self, stitcher, remaining, availableOptions))
            if (availableOptions.has(3))
                result = result.add(TendonFlayingOption3Action(self, stitcher, remaining, availableOptions))
            result

        case TendonFlayingOption1Action(self, stitcher, remaining, availableOptions) =>
            self.power += FMValues.TendonFlaying_option1Power
            self.log(TendonFlaying.styled(FM) + ": gained", FMValues.TendonFlaying_option1Power.power, "(Muscle Stitcher pained, option 1)")
            val newAvailable = availableOptions.but(1)
            if (remaining.any && newAvailable.any)
                Then(TendonFlayingChoiceAction(self, remaining.head, remaining.drop(1), newAvailable))
            else if (remaining.any)
                // No more unique options available, reset for next stitcher
                Then(TendonFlayingChoiceAction(self, remaining.head, remaining.drop(1), $(1, 2, 3)))
            else
                UnknownContinue

        case TendonFlayingOption2Action(self, stitcher, remaining, availableOptions) =>
            self.power += FMValues.TendonFlaying_option2Power
            self.log(TendonFlaying.styled(FM) + ": gained", FMValues.TendonFlaying_option2Power.power, "(Muscle Stitcher pained, option 2)")
            val newAvailable = availableOptions.but(2)
            if (remaining.any && newAvailable.any)
                Then(TendonFlayingChoiceAction(self, remaining.head, remaining.drop(1), newAvailable))
            else if (remaining.any)
                // No more unique options available, reset for next stitcher
                Then(TendonFlayingChoiceAction(self, remaining.head, remaining.drop(1), $(1, 2, 3)))
            else
                UnknownContinue

        case TendonFlayingOption3Action(self, stitcher, remaining, availableOptions) =>
            self.doom += FMValues.TendonFlaying_option3Doom
            self.log(TendonFlaying.styled(FM) + ": gained", FMValues.TendonFlaying_option3Doom.doom, "(Muscle Stitcher pained)")
            val newAvailable = availableOptions.but(3)
            if (remaining.any && newAvailable.any)
                Then(TendonFlayingChoiceAction(self, remaining.head, remaining.drop(1), newAvailable))
            else if (remaining.any)
                // No more unique options available, reset for next stitcher
                Then(TendonFlayingChoiceAction(self, remaining.head, remaining.drop(1), $(1, 2, 3)))
            else
                UnknownContinue

        case SpitefulChiselMainAction(self, enemyFaction) =>
            Ask(self).add(SpitefulChiselReturnAction(self, enemyFaction)).add(SpitefulChiselSkipAction(self))

        case SpitefulChiselReturnAction(self, enemyFaction) =>
            // Find FM's Acolyte that is captured by the enemy (in the enemy's prison)
            val acolyte = self.units.%(u => u.region == enemyFaction.prison && u.uclass == Acolyte).head
            implicit val battle = game.battle.get
            val region = battle.arena
            acolyte.region = region
            acolyte.onGate = false
            self.log("Spiteful Chisel".styled(FM) + ": returned", Acolyte.styled(FM), "from", enemyFaction.short, "Faction Card to", region)
            UnknownContinue

        case SpitefulChiselSkipAction(self) =>
            self.log("Spiteful Chisel".styled(FM) + ": declined")
            UnknownContinue

        case _ =>
            UnknownContinue
    }
}
