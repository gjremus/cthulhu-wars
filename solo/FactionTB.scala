package cws

import hrf.colmat._

import html._


// ============================================================================
// THE BURROWERS BENEATH (TB) — Homebrew faction
// Spec: "The Burrowers Beneath (TB) Faction Implementation Guide" (all sections Creator Audited)
// Faction color #FFCC66 (gold), style "tb".
// Led by the Great Old One Shudde M'ell (multi-part: Head + up to 3 Segments).
// A widely-distributed faction that gains Power from Tentacle-Area spread,
// uses Ensnare/Psychic Shriek to disrupt enemies, and farms Elder Signs via
// Autotomy in chained Unlimited Battles.
//
// IMPLEMENTATION NOTES
//  * The Mantle is a Land Area (FactionRegion) that enters play when SBR-1 is
//    fulfilled. It is adjacent to player-nominated Areas (tbMantleAreas) and,
//    via Subterrane, to every TB-Tentacle's Area. Only TB units may occupy it.
//    Mirrors the Bubastis Moon pattern (MoonHold) with three differences:
//    (a) it is a Land Area with player-chosen adjacency, (b) it enters play
//    mid-game, (c) it does NOT change main-map adjacency for other factions.
//  * Shudde M'ell is ONE GOO modelled as up to 4 separate UnitFigures
//    (1 Head + up to 3 Segments) that Move/Pain/Kill independently but
//    collectively count as a single GOO for Elder-Sign/Harbinger accounting.
//  * Tentacles are Cultists that CANNOT Build/Control Gates nor be Captured
//    (Thousand Writhing Maws). Modelled via canControlGate override + canCapture
//    override on the UnitClass.
//  * Faction state lives on Game.scala (tbMantleInPlay, tbMantleAreas,
//    tbShuddeMellEverAwakened, tbEnsnareTargetedThisPhase, tbShriekTargetedThisPhase)
//    per the undo HARD RULE. NOT on TBExpansion singleton.
//  * TB sets up FIRST: 8 Power, 8 Tentacles in 8 distinct Areas, no Gate, no Acolyte.
// ============================================================================


// -- UNITS (§1.7 / §2.1) -----------------------------------------------------
// Cadavolyte: Cultist cost 2, combat 0. TB's gate-controlling Cultist.
// Tentacle: Cultist cost 2, combat 0. CANNOT Build/Control Gates nor be Captured.
// Chthonian: Monster cost 2, combat 1.
// ShuddeMellHead: GOO cost 8, combat = 3 x Parts in play.
// ShuddeMellSegment: GOO cost 0, combat 0. Placed via Behemoth, never recruited normally.
case object Cadavolyte extends FactionUnitClass(TB, "Cadavolyte", Cultist, 2) {
    override def canControlGate(u : UnitFigure)(implicit game : Game) : Boolean = true
    override def canCapture(u : UnitFigure)(implicit game : Game) : Boolean = false
}
case object Tentacle extends FactionUnitClass(TB, "Tentacle", Cultist, 2) {
    // Thousand Writhing Maws: Tentacles cannot Build nor Control Gates, nor be Captured.
    override def canControlGate(u : UnitFigure)(implicit game : Game) : Boolean = false
    override def canCapture(u : UnitFigure)(implicit game : Game) : Boolean = false
    override def canBeCaptured(u : UnitFigure)(implicit game : Game) : Boolean = false
}
case object Chthonian extends FactionUnitClass(TB, "Chthonian", Monster, 2)
case object ShuddeMellHead extends FactionUnitClass(TB, "Shudde M'ell (Head)", GOO, 8)
case object ShuddeMellSegment extends FactionUnitClass(TB, "Shudde M'ell (Segment)", GOO, 0)


// -- SPELLBOOKS (§1.10) -------------------------------------------------------
case object Stalk         extends FactionSpellbook(TB, "Stalk")
case object Autotomy      extends FactionSpellbook(TB, "Autotomy")
case object Subterrane    extends FactionSpellbook(TB, "Subterrane")
case object Grasp         extends FactionSpellbook(TB, "Grasp")         with BattleSpellbook
case object Ensnare       extends FactionSpellbook(TB, "Ensnare")
case object PsychicShriek extends FactionSpellbook(TB, "Psychic Shriek")

// TB Unique Abilities — Thousand Writhing Maws + Behemoth (Ongoing) + Abyssal
// Cline (0-Cost Unlimited Action). Declared as FactionSpellbook objects so they
// appear in the faction status panel and can be borrowed via Ancient Sorcery.
case object ThousandWrithingMaws extends FactionSpellbook(TB, "Thousand Writhing Maws")
case object Behemoth             extends FactionSpellbook(TB, "Behemoth")
case object AbyssalCline         extends FactionSpellbook(TB, "Abyssal Cline")


// -- SPELLBOOK REQUIREMENTS (§1.9) --------------------------------------------
case object OverlayMantleReq           extends Requirement("Control Gates in 2 adjacent Areas, overlay the Mantle")
case object TenTentaclesReq            extends Requirement("There are 10 Tentacles in play")
case object RemoveGatePlaceChthonianReq extends Requirement("Gain 2 Power, remove a Gate, place a Chthonian")
case object GatesAtGOOsReq             extends Requirement("Pay 8 Power, place Gates at every GOO Area")
case object AwakenShuddeMellReq        extends Requirement("Awaken Shudde M'ell")
case object ShuddeMellInThreeGlyphsReq extends Requirement("Shudde M'ell in Glyph Areas /^\\ and (*) and |||")


// -- MANTLE REGION (§1.2 / §2.3) ---------------------------------------------
// The Mantle is a Land Area (FactionRegion) that is adjacent to player-nominated
// Map Areas. It enters play via SBR-1. Only TB units may occupy it.
case class MantleHold(faction : Faction) extends FactionRegion {
    val glyph = NoGlyph
    val id    = "MantleHold"
    val name  = "the Mantle"
}


// ============================================================================
// THE BURROWERS BENEATH (TB) FACTION OBJECT
// ============================================================================
case object TB extends Faction { f =>
    def name  = "The Burrowers Beneath"
    def short = "TB"
    def style = "tb"

    // Thousand Writhing Maws + Behemoth are the always-on ongoing abilities (§1.5);
    // Abyssal Cline is the 0-Cost Unlimited Action that moves a Part to the Mantle
    // (split out from Behemoth's printed text) — offered only BEFORE the main
    // Action is taken, not after (creator request 2026-11-05).
    override def abilities = $(ThousandWrithingMaws, Behemoth, AbyssalCline)
    override def baseLibrary   = $(Stalk, Autotomy, Subterrane, Grasp, Ensnare, PsychicShriek)
    override def requirements(options : $[GameOption]) =
        $(OverlayMantleReq, TenTentaclesReq, RemoveGatePlaceChthonianReq, GatesAtGOOsReq, AwakenShuddeMellReq, ShuddeMellInThreeGlyphsReq)

    // TB's special region: the Mantle (mirrors BB.moon)
    lazy val mantle : MantleHold = MantleHold(TB)

    // 6 Cadavolytes + 10 Tentacles + 5 Chthonians + 1 Head + 3 Segments (§1.7)
    val allUnits =
        6.times(Cadavolyte)        ++
        10.times(Tentacle)         ++
        5.times(Chthonian)         ++
        1.times(ShuddeMellHead)    ++
        3.times(ShuddeMellSegment)

    // Shudde M'ell Head: cost 8, may ONLY be placed on the Mantle (§1.8).
    // Segments are placed via Behemoth (never via the standard awaken path).
    override def awakenCost(u : UnitClass, r : Region)(implicit game : Game) : |[Int] = u match {
        case ShuddeMellHead =>
            (r == TB.mantle && game.tbMantleInPlay).?(8)
        case _ => None
    }

    def strength(units : $[UnitFigure], opponent : Faction)(implicit game : Game) : Int = {
        val headCount = units.%(_.uclass == ShuddeMellHead).not(Zeroed).num
        val partsInPlay = f.all(ShuddeMellHead).not(Zeroed).num + f.all(ShuddeMellSegment).not(Zeroed).num
        val headStr = headCount * (3 * partsInPlay)
        val chthonianStr = units.%(_.uclass == Chthonian).not(Zeroed).num
        val graspStr = (f.can(Grasp) && units.%(_.uclass == Chthonian).not(Zeroed).any).?? {
            val arena = game.battle./(_.arena)
            val adjacent = arena./~{ r =>
                if (r.is[MantleHold]) {
                    val base = game.tbMantleAreas
                    val tentacleAreas = f.has(Subterrane).??(f.onMap(Tentacle)./(_.region).distinct)
                    (base ++ tentacleAreas).distinct
                } else
                    game.board.connected(r)
            }
            min(4, adjacent.%(r => f.at(r, Tentacle).any).num)
        }
        headStr + chthonianStr + graspStr + neutralStrength(units, opponent)
    }
}


// ============================================================================
// THE BURROWERS BENEATH (TB) ACTION CASE CLASSES
// All Soft (navigation-only) sub-menus include Cancel; Hard (state-mutating)
// actions do NOT (per §3 / FCG Cancel discipline).
// ============================================================================

// -- SETUP: Place 8 Tentacles (§1.6 / §3.8.1 / §4.1) -------------------------
case class TBSetupPlaceTentacleAction(self : Faction, remaining : Int)
    extends ForcedAction {
    override def question(implicit game : Game) = "Place " + Tentacle.styled(TB) + " (" + (9 - remaining) + " of 8)"
}
case class TBSetupPlaceTentacleInAction(self : Faction, r : Region, remaining : Int)
    extends BaseFactionAction("Place " + Tentacle.styled(TB) + " in", r)

// -- THOUSAND WRITHING MAWS: 2-Power double recruit/summon (§1.5.1 / §3.6.3 / §4.3) --
case class TBWrithingMawsMainAction(self : Faction)
    extends OptionFactionAction(ThousandWrithingMaws.styled(self) + ": recruit/summon two upto 2-cost units of same type (" + 2.power + ")") with MainQuestion with Soft
case class TBWrithingMawsTypeAction(self : Faction, uc : UnitClass)
    extends BaseFactionAction(ThousandWrithingMaws.styled(self) + ": two", uc.styled(self)) with Soft
case class TBWrithingMawsPlaceFirstAction(self : Faction, uc : UnitClass)
    extends ForcedAction with Soft {
    override def question(implicit game : Game) = ThousandWrithingMaws.styled(self) + ": place first " + uc.styled(self)
}
case class TBWrithingMawsPlaceSecondAction(self : Faction, uc : UnitClass, r1 : Region)
    extends ForcedAction with Soft {
    override def question(implicit game : Game) = ThousandWrithingMaws.styled(self) + ": place second " + uc.styled(self)
}
case class TBWrithingMawsAction(self : Faction, uc : UnitClass, r1 : Region, r2 : Region)
    extends ForcedAction

// -- ABYSSAL CLINE: Move any Part to the Mantle (0-Cost Unlimited, §1.8 / §3.4.3 / §4.6) --
case class TBMovePartToMantleMainAction(self : Faction)
    extends OptionFactionAction(AbyssalCline.styled(TB) + ": move a Part to " + TB.mantle) with MainQuestion with Soft
case class TBMovePartToMantlePickAction(self : Faction, parts : $[UnitRef])
    extends ForcedAction with PowerNeutral {
    override def question(implicit game : Game) = AbyssalCline.styled(TB) + ": move which Part to " + TB.mantle
}
case class TBMovePartToMantleAction(self : Faction, part : UnitRef)
    extends ForcedAction with PowerNeutral

// -- UNLIMITED BATTLE: Post-acted battle option (§3.10 / all SBs earned) ------
case class TBUnlimitedBattleMainAction(self : Faction, l : $[Region])
    extends OptionFactionAction("Unlimited Battle") with MainQuestion with Soft

// -- BEHEMOTH: Segment-on-zero-Power (automatic, §1.8 / §3.4.3) ---------------
case class TBBehemothSegmentAction(self : Faction, then : ForcedAction)
    extends ForcedAction
case class TBEnsnareAfterBehemothAction(self : Faction, enemy : Faction, area : Region)
    extends ForcedAction with Soft
case class TBShriekAfterBehemothAction(self : Faction, enemy : Faction)
    extends ForcedAction with Soft

// -- STALK: Post-Move relocation (§1.10 SB1 / §3.10.1 / §4.4) ----------------
// `mover` tracks which faction moved a unit so we can resume their MoveContinueAction.
case class TBStalkMainAction(self : Faction, movedRegions : $[Region], mover : Faction)
    extends ForcedAction with PowerNeutral with Soft {
    override def question(implicit game : Game) = Stalk.styled(TB) + ": relocate a Cultist?"
}
case class TBStalkUseAction(self : Faction, movedRegions : $[Region], mover : Faction)
    extends OptionFactionAction("Use " + Stalk.styled(TB)) with Soft {
    override def question(implicit game : Game) = Stalk.styled(TB) + ": relocate a Cultist?"
}
// NOTE: intentionally NOT `Soft` (mirrors FB Cyclopean Gaze's recorded Use/Skip,
// FactionFB.scala:265). Stalk is an out-of-turn interrupt fired after another
// faction's Move; its terminal branches call EndAction(mover). The relocation
// (TBStalkAction) is recorded, but if Skip were Soft the skip's EndAction(mover)
// would never be written to the log — so on an async reload the dropped soft
// prompt left the mover's turn un-ended and the mover got a SECOND action
// (cwo game oxacpscnvdalkupp). Recording the skip makes EndAction(mover) persist.
case class TBStalkSkipAction(self : Faction, mover : Faction)
    extends OptionFactionAction("Skip " + Stalk.styled(TB)) {
    override def question(implicit game : Game) = Stalk.styled(TB)
}
case class TBStalkPickCultistAction(self : Faction, movedRegions : $[Region], mover : Faction)
    extends ForcedAction with PowerNeutral with Soft {
    override def question(implicit game : Game) = Stalk.styled(TB) + ": choose Cultist to relocate"
}
case class TBStalkDestAction(self : Faction, cultist : UnitRef, movedRegions : $[Region], mover : Faction)
    extends ForcedAction with PowerNeutral with Soft {
    override def question(implicit game : Game) = Stalk.styled(TB) + ": choose destination"
}
case class TBStalkAction(self : Faction, cultist : UnitRef, dest : Region, mover : Faction)
    extends ForcedAction with PowerNeutral

// -- AUTOTOMY: Post-Battle Kill transfer (§1.10 SB2 / §3.10.2 / §4.4) --------
case class TBAutotomyMainAction(self : Faction)
    extends ForcedAction with PowerNeutral {
    override def question(implicit game : Game) = Autotomy.styled(TB) + ": transfer a received Kill to a Segment?"
}
case class TBAutotomyUseAction(self : Faction)
    extends OptionFactionAction("Use " + Autotomy.styled(TB)) with PostBattleQuestion with Soft {
    override def question(implicit game : Game) = Autotomy.styled(TB)
}
// NOT Soft: this Skip is the ONLY way to advance past the Autotomy offer (its handler proceed()s);
// the offer Ask has no Hard "Done". A Soft action is never recorded, so on replay the phase never
// advances and the battle re-asks forever — stall. The Use opener above stays Soft (Hard commit).
case class TBAutotomySkipAction(self : Faction)
    extends OptionFactionAction("Skip " + Autotomy.styled(TB)) with PostBattleQuestion {
    override def question(implicit game : Game) = Autotomy.styled(TB)
}
// Crawling Chaos Madness: TB consent for the enemy to use Subterrane (Mantle /
// tentacle adjacency) when the enemy chooses where TB's pained units retreat.
// RECORDED (not Soft) + OutOfTurn — mirrors RevealESAction / the Moonbeast premature-return fix.
// These are asked to TB during the ENEMY's turn (the enemy is retreating TB's pained units via
// Crawling Chaos Madness). As Soft, the click only mutated the clicker's local state and never
// persisted to the server, so a refresh reverted it and the same prompt reappeared ("click does
// nothing, refreshes, still have the choice"). Dropping Soft makes the click a recorded action that
// persists; OutOfTurn stops the recorded out-of-turn click from clobbering the interrupted battle
// menu. The traits do not change serialization, so previously recorded games replay identically.
case class TBSubterranePainUseAction(self : Faction)
    extends OptionFactionAction("Allow " + Subterrane.styled(TB) + " for retreats") with OutOfTurn {
    override def question(implicit game : Game) = Subterrane.styled(TB) + ": allow the enemy to retreat your pained Units via the Mantle?"
}
case class TBSubterranePainSkipAction(self : Faction)
    extends OptionFactionAction("Deny " + Subterrane.styled(TB) + " — adjacent areas only") with OutOfTurn {
    override def question(implicit game : Game) = Subterrane.styled(TB) + ": allow the enemy to retreat your pained Units via the Mantle?"
}
case class TBAutotomyPickSegmentAction(self : Faction, segments : $[UnitRef])
    extends ForcedAction with PowerNeutral {
    override def question(implicit game : Game) = Autotomy.styled(TB) + ": apply Kill to which Segment?"
}
case class TBAutotomyRetreatAction(self : Faction, segment : UnitRef, arena : Region)
    extends ForcedAction with PowerNeutral with Soft {
    override def question(implicit game : Game) = Autotomy.styled(TB) + ": retreat all Units to which adjacent Area?"
}
case class TBAutotomyRetreatExecuteAction(self : Faction, retreatDest : Region, arena : Region)
    extends ForcedAction
case class TBAutotomyAction(self : Faction, segment : UnitRef, retreatDest : Region, arena : Region)
    extends ForcedAction
case class TBAutotomyTurnEndAction(self : Faction)
    extends ForcedAction

// -- ENSNARE (§1.10 SB5 / §3.10.5 / §4.4) ------------------------------------
case class TBEnsnareMainAction(self : Faction)
    extends OptionFactionAction(Ensnare.styled(TB) + " (Cost " + 1.power + ")") with MainQuestion with Soft
case class TBEnsnarePickEnemyAction(self : Faction, targets : $[(Faction, Region)])
    extends ForcedAction with Soft {
    override def question(implicit game : Game) = Ensnare.styled(TB) + ": choose enemy in a Tentacle Area"
}
case class TBEnsnareTargetAction(self : Faction, enemy : Faction, area : Region)
    extends BaseFactionAction(Ensnare.styled(TB) + ": target", implicit g => enemy.full + " in " + area)
// Roll result baked in for replay safety
case class TBEnsnareRollAction(self : Faction, enemy : Faction, area : Region, roll : Int)
    extends ForcedAction
case class TBEnsnareRelocateAction(self : Faction, enemy : Faction, area : Region, headArea : Region, count : Int, relocated : $[UnitRef], remaining : $[UnitRef])
    extends ForcedAction with PowerNeutral {
    override def question(implicit game : Game) = Ensnare.styled(TB) + ": " + enemy.full + " relocate " + count + " units to " + headArea
}
case class TBEnsnareRelocatePickAction(self : Faction, enemy : Faction, u : UnitRef, area : Region, headArea : Region, count : Int, relocated : $[UnitRef], remaining : $[UnitRef])
    extends BaseFactionAction(implicit g => Ensnare.styled(TB) + ": relocate", implicit g => g.unit(u).uclass.styled(enemy))

// -- PSYCHIC SHRIEK (§1.10 SB6 / §3.10.6 / §4.4) -----------------------------
case class TBPsychicShriekMainAction(self : Faction)
    extends OptionFactionAction(PsychicShriek.styled(TB) + " (Cost " + 1.power + ")") with MainQuestion with Soft
case class TBPsychicShriekPickEnemyAction(self : Faction, enemies : $[Faction])
    extends ForcedAction with Soft {
    override def question(implicit game : Game) = PsychicShriek.styled(TB) + ": choose enemy (not Hibernating)"
}
case class TBPsychicShriekTargetAction(self : Faction, enemy : Faction)
    extends BaseFactionAction(PsychicShriek.styled(TB) + ": target", implicit g => enemy.full)
// Roll result baked in for replay safety
case class TBPsychicShriekRollAction(self : Faction, enemy : Faction, roll : Int)
    extends ForcedAction
case class TBPsychicShriekRetreatAction(self : Faction, enemy : Faction, count : Int, priorAreas : $[Region], retreated : $[UnitRef], remaining : $[UnitRef])
    extends ForcedAction with PowerNeutral {
    override def question(implicit game : Game) = PsychicShriek.styled(TB) + ": " + enemy.full + " retreat " + count + " units"
}
case class TBPsychicShriekRetreatUnitAction(self : Faction, enemy : Faction, u : UnitRef, count : Int, priorAreas : $[Region], retreated : $[UnitRef], remaining : $[UnitRef])
    extends BaseFactionAction(implicit g => PsychicShriek.styled(TB) + ": retreat " + count + " unit".s(count) + " — select unit", implicit g => g.unit(u).uclass.styled(enemy) + " in " + g.unit(u).region + g.unit(u).onGate.??(" (on Gate)"))
case class TBPsychicShriekRetreatDestAction(self : Faction, enemy : Faction, u : UnitRef, dest : Region, count : Int, priorAreas : $[Region], retreated : $[UnitRef], remaining : $[UnitRef])
    extends BaseFactionAction(implicit g => PsychicShriek.styled(TB) + ": retreat " + g.unit(u).uclass.styled(enemy) + " to", implicit g => dest.elem)
case class TBPsychicShriekRetreatPickAction(self : Faction, enemy : Faction, u : UnitRef, dest : Region, count : Int, priorAreas : $[Region], retreated : $[UnitRef], remaining : $[UnitRef])
    extends BaseFactionAction(implicit g => PsychicShriek.styled(TB) + ": retreat", implicit g => g.unit(u).uclass.styled(enemy) + " to " + dest)

// -- SBR-1: OVERLAY THE MANTLE (§1.9 / §3.12.1 / §4.5) -----------------------
case class TBOverlayMantleMainAction(self : Faction)
    extends OptionFactionAction("Overlay " + TB.mantle + " on adjacent Gated Areas") with MainQuestion with Soft
case class TBOverlayMantlePickGatesAction(self : Faction, adjacentGatedPairs : $[(Region, Region)])
    extends ForcedAction with Soft {
    override def question(implicit game : Game) = "Choose 2 adjacent Gated Areas for " + TB.mantle
}
case class TBOverlayMantleGatePairAction(self : Faction, r1 : Region, r2 : Region)
    extends BaseFactionAction("Overlay " + TB.mantle + " on", implicit g => r1 + " and " + r2) with Soft
case class TBOverlayMantleAreasAction(self : Faction, r1 : Region, r2 : Region, chosen : $[Region], remaining : $[Region])
    extends ForcedAction with PowerNeutral with Soft {
    override def question(implicit game : Game) = "Choose Areas " + TB.mantle + " is touching (must include " + r1 + " and " + r2 + ")"
}
case class TBOverlayMantleAreaToggleAction(self : Faction, r : Region, r1 : Region, r2 : Region, chosen : $[Region], remaining : $[Region])
    extends BaseFactionAction("Add Area to " + TB.mantle + " adjacency (FYI: Mantle sized to just fit within 3P Australia, but can be placed to overlap a number of Areas):", r)
case class TBOverlayMantleDoneAction(self : Faction, r1 : Region, r2 : Region, chosen : $[Region])
    extends OptionFactionAction("Done".styled("power")) with Soft {
    override def question(implicit game : Game) = "Confirm " + TB.mantle + " adjacency"
}
case class TBOverlayMantlePickTransferAction(self : Faction, r1 : Region, r2 : Region, chosen : $[Region])
    extends ForcedAction with Soft {
    override def question(implicit game : Game) = "Which Gate to transfer to " + TB.mantle + "?"
}
case class TBOverlayMantleTransferAction(self : Faction, source : Region, chosen : $[Region])
    extends BaseFactionAction("Transfer Gate from", source)
// -- SBR-3: REMOVE GATE, PLACE CHTHONIAN (§1.9 / §3.12.3 / §4.5) -------------
// Anytime during TB's turn (unlimited, 0-cost, like GC Devolve). Also fires at
// end-of-Action-Phase as a fallback prompt. `then` carries the continuation.
case class TBRemoveGatePlaceChthonianMainAction(self : Faction)
    extends OptionFactionAction(RemoveGatePlaceChthonianReq.text.styled(TB) + " (free)") with MainQuestion // recorded: it gains 2 Power
case class TBRemoveGatePlaceChthonianPromptAction(self : Faction, then : ForcedAction)
    extends ForcedAction {
    override def question(implicit game : Game) = RemoveGatePlaceChthonianReq.text.styled(TB) + "?"
}
case class TBRemoveGatePlaceChthonianPickGateAction(self : Faction, then : ForcedAction)
    extends ForcedAction with Soft {
    override def question(implicit game : Game) = "Remove which Gate you Control?"
}
case class TBRemoveGatePlaceChthonianGateAction(self : Faction, r : Region, then : ForcedAction)
    extends BaseFactionAction("Remove Gate in", r) with Soft
case class TBRemoveGatePlaceChthonianPickAreaAction(self : Faction, removedGate : Region, then : ForcedAction)
    extends ForcedAction with Soft {
    override def question(implicit game : Game) = "Place " + Chthonian.styled(TB) + " in which Area your Unit occupies?"
}
case class TBRemoveGatePlaceChthonianAreaAction(self : Faction, removedGate : Region, dest : Region, then : ForcedAction)
    extends BaseFactionAction("Place " + Chthonian.styled(TB) + " in", dest)

// -- SBR-4: GATES AT EVERY GOO AREA (§1.9 / §3.12.4 / §4.5) ------------------
case class TBGatesAtGOOsMainAction(self : Faction)
    extends OptionFactionAction(GatesAtGOOsReq.text.styled(TB) + ", gain X Power") with MainQuestion
case class TBGatesAtGOOsAction(self : Faction)
    extends ForcedAction
case class TBGatesAtGOOsPlaceAction(self : Faction)
    extends ForcedAction with Soft

// -- SBR-6: SHUDDE M'ELL IN THREE GLYPHS — alt 6-Power Action (§1.9 / §3.12.6 / §4.5) --
case class TBThreeGlyphsPayAction(self : Faction)
    extends OptionFactionAction("Pay " + 6.power + " to satisfy " + ShuddeMellInThreeGlyphsReq.text.styled(TB)) with MainQuestion
case class TBThreeGlyphsPayConfirmAction(self : Faction)
    extends ForcedAction


// ============================================================================
// THE BURROWERS BENEATH (TB) EXPANSION — game-loop integration
// ============================================================================
object TBExpansion extends Expansion {

    // -- CONDITION-BASED SBR evaluation (§3.12) --------------------------------
    override def triggers()(implicit game : Game) {
        if (!game.setup.has(TB)) return
        val f = TB

        // SBR-2: 10 Tentacles in play (§3.12.2)
        f.satisfyIf(TenTentaclesReq, TenTentaclesReq.text, f.all(Tentacle).num >= 10)

        // SBR-6: Shudde M'ell Parts simultaneously in Glyph Areas /^\ and (*) and ||| (§3.12.6)
        // Uses the same glyph-area definitions as Yellow Sign's Desecrate requirements.
        val partRegions = (f.all(ShuddeMellHead) ++ f.all(ShuddeMellSegment))./(_.region).distinct
        val hasAA = partRegions.exists(r => game.board.hasGlyph(r, GlyphAA))
        val hasOO = partRegions.exists(r => game.board.hasGlyph(r, GlyphOO))
        val hasWW = partRegions.exists(r => game.board.hasGlyph(r, GlyphWW))
        f.satisfyIf(ShuddeMellInThreeGlyphsReq, ShuddeMellInThreeGlyphsReq.text, hasAA && hasOO && hasWW)
    }

    def perform(action : Action, soft : VoidGuard)(implicit game : Game) = action @@ {

        // ====================================================================
        // SETUP (§1.6 / §2.0a / §3.8.1)
        // TB sets up FIRST: 8 Power, 8 Tentacles in 8 distinct Areas, no Gate, no Acolyte.
        // ====================================================================
        case SetupFactionsAction if game.setup.has(TB) && !game.starting.contains(TB) =>
            val f = TB
            f.power = 8
            // Sentinel start — Mantle is TB's Start Area but not yet in play
            game.starting = game.starting + (TB -> TB.mantle)

            f.plans ++= $(
                TBRemoveGatePrompt,
                TBRemoveGateSkip,
                TBRemoveGateThreatOfCapture,
                TBRemoveGateThreatOfAttackOnGate,
                TBRemoveGateThreatOfAttackOnGOO,
            ) ++
            f.enemies.has(BB).$(TBRemoveGateThreatOfCatnapping) ++
            $(TBRemoveGateOpportunityEndOfPhase)

            if (options.has(QuickGame)) {
                f.commands :+= TBRemoveGateSkip
                f.commands :+= TBRemoveGateThreatOfCapture
            }
            else
                f.commands :+= TBRemoveGatePrompt

            f.plans ++= $(
                TBStalkPrompt,
                TBStalkSkipAll,
                TBStalkThreatToGate,
                TBStalkThreatToGOO,
                TBStalkThreatOfCapture,
                TBStalkThreatNoTBUnit,
                TBStalkThreatTBMoves
            )

            if (options.has(QuickGame)) {
                f.commands :+= TBStalkSkipAll
                f.commands :+= TBStalkThreatToGate
            }
            else
                f.commands :+= TBStalkPrompt

            f.log("starts with", 8.power, "and places 8", Tentacle.styled(TB), "in 8 different Areas")
            Force(TBSetupPlaceTentacleAction(f, 8))

        case TBSetupPlaceTentacleAction(self, remaining) =>
            if (remaining <= 0)
                Force(SetupFactionsAction)
            else {
                // Eligible: any map Area not already containing one of TB's Tentacles
                val placed = self.all(Tentacle)./(_.region)
                val eligible = game.board.regions.%!(placed.has)
                Ask(self).each(eligible)(r => TBSetupPlaceTentacleInAction(self, r, remaining))
            }

        case TBSetupPlaceTentacleInAction(self, r, remaining) =>
            self.place(Tentacle, r)
            self.log("placed", Tentacle.styled(TB), "in", r)
            Force(TBSetupPlaceTentacleAction(self, remaining - 1))

        // ====================================================================
        // END OF TURN: place pool Segments on Mantle (Autotomy rule)
        // ====================================================================
        case EndTurnAction(f : TB.type) if game.tbAutotomyPendingSegments =>
            Force(TBAutotomyTurnEndAction(f))

        case TBAutotomyTurnEndAction(self) =>
            val poolSegments = self.pool(ShuddeMellSegment).num
            if (poolSegments > 0 && game.tbMantleInPlay) {
                1.to(poolSegments).foreach(_ => self.place(ShuddeMellSegment, TB.mantle))
                self.log(Autotomy.styled(TB) + ": placed", poolSegments, "Segment".s(poolSegments), "from pool on", TB.mantle)
            }
            game.tbAutotomyPendingSegments = false
            self.acted = true
            NextPlayerAction(self)

        // ====================================================================
        // DOOM PHASE (§3.11 — clear Ensnare/Shriek targeted-faction tags)
        // ====================================================================
        case DoomAction(f : TB.type) =>
            implicit val asking = Asking(f)

            game.rituals(f)

            game.reveals(f)

            game.highPriests(f)

            game.hires(f)

            game.recruitsWhateley(f)

            game.motherOfMonsters(f)

            game.doomDone(f)

            asking

        case DoomDoneAction(f) if f == TB =>
            // Clear per-Action-Phase faction tags (§2.4 / §3.11)
            game.tbEnsnareTargetedThisPhase = $
            game.tbShriekTargetedThisPhase = $
            game.tbAutotomyPendingSegments = false
            game.tbChthonianSwapPending = false
            UnknownContinue

        // ====================================================================
        // MAIN ACTION (§2.7 / §3.10)
        // ====================================================================
        case MainAction(f : TB.type) if f.active.not =>
            implicit val asking = Asking(f)

            game.reveals(f)

            + NextPlayerAction(f).as("Skip")("" + f + " action")

            asking

        case MainAction(f : TB.type) if f.acted =>
            implicit val asking = Asking(f)

            // Thousand Writhing Maws (§1.5.1 / §3.6.3): this post-Action branch is
            // also reached by the Remove-Gate-Place-Chthonian SBR's "then" continuation
            // (it does not clear f.acted), which can bank the 2 Power needed for a
            // double recruit mid-turn. Without this offer here, that Power had no way
            // to reach Thousand Writhing Maws on the same turn, so the bot fell
            // through to EndTurnAction and only got another chance to recruit via
            // normal moves on a later turn (creator-reported recurrence 2026-11-09).
            // 2026-11-09: gated behind tbChthonianSwapPending (one-shot, cleared right
            // below) instead of a bare f.power >= 2 check -- the earlier fix offered
            // this on ANY leftover Power in this branch, so a fresh game's ordinary
            // starting Power kept re-entering this menu turn after turn (PreMainAction
            // loops back here whenever acted is already true) and recruiting over and
            // over instead of ever returning to the pre-Action menu to build Gates
            // (creator-reported regression, 6 Cadavolytes + 2 Tentacles in one action,
            // zero Gates built, 2026-11-09).
            if (game.tbChthonianSwapPending) {
                game.tbChthonianSwapPending = false
                if (f.power >= 2 && tbMawsEligibleTypes(f).any)
                    + TBWrithingMawsMainAction(f)
            }

            game.controls(f)

            if (f.hasAllSB) {
                val enough = game.nexed.any.?(game.queue.%(_.attacker == f).%(_.effect.has(EnergyNexus))./(_.arena)).|(f.battled)
                val battleAreas = game.board.regions.nex ++ game.tbMantleInPlay.??($(TB.mantle))
                val validAreas = battleAreas.%(f.affords(1)).diff(enough).%(r => game.factionlike.but(f).exists(f.canAttack(r)))
                if (validAreas.any)
                    + TBUnlimitedBattleMainAction(f, validAreas)
            }

            // Abyssal Cline is only offered before the main Action (creator request
            // 2026-11-05) — not repeated here in the post-Action branch.

            // SBR-3: Remove a Gate, place a Chthonian (Unlimited, 0-Cost)
            // 2026-11-07: creator priority -- not just deprioritized but withheld
            // entirely from the menu until Shudde M'ell has been awakened at least
            // once. A -1000 eval score isn't a hard block under BotX's lexicographic
            // compare (it only wins if every other candidate scores closer to 0),
            // so EndTurnAction (scored ~0) was still losing to it. Filtering the
            // action out of the menu before evaluation, same pattern as the
            // BotGateLockout fix in BotX.scala, makes this a real block.
            // 2026-11-08: creator priority -- also withheld unless at least one
            // Segment is in play (on the Mantle via Behemoth), not just withheld
            // until Shudde M'ell is awakened.
            // 2026-11-09/10: confirmed via a live-game browser replay that this
            // offer is correctly withheld when TB controls zero Gates -- the
            // ability's cost is "remove a Gate you Control", so with none to
            // remove there is nothing to offer. The "catastrophe versus blindness"
            // report (0 Power, Segment in play, ability allegedly skipped) traced
            // to exactly this: hasGate=false at the moment Power hit 0. Working as
            // designed, not a bug; diagnostic trace removed now that the cause is
            // confirmed.
            if (game.tbShuddeMellEverAwakened && f.all(ShuddeMellSegment).any && f.needs(RemoveGatePlaceChthonianReq) && f.gates.any && f.pool(Chthonian).any && f.allInPlay.any)
                + TBRemoveGatePlaceChthonianMainAction(f)

            game.reveals(f)

            game.endTurn(f)(true)

            asking

        case MainAction(f : TB.type) =>
            implicit val asking = Asking(f)

            // SBR-1: Overlay the Mantle — removed from action menu per creator.
            // It fires immediately (not as an action) from BuildGateAction and AfterAction.

            // Thousand Writhing Maws: 2-Power double recruit/summon (§1.5.1 / §3.6.3)
            // Offered FIRST in the action menu (creator request 2026-06-19).
            // Eligible types come from the pool, so loyalty-card Neutrals count
            // (see tbMawsEligibleTypes).
            if (f.power >= 2 && tbMawsEligibleTypes(f).any)
                + TBWrithingMawsMainAction(f)

            game.moves(f)
            game.captures(f)
            game.recruits(f)

            if (f.hasAllSB) {
                val enough = game.nexed.any.?(game.queue.%(_.attacker == f).%(_.effect.has(EnergyNexus))./(_.arena)).|(f.battled)
                val battleAreas = game.board.regions.nex ++ game.tbMantleInPlay.??($(TB.mantle))
                val validAreas = battleAreas.%(f.affords(1)).diff(enough).%(r => game.factionlike.but(f).exists(f.canAttack(r)))
                if (validAreas.any)
                    + TBUnlimitedBattleMainAction(f, validAreas)
            }

            game.battles(f)
            game.controls(f)
            game.builds(f)
            game.summons(f)
            game.awakens(f)
            game.independents(f)

            // Abyssal Cline: Move any Part to the Mantle (0-Cost Unlimited, §1.8 / §3.4.3)
            if (game.tbMantleInPlay && game.tbShuddeMellEverAwakened) {
                val partsNotOnMantle = (f.all(ShuddeMellHead) ++ f.all(ShuddeMellSegment)).%(_.region != TB.mantle)
                if (partsNotOnMantle.any)
                    + TBMovePartToMantleMainAction(f)
            }

            // Ensnare (§1.10 SB5): Action Cost 1, requires Head in play
            if (f.can(Ensnare) && f.power >= 1 && f.all(ShuddeMellHead).any) {
                val tentacleAreas = f.onMap(Tentacle)./(_.region).distinct
                // Holy Ground cathedrals cannot be moved, so an enemy is only a valid
                // Ensnare target if it has at least one movable unit in the area.
                val validTargets = tentacleAreas./~(r =>
                    game.factions.but(f).%(e => !game.tbEnsnareTargetedThisPhase.has(e) && e.at(r).%(_.canBeMoved).any)./(e => (e, r)))
                if (validTargets.any)
                    + TBEnsnareMainAction(f)
            }

            // Psychic Shriek (§1.10 SB6): Action Cost 1, requires Mantle in play
            if (f.can(PsychicShriek) && f.power >= 1 && game.tbMantleInPlay) {
                val validEnemies = game.factions.but(f).%(e =>
                    !game.tbShriekTargetedThisPhase.has(e) && e.allInPlay.any && !e.hibernating)
                if (validEnemies.any)
                    + TBPsychicShriekMainAction(f)
            }

            // SBR-3: Remove a Gate, place a Chthonian (Unlimited, 0-Cost, anytime during turn like GC Devolve)
            // 2026-11-07: creator priority -- withheld from the menu until Shudde
            // M'ell has been awakened at least once. See matching comment above.
            // 2026-11-08: creator priority -- also withheld unless at least one
            // Segment is in play. See matching comment above.
            // 2026-11-09/10: confirmed correctly withheld with zero Gates controlled
            // -- see matching comment in the f.acted branch above.
            if (game.tbShuddeMellEverAwakened && f.all(ShuddeMellSegment).any && f.needs(RemoveGatePlaceChthonianReq) && f.gates.any && f.pool(Chthonian).any && f.allInPlay.any)
                + TBRemoveGatePlaceChthonianMainAction(f)

            // SBR-4: Gates at every GOO Area (Action, pay 8 Power)
            // Per the rule text, TB may always attempt this Action once it can afford it —
            // there is no rules requirement that an ungated GOO Area exist first. Even if
            // 0 Gates end up being placed, the 8-Power payment still satisfies the requirement.
            if (f.needs(GatesAtGOOsReq) && f.power >= 8)
                + TBGatesAtGOOsMainAction(f)

            // SBR-6: 3-Glyph alt 6-Power Action
            if (f.needs(ShuddeMellInThreeGlyphsReq) && f.power >= 6)
                + TBThreeGlyphsPayAction(f)

            game.neutralSpellbooks(f)
            game.libraryActions(f)
            game.highPriests(f)
            game.reveals(f)

            game.endTurn(f)(f.battled.any || game.nexed.any)

            asking

        // ====================================================================
        // UNLIMITED BATTLE: Post-acted battle (routes to standard attack flow)
        // ====================================================================
        case TBUnlimitedBattleMainAction(self, l) =>
            Force(AttackMainAction(self, l, None))

        // ====================================================================
        // THOUSAND WRITHING MAWS: 2-Power double recruit/summon (§3.6.3)
        // ====================================================================
        case TBWrithingMawsMainAction(self) =>
            implicit val asking = Asking(self)
            tbMawsEligibleTypes(self).foreach { uc =>
                + TBWrithingMawsTypeAction(self, uc)
            }
            + CancelAction
            asking

        case TBWrithingMawsTypeAction(self, uc) =>
            Force(TBWrithingMawsPlaceFirstAction(self, uc))

        case TBWrithingMawsPlaceFirstAction(self, uc) =>
            // Eligible regions: standard recruit/summon placement rules
            // Cultists excluded from MoonHold (BB Moon only; Mantle is unrestricted per creator)
            val areas = if (uc.utype == Cultist)
                (game.board.regions ++ game.tbMantleInPlay.??($(TB.mantle))).%(r => self.at(r).any || self.gates.has(r)).%!(_.is[MoonHold])
            else
                self.gates
            Ask(self).each(areas)(r => TBWrithingMawsPlaceSecondAction(self, uc, r).as(r)(ThousandWrithingMaws.styled(self), ": place first", uc.styled(self), "in")).cancel

        case TBWrithingMawsPlaceSecondAction(self, uc, r1) =>
            val areas = if (uc.utype == Cultist)
                (game.board.regions ++ game.tbMantleInPlay.??($(TB.mantle))).%(r => self.at(r).any || self.gates.has(r)).%!(_.is[MoonHold])
            else
                self.gates
            Ask(self).each(areas)(r => TBWrithingMawsAction(self, uc, r1, r).as(r)(ThousandWrithingMaws.styled(self), ": place second", uc.styled(self), "in")).cancel

        case TBWrithingMawsAction(self, uc, r1, r2) =>
            self.power -= 2
            self.place(uc, r1)
            self.place(uc, r2)
            self.log(ThousandWrithingMaws.styled(self) + ": placed two", uc.styled(self), "in", r1, "and", r2)
            // Check Behemoth: if Power hit 0
            tbCheckBehemoth(EndAction(self))

        // ====================================================================
        // BEHEMOTH: Move Part to Mantle (0-Cost Unlimited, §3.4.3)
        // ====================================================================
        case TBMovePartToMantleMainAction(self) =>
            val parts = (self.all(ShuddeMellHead) ++ self.all(ShuddeMellSegment)).%(_.region != TB.mantle)
            Force(TBMovePartToMantlePickAction(self, parts./(_.ref)))

        case TBMovePartToMantlePickAction(self, parts) =>
            implicit val asking = Asking(self)
            parts.foreach { ur =>
                + TBMovePartToMantleAction(self, ur).as(game.unit(ur).uclass.styled(TB) + " in " + game.unit(ur).region)
            }
            + CancelAction
            asking

        case TBMovePartToMantleAction(self, part) =>
            val u = game.unit(part)
            val from = u.region
            u.region = TB.mantle
            u.onGate = false
            self.log(AbyssalCline.styled(TB) + ": moved", u.uclass.styled(TB), "from", from, "to", TB.mantle)
            // Chronophage: moving a Part (a Unit) to the Mantle → offer Hound teleport (A23).
            // Unlimited — return to main action (FCG #19) after any teleport.
            CronophageAfterMoveAction(self, MainAction(self))

        // Behemoth: Segment-on-zero-Power (automatic)
        case TBBehemothSegmentAction(self, then) =>
            if (game.tbShuddeMellEverAwakened && game.tbMantleInPlay && self.pool(ShuddeMellSegment).any) {
                self.place(ShuddeMellSegment, TB.mantle)
                self.log(Behemoth.styled(TB) + ": Power reached 0 — placed", ShuddeMellSegment.styled(TB), "on", TB.mantle)
                // Latch this 0-crossing so the generic watcher does not place a
                // second Segment for the same drop to 0.
                game.tbBehemothZeroLatched = true
            }
            Force(then)

        // ====================================================================
        // STALK: Post-Move relocation (§3.10.1)
        // Trigger: immediately after ANY faction's Move Action (per guide §1.10 SB1:
        // "Immediately after any faction's Move Action, you may relocate a single
        // Cultist to a Moved Unit's Area.")
        // ====================================================================
        case TBStalkMainAction(self, movedRegions, mover) =>
            // REPLAY COMPATIBILITY (mirrors FB Cyclopean Gaze, FactionFB.scala:1762-1764):
            // this prompt is fired via Force from the recorded MoveDoneAction(mover), but
            // the "relocate a Cultist?" decision itself is an out-of-turn interrupt. The
            // relocation (TBStalkAction) and — as of the paired fix above — the skip
            // (TBStalkSkipAction) are RECORDED, so a fresh decision now persists. But logs
            // written before the skip was recorded (incl. the reported async-reload fault
            // in cwo game oxacpscnvdalkupp) have MoveDoneAction followed directly by the
            // NEXT turn's action, with no recorded Stalk decision: on reload the dropped
            // soft prompt left EndAction(mover) un-fired, so the mover (e.g. AA) got a
            // SECOND action. Guard: if replaying and the next recorded action is neither a
            // Stalk relocation nor a Stalk skip, the mover was skipped historically — end
            // their action deterministically so play passes to the next faction.
            if (game.nextReplayActionHint.exists(h => !(h.startsWith("TBStalkAction") || h.startsWith("TBStalkSkip"))))
                EndAction(mover)
            else {
                implicit val asking = Asking(self)
                + TBStalkUseAction(self, movedRegions, mover)
                + TBStalkSkipAction(self, mover)
                asking
            }

        case TBStalkUseAction(self, movedRegions, mover) =>
            Force(TBStalkPickCultistAction(self, movedRegions, mover))

        case TBStalkSkipAction(self, mover) =>
            EndAction(mover)

        case TBStalkPickCultistAction(self, movedRegions, mover) =>
            val cultists = self.allInPlay.%(u => u.uclass.utype == Cultist)
            if (cultists.none)
                EndAction(mover)
            else
                Ask(self).each(cultists)(u =>
                    TBStalkDestAction(self, u.ref, movedRegions, mover)
                        .as(u.uclass.styled(TB) + " in " + u.region)).cancel

        case TBStalkDestAction(self, cultist, movedRegions, mover) =>
            // Destination = any of the just-Moved Units' Areas
            Ask(self).each(movedRegions)(r =>
                TBStalkAction(self, cultist, r, mover).as(r)(Stalk.styled(TB), ": relocate to")).cancel

        case TBStalkAction(self, cultist, dest, mover) =>
            val u = game.unit(cultist)
            val from = u.region
            u.region = dest
            u.onGate = false
            self.log(Stalk.styled(TB) + ": relocated", u.uclass.styled(TB), "from", from, "to", dest)
            // Per creator ruling (Q5, 2026-11-10): Stalk firing off an ENEMY's Move
            // (mover != self) must not let TB seize an uncontrolled gate at the
            // destination on that enemy's turn. Stalk chained off TB's own Move
            // (mover == self, the "...TB moves a Unit" condition) is TB's own turn
            // and still gains the gate normally.
            // Per creator ruling (Q7, 2026-11-15): gate control is itself an
            // unlimited action, which (per the rules) requires an active/powered
            // turn except for TI's Eternal Servitude. TB at 0 Power has no turn
            // to attach the gain to, so suppress it regardless of who moved.
            game.checkGatesGained(self, (mover != self || self.power == 0).$(dest))

            // TB: immediately trigger Mantle overlay if 2 adjacent gates now exist
            val mantleReady =
                if (self == TB && TB.needs(OverlayMantleReq) && !game.tbMantleInPlay) {
                    val ownGates = TB.gates
                    val adjacentPairs = ownGates./~(r1 =>
                        ownGates.%(r2 => r1 != r2 && game.board.connected(r1).has(r2))./(r2 => (r1, r2)))
                        .map { case (a, b) => if (a.hashCode <= b.hashCode) (a, b) else (b, a) }.distinct
                    adjacentPairs.any
                } else false

            if (mantleReady)
                Force(TBOverlayMantleMainAction(TB))
            else
                EndAction(mover)

        // ====================================================================
        // AUTOTOMY: Pre-Kill-Assignment Kill transfer (§3.10.2)
        // ====================================================================
        case TBAutotomyUseAction(self) =>
            val segments = (self.all(ShuddeMellSegment))./(_.ref)
            Force(TBAutotomyPickSegmentAction(self, segments))

        case TBAutotomySkipAction(self) =>
            self.log(Autotomy.styled(TB) + ": declined")
            UnknownContinue

        case TBSubterranePainUseAction(self) =>
            game.battle.foreach(_.tbSubterranePainConsent = true)
            self.log(Subterrane.styled(TB) + ": allowed for enemy-controlled retreats")
            UnknownContinue

        case TBSubterranePainSkipAction(self) =>
            game.battle.foreach(_.tbSubterranePainConsent = false)
            self.log(Subterrane.styled(TB) + ": denied — enemy retreats limited to adjacent areas")
            UnknownContinue

        case TBAutotomyPickSegmentAction(self, segments) =>
            val arena = game.battle.map(_.arena).|(TB.mantle)
            Ask(self).each(segments)(ur =>
                TBAutotomyAction(self, ur, game.unit(ur).region, arena)
                    .as(Autotomy.styled(TB) + ": apply Kill to " + ShuddeMellSegment.styled(TB) + " in " + game.unit(ur).region))

        case TBAutotomyAction(self, segment, retreatDest, arena) =>
            // Kill the chosen Segment (absorbs one Kill from opponent)
            val segUnit = game.unit(segment)
            val segRegion = segUnit.region

            game.eliminate(segUnit)

            // Also remove from battle forces if the Segment was in this battle
            game.battle.foreach { b =>
                val tbSide = if (b.attacker == TB) b.attackers else b.defenders
                tbSide.forces = tbSide.forces.%(_.ref != segment)
            }

            self.log(Autotomy.styled(TB) + ": Kill transferred to", ShuddeMellSegment.styled(TB), "in", segRegion)

            // Elder Signs are NOT granted here. The pool count must include any Segment
            // killed by the remaining kill assignment that runs after this transfer, so
            // the "1 Elder Sign per Segment in pool" grant is deferred to TBAutotomyPhase
            // (after all Kills are assigned this battle).

            // VENGEANCE FIX: When YS uses Vengeance, kills may have already been assigned to TB units
            // (e.g., Head). Autotomy transfers that kill to the Segment, so we must "undo" any kill
            // that was assigned to a TB unit (typically the Head) and restore it to Alive.
            game.battle.foreach { b =>
                val tbSide = if (b.attacker == TB) b.attackers else b.defenders
                tbSide.forces.foreach { u =>
                    if (u.health == Killed && u.ref != segment) {
                        u.health = Alive
                        self.log(Autotomy.styled(TB) + ": Kill on", u.uclass.styled(TB), "transferred to Segment")
                    }
                    // Handle double-HP units (if any future TB unit has DoubleHP)
                    u.health = u.health match {
                        case DoubleHP(Killed, Alive) => DoubleHP(Alive, Alive)
                        case DoubleHP(Alive, Killed) => DoubleHP(Alive, Alive)
                        case DoubleHP(Killed, Killed) => DoubleHP(Alive, Killed)
                        case other => other
                    }
                }
            }

            // Remove one Kill from opponent's rolls so TB has one fewer Kill to assign
            game.battle.foreach { b =>
                val opponentSide = if (b.attacker == TB) b.defenders else b.attackers
                val idx = opponentSide.rolls.indexOf(Kill)
                if (idx >= 0)
                    opponentSide.rolls = opponentSide.rolls.patch(idx, Nil, 1)
            }

            // Set flag so post-kill retreat fires and pains are skipped
            game.battle.foreach(_.tbAutotomyUsed = true)
            // Mark that segments should be placed on Mantle at end of turn
            game.tbAutotomyPendingSegments = true

            // Return to kill assignment
            UnknownContinue

        case TBAutotomyRetreatAction(self, segment, arena) =>
            // Post-kill-assignment: choose adjacent area to retreat all surviving TB units
            val adjacent = game.board.connected(arena) ++ tbMantleEdges(arena)
            Ask(self).each(adjacent.distinct)(r =>
                TBAutotomyRetreatExecuteAction(self, r, arena))

        case TBAutotomyRetreatExecuteAction(self, retreatDest, arena) =>
            // Replay safety: if autotomy hasn't fired yet (TBAutotomyAction missing from log),
            // perform the kill reduction here so existing recorded games replay correctly.
            game.battle.foreach { b =>
                if (!b.tbAutotomyUsed) {
                    // Find a segment to eliminate (prefer one in the battle arena)
                    val tbSide = if (b.attacker == TB) b.attackers else b.defenders
                    val segInBattle = tbSide.forces.%(_.uclass == ShuddeMellSegment)
                    val segOnMap = self.onMap(ShuddeMellSegment)
                    val segToKill = segInBattle.any.?(segInBattle.first).|(segOnMap.headOption.orNull)
                    if (segToKill != null) {
                        val segRegion = segToKill.region
                        game.eliminate(segToKill)
                        tbSide.forces = tbSide.forces.%(_.ref != segToKill.ref)
                        self.log(Autotomy.styled(TB) + " (replay): Kill transferred to", ShuddeMellSegment.styled(TB), "in", segRegion)

                        val segmentsInPool = self.pool(ShuddeMellSegment).num
                        if (segmentsInPool > 0) {
                            self.takeES(segmentsInPool)
                            self.log(Autotomy.styled(TB) + ": gained", segmentsInPool.es, "for", segmentsInPool, "Segment".s(segmentsInPool), "in pool")
                        }
                    }

                    // Remove one Kill from opponent's rolls
                    val opponentSide = if (b.attacker == TB) b.defenders else b.attackers
                    val idx = opponentSide.rolls.indexOf(Kill)
                    if (idx >= 0)
                        opponentSide.rolls = opponentSide.rolls.patch(idx, Nil, 1)

                    b.tbAutotomyUsed = true
                    game.tbAutotomyPendingSegments = true
                }
            }

            // Retreat all surviving TB units from battle area
            val toRetreat = self.at(arena)
            toRetreat.foreach { u => u.region = retreatDest; u.onGate = false }
            if (toRetreat.any)
                self.log(Autotomy.styled(TB) + ": retreated", toRetreat.num, "unit".s(toRetreat.num), "to", retreatDest)

            // Segments placed on Mantle at end of turn (Done press), not here
            UnknownContinue

        // ====================================================================
        // ENSNARE (§3.10.5)
        // ====================================================================
        case TBEnsnareMainAction(self) =>
            val tentacleAreas = self.onMap(Tentacle)./(_.region).distinct
            // Only enemies with a movable unit here are valid (Holy Ground cathedrals can't be moved).
            val validTargets = tentacleAreas./~(r =>
                game.factions.but(self).%(e => !game.tbEnsnareTargetedThisPhase.has(e) && e.at(r).%(_.canBeMoved).any)./(e => (e, r)))
            Force(TBEnsnarePickEnemyAction(self, validTargets))

        case TBEnsnarePickEnemyAction(self, targets) =>
            implicit val asking = Asking(self)
            targets.foreach { case (enemy, area) =>
                + TBEnsnareTargetAction(self, enemy, area)
            }
            + CancelAction
            asking

        case TBEnsnareTargetAction(self, enemy, area) =>
            // Pay 1 Power
            self.power -= 1
            // Mark this faction as targeted this phase
            game.tbEnsnareTargetedThisPhase :+= enemy
            self.log(Ensnare.styled(TB) + ": targeting", enemy.full, "in", area)
            // Check Behemoth
            tbCheckBehemoth(TBEnsnareAfterBehemothAction(self, enemy, area))

        case TBEnsnareAfterBehemothAction(self, enemy, area) =>
            // Roll 1 D6
            RollD6(g => Ensnare.styled(TB) + ": roll for " + enemy.full, roll => TBEnsnareRollAction(self, enemy, area, roll))

        case TBEnsnareRollAction(self, enemy, area, roll) =>
            val headArea = self.all(ShuddeMellHead).headOption.map(_.region).|(TB.mantle)
            val count = math.min(roll, enemy.power)
            self.log(Ensnare.styled(TB) + ": rolled", roll, "— relocate", count, "unit".s(count))
            if (count <= 0)
                EndAction(self)
            else {
                // Holy Ground cathedrals cannot be moved, so they are never relocated.
                val enemyUnits = enemy.at(area).%(_.canBeMoved)./(_.ref)
                Force(TBEnsnareRelocateAction(enemy, enemy, area, headArea, count, $, enemyUnits))
            }

        case TBEnsnareRelocateAction(self, enemy, area, headArea, count, relocated, remaining) =>
            if (count <= 0 || remaining.none)
                EndAction(TB)
            else if (remaining.num == 1)
                Force(TBEnsnareRelocatePickAction(self, enemy, remaining.head, area, headArea, count, relocated, remaining))
            else {
                // FCG #26: enemy picks which units relocate (self = enemy for border color)
                Ask(self).each(remaining)(ur =>
                    TBEnsnareRelocatePickAction(self, enemy, ur, area, headArea, count, relocated, remaining))
            }

        case TBEnsnareRelocatePickAction(self, enemy, u, area, headArea, count, relocated, remaining) =>
            val unit = game.unit(u)
            unit.region = headArea
            unit.onGate = false
            TB.log(Ensnare.styled(TB) + ": relocated", unit.uclass.styled(enemy), "to", headArea)
            Force(TBEnsnareRelocateAction(self, enemy, area, headArea, count - 1, relocated :+ u, remaining.but(u)))

        // ====================================================================
        // PSYCHIC SHRIEK (§3.10.6)
        // ====================================================================
        case TBPsychicShriekMainAction(self) =>
            // The spellbook says "choose enemy (not Hibernating)". The action menu
            // already applies that filter, but this pick list used to omit it, so a
            // Hibernating Windwalker (or a Sleeper Hibernating via Ancient Sorcery)
            // could still be selected once Shriek was offered for some other enemy.
            val validEnemies = game.factions.but(self).%(e =>
                !game.tbShriekTargetedThisPhase.has(e) && e.allInPlay.any && !e.hibernating)
            Force(TBPsychicShriekPickEnemyAction(self, validEnemies))

        case TBPsychicShriekPickEnemyAction(self, enemies) =>
            implicit val asking = Asking(self)
            enemies.foreach { enemy =>
                + TBPsychicShriekTargetAction(self, enemy)
            }
            + CancelAction
            asking

        case TBPsychicShriekTargetAction(self, enemy) =>
            // Pay 1 Power
            self.power -= 1
            // Mark this faction as targeted this phase
            game.tbShriekTargetedThisPhase :+= enemy
            self.log(PsychicShriek.styled(TB) + ": targeting", enemy.full)
            // Check Behemoth
            tbCheckBehemoth(TBShriekAfterBehemothAction(self, enemy))

        case TBShriekAfterBehemothAction(self, enemy) =>
            // Roll 2 D6
            RollD6(g => PsychicShriek.styled(TB) + ": first die for " + enemy.full, roll1 =>
                TBPsychicShriekRollAction(self, enemy, roll1))

        case TBPsychicShriekRollAction(self, enemy, roll1) =>
            // Need second die — chain another roll
            RollD6(g => PsychicShriek.styled(TB) + ": second die for " + enemy.full, roll2 => {
                val totalRoll = roll1 + roll2
                val count = math.min(totalRoll, 2 * enemy.power)
                println(s"[PSYCH SHRIEK TRACE] Rolled $totalRoll against ${enemy.full}. Enemy power: ${enemy.power}. Retreat count: $count")
                self.log(PsychicShriek.styled(TB) + ": rolled", totalRoll, "— retreat", count, "unit".s(count))
                enemy.log("must retreat", count, "unit".s(count), "(" + PsychicShriek.styled(TB) + ")")
                // Snapshot enemy's current occupied MAP areas (before retreat) — exclude off-map units (Sorcery, Slumber, etc.)
                // Also exclude Buildings (immobile, cannot be forced to retreat per standard CW rules).
                // GOOs ARE included per creator ruling (2026-09-01): all units can be targeted; matches the
                // no-exclusion pattern used by CS Effulgent Sacrifice's forced retreat.
                val onMapUnits = enemy.allInPlay.%(u => u.region.onMap && u.uclass.utype != Building)
                val priorAreas = onMapUnits./(_.region).distinct
                val enemyUnits = onMapUnits./(_.ref)
                println(s"[PSYCH SHRIEK TRACE] Enemy units on map: ${onMapUnits.map(u => s"${u.uclass}@${u.region}").mkString(", ")}")
                TBPsychicShriekRetreatAction(enemy, enemy, count, priorAreas, $, enemyUnits)
            })

        case TBPsychicShriekRetreatAction(self, enemy, count, priorAreas, retreated, remaining) =>
            if (count <= 0 || remaining.none)
                EndAction(TB)
            else {
                println(s"[PSYCH SHRIEK RETREAT] Count: $count, Remaining units: ${remaining.size}")
                println(s"[PSYCH SHRIEK RETREAT] Prior areas: ${priorAreas.mkString(", ")}")
                println(s"[PSYCH SHRIEK RETREAT] TB gates: ${TB.gates.mkString(", ")}")
                // Find units that have at least one valid retreat destination
                val unitsWithDests = remaining.%(ur => {
                    val unitRegion = game.unit(ur).region
                    val u = game.unit(ur)
                    val adjacent = game.board.connected(unitRegion)
                    val validDests = adjacent.%(r => !priorAreas.has(r) && !TB.gates.has(r))
                    println(s"[PSYCH SHRIEK RETREAT] Unit: ${u.uclass} at ${unitRegion}, Adjacent: ${adjacent.mkString(", ")}, Valid dests: ${validDests.mkString(", ")}")
                    validDests.any
                })
                println(s"[PSYCH SHRIEK RETREAT] Units with valid destinations: ${unitsWithDests.size}")
                if (unitsWithDests.none) {
                    // Defense-in-depth: never eliminate GOOs or Buildings (they were already filtered at line 946,
                    // but if this action was recorded in an old game log before the filter, replay-protect by skipping them here)
                    val gone = game.tiFuryFilter(TB, remaining./(game.unit).%!(u => u.uclass.isGOO || u.uclass.utype == Building))./(_.ref)
                    remaining.%(ur => gone.has(ur) || game.unit(ur).uclass.isGOO || game.unit(ur).uclass.utype == Building).foreach { ur =>
                        val u = game.unit(ur)
                        if (u.uclass.isGOO || u.uclass.utype == Building) {
                            println(s"[PSYCH SHRIEK DEFENSE] Refusing to eliminate ${u.uclass.utype} ${u.uclass} (recorded in old game log before GOO/Building filter fix)")
                        } else {
                            println(s"[PSYCH SHRIEK TRACE] Eliminating ${u.uclass} (${u.faction}) at ${u.region} due to no retreat destinations. Enemy faction: ${enemy}. Enemy power before: ${enemy.power}")
                            game.eliminate(u)
                            println(s"[PSYCH SHRIEK TRACE] After eliminate: Enemy power now: ${enemy.power}")
                        }
                    }
                    TB.log(PsychicShriek.styled(TB) + ": no legal destinations" + (gone.any || remaining.none).??(" — eliminated remaining units"))
                    EndAction(TB)
                } else if (unitsWithDests.num == 1) {
                    val ur = unitsWithDests.head
                    val unitRegion = game.unit(ur).region
                    val adjacent = game.board.connected(unitRegion)
                    val validDests = adjacent.%(r => !priorAreas.has(r) && !TB.gates.has(r))
                    if (validDests.num == 1)
                        Force(TBPsychicShriekRetreatPickAction(self, enemy, ur, validDests.head, count, priorAreas, retreated, remaining))
                    else
                        Force(TBPsychicShriekRetreatUnitAction(self, enemy, ur, count, priorAreas, retreated, remaining))
                } else {
                    // Step 1: enemy picks which unit to retreat
                    implicit val asking = Asking(self)
                    unitsWithDests.foreach { ur =>
                        + TBPsychicShriekRetreatUnitAction(self, enemy, ur, count, priorAreas, retreated, remaining)
                    }
                    asking
                }
            }

        case TBPsychicShriekRetreatUnitAction(self, enemy, u, count, priorAreas, retreated, remaining) =>
            // Step 2: enemy picks where the selected unit retreats to
            val unitRegion = game.unit(u).region
            val adjacent = game.board.connected(unitRegion)
            val validDests = adjacent.%(r => !priorAreas.has(r) && !TB.gates.has(r))
            if (validDests.num == 1)
                Force(TBPsychicShriekRetreatPickAction(self, enemy, u, validDests.head, count, priorAreas, retreated, remaining))
            else {
                implicit val asking = Asking(self)
                validDests.foreach { r =>
                    + TBPsychicShriekRetreatDestAction(self, enemy, u, r, count, priorAreas, retreated, remaining)
                }
                asking
            }

        case TBPsychicShriekRetreatDestAction(self, enemy, u, dest, count, priorAreas, retreated, remaining) =>
            Force(TBPsychicShriekRetreatPickAction(self, enemy, u, dest, count, priorAreas, retreated, remaining))

        case TBPsychicShriekRetreatPickAction(self, enemy, u, dest, count, priorAreas, retreated, remaining) =>
            val unit = game.unit(u)
            // Defense-in-depth: refuse to move Buildings even if somehow recorded in an old game log
            // before the 2026-07-17 filter fix (Buildings are immobile and cannot retreat).
            // GOOs are no longer refused here — they retreat normally per the 2026-09-01 ruling.
            if (unit.uclass.utype == Building) {
                println(s"[PSYCH SHRIEK DEFENSE] Refusing to retreat ${unit.uclass.utype} ${unit.uclass} (recorded in old game log before Building filter fix)")
                // Skip this unit and continue with remaining count
                Force(TBPsychicShriekRetreatAction(self, enemy, count - 1, priorAreas, retreated :+ u, remaining.but(u)))
            } else {
                unit.region = dest
                unit.onGate = false
                TB.log(PsychicShriek.styled(TB) + ": retreated", unit.uclass.styled(enemy), "to", dest)
                Force(TBPsychicShriekRetreatAction(self, enemy, count - 1, priorAreas, retreated :+ u, remaining.but(u)))
            }

        // ====================================================================
        // SBR-1: OVERLAY THE MANTLE (§3.12.1)
        // ====================================================================
        case TBOverlayMantleMainAction(self) =>
            val ownGates = self.gates
            val adjacentPairs = ownGates./~(r1 =>
                ownGates.%(r2 => r1 != r2 && game.board.connected(r1).has(r2))./(r2 => (r1, r2)))
                .map { case (a, b) => if (a.hashCode <= b.hashCode) (a, b) else (b, a) }.distinct
            if (adjacentPairs.num == 1)
                Force(TBOverlayMantleGatePairAction(self, adjacentPairs.head._1, adjacentPairs.head._2))
            else
                Force(TBOverlayMantlePickGatesAction(self, adjacentPairs))

        case TBOverlayMantlePickGatesAction(self, pairs) =>
            implicit val asking = Asking(self)
            pairs.foreach { case (r1, r2) =>
                + TBOverlayMantleGatePairAction(self, r1, r2)
            }
            + CancelAction
            asking

        case TBOverlayMantleGatePairAction(self, r1, r2) =>
            // Nominate Areas the Mantle touches (must include r1 and r2)
            // Available: all connected areas of r1 and r2, plus r1 and r2 themselves
            val candidates = (game.board.connected(r1) ++ game.board.connected(r2) ++ $(r1, r2)).distinct
            Force(TBOverlayMantleAreasAction(self, r1, r2, $(r1, r2), candidates.but(r1).but(r2)))

        case TBOverlayMantleAreasAction(self, r1, r2, chosen, remaining) =>
            implicit val asking = Asking(self)
            // Can add more areas or finish (minimum = the 2 gated areas, already in chosen)
            remaining.foreach { r =>
                + TBOverlayMantleAreaToggleAction(self, r, r1, r2, chosen, remaining)
            }
            // Done option — at least the 2 gated areas are chosen
            + TBOverlayMantleDoneAction(self, r1, r2, chosen)
            + CancelAction
            asking

        case TBOverlayMantleAreaToggleAction(self, r, r1, r2, chosen, remaining) =>
            Force(TBOverlayMantleAreasAction(self, r1, r2, chosen :+ r, remaining.but(r)))

        case TBOverlayMantleDoneAction(self, r1, r2, chosen) =>
            Force(TBOverlayMantlePickTransferAction(self, r1, r2, chosen))

        case TBOverlayMantlePickTransferAction(self, r1, r2, chosen) =>
            val gatedAreas = $(r1, r2).%(self.gates.has(_))
            // "Done" is not recorded, so always ask, even for a single Gate
            implicit val asking = Asking(self)
            gatedAreas.foreach { r =>
                + TBOverlayMantleTransferAction(self, r, chosen)
            }
            asking

        case TBOverlayMantleTransferAction(self, source, chosen) =>
            game.tbMantleInPlay = true
            game.tbMantleAreas = chosen
            // Remove gate from source area
            self.gates = self.gates.but(source)
            game.gates = game.gates.but(source)
            game.tbSBR4Gates = game.tbSBR4Gates.but(source)  // Clean up SBR4 flag if transferring an SBR4 gate
            // Transfer gate to the Mantle
            self.gates :+= TB.mantle
            game.gates :+= TB.mantle
            // Move the acolyte from the source gate to the Mantle
            val gateKeeper = self.at(source).%(u => u.onGate && u.uclass.utype == Cultist).headOption
            gateKeeper match {
                case Some(u) =>
                    u.region = TB.mantle
                    u.onGate = true
                case None =>
                    val poolCultist = self.pool.%(_.uclass.utype == Cultist).headOption
                    poolCultist.foreach { u =>
                        self.place(u.uclass, TB.mantle)
                        self.at(TB.mantle).%(_.uclass.utype == Cultist).last.onGate = true
                    }
            }
            self.log("Overlaid", TB.mantle, "on", chosen.mkString(", "))
            self.log("Transferred Gate from", source, "to", TB.mantle)
            self.satisfy(OverlayMantleReq, "Overlay the Mantle")
            EndAction(self)

        // ====================================================================
        // SBR-3: REMOVE GATE, PLACE CHTHONIAN (§3.12.3)
        // ====================================================================
        case TBRemoveGatePlaceChthonianMainAction(self) =>
            Force(TBRemoveGatePlaceChthonianPromptAction(self, MainAction(self)))

        case TBRemoveGatePlaceChthonianPromptAction(self, then) =>
            // Gain 2 Power first (per the Spellbook Requirement)
            self.power += 2
            self.log(RemoveGatePlaceChthonianReq.text.styled(TB) + ": gained", 2.power)
            // This ability's `then` routes straight back into MainAction, not
            // EndAction/AfterAction, so the generic Behemoth 0-crossing watcher
            // (which normally clears the latch once Power > 0) never runs here.
            // Without this, a stale latch from an earlier 0-crossing (e.g. the
            // Awaken-Shudde-M'ell Power spend) silently blocked the Segment that
            // should have been placed on the VERY NEXT drop back to 0 (e.g. this
            // same banked 2 Power spent immediately via Thousand Writhing Maws).
            if (self.power > 0)
                game.tbBehemothZeroLatched = false
            // Latch so this specific 2 Power (and only this) gets one shot at
            // reaching Thousand Writhing Maws if `then` routes back into the
            // post-Action menu (see MainAction(f) if f.acted below).
            if (self.acted)
                game.tbChthonianSwapPending = true
            // TB was benched when it ran out of power; the 2 Power just gained is
            // spendable, so put TB back in the turn order (same as a High Priest
            // sacrifice). TB has no Hibernate, but guard anyway for consistency.
            if (self.hibernating.not)
                self.active = true
            Force(TBRemoveGatePlaceChthonianPickGateAction(self, then))

        case TBRemoveGatePlaceChthonianPickGateAction(self, then) =>
            val gates = self.gates
            if (gates.num == 1)
                Force(TBRemoveGatePlaceChthonianPickAreaAction(self, gates.head, then))
            else
                Ask(self).each(gates)(r => TBRemoveGatePlaceChthonianGateAction(self, r, then))

        case TBRemoveGatePlaceChthonianGateAction(self, r, then) =>
            // This click is not recorded, so always ask for the Area, even if there is only one
            Ask(self).each(self.allInPlay./(_.region).distinct)(dest => TBRemoveGatePlaceChthonianAreaAction(self, r, dest, then))

        case TBRemoveGatePlaceChthonianPickAreaAction(self, removedGate, then) =>
            val occupiedAreas = self.allInPlay./(_.region).distinct
            if (occupiedAreas.num == 1)
                Force(TBRemoveGatePlaceChthonianAreaAction(self, removedGate, occupiedAreas.head, then))
            else
                Ask(self).each(occupiedAreas)(r => TBRemoveGatePlaceChthonianAreaAction(self, removedGate, r, then))

        case TBRemoveGatePlaceChthonianAreaAction(self, removedGate, dest, then) =>
            // Remove the gate and clear onGate for the controlling cultist
            self.at(removedGate).%(_.onGate).foreach(_.onGate = false)
            self.gates = self.gates.but(removedGate)
            game.gates = game.gates.but(removedGate)
            game.tbSBR4Gates = game.tbSBR4Gates.but(removedGate)  // Clean up SBR4 flag when removing gate
            self.log("Removed Gate in", removedGate)
            // Place Chthonian
            self.place(Chthonian, dest)
            self.log("Placed", Chthonian.styled(TB), "in", dest)
            self.satisfy(RemoveGatePlaceChthonianReq, "Remove a Gate, place a Chthonian")
            self.commands = self.commands.%!(_.isInstanceOf[TBRemoveGatePlan])
            self.plans = self.plans.%!(_.isInstanceOf[TBRemoveGatePlan])
            // 2026-11-07 creator clarification: this SBR is not designed to grant
            // an extra turn immediately -- it gives back Power so TB has something
            // to spend on its NEXT turn. Previously this cleared `acted` to reopen
            // the full action menu right away, letting TB build a second Gate and
            // pick a Spellbook in the same turn it had already acted in. Leave
            // `acted` as it was so `then` routes back to the normal post-acted menu
            // (or the normal pre-acted menu, if this fired before the main Action).
            then

        // ====================================================================
        // SBR-4: GATES AT EVERY GOO AREA (§3.12.4)
        // ====================================================================
        case TBGatesAtGOOsMainAction(self) =>
            Force(TBGatesAtGOOsAction(self))

        case TBGatesAtGOOsAction(self) =>
            // Pay 8 Power
            self.power -= 8
            // Check Behemoth then continue with gate placement
            tbCheckBehemoth(TBGatesAtGOOsPlaceAction(self))

        case TBGatesAtGOOsPlaceAction(self) =>
            // Place a Gate in each Area containing a GOO Unit (any faction) without a TB Gate
            val gooAreas = game.factions./~(fx => fx.all(GOO)./(_.region)).distinct
            val ungated = gooAreas.%!(r => game.gates.has(r))
            var gatesPlaced = 0
            ungated.foreach { r =>
                game.gates :+= r
                self.gates :+= r
                game.tbSBR4Gates :+= r
                val cultistAtRegion = self.at(r).%(u => u.uclass.canControlGate(u) && !u.onGate).headOption
                cultistAtRegion.foreach(_.onGate = true)
                game.coverGate(r)
                gatesPlaced += 1
            }
            // Gain 1 Power per Gate just placed
            self.power += gatesPlaced
            self.log(GatesAtGOOsReq.text.styled(TB) + ": placed", gatesPlaced, "Gate".s(gatesPlaced), "— gained", gatesPlaced.power)
            self.satisfy(GatesAtGOOsReq, "Gates at every GOO Area")
            EndAction(self)

        // ====================================================================
        // SBR-6: 3-GLYPH alt 6-Power Action (§3.12.6)
        // ====================================================================
        case TBThreeGlyphsPayAction(self) =>
            Force(TBThreeGlyphsPayConfirmAction(self))

        case TBThreeGlyphsPayConfirmAction(self) =>
            self.power -= 6
            self.log("Paid", 6.power, "to satisfy", ShuddeMellInThreeGlyphsReq.text.styled(TB))
            self.satisfy(ShuddeMellInThreeGlyphsReq, "Shudde M'ell in three Glyph Areas (paid 6 Power)")
            // Check Behemoth
            tbCheckBehemoth(EndAction(self))

        // ====================================================================
        // AWAKEN SHUDDE M'ELL (§3.4.1)
        // ====================================================================
        case AwakenedAction(self : TB.type, ShuddeMellHead, _, _) =>
            game.tbShuddeMellEverAwakened = true
            self.satisfy(AwakenShuddeMellReq, "Awaken Shudde M'ell")
            // Check Behemoth: Power just dropped to pay 8
            tbCheckBehemoth(EndAction(self))

        // ====================================================================
        // CATCH-ALL
        // ====================================================================
        case _ => UnknownContinue
    }

    // -- HELPER: Thousand Writhing Maws eligible unit types (§1.5.1 / §3.6.3) --
    // The creator's revised wording is "up to 2-Cost", and the eligible list is
    // "every up-to-2-cost type the faction can currently access from its POOL,
    // INCLUDING a Neutral Unit it holds the loyalty card of".
    //
    // This reads the faction's actual pool contents rather than its printed
    // roster: Neutral Units bought with a loyalty card are added to the faction's
    // units at reserve when the card is taken, so they are in the pool but were
    // never on the roster. Reading the roster meant they could never be offered.
    // Same source the standard Summon menu uses (Game.scala summons).
    //
    // canBeRecruited / canBeSummoned decide whether a type is legally placeable
    // by this route at all, which is also what keeps the four special-placement
    // Neutrals out on their own terms: the Moonbeast and the Dimensional Shambler
    // set canBeSummoned false (they enter play only by their own card routes), and
    // the Servitor (handed to another faction) and the Insects/Hound (their own
    // placement rules) are 1-cost/4-cost or likewise gated, so nothing here has to
    // invent a placement rule the cards don't give.
    def tbMawsEligibleTypes(f : Faction)(implicit game : Game) : $[UnitClass] =
        f.pool.sortP./(_.uclass).distinct.%(uc =>
            uc.cost > 0 && uc.cost <= 2 && uc.utype != GOO &&
            (if (uc.utype == Cultist) uc.canBeRecruited(f) else uc.canBeSummoned(f)) &&
            f.pool(uc).num >= 2
        )

    // -- HELPER: Behemoth Segment-on-zero-Power (§3.4.3) ----------------------
    // Called after every TB Power debit. If Power == 0 and Head has ever been
    // awakened and Mantle is in play and pool has Segments, dispatch recorded action.
    def tbCheckBehemoth(then : ForcedAction)(implicit game : Game) : Continue = {
        val f = TB
        if (tbBehemothReady && game.tbBehemothZeroLatched.not)
            Force(TBBehemothSegmentAction(f, then))
        else
            Force(then)
    }

    // Behemoth precondition: Power at 0, Head has ever been awakened, Mantle in
    // play, and at least one Segment left in the pool (§3.4.3).
    def tbBehemothReady(implicit game : Game) : Boolean =
        TB.power == 0 && game.tbShuddeMellEverAwakened && game.tbMantleInPlay && TB.pool(ShuddeMellSegment).any

    // -- HELPER: generic Behemoth 0-crossing watcher (§3.4.3) ------------------
    // The guide's wording is "WHENEVER your Power reaches 0" — not "whenever you
    // use a Burrowers ability that costs Power". TB's Power can reach 0 through
    // any spend, including generic ones (declaring a battle, Move, Summon,
    // Recruit, Awaken of another GOO) that the per-handler tbCheckBehemoth calls
    // never see. Game.scala calls this from AfterAction so every route is covered.
    //
    // A latch makes this an EDGE trigger: one Segment per crossing of 0, not one
    // per action taken while already sitting at 0. It clears the moment TB has
    // Power again, so the next drop to 0 in the same Action Phase fires again.
    def tbBehemothWatch()(implicit game : Game) : Unit = {
        if (TB.power > 0) {
            game.tbBehemothZeroLatched = false
            return
        }
        if (tbBehemothReady && game.tbBehemothZeroLatched.not) {
            TB.place(ShuddeMellSegment, TB.mantle)
            TB.log(Behemoth.styled(TB) + ": Power reached 0 — placed", ShuddeMellSegment.styled(TB), "on", TB.mantle)
            game.tbBehemothZeroLatched = true
        }
    }

    // -- HELPER: Mantle adjacency edges (§2.3 / §3.2.2) -----------------------
    // For TB units only: Mantle <-> tbMantleAreas, plus (with Subterrane)
    // Mantle <-> every TB-Tentacle's Area.
    def tbMantleEdges(from : Region)(implicit game : Game) : $[Region] = {
        if (!game.tbMantleInPlay) return $
        val tentacleAreas = TB.has(Subterrane).??(TB.onMap(Tentacle)./(_.region).distinct)
        if (from == TB.mantle)
            (game.tbMantleAreas ++ tentacleAreas).distinct
        else if (game.tbMantleAreas.has(from) || tentacleAreas.has(from))
            $(TB.mantle)
        else
            $
    }

    // -- HELPER: Abyssal Cline + Subterrane 1-hop shortcut for a Shudde M'ell
    // Part (§1.8 Behemoth / §1.10 Subterrane). Abyssal Cline lets a Part move
    // to the Mantle from ANYWHERE for free; Subterrane then lets it leave the
    // Mantle into any Tentacle's Area. Chained together that is a legal 2-hop
    // path, but scoring code (and a human skimming the menu) only ever sees it
    // as two separate Move actions one turn apart. Owner request 2026-11-15:
    // surface the combined destination directly in the ordinary Move menu for
    // Shudde M'ell's Head/Segments so it can be picked (and scored) as one
    // option. Only Parts qualify (ordinary TB units don't have Abyssal Cline);
    // only once Shudde M'ell has been awakened and the Mantle is in play.
    def tbAbyssalClineSubterraneEdges(from : Region, uc : UnitClass)(implicit game : Game) : $[Region] = {
        val isPart = uc == ShuddeMellHead || uc == ShuddeMellSegment
        if (!isPart || !game.tbMantleInPlay || !game.tbShuddeMellEverAwakened || !TB.has(Subterrane) || from == TB.mantle)
            return $
        val tentacleAreas = TB.onMap(Tentacle)./(_.region).distinct
        (game.tbMantleAreas ++ tentacleAreas).but(from)
    }

    // -- HELPER: log tag for a Move/Retreat that crossed the Mantle using the
    // Subterrane-only Tentacle edge (owner request: make it visible in the log
    // when Subterrane, not the nominated tbMantleAreas, is what made the move
    // legal), or that used the combined Abyssal Cline + Subterrane shortcut
    // above (a direct 1-hop Move between two ordinary Areas). Returns "" when
    // neither was the reason this edge existed.
    def tbSubterraneTag(from : Region, to : Region, uc : UnitClass = null)(implicit game : Game) : String = {
        if (!game.tbMantleInPlay || !TB.has(Subterrane)) return ""
        val tentacleAreas = TB.onMap(Tentacle)./(_.region).distinct
        if (from != TB.mantle && to != TB.mantle && tbAbyssalClineSubterraneEdges(from, uc).has(to))
            return " (via " + AbyssalCline.styled(TB) + " + " + Subterrane.styled(TB) + ")"
        val viaSubterrane =
            (from == TB.mantle && tentacleAreas.has(to) && !game.tbMantleAreas.has(to)) ||
            (to == TB.mantle && tentacleAreas.has(from) && !game.tbMantleAreas.has(from))
        if (viaSubterrane) " (via " + Subterrane.styled(TB) + ")" else ""
    }
}
