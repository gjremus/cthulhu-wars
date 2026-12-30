package cws

import hrf.colmat._

import html._


// Neutral Monsters
case object GhastCard extends NeutralMonsterLoyaltyCard(GhastIcon, Ghast, cost = 2, quantity = 4, combat = 0)
case object GugCard extends NeutralMonsterLoyaltyCard(GugIcon, Gug, cost = 1, quantity = 2, combat = 3)
case object ShantakCard extends NeutralMonsterLoyaltyCard(ShantakIcon, Shantak, cost = 2, quantity = 2, combat = 2)
case object StarVampireCard extends NeutralMonsterLoyaltyCard(StarVampireIcon, StarVampire, cost = 2, quantity = 3, combat = 1)
case object VoonithCard extends NeutralMonsterLoyaltyCard(VoonithIcon, Voonith, cost = 3, quantity = 2, combat = 1)

// ── SOMETHING ABOUT CATS — NEUTRAL MONSTERS ──
case object AsteroidCatCard extends NeutralMonsterLoyaltyCard(AsteroidCatIcon, AsteroidCat, cost = 1, quantity = 2, combat = 1)
case object CatFromMercuryCard extends NeutralMonsterLoyaltyCard(CatFromMercuryIcon, CatFromMercury, cost = 1, quantity = 2, combat = 1)
case object CatFromVenusCard extends NeutralMonsterLoyaltyCard(CatFromVenusIcon, CatFromVenus, cost = 1, quantity = 2, combat = 1)

case object GhastIcon extends UnitClass(Ghast.name + " Icon", Token, 0)
case object GugIcon extends UnitClass(Gug.name + " Icon", Token, 0)
case object ShantakIcon extends UnitClass(Shantak.name + " Icon", Token, 0)
case object StarVampireIcon extends UnitClass(StarVampire.name + " Icon", Token, 0)
case object VoonithIcon extends UnitClass(Voonith.name + " Icon", Token, 0)

// ── SOMETHING ABOUT CATS — MONSTER ICONS ──
case object AsteroidCatIcon extends UnitClass("Asteroid Cat Icon", Token, 0)
case object CatFromMercuryIcon extends UnitClass("Cat from Mercury Icon", Token, 0)
case object CatFromVenusIcon extends UnitClass("Cat from Venus Icon", Token, 0)

trait NeutralMonster

// ── DUNWICH HORROR — THE WHATELEY CLAN ──
// Shared neutral units recruited in the Doom Phase by paying Power, and which can change
// hands. They are never offered by the ordinary recruit/summon menus (canBeRecruited /
// canBeSummoned forced false); acquisition is only through the Whateley recruit flow.
trait WhateleyClanUnit

case object LaviniaWhateley extends UnitClass("Lavinia Whateley", Cultist, 2) with WhateleyClanUnit {
    override def canBeRecruited(f : Faction)(implicit game : Game) = false
    override def canBeSummoned(f : Faction)(implicit game : Game) = false
    override def canControlGate(u : UnitFigure)(implicit game : Game) = true
}
case object WilburWhateley extends UnitClass("Wilbur Whateley", Cultist, 3) with WhateleyClanUnit {
    override def canBeRecruited(f : Faction)(implicit game : Game) = false
    override def canBeSummoned(f : Faction)(implicit game : Game) = false
    override def canControlGate(u : UnitFigure)(implicit game : Game) = true
}
case object WizardWhateley extends UnitClass("Wizard Whateley", Cultist, 2) with WhateleyClanUnit {
    override def canBeRecruited(f : Faction)(implicit game : Game) = false
    override def canBeSummoned(f : Faction)(implicit game : Game) = false
    override def canControlGate(u : UnitFigure)(implicit game : Game) = true
}
case object JuniorWhateley extends UnitClass("Junior Whateley", Terror, 4) with WhateleyClanUnit {
    override def canBeRecruited(f : Faction)(implicit game : Game) = false
    override def canBeSummoned(f : Faction)(implicit game : Game) = false
}

case object LaviniaWhateleyIcon extends UnitClass(LaviniaWhateley.name + " Icon", Token, 0)
case object WilburWhateleyIcon extends UnitClass(WilburWhateley.name + " Icon", Token, 0)
case object WizardWhateleyIcon extends UnitClass(WizardWhateley.name + " Icon", Token, 0)
case object JuniorWhateleyIcon extends UnitClass(JuniorWhateley.name + " Icon", Token, 0)

case object LaviniaWhateleyCard extends WhateleyLoyaltyCard(LaviniaWhateleyIcon, LaviniaWhateley, powerCost = 2, combat = 0)
case object WilburWhateleyCard extends WhateleyLoyaltyCard(WilburWhateleyIcon, WilburWhateley, powerCost = 3, combat = 0)
case object WizardWhateleyCard extends WhateleyLoyaltyCard(WizardWhateleyIcon, WizardWhateley, powerCost = 2, combat = 0)
case object JuniorWhateleyCard extends WhateleyLoyaltyCard(JuniorWhateleyIcon, JuniorWhateley, powerCost = 4, combat = 4)

case object Ghast extends UnitClass("Ghast", Monster, 2) with NeutralMonster { override val priority = 1001 }
case object Gug extends UnitClass("Gug", Monster, 1) with NeutralMonster {
    override def canCapture(u : UnitFigure)(implicit game : Game) = false
}
case object Shantak extends UnitClass("Shantak", Monster, 2) with NeutralMonster
case object StarVampire extends UnitClass("Star Vampire", Monster, 2) with NeutralMonster
case object Voonith extends UnitClass("Voonith", Monster, 3) with NeutralMonster
case object DimensionalShamblerCard extends NeutralMonsterLoyaltyCard(DimensionalShamblerIcon, DimensionalShamblerUnit, cost = 2, quantity = 3, combat = 2)
case object DimensionalShamblerIcon extends UnitClass(DimensionalShamblerUnit.name + " Icon", Token, 0)
case object DimensionalShamblerUnit extends UnitClass("Dimensional Shambler", Monster, 2) with NeutralMonster {
    override def canBeSummoned(f : Faction)(implicit game : Game) : Boolean = false
}
case object DimensionalShamblerHold extends UnitClass("Dimensional Shambler (Hold)", Token, 0)

case object GnorriCard extends NeutralMonsterLoyaltyCard(GnorriIcon, Gnorri, cost = 3, quantity = 3, combat = 2)
case object GnorriIcon extends UnitClass(Gnorri.name + " Icon", Token, 0)
case object Gnorri extends UnitClass("Gnorri", Monster, 3) with NeutralMonster

// ── SOMETHING ABOUT CATS — MONSTER UNIT CLASSES ──
case object AsteroidCat extends UnitClass("Asteroid Cat", Monster, 1) with NeutralMonster
case object CatFromMercury extends UnitClass("Cat from Mercury", Monster, 1) with NeutralMonster
case object CatFromVenus extends UnitClass("Cat from Venus", Monster, 1) with NeutralMonster

// ── NEW TERRORS ──
// DHOLE — Cost 4, Combat 5, Terror, Pool 1, Card Cost 2 Doom + 2 Power
// Planetary Destruction (Post-Battle): If the Dhole is Killed or Eliminated in a Battle,
// earn 2 Elder Signs. Additionally, your opponent gains your choice of 2 Doom or 2 Power.
case object DholeCard extends NeutralTerrorLoyaltyCard(DholeIcon, Dhole, cost = 2, powerCost = 2, quantity = 1, combat = 5)
case object DholeIcon extends UnitClass(Dhole.name + " Icon", Token, 0)
case object Dhole extends UnitClass("Dhole", Terror, 4) with NeutralMonster

// GREAT RACE OF YITH — Cost 4, Combat 3, Terror, Pool 1, Card Cost 2 Doom + 2 Power
// Possession (Ongoing and Gather Power Phase): If the Great Race of Yith is in an Area with
// an enemy Cultist, you may Capture that Cultist regardless of the presence of any enemy Units
// or Great Old Ones (or whether Windwalker's Ferox ability is in effect). In addition, if the
// Great Race of Yith is in play during the Gather Power Phase, earn 1 Power per Captured
// Cultist in addition to the normal reward of 1 Power per Cultist.
case object GreatRaceOfYithCard extends NeutralTerrorLoyaltyCard(GreatRaceOfYithIcon, GreatRaceOfYith, cost = 2, powerCost = 2, quantity = 1, combat = 3)
case object GreatRaceOfYithIcon extends UnitClass(GreatRaceOfYith.name + " Icon", Token, 0)
case object GreatRaceOfYith extends UnitClass("Great Race of Yith", Terror, 4) with NeutralMonster

case object QuachilUttausCard extends NeutralTerrorLoyaltyCard(QuachilUttausIcon, QuachilUttaus, cost = 2, powerCost = 2, quantity = 1, combat = 1)
case object QuachilUttausIcon extends UnitClass(QuachilUttaus.name + " Icon", Token, 0)
case object QuachilUttaus extends UnitClass("Quachil Uttaus", Terror, 4) with NeutralMonster

case object ShadowPharaohCard extends NeutralTerrorLoyaltyCard(ShadowPharaohIcon, ShadowPharaoh, cost = 2, powerCost = 2, quantity = 1, combat = 2)
case object ShadowPharaohIcon extends UnitClass(ShadowPharaoh.name + " Icon", Token, 0)
case object ShadowPharaoh extends UnitClass("The Shadow Pharaoh", Terror, 4) with NeutralMonster

case object HoundOfTindalosCard extends NeutralTerrorLoyaltyCard(HoundOfTindalosIcon, HoundOfTindalos, cost = 2, powerCost = 2, quantity = 1, combat = 4)
case object HoundOfTindalosIcon extends UnitClass(HoundOfTindalos.name + " Icon", Token, 0)
case object HoundOfTindalos extends UnitClass("Hound of Tindalos", Terror, 4) with NeutralMonster {
    override def canMove(u : UnitFigure)(implicit game : Game) = false
}

// "gate region" predicate for the Hound of Tindalos.
object HoundOfTindalosGates {
    def regions(implicit game : Game) : $[Region] = {
        val realGates = game.gates.%(_.onMap)
        val yogGates = game.factions./~(_.unitGate)./(_.region).%{ r =>
            !game.factions./~(_.allInPlay).%(_.uclass == ElderThing).exists(et => et.region == r)
        }
        // The Moon is a controlled Gate area (BB's) — a Hound may teleport to/from
        // it like any other Gate. onMap=false keeps it out of game.gates, so add it
        // explicitly when BB is in play (mirrors survivalRegions below).
        val bbMoon = game.factions.has(BB).??($(BB.moon))
        (realGates ++ yogGates.%(!realGates.has(_)) ++ bbMoon).distinct
    }
    // Survival check includes BB.moon when BB is in the game — a Hound dragged
    // to the Moon by Catnapping must not be eliminated by Angles of Time.
    def survivalRegions(implicit game : Game) : $[Region] = {
        val base = regions
        val bbMoon = game.factions.has(BB).??($(BB.moon))
        (base ++ bbMoon).distinct
    }
    def has(r : Region)(implicit game : Game) : Boolean = regions.has(r)
    def survives(r : Region)(implicit game : Game) : Boolean = survivalRegions.has(r)
}

case object BrownJenkinCard extends NeutralTerrorLoyaltyCard(BrownJenkinIcon, BrownJenkin, cost = 2, powerCost = 2, quantity = 1, combat = 0)
case object BrownJenkinIcon extends UnitClass(BrownJenkin.name + " Icon", Token, 0)
case object BrownJenkin extends UnitClass("Brown Jenkin", Terror, 2) with NeutralMonster

case object ElderShoggothCard extends NeutralTerrorLoyaltyCard(ElderShoggothIcon, ElderShoggoth, cost = 2, powerCost = 2, quantity = 1, combat = 2)
case object ElderShoggothIcon extends UnitClass(ElderShoggoth.name + " Icon", Token, 0)
case object ElderShoggoth extends UnitClass("Elder Shoggoth", Terror, 4) with NeutralMonster

// ── SOMETHING ABOUT CATS — TERROR ──
case object CatFromNeptuneCard extends NeutralTerrorLoyaltyCard(CatFromNeptuneIcon, CatFromNeptune, cost = 2, powerCost = 2, quantity = 1, combat = 1)
case object CatFromNeptuneIcon extends UnitClass("Cat from Neptune Icon", Token, 0)
case object CatFromNeptune extends UnitClass("Cat from Neptune", Terror, 1) with NeutralMonster

// ── NEW MONSTERS ──
case object MoonbeastCard extends NeutralMonsterLoyaltyCard(MoonbeastIcon, MoonbeastUnit, cost = 2, quantity = 4, combat = 0)
case object MoonbeastIcon extends UnitClass("Moonbeast Icon", Token, 0)
case object MoonbeastUnit extends UnitClass("Moonbeast", Monster, 2) with NeutralMonster {
    override def canBeSummoned(f : Faction)(implicit game : Game) : Boolean = false
}

case object AlbinoPenguinsCard extends NeutralMonsterLoyaltyCard(AlbinoPenguinsIcon, AlbinoPenguins, cost = 1, quantity = 2, combat = 0)
case object AlbinoPenguinsIcon extends UnitClass(AlbinoPenguins.name + " Icon", Token, 0)
case object AlbinoPenguins extends UnitClass("Giant Blind Albino Penguins", Monster, 1) with NeutralMonster

case object ElderThingCard extends NeutralMonsterLoyaltyCard(ElderThingIcon, ElderThing, cost = 2, quantity = 3, combat = 2)
case object ElderThingIcon extends UnitClass(ElderThing.name + " Icon", Token, 0)
case object ElderThing extends UnitClass("Elder Thing", Monster, 2) with NeutralMonster

case object LengSpiderCard extends NeutralMonsterLoyaltyCard(LengSpiderIcon, LengSpiderUnit, cost = 2, quantity = 3, combat = 1)
case object LengSpiderIcon extends UnitClass("Leng Spider Icon", Token, 0)
case object LengSpiderUnit extends UnitClass("Leng Spider", Monster, 2) with NeutralMonster

case object SatyrCard extends NeutralMonsterLoyaltyCard(SatyrIcon, Satyr, cost = 2, quantity = 3, combat = 1)
case object SatyrIcon extends UnitClass(Satyr.name + " Icon", Token, 0)
case object Satyr extends UnitClass("Satyr", Monster, 2) with NeutralMonster

case object ServitorCard extends NeutralMonsterLoyaltyCard(ServitorIcon, ServitorUnit, cost = 2, quantity = 3, combat = 0)
case object ServitorIcon extends UnitClass(ServitorUnit.name + " Icon", Token, 0)
case object ServitorUnit extends UnitClass("Servitor of the Outer Gods", Monster, 1) with NeutralMonster

case object InsectsFromShaggaiCard extends NeutralMonsterLoyaltyCard(InsectsFromShaggaiIcon, InsectsFromShaggai, cost = 2, quantity = 3, combat = 0)

// Mind Parasite Cultist — replaces Acolyte when parasitized by Insects from Shaggai
// Properties per user spec:
// - Belongs to insect owner's faction (fights on their side, movable by them)
// - Tracks original faction (for gather power/doom, capture rules)
// - Original faction can block capture (choice)
// - Original faction cannot capture them
// - Generates power/doom for ORIGINAL faction, not insect owner
// - Upon leaving an insect region, immediately replaced with normal Acolyte owned by original faction
case object MindParasiteCultist extends UnitClass("Parasitized Acolyte", Cultist, 1) {
    override def canControlGate(u : UnitFigure)(implicit game : Game) = false
    override def canMove(u : UnitFigure)(implicit game : Game) = !game.mummifiedCultists.has(u.ref)
    override def canBeMoved(u : UnitFigure)(implicit game : Game) = !game.mummifiedCultists.has(u.ref)
}
case object InsectsFromShaggaiIcon extends UnitClass("Insects Icon", Token, 0)
case object InsectsFromShaggai extends UnitClass("Insects from Shaggai", Monster, 2) with NeutralMonster


case class LoyaltyCardDoomAction(self : Faction) extends OptionFactionAction("Obtain " + "Loyalty Card".styled("nt")) with DoomQuestion with Soft with PowerNeutral
case class NeutralMonstersAction(self : Faction, lc : LoyaltyCard) extends BaseFactionAction(g => "", {
    val qm = Overlays.imageSource("question-mark")
    val p = s""""${lc.name.replace('\\'.toString, '\\'.toString + '\\'.toString)}"""".replace('"'.toString, "&quot;")
    "<div class=sbdiv>" +
        lc.short +
        s"""<img class=explain src="${qm}" onclick="event.stopPropagation(); onExternalClick(${p})" onpointerover="onExternalOver(${p})" onpointerout="onExternalOut(${p})" />""" +
    "</div>"
}) with PowerNeutral
// Dunwich: Lavinia Whateley "Mother of Monsters" (Doom Phase only). A separate Doom menu item for
// the faction controlling Lavinia: inside it, Monster/Terror Loyalty Cards and Whateley Clan members
// cost half their Doom AND Power (rounded up). For that faction it replaces the regular "Obtain
// Loyalty Card" / "Recruit Whateley Clan" items; the once-per-Doom-Phase limits still apply.
// New record types (MotherOfMonstersCardAction), so older games replay unchanged.
case class MotherOfMonstersMainAction(self : Faction) extends OptionFactionAction("Mother of Monsters".styled("nt")) with DoomQuestion with Soft with PowerNeutral
case class MotherOfMonstersCardAction(self : Faction, lc : LoyaltyCard) extends BaseFactionAction(g => "", implicit g => {
    val qm = Overlays.imageSource("question-mark")
    val p = s""""${lc.name.replace('\\'.toString, '\\'.toString + '\\'.toString)}"""".replace('"'.toString, "&quot;")
    val (d, pw) = g.motherOfMonstersCost(self, lc)
    "<div class=sbdiv>" +
        lc.short + " for " + $((d > 0).??(d.doom), (pw > 0).??(pw.power)).but("").mkString(" + ") +
        s"""<img class=explain src="${qm}" onclick="event.stopPropagation(); onExternalClick(${p})" onpointerover="onExternalOver(${p})" onpointerout="onExternalOut(${p})" />""" +
    "</div>"
}) with PowerNeutral
case class LoyaltyCardSummonAction(self : Faction, uc : UnitClass, r : Region) extends BaseFactionAction(g => "" + self + " places " + uc.styled(self) + " in", implicit g => r + self.iced(r))

case class FreeSummonAction(self : Faction, uc : UnitClass, r : Region, l : $[Region]) extends BaseFactionAction(g => "" + self + " summons " + uc.styled(self) + " for free in", implicit g => r + self.iced(r))

// Servitor of the Outer Gods: choose faction to give the loyalty card to
case class ServitorAssignFactionAction(self : Faction, target : Faction) extends BaseFactionAction(implicit g => "Servitor of the Outer Gods".styled("nt") + " — assign to faction", implicit g => target.full) {
    override def question(implicit game : Game) = self.full + " — " + "Servitor of the Outer Gods".styled("nt") + " — choose faction to receive card"
}
// Servitor of the Outer Gods: place servitor at gate (tracks original purchaser for DoomAction return)
case class ServitorPlaceAction(self : Faction, target : Faction, r : Region) extends BaseFactionAction(implicit g => target.full + " places " + ServitorUnit.styled(target) + " in", implicit g => r + target.iced(r))

// ── DUNWICH HORROR — WHATELEY CLAN RECRUIT (Doom Phase) ──
// A separate Doom-Phase group (beside the neutral-loyalty-card hire): each faction may
// recruit one Whateley per Doom Phase by paying its Power cost. A Whateley already owned
// by another faction can be taken away — the Loyalty Card (and anything banked on it,
// e.g. Wilbur's Gates, Junior's tokens) moves to the new owner while the miniature stays
// exactly where it is on the Map. WhateleyRecruitMainAction is Soft (a sub-menu); the
// leaf WhateleyRecruitAction / WhateleyPlaceAction are Hard (they mutate ownership/board).
case class WhateleyRecruitMainAction(self : Faction) extends OptionFactionAction(implicit g => "Recruit " + "Whateley Clan".styled("nt")) with DoomQuestion with Soft with PowerNeutral
// Same button format as the Loyalty Card (Terror/Monster) menu: empty question so no redundant
// per-button subtitle, and a "?" icon that opens the Whateley's loyalty-card overlay.
case class WhateleyRecruitAction(self : Faction, card : WhateleyLoyaltyCard) extends BaseFactionAction(g => "", implicit g => {
    val qm = Overlays.imageSource("question-mark")
    val p = s""""${card.name.replace('\\'.toString, '\\'.toString + '\\'.toString)}"""".replace('"'.toString, "&quot;")
    "<div class=sbdiv>" +
        g.whateleyRecruitLabel(self, card) +
        s"""<img class=explain src="${qm}" onclick="event.stopPropagation(); onExternalClick(${p})" onpointerover="onExternalOver(${p})" onpointerout="onExternalOut(${p})" />""" +
    "</div>"
})
case class WhateleyPlaceAction(self : Faction, card : WhateleyLoyaltyCard, r : Region) extends BaseFactionAction(implicit g => card.unit.styled(self) + " placed in", implicit g => r + self.iced(r))

// Dunwich: Wilbur Whateley "Open the Way" — a cost-0 Action. Spend a Gate banked on Wilbur's
// card to place a Gate in any gate-less Area (normal gate rules). Main is Soft (a sub-menu);
// the leaf place action is Hard (it mutates the board and ends the acting faction's action).
case class WilburOpenTheWayMainAction(self : Faction) extends OptionFactionAction(implicit g => "Open the Way".styled("nt") + " (" + g.wilburStoredGates.toString + " stored)") with MainQuestion with Soft with PowerNeutral
case class WilburOpenTheWayAction(self : Faction, r : Region) extends BaseFactionAction(implicit g => "Open the Way".styled("nt") + ": place a Gate in", implicit g => r + self.iced(r))

// Dunwich: Junior Whateley "Transmogrification" — a cost-0 Action. Roll a d6; on a roll <=
// the number of banked tokens, trade Junior for any Great Old One not on the map (ignoring all
// Awakening requirements and cost). One token is always discarded. The roll is recorded through
// RollD6 -> JuniorTransmogRollAction so an undo cannot re-roll for a better result.
case class JuniorTransmogrifyMainAction(self : Faction) extends OptionFactionAction(implicit g => "Transmogrification".styled("nt") + " (" + g.juniorTokens.toString + " token" + (g.juniorTokens == 1).?("").|("s") + ")") with MainQuestion with Soft with PowerNeutral
case class JuniorTransmogRollAction(self : Faction, r : Region, roll : Int) extends ForcedAction
// Empty question: the GOO name goes ON the button (the group header already says what this is).
// Previously the name was the per-button subtitle and the button itself was blank for own GOOs.
case class JuniorTransmogPickAction(self : Faction, r : Region, goo : UnitClass, owner : Faction) extends BaseFactionAction(g => "", implicit g => goo.styled(owner) + (owner != self).??(" (stays under " + owner.full + " control)"))

case class ShantakCarryCultistAction(self : Faction, o : Region, ur : UnitRef, r : Region) extends ForcedAction
// Chronophage teleport: `then` is the calling power's own continuation (the move
// phase's MoveContinueAction for ordinary moves, or the power's terminus otherwise).
case class CronophageTeleportAction(self : Faction, houndRef : UnitRef, dest : Region, then : ForcedAction) extends ForcedAction
// Chronophage entry point for powers that relocate units WITHOUT routing through the
// normal Move Action terminus (which already fires the Hound via MovedAction). Offers
// the owning faction a free Hound teleport, then continues to `then` (the calling
// power's own continuation). `self` is the OWNER of the moved unit — for own-unit
// powers that is the acting faction; for forced-move powers it is the unit's owner.
// A base-game fallback (Game.scala) returns `then` when no neutral monsters are in play.
case class CronophageAfterMoveAction(self : Faction, then : ForcedAction) extends ForcedAction

// Brown Jenkin Familiar: forced gate choice for respawn (not an Action, not optional)
case class BrownJenkinFamiliarCheckAction(self : Faction, then : ForcedAction) extends ForcedAction
case class BrownJenkinFamiliarPlaceAction(self : Faction, r : Region, then : ForcedAction) extends BaseFactionAction(implicit g => "Familiar".styled("nt"), implicit g => "Place " + BrownJenkin.styled(self) + " at " + r)

// Moonbeast: custom summon onto enemy spellbook
case class MoonbeastSummonMainAction(self : Faction) extends OptionFactionAction(implicit g => "Summon " + "Moonbeast".styled("nt") + " onto enemy Spellbook " + "(" + "2 Power".styled("power") + ")") with MainQuestion with Soft
// Moonbeast: initial placement on acquisition (no Power cost, flows to DoomAction)
case class MoonbeastInitialPlaceAction(self : Faction, target : Faction, sb : Spellbook) extends BaseFactionAction(implicit g => "Moonbeast".styled("nt") + " — block " + sb.styled(target) + " on " + target.full, implicit g => sb.styled(target) + " (" + target.short + ")") {
    override def question(implicit game : Game) = self.full + " — " + "Moonbeast".styled("nt") + " — place on Spellbook"
}
// Moonbeast: premature return — victim spends 1 Doom (available any time, like Elder Signs)
// RECORDED (not Soft): the victim's click must persist to the server so every client — and a
// refresh — sees it. A Soft entry only mutated the clicker's local state, so the beast owner was
// never prompted and a refresh popped the beast back onto the Spellbook.
// OutOfTurn (mirrors RevealESAction): a RECORDED action taken out of turn that must hand control
// back to the interrupted menu afterwards. Without OutOfTurn, this recorded click overwrites the
// engine's saved "return-here" menu (Game.performContinue line ~2383), so the later OutOfTurnReturn
// re-reads the placement menu and re-prompts endlessly (game "Pain for Oblivion": 7 duplicate
// MoonbeastReturnPlaceAction entries). OutOfTurn stops the clobber; the trait does NOT change
// recording or serialization, so existing recorded games replay identically.
case class MoonbeastPrematureReturnAction(self : Faction) extends BaseFactionAction("Moonbeast".styled("nt"), "Remove " + "Moonbeast".styled("nt") + " from Spellbook " + "(" + 1.doom + ")") with OutOfTurn
// Unified Moonbeast return flow — used by premature return, the Doom Phase, and Recriminations.
// Both actions are RECORDED (not Soft) so the beast owner's placement choice persists and survives
// a refresh. The loop carries only a flat list of UnitRefs (fully serializable — no nested tuples);
// target / spellbook / owner are re-derived from live state each step, and the once-per-game
// Spellbook lock is cleared as each beast is removed.
case class MoonbeastReturnLoopAction(refs : $[UnitRef], then : Action) extends ForcedAction
// OutOfTurn (mirrors RevealESAction): the beast owner's placement is a RECORDED click that, in the
// premature-return path, is the LAST recorded action before OutOfTurnReturn. Untagged, it overwrites
// the saved "return-here" menu, so OutOfTurnReturn re-reads THIS placement menu and re-prompts (the
// 7-duplicate bug). OutOfTurn stops the clobber. Shared with the Doom-phase path, where it is
// harmless: that path ends in DoomPhaseAction, a concrete recorded action that resets the saved menu
// itself. The trait does NOT change recording/serialization, so existing games replay identically.
case class MoonbeastReturnPlaceAction(self : Faction, mbRef : UnitRef, r : Region, then : Action) extends BaseFactionAction(implicit g => "Moonbeast".styled("nt") + " return", implicit g => "Place at " + r) with OutOfTurn
case class MoonbeastChooseFactionAction(self : Faction, target : Faction) extends BaseFactionAction(implicit g => "Moonbeast".styled("nt") + " — choose enemy", target.full) {
    override def question(implicit game : Game) = self.full + " — " + "Moonbeast".styled("nt") + " — choose enemy Faction"
}
case class MoonbeastChooseSpellbookAction(self : Faction, target : Faction, sb : Spellbook) extends BaseFactionAction(implicit g => "Moonbeast".styled("nt") + " — block Spellbook", implicit g => sb.styled(target) + " (" + target.short + ")") {
    override def question(implicit game : Game) = self.full + " — " + "Moonbeast".styled("nt") + " — choose Spellbook on " + target.full
}

// Asteroid Cat: Abandoned to Lusts (cost 0 action to place cat on enemy unfulfilled requirement slot)
case class AsteroidCatAbandonedMainAction(self : Faction) extends OptionFactionAction(implicit g => "Abandoned to Lusts".styled("nt") + " — " + AsteroidCat.styled(self)) with MainQuestion with Soft with PowerNeutral
case class AsteroidCatChooseFactionAction(self : Faction, target : Faction) extends BaseFactionAction(implicit g => "Abandoned to Lusts".styled("nt") + " — " + target.full, target.full) {
    override def question(implicit game : Game) = self.full + " — " + "Abandoned to Lusts".styled("nt") + " — Place cat on " + target.full + "'s spellbook slot"
}
// cat is a UnitRef (NOT UnitFigure): UnitFigure has no serializer, so it was saved as the bare
// word "UnitFigure" and replayed as null -> crash. Old saved moves still carry null; see handler.
case class AsteroidCatChooseRequirementAction(self : Faction, target : Faction, req : Requirement, cat : UnitRef) extends BaseFactionAction(implicit g => "Place cat on " + target.short + "'s spellbook slot", implicit g => "<span class='" + target.style + "'>" + req.text + "</span>") {
    override def question(implicit game : Game) = self.full + " — " + "Abandoned to Lusts".styled("nt") + " — " + target.full
}
// Asteroid Cat: return flow when enemy fulfills the blocked requirement
case class AsteroidCatReturnChooseRegionAction(self : Faction, catRef : UnitRef, target : Faction, req : Requirement, next : ForcedAction) extends BaseFactionAction(implicit g => "Return " + AsteroidCat.styled(self) + " to map", implicit g => "Choose region") {
    override def question(implicit game : Game) = self.full + " — Return " + AsteroidCat.styled(self) + " to controlled gate"
}
case class AsteroidCatReturnPlaceAction(self : Faction, catRef : UnitRef, r : Region, target : Faction, req : Requirement, next : ForcedAction) extends BaseFactionAction(implicit g => "Place " + AsteroidCat.styled(self), r)
// Asteroid Cat: owner picks which spellbook the target gets for the fulfilled requirement
case class AsteroidCatOwnerPicksSpellbookAction(self : Faction, target : Faction, req : Requirement, chosen : Spellbook, next : ForcedAction) extends BaseFactionAction(implicit g => "Abandoned to Lusts".styled("nt") + " — choose " + target.short + "'s Spellbook", implicit g => chosen.styled(target))

object NeutralMonstersExpansion extends Expansion {
    // Asteroid Cat (Abandoned to Lusts): the on-map cat used against `target` — one that shares an
    // Area with a target Unit (per the card), falling back to any free on-map cat.
    def asteroidCatFor(self : Faction, target : Faction)(implicit game : Game) : Option[UnitFigure] = {
        val free = self.all(AsteroidCat).%(c => !game.asteroidCatOnSpellbook.contains(c.ref))
        free.%(c => target.at(c.region).any).headOption.orElse(free.headOption)
    }

    // Shared post-payment placement for a hired Monster/Terror Loyalty Card — used by the normal
    // hire (NeutralMonstersAction) and Lavinia's halved-cost hire (MotherOfMonstersCardAction).
    def placeHiredCard(self : Faction, lc : LoyaltyCard)(implicit game : Game) : Continue = {
        if (lc.unit == DimensionalShamblerUnit) {
            lc.quantity.times(DimensionalShamblerUnit).foreach { u =>
                self.units :+= new UnitFigure(self, u, self.units.%(_.uclass == u).num + 1, self.reserve)
            }
            self.pool(DimensionalShamblerUnit).head.region = ShamblerHold(self)
            self.log(DimensionalShamblerUnit.styled(self), "placed on Faction Card")
            ShamblerDeployCommandsAction(self, CheckSpellbooksAction(DoomAction(self)))
        } else if (lc.unit == MoonbeastUnit) {
            // Moonbeast: on acquisition, place first Moonbeast onto enemy spellbook/requirement slot
            // Card: "When a Moonbeast is Summoned, place it on a Spellbook on an enemy's Faction Card"
            lc.quantity.times(lc.unit).foreach { u =>
                self.units :+= new UnitFigure(self, u, self.units.%(_.uclass == u).num + 1, self.reserve)
            }
            // Build list of available spellbook slots across all enemies
            // Rule: target EARNED spellbooks first. Only if no enemy has any earned spellbooks,
            // then target unfulfilled requirement slots (SBRs).
            val blockedSBs = game.moonbeastOnSpellbook.values./(t => t._2).toSet
            val earnedSlots = self.enemies./~{ target =>
                target.spellbooks.%(sb => !blockedSBs.contains(sb))./(sb => (target, sb))
            }
            val allSlots = if (earnedSlots.any) earnedSlots else {
                // Fallback: unfulfilled requirement slots
                self.enemies./~{ target =>
                    target.library.%(sb => !target.spellbooks.has(sb) && !blockedSBs.contains(sb))./(sb => (target, sb))
                }
            }
            if (allSlots.any)
                Ask(self).each(allSlots)((target, sb) => MoonbeastInitialPlaceAction(self, target, sb))
            else {
                self.log("no enemy Spellbooks or slots available for", MoonbeastUnit.styled(self))
                CheckSpellbooksAction(DoomAction(self))
            }
        } else if (lc.unit == ServitorUnit) {
            // Servitor of the Outer Gods: upon taking loyalty card, immediately prompt
            // player to choose which faction receives the card. Cancel returns to card selection.
            Ask(self).each(self.enemies)(f => ServitorAssignFactionAction(self, f)).cancel
        } else if (lc.unit == InsectsFromShaggai) {
            // Insects from Shaggai: place in any Area
            lc.quantity.times(lc.unit).foreach { u =>
                self.units :+= new UnitFigure(self, u, self.units.%(_.uclass == u).num + 1, self.reserve)
            }
            Ask(self).each(areas ++ game.factions.has(BB).??($(BB.moon)))(r => LoyaltyCardSummonAction(self, lc.unit, r))
        } else if (lc.unit == HoundOfTindalos) {
            // Hound of Tindalos: place at ANY Gate (not just owner's Controlled Gate)
            lc.quantity.times(lc.unit).foreach { u =>
                self.units :+= new UnitFigure(self, u, self.units.%(_.uclass == u).num + 1, self.reserve)
            }
            // Place at ANY Gate area, including the Moon (a controlled Gate) — use
            // the same Gate-area predicate the Cronophage teleport uses.
            val houndGates = HoundOfTindalosGates.regions
            if (houndGates.any)
                Ask(self).each(houndGates)(r => LoyaltyCardSummonAction(self, lc.unit, r))
            else {
                self.log("had nowhere to place", lc.unit.styled(self))
                CheckSpellbooksAction(DoomAction(self))
            }
        } else {
            lc.quantity.times(lc.unit).foreach { u =>
                self.units :+= new UnitFigure(self, u, self.units.%(_.uclass == u).num + 1, self.reserve)
            }
            if (self.neutralPlacementGates.any)
                Ask(self).each(self.neutralPlacementGates)(r => LoyaltyCardSummonAction(self, lc.unit, r))
            else {
                self.log("had nowhere to place", lc.unit.styled(self))
                CheckSpellbooksAction(DoomAction(self))
            }
        }
    }

    def perform(action : Action, soft : VoidGuard)(implicit game : Game) = action @@ {
        case LoyaltyCardDoomAction(self) =>
            val monsterCards = game.loyaltyCards.of[NeutralMonsterLoyaltyCard].%(_.doom <= self.doom).%(_.power <= self.power).sortBy(_.name)
            val terrorCards = game.loyaltyCards.of[NeutralTerrorLoyaltyCard].%(_.doom <= self.doom).%(_.power <= self.power).sortBy(_.name)

            var ask = Ask(self).group("Obtain " + "Loyalty Card".styled("nt"))
            if (monsterCards.any) {
                ask = ask.group("Monsters".styled("nt") + " — " + "2 Doom".styled("doom"))
                ask = ask.each(monsterCards)(c => NeutralMonstersAction(self, c))
            }
            if (terrorCards.any) {
                ask = ask.group("Terrors".styled("nt") + " — " + "2 Doom".styled("doom") + " + " + "2 Power".styled("power"))
                ask = ask.each(terrorCards)(c => NeutralMonstersAction(self, c))
            }
            ask.cancel

        case NeutralMonstersAction(self, lc) =>
            self.loyaltyCards :+= lc
            game.loyaltyCards :-= lc

            self.hired = true

            // Shadow Pharaoh CC special: 0 Doom + 2 Power, others gain 1 ES
            if (lc.unit == ShadowPharaoh && self == CC) {
                self.payPower(lc.power, "on hire")
                self.log("obtained the", lc.short, "Loyalty Card".styled("nt"), "for", lc.power.power, "(CC special)")
                factions.but(self).foreach { f =>
                    f.takeES(1)
                    f.log("gained", 1.es, "from", ShadowPharaoh.styled(self), "acquisition")
                }
            } else {
                self.doom -= lc.doom
                self.payPower(lc.power, "on hire")
                self.log("obtained the", lc.short, "Loyalty Card".styled("nt"), "for", $((lc.doom > 0).??(lc.doom.doom), (lc.power > 0).??(lc.power.power)).but("").mkString(" and "))
            }

            placeHiredCard(self, lc)

        // ── DUNWICH LAVINIA "MOTHER OF MONSTERS" ──
        case MotherOfMonstersMainAction(self) =>
            val cards = self.hired.not.??(game.motherOfMonstersCards(self))
            val whateleys = game.whateleyCardsAvailable(self).%(c => self.power >= game.laviniaCost(self, c.cost, true)).sortBy(_.unit.name)

            var ask = Ask(self).group("Mother of Monsters".styled("nt") + " — half cost")
            val monsters = cards.of[NeutralMonsterLoyaltyCard]
            val terrors = cards.of[NeutralTerrorLoyaltyCard]
            if (monsters.any) {
                ask = ask.group("Monsters".styled("nt"))
                ask = ask.each(monsters)(c => MotherOfMonstersCardAction(self, c))
            }
            if (terrors.any) {
                ask = ask.group("Terrors".styled("nt"))
                ask = ask.each(terrors)(c => MotherOfMonstersCardAction(self, c))
            }
            if (whateleys.any) {
                ask = ask.group("Whateley Clan".styled("nt"))
                ask = ask.each(whateleys)(c => WhateleyRecruitAction(self, c))
            }
            ask.cancel

        case MotherOfMonstersCardAction(self, lc) =>
            val (d, pw) = game.motherOfMonstersCost(self, lc)
            self.loyaltyCards :+= lc
            game.loyaltyCards :-= lc
            self.hired = true

            self.doom -= d
            self.payPower(pw, "on Mother of Monsters")
            self.log("used", "Mother of Monsters".styled("nt") + ": obtained the", lc.short, "Loyalty Card".styled("nt"), "for", $((d > 0).??(d.doom), (pw > 0).??(pw.power)).but("").mkString(" and "), "(half cost)")

            // Shadow Pharaoh CC special still hands the others 1 Elder Sign each.
            if (lc.unit == ShadowPharaoh && self == CC)
                factions.but(self).foreach { f =>
                    f.takeES(1)
                    f.log("gained", 1.es, "from", ShadowPharaoh.styled(self), "acquisition")
                }

            placeHiredCard(self, lc)

        // ── DUNWICH WHATELEY CLAN RECRUIT ──
        case WhateleyRecruitMainAction(self) =>
            val avail = game.whateleyCardsAvailable(self)
                .%(c => self.power >= game.laviniaCost(self, c.cost, true))
                // Don't show cards where the unit is already on the map under our control
                .%(c => self.units.find(u => u.uclass == c.unit && u.region.inPlay).none)
                .sortBy(_.unit.name)
            Ask(self).group("Recruit " + "Whateley Clan".styled("nt"))
                .list(avail./(c => WhateleyRecruitAction(self, c)))
                .cancel

        case WhateleyRecruitAction(self, card) =>
            val cost = game.laviniaCost(self, card.cost, true)
            val prior = factions.find(_.loyaltyCards.has(card))

            self.payPower(cost, "on Whateley recruit")
            factions.foreach(o => o.loyaltyCards :-= card)   // take from any prior owner
            game.loyaltyCards :-= card                        // or from the unclaimed pool
            self.loyaltyCards :+= card                        // card (+ banked tokens/gates) moves

            // Track card as stolen this Doom Phase if taken from another faction (not from pool)
            if (prior.isDefined) {
                game.whateleyCardsTheftThisDoom += card
            }

            prior match {
                case Some(o) => self.log("recruited", card.short, "for", cost.power, "(taken from", o.full + ")")
                case None    => self.log("recruited", card.short, "for", cost.power)
            }

            // If the miniature was killed/removed since the card was last held, its figure sits
            // off-map in the old holder's reserve rather than truly gone. The card has already
            // moved above, so that leftover figure no longer belongs to anyone — drop it now,
            // or the "no in-play figure found" case below would mint a brand new one, leaving
            // two miniatures of the same Clan member on the board under different factions.
            factions.foreach(o => o.units = o.units.%!(u => u.uclass == card.unit && !u.region.inPlay))

            // If the miniature is already on the Map, it stays put — only control changes,
            // so reparent the existing figure to the new owner. Otherwise place it fresh.
            val existing = prior./~(_.units.find(u => u.uclass == card.unit && u.region.inPlay))
            existing match {
                case Some(u) =>
                    val r = u.region
                    u.faction.units :-= u
                    self.units :+= new UnitFigure(self, card.unit, self.units.%(_.uclass == card.unit).num + 1, r)
                    self.log(card.unit.styled(self), "changed control in", r)
                    CheckSpellbooksAction(DoomAction(self))
                case None =>
                    self.units :+= new UnitFigure(self, card.unit, self.units.%(_.uclass == card.unit).num + 1, self.reserve)
                    Ask(self).group("Place " + card.unit.styled(self))
                        .each(areas ++ game.factions.has(BB).??($(BB.moon)))(r => WhateleyPlaceAction(self, card, r))
            }

        case WhateleyPlaceAction(self, card, r) =>
            self.place(card.unit, r)
            self.log("placed", card.unit.styled(self), "in", r)
            CheckSpellbooksAction(DoomAction(self))

        // Dunwich: Wilbur "Open the Way" — pick a gate-less Area, then place a banked Gate.
        case WilburOpenTheWayMainAction(self) =>
            val legal = areas.nex.%!(game.gates.has)
            Ask(self).group("Open the Way".styled("nt") + " — place a Gate")
                .each(legal)(r => WilburOpenTheWayAction(self, r))
                .cancel

        case WilburOpenTheWayAction(self, r) =>
            game.wilburStoredGates -= 1
            game.gates :+= r
            self.log("used", "Open the Way".styled("nt") + ": placed a Gate in", r, "(" + game.wilburStoredGates.toString + " stored)")
            game.coverGate(r)
            EndAction(self)

        // Dunwich: Junior "Transmogrification" — roll immediately through the recorded RollD6.
        case JuniorTransmogrifyMainAction(self) =>
            val junior = self.units.find(u => u.uclass == JuniorWhateley && u.region.inPlay).get
            RollD6(_ => "Transmogrification".styled("nt") + " — roll a die (" + game.juniorTokens.toString + " token" + (game.juniorTokens == 1).?("").|("s") + " banked)", roll => JuniorTransmogRollAction(self, junior.region, roll))

        case JuniorTransmogRollAction(self, r, roll) =>
            val tokens = game.juniorTokens
            val success = roll <= tokens
            game.juniorTokens -= 1   // one token is always discarded, win or lose
            self.log("used", "Transmogrification".styled("nt") + ": rolled", ("[" + roll.toString + "]"), "vs", tokens.toString, "token" + (tokens == 1).?("").|("s") + " —", success.?("success".styled("power")).|("failure".styled("kill")))
            if (success) {
                // Eliminate Junior back to his owner's Pool; the chosen GOO takes his place.
                self.units.find(u => u.uclass == JuniorWhateley && u.region == r).foreach { j =>
                    j.region = self.reserve
                    j.state = $
                }
                Ask(self).group("Transmogrification".styled("nt") + " — choose a Great Old One")
                    .list(game.transmogGreatOldOnes(self)./{ case (goo, owner) => JuniorTransmogPickAction(self, r, goo, owner) })
                    .cancel
            }
            else
                EndAction(self)

        case JuniorTransmogPickAction(self, r, goo, owner) =>
            // Ignore all awakening requirements and cost: drop the figure straight into Junior's
            // old region under its home faction (a rival keeps control of its own Great Old One).
            if (owner.pool(goo).any)
                owner.place(goo, r)
            else
                owner.units :+= new UnitFigure(owner, goo, owner.units.%(_.uclass == goo).num + 1, r)
            if (owner == self)
                self.log("transmogrified", JuniorWhateley.styled(self), "into", goo.styled(owner), "in", r)
            else
                self.log("transmogrified", JuniorWhateley.styled(self), "into", goo.styled(owner), "in", r, "(under", owner.full + "'s control)")
            EndAction(self)

        case LoyaltyCardSummonAction(self, uc, r) =>
            self.place(uc, r)
            self.log("placed", uc.styled(self), "in", r)

            // Mind Parasite: check for conversions after placing insect
            if (uc == InsectsFromShaggai)
                MindParasite.checkConversions()

            // Satyr Fecund: place 1 Acolyte from Pool with every Satyr placed (LC path here;
            // SummonedAction handler below covers subsequent regular-summon placements).
            if (uc == Satyr && self.loyaltyCards.has(SatyrCard) && self.pool(self.acolyteClass).any) {
                self.place(self.acolyteClass, r)
                self.log("Fecund".styled("nt") + ": placed", self.acolyteClass.styled(self), "in", r, "with", Satyr.styled(self))
            }

            if (uc == Ghast && self.pool(Ghast).any)
                Ask(self).each(self.neutralPlacementGates)(r => LoyaltyCardSummonAction(self, uc, r))
            else
                CheckSpellbooksAction(DoomAction(self))

        // GHAST
        case SummonedAction(self, uc, r, l) if uc == Ghast && self.pool(Ghast).any =>
            Ask(self).each(self.summonRegions)(r => FreeSummonAction(self, uc, r, l))

        case FreeSummonAction(self, uc, r, l) =>
            if (l.has(r).not)
                self.payTax(r)

            self.place(uc, r)
            self.log("Frenzy".styled("nt") + ": summoned", uc.styled(self), "in", r, "for free")

            SummonedAction(self, uc, r, l :+ r)

        // BROWN JENKIN FAMILIAR: gate choice for respawn
        // Case 1: unlimited action on owner's turn (offered in action menu via bjFamiliar())
        // Case 2: post-battle forced respawn (BrownJenkinFamiliarCheckAction)
        case BrownJenkinFamiliarCheckAction(self, then) =>
            if (self.loyaltyCards.has(BrownJenkinCard) && self.allInPlay.%(_.uclass == BrownJenkin).none && self.pool(BrownJenkin).any && self.power >= 2 && self.neutralPlacementGates.any) {
                Ask(self).each(self.neutralPlacementGates)(r => BrownJenkinFamiliarPlaceAction(self, r, then))
            } else {
                Force(then)
            }

        case BrownJenkinFamiliarPlaceAction(self, r, then) =>
            self.payPower(2, "on Familiar")
            self.place(BrownJenkin, r)
            self.log("Familiar".styled("nt") + ":", BrownJenkin.styled(self), "returned to", r, "for", 2.power)
            Force(then)

        // SATYR FECUND: moved to Game.scala SummonedAction handler to run before
        // BG Fertility's unlimited-action return (which would skip this handler)

        // HOUND OF TINDALOS CRONOPHAGE: when owner moves another unit, offer free Hound teleport
        // Card: "teleports directly from an Area with a Gate to another Area with a Gate"
        // Hound must be in a Gate area to teleport; can go to any other Gate area (no ownership required)
        // Exclude Shantak (has own MovedAction handler below) to avoid blocking carry-cultist
        case MovedAction(self, u, o, r) if u.uclass != HoundOfTindalos && u.uclass != Shantak && self.loyaltyCards.has(HoundOfTindalosCard) && self.allInPlay.%(_.uclass == HoundOfTindalos).any =>
            // Ordinary Move Action terminus. Delegate to the shared offer, continuing
            // to the move phase (MoveContinueAction) as before.
            Force(CronophageAfterMoveAction(self, MoveContinueAction(self, true)))

        // Shared Chronophage offer for powers that relocate units directly. Offers the
        // owning faction a free Hound teleport (Gate→Gate) then continues to `then`.
        // No-op (returns `then`) unless `self` owns the Hound card and a Hound is in a
        // Gate area with at least one other Gate to jump to.
        case CronophageAfterMoveAction(self, then) =>
            if (self.loyaltyCards.has(HoundOfTindalosCard) && self.allInPlay.%(_.uclass == HoundOfTindalos).any) {
                val hound = self.allInPlay.%(_.uclass == HoundOfTindalos).head
                if (HoundOfTindalosGates.has(hound.region)) {
                    val gates = HoundOfTindalosGates.regions.%(g => g != hound.region)
                    if (gates.any)
                        Ask(self)
                            .each(gates)(g => CronophageTeleportAction(self, hound.ref, g, then).as("Teleport to", g)("Cronophage".styled("nt") + " — teleport " + HoundOfTindalos.styled(self)))
                            .skip(then)
                    else
                        Force(then)
                } else
                    Force(then)
            } else
                Force(then)

        // SHANTAK
        case MovedAction(self, u, o, r) if u.uclass == Shantak =>
            Ask(self)
                .each(self.at(o).not(Moved).cultists.sortA)(u => {
                    val onGateStr = if (u.onGate) " (on gate)" else ""
                    ShantakCarryCultistAction(self, o, u, r).as(u.uclass.styled(u.faction) + onGateStr, "from", o)(Shantak, "carries", "Cultist".styled(self), "to", r)
                })
                .skip(MoveContinueAction(self, true))

        case ShantakCarryCultistAction(self, o, u, r) =>
            u.region = r
            // HB Fix 112b (2026-07-11): clear stale onGate when Shantak carries cultist
            u.onGate = false

            u.add(Moved)
            u.add(MovedForFree)

            log(Shantak.styled(self), "Riding the Shantak".styled("nt") + ": carried", u, "to", r)

            val dcProselytize = game.factions.has(DC) && DC.can(Proselytize) && (
                (self == DC && u.uclass == Acolyte) ||
                (u.uclass == MindParasiteCultist && game.mindParasiteOriginalFaction.get(u).has(DC))
            )
            if (dcProselytize)
                Force(DCProselytizeCheckAction(o, r, MoveContinueAction(self, true)))
            else
                MoveContinueAction(self, true)

        // DIMENSIONAL SHAMBLER - dedicated summon to faction card
        case ShamblerSummonMainAction(self) =>
            Ask(self).add(ShamblerSummonAction(self)).cancel

        case ShamblerSummonAction(self) =>
            self.payPower(self.summonCost(DimensionalShamblerUnit, self.reserve), "on summon")
            self.pool(DimensionalShamblerUnit).head.region = ShamblerHold(self)
            self.log("summoned", DimensionalShamblerUnit.styled(self), "to Faction Card")
            // BG Fertility Cult: a neutral Monster summon is an Unlimited Action too
            if (self == BG && self.has(Fertility)) {
                if (self.oncePerRound.has(Fertility).not)
                    self.oncePerRound :+= Fertility
                game.mindParasiteCaptureRejected = $
                game.elderThingBlockGuard = $
                AfterAction(self)
            }
            else
                EndAction(self)

        // DIMENSIONAL SHAMBLER - deploy from faction card
        case ShamblerDeployCommandsAction(f, then) =>
            f.plans ++= $(
                ShamblerPrompt,
                ShamblerSkip,
                ShamblerThreatOfCapture,
                ShamblerThreatOfAttackOnGate,
                ShamblerThreatOfAttackOnGOO,
                ShamblerThreatOfLosingBattle,
                ShamblerOpportunityEndOfPhase,
            ) ++
            f.enemies.has(OW).$(ShamblerThreatOfBeyondOne) ++
            f.enemies.has(OW).$(ShamblerThreatOfDreadCurse)

            if (options.has(QuickGame)) {
                f.commands :+= ShamblerSkip
                f.commands :+= ShamblerThreatOfCapture
            }
            else
                f.commands :+= ShamblerPrompt

            then

        case ShamblerDeployPromptAction(f, then) =>
            Force(ShamblerDeployMainAction(f, then))

        case ShamblerDeployMainAction(f, then) =>
            Ask(f).each(areas.nex ++ game.factions.has(BB).??($(BB.moon)))(r => ShamblerDeployAction(f, r, then)).cancel

        case ShamblerDeployAction(f, r, then) =>
            if (f.at(ShamblerHold(f), DimensionalShamblerUnit).none)
                then
            else {
            val u = f.at(ShamblerHold(f)).one(DimensionalShamblerUnit)
            u.region = r
            log(DimensionalShamblerUnit.styled(f), "deployed to", r)

            if (f.at(ShamblerHold(f), DimensionalShamblerUnit).any)
                Ask(f).each(areas.nex ++ game.factions.has(BB).??($(BB.moon)))(r => ShamblerDeployAction(f, r, then)).add(then.as("Done".styled("power")))
            else
                then
            }

        // ...
        // MOONBEAST: custom summon onto enemy spellbook
        // Rule: earned spellbooks first, SBRs only if no enemy has any earned spellbooks
        case MoonbeastSummonMainAction(self) =>
            val blockedSBs = game.moonbeastOnSpellbook.values./(t => t._2).toSet
            val earnedTargets = self.enemies.%(f => f.spellbooks.%(sb => !blockedSBs.contains(sb)).any)
            val targets = if (earnedTargets.any) earnedTargets else {
                self.enemies.%(f => f.library.%(sb => !f.spellbooks.has(sb) && !blockedSBs.contains(sb)).any)
            }
            Ask(self).each(targets)(f => MoonbeastChooseFactionAction(self, f)).cancel

        case MoonbeastChooseFactionAction(self, target) =>
            val blockedSBs = game.moonbeastOnSpellbook.values.%(t => t._1 == target)./(t => t._2).toSet
            // Earned first, SBRs only if no earned available across all enemies
            val allEarned = self.enemies./~(_.spellbooks).%(sb => !blockedSBs.contains(sb))
            val available = if (allEarned.any) {
                target.spellbooks.%(sb => !blockedSBs.contains(sb))
            } else {
                target.library.%(sb => !target.spellbooks.has(sb) && !blockedSBs.contains(sb))
            }
            Ask(self).each(available)(sb => MoonbeastChooseSpellbookAction(self, target, sb)).cancel

        // Moonbeast: premature return — victim spends 1 Doom.
        // RECORDED entry (see the case-class note): spend the Doom and unlock the blocked
        // Spellbooks here, then hand off to a recorded placement loop. This action carries only
        // `self`, so it serializes cleanly; the placement loop re-derives its work from
        // game.moonbeastOnSpellbook on every step, so nothing tuple-shaped is ever persisted.
        case MoonbeastPrematureReturnAction(self) =>
            self.doom -= 1
            self.log("spent", 1.doom, "to remove Moonbeasts from Spellbooks")
            // Return every beast this faction had blocking a Spellbook, then resume the
            // interrupted (out-of-turn) view for the clicking faction.
            val refs = game.moonbeastOnSpellbook.filter(_._2._1 == self).keys.toList
            MoonbeastReturnLoopAction(refs, OutOfTurnReturn)

        // Unified return loop. Takes the head UnitRef, re-derives its target/spellbook/owner from
        // live state, clears the once-per-game lock, unregisters the beast, and asks its OWNER
        // where to place it. Everything persisted is simple (a UnitRef list + the placement pick),
        // so the whole flow survives a refresh and reaches the owner on every client.
        case MoonbeastReturnLoopAction(refs, then) =>
            // Drop any refs that are no longer blocking (defensive — e.g. already returned).
            val live = refs.%(game.moonbeastOnSpellbook.contains)
            if (live.none) {
                Force(then)
            } else {
                val mbRef = live.head
                val (target, sb) = game.moonbeastOnSpellbook(mbRef)
                val owner = game.unit(mbRef).faction
                target.oncePerGame = target.oncePerGame.but(sb)
                game.moonbeastOnSpellbook -= mbRef
                val loop = MoonbeastReturnLoopAction(live.tail, then)
                // Rules: a Moonbeast returns to ANY controlled gate on the board — any
                // faction's occupied (non-abandoned) gate, not just its owner's. Abandoned
                // gates are excluded automatically (they sit in no faction's .gates). The
                // Moon is a controlled gate too, but only BB may place units there (Moon
                // Guard), so it's offered only when this beast's owner is BB.
                val controlledGates = (game.factions./~(_.allGates).onMap ++ (owner == BB).??($(BB.moon))).distinct
                if (controlledGates.any)
                    Ask(owner).each(controlledGates)(r => MoonbeastReturnPlaceAction(owner, mbRef, r, loop))
                else if (owner.allInPlay.%(_.region.onMap).any)
                    Ask(owner).each(owner.allInPlay.%(_.region.onMap)./(_.region).distinct)(r => MoonbeastReturnPlaceAction(owner, mbRef, r, loop))
                else
                    Ask(owner).each(areas.nex)(r => MoonbeastReturnPlaceAction(owner, mbRef, r, loop))
            }

        case MoonbeastReturnPlaceAction(self, mbRef, r, then) =>
            val mb = game.unit(mbRef)
            mb.region = r
            // Make this RECORDED action self-contained so it fully "returns" the beast on
            // its own. Live play already unregistered the beast + cleared the Spellbook lock
            // inside the (Force'd, un-recorded) MoonbeastReturnLoopAction head before this ran;
            // on REPLAY that loop head is suppressed, so only this recorded place action fires.
            // If we merely set the region, moonbeastOnSpellbook still lists the beast and the
            // board renders it stuck on the Spellbook (CthulhuWarsSolo render keys off that map).
            // Doing the removal here too is idempotent: a no-op live (already gone), corrective
            // on replay.
            if (game.moonbeastOnSpellbook.contains(mbRef)) {
                val (target, sb) = game.moonbeastOnSpellbook(mbRef)
                target.oncePerGame = target.oncePerGame.but(sb)
                game.moonbeastOnSpellbook -= mbRef
            }
            self.log(MoonbeastUnit.styled(self), "placed at", r)
            Force(then)

        // Moonbeast: initial placement on acquisition (no Power cost)
        case MoonbeastInitialPlaceAction(self, target, sb) =>
            val mb = self.pool(MoonbeastUnit).%(u => !game.moonbeastOnSpellbook.contains(u.ref)).head
            game.moonbeastOnSpellbook = game.moonbeastOnSpellbook + (mb.ref -> (target, sb))
            game.moonbeastPlacedThisDoom += mb.ref
            if (target.spellbooks.has(sb))
                target.oncePerGame :+= sb
            self.log("placed", MoonbeastUnit.styled(self), "onto", sb.styled(target), "of", target.full)
            CheckSpellbooksAction(DoomAction(self))

        // ASTEROID CAT — ABANDONED TO LUSTS
        case AsteroidCatAbandonedMainAction(self) =>
            val catRegions = self.all(AsteroidCat)./(_.region).distinct
            val validTargets = self.enemies.filter { e =>
                e.spellbooks.count(_.isInstanceOf[FactionSpellbook]) <= 5 && catRegions.exists(r => e.at(r).any)
            }
            Ask(self).each(validTargets)(f => AsteroidCatChooseFactionAction(self, f)).cancel

        case AsteroidCatChooseFactionAction(self, target) =>
            val blockedReqs = game.asteroidCatOnSpellbook.values.%(t => t._1 == target)./(t => t._2).toList
            val unblocked = target.unfulfilled.diff(blockedReqs)
            val cat = NeutralMonstersExpansion.asteroidCatFor(self, target)
            if (cat.any && unblocked.any) {
                Ask(self).each(unblocked)(req => AsteroidCatChooseRequirementAction(self, target, req, cat.get.ref)).cancel
            } else {
                self.log("no available", AsteroidCat.styled(self), "or unblocked slots")
                EndAction(self)
            }

        case AsteroidCatChooseRequirementAction(self, target, req, catRefOrNull) =>
            // Legacy saved moves (pre-fix) replay with cat = null; re-derive the same cat.
            val catOpt = Option(catRefOrNull).map(game.unit).orElse(NeutralMonstersExpansion.asteroidCatFor(self, target))
            if (catOpt.isEmpty) {
                self.log("no available", AsteroidCat.styled(self))
                Then(EndAction(self))
            } else {
                val cat = catOpt.get
                cat.region = self.reserve
                game.asteroidCatOnSpellbook = game.asteroidCatOnSpellbook + (cat.ref -> (target, req))
                self.log("Abandoned to Lusts".styled("nt") + ":", AsteroidCat.styled(self), "placed on", target.full + "'s", "<span class='" + target.style + "'>" + req.text + "</span>", "slot")
                Then(EndAction(self))
            }

        case AsteroidCatReturnChooseRegionAction(self, catRef, target, req, next) =>
            val controlledGates = self.gates.onMap
            if (controlledGates.any)
                Ask(self).each(controlledGates)(r => AsteroidCatReturnPlaceAction(self, catRef, r, target, req, next))
            else if (areas.nex.any)
                Ask(self).each(areas.nex)(r => AsteroidCatReturnPlaceAction(self, catRef, r, target, req, next))
            else
                Force(next)

        case AsteroidCatReturnPlaceAction(self, catRef, r, target, req, next) =>
            val cat = game.unit(catRef)
            cat.region = r
            game.asteroidCatOnSpellbook -= catRef
            self.log(AsteroidCat.styled(self), "returned to", r)
            // Now cat owner picks which spellbook target gets from their available library
            val available = target.library.%!(target.has)
            if (available.any)
                Ask(self).each(available)(chosen => AsteroidCatOwnerPicksSpellbookAction(self, target, req, chosen, next))
            else
                Force(next)

        case AsteroidCatOwnerPicksSpellbookAction(self, target, req, chosen, next) =>
            // The requirement was satisfied, now the cat owner chooses which spellbook target receives
            self.log("Abandoned to Lusts".styled("nt") + ":", self.full, "chose", chosen.styled(target), "for", target.full)
            Then(SpellbookAction(target, chosen, next))

        // Moonbeast: summon action (costs 2 Power)
        case MoonbeastChooseSpellbookAction(self, target, sb) =>
            self.payPower(2, "on summon")
            val mb = self.pool(MoonbeastUnit).%(u => !game.moonbeastOnSpellbook.contains(u.ref)).head
            game.moonbeastOnSpellbook = game.moonbeastOnSpellbook + (mb.ref -> (target, sb))
            if (target.spellbooks.has(sb))
                target.oncePerGame :+= sb
            self.log("Summoned", MoonbeastUnit.styled(self), "onto", sb.styled(target), "of", target.full, "(blocked)")
            // BG Fertility Cult: a neutral Monster summon is an Unlimited Action too
            if (self == BG && self.has(Fertility)) {
                if (self.oncePerRound.has(Fertility).not)
                    self.oncePerRound :+= Fertility
                game.mindParasiteCaptureRejected = $
                game.elderThingBlockGuard = $
                AfterAction(self)
            }
            else
                EndAction(self)

        case CronophageTeleportAction(self, houndRef, dest, then) =>
            val hound = game.unit(houndRef)
            val from = hound.region
            hound.region = dest
            hound.onGate = false
            self.log("Cronophage".styled("nt") + ":", HoundOfTindalos.styled(self), "teleported from", from, "to", dest)
            Force(then)

        // SERVITOR OF THE OUTER GODS: assign loyalty card + units to chosen faction
        case ServitorAssignFactionAction(self, target) =>
            // Transfer the loyalty card from self to target
            self.loyaltyCards :-= ServitorCard
            target.loyaltyCards :+= ServitorCard
            // Create the servitor units under the target faction — go to pool, NOT placed on map
            ServitorCard.quantity.times(ServitorUnit).foreach { u =>
                target.units :+= new UnitFigure(target, u, target.units.%(_.uclass == u).num + 1, target.reserve)
            }
            self.log("assigned", ServitorCard.short, "to", target.full)
            target.log("received", ServitorCard.short, "— Servitors in pool, monster summons blocked until pool is empty")
            CheckSpellbooksAction(DoomAction(self))

        case _ => UnknownContinue
    }

    override def triggers()(implicit game : Game) {
        // Moonbeast: if a Moonbeast is on an SBR and the enemy earns that spellbook, auto-suppress it
        game.moonbeastOnSpellbook.foreach { case (mbRef, (target, sb)) =>
            if (target.spellbooks.has(sb) && !target.oncePerGame.has(sb)) {
                target.oncePerGame :+= sb
                log(MoonbeastUnit.styled(game.unit(mbRef).faction), "blocks newly earned", sb.styled(target))
            }
        }

        // Shadow Pharaoh Hebephrenia: SP's presence blocks gate control and pushes cultists off gates
        // Card: "(Yog-Sothoth is unaffected.)"
        factions./~(f => f.allInPlay.%(_.uclass == ShadowPharaoh)).foreach { sp =>
            val r = sp.region
            // Force lose control — all factions (OW's unitGate is separate field, unaffected)
            factions.foreach { gateOwner =>
                if (gateOwner.gates.has(r)) {
                    gateOwner.at(r).%(u => u.uclass != YogSothoth).foreach(_.onGate = false)
                    gateOwner.gates = gateOwner.gates.but(r)
                    gateOwner.log("Hebephrenia".styled("nt") + ":", "gate lost in", r, "due to", ShadowPharaoh.styled(sp.faction))
                }
            }
            // Push any unit off gate — Yog-Sothoth exempt
            factions.foreach { f =>
                f.at(r).%(u => u.onGate && u.uclass != YogSothoth).foreach(_.onGate = false)
            }
        }

        // Hound of Tindalos Angles of Time: eliminate if in gateless area
        factions.foreach { f =>
            f.allInPlay.%(_.uclass == HoundOfTindalos).foreach { h =>
                if (!HoundOfTindalosGates.survives(h.region)) {
                    game.eliminate(h)
                    f.log("Angles of Time".styled("nt") + ":", HoundOfTindalos.styled(f), "eliminated (no Gate in", h.region + ")")
                }
            }
        }

        // Brown Jenkin Familiar: respawn check moved to action flow (BrownJenkinFamiliarPlaceAction)
        // triggers() no longer auto-places — the game loop offers gate choice

        // Mind Parasite: convert/unconvert acolytes based on insect proximity
        MindParasite.checkConversions()
    }
}


// DIMENSIONAL SHAMBLER PLANS
sealed abstract class ShamblerPlan(val label : String) extends Plan {
    val group = "Dimensional Shambler".styled("neutral")
}
case object ShamblerPrompt extends ShamblerPlan("Always prompt") with DefaultPlan with OneOfPlan
case object ShamblerSkip extends ShamblerPlan("Skip, unless...") with OneOfPlan { override val followers = $(ShamblerThreatOfCapture, ShamblerThreatOfAttackOnGate, ShamblerThreatOfAttackOnGOO, ShamblerThreatOfBeyondOne, ShamblerThreatOfLosingBattle, ShamblerThreatOfDreadCurse, ShamblerOpportunityEndOfPhase) }
trait ShamblerThreat extends ShamblerPlan { override val requires = $($(ShamblerSkip)) }
case object ShamblerThreatOfCapture extends ShamblerPlan("...threat of capture") with ShamblerThreat
case object ShamblerThreatOfAttackOnGate extends ShamblerPlan("...credible threat to a controlled gate") with ShamblerThreat
case object ShamblerThreatOfAttackOnGOO extends ShamblerPlan("...credible threat of battle against GOO") with ShamblerThreat
case object ShamblerThreatOfBeyondOne extends ShamblerPlan("...threat of Beyond One against a gate") with ShamblerThreat
case object ShamblerThreatOfLosingBattle extends ShamblerPlan("...credible threat of losing a battle") with ShamblerThreat
case object ShamblerThreatOfDreadCurse extends ShamblerPlan("...credible threat of Dread Curse killing GOO") with ShamblerThreat
case object ShamblerOpportunityEndOfPhase extends ShamblerPlan("...end of Action Phase") with ShamblerThreat

case class ShamblerSummonMainAction(self : Faction) extends OptionFactionAction("Summon " + DimensionalShamblerUnit.styled(self) + " to Faction Card") with MainQuestion with Soft
case class ShamblerSummonAction(self : Faction) extends BaseFactionAction(implicit g => "Summon " + DimensionalShamblerUnit.styled(self) + g.forNPowerWithTax(self.reserve, self, self.summonCost(DimensionalShamblerUnit, self.reserve)), "to " + "Faction Card".styled(self))
case class ShamblerDeployCommandsAction(self : Faction, then : ForcedAction) extends ForcedAction
case class ShamblerDeployPromptAction(self : Faction, then : ForcedAction) extends ForcedAction with Soft
case class ShamblerDeployMainAction(self : Faction, then : ForcedAction) extends OptionFactionAction("Deploy " + DimensionalShamblerUnit.name.styled("neutral")) with MainQuestion with Soft
case class ShamblerDeployAction(self : Faction, r : Region, then : ForcedAction) extends BaseFactionAction("Deploy " + DimensionalShamblerUnit.name.styled("neutral"), implicit g => r + self.iced(r))
