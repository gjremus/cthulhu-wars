package cws

import hrf.colmat._

import html._


// Neutral Monsters
case object GhastCard extends NeutralMonsterLoyaltyCard(GhastIcon, Ghast, cost = 2, quantity = 4, combat = 0)
case object GugCard extends NeutralMonsterLoyaltyCard(GugIcon, Gug, cost = 1, quantity = 2, combat = 3)
case object ShantakCard extends NeutralMonsterLoyaltyCard(ShantakIcon, Shantak, cost = 2, quantity = 2, combat = 2)
case object StarVampireCard extends NeutralMonsterLoyaltyCard(StarVampireIcon, StarVampire, cost = 2, quantity = 3, combat = 1)
case object VoonithCard extends NeutralMonsterLoyaltyCard(VoonithIcon, Voonith, cost = 3, quantity = 2, combat = 1)

case object GhastIcon extends UnitClass(Ghast.name + " Icon", Token, 0)
case object GugIcon extends UnitClass(Gug.name + " Icon", Token, 0)
case object ShantakIcon extends UnitClass(Shantak.name + " Icon", Token, 0)
case object StarVampireIcon extends UnitClass(StarVampire.name + " Icon", Token, 0)
case object VoonithIcon extends UnitClass(Voonith.name + " Icon", Token, 0)

trait NeutralMonster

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
        realGates ++ yogGates.%(!realGates.has(_))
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
case class LoyaltyCardSummonAction(self : Faction, uc : UnitClass, r : Region) extends BaseFactionAction(g => "" + self + " places " + uc.styled(self) + " in", implicit g => r + self.iced(r))

case class FreeSummonAction(self : Faction, uc : UnitClass, r : Region, l : $[Region]) extends BaseFactionAction(g => "" + self + " summons " + uc.styled(self) + " for free in", implicit g => r + self.iced(r))

// Servitor of the Outer Gods: choose faction to give the loyalty card to
case class ServitorAssignFactionAction(self : Faction, target : Faction) extends BaseFactionAction(implicit g => "Servitor of the Outer Gods".styled("nt") + " — assign to faction", implicit g => target.full) {
    override def question(implicit game : Game) = self.full + " — " + "Servitor of the Outer Gods".styled("nt") + " — choose faction to receive card"
}
// Servitor of the Outer Gods: place servitor at gate (tracks original purchaser for DoomAction return)
case class ServitorPlaceAction(self : Faction, target : Faction, r : Region) extends BaseFactionAction(implicit g => target.full + " places " + ServitorUnit.styled(target) + " in", implicit g => r + target.iced(r))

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


object NeutralMonstersExpansion extends Expansion {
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
                // BB Fix 80, v2.4.30 — Insects deploy may target Moon for any faction.
                // The rule "place in any Area" includes the Moon for every faction
                // (broader than the BB-only Moon access). The Moon-entry place()
                // guard at Game.scala is granted an exception via the transient
                // game.insectsInDeploy flag, set in LoyaltyCardSummonAction below.
                lc.quantity.times(lc.unit).foreach { u =>
                    self.units :+= new UnitFigure(self, u, self.units.%(_.uclass == u).num + 1, self.reserve)
                }
                Ask(self).each(areasWithMoon)(r => LoyaltyCardSummonAction(self, lc.unit, r))
            } else if (lc.unit == HoundOfTindalos) {
                // Hound of Tindalos: place at ANY Gate (not just owner's Controlled Gate)
                lc.quantity.times(lc.unit).foreach { u =>
                    self.units :+= new UnitFigure(self, u, self.units.%(_.uclass == u).num + 1, self.reserve)
                }
                if (game.gates.any)
                    Ask(self).each(game.gates)(r => LoyaltyCardSummonAction(self, lc.unit, r))
                else {
                    self.log("had nowhere to place", lc.unit.styled(self))
                    CheckSpellbooksAction(DoomAction(self))
                }
            } else {
                lc.quantity.times(lc.unit).foreach { u =>
                    self.units :+= new UnitFigure(self, u, self.units.%(_.uclass == u).num + 1, self.reserve)
                }
                if (self.allGates.onMap.any)
                    Ask(self).each(self.allGates.onMap)(r => LoyaltyCardSummonAction(self, lc.unit, r))
                else {
                    self.log("had nowhere to place", lc.unit.styled(self))
                    CheckSpellbooksAction(DoomAction(self))
                }
            }

        case LoyaltyCardSummonAction(self, uc, r) =>
            // BB Fix 80, v2.4.30 — Insects deploy may target Moon for any faction.
            // Bracket the place() call with the insectsInDeploy transient flag so
            // the Moon-entry place() guard is satisfied when r == BB.moon for any
            // faction (the Insects rule explicitly opens the Moon to all factions
            // during initial loyalty-card deployment).
            val isInsectsMoon = uc == InsectsFromShaggai && r == BB.moon
            if (isInsectsMoon) game.insectsInDeploy = true
            self.place(uc, r)
            if (isInsectsMoon) game.insectsInDeploy = false
            self.log("placed", uc.styled(self), "in", r)

            // Mind Parasite: check for conversions after placing insect
            if (uc == InsectsFromShaggai)
                MindParasite.checkConversions()

            // Satyr Fecund: place 1 Acolyte from Pool with every Satyr placed (LC path here;
            // SummonedAction handler below covers subsequent regular-summon placements).
            // BB Fix 81, v2.4.31 — Use EarthCat for BB instead of Acolyte.
            val satyrFecundUC : UnitClass = if (self == BB) EarthCat else Acolyte
            if (uc == Satyr && self.loyaltyCards.has(SatyrCard) && self.pool(satyrFecundUC).any) {
                self.place(satyrFecundUC, r)
                self.log("Fecund".styled("nt") + ": placed", satyrFecundUC.styled(self), "in", r, "with", Satyr.styled(self))
            }

            if (uc == Ghast && self.pool(Ghast).any)
                Ask(self).each(self.allGates.onMap)(r => LoyaltyCardSummonAction(self, uc, r))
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
            if (self.loyaltyCards.has(BrownJenkinCard) && self.allInPlay.%(_.uclass == BrownJenkin).none && self.pool(BrownJenkin).any && self.power >= 2 && self.allGates.onMap.any) {
                Ask(self).each(self.allGates.onMap)(r => BrownJenkinFamiliarPlaceAction(self, r, then))
            } else {
                Force(then)
            }

        case BrownJenkinFamiliarPlaceAction(self, r, then) =>
            self.payPower(2, "on Familiar")
            self.place(BrownJenkin, r)
            self.log("Familiar".styled("nt") + ":", BrownJenkin.styled(self), "returned to", r, "for", 2.power)
            Force(then)

        // SATYR FECUND: when a Satyr is summoned, also place 1 Acolyte from Pool
        // BB Fix 81, v2.4.31 — Use EarthCat for BB instead of Acolyte.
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
        // BB Fix 82, v2.4.31 — When BB owns Shantak, carry can also include EarthCats
        // (BB's Cultist-equivalent). Non-BB factions still carry only Cultists.
        case MovedAction(self, u, o, r) if u.uclass == Shantak =>
            val carryCandidates =
                if (self == BB)
                    (self.at(o).not(Moved).cultists ++ self.at(o).not(Moved).%(_.uclass == EarthCat)).sortA
                else
                    self.at(o).not(Moved).cultists.sortA
            Ask(self)
                .each(carryCandidates)(u => {
                    val onGateStr = if (u.onGate) " (on gate)" else ""
                    ShantakCarryCultistAction(self, o, u, r).as(u.uclass.styled(u.faction) + onGateStr, "from", o)(Shantak, "carries", "Cultist".styled(self), "to", r)
                })
                .skip(MoveContinueAction(self, true))

        case ShantakCarryCultistAction(self, o, u, r) =>
            u.region = r

            u.add(Moved)
            u.add(MovedForFree)

            log(Shantak.styled(self), "Riding the Shantak".styled("nt") + ": carried", u, "to", r)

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
                game.triggers()
                Force(MainAction(self))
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
            // BB Fix (v2.4.29): Dimensional Shambler deploy offers BB.moon as a
            // destination for ANY faction. The Shambler is a neutral monster and
            // its deploy step explicitly opens the Moon to all factions (broader
            // than other Moon allowances). The Moon-entry place() guard
            // (Game.scala) is granted an exception via the transient
            // game.shamblerInDeploy flag set in ShamblerDeployAction; the direct
            // u.region = r assignment below bypasses place() but the flag is
            // defense-in-depth for any future place() route.
            Ask(f).each(areas.nex ++ moonAreas)(r => ShamblerDeployAction(f, r, then)).cancel

        case ShamblerDeployAction(f, r, then) =>
            if (f.at(ShamblerHold(f), DimensionalShamblerUnit).none)
                then
            else {
            val u = f.at(ShamblerHold(f)).one(DimensionalShamblerUnit)
            // BB Fix (v2.4.29): set shamblerInDeploy transient flag while the
            // Shambler is being deployed; grants the Moon-entry place() guard
            // an exception when r == BB.moon. Direct u.region = r assignment
            // bypasses place(), so the flag is primarily defense-in-depth.
            game.shamblerInDeploy = true
            u.region = r
            game.shamblerInDeploy = false
            log(DimensionalShamblerUnit.styled(f), "deployed to", r)

            if (f.at(ShamblerHold(f), DimensionalShamblerUnit).any)
                Ask(f).each(areas.nex ++ moonAreas)(r => ShamblerDeployAction(f, r, then)).add(then.as("Done".styled("power")))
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
                game.triggers()
                Force(MainAction(self))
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
        // 2026-07-21: replaced the old "force-abandon + map-wide reclaim" logic (ported from TT/HB).
        // The old reclaim block re-granted the SP-card owner gate control anywhere on the map on EVERY
        // trigger cycle with no turn check, so a cultist pained out of SP's region (e.g. by Dread Curse
        // on another player's turn) would seize a gate out of turn. Blocking-only means the standard,
        // turn-scoped checkGatesGained naturally re-grants control on the owner's own turn once SP leaves.
        factions./~(f => f.allInPlay.%(_.uclass == ShadowPharaoh)).foreach { sp =>
            val r = sp.region
            // Force lose control — all factions (OW's unitGate is a separate field, unaffected)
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
