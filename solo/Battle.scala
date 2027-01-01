package cws

import hrf.colmat._

import html._


sealed trait BattleRoll extends Record
case object Miss extends BattleRoll {
    override def toString = "Miss".styled("miss")
}
case object Pain extends BattleRoll {
    override def toString = "Pain".styled("pain")
}
case object Kill extends BattleRoll {
    override def toString = "Kill".styled("kill")
}

object BattleRoll {
    def roll() = randomInRange(1, 6) @@ {
        case 6 => Kill
        case 5 | 4 => Pain
        case 3 | 2 | 1 => Miss
    }
}

sealed abstract class UnitHealth(val text : String) {
    override def toString = text
}

sealed trait BaseUnitHealth extends UnitHealth

case object Alive extends UnitHealth("alive") with BaseUnitHealth
case object Killed extends UnitHealth("killed") with BaseUnitHealth
case object Pained extends UnitHealth("pained") with BaseUnitHealth
case class DoubleHP(left : BaseUnitHealth, right : BaseUnitHealth) extends UnitHealth((left, right) match {
    case (Killed, Alive) => "half-killed"
    case (Alive, Killed) => "half-killed"
    case (Pained, Alive) => "half-pained"
    case (Alive, Pained) => "half-pained"
    case (Alive, Alive) => "alive"
    case (a, b) => "" + a + "/" + b
})
case class Spared(now : BaseUnitHealth) extends UnitHealth("spared-" + now)


sealed trait BattlePhase extends Record
case object BattleStart extends BattlePhase
case object AttackerPreBattle extends BattlePhase
case object DefenderPreBattle extends BattlePhase
case class YigSnakebiteAssignAction(self : Faction, yigOwner : Faction, uc : UnitClass) extends BaseFactionAction("Snakebite".styled("nt") + " — assign extra " + "Kill".styled("kill"), implicit g => uc.styled(self))
case object CthughaCombatChoicePhase extends BattlePhase
case class CthughaCombatChooseGOOAction(self : Faction, enemy : Faction, goo : UnitClass, combat : Int) extends BaseFactionAction(implicit g => "Cthugha".styled("nt") + " — match enemy GOO combat", implicit g => goo.styled(enemy) + " (Combat " + combat + ")")
case object PreRoll extends BattlePhase
case object RollAttackers extends BattlePhase
case object RollDefenders extends BattlePhase
case object ChannelPowerPhase extends BattlePhase
case object NecrophagyPhase extends BattlePhase
case object PostRoll extends BattlePhase
case object AssignDefenderKills extends BattlePhase
case object AssignAttackerKills extends BattlePhase
case object AllKillsAssignedPhase extends BattlePhase
case object HarbingerKillPhase extends BattlePhase
case object EternalKillPhase extends BattlePhase
case object YgolonacOrificesPhase extends BattlePhase
case object CosmicRulerPhase extends BattlePhase
case object DholePlanetaryDestructionPhase extends BattlePhase
case object LaughingstockPhase extends BattlePhase
case object LengSpiderBloodthirstPhase extends BattlePhase
case object YigSnakebitePhase extends BattlePhase
case object QuachilDustToDustPhase extends BattlePhase
case object ElderShoggothPrimeCausePhase extends BattlePhase
case object CthughaFireVampiresPhase extends BattlePhase
case object BloatedWomanVelvetFanPhase extends BattlePhase

case class VelvetFanCaptureAction(self : Faction, uRef : UnitRef) extends BaseFactionAction(
    implicit g => "The Velvet Fan".styled("nt"), implicit g => "Capture " + g.unit(uRef).uclass.styled(g.unit(uRef).faction) + " onto Loyalty Card") {
    override def question(implicit game : Game) = self.full + " — " + "The Velvet Fan".styled("nt")
}
case class VelvetFanSkipAction(self : Faction) extends BaseFactionAction("The Velvet Fan".styled("nt"), "Skip") {
    override def question(implicit game : Game) = self.full + " — " + "The Velvet Fan".styled("nt")
}

// Cthugha: Fire Vampires — spare killed enemy for 1 Power
case class FireVampiresSpareAction(self : Faction, uRef : UnitRef) extends BaseFactionAction(
    implicit g => "Fire Vampires".styled("nt"), implicit g => "Spare " + g.unit(uRef).uclass.styled(g.unit(uRef).faction) + " for " + "1 Power".styled("power")) {
    override def question(implicit game : Game) = self.full + " — " + "Fire Vampires".styled("nt")
}
case class FireVampiresSkipAction(self : Faction) extends BaseFactionAction("Fire Vampires".styled("nt"), "Skip") {
    override def question(implicit game : Game) = self.full + " — " + "Fire Vampires".styled("nt")
}

// Elder Shoggoth: Prime Cause choices
// [2026-05-23 REVERT] Earlier this tick I added `with Soft` thinking it would
// fix the Cancel button on the replacement sub-menu. It DID get Cancel firing
// but broke Unholy Ground (and likely other post-battle powers) — adding Soft
// to a battle-phase Choose action shifts how `proceed()` re-enters the battle
// phase chain, skipping later phases for the same side. None of the other
// post-battle Choose actions in this file (FireVampiresSpareAction,
// QuachilDustToDustRemoveAction, DholePlanetaryDestructionDoomAction, etc.)
// are Soft — that's the established pattern. Reverting to Hard. Cancel button
// remains a known follow-up: use `.cancel` on the sub-Ask plus a non-Soft
// rewind path (TODO).
case class PrimeCauseChooseUnitAction(self : Faction, uRef : UnitRef) extends BaseFactionAction(
    implicit g => "Prime Cause".styled("nt"), implicit g => "Replace " + g.unit(uRef).uclass.styled(self)) {
    override def question(implicit game : Game) = self.full + " — " + "Prime Cause".styled("nt") + " — choose Unit to replace"
}
case class PrimeCauseChooseReplacementAction(self : Faction, oldRef : UnitRef, newUC : UnitClass) extends BaseFactionAction(
    implicit g => "Prime Cause".styled("nt"),
    implicit g => {
        val oldU = g.unit(oldRef)
        val r = oldU.region
        // [2026-05-23] Per user: cost = current cost of the NEW unit / 2 (rounded
        // down). Use awakenCost for faction GOOs (e.g., GC re-awakening Cthulhu
        // for 2 = 4/2), and summonCost for everything else (which already
        // applies discounts like BG Brainless → Reanimated cost 0, Yothan
        // without Extinction → 6, with Extinction → 4, etc.). Replacing an
        // Elder Shoggoth itself still costs 0 (free swap-out).
        val cost = if (oldU.uclass == ElderShoggoth) 0
                   else if (newUC.isGOO) self.awakenCost(newUC, r)(g).getOrElse(self.gooValue(newUC)(g)) / 2
                   else self.summonCost(newUC, r)(g) / 2
        "Replace with " + newUC.styled(self) + (cost > 0).??(" (" + cost.power + ")")
    }) {
    override def question(implicit game : Game) = self.full + " — " + "Prime Cause".styled("nt") + " — choose replacement from Pool"
}
case class PrimeCauseSkipAction(self : Faction) extends BaseFactionAction("Prime Cause".styled("nt"), "Skip") {
    override def question(implicit game : Game) = self.full + " — " + "Prime Cause".styled("nt")
}
case class PrimeCauseCancelReplacementAction(self : Faction) extends BaseFactionAction("Prime Cause".styled("nt"), "Cancel") {
    override def question(implicit game : Game) = self.full + " — " + "Prime Cause".styled("nt") + " — choose Unit to replace"
}

// Quachil Uttaus: Dust to Dust choices
case class QuachilDustToDustRemoveAction(self : Faction, uRef : UnitRef, quOwner : Faction) extends BaseFactionAction(
    implicit g => "Dust to Dust".styled("nt"), implicit g => "Permanently remove " + g.unit(uRef).uclass.styled(self) + " from the game") {
    override def question(implicit game : Game) = self.full + " — " + "Dust to Dust".styled("nt")
}
case class QuachilDustToDustESAction(self : Faction, uRef : UnitRef, quOwner : Faction) extends BaseFactionAction(
    implicit g => "Dust to Dust".styled("nt"), implicit g => "Give " + quOwner.full + " 1 " + "Elder Sign".styled("es")) {
    override def question(implicit game : Game) = self.full + " — " + "Dust to Dust".styled("nt")
}
case object EliminatePhase extends BattlePhase
case object CloudOfAshesPromptPhase extends BattlePhase
case object BerserkergangPhase extends BattlePhase
case object UnholyGroundPhase extends BattlePhase
case object TBAutotomyPhase extends BattlePhase
case object AssignDefenderPains extends BattlePhase
case object AssignAttackerPains extends BattlePhase
case object AllPainsAssignedPhase extends BattlePhase
// Tombstalker (TS): Oleaginous post-battle phase where Gla'aki/Deep Tendril pains become retreats
case object OleaginousPhase extends BattlePhase
case object HarbingerPainPhase extends BattlePhase
case object EternalPainPhase extends BattlePhase
case object MadnessPhase extends BattlePhase
case object PostBattleKidnapPhase extends BattlePhase
case object AttackerDefenderRetreats extends BattlePhase
case object DefenderAttackerRetreats extends BattlePhase
case object AzathothCombatDiePhase extends BattlePhase
case object PostBattlePhase extends BattlePhase
case object BattleEnd extends BattlePhase


trait PreBattleQuestion extends FactionAction {
    def question(implicit game : Game) = (game.battle./(_.attacker).has(self)).?("Attacker").|("Defender") + " pre-battle"
}

trait PostBattleQuestion extends FactionAction {
    def question(implicit game : Game) = (game.battle./(_.attacker).has(self)).?("Attacker").|("Defender") + " post-battle"
}

case class BattleDoneAction(self : Faction) extends ForcedAction

// Cat from Neptune — The Final Ritual (Post-Battle): perform ritual if killed
case class TheFinalRitualPostBattleAction(self : Faction, cost : Int) extends BaseFactionAction(
    implicit g => "Cat From Neptune: The Final Ritual".styled("nt") + " — Perform an immediate ritual of annihilation.",
    implicit g => "Final Ritual: Pay " + cost.power) {
    override def question(implicit game : Game) = (game.battle./(_.attacker).has(self)).?("Attacker").|("Defender") + " post-battle"
}
case class TheFinalRitualSkipAction(self : Faction) extends BaseFactionAction(
    "Cat From Neptune: The Final Ritual".styled("nt") + " — Perform an immediate ritual of annihilation.", "Skip") {
    override def question(implicit game : Game) = (game.battle./(_.attacker).has(self)).?("Attacker").|("Defender") + " post-battle"
}
// Cat from Neptune special ritual variants (mid-battle)
case class TheFinalRitualDragonDescendingAction(self : Faction, cost : Int) extends BaseFactionAction(
    implicit g => "The Final Ritual".styled("nt") + " — Ritual with " + DragonDescending,
    implicit g => "Pay " + cost.power) {
    override def question(implicit game : Game) = (game.battle./(_.attacker).has(self)).?("Attacker").|("Defender") + " post-battle"
}
case class TheFinalRitualHecatombAction(self : Faction, power : Int, dh : Int) extends BaseFactionAction(
    implicit g => "The Final Ritual".styled("nt") + " — Ritual with " + Hecatomb,
    implicit g => (power > 0).??("Pay " + power.power) + (power > 0 && dh > 0).??(" + ") + (dh > 0).??(dh.toString.styled("kill") + " Death's Head")) {
    override def question(implicit game : Game) = (game.battle./(_.attacker).has(self)).?("Attacker").|("Defender") + " post-battle"
}
case class TheFinalRitualRequiresAttentionAction(self : Faction, r : Region, cost : Int) extends BaseFactionAction(
    implicit g => "The Final Ritual".styled("nt") + " — Ritual with " + RequiresAttention.styled(BB) + " in " + r,
    implicit g => "Pay " + cost.power) {
    override def question(implicit game : Game) = (game.battle./(_.attacker).has(self)).?("Attacker").|("Defender") + " post-battle"
}
// Dhole: Planetary Destruction — owner chooses whether opponent gains 2 Doom or 2 Power
case class DholePlanetaryDestructionDoomAction(self : Faction, opponent : Faction) extends BaseFactionAction(implicit g => "Planetary Destruction".styled("nt"), implicit g => 2.doom) { override def question(implicit game : Game) = "Dhole: Planetary Destruction".styled("nt") + " - Choose enemy benefit" }
case class DholePlanetaryDestructionPowerAction(self : Faction, opponent : Faction) extends BaseFactionAction(implicit g => "Planetary Destruction".styled("nt"), implicit g => "2 Power".styled("power")) { override def question(implicit game : Game) = "Dhole: Planetary Destruction".styled("nt") + " - Choose enemy benefit" }
// Dhole: post-battle ES award, presented as a recorded, editable single-option Ask (mirrors
// Harbinger/Quachil) so the journal/admin log stays in sync with the player log, then the
// enemy-benefit choice. The single-option Ask makes the mandatory award an explicit,
// recorded, editable step (the reliable recording path at the batch/live edge).
case class DholePlanetaryESAction(self : Faction, e : Int, opponent : Faction) extends BaseFactionAction(
    implicit g => "Planetary Destruction".styled("nt"), implicit g => "Gain " + e + " " + "Elder Sign".styled("es")) {
    override def question(implicit game : Game) = "Dhole: Planetary Destruction".styled("nt") + " destroyed — collect " + e + " " + "Elder Sign".styled("es")
}
// Leng Spider: Bloodthirst — choose which faction's pains to convert
case class BloodthirstChooseFactionAction(self : Faction, target : Faction) extends BaseFactionAction(implicit g => "Bloodthirst".styled("nt"), implicit g => "Convert " + target.full + "'s 2 " + Pain + " → 1 " + Kill) { override def question(implicit game : Game) = self.full + " — " + "Bloodthirst".styled("nt") + ": choose faction" }
case class BloodthirstDoneAction(self : Faction) extends BaseFactionAction(implicit g => "Bloodthirst".styled("nt"), "Skip") { override def question(implicit game : Game) = self.full + " — " + "Bloodthirst".styled("nt") }
// Albino Penguins: Laughingstock pre-battle movement + side choice
case class LaughingstockMoveAction(self : Faction, uRef : UnitRef) extends BaseFactionAction(implicit g => "Laughingstock".styled("nt") + " — choose Penguins to involve", implicit g => { val u = g.unit(uRef); AlbinoPenguins.styled(self) + " in " + u.region })
case class LaughingstockDoneAction(self : Faction) extends BaseFactionAction("Laughingstock".styled("nt") + " — choose Penguins to involve", "Done — skip Penguins")
case class LaughingstockSideAction(self : Faction, side : Faction) extends BaseFactionAction("Laughingstock".styled("nt") + " — choose side", implicit g => "Fight for " + side.full)
case class PreBattleDoneAction(self : Faction, next : BattlePhase) extends OptionFactionAction("Done") with PreBattleQuestion
case class BattleProceedAction(next : BattlePhase) extends ForcedAction
// Records, ONCE per battle at the start of kill assignment, that this battle
// assigns Kills/Pains attacker-first (standard CW order). Only emitted during
// live play and when replaying a log that already contains it; a pre-existing
// log recorded under the older defender-first flow contains no such action and
// is replayed defender-first, so old games stay byte-identical on replay.
case class BattleAssignOrderAction(attackerFirst : Boolean) extends ForcedAction

// CS Insanity fold markers (replay-safe): emitted only on live/new play so a replay can
// tell a fold-era battle (marker present) from a pre-fold recording (marker absent). The
// kill marker fires at AssignDefenderKills (before any kill lands); the pain marker fires
// at NecrophagyPhase (right after Necrophagy, before pain assignment). When present, each
// side's unassignable overflow is folded into that side's normal assign pool so the roller
// assigns it to units of its choice; when absent, the legacy auto-reflect path runs instead.
case class CSInsanityKillFoldAction(self : Faction) extends ForcedAction
case class CSInsanityPainFoldAction(self : Faction) extends ForcedAction

case class BattleRollAction(f : Faction, rolls : $[BattleRoll], next : BattlePhase) extends ForcedAction
case class AzathothDaemonSultanKillRollAction(self : Faction, roll : Int) extends ForcedAction

case class AssignKillAction(self : Faction, count : Int, faction : Faction, ur : UnitRef) extends BaseFactionAction("Assign " + (count > 1).??(count.styled("highlight") + " ") + ("Kill" + (count > 1).??("s")).styled("kill"), implicit g => g.unit(ur).styledFull + (ur.faction == TT && ur.uclass == HighPriest && TT.can(Martyrdom)).??(" — all other kills to Pains with " + Martyrdom.styled(TT)))
case class AssignPainAction(self : Faction, count : Int, faction : Faction, ur : UnitRef) extends BaseFactionAction("Assign " + (count > 1).??(count.styled("highlight") + " ") + ("Pain" + (count > 1).??("s")).styled("pain"), ur.full)

case class RetreatOrderAction(self : Faction, a : Faction, b : Faction) extends BaseFactionAction("Retreat order", "" + a + " then " + b)

case class EliminateNoWayAction(self : Faction, ur : UnitRef) extends ForcedAction

case class RetreatAllAction(self : Faction, f : Faction, r : Region) extends BaseFactionAction("Retreat all pained " + f + " units to", r)
case class RetreatSeparatelyAction(self : Faction, f : Faction, destinations : $[Region]) extends BaseFactionAction(None, "Retreat separately") with More

case class RetreatUnitAction(self : Faction, ur : UnitRef, r : Region) extends ForcedAction

// Tombstalker (TS): Oleaginous retreat action — pained Gla'aki/Deep Tendrils retreat to adjacent area instead
case class OleaginousRetreatAction(self : Faction, ur : UnitRef, r : Region) extends BaseFactionAction(implicit g => "Retreat " + ur.faction.full + " " + g.unit(ur).full + " with " + Oleaginous + " to", r)


// GC
case class DevourPreBattleAction(self : Faction) extends OptionFactionAction(Devour) with PreBattleQuestion
case class DevourAction(self : Faction, ur : UnitRef) extends ForcedAction

case class AbsorbPreBattleAction(self : Faction) extends OptionFactionAction(Absorb) with PreBattleQuestion with Soft
case class AbsorberAction(self : Faction, ur : UnitRef) extends ForcedAction
case class AbsorbeeAction(self : Faction, ur : UnitRef, tr : UnitRef) extends ForcedAction

// CC
case class AbductPreBattleAction(self : Faction) extends OptionFactionAction(Abduct) with PreBattleQuestion
case class AbductAction(self : Faction, ur : UnitRef, tr : UnitRef) extends BaseFactionAction(Abduct, tr.full)

case class InvisibilityPreBattleAction(self : Faction) extends OptionFactionAction(Invisibility) with PreBattleQuestion with Soft
case class InvisibilityAction(self : Faction, ur : UnitRef, tr : UnitRef) extends ForcedAction

case class SeekAndDestroyPreBattleAction(self : Faction) extends OptionFactionAction(SeekAndDestroy) with PreBattleQuestion with Soft
case class SeekAndDestroyAction(self : Faction, uc : UnitClass, r : Region) extends BaseFactionAction("Bring with " + SeekAndDestroy, uc.styled(self) + " from " + r)

// Cat from Mercury — Needs Affection (Pre-Battle): replace monsters with acolytes
case class NeedsAffectionPreBattleAction(self : Faction) extends OptionFactionAction("Needs Affection".styled("nt") + " — " + CatFromMercury.styled(self)) with PreBattleQuestion with Soft
case class NeedsAffectionReplaceAction(self : Faction, uRef : UnitRef) extends BaseFactionAction(
    implicit g => "Needs Affection".styled("nt"), implicit g => "Replace " + g.unit(uRef).uclass.styled(self) + " with Acolyte")

// Chronophage battle-join: when a pre-battle movement power moves a unit INTO the
// arena, the owning faction's Hound of Tindalos may teleport into the same battle
// (Gate→Gate), joining forces exactly like a Hunting Horror flown in by Seek &
// Destroy. Only legal when the arena is a Gate area (Chronophage is Gate-to-Gate).
case class HoundJoinBattleAction(self : Faction) extends OptionFactionAction("Cronophage".styled("nt") + " — teleport " + HoundOfTindalos.styled(self) + " into the battle") with PreBattleQuestion with Soft

case class HarbingerPowerAction(self : Faction, ur : UnitRef, n : Int) extends ForcedAction
case class HarbingerESAction(self : Faction, ur : UnitRef, e : Int) extends ForcedAction
case class HarbingerAction(self : Faction, ur : UnitRef) extends ForcedAction

// BG
case class NecrophagyAction(self : Faction, ur : UnitRef, r : Region) extends ForcedAction

// SL
case class DemandSacrificePreBattleAction(self : Faction) extends OptionFactionAction(DemandSacrifice) with PreBattleQuestion
case class DemandSacrificeProvideESAction(self : Faction) extends ForcedAction
case class DemandSacrificeKillsArePainsAction(self : Faction) extends ForcedAction

// Dunwich: Wizard Whateley "Magician" (Pre-Battle). If Wizard is in the battle, his controller
// may muster one Great Old One / neutral Monster/Terror/Cultist / Clan member "as if the Doom
// Phase" (so Lavinia's half-cost discount applies), placed straight into the battle so it fights.
// Two-menu flow: MagicianMainAction (Muster/Skip choice) → MagicianChooseUnitAction (categorized units)
// → MagicianMusterAction (claim card, pay cost, place in arena).
case class MagicianMainAction(self : Faction) extends OptionFactionAction("Wizard Whateley: Magician".styled("nt") + " — muster a unit as if it were the Doom Phase") with PreBattleQuestion with Soft
case class MagicianChooseUnitAction(self : Faction) extends BaseFactionAction("Wizard Whateley: Magician".styled("nt"), "Muster")
case class MagicianMusterAction(self : Faction, uc : UnitClass, card : |[LoyaltyCard], power : Int, doom : Int) extends BaseFactionAction(implicit g => "", implicit g => {
    val qm = Overlays.imageSource("question-mark")
    val label = card./(c => c.name).|(uc.name)
    val p = s""""${label.replace('\\'.toString, '\\'.toString + '\\'.toString)}"""".replace('"'.toString, "&quot;")
    val paid = $((power > 0).??(power.power), (doom > 0).??(doom.doom)).but("").some./(_.mkString(" + ")).|("free")
    "<div class=sbdiv>" +
        uc.styled(self) + " (" + paid + ")" +
        s"""<img class=explain src="${qm}" onclick="event.stopPropagation(); onExternalClick(${p})" onpointerover="onExternalOver(${p})" onpointerout="onExternalOut(${p})" />""" +
    "</div>"
})

// Energy Nexus as standard pre-battle (variant option)
case class EnergyNexusPreBattleAction(self : Faction) extends OptionFactionAction(EnergyNexus) with PreBattleQuestion

// WW
case class HowlPreBattleAction(self : Faction) extends OptionFactionAction(Howl) with PreBattleQuestion
case class HowlUnitAction(self : Faction, ur : UnitRef) extends ForcedAction
case class HowlAction(self : Faction, ur : UnitRef, r : Region) extends ForcedAction

// FM: Terrifying Shriek (Pre-Battle with Bone Sculptor)
case class TerrifyingShriekPreBattleAction(self : Faction) extends OptionFactionAction(TerrifyingShriek) with PreBattleQuestion
case class TerrifyingShriekUnitAction(self : Faction, ur : UnitRef) extends ForcedAction
case class TerrifyingShriekRetreatAction(self : Faction, ur : UnitRef, r : Region) extends ForcedAction

case class EternalPayAction(self : Faction, u : UnitRef, result : BattleRoll) extends ForcedAction

case class BerserkergangAction(self : Faction, n : Int, u : UnitRef) extends ForcedAction

case class CannibalismAction(self : Faction, r : Region, uc : UnitClass) extends BaseFactionAction("Spawn with " + Cannibalism + " in " + r, uc.styled(self))

// OW
case class ChannelPowerAction(self : Faction, n : Int) extends BaseFactionAction(ChannelPower, "Reroll " + n + " " + (n > 1).?("Misses").|("Miss").styled("miss") + " for " + 1.power)

case class MillionFavoredOnesAction(self : Faction, r : Region, uc : UnitClass, nw : $[UnitClass]) extends BaseFactionAction(MillionFavoredOnes, uc.styled(self) + " in " + r + " to " + ((nw.num > 1).?("" + nw.num + " " + nw(0).plural).|(nw(0).name)).styled(self))
case class MillionFavoredOnesXAction(self : Faction, r : Region, u : UnitRef, nw : $[UnitClass]) extends ForcedAction

// AN
case class UnholyGroundAction(self : Faction, o : Faction, cr : Region) extends ForcedAction
case class UnholyGroundSkipAction(self : Faction) extends ForcedAction
case class UnholyGroundEliminateAction(self : Faction, f : Faction, ur : UnitRef) extends ForcedAction

// Independent Great Old Ones
case class CosmicUnityPreBattleAction(self : Faction) extends OptionFactionAction(CosmicUnity.styled(self)) with PreBattleQuestion
case class CosmicUnityAction(self : Faction, ur : UnitRef) extends ForcedAction

// Neutral Spellbooks
case class ShrivelingPreBattleAction(self : Faction) extends OptionFactionAction(Shriveling) with PreBattleQuestion
case class ShrivelingAction(self : Faction, ur : UnitRef) extends ForcedAction


trait BattleImplicits {
    implicit class BattleFactionEx(f : Faction) {
        def opponent(implicit battle : Battle) : Faction =
            f match {
                case f if f == battle.attacker => battle.defender
                case f if f == battle.defender => battle.attacker
                case _ => throw new Error("faction " + f.name + " is not a side in the battle")
            }

    }

    implicit def factionToSide(f : Faction)(implicit battle : Battle) : Side =
        f match {
            case f if f == battle.attacker => battle.attackers
            case f if f == battle.defender => battle.defenders
            // Non-battle faction (e.g. Penguin owner, Mind Parasite controller) —
            // return attacker side as fallback to prevent crash
            case _ => battle.attackers
        }

}


class Side(private val self : Faction, var forces : $[UnitFigure], var str : Int, var rolls : $[BattleRoll], var effects : $[BattleSpellbook])(implicit val game : Game) {
    def tag(s : BattleSpellbook) = effects.has(s)
    def add(s : BattleSpellbook) { effects :+= s }
    def remove(s : BattleSpellbook) { effects = effects.but(s) }
    def count(s : BattleSpellbook) = effects.count(s)
    var bloodthirstUsed : Int = 0
    var cthughaCombatBonus : Int = 0
    var savageryBonus : Int = 0
}

class Battle(val arena : Region, val attacker : Faction, val defender : Faction, val effect : |[Spellbook])(implicit val game : Game) {
    implicit val battle : Battle = this

    val attackers = new Side(attacker, $, 0, $, $)
    val defenders = new Side(defender, $, 0, $, $)

    val sides = $(attacker, defender)

    var phase : BattlePhase = AzathothCombatDiePhase

    var exempted : $[UnitFigure] = $
    // Albino Penguins: track original owner for post-battle return
    var penguinOriginalOwner : Map[UnitRef, Faction] = Map()
    // Quachil Uttaus: track units already processed by Dust to Dust (ES chosen)
    var dustToDustProcessed : $[Faction] = $
    // Elder Shoggoth: track sides that already used Prime Cause this battle (1 replacement max)
    var primeCauseUsed : $[Faction] = $
    // Cthugha: track sides that already saw the Fire Vampires prompt this battle
    // (so Done/Skip properly advances past the phase instead of re-offering the same units)
    var fireVampiresUsed : $[Faction] = $
    // Dhole: track sides that already triggered Planetary Destruction (prevents re-trigger on proceed)
    var dholePlanetaryProcessed : $[Faction] = $
    // Azathoth: track whether Azathoth received a kill this battle (Daemon Sultan absorbed it).
    // If so, Azathoth cannot also be assigned a pain in the same battle.
    var azathothReceivedKill : Boolean = false
    var azathothNeedsKillRoll : Boolean = false

    // Colour Out of Space (CS) Insanity: whether a Meteorite/Globule was in the arena
    // BEFORE this battle's kills are resolved. Captured at BattleStart because Insanity's
    // check runs at BattleEnd, after EliminatePhase has already removed any Meteorite/Globule
    // that was itself killed this battle — re-checking the board live at BattleEnd wrongly
    // sees no trigger unit when the trigger unit was the one that died, silently skipping the
    // whole power even though a Meteorite/Globule genuinely was present when the kills landed.
    var csInsanityMeteorOrGlobulePresent : Boolean = false

    // Round 8 Bug 45: flag preventing the post-battle Cyclopean Gaze hook from
    // re-firing each time the battle re-enters PostBattlePhase. After CG completes,
    // it calls proceed() which resumes the battle from PostBattlePhase, which would
    // otherwise hit the CG hook again with the same Ghatanothoa/Revenant sources.
    var fbCyclopeanGazeFiredThisBattle : Boolean = false
    // Chronophage: factions that fired a pre-battle MOVE power this battle (Seek &
    // Destroy, Static Accumulator) — arms the Hound-join pre-battle offer. And the
    // factions whose Hound has already joined, so the offer is shown at most once.
    var houndPreBattleMoveArmed : $[Faction] = $
    var houndJoinedThisBattle : $[Faction] = $
    // Dunwich: factions that have already used Wizard "Magician" this battle (one muster per battle).
    var magicianMusteredThisBattle : $[Faction] = $
    // Cat from Neptune: The Final Ritual — factions that have already resolved this post-battle
    var theFinalRitualResolvedThisBattle : $[Faction] = $
    // Post-battle Chronophage: powers that move a unit MID-battle (e.g. Necrophagy) arm this;
    // the Hound teleport offer fires after the battle is fully resolved (at BattleEnd).
    var houndPostBattleMoveArmed : $[Faction] = $
    var zagazigSkipped : Boolean = false
    var tbAutotomyOffered : Boolean = false
    var tbAutotomyUsed : Boolean = false
    // Autotomy grants 1 Elder Sign per Segment in the pool. The count must be taken
    // AFTER all Kills are assigned this battle (a Segment killed by normal kill
    // assignment also lands in the pool), so the grant is deferred to TBAutotomyPhase.
    var tbAutotomyESGranted : Boolean = false
    // Crawling Chaos Madness controlling TB's pain-retreats: TB is asked once per
    // battle whether the enemy may use Subterrane (Mantle/tentacle adjacency) when
    // choosing where TB's pained units retreat. Offered guards the one-time prompt;
    // Consent records TB's answer (default false = enemy limited to normal adjacency).
    var tbSubterranePainOffered : Boolean = false
    var tbSubterranePainConsent : Boolean = false

    // Faceless Blight (FBE): once-per-battle guard so the Distributed Death offer
    // (Post-Kill-assignment, §3.14.3) is not re-presented when AllKillsAssignedPhase
    // is re-entered after the player chooses N.
    var fbeDistributedDeathOffered : Boolean = false

    // Faceless Blight (FBE): once-per-battle guard so Byagoona's "Overlord of Death"
    // innate result-swap offer (v17, PostRoll "before results are Assigned", §1.8) is
    // presented only once per entry to PostRoll. The swap itself loops via its own
    // re-offer in perform (fbeOfferOverlordSwap), not by re-entering PostRoll.
    var fbeOverlordSwapOffered : Boolean = false

    // Faceless Blight (FBE): Grinning Ghouls (Shapestealing identifier, v16,
    // Pre-Battle, §1.10 SB3) — the enemy UnitClass FBE chose this battle, used by
    // the Post-Battle check (place a Fungal Thrall if a Unit of that type was
    // Killed). None until FBE actually picks a type; Skip/no-offer leaves it None.
    var fbeGrinningGhoulsChosenType : Option[UnitClass] = None
    var fbeGrinningGhoulsOffered : Boolean = false

    // Kill/Pain assignment order for THIS battle. Standard CW is attacker-first.
    // Decided exactly once, at the AssignDefenderKills entry, via a recorded
    // BattleAssignOrderAction so that games recorded under the older defender-first
    // flow (which carry no such marker) keep replaying defender-first unchanged.
    var assignOrderDecided : Boolean = false
    var assignAttackerFirst : Boolean = false

    // Faceless Blight (FBE): Units whose assigned Kill was cancelled by Distributed
    // Death this Battle. The Kill was still APPLIED (only its effect was prevented),
    // so later phases that reward an enemy for Killing a GOO — e.g. Crawling Chaos's
    // Harbinger — must still fire on these Units even though their health has been
    // reset to Spared(Alive) before those phases run.
    var fbeDistributedDeathPrevented : $[UnitRef] = $

    // Colour Out of Space (CS) Insanity — resolution-time reflection (owner ruling 2026-09-01,
    // replaces the old BattleEnd redirect blocks). In a region containing a CS Meteorite or
    // Globule, any combat result a faction ROLLS that it cannot land on an enemy unit (because
    // the enemy ran out of units able to take that result) reflects back onto that same rolling
    // faction's OWN units — a surplus Kill eliminates one of its units, a surplus Pain forces
    // one of its units to retreat. CS itself is IMMUNE: its own overflow is never reflected.
    //
    // REPLAY SAFETY: reflection is fully DERIVED (no interactive prompt, no new recorded
    // action) so it stays in sync with games recorded before this rule existed. An earlier
    // interactive design (owner picks the retreat destination) hard-crashed replay of any such
    // game: it injected a retreat prompt mid-battle that the recorded stream had no action to
    // answer. Instead: reflected Kills are auto-assigned onto the rolling faction's cheapest own
    // units at EliminatePhase (eliminated by the existing loop). Reflected Pains are SELECTED at
    // MadnessPhase (while health is still intact — before the retreat phase resets it) and their
    // forced retreat is DEFERRED to PostBattlePhase, after the attacker's own recorded retreats,
    // to a deterministic destination — so it neither disturbs recorded retreat destinations nor
    // needs a prompt. Guard flags make each reflection run once even if its phase re-enters. The
    // Reflected counters feed Firstborn's Augury below so reflected (now-applied) Kills are not
    // ALSO banked as "unapplied".
    var csInsanityDidReflectKills : Boolean = false
    var csInsanityDidReflectPains : Boolean = false
    var csInsanityAtkKillsReflected : Int = 0
    var csInsanityDefKillsReflected : Int = 0
    // Rolling faction's own units selected (at MadnessPhase) to be force-retreated by reflected
    // surplus Pains; the actual retreat happens at PostBattlePhase (see above). Only populated on
    // the LEGACY (pre-fold, un-armed) path — empty when the fold is armed.
    var csInsanityReflectedRetreatUnits : $[UnitFigure] = $
    // Fold path (current design): each rolling side's unassignable overflow is added to that same
    // side's normal assignKills/assignPains pool, so the roller assigns it to units of its choice
    // (reflected Kills eliminate normally at EliminatePhase; reflected Pains retreat via the normal
    // retreat phase). Armed only for fold-era battles (marker present / live), keeping pre-fold
    // recordings on the legacy auto-reflect path for byte-identical replay. Decided-once per side.
    var csInsanityKillFoldDecided : Boolean = false
    var csInsanityKillFoldArmed : Boolean = false
    var csInsanityPainFoldDecided : Boolean = false
    var csInsanityPainFoldArmed : Boolean = false
    // XSS Distant Thunderclap: excess Pains XSS added to its own pool (r_x2d3rp7l)
    var xssThunderclapPains : Int = 0
    var csInsanityFoldAtkKills : Int = 0
    var csInsanityFoldDefKills : Int = 0
    var csInsanityFoldAtkPains : Int = 0
    var csInsanityFoldDefPains : Int = 0
    def csInsanityFoldedKills(s : Faction) : Int = if (s == attacker) csInsanityFoldAtkKills else if (s == defender) csInsanityFoldDefKills else 0
    def csInsanityFoldedPains(s : Faction) : Int = if (s == attacker) csInsanityFoldAtkPains else if (s == defender) csInsanityFoldDefPains else 0
    // Vermiculite Hypertrophy converts a Pain landing on an Excrescence straight to a Kill, so
    // the unit's health no longer reads as Pained and assignedPains() can't see it anymore. Track
    // each conversion here so anything counting "how many Pains have already landed" still counts
    // it — otherwise that same Pain result looks unassigned and gets asked for again.
    var csVermiculitePainsConverted : Int = 0

    def exempt(u : UnitFigure) {
        exempted :+= u
        sides.foreach(_.forces :-= u)
    }

    // Dreamlands. The Bhole and the Zoogs are nobody's enemy and nobody plays them, so
    // nothing may ask them, pay them or take them over.
    def versusBhole(s : Faction) : Boolean = s.opponent == BholeFaction
    def versusZoogs(s : Faction) : Boolean = s.opponent == ZoogFaction
    def versusWild(s : Faction) : Boolean = DreamlandsExpansion.wild(s.opponent)
    // Who answers for a side: whoever is Battling the Zoogs answers for them.
    def answers(s : Faction) : Faction = if (s == ZoogFaction) s.opponent else s
    // The Bhole took a Pain: it goes to the Vale of Pnath, so its opponent may not retreat there.
    var bholePained : Boolean = false
    // Sphinx Worshippers: Pains on the Hybrid Mummy Eliminated for Mummies Curse
    var swMummyPains : Int = 0
    // Pains the Zoogs took, and how many of these go back to their opponent. The rest go to the
    // Ghouls that came with Necrophagy when The Black Goat is not a side of this Battle.
    var zoogPainsTaken : Int = 0
    var zoogPainsReflected : Int = 0
    var zoogGhouls : $[UnitRef] = $
    var zoogGhoulPains : Int = 0

    var eliminated : $[UnitFigure] = $
    var eliminatedByDice : $[UnitFigure] = $
    // Yuggoth Phase 2 (The Watcher): kills already landed on it THIS Battle instance —
    // battle-scoped only (never serialized), reset fresh by `new Battle(...)` every time,
    // same idiom as cthughaCombatBonus/savageryBonus on Side above. Used purely so the
    // generic assignKills loop (canAssignKills/assignedKills below) terminates correctly;
    // the actual persistent Doom-Track position (game.watcherPosition, the real state
    // that must survive undo/replay) is decremented live in assignKill, once per Kill.
    var watcherKillsThisBattle : Int = 0
    // TT Fulmination: total combat kills (both sides) captured at EliminatePhase, before the
    // eliminate loop clears killed units from forces. Read at PostBattlePhase (too late to
    // recount there — forces are already empty, which awarded 0 ES for a 7-kill battle).
    var ttFulminationKillCount : Int = 0

    // Who caused each elimination in this Battle, for "Killed or Eliminated by You" effects
    // (BB Carnivore). eliminate(u) credits the unit's Battle opponent (dice Kills, Devour,
    // Berserkergang, Abduct's victim, nowhere to retreat, ...). A unit its own faction
    // removes (Abduct's Nightgaunt, Absorb, Needs Affection, Mummies Curse) goes through
    // eliminateBy(u, u.faction) so no enemy is credited for it.
    var eliminationCause : Map[UnitRef, Faction] = Map()
    def eliminatedBy(f : Faction) : $[UnitFigure] = eliminated.%(u => eliminationCause.get(u.ref) == Some(f))

    def eliminateBy(u : UnitFigure, by : Faction) {
        val ref = u.ref
        eliminate(u)
        eliminationCause += ref -> by
    }

    // Baphomet's Fury: true if Torment keeps this Unit from its Battle opponent
    def furySpares(u : UnitFigure) : Boolean =
        sides.has(u.faction) && game.tiFuryFilter(u.faction.opponent, $(u)).none

    def eliminate(u : UnitFigure) {
        if (u.faction == attacker) eliminationCause += u.ref -> defender
        else if (u.faction == defender) eliminationCause += u.ref -> attacker
        else eliminationCause -= u.ref
        exempt(u)
        eliminated :+= u
        game.eliminate(u)
        game.sbrKillSatisfy(u.faction, LoseUnitInBattle, "Lose " + u.short + " in battle", u)
    }

    def retreat(u : UnitFigure, r : Region) = {
        val origin = u.region
        val wasPained = u.health == Pained
        game.fbSuppressCGForPlacement = true
        u.region = r
        game.fbSuppressCGForPlacement = false
        u.onGate = false
        u.add(Retreated)
        u.health = Alive
        // Sphinx Worshippers (SW): Kidnapped units follow Queen Nitokris automatically,
        // including when she is Pained and retreats ("moved/ pained with Queen Nitokris").
        if (u.faction == SW && u.uclass == QueenNitokris)
            SWExpansion.followKidnapped(origin, r, wasPained.?("moved/pained to").|("moved to"))
    }

    def assignedKills(unit : UnitFigure) : Int =
        // Yuggoth (The Watcher): tracked via a dedicated battle-scoped counter, not
        // via its UnitHealth (it absorbs many Kills across its 0-12 Token range, not
        // just one/two like a normal unit's Alive/DoubleHP states can express).
        if (unit.uclass == TheWatcherUnit) watcherKillsThisBattle
        else if (unit.uclass == AzathothIGOO && azathothReceivedKill && unit.health != Killed) 1
        else unit.health match {
            case Killed => 1
            case DoubleHP(Killed, Killed) => 2
            case DoubleHP(Killed, _) => 1
            case DoubleHP(_, Killed) => 1
            case _ => 0
        }

    def canAssignKills(unit : UnitFigure) : Int =
        // Yuggoth (The Watcher): remaining capacity = its CURRENT live Doom-Track
        // position (game.watcherPosition is decremented immediately, once per actual
        // Kill, inside assignKill below — so this already reflects any Kills already
        // landed earlier in this same Battle). Once it hits 0 the unit is marked
        // Killed (below) and reports 0 capacity from then on.
        if (unit.uclass == TheWatcherUnit) (if (unit.health == Killed) 0 else game.watcherPosition)
        // Hound of Tindalos: Angles of Time — cannot be assigned a Kill
        else if (unit.uclass == HoundOfTindalos) 0
        else if (unit.uclass == AzathothIGOO && azathothReceivedKill) 0
        // Tribulation (DGT) God's Hand: DGT units in Death's Area ignore Kills
        else if (game.setup.has(DGT) && unit.faction == DGT && DGT.has(GodsHand) &&
                 DGT.at(unit.region).exists(_.uclass == Death)) 0
        // Tribulation v16 (TRB) God's Hand (Pale Rider back side): TRB Units in Death's Area
        // cannot be assigned Kills.
        else if (game.setup.has(TRB) && TRBExpansion.godsHandProtects(unit)) 0
        // PRM Mother's Aid: Ycgn'àgnnisssz cannot be assigned combat results while controlled by an enemy
        else if (unit.uclass == Ycgnagnnisssz && game.prmYcgnaTemporaryController.isDefined && game.prmYcgnaTemporaryController.get != unit.faction) 0
        else unit.health match {
            case DoubleHP(Killed, Killed) => 0
            case DoubleHP(Killed, _) => 1
            case DoubleHP(_, Killed) => 1
            case DoubleHP(_, _) => 2
            case Alive => 1
            case _ => 0
        }

    def assignKill(unit : UnitFigure) {
        // Yuggoth (The Watcher) — I1/I2: each actual Kill moves its Token down 1 on
        // the Doom Track (live, persistent — survives past this Battle). Once the
        // Token reaches 0 mark it Killed so the generic EliminatePhase sweep removes
        // it via the normal eliminate() path (YuggothExpansion.eliminate resets it
        // back to Asleep/12 there, per I5).
        if (unit.uclass == TheWatcherUnit) {
            watcherKillsThisBattle += 1
            game.watcherKillsThisBattle += 1
            game.watcherPosition = max(0, game.watcherPosition - 1)
            log("The Watcher".styled("nt") + ": Kill lands — Token now at", game.watcherPosition)
            if (game.watcherPosition <= 0)
                unit.health = Killed
            return
        }
        // Hound of Tindalos: should never reach here — canAssignKills returns 0
        // If somehow reached, log error (Angles of Time prevents Kill assignment entirely)
        if (unit.uclass == HoundOfTindalos) {
            log("ERROR: Kill assigned to Hound of Tindalos — Angles of Time should prevent this")
            return
        }
        if (unit.uclass == AzathothIGOO && azathothReceivedKill) return
        // Azathoth IGOO: Daemon Sultan — roll 1d6, lower glyph position instead of Kill
        // Elder Thing suppresses Daemon Sultan — Azathoth "can be killed with one kill result"
        if (unit.uclass == AzathothIGOO && ElderThingMindControl.suppresses(unit)) {
            log("Daemon Sultan".styled("nt"), "blocked by", "Elder Thing".styled("nt"), "—", "Azathoth".styled(unit.faction), "can be killed normally")
        }
        if (unit.uclass == AzathothIGOO && !ElderThingMindControl.suppresses(unit)) {
            azathothReceivedKill = true
            // If replaying an old game (next action isn't AzathothDaemonSultanKillRollAction),
            // do inline roll for backward compat. Otherwise set flag for hard roll via RollD6.
            if (game.nextReplayActionHint.exists(h => !h.contains("AzathothDaemonSultanKillRoll"))) {
                val roll = (1::2::3::4::5::6).shuffleSeed(game.azathothGlyphPosition * 7 + 31).first
                game.azathothGlyphPosition -= roll
                log("Azathoth Daemon Sultan".styled("nt") + ":", "Azathoth".styled(unit.faction), "hit — rolled", s"$roll, glyph now at", game.azathothGlyphPosition)
                if (game.azathothGlyphPosition <= 0) {
                    game.azathothGlyphPosition = 0
                    log("Azathoth".styled(unit.faction), "glyph reached 0 — eliminated!")
                    unit.health = Killed
                }
            }
            else {
                azathothNeedsKillRoll = true
            }
            return
        }
        unit.health = unit.health match {
            case Killed => log("ERROR - Assign KILL to KILLED"); Killed
            case Spared(_) => log("ERROR - Assign KILL to SPARED"); Killed
            case DoubleHP(Killed, Killed) => log("ERROR - Assign KILL to DBL-KILLED"); Killed
            case DoubleHP(Killed, _) => DoubleHP(Killed, Killed)
            case DoubleHP(_, Killed) => log("ERROR - Assign KILL to HALF-PAINED"); DoubleHP(Killed, Killed)
            case DoubleHP(Pained, _) => log("ERROR - Assign KILL to HALF-PAINED"); DoubleHP(Pained, Killed)
            case DoubleHP(_, Pained) => DoubleHP(Killed, Pained)
            case DoubleHP(Alive, Alive) => DoubleHP(Killed, Alive)
            case Pained => log("ERROR - Assign KILL to PAINED"); Killed
            case Alive => Killed
        }
    }

    def assignedPains(unit : UnitFigure) : Int =
        unit.health match {
            case Pained => 1
            case DoubleHP(Pained, Pained) => 2
            case DoubleHP(Pained, _) => 1
            case DoubleHP(_, Pained) => 1
            case _ => 0
        }

    def canAssignPains(unit : UnitFigure) : Int =
        // Yuggoth (The Watcher) — I1: immune to ALL Pain. A Pain landing on it is
        // simply wasted (never converted to a Kill, unlike the old guide/spec text).
        if (unit.uclass == TheWatcherUnit) 0
        // Azathoth: if it already received a kill this battle (Daemon Sultan absorbed it),
        // it cannot also be assigned a pain in the same battle.
        else if (unit.uclass == AzathothIGOO && azathothReceivedKill) 0
        // Cathedrals cannot be assigned a Pain
        else if (unit.uclass == Cathedral) 0
        // PRM Mother's Aid: Ycgn'àgnnisssz cannot be assigned combat results while controlled by an enemy
        else if (unit.uclass == Ycgnagnnisssz && game.prmYcgnaTemporaryController.isDefined && game.prmYcgnaTemporaryController.get != unit.faction) 0
        // Yuggoth: Brain Cylinders cannot be assigned Pain results (per spec; they also don't
        // prevent Pains from landing on other units in their Area, which is handled elsewhere).
        else if (unit.uclass == BrainCylinderCultist) 0
        else unit.health match {
            case DoubleHP(Alive, Alive) => 2
            case DoubleHP(Alive, _) => 1
            case DoubleHP(_, Alive) => 1
            case Alive => 1
            case _ => 0
        }

    def assignPain(unit : UnitFigure) {
        // Colour Out of Space (CS) Vermiculite Hypertrophy: once active, Effervescent
        // Excrescences are killed by pains instead of being pained (and cannot be moved,
        // enforced separately in FactionCS's canMove/canBeMoved).
        if (unit.uclass == EffervescentExcrescence && CS.can(VermiculiteHypertrophy)) {
            log(EffervescentExcrescence.styled(CS), "assigned", Pain, "— converted to", Kill, "(" + VermiculiteHypertrophy.styled(CS) + ")")
            csVermiculitePainsConverted += 1
            assignKill(unit)
            println("TRACE_VERM before eliminate: ref=" + unit.ref + " region=" + unit.region + " health=" + unit.health)
            // Pains are assigned in AssignDefenderPains/AssignAttackerPains, which run AFTER
            // EliminatePhase's one-time removal sweep (see BattlePhase order above) — so a Pain
            // converted to a Kill here would never actually be removed from the map. Eliminate
            // it immediately via the same eliminate() every other Kill uses at EliminatePhase.
            if (unit.health == Killed && furySpares(unit).not) eliminate(unit)
            println("TRACE_VERM after eliminate: ref=" + unit.ref + " region=" + unit.region + " health=" + unit.health + " tagEliminated=" + unit.tag(Eliminated))
            return
        }
        if (unit.uclass == BholeUnit)
            bholePained = true
         unit.health = unit.health match {
            case Killed => log("ERROR - Assign PAIN to KILLED"); Pained
            case Spared(_) => log("ERROR - Assign PAIN to SPARED"); Killed
            case Pained => log("ERROR - Assign PAIN to PAINED"); Pained
            case DoubleHP(Killed, Killed) => log("ERROR - Assign PAIN to DBL-KILLED"); Pained
            case DoubleHP(Pained, Killed) => log("ERROR - Assign PAIN to PAINED-KILLED"); Pained
            case DoubleHP(Killed, Pained) => log("ERROR - Assign PAIN to KILLED-PAINED"); Pained
            case DoubleHP(Pained, Pained) => log("ERROR - Assign PAIN to DBL-PAINED"); Pained
            case DoubleHP(Killed, Alive) => DoubleHP(Killed, Pained)
            case DoubleHP(Alive, Killed) => DoubleHP(Pained, Killed)
            case DoubleHP(Pained, Alive) => DoubleHP(Pained, Pained)
            case DoubleHP(Alive, Pained) => DoubleHP(Pained, Pained)
            case DoubleHP(Alive, Alive) => DoubleHP(Pained, Alive)
            case Alive => Pained
        }
    }

    def prebattle(s : Faction, next : BattlePhase) : Continue = {
        // REPLAY SAFETY: a later rule/exemption change (e.g. a newly added combat
        // exemption) can make a side that fought normally when a game was first played
        // come up empty on replay under today's code. Ending the battle here changes what
        // the next recorded action means and desyncs replay ("unknown continue on ...").
        // If the replay's next hint is an ordinary battle-continuation action, the old
        // game actually continued with that side simply rolling zero dice — so honor that
        // instead of ending the battle early.
        // At the defender's step, an attacker's "Done" (it leads to DefenderPreBattle) belongs to the NEXT
        // Battle: this one ended here, for example because the only Unit hid itself (Invisibility).
        val replayExpectsContinue = game.nextReplayActionHint.exists(h =>
            (h.startsWith("PreBattleDoneAction") && (next == DefenderPreBattle || h.contains("DefenderPreBattle").not)) ||
            h.startsWith("BattleRollAction") || h.startsWith("CthughaCombatChoose"))

        if ((attackers.forces.none || defenders.forces.none) && !replayExpectsContinue) {
            if (attackers.forces.none)
                log(attacker, "had no units remaining")

            if (defenders.forces.none)
                log(defender, "had no units remaining")

            checkKillSpellbooks(attacker)
            checkKillSpellbooks(defender)

            sides.foreach { s =>
                s.forces.foreach(_.remove(Absorbed))
                s.forces.foreach(_.remove(Invised))
            }

            return jump(PostBattlePhase)
        }

        // Dreamlands: the Bhole and the Zoogs have nothing to do before a Battle.
        if (DreamlandsExpansion.wild(s))
            return jump(next)

        var options : $[FactionAction] = $

        // Elder Thing Mind Control: suppress Devour if Cthulhu shares area with enemy Elder Thing
        if (s.has(Devour) && s.tag(Devour).not && s.forces(Cthulhu).any && s.opponent.forces.vulnerable.any && !s.forces(Cthulhu).exists(u => ElderThingMindControl.suppresses(u)))
            options :+= DevourPreBattleAction(s)

        if (s.can(Shriveling) && s.tag(Shriveling).not && s.opponent.forces.vulnerable.any)
            options :+= ShrivelingPreBattleAction(s)

        if (s.can(Absorb) && s.forces(Shoggoth).any && s.forces.vulnerable.num > 1)
            options :+= AbsorbPreBattleAction(s)

        if (s.can(Howl) && s.tag(Howl).not && s.forces(Wendigo).any && s.opponent.forces.%(_.canBeMoved).any)
            options :+= HowlPreBattleAction(s)

        if (s.can(Abduct) && s.forces(Nightgaunt).any && s.opponent.forces.vulnerable.any)
            options :+= AbductPreBattleAction(s)

        // Seek and Destroy moves Hunting Horrors INTO the battle. Blocked when the
        // battle is on the Moon (moving a unit TO the Moon is forbidden); Horrors
        // already on the Moon fight normally without being "moved" in.
        if (s.can(SeekAndDestroy) && arena != BB.moon && s.all(HuntingHorror).%(_.region != arena).any)
            options :+= SeekAndDestroyPreBattleAction(s)

        if (s.can(Invisibility) && s.forces(FlyingPolyp).not(Invised).any)
            options :+= InvisibilityPreBattleAction(s)

        if (s.can(DemandSacrifice) && s.tag(DemandSacrifice).not && s.opponent.tag(KillsArePains).not && s.opponent != TheWatcherFaction && versusWild(s).not)
            if (game.options.has(DemandTsathoggua).?(s.forces(Tsathoggua).any).|(s.has(Tsathoggua)))
                options :+= DemandSacrificePreBattleAction(s)

        // Chronophage (Hound of Tindalos): if self fired a pre-battle MOVE power this
        // battle (Seek & Destroy or Static Accumulator), offer to teleport its Hound into
        // the battle — Gate→Gate, so only when the arena is a Gate area and the Hound is
        // currently in a (different) Gate area. Offered at most once per battle.
        if (houndPreBattleMoveArmed.has(s) && !houndJoinedThisBattle.has(s) &&
            s.loyaltyCards.has(HoundOfTindalosCard) &&
            HoundOfTindalosGates.has(arena) &&
            s.allInPlay.%(u => u.uclass == HoundOfTindalos && u.region != arena && HoundOfTindalosGates.has(u.region)).any)
            options :+= HoundJoinBattleAction(s)

        // Dunwich: Wizard Whateley "Magician" — if a controlled Wizard is in this battle and the
        // owner hasn't yet mustered this battle, offer the muster entry (one use per battle).
        if (s.loyaltyCards.has(WizardWhateleyCard) && s.forces(WizardWhateley).any && !magicianMusteredThisBattle.has(s) && game.magicianMusterOffers(s).any)
            options :+= MagicianMainAction(s)

        // Energy Nexus pre-battle: Sleeper may interrupt this battle to take a full turn.
        // Fires before EVERY battle, evaluated PER REGION at the moment this arena's
        // pre-battle menu is built, so a Wizard present here — including one pained into a
        // not-yet-fought Grasping Dead region — offers the interrupt. Presented as an explicit
        // menu option alongside Demand Sacrifice; selecting it routes to a full SL turn and the
        // battle resumes at PreRoll (see the EnergyNexusPreBattleAction handler). The batch-time
        // queue interrupt (Game.ProceedBattlesAction) still pre-empts arenas it covers by jumping
        // straight to PreRoll, so this option only surfaces for arenas that interrupt missed.
        if ((s.can(EnergyNexus) || s.can(EnergyNexusPB)) && s.at(arena)(Wizard).any && game.nexed.none)
            options :+= EnergyNexusPreBattleAction(s)

        // Fiendish Spawn (DS alternate V2) — pre-battle, requires Avatar Antithesis in battle, a Monster or
        // Acolyte in pool, and a non-zero count (half of 8 minus the Azathoth marker, rounded up)
        if (s.can(FiendishSpawn) && s.tag(FiendishSpawn).not && s.forces(AvatarAntithesis).any && DS.fiendishSpawnPool(s).any && DS.fiendishSpawnCount > 0)
            options :+= FiendishSpawnPreBattleAction(s)

        // Round 8 Bug 40: also check facedown state for IGOO spellbooks
        // Bug fix Oct 2026: Watcher immune to GOO-targeting abilities
        if (s.can(CosmicUnity) && s.tag(CosmicUnity).not && s.forces(Daoloth).any && s.opponent.forces.goos.any && !s.forces(Daoloth).exists(u => ElderThingMindControl.suppresses(u)) && s.opponent != TheWatcherFaction)
            options :+= CosmicUnityPreBattleAction(s)

        // Log blocked abilities (Elder Thing or Moonbeast)
        if (s.forces(Cthulhu).any && s.forces(Cthulhu).exists(u => ElderThingMindControl.suppresses(u)))
            log(s, "Devour".styled("nt"), "blocked by", "Elder Thing".styled("nt"))
        if (s.forces(Daoloth).any && s.forces(Daoloth).exists(u => ElderThingMindControl.suppresses(u)))
            log(s, "Cosmic Unity".styled("nt"), "blocked by", "Elder Thing".styled("nt"))
        if (s.forces(Hastur).any && s.forces(Hastur).exists(u => ElderThingMindControl.suppresses(u)))
            log(s, "Vengeance".styled("nt"), "blocked by", "Elder Thing".styled("nt"))
        if (s.forces(RhanTegoth).any && s.forces(RhanTegoth).exists(u => ElderThingMindControl.suppresses(u)))
            log(s, "Eternal".styled("nt"), "blocked by", "Elder Thing".styled("nt"))

        // TT Terror: if TT has Proto-Shoggoths in battle and has Terror spellbook, offer pre-battle choice
        if (s == TT && s.can(TerrorSB) && !s.tag(TTReduceEnemyCombat) && !s.tag(TTBoostOwnCombat) && s.forces(ProtoShoggoth).any)
            options :+= TTTerrorPreBattleAction(TT)

        if (s == BB && s.can(Zagazig) && !s.tag(Zagazig) && s.forces.%(_.uclass == CatFromMars).any) {
            options :+= ZagazigUseAction(s)
            options :+= ZagazigSkipAction(s)
        }

        // Bubastis (BB): Savagery — pre-battle pay 1 Power for +4 strength per CatFromSaturn (task 3.10.3/3.14.3)
        if (s == BB && s.can(Savagery) && !s.tag(Savagery) && s.forces.%(_.uclass == CatFromSaturn).any && s.power >= 1) {
            options :+= SavageryUseAction(s)
            options :+= SavagerySkipAction(s)
        }

        // Faceless Blight (FBE): Grinning Ghouls (Shapestealing identifier, v16,
        // Pre-Battle, §1.10 SB3). Offer once per battle if FBE has the SB and an
        // enemy Unit is present; FBE picks an enemy UnitClass, and if a Unit of
        // that type is Killed this battle, a Fungal Thrall is placed Post-Battle
        // (see PostBattlePhase handler below).
        if (s == FBE && s.can(Shapestealing) && !fbeGrinningGhoulsOffered && s.opponent.forces.any && versusBhole(s).not) {
            fbeGrinningGhoulsOffered = true
            options :+= GrinningGhoulsPreBattleAction(FBE)
            options :+= GrinningGhoulsSkipAction(FBE)
        }

        // Xyrious Storm (XSS): Static Accumulator (Pre-Battle, §1.10 SB2).
        // If Petrichor is Present (in the Battle Area) and there are XSS Units in
        // an adjacent Area, offer to pull up to 4 Cost worth of Units into the battle.
        if (s == XSS && s.can(StaticAccumulator) && s.tag(StaticAccumulator).not &&
            s.forces.%(_.uclass == Petrichor).any &&
            game.board.connected(arena).%(r => s.at(r).any).any) {
            options :+= StaticAccumulatorPreBattleMainAction(XSS)
            options :+= StaticAccumulatorSkipAction(XSS)
        }

        // Fleshmason (FM): Terrifying Shriek (Pre-Battle with Bone Sculptor).
        // If FM has Terrifying Shriek, a Screaming Wall is in the battle, and a Bone Sculptor
        // is present, add 1 Pain to the enemy pre-battle (automatic, not a menu).
        if (s == FM && s.can(TerrifyingShriek) && !s.oncePerAction.has(TerrifyingShriek) &&
            FMExpansion.hasScreamingWall(arena)(game) &&
            s.forces.%(_.uclass == BoneSculptor).any) {
            // With Bone Sculptor present, Terrifying Shriek forces retreat of enemy units
            val enemy = if (s == attacker) defender else attacker
            val retreatableUnits = enemy.forces.%(_.canBeMoved)
            if (retreatableUnits.any) {
                options :+= TerrifyingShriekPreBattleAction(s)
            }
        }

        // Sphinx Worshippers (SW) — Life from Death (Pre-Battle, side B of the dual-power SB6).
        // Offer if SW has the SB and has a Hybrid Mummy in this battle. Using it sets
        // game.swLifeFromDeathUsedThisBattle, which blocks Mummies Curse later in THIS same
        // battle (design's explicit mutual exclusion) — cleared at battle-end.
        if (s == SW && s.can(MummiesCurse) && !game.swLifeFromDeathUsedThisBattle && s.forces.%(_.uclass == HybridMummy).any)
            options :+= SWLifeFromDeathMainAction(SW)

        // Cat from Mercury — Needs Affection (Pre-Battle): if a Cat from Mercury is in battle,
        // the owner can replace one or more of their Monsters with Acolytes from pool.
        if (s.loyaltyCards.has(CatFromMercuryCard) && s.forces.%(_.uclass == CatFromMercury).any &&
            s.forces.%(_.uclass.utype == Monster).any && s.pool(Acolyte).any)
            options :+= NeedsAffectionPreBattleAction(s)

        Ask(s).list(options).add(PreBattleDoneAction(s, next))
    }

    def preroll(s : Faction) {
        val side = if (s == attacker) attackers else defenders
        // Cthugha combat bonus is a pre-battle choice not included in neutralStrength
        // Use side.forces (battle-local) not s.forces (global) — Shapestealing et al modify side.forces only
        val str = s.strength(side.forces, s.opponent) + side.cthughaCombatBonus + side.savageryBonus

        if (str != s.str) {
            log(s, "strength", (str > s.str).?("increased").|("decreased"), "to", str.str)
            s.str = str
        }

        // Safety: Albino Penguins -2 per penguin
        val penguinCount = side.forces.%(_.uclass == AlbinoPenguins).num
        if (penguinCount > 0 && s.str > 0) {
            val withoutPenguins = s.strength(side.forces.%(_.uclass != AlbinoPenguins), s.opponent) + side.cthughaCombatBonus + side.savageryBonus
            val expected = withoutPenguins + penguinCount * -2
            if (s.str != expected && s.str == withoutPenguins) {
                s.str = math.max(0, expected)
                log(s, "Laughingstock".styled("nt") + ": strength adjusted to", s.str.str, "(", penguinCount, "Penguin".s(penguinCount), "-2 each)")
            }
        }

        // Safety: Servitor of the Outer Gods -1 per servitor
        val servitorCount = side.forces.%(_.uclass == ServitorUnit).num
        if (servitorCount > 0 && s.str > 0) {
            val withoutServitors = s.strength(side.forces.%(_.uclass != ServitorUnit), s.opponent) + side.cthughaCombatBonus + side.savageryBonus
            val expected = withoutServitors + servitorCount * -1
            if (s.str != expected && s.str == withoutServitors) {
                s.str = math.max(0, expected)
                log(s, "Servitor of the Outer Gods".styled("nt") + ": strength adjusted to", s.str.str, "(", servitorCount, "Servitor".s(servitorCount), "-1 each)")
            }
        }

        // Elder Thing Mind Control: suppress GOO special abilities
        if (s.has(Harbinger) && side.forces(Nyarlathotep).any && !side.forces(Nyarlathotep).exists(u => ElderThingMindControl.suppresses(u)))
            s.add(Harbinger)
        else if (s.has(Harbinger) && !s.has(Harbinger) && game.moonbeastOnSpellbook.values.exists(t => t._1 == s && t._2 == Harbinger))
            log(s, Harbinger.styled(s), "blocked by", "Moonbeast".styled("nt"))

        // Bastet is an ElderGod, a subclass of GOO, so she counts as an enemy GOO here:
        // Emissary (Nyarlathotep "survives the kill") must NOT activate when she is present.
        // Use .isGOO (== GOO || == ElderGod) rather than the bare == GOO check. HB targeted fix 2026-08-18.
        if (s.can(Emissary) && side.forces(Nyarlathotep).any && s.opponent.forces.%(u => u.uclass.isGOO || (u.uclass == Cathedral && AN.can(HolyGround))).none)
            s.add(Emissary)
        else if (s.has(Emissary) && !s.can(Emissary) && side.forces(Nyarlathotep).any && game.moonbeastOnSpellbook.values.exists(t => t._1 == s && t._2 == Emissary))
            log(s, Emissary.styled(s), "blocked by", "Moonbeast".styled("nt"))

        if (s.has(Vengeance) && side.forces(Hastur).any && !side.forces(Hastur).exists(u => ElderThingMindControl.suppresses(u)))
            s.add(Vengeance)
        else if (s.has(Vengeance) && !s.has(Vengeance) && side.forces(Hastur).any && game.moonbeastOnSpellbook.values.exists(t => t._1 == s && t._2 == Vengeance))
            log(s, Vengeance.styled(s), "blocked by", "Moonbeast".styled("nt"))

        if (s.can(ChannelPower))
            s.add(ChannelPower)

        if (s.has(Eternal) && side.forces(RhanTegoth).any && !side.forces(RhanTegoth).exists(u => ElderThingMindControl.suppresses(u)))
            s.add(Eternal)
        else if (s.has(Eternal) && !s.has(Eternal) && side.forces(RhanTegoth).any && game.moonbeastOnSpellbook.values.exists(t => t._1 == s && t._2 == Eternal))
            log(s, Eternal.styled(s), "blocked by", "Moonbeast".styled("nt"))

        if (s.can(Regenerate) && side.forces(Starspawn).any)
            s.add(Regenerate)

        if (s.can(MillionFavoredOnes))
            s.add(MillionFavoredOnes)

        if (s.has(UnholyGround))
            s.add(UnholyGround)

        // TT Terror: apply Proto-Shoggoth combat modifier
        val ttSide = if (attacker == TT) attackers else if (defender == TT) defenders else null
        val ttOppSide = if (attacker == TT) defenders else if (defender == TT) attackers else null
        if (ttSide != null) {
            val n = ttSide.forces(ProtoShoggoth).not(Zeroed).num
            if (ttSide.tag(TTBoostOwnCombat) && s == TT)
                s.str = s.str + n
            if (ttSide.tag(TTReduceEnemyCombat) && s != TT && ttOppSide != null)
                s.str = math.max(0, s.str - n)
        }
    }

    def postroll(s : Faction) {
        s.forces.foreach(_.remove(Absorbed))
        s.forces.foreach(_.remove(Invised))

        if (s.tag(Regenerate))
            s.forces(Starspawn).foreach(_.health = DoubleHP(Alive, Alive))

        if (s.tag(KillsArePains)) {
            if (s.rolls.exists(_ == Kill)) {
                s.rolls = s.rolls./(_.useIf(_ == Kill)(_ => Pain))
            }
        }
    }

    def assigner(s : Faction) : Faction =
        if (s.opponent.tag(Vengeance))
            s.opponent
        else
        if (s.neutral)
            s.opponent
        else
            s

    def assignKills(s : Faction, next : BattlePhase) : Continue = {
        // CS Insanity fold: when armed, add this side's own unassignable Kill overflow to its pool
        // so it assigns those reflected Kills to units of its choice (eliminated normally below).
        val kills = s.opponent.rolls.count(_ == Kill) + csInsanityKillFoldArmed.??(csInsanityFoldedKills(s))
        val assigned = s.forces./(assignedKills).sum
        val canAssign = s.forces./(canAssignKills).sum

        if (kills <= assigned)
            return BattleProceedAction(next)

        if (kills >= assigned + canAssign) {
            s.forces.foreach(u => 1.to(canAssignKills(u)).foreach(_ => assignKill(u)))
            if (azathothNeedsKillRoll) {
                azathothNeedsKillRoll = false
                val azUnit = s.forces.%(_.uclass == AzathothIGOO).head
                if (game.nextReplayActionHint.exists(h => !h.contains("AzathothDaemonSultanKillRoll"))) {
                    val roll = (1::2::3::4::5::6).shuffleSeed(game.azathothGlyphPosition * 7 + 31).first
                    game.azathothGlyphPosition -= roll
                    log("Azathoth Daemon Sultan".styled("nt") + ":", "Azathoth".styled(azUnit.faction), "hit — rolled", s"$roll, glyph now at", game.azathothGlyphPosition)
                    if (game.azathothGlyphPosition <= 0) {
                        game.azathothGlyphPosition = 0
                        log("Azathoth".styled(azUnit.faction), "glyph reached 0 — eliminated!")
                        azUnit.health = Killed
                    }
                }
                else {
                    return RollD6(_ => "Daemon Sultan — roll for Azathoth glyph reduction", roll => AzathothDaemonSultanKillRollAction(azUnit.faction, roll))
                }
            }
            return DelayedContinue(100, Then(BattleProceedAction(next)))
        }

        // Dreamlands: Zoogs are all alike, so there is nothing to choose.
        if (s == ZoogFaction) {
            s.forces.%(u => canAssignKills(u) > 0).take(kills - assigned).foreach(assignKill)
            return DelayedContinue(100, Then(BattleProceedAction(next)))
        }

        val f = assigner(s)

        if (f != s && assigned == 0 && s.real)
            log(f, "assigned kills with", Vengeance)

        return DelayedContinue(50, Ask(f, s.forces.%(u => canAssignKills(u) > 0).sortP./(u => AssignKillAction(f, kills - assigned, s, u))))
    }

    // Dreamlands: each Pain Eliminates a Zoog, which is not a Kill, and Pains the other side.
    // Pains added by Necrophagy are reflected onto The Black Goat.
    def painZoogs(pains : Int, next : BattlePhase) : Continue = {
        val hit = ZoogFaction.forces.%(_.health == Alive).take(pains - zoogPainsTaken)

        if (hit.none)
            return BattleProceedAction(next)

        zoogPainsTaken += hit.num

        val direct = min(hit.num, pains - zoogGhouls.num)
        zoogPainsReflected += direct
        zoogGhoulPains += hit.num - direct

        log(hit.num.styled("highlight"), "Zoog".s(hit.num).styled("nt"), (hit.num == 1).?("was").|("were"), "Eliminated".styled("kill"), "by", Pain.toString + ",", "reflecting", hit.num.styled("highlight"), "Pain".s(hit.num).styled("pain"))

        hit.foreach { u =>
            exempt(u)
            game.eliminate(u)
        }

        DelayedContinue(100, Then(BattleProceedAction(next)))
    }

    def assignPains(s : Faction, next : BattlePhase) : Continue = {
        if (s == TB && tbAutotomyUsed)
            return BattleProceedAction(next)

        // CS Insanity fold: when armed, add this side's own unassignable Pain overflow to its pool
        // so it assigns those reflected Pains to units of its choice (retreat via normal phase).
        val pains = s.opponent.rolls.count(_ == Pain) + csInsanityPainFoldArmed.??(csInsanityFoldedPains(s)) + (s == XSS).??(xssThunderclapPains) + versusZoogs(s).??(zoogPainsReflected)
        val assigned = s.forces./(assignedPains).sum + (s == CS).??(csVermiculitePainsConverted) + (s == SW).??(swMummyPains)
        val canAssign = s.forces./(canAssignPains).sum

        if (s == ZoogFaction)
            return painZoogs(pains, next)

        if (pains <= assigned)
            return BattleProceedAction(next)

        // CS Insanity: when reflected Pains have been folded into this side's own pool, always
        // route through the interactive prompt (below) even if the pool now meets or exceeds its
        // remaining unit capacity — the player must place its own reflected Pains by hand rather
        // than have them silently auto-applied. The auto-apply branch still runs once no assignable
        // unit remains (canAssign == 0), so the sequence terminates cleanly with any true excess lost.
        // CS-gated: no effect on any non-reflection pain assignment.
        val csReflectInteractive = csInsanityPainFoldArmed && csInsanityFoldedPains(s) > 0 && canAssign > 0

        if (pains >= assigned + canAssign && !csReflectInteractive) {
            s.forces.foreach(u => 1.to(canAssignPains(u)).foreach(_ => assignPain(u)))
            return DelayedContinue(100, Then(BattleProceedAction(next)))
        }

        val f = assigner(s)

        if (f != s && assigned == 0 && s.real)
            log(f, "assigned pains with", Vengeance)

        return DelayedContinue(50, Ask(f, s.forces.%(u => canAssignPains(u) > 0).sortP./(u => AssignPainAction(f, pains - assigned, s, u))))
    }

    // CS Insanity FOLD (current design): compute each rolling side's unassignable overflow BEFORE
    // assignment (Kills before AssignDefenderKills; Pains at NecrophagyPhase) using the opponent's
    // remaining CAPACITY, and stash it per side. assignKills/assignPains then add the stashed value
    // to that same side's pool, so the roller assigns its own overflow to units of its choice via
    // the normal AssignKill/AssignPainAction prompts. capacity == eventual "landed" whenever the
    // opponent saturates (which it does once rolled >= capacity), so overflow == the legacy
    // rolled-landed count. No-op unless CS is in the game with Insanity and a Meteorite/Globule was
    // in the arena; CS's own overflow is never reflected.
    def csInsanityComputeFold(isKill : Boolean) {
        if (!(factions.has(CS) && CS.can(Insanity) && csInsanityMeteorOrGlobulePresent)) return

        $(attacker, defender).foreach { roller =>
            if (roller != CS && DreamlandsExpansion.wild(roller).not) {
                val rolled = roller.rolls.count(_ == (if (isKill) Kill else Pain))
                val capacity =
                    if (isKill) roller.opponent.forces./(canAssignKills).sum
                    else        roller.opponent.forces./(canAssignPains).sum + (roller.opponent == CS).??(csVermiculitePainsConverted)
                val overflow = max(0, rolled - capacity)

                if (isKill) {
                    if (roller == attacker) csInsanityFoldAtkKills = overflow else csInsanityFoldDefKills = overflow
                    // Firstborn Augury (BattleEnd) subtracts these so overflow Kills that now land on
                    // the roller's OWN units are not also banked as "unapplied" surplus.
                    if (roller == attacker) csInsanityAtkKillsReflected = overflow else csInsanityDefKillsReflected = overflow
                }
                else {
                    if (roller == attacker) csInsanityFoldAtkPains = overflow else csInsanityFoldDefPains = overflow
                }
            }
        }
    }

    // CS Insanity: reflect each rolling side's UNASSIGNABLE results back onto its OWN units.
    // isKill=true handles Kills (called from EliminatePhase, before the elimination loop): the
    // rolling faction's cheapest own units are auto-killed and eliminated by the existing loop.
    // isKill=false handles Pains (called from MadnessPhase): the rolling faction's cheapest own
    // units are SELECTED here and queued in csInsanityReflectedRetreatUnits; their forced
    // retreat is deferred to PostBattlePhase (see the instance-var comment for the replay-safety
    // rationale — everything here is derived, no interactive prompt). Runs once per result-type
    // per battle (guarded by the did-reflect flags). No-op unless CS is in the game with
    // Insanity and a Meteorite/Globule was in the arena; CS's own overflow is never reflected.
    def csInsanityReflect(isKill : Boolean) {
        if (isKill) { if (csInsanityDidReflectKills) return; csInsanityDidReflectKills = true }
        else        { if (csInsanityDidReflectPains) return; csInsanityDidReflectPains = true }

        if (!(factions.has(CS) && CS.can(Insanity) && csInsanityMeteorOrGlobulePresent)) return

        $(attacker, defender).foreach { roller =>
            if (roller != CS && DreamlandsExpansion.wild(roller).not) {
                val rolled = roller.rolls.count(_ == (if (isKill) Kill else Pain))
                val landed =
                    if (isKill) roller.opponent.forces./(assignedKills).sum
                    else        roller.opponent.forces./(assignedPains).sum + (roller.opponent == CS).??(csVermiculitePainsConverted)
                var overflow = max(0, rolled - landed)

                if (isKill) {
                    var applied = 0
                    var hit : $[UnitFigure] = $
                    roller.forces.sortBy(_.uclass.cost).foreach { u =>
                        while (overflow > 0 && canAssignKills(u) > 0) {
                            assignKill(u)
                            overflow -= 1
                            applied += 1
                            hit :+= u
                        }
                    }
                    if (applied > 0) {
                        log(CS, Insanity.styled(CS) + ": reflected", applied, "unassignable Kill" + (applied > 1).?("s").|(""), "onto", roller.full + "'s own units in", arena)
                        // Explicit per-unit confirmation (mirrors the Pain path's retreat lines). The
                        // actual removal happens in the elimination loop just below (health == Killed);
                        // a unit only half-killed (DoubleHP) survives and is logged as wounded.
                        hit.distinct.foreach { u =>
                            if (u.health == Killed)
                                log(Insanity.styled(CS) + ":", u.faction.full, u.short, "eliminated (reflected Kill)")
                            else
                                log(Insanity.styled(CS) + ":", u.faction.full, u.short, "wounded (reflected Kill)")
                        }
                        if (roller == attacker) csInsanityAtkKillsReflected += applied
                        else                    csInsanityDefKillsReflected += applied
                    }
                }
                else {
                    var remaining = overflow
                    var selected : $[UnitFigure] = $
                    roller.forces.%(u => canAssignPains(u) > 0).sortBy(_.uclass.cost).foreach { u =>
                        if (remaining > 0) { selected :+= u; remaining -= 1 }
                    }
                    if (selected.any) {
                        csInsanityReflectedRetreatUnits ++= selected
                        log(CS, Insanity.styled(CS) + ": reflected", selected.num, "unassignable Pain" + (selected.num > 1).?("s").|(""), "onto", roller.full + "'s own units in", arena, "(forced to retreat)")
                    }
                }
            }
        }
    }

    def retreater(s : Faction) : Faction = {
        factions.%(_.can(Madness)).starting | {
            if (s.neutral)
                s.opponent
            else
                s
        }
    }

    def retreat(s : Faction) : Continue = {
        val refugees = s.forces.%(u => u.health == Pained && !game.swKidnapped.has(u.ref))

        if (refugees.none)
            return proceed()

        // Dreamlands: a Pain always sends the Bhole to the Vale of Pnath, whatever is there and
        // whoever has Madness. If it is already there, the Pain is ignored.
        if (s == BholeFaction) {
            val home = game.board.bholeStartArea.get
            refugees.foreach { u =>
                if (u.region == home) {
                    u.health = Alive
                    log(u, "ignored the", Pain, "in", home)
                }
                else {
                    retreat(u, home)
                    log(u, "went back to", home)
                }
            }
            return proceed()
        }

        // Dreamlands: a Zoog left Pained by an ability (Fire Vampires).
        if (s == ZoogFaction) {
            refugees.foreach { u =>
                log(u, "was", "Eliminated".styled("kill"), "by a", Pain)
                exempt(u)
                game.eliminate(u)
            }
            return proceed()
        }

        // Crawling Chaos Madness: when an enemy controls the retreat of TB's own
        // pained units, TB decides whether the enemy may use Subterrane (the Mantle /
        // tentacle adjacency) as a retreat destination. Ask once per battle, and only
        // when the Mantle would actually be a candidate here (this area touches the
        // Mantle or is a tentacle area). If TB declines, the enemy is limited to the
        // normal adjacent areas.
        if (s == TB && retreater(s) != TB && game.tbMantleInPlay && TB.has(Subterrane) && !tbSubterranePainOffered) {
            val tentacleAreas = TB.onMap(Tentacle)./(_.region).distinct
            // Owner ruling (2026-08-20): never prompt when the battle Area is one of
            // the nominated Mantle-adjacent Areas (tbMantleAreas) — retreat there is
            // already normal-adjacent, so consent is moot. Always prompt when the
            // battle Area IS the Mantle itself. In any other Area, prompt only if a
            // TB Tentacle occupies that Area right now (at pain-resolution time).
            val mantleRelevant =
                if (arena == TB.mantle) true
                else if (game.tbMantleAreas.has(arena)) false
                else tentacleAreas.has(arena)
            if (mantleRelevant) {
                tbSubterranePainOffered = true
                return Ask(TB).add(TBSubterranePainUseAction(TB)).add(TBSubterranePainSkipAction(TB))
            }
        }

        if (s.can(Oleaginous)) {
            val oleagPained = refugees.%(u => u.uclass == Glaaki || u.uclass == DeepTendril)
            if (oleagPained.any) {
                val u = oleagPained.first
                val destinations = arena.connected
                if (destinations.any)
                    return Ask(s).each(destinations)(r => OleaginousRetreatAction(TS, u, r))
            }
        }

        val moonDest = (s == BB && arena != BB.moon).??($(BB.moon))
        // Guide §2.6c: "The moon is adjacent to all regions." Pain-retreat FROM a
        // Moon battle therefore expands destinations to every map area where the
        // opponent has no unit (the Moon has no ordinary connectedForRetreat set).
        // AN.unitsAt drops a still-Building AN Cathedral: it is not a Unit and must
        // not block a retreat (no-op for every other faction).
        val moonRetreatDests = (arena == BB.moon).??(areas.%(r => AN.unitsAt(s.opponent, r).none))
        // Subterrane / Mantle pain-retreat edges (TB units only). Bidirectional: from
        // the Mantle out to burrow & tentacle areas, AND from a burrow/tentacle area
        // back to the Mantle. Previously only the Mantle-out direction was offered, so
        // a TB unit pained in a tentacle area could not retreat to the Mantle even
        // though Subterrane makes that area adjacent to the Mantle.
        // Gated on TB being the one choosing its own units' retreat: when an enemy
        // controls the retreat via Crawling Chaos Madness the Mantle is withheld
        // unless TB consented above (tbSubterranePainConsent), and neutral units never reach it.
        // EXCEPTION: when the battle Area is itself one of the nominated Mantle-adjacent
        // Areas (game.tbMantleAreas), the consent ask above is skipped entirely as moot
        // (owner ruling 2026-08-20: "retreat there is already normal-adjacent"), so this
        // must count as allowed too — otherwise skipping the ask silently loses the Mantle
        // option instead of granting it. Bug reported live: game woqplpnbjkvtyzrp, Crawling
        // Chaos Madness active, battle in a nominated Mantle-adjacent Area (South America);
        // "to Mantle" showed as a normal-adjacency destination but was not actually offered.
        // The consent gate above governs only TB's OWN pained units (whether an enemy
        // controlling TB's retreat via Crawling Chaos Madness may use the Mantle on
        // TB's behalf). It has no bearing on a different faction retreating its own
        // units. Section 1.2 of the guide: "The Mantle is a Land Area, adjacent to all
        // Areas it touches" — that base geometry is universal (mirrors moonRetreatDests
        // above, which is likewise open to any faction retreating from the Moon), unlike
        // Subterrane's Tentacle-Area edge, which the guide states is "for your Units
        // only" (TB-only) and stays gated below. Bug reported live: game
        // dndskdbnvndlfezw ("Break through Lunacy"), Alt Ancients pained in MantleHold
        // had zero retreat destinations offered — North Atlantic, a nominated
        // tbMantleAreas member, was wrongly never added because the whole mantleDest
        // block (including the TB-only-in-name-but-universal-in-practice base edge)
        // was hard-gated to s == TB below.
        // The base nominated-Area edge must never be gated at all, even for TB's own
        // units under Madness: it is universal map geometry, not a Subterrane benefit.
        // Only the Tentacle-Area shortcut (genuinely TB-only, genuinely a Subterrane
        // bonus) stays behind the consent check. Bug reported live: game "Desperation
        // against Eternity" (admin row 1023), battle fought IN the Mantle itself with
        // Crawling Chaos's Madness controlling TB's retreat; TB declined Subterrane
        // consent and the whole mantleDest block — including the nominated-Area edge —
        // was wrongly zeroed, producing a false "nowhere to retreat" elimination.
        val tentacleAreas = (s == TB && TB.has(Subterrane)).??(TB.onMap(Tentacle)./(_.region).distinct)
        val tentacleShortcutAllowed = s != TB || retreater(s) == TB || tbSubterranePainConsent || game.tbMantleAreas.has(arena)
        val gatedTentacleAreas = tentacleShortcutAllowed.??(tentacleAreas)
        val mantleDest : $[Region] = game.tbMantleInPlay.?? {
            if (arena == TB.mantle) (game.tbMantleAreas ++ gatedTentacleAreas).distinct
            else if (game.tbMantleAreas.has(arena)) $(TB.mantle)
            else if (tentacleShortcutAllowed && tentacleAreas.has(arena)) $(TB.mantle)
            else $
        }
        // A still-Building AN Cathedral is NOT a Unit, so it must not disqualify a
        // retreat destination. Live bug (game mffwyagoreishbqg, action 1063): GC
        // Starspawn pained in North Atlantic could not retreat to West Africa, whose
        // only AN presence was a Cathedral with no Holy Ground. AN.unitsAt is a
        // strict no-op for every other faction (and once Holy Ground is earned).
        val standardDest = (arena.connectedForRetreat ++ mantleDest).%(r => AN.unitsAt(s.opponent, r).none)

        // Xyrious Storm v18: Whirlwind's Land-to-Sea retreat expansion is gone
        // (the spellbook became Katabatic Winds, an Ongoing 0-Power trigger).
        // Dreamlands: not to the Vale of Pnath if the Bhole is Pained there as well.
        val destinations = (standardDest ++ moonDest ++ moonRetreatDests).distinct.%!(r => bholePained && game.board.bholeStartArea.has(r))

        // DGT White Rider: enemy units in Pestilence's Area cannot retreat out
        val dgtRetreatBlocked = if (game.setup.has(DGT) && s != DGT && DGT.has(WhiteRider)) {
            val pestilenceArea = DGT.units.%(_.uclass == Pestilence)./(_.region).headOption
            pestilenceArea.exists(_ == arena)  // Block retreat only if battle is IN Pestilence's area
        } else false

        // Tribulation v16 (TRB) White Rider: same shape of effect as DGT's above, unrelated
        // faction/design — own guard, own unit class (TRBPestilence).
        val trbRetreatBlocked = if (game.setup.has(TRB) && s != TRB && TRBExpansion.front(TRBWhiteRider)) {
            val trbPestilenceArea = TRB.units.%(_.uclass == TRBPestilence)./(_.region).headOption
            trbPestilenceArea.exists(_ == arena)
        } else false

        val finalDestinations : $[Region] = if (dgtRetreatBlocked || trbRetreatBlocked) $ else destinations

        val chooser : Faction = retreater(s)

        if (finalDestinations.none)
            Ask(s).each(refugees.sortA)(u => EliminateNoWayAction(s, u).as(u)("Nowhere to retreat, a pained unit is eliminated"))
        else
        if (finalDestinations.num == 1) {
            val r = finalDestinations.only

            refugees.foreach(u => retreat(u, r))

            log(refugees./(_.short).mkString(", "), "retreated to", r)

            proceed()
        }
        else
        if (refugees.num == 1 || s.forces.tag(Retreated).any) {
            // TB Subterrane tentacle-last rule (see RetreatSeparatelyAction below for the
            // original fix and full rationale): that fix only covered the FIRST unit sent
            // back in a multi-unit separate retreat. Every subsequent retreat in the same
            // battle lands here instead (this branch fires once ANY unit has already
            // retreated, via s.forces.tag(Retreated).any) and previously just took
            // refugees.first with no Tentacle check — so a Tentacle could still leave before
            // a later non-Tentacle unit, exactly reproducing the bug the original fix was
            // meant to prevent. Apply the same non-Tentacle-first rule here too.
            val u = if (s == TB && TB.has(Subterrane) && refugees.exists(_.uclass == Tentacle) && refugees.exists(_.uclass != Tentacle))
                refugees.%(_.uclass != Tentacle).first
            else
                refugees.first
            // finalDestinations already includes the Moon-is-adjacent-to-all pain set
            // and honours the DGT/TRB White Rider retreat block for every unit type.
            val validDest : $[Region] = finalDestinations
            if (validDest.none)
                Ask(s).each($(u))(u2 => EliminateNoWayAction(s, u2).as(u2)("Nowhere to retreat, a pained unit is eliminated"))
            else
                Ask(chooser).each(validDest)(d => RetreatUnitAction(chooser, u, d).as(d)("Retreat", u, "to"))
        }
        else
            Ask(chooser).each(finalDestinations)(d => RetreatAllAction(chooser, s, d)).add(RetreatSeparatelyAction(chooser, s, finalDestinations))
    }

    def checkKillSpellbooks(s : Faction) {
        if (s.needs(KillDevour1) || s.needs(KillDevour2)) {
            var devoured = s.count(Devour)
            // Oct 2026: count Watcher kills separately (Watcher isn't in opponent.forces)
            // The Kill that ends the Watcher also marks it Killed, so only the counter is used for it
            var kills = if (s.opponent == TheWatcherFaction) game.watcherKillsThisBattle else s.opponent.forces.count(_.health == Killed)

            if (devoured + kills >= 2) {
                if (s.needs(KillDevour2)) {
                    if (kills >= 2) {
                        s.satisfy(KillDevour2, "Kill two enemy units in a battle")
                        kills -= 2
                    }
                    else {
                        s.satisfy(KillDevour2, "Kill and Devour two enemy units in a battle")
                        devoured -= 1
                        kills -= 1
                    }
                }
            }

            if (devoured + kills >= 1) {
                if (s.needs(KillDevour1)) {
                    if (devoured == 1) {
                        s.satisfy(KillDevour1, "Devour an enemy unit in a battle")
                        devoured -= 1
                    }
                    else {
                        s.satisfy(KillDevour1, "Kill an enemy unit in a battle")
                        kills -= 1
                    }
                }
            }
        }

        // Cthugha Firestorm: "Kill an enemy GOO in Battle"
        // HIGH-2 revised: ElderGod (Bastet) counts as GOO for this trigger per spec §1.3.
        if (s.has(Cthugha) && s.upgrades.has(Firestorm).not) {
            val killedGOOs = s.opponent.forces.%(u => (u.uclass.isGOO || (u.uclass == Cathedral && AN.can(HolyGround))) && u.health == Killed)
            if (killedGOOs.any) {
                s.upgrades :+= Firestorm
                s.log("gained", Firestorm.styled(s), "for killing enemy GOO with", Cthugha.styled(s))
            }
        }
    }

    def checkByatisSpellbook(s : Faction) : Unit = {
        if (s.upgrades.has(GodOfForgetfulness).not)
            s.forces(Byatis).foreach { u =>
                if (u.health != Killed && s.opponent.forces.exists(_.health == Killed)) {
                    s.upgrades :+= GodOfForgetfulness

                    log(s, "gained", GodOfForgetfulness.styled(s), "for", Byatis.styled(s))
                }
            }
    }

    def checkDaolothSpellbook() : Unit = {
        factions.foreach { f =>
            if (f.upgrades.has(Interdimensional).not && f.has(Daoloth)) {
                if (sides.exists(s => s.forces.exists(u => u.goo && u.health == Killed))) {
                    f.upgrades :+= Interdimensional

                    log(f, "gained", Interdimensional.styled(f), "for", Daoloth.styled(f))
                }
            }
        }
    }

    def jump(bp : BattlePhase) : Continue = {
        phase = bp
        proceed()
    }

    def proceed() : Continue = {
        phase match {
            case AzathothCombatDiePhase =>
                if (sides.has(DS) && sides.exists(_.at(arena).%(_.uclass == AvatarSynthesis).any))
                    return RollD6(_ => "Roll Azathoth die for " + AvatarSynthesis.styled(DS) + " combat", roll => AzathothCombatDieRollAction(DS, roll))
                jump(LaughingstockPhase)

            case LaughingstockPhase =>
                // Albino Penguins Laughingstock:
                // Choice to involve penguins or not, then which penguins from which region
                // Done exits entirely. Cancel goes back to main choice.
                // Penguins may battle on the Moon. The Moon is Bubastis's home region:
                // only BB-owned units may be SENT there. So when BB owns the Penguins it
                // CAN move them into a Moon battle; a non-BB owner may only involve
                // Penguins already on the Moon (it cannot move Penguins in from other
                // regions). This mirrors the general rule that any neutral unit (monster/
                // terror/IGOO/loyalty-card unit) owned by BB is free to go to the Moon,
                // including via its special power.
                factions.%(f => f.loyaltyCards.has(AlbinoPenguinsCard)).foreach { owner =>
                    // Moving a Penguin TO the Moon is allowed only when BB owns it.
                    val blockedFromMoon = arena == BB.moon && owner != BB
                    val penguinsElsewhere = blockedFromMoon.?($).|(owner.allInPlay.%(_.uclass == AlbinoPenguins).%(_.region != arena))
                    if (penguinsElsewhere.any) {
                        return Ask(owner)
                            .each(penguinsElsewhere)(u => LaughingstockMoveAction(owner, u.ref))
                            .add(LaughingstockDoneAction(owner))
                    }
                    // Penguins in arena but not yet assigned to a side (owner NOT in battle)
                    if (!sides.has(owner)) {
                        val unassigned = owner.allInPlay.%(_.uclass == AlbinoPenguins).%(_.region == arena).%(u => !penguinOriginalOwner.contains(u.ref))
                        if (unassigned.any) {
                            return Ask(owner)
                                .add(LaughingstockSideAction(owner, attacker))
                                .add(LaughingstockSideAction(owner, defender))
                        }
                    }
                }
                jump(BattleStart)

            case BattleStart =>
                // Colour Out of Space (CS) Insanity: snapshot Meteorite/Globule presence now,
                // before any kills are rolled/applied — see field comment on
                // csInsanityMeteorOrGlobulePresent for why this can't be re-checked at BattleEnd.
                if (factions.has(CS))
                    csInsanityMeteorOrGlobulePresent = CS.at(arena).%(u => u.uclass == Meteorite || u.uclass == LuminousGlobule).any

                // Oct 2026: reset Watcher kill counter at battle start
                game.watcherKillsThisBattle = 0

                // PRM: Ycgn'àgnnisssz is an Attacker in a Battle
                if (factions.has(PRM) && attacker == PRM) {
                    if (PRM.at(arena).%(u => u.uclass.isGOO && u.uclass == Ycgnagnnisssz).any)
                        PRM.satisfy(YcgnaAttackerInBattleReq, "Ycgn'àgnnisssz is an Attacker in a Battle")
                }

                if (attacker.hasAllSB.not)
                    attacker.acted = true

                attacker.forces = attacker.at(arena)
                defender.forces = defender.at(arena)

                // Sphinx Worshippers (SW): Kidnapped units lie sideways and are exempt from
                // Battle entirely (including abilities), even though they are SW-controlled.
                if (factions.has(SW)) {
                    attacker.forces = attacker.forces.%(u => !game.swKidnapped.has(u.ref))
                    defender.forces = defender.forces.%(u => !game.swKidnapped.has(u.ref))
                }

                // Colour Out of Space (CS) Excrescences fight for their CONTROLLER, not their
                // physical faction. An Effervescent Excrescence is ALWAYS physically a CS unit
                // (the figures come from and return to CS's pool — see CSExpansion.excrescenceOwner),
                // but per Chromatic Perversion one sitting in a Prismatic Well controlled by another
                // faction is OWNED by that faction, and that ownership changes hands throughout the
                // game as Wells convert/revert. attacker/defender.forces above grabbed only each
                // side's OWN physical units, so a controlled Excrescence was left off BOTH sides
                // (its controller is battling but the unit is physically CS — e.g. a Corrupted
                // Rending battle CS itself is not even in) or wrongly sat on CS's side (CS is
                // battling but no longer controls it). Reassign every Excrescence in the arena to
                // the side of its derived owner; if that owner is not one of the two battling
                // factions the Excrescence takes no part.
                CS.at(arena).%(_.uclass == EffervescentExcrescence).not(Zeroed).foreach { u =>
                    val owner = CSExpansion.excrescenceOwner(u)
                    sides.foreach(s => (s : Side).forces = (s : Side).forces.but(u))
                    if (sides.has(owner)) {
                        (owner : Side).forces :+= u
                        if (owner != CS)
                            log(u.uclass.styled(owner), "in", arena, "fights for", owner.full, "(controls the", "Prismatic Well".styled(CS) + ")")
                    }
                }

                // REPLAY SAFETY (same pattern as prebattle()'s own guard above): a later
                // rule/exemption change can leave a side with no units in the arena on
                // replay even though it genuinely had units when the game was first
                // played (e.g. an earlier power's retreat/removal behavior changed since
                // this game was recorded). Ending the battle here changes what the next
                // recorded action means and desyncs replay ("no active battle" cascading
                // into an eventual uncaught crash). If replay's next hint is an ordinary
                // battle-continuation action, honor the old recorded path instead of
                // ending the battle early — same as prebattle() already does.
                val battleStartReplayExpectsContinue = game.nextReplayActionHint.exists(h =>
                    h.startsWith("PreBattleDoneAction") || h.startsWith("BattleRollAction") || h.startsWith("CthughaCombatChoose"))

                if (attacker.forces.none && !battleStartReplayExpectsContinue) {
                    log("No attackers left to battle")

                    return jump(PostBattlePhase)
                }

                if (defender.forces.none && !battleStartReplayExpectsContinue) {
                    log("No defenders left to battle")

                    return jump(PostBattlePhase)
                }

                // Ghatanothoa IGOO Mummify: mummified cultists "do not participate in Battle"
                // (rules card). attacker/defender.forces above grab EVERY unit in the arena,
                // which wrongly included laid-down mummified cultists — so they counted toward
                // combat strength and could be rolled for / assigned casualties. Exempt them from
                // both sides here, mirroring the Grasping Dead exemption just below. exempt()
                // removes the unit from its side's forces without eliminating it, so the cultist
                // stays in the region (laid on its side) and is neither a combatant nor a
                // casualty — exactly as the rules require. Re-check for an empty side afterwards
                // in case every unit on a side was mummified.
                if (game.mummifiedCultists.any) {
                    sides.foreach { s =>
                        s.forces.%(u => game.mummifiedCultists.has(u.ref)).foreach { u =>
                            log(u.uclass.styled(u.faction), "in", arena, "is Mummified and does not participate in Battle")
                            exempt(u)
                        }
                    }
                    if (attacker.forces.none && !battleStartReplayExpectsContinue) {
                        log("No attackers left to battle")
                        return jump(PostBattlePhase)
                    }
                    if (defender.forces.none && !battleStartReplayExpectsContinue) {
                        log("No defenders left to battle")
                        return jump(PostBattlePhase)
                    }
                }

                // Dunwich Lavinia "Bride of the Old Ones": if she shared an Area with any GOO
                // at the start of the Action (game.laviniaBrideActive snapshot), she is immune
                // to Kills, Pains, and Eliminations for the whole Action. Reuse the CC
                // Invisibility idiom — exempt() drops her from both sides' forces so no combat
                // or casualty path can touch her; the miniature stays in the arena. The flag is
                // read fresh at each BattleStart, so every battle within a multi-battle action
                // (e.g. From Below) is protected.
                if (game.laviniaBrideActive) {
                    sides.foreach { s =>
                        s.forces.%(_.uclass == LaviniaWhateley).foreach { u =>
                            log(LaviniaWhateley.styled(u.faction), "in", arena, "is protected by", "Bride of the Old Ones".styled("nt"), "and does not participate in Battle")
                            exempt(u)
                        }
                    }
                    if (attacker.forces.none && !battleStartReplayExpectsContinue) {
                        log("No attackers left to battle")
                        return jump(PostBattlePhase)
                    }
                    if (defender.forces.none && !battleStartReplayExpectsContinue) {
                        log("No defenders left to battle")
                        return jump(PostBattlePhase)
                    }
                }

                // The Ancients Holy Ground: a Cathedral is a BUILDING, not a Unit, until Holy
                // Ground is earned (and even then only counts as a GOO Unit in the Action Phase,
                // per the card). attacker/defender.forces above grab EVERY figure in the arena,
                // which wrongly pulled Cathedrals in as phantom combatants for the original
                // Ancients and for alt Ancients before Holy Ground. Exempt them from both sides
                // here whenever they don't currently count as a Unit — mirroring the Mummify /
                // Grasping Dead exemptions above — so a Building-state Cathedral is neither a
                // combatant nor a casualty and simply stays in the area. Re-check for an empty
                // side afterwards in case a side's only figure was a Cathedral.
                if (AN.cathedralCountsAsUnit.not && sides.%(_.forces.%(_.uclass == Cathedral).any).any) {
                    sides.foreach { s =>
                        s.forces.%(_.uclass == Cathedral).foreach { u =>
                            log(u.uclass.styled(u.faction), "in", arena, "is a Building and does not participate in Battle")
                            exempt(u)
                        }
                    }
                    if (attacker.forces.none && !battleStartReplayExpectsContinue) {
                        log("No attackers left to battle")
                        return jump(PostBattlePhase)
                    }
                    if (defender.forces.none && !battleStartReplayExpectsContinue) {
                        log("No defenders left to battle")
                        return jump(PostBattlePhase)
                    }
                }

                // Fleshmason (FM) Screaming Wall: a Screaming Wall is a BUILDING and never
                // participates in Battle. Exempt all Screaming Walls from battle — they neither
                // attack nor are killed in any circumstances. This mirrors the Cathedral exemption
                // above and prevents enemy factions (like GC) from destroying Screaming Walls
                // through battle.
                if (sides.%(_.forces.%(_.uclass == ScreamingWall).any).any) {
                    sides.foreach { s =>
                        s.forces.%(_.uclass == ScreamingWall).foreach { u =>
                            log(u.uclass.styled(u.faction), "in", arena, "is a Building and does not participate in Battle")
                            exempt(u)
                        }
                    }
                    if (attacker.forces.none && !battleStartReplayExpectsContinue) {
                        log("No attackers left to battle")
                        return jump(PostBattlePhase)
                    }
                    if (defender.forces.none && !battleStartReplayExpectsContinue) {
                        log("No defenders left to battle")
                        return jump(PostBattlePhase)
                    }
                }

                // Albino Penguins: transferred penguins are now in the battle side's units list
                // (transferred during LaughingstockPhase before BattleStart)
                // so they're picked up naturally by attacker.at(arena) / defender.at(arena)

                // Insects from Shaggai Mind Parasite: parasitized acolytes fight on insect owner's side
                sides.foreach { s =>
                    val parasitized = s.forces.%(u => MindParasite.isParasitized(u))
                    parasitized.foreach { u =>
                        val controller = MindParasite.controller(u).get
                        if (controller != s && sides.has(controller)) {
                            // Move from true owner's forces to insect owner's forces
                            s.forces :-= u
                            controller.forces :+= u
                            log(u.uclass.styled(u.faction), "fights for", controller.full, "(Mind Parasite)")
                        }
                    }
                }

                // Tombstalker (TS) Grasping Dead: only TombHerds participate in battle, exempt all other TS units
                if (effect == |(GraspingDead)) {
                    sides.%(f => f == TS).foreach { s =>
                        s.forces.%(_.uclass != TombHerd).foreach { u => exempt(u) }
                    }
                    if (attackers.forces.none) {
                        log("No Tomb-Herds left for Grasping Dead battle")
                        return jump(PostBattlePhase)
                    }
                }

                // The Invasion (TI) Scavenge: "Only your Gryllusses participate on your side of
                // any Battles." Exempt every non-Gryllus TI unit on TI's side of a Scavenge battle,
                // mirroring the Grasping Dead exemption above — they add no strength and take no
                // casualties, they simply remain in the region. TI is always the attacker of a
                // Scavenge battle (it is TI's own action), so an emptied TI side means no battle.
                if (effect == |(Scavenge)) {
                    sides.%(f => f == TI).foreach { s =>
                        s.forces.%(_.uclass != Gryllus).foreach { u => exempt(u) }
                    }
                    if (attackers.forces.none) {
                        log("No Gryllusses left for Scavenge battle")
                        return jump(PostBattlePhase)
                    }
                }

                // Colour Out of Space (CS) Core Exposure: while CS controls this spellbook, its
                // Luminous Globules "do not participate in combat" (faction card). Exempt them from
                // both sides — like Mummify/Grasping Dead above — so they add no strength and take
                // no casualties (they simply remain in the region). Re-check for an emptied side.
                if (game.setup.has(CS) && CS.can(CoreExposure)) {
                    sides.foreach { s =>
                        s.forces.%(u => u.faction == CS && u.uclass == LuminousGlobule).foreach { u =>
                            log(LuminousGlobule.styled(CS), "in", arena, "does not participate in combat (" + CoreExposure.styled(CS) + ")")
                            exempt(u)
                        }
                    }
                    if (attacker.forces.none && !battleStartReplayExpectsContinue) {
                        log("No attackers left to battle")
                        return jump(PostBattlePhase)
                    }
                    if (defender.forces.none && !battleStartReplayExpectsContinue) {
                        log("No defenders left to battle")
                        return jump(PostBattlePhase)
                    }
                }

                // Permeation (PRM) Mother's Aid: when an opponent controls Ycgn'àgnnisssz and
                // attacks Permeation in her area, she "does not participate in battle against
                // Permeation" (designer ruling). She contributes no combat and cannot be assigned
                // results. Exempt her from the battle — she remains in the region but is neither
                // a combatant nor a casualty, exactly like mummified cultists and protected Lavinia.
                if (game.setup.has(PRM) && attacker != PRM && defender == PRM && game.prmYcgnaTemporaryController.contains(attacker)) {
                    sides.foreach { s =>
                        s.forces.%(_.uclass == Ycgnagnnisssz).foreach { u =>
                            log(Ycgnagnnisssz.styled(PRM), "in", arena, "does not participate in battle against", PRM.name, "(Mother's Aid)")
                            exempt(u)
                        }
                    }
                    if (attacker.forces.none && !battleStartReplayExpectsContinue) {
                        log("No attackers left to battle")
                        return jump(PostBattlePhase)
                    }
                    if (defender.forces.none && !battleStartReplayExpectsContinue) {
                        log("No defenders left to battle")
                        return jump(PostBattlePhase)
                    }
                }

                sides.foreach(s => s.forces.foreach(u => u.health = Alive))

                sides.foreach(s => s.str = s.strength(s.forces, s.opponent))

                // Albino Penguins: -2 combat per penguin is handled in neutralStrength
                // Log the penalty for clarity
                sides.foreach { s =>
                    val penguinCount = s.forces.%(_.uclass == AlbinoPenguins).num
                    if (penguinCount > 0) {
                        log(s, "Laughingstock".styled("nt") + ":", penguinCount * 2, "dice removed (", penguinCount, "Penguin".s(penguinCount) + ")")
                    }
                }

                // Servitor of the Outer Gods: -1 combat per servitor is handled in neutralStrength
                // Log the penalty for clarity
                sides.foreach { s =>
                    val servitorCount = s.forces.%(_.uclass == ServitorUnit).num
                    if (servitorCount > 0) {
                        log(s, "Servitor of the Outer Gods".styled("nt") + ":", servitorCount, "dice removed (", servitorCount, "Servitor".s(servitorCount) + ")")
                    }
                }

                // Cthugha combat: already set in CthughaCombatChoicePhase (pre-battle)
                // s.str already includes the chosen GOO's combat from the pre-battle phase

                sides.foreach { s =>
                    if (s.upgrades.has(NightmareWeb).not)
                        s.forces(Nyogtha).foreach { u =>
                            if (s.opponent.forces.goos.any)
                                s.oncePerAction :+= NyogthaPrimed
                        }
                }

                log(attacker, "attacked with", attacker.forces./(_.short).mkString(", "), "" + attacker.str.str)

                attacker.forces(Nyogtha).foreach { u =>
                    log(u, "had its strength at", 4.str, "while attacking")
                }

                if (attacker.forces.%(_.uclass == AvatarSynthesis).any)
                    log(AvatarSynthesis.styled(DS), "Azathoth die", "[" + game.azathothDieRoll.styled("doom") + "]", "— strength", game.azathothDieRoll.max(1).str)

                log(defender, "defended with", defender.forces./(_.short).mkString(", "), "" + defender.str.str)

                if (defender.forces.%(_.uclass == AvatarSynthesis).any)
                    log(AvatarSynthesis.styled(DS), "Azathoth die", "[" + game.azathothDieRoll.styled("doom") + "]", "— strength", game.azathothDieRoll.max(1).str)

                jump(AttackerPreBattle)

            case AttackerPreBattle =>
                prebattle(attacker, DefenderPreBattle)

            case DefenderPreBattle =>
                prebattle(defender, CthughaCombatChoicePhase)

            case CthughaCombatChoicePhase =>
                // Cthugha pre-battle: choose which enemy GOO's combat to copy
                sides.foreach { s =>
                    val mySide = if (s == attacker) attackers else defenders
                    val enemySide = if (s == attacker) defenders else attackers
                    val enemy = s.opponent
                    if (mySide.forces.%(_.uclass == Cthugha).any) {
                        val enemyGOOs = enemySide.forces.%(u => u.uclass.isGOO || (u.uclass == Cathedral && AN.can(HolyGround)))
                        if (enemyGOOs.num > 1) {
                            val gooTypes = enemyGOOs./(_.uclass).distinct
                            val combats = gooTypes./(goo => (goo, enemy.strength(enemySide.forces.%(_.uclass == goo), s)))
                            return Ask(s).each(combats)((goo, c) => CthughaCombatChooseGOOAction(s, enemy, goo, c))
                        } else if (enemyGOOs.num == 1) {
                            val goo = enemyGOOs.head
                            val combat = enemy.strength($(goo), s)
                            mySide.str += combat
                            mySide.cthughaCombatBonus = combat
                            log(s, "Cthugha".styled("nt") + ": combat =", combat, "(matching", goo.uclass.styled(enemy) + ")")
                        }
                    }
                }
                jump(PreRoll)

            case PreRoll =>
                preroll(attacker)
                preroll(defender)

                jump(RollAttackers)

            case RollAttackers =>
                RollBattle(attacker, "attack", attacker.str, x => BattleRollAction(attacker, x, RollDefenders))

            case RollDefenders =>
                RollBattle(defender, "defense", defender.str, x => BattleRollAction(defender, x, ChannelPowerPhase))

            case ChannelPowerPhase =>
                sides.of[OW].foreach { s =>
                    if (s.tag(ChannelPower)) {
                        s.remove(ChannelPower)

                        if (s.rolls.%(_ == Miss).any)
                            if (s.rolls.%(_ == Kill).num < s.opponent.forces./(canAssignKills).sum)
                                if (s.power > 0)
                                    return Ask(s).add(ChannelPowerAction(s, s.rolls.%(_ == Miss).num)).skip(BattleDoneAction(s))
                                else
                                if (s.want(DragonAscending) && factions.%(_.power > 0).any)
                                    return DragonAscendingAskAction(s, |(s), "" + ChannelPower, BattleDoneAction(s))
                    }
                }

                // Apply the swap ONLY if BB's side actually chose Use (its ZagazigUseAction
                // added the Zagazig effect tag). The old gate — BB.can(Zagazig) && not-skipped —
                // auto-fired whenever no Use/Skip prompt was shown: with no Cat from Mars in the
                // battle the offer (see above) never appears, so zagazigSkipped stayed false and
                // the swap ran unprompted. The effect tag can only be present after a real Use,
                // which requires the Cat-from-Mars offer, so this is the correct condition.
                if (sides.find(_ == BB).exists(_.tag(Zagazig))) {
                    sides.foreach { side =>
                        side.rolls = side.rolls./(r => if (r == Kill) Pain else if (r == Pain) Kill else r)
                    }
                    log(Zagazig.styled(BB) + ": swapped Kills and Pains for both sides")
                    sides.foreach { side =>
                        log(side.full, "rolls now", side.rolls.mkString(" "))
                    }
                }

                // Fleshmason (FM): Terrifying Shriek (Post-Roll, no Bone Sculptor).
                // If FM has Terrifying Shriek, a Screaming Wall is in the battle, and NO Bone Sculptor
                // is present, add 1 Pain to FM's combat results.
                if (sides.has(FM) && FM.can(TerrifyingShriek) && !FM.oncePerAction.has(TerrifyingShriek) &&
                    FMExpansion.hasScreamingWall(arena)(game) &&
                    FM.forces.%(_.uclass == BoneSculptor).none) {
                    val fmSide = if (attacker == FM) attackers else defenders
                    // Pain count comes from FMValues.TerrifyingShriek_pains (faction-values/fm.json)
                    (1 to FMValues.TerrifyingShriek_pains).foreach { _ =>
                        fmSide.rolls :+= Pain
                        log(FM, TerrifyingShriek.styled(FM) + ": added", Pain, "to combat results (Screaming Wall present)")
                    }
                    FM.oncePerAction :+= TerrifyingShriek
                }

                jump(LengSpiderBloodthirstPhase)

            case LengSpiderBloodthirstPhase =>
                // Leng Spider: Bloodthirst — only the spider-owning faction chooses.
                // They pick which faction's pains to convert (theirs or opponent's).
                // One conversion per spider per battle.
                val spiderOwnerOpt = sides.find { s =>
                    val spiderCount : Int = s.forces.%(_.uclass == LengSpiderUnit).num
                    spiderCount > 0 && s.bloodthirstUsed < spiderCount
                }
                spiderOwnerOpt match {
                    case Some(s) =>
                        val sPains : Int = s.rolls.count(_ == Pain)
                        val oPains : Int = s.opponent.rolls.count(_ == Pain)
                        if (sPains >= 2 || oPains >= 2) {
                            var ask = Ask(s)
                            if (sPains >= 2)
                                ask = ask.add(BloodthirstChooseFactionAction(s, s))
                            if (oPains >= 2)
                                ask = ask.add(BloodthirstChooseFactionAction(s, s.opponent))
                            return ask.add(BloodthirstDoneAction(s))
                        } else
                            jump(PostRoll)
                    case None =>
                        jump(PostRoll)
                }

           case PostRoll =>
    postroll(attacker)
    postroll(defender)

    // VOONITH - Vicious
    sides.foreach { s =>
        val vooniths = s.forces.%(_.uclass == Voonith).num
        if (vooniths > 0) {
            val kills = s.rolls.count(_ == Kill)
            val extra = max(0, vooniths - kills)
            if (extra > 0) {
                s.rolls ++= extra.times(Kill)
                log(Voonith.styled(s), "Vicious".styled("nt") + ": added", extra, "Kill".s(extra).styled("kill"))
            }
        }
    }

    // Tombstalker (TS): check spellbook requirements after dice roll (Kill, 3 Pains, Gla'aki vs enemy GOO)
    sides.%(f => f == TS).foreach { ts =>
        if (ts.rolls.has(Kill))
            ts.satisfy(TSRollKill, "Rolled a Kill in battle")
        if (ts.rolls.count(_ == Pain) >= 3)
            ts.satisfy(TSRoll3Pains, "Rolled 3 Pains in battle")
        // HIGH-2 revised: ElderGod (Bastet) counts as GOO per spec §1.3.
        // Oct/Nov 2026: a battle against The Watcher is a battle against an enemy GOO too
        // (Watcher isn't in opponent.forces — same gap pattern as Harbinger/KillDevour/UnholyGround).
        if (ts.forces.%(_.uclass == Glaaki).any && (ts.opponent.forces.%(_.uclass.isGOO).any || (AN.can(HolyGround) && ts.opponent.forces.%(_.uclass == Cathedral).any) || ts.opponent == TheWatcherFaction))
            ts.satisfy(TSGlaakiBattlesGOO, "Gla'aki battled enemy GOO")
    }

    // Firstborn (FB) Augury spellbook: after dice are rolled, offer FB the option to
    // replace some of their Miss results with Kill results drawn from the stored augury pool.
    // Round 5 bug fix: explicitly handle BOTH FB-as-attacker and FB-as-defender cases.
    // The offer must trigger whenever FB is any participant in the battle and rolled at least
    // one Miss, not only when FB is the attacker. Pick FB's own Side directly via attacker/
    // defender comparison rather than relying on an implicit Faction->Side conversion inside
    // a sides.filter loop, so the behaviour is obviously symmetric across attacker/defender.
    if (factions.has(FB) && sides.has(FB) && FB.can(Augury) && game.fbAuguryKills > 0) {
        val fbSide : Side = if (attacker == FB) attackers else defenders
        if (fbSide.rolls.has(Miss)) {
            val misses = fbSide.rolls.count(_ == Miss)
            val maxReplace = min(misses, game.fbAuguryKills)
            implicit val asking = Asking(FB)
            (1 to maxReplace).reverse.foreach { n =>
                + FBAuguryBattleReplaceAction(FB, n)
            }
            + FBAuguryBattleCancelAction(FB)
            return asking
        }
    }

    // Bastet (BB ElderGod): +1 Kill to BB, -1 Kill from enemy (both fire even when Bastet alone).
    // The enemy-Kill reduction is unconditional per spec; `diff` is a no-op when no Kill is present
    // (Kills cannot go below zero), so the unconditional form matches the spec literally.
    sides.%(f => f == BB).foreach { bbSide =>
        if (bbSide.forces.%(_.uclass == Bastet).not(Zeroed).any) {
            bbSide.rolls :+= Kill
            log(Bastet.styled(BB) + ": " + BB.full + " gains 1", "Kill".styled("kill"))
            val enemyHadKill = bbSide.opponent.rolls.has(Kill) && versusBhole(bbSide).not
            if (enemyHadKill)
            bbSide.opponent.rolls = bbSide.opponent.rolls.diff($(Kill))
            if (enemyHadKill) {
                log(Bastet.styled(BB) + ": " + bbSide.opponent.full + " loses 1", "Kill".styled("kill"))
            }
        }
    }

    // Tribulation (DGT) Pale Rider: +1 Kill if Death is present
    sides.%(f => f == DGT).foreach { dgtSide =>
        if (game.setup.has(DGT) && DGT.has(PaleRider) && dgtSide.forces.%(_.uclass == Death).not(Zeroed).any) {
            // Kill count from DGTValues.PaleRider_kills (faction-values/dgt.json)
            (1 to DGTValues.PaleRider_kills).foreach { _ => dgtSide.rolls :+= Kill }
            log(PaleRider.styled(DGT) + ":", DGT.full, "gains " + DGTValues.PaleRider_kills, "Kill".styled("kill"))
        }
    }

    // Tribulation v16 (TRB) Pale Rider: +1 Kill if Death is present. Same shape as DGT's
    // above, unrelated faction/design — own value key, own unit class (TRBDeath).
    sides.%(f => f == TRB).foreach { trbSide =>
        if (game.setup.has(TRB) && TRBExpansion.front(TRBPaleRider) && trbSide.forces.%(_.uclass == TRBDeath).not(Zeroed).any) {
            (1 to TRBValues.PaleRider_kills).foreach { _ => trbSide.rolls :+= Kill }
            log(TRBPaleRider.styled(TRB) + ":", TRB.full, "gains " + TRBValues.PaleRider_kills, "Kill".styled("kill"))
        }
    }

    // Faceless Blight (FBE) — Byagoona "Overlord of Death" innate (v17, §1.8). BEFORE
    // results are Assigned, FBE may swap any number of its Battle result faces with
    // dice on its Faction Card (1-for-1 EXCHANGE, designer r_4rKNinva). Offered only
    // when Byagoona is in this Battle and FBE has Faction-Card dice and rolled at
    // least one result. The exchange + "any number" re-offer loop live in perform
    // (fbeOfferOverlordSwap); each swap is one recorded action (replay/undo-safe, no
    // Soft picker — mirrors FB Augury). Offered once per PostRoll entry via the guard.
    if (factions.has(FBE) && sides.has(FBE) && !fbeOverlordSwapOffered) {
        val fbeSide : Side = if (attacker == FBE) attackers else defenders
        if (fbeSide.forces.%(_.uclass == Byagoona).any && game.fbeCardDice.nonEmpty && fbeSide.rolls.nonEmpty) {
            fbeOverlordSwapOffered = true
            return fbeOfferOverlordSwap()
        }
    }

    jump(AssignDefenderKills)

            case AssignDefenderKills =>
                // Decide the per-battle assignment order ONCE, here at the first kill
                // phase. Standard CW assigns kills/pains attacker-first. To stay
                // replay-safe, we branch on the replay hint: live play (no hint) and a
                // log that already contains the order marker replay attacker-first (and
                // (re)emit the marker); a pre-existing log with no marker at this point
                // replays defender-first and emits nothing, so old games are unchanged.
                if (!assignOrderDecided) {
                    assignOrderDecided = true
                    // Emit via Then(...), NOT a bare return. A bare `return <ForcedAction>` is
                    // implicitly Force-wrapped (implicits.scala:actionToForce), resolved internally
                    // and NEVER recorded to the server — so the order marker never reached the log.
                    // On reload/other-client the hint here was then the next real action (a kill),
                    // failing the startsWith check → Some(_) → defender-first, wrongly prompting the
                    // defender to assign first. Then(...) routes through UIPerform so the marker is
                    // written and the battle replays attacker-first for everyone. Old games (no
                    // marker) still hit Some(_) → defender-first, so their replay is unchanged.
                    game.nextReplayActionHint match {
                        case None =>
                            assignAttackerFirst = true
                            return Then(BattleAssignOrderAction(true))
                        case Some(h) if h.startsWith("BattleAssignOrderAction") =>
                            assignAttackerFirst = true
                            return Then(BattleAssignOrderAction(true))
                        case Some(_) =>
                            assignAttackerFirst = false
                    }
                }
                // CS Insanity kill fold: arm here, right after the roll and before any Kill lands.
                // The marker's handler computes Kill overflow and folds it into normal player-driven
                // Kill assignment. Live (None) or a fold-era recording (marker next) arms; a pre-fold
                // recording (any other next action) stays on the legacy EliminatePhase auto-reflect.
                // Pain overflow has its own trigger at Necrophagy. Emit only when Insanity applies.
                if (!csInsanityKillFoldDecided && factions.has(CS) && CS.can(Insanity) && csInsanityMeteorOrGlobulePresent) {
                    csInsanityKillFoldDecided = true
                    // Emit via Then(...) — NOT a bare return. A bare `return <ForcedAction>` is
                    // implicitly wrapped as Force (implicits.scala:actionToForce), which the engine
                    // resolves internally and NEVER records to the server. That made the marker
                    // invisible to other clients and to reload: on replay the hint at this point was
                    // the next real action (not the marker), so it fell to the legacy path and the
                    // reflected results were lost. Then(...) routes through UIPerform → the marker is
                    // written to the log, so it replays deterministically for everyone.
                    game.nextReplayActionHint match {
                        case None                                                 => return Then(CSInsanityKillFoldAction(CS))
                        case Some(h) if h.startsWith("CSInsanityKillFoldAction")  => return Then(CSInsanityKillFoldAction(CS))
                        case Some(_)                                              => // pre-fold recording: legacy path
                    }
                }
                val kf = if (assignAttackerFirst) attacker else defender
                if (kf == attacker && attacker == TB && TB.hasAllSB && !tbAutotomyOffered && factions.has(TB) && TB.can(Autotomy)) {
                    val opponentRolledKill = defenders.rolls.has(Kill)
                    val segmentsExist = TB.all(ShuddeMellSegment).any
                    val headPresent = attackers.forces.exists(_.uclass == ShuddeMellHead)
                    if (opponentRolledKill && segmentsExist && headPresent) {
                        tbAutotomyOffered = true
                        return Ask(TB).add(TBAutotomyUseAction(TB)).add(TBAutotomySkipAction(TB))
                    }
                }
                assignKills(kf, AssignAttackerKills)

            case AssignAttackerKills =>
                // Second kill phase — assigns the side that did NOT go first.
                // Autotomy fires in Unlimited Battles immediately before TB applies kills,
                // provided a Segment is anywhere in play, Shudde M'ell's Head is present in
                // THIS battle (per the guide: "with Head present" — Autotomy transfers a Kill
                // that landed on the Head to a Segment instead, which only makes sense if the
                // Head was actually in the fight), and at least 1 kill is rolled against TB.
                // TB.hasAllSB is the Unlimited Battle condition (pre-action or post-action).
                val kf = if (assignAttackerFirst) defender else attacker
                if (kf == attacker && attacker == TB && TB.hasAllSB && !tbAutotomyOffered && factions.has(TB) && TB.can(Autotomy)) {
                    val opponentRolledKill = defenders.rolls.has(Kill)
                    val segmentsExist = TB.all(ShuddeMellSegment).any
                    val headPresent = attackers.forces.exists(_.uclass == ShuddeMellHead)
                    if (opponentRolledKill && segmentsExist && headPresent) {
                        tbAutotomyOffered = true
                        return Ask(TB).add(TBAutotomyUseAction(TB)).add(TBAutotomySkipAction(TB))
                    }
                }
                assignKills(kf, AllKillsAssignedPhase)

            case AllKillsAssignedPhase =>
                // Faceless Blight (FBE) — Changeling Adherents SBR (§3.12.1): a total
                // of 3 Kills ROLLED (raw, before any prevention) in a Battle FBE
                // participates in. Use the raw rolled-Kill faces on both sides.
                if (factions.has(FBE) && sides.has(FBE)) {
                    val killsRolled = attacker.rolls.count(_ == Kill) + defender.rolls.count(_ == Kill)
                    FBE.satisfyIf(ChangelingAdherentsReq, ChangelingAdherentsReq.text, killsRolled >= 3)
                }

                // Faceless Blight (FBE) — Distributed Death [LEGACY REPLAY ONLY]
                // (retired v17, designer r_PeKyXqoW: "no longer a mechanic within the
                // Faction ... a legacy only tool which can be discontinued"). The offer
                // is now gated on `replayExpectsDD` so it fires ONLY while replaying an
                // already-recorded game whose log expects a DistributedDeath action at
                // this point — fresh play never sees it. The DistributedDeath* handler
                // classes + perform cases are retained so those old games replay
                // identically. Do NOT re-enable for fresh play without designer sign-off.
                val replayExpectsDD = game.nextReplayActionHint.exists(_.startsWith("DistributedDeath"))
                if (replayExpectsDD && factions.has(FBE) && sides.has(FBE) && !fbeDistributedDeathOffered && (game.fbeCardDice.nonEmpty || replayExpectsDD) &&
                    ((FBE : Side).forces.%(_.uclass == Byagoona).any || replayExpectsDD)) {
                    val fbeKilled = sides./~(fac => (if (fac == attacker) attackers else defenders).forces)
                        .%(u => u.faction == FBE && u.health == Killed).num
                    if (fbeKilled > 0 || replayExpectsDD) {
                        fbeDistributedDeathOffered = true
                        val maxN = math.max(1, math.min(if (fbeKilled > 0) fbeKilled else math.max(1, game.fbeCardDice.num), math.max(1, game.fbeCardDice.num)))
                        return Ask(FBE)
                            .list((1 to maxN).toList./(n => DistributedDeathMainAction(FBE, n)))
                            .add(DistributedDeathSkipAction(FBE))
                    }
                }

                sides.foreach { s =>
                    if (s.tag(Emissary)) {
                        s.forces.%(_.health == Killed)(Nyarlathotep).foreach { u =>
                            log(u.uclass, "survived the kill as an", Emissary)
                            u.health = Spared(Pained)
                        }
                    }

                    val doubleKilled = s.forces.%(_.health == DoubleHP(Killed, Killed))
                    val killed = s.forces.%(_.health == Killed)

                    doubleKilled.foreach { u =>
                        log(u, "was", "killed".styled("kill"), "with two", "Kills".styled("kill"), "by", s.opponent.full, "in battle")
                        u.health = Killed
                    }

                    if (killed.any)
                        log(killed./(_.short).mkString(", ") + (killed.num > 1).?(" were ").|(" was ") + "killed".styled("kill") + " by " + s.opponent.full + " in battle")
                }

                jump(YigSnakebitePhase)

            case YigSnakebitePhase =>
                // Yig Snakebite: if Yig owner's Cultists were Killed, enemy gets 1 extra Kill
                // Card: "Your Cultists are now poisonous" — ongoing, fires in ANY battle, not just battles with Yig
                // Elder Thing suppresses Snakebite when sharing area with Yig
                sides.foreach { s =>
                    if (s.loyaltyCards.has(YigCard) && s.allInPlay.%(_.uclass == Yig).exists(u => ElderThingMindControl.suppresses(u)))
                        log(s, "Snakebite".styled("nt"), "blocked by", "Elder Thing".styled("nt"))
                    if (s.loyaltyCards.has(YigCard) && !s.allInPlay.%(_.uclass == Yig).exists(u => ElderThingMindControl.suppresses(u))) {
                        val killedCultists = s.forces.%(u => u.uclass.utype == Cultist && u.health == Killed)
                        if (killedCultists.any && versusBhole(s).not) {
                            val enemy = s.opponent
                            val eligible = enemy.forces.%(u => canAssignKills(u) > 0)
                            if (eligible.any) {
                                log(Yig.styled(s), "Snakebite".styled("nt") + ": poisoned cultist killed,", enemy.full, "receives 1 extra", "Kill".styled("kill"))
                                if (eligible.num == 1 || versusZoogs(s)) {
                                    // Only one target — auto-assign
                                    assignKill(eligible.head)
                                    log(eligible.head.uclass.styled(enemy), "was", "killed".styled("kill"), "by", "Snakebite".styled("nt"))
                                    if (azathothNeedsKillRoll) {
                                        azathothNeedsKillRoll = false
                                        val azUnit = enemy.forces.%(_.uclass == AzathothIGOO).head
                                        if (game.nextReplayActionHint.exists(h => !h.contains("AzathothDaemonSultanKillRoll"))) {
                                            val roll = (1::2::3::4::5::6).shuffleSeed(game.azathothGlyphPosition * 7 + 31).first
                                            game.azathothGlyphPosition -= roll
                                            log("Azathoth Daemon Sultan".styled("nt") + ":", "Azathoth".styled(azUnit.faction), "hit — rolled", s"$roll, glyph now at", game.azathothGlyphPosition)
                                            if (game.azathothGlyphPosition <= 0) {
                                                game.azathothGlyphPosition = 0
                                                log("Azathoth".styled(azUnit.faction), "glyph reached 0 — eliminated!")
                                                azUnit.health = Killed
                                            }
                                        }
                                        else {
                                            return RollD6(_ => "Daemon Sultan — roll for Azathoth glyph reduction", roll => AzathothDaemonSultanKillRollAction(azUnit.faction, roll))
                                        }
                                    }
                                    return jump(HarbingerKillPhase)
                                } else {
                                    // Multiple targets — enemy chooses
                                    return Ask(enemy).each(eligible./(_.uclass).distinct)(uc => YigSnakebiteAssignAction(enemy, s, uc))
                                }
                            }
                        }
                    }
                }
                jump(HarbingerKillPhase)

            case HarbingerKillPhase =>
                sides.foreach { s =>
                    if (s.tag(Harbinger)) {
                        // Oct 2026: award 2 ES for any damage to Watcher (watcherKillsThisBattle > 0)
                        if (s.opponent == TheWatcherFaction && game.watcherKillsThisBattle > 0) {
                            s.takeES(2)
                            s.log("gained", 2.es, "as", Harbinger, "for damaging", "The Watcher".styled("nt"))
                            s.remove(Harbinger)
                            return jump(EternalKillPhase)
                        }
                        // Holy Ground: Cathedrals count as GOOs during Action Phase (cost 3 for Harbinger)
                        // Bastet (ElderGod) counts as an enemy GOO for Harbinger's kill reward too;
                        // .goos now resolves via .isGOO so ElderGod is included. Filter locally here
                        // only to append the Holy-Ground Cathedral case, which .goos does not cover.
                        val harbingerGoos = s.opponent.units.%(_.uclass.isGOO) ++ (game.inActionPhase && AN.can(HolyGround)).??(s.opponent.units(Cathedral))
                        // A GOO whose Kill was cancelled by Distributed Death still counts as Killed
                        // for Harbinger — the Kill was applied, only its effect was prevented (§3.14.3).
                        harbingerGoos.%(u => u.health == Killed || fbeDistributedDeathPrevented.contains(u.ref)).not(Harbinged).some.foreach { l =>
                            val u = l.first
                            val cost = u.uclass match {
                                case AvatarThesis      => game.azathothTrack
                                case AvatarAntithesis  => (8 - game.azathothTrack).max(0)
                                case YgolonacDC        => DC.library.num - DC.unfulfilled.num
                                case ShuddeMellSegment => 0
                                case Cathedral         => 3
                                case _                 => u.uclass.cost
                            }
                            val n = (cost + 1) / 2
                            return Ask(s)
                                .add(HarbingerPowerAction(s, u, n).as("Get", n.power)(Harbinger, "for", u))
                                .add(HarbingerESAction(s, u, 2).as("Gain", 2.es)(Harbinger, "for", u))
                        }
                    }
                }

                jump(EternalKillPhase)

            case EternalKillPhase =>
                sides.foreach { s =>
                    if (s.tag(Eternal) && s.power > 0) {
                        val rt = s.forces(RhanTegoth).%(_.health == Killed)

                        if (rt.any) {
                            if (s.power > s.enemies./(_.power).max && s.enemies.exists(_.want(DragonAscending)))
                                return DragonAscendingInstantAction(DragonAscendingDownAction(s, "" + Eternal, BattleDoneAction(s)))

                            s.remove(Eternal)

                            return Ask(s).each(rt)(u => EternalPayAction(s, u, Kill).as("Pay", 1.power, "for", Eternal)("Save", u, "from", Kill)).skip(BattleDoneAction(s))
                        }
                    }
                }

                jump(YgolonacOrificesPhase)

            // Firstborn (FB): Ygolonac Orifices phase
            case YgolonacOrificesPhase =>
                sides.foreach { s =>
                    val killed = s.forces(Ygolonac).%(_.health == Killed)
                    if (killed.any && versusWild(s).not) {
                        if (killed.exists(u => ElderThingMindControl.suppresses(u))) {
                            log(s, "Orifices".styled("nt"), "blocked by", "Elder Thing".styled("nt"))
                        } else {
                            val targets = s.opponent.forces.%(u => u.health != Killed && (u.uclass.utype == Terror || u.uclass.utype == Monster || u.uclass.utype == Cultist))
                            if (targets.any)
                                return Ask(s).each(targets.sortA)(t => YgolonacOrificesAction(s, t).as(t)(Ygolonac, "Orifices")).skip(BattleProceedAction(CosmicRulerPhase))
                        }
                    }
                }

                jump(CosmicRulerPhase)

            // Daemon Sultan (DS): Cosmic Ruler phase
            // Elder Thing Mind Control: suppress if Avatar Synthesis shares area with enemy Elder Thing
            case CosmicRulerPhase =>
                if (sides.has(DS) && DS.all(AvatarSynthesis).any && DS.all(AvatarSynthesis).exists(u => ElderThingMindControl.suppresses(u)))
                    log(DS, "Cosmic Ruler".styled("nt"), "blocked by", "Elder Thing".styled("nt"))
                if (sides.has(DS) && DS.all(AvatarSynthesis).any && !DS.all(AvatarSynthesis).exists(u => ElderThingMindControl.suppresses(u))) {
                    val killedAvatars = DS.forces.%(u => u.goo && u.health == Killed && u.uclass.isInstanceOf[FactionUnitClass])
                    if (killedAvatars.any) {
                        // Exclude already-killed/eliminated units — a GOO sacrificed in a prior CR trigger
                        // this same battle is no longer Alive and must not be offered again
                        val sacrificeOptions = DS.goos.%(o => killedAvatars.has(o).not && o.health == Alive && o.uclass.isInstanceOf[FactionUnitClass])
                        if (sacrificeOptions.any) {
                            val options = killedAvatars./~(saved =>
                                sacrificeOptions./(sacrificed =>
                                    CosmicRulerSacrificeAction(DS, saved, sacrificed)
                                        .as("Eliminate", sacrificed)(CosmicRuler.styled(DS), "save", saved, "from", "Kill".styled("kill"))
                                )
                            )
                            return Ask(DS).list(options).skip(CosmicRulerDeclineAction(DS))
                        }
                    }
                }

                jump(BloatedWomanVelvetFanPhase)

            case BloatedWomanVelvetFanPhase =>
                // Elder Thing suppresses Velvet Fan (Special Ability)
                sides.foreach { s =>
                    if (s.forces.exists(_.uclass == BloatedWoman) && s.forces(BloatedWoman).exists(u => ElderThingMindControl.suppresses(u)))
                        log(s, "Velvet Fan".styled("nt"), "blocked by", "Elder Thing".styled("nt"))
                    if (versusWild(s).not && s.forces.exists(_.uclass == BloatedWoman) && !s.forces(BloatedWoman).exists(u => ElderThingMindControl.suppresses(u))) {
                        // Card: "choose one Killed or Eliminated enemy Monster or Cultist" — NOT Terror
                        // Check forces (Killed) AND eliminated list (Eliminated by Devour/Abduct/etc.)
                        val killedInForces = s.opponent.forces.%(u => u.health == Killed && (u.uclass.utype == Monster || u.uclass.utype == Cultist))
                        val eliminatedByAbility = eliminated.%(u => u.faction == s.opponent && (u.uclass.utype == Monster || u.uclass.utype == Cultist))
                        val killed = killedInForces ++ eliminatedByAbility
                        if (killed.any) {
                            return Ask(s)
                                .each(killed)(u => VelvetFanCaptureAction(s, u.ref))
                                .add(VelvetFanSkipAction(s))
                        }
                    }
                }
                jump(CthughaFireVampiresPhase)

            case CthughaFireVampiresPhase =>
                // Elder Thing suppresses Fire Vampires (Special Ability)
                sides.foreach { s =>
                    if (s.forces.exists(_.uclass == Cthugha) && s.forces(Cthugha).exists(u => ElderThingMindControl.suppresses(u)))
                        log(s, "Fire Vampires".styled("nt"), "blocked by", "Elder Thing".styled("nt"))
                    if (versusBhole(s).not && s.forces.exists(_.uclass == Cthugha) && !s.forces(Cthugha).exists(u => ElderThingMindControl.suppresses(u)) && !fireVampiresUsed.has(s)) {
                        val killed = s.opponent.forces.%(_.health == Killed)
                        if (killed.any) {
                            return Ask(s)
                                .each(killed)(u => FireVampiresSpareAction(s, u.ref))
                                .add(FireVampiresSkipAction(s))
                        }
                    }
                }
                jump(ElderShoggothPrimeCausePhase)

            case ElderShoggothPrimeCausePhase =>
                sides.foreach { s =>
                    if (s.forces.exists(_.uclass == ElderShoggoth) && s.forces.exists(_.health != Killed) && !primeCauseUsed.has(s)) {
                        val units = s.forces.%(_.health != Killed)
                        return Ask(s)
                            .each(units)(u => PrimeCauseChooseUnitAction(s, u.ref))
                            .add(PrimeCauseSkipAction(s))
                    }
                }
                jump(DholePlanetaryDestructionPhase)

            case DholePlanetaryDestructionPhase =>
                // Card: "If the Dhole is Killed or Eliminated in Battle"
                // Check forces (Killed by dice) AND eliminated list (Eliminated by Devour/Abduct)
                sides.foreach { s =>
                    if (!dholePlanetaryProcessed.has(s)) {
                        val killedDholes = s.forces(Dhole).%(_.health == Killed)
                        val eliminatedDholes = eliminated.%(u => u.uclass == Dhole && u.faction == s)
                        val allDead = killedDholes ++ eliminatedDholes
                        if (allDead.any) {
                            val dholeOwner = s
                            val opponent = s.opponent
                            // Replay-compat: games recorded before this recorded-action flow existed
                            // have no DholePlanetaryESAction as their next recorded action. For those,
                            // fall back to the old inline award (no recorded action, no choice) so replay
                            // stays in sync. Live play (hint == None) uses the recorded flow.
                            val replayBlocks = game.nextReplayActionHint.exists(h => !h.startsWith("DholePlanetaryESAction"))
                            if (replayBlocks) {
                                dholePlanetaryProcessed :+= dholeOwner
                                killedDholes.foreach(exempt)
                                dholeOwner.takeES(2)
                                log(Dhole.styled(dholeOwner), "Planetary Destruction".styled("nt") + ":", dholeOwner.full, "gained", 2.es)
                            }
                            else
                                // Present the ES award inside an Ask — the SAME driver-recorded pattern
                                // Harbinger and Quachil use. A returned Ask halts proceed() and becomes the
                                // pending prompt, so the driver records the chosen action as an editable
                                // journal/admin-log entry in sync with the player log. Single mandatory
                                // option: the owner clicks to collect the 2 ES, then chooses the enemy benefit.
                                //
                                // IMPORTANT: do NOT mark dholePlanetaryProcessed or exempt the Dhole here.
                                // Marking before the Ask makes the phase non-idempotent: a re-proceed() while
                                // the Ask is still pending (dangling prompt at the batch/live edge) would find
                                // the side already processed, skip the phase, and fall through — dropping the
                                // prompt. Mark + exempt happen in the ESAction handler instead, so any
                                // re-proceed re-detects the killed Dhole and re-presents the SAME Ask.
                                return Ask(dholeOwner)
                                    .add(DholePlanetaryESAction(dholeOwner, 2, opponent))
                        }
                    }
                }
                jump(QuachilDustToDustPhase)

            case QuachilDustToDustPhase =>
                // Quachil Uttaus: ONE ask per battle TOTAL (not per killed unit, fixed 2026-07-16).
                // If any enemy unit was killed in this battle and ANY side has QU, the victim
                // picks ONE killed unit to permanently remove from the game OR gives QU owner 1 ES
                // instead. If BOTH sides have QU, only the FIRST side's QU triggers.
                //
                // Replay protection (2026-07-16): Check if a Dust to Dust action is already in
                // the log for this battle. If yes, skip generating the Ask (the logged action
                // will be performed directly during replay).
                val dustActionInLog = game.nextReplayActionHint.exists(h =>
                    h.contains("QuachilDustToDustES") || h.contains("QuachilDustToDustRemove"))

                if (dustToDustProcessed.isEmpty && !dustActionInLog) {
                    sides.foreach { s =>
                        if (s.forces.exists(_.uclass == QuachilUttaus) && versusWild(s).not) {
                            val quOwner = s
                            val killedEnemies = s.opponent.forces.%(u => u.health == Killed)
                            if (killedEnemies.any) {
                                val victim = s.opponent
                                // Mark battle as processed so we skip remaining sides
                                dustToDustProcessed :+= s
                                // One Ask offering: for each killed unit, "permanently
                                // remove this one" + a single "no, give QU owner 1 ES"
                                // action. Use first killed enemy in the ES action since
                                // we just need a unit ref for the log message.
                                var ask = Ask(victim)
                                killedEnemies.foreach { u =>
                                    ask = ask.add(QuachilDustToDustRemoveAction(victim, u.ref, quOwner))
                                }
                                return ask.add(QuachilDustToDustESAction(victim, killedEnemies.head.ref, quOwner))
                            }
                        }
                    }
                }
                jump(EliminatePhase)

            case EliminatePhase =>
                checkKillSpellbooks(attacker)
                checkKillSpellbooks(defender)

                factions.%(_.can(Cannibalism)).%(f => sides.but(f).%(_.forces.%(_.health == Killed).any).any).foreach { f =>
                    f.oncePerAction :+= Cannibalism
                }

                sides.foreach { s =>
                    if (s.can(Berserkergang))
                        s.forces(GnophKeh).%(_.health == Killed).foreach(_ => s.add(Berserkergang))

                    checkByatisSpellbook(s)
                }

                checkDaolothSpellbook()

                val preCount = eliminated.num
                // CS Insanity: overflow Kills each side rolled but could not land on the enemy
                // now reflect onto that same rolling faction's own units (set Killed here so the
                // loop just below eliminates them; counts as dice-caused elimination). LEGACY path
                // only — when the fold is armed those overflow Kills were already added to the
                // roller's assignKills pool and set Killed there, so skip to avoid double-reflect.
                if (!csInsanityKillFoldArmed)
                    csInsanityReflect(true)

                // Baphomet's Fury (§2.12), only once the card has flipped: when the current
                // owner is fighting here, its kills against the opposing side convert to a
                // Power drain on that enemy INSTEAD of killing the units — but only if the
                // enemy can pay the whole total (sum of ceil(each unit's cost / 2)); otherwise
                // the units die as normal (never partial). Not optional. Read (and heal) BEFORE
                // the removal loop below so tormented units simply survive. In the same window
                // we queue Transference: if the enemy killed any of the owner's own units,
                // ownership moves to that enemy at end of Action (last qualifying battle wins).
                if (game.tiFuryActive && sides.has(game.tiFuryOwnerF) && versusWild(game.tiFuryOwnerF).not) {
                    val owner = game.tiFuryOwnerF
                    val enemy = owner.opponent

                    val doomed = enemy.forces.%(_.health == Killed)
                    if (doomed.any) {
                        val loss = doomed./(u => (u.uclass.cost + 1) / 2).sum
                        if (enemy.power >= loss) {
                            enemy.power -= loss
                            doomed.foreach(_.health = Alive)
                            log(BaphometsFury.styled(owner) + " Torment:", enemy.full, "loses", loss.power, "instead of losing", doomed.num, (doomed.num == 1).?("unit").|("units"))
                        }
                    }

                    if (owner.forces.%(_.health == Killed).any)
                        game.tiFuryTransferTo = |(enemy)
                }

                // TT Fulmination: count total combat kills on both sides NOW, before the eliminate
                // loop below clears them from forces. Entered exactly once per battle (jump at
                // QuachilDustToDustPhase), so this captures the final kill count exactly once.
                ttFulminationKillCount = sides./~(_.forces).count(_.health == Killed)
                // Robust Fulmination trigger: set pending HERE from the final forces state,
                // not only via the AssignKillAction hook — so it fires however Ubbo-Sathla was
                // killed this battle (any kill path, the Azathoth-roll branch, etc.). Rule: if
                // Ubbo is killed in battle and TT has Fulmination, it is ALWAYS offered.
                if (TT.can(Fulmination) && !game.ttUbboFulminated &&
                    sides./~(_.forces).exists(u => u.faction == TT && u.uclass == UbboSathla && u.health == Killed))
                    game.ttFulminationPending = true
                sides.foreach { s =>
                    val plainKills = s.forces.%(_.health == Killed)
                    if (plainKills.any)
                        log(plainKills./(_.short).mkString(", ") + (plainKills.num > 1).?(" were ").|(" was ") + "killed in battle by", s.opponent)
                    plainKills.foreach(eliminate)
                }
                // Also eliminate exempted units that were killed (e.g. Dhole from Planetary Destruction)
                exempted.%(_.health == Killed).foreach { u =>
                    if (!eliminated.has(u)) eliminate(u)
                }
                eliminatedByDice = eliminated.drop(preCount)

                jump(CloudOfAshesPromptPhase)

            case CloudOfAshesPromptPhase =>
                // Xyrious Storm (XSS) Cloud Of Ashes (§1.10 SB3 / §3.14.8):
                // Per-kill optional prompt. Each XSS Monster killed THIS battle
                // has been intercepted by the eliminate hook and parked on XSSFactionCardHold.
                // Offer a Hold/Decline choice per monster. Decline sends to pool.
                // Only prompt for monsters killed in THIS battle (in the eliminated list).
                if (factions.has(XSS) && XSS.can(CloudOfAshes)) {
                    val killedThisBattle = eliminated.%(_.faction == XSS).%(_.uclass.utype == Monster)./(_.ref)
                    val pending = game.xssFactionCardMonsters.%(ur =>
                        killedThisBattle.has(ur) && game.unit(ur).region == XSSFactionCardHold(XSS)
                    )
                    if (pending.any) {
                        val ur = pending.head
                        return Ask(XSS)
                            .add(CloudOfAshesHoldAction(XSS, ur))
                            .add(CloudOfAshesDeclineAction(XSS, ur))
                    }
                }
                jump(BerserkergangPhase)

            case BerserkergangPhase =>
                sides.foreach { s =>
                    if (s.tag(Berserkergang)) {
                        val count = s.count(Berserkergang)
                        s.remove(Berserkergang)
                        val targets = s.opponent.forces.vulnerable
                        if (targets.any)
                            if (versusZoogs(s)) {
                                val l = targets.take(count)
                                log(l./(_.short).mkString(", "), "eliminated with", Berserkergang)
                                l.foreach(eliminate)
                            }
                            else
                            if (count >= targets.num) {
                                val gone = game.tiFuryFilter(s, targets)
                                if (gone.any)
                                    log(gone./(_.short).mkString(", ") + (gone.num > 1).?(" were ").|(" was ") + "eliminated with", Berserkergang)
                                gone.foreach(eliminate)
                            }
                            else
                                return Ask(s.opponent).each(targets)(u => BerserkergangAction(s.opponent, count, u).as(u.ref.full)(Berserkergang, "eliminates", (count > 1).?("" + count + " units")))
                    }
                }

                jump(UnholyGroundPhase)

            case UnholyGroundPhase =>
                // Offer cathedral-removal to a side that earned Unholy Ground when a
                // cathedral stands in the arena. Two hard constraints (2026-08-05):
                //  (A) REPLAY SAFETY: games recorded before this offer ever fired have a
                //      plain BattleProceedAction as their next recorded action here (NOT a
                //      UG choice). Arming the Ask while the replay feeds such an action
                //      desyncs the battle and later crashes ("unknown continue on
                //      CannibalismAction"). So do NOT arm the offer when the replay's next
                //      action isn't the UG choice — that's the replayBlocksUG gate.
                //  (B) LIVE PRESENTATION: consume the tag only at RESOLUTION
                //      (UnholyGroundAction / UnholyGroundSkipAction), NOT here — otherwise
                //      the online write/read replay re-enters with the tag gone and drops
                //      the prompt. Leaving it set lets a re-entry re-present the offer.
                val ugSide = sides.find(_.tag(UnholyGround))
                val replayBlocksUG = game.nextReplayActionHint.exists(h => !h.startsWith("UnholyGroundAction") && !h.startsWith("UnholyGroundSkipAction"))
                if (ugSide.isDefined && game.cathedrals.has(arena) && !replayBlocksUG) {
                    val s = ugSide.get
                    return Ask(s).each(game.cathedrals)(r => UnholyGroundAction(s, s.opponent, r).as(r)("Remove a cathedral with", UnholyGround)).skip(UnholyGroundSkipAction(s))
                }

                ugSide.foreach(_.remove(UnholyGround))
                factions.%(_.can(Necrophagy)).foreach { f =>
                    f.oncePerAction :+= Necrophagy
                }

                jump(NecrophagyPhase)

            case NecrophagyPhase =>
                factions.%(_.oncePerAction.has(Necrophagy)).foreach { f =>
                    f.oncePerAction :-= Necrophagy

                    return Ask(f)
                        .each(f.all(Ghoul).diff(attacker.forces).diff(defender.forces).diff(exempted))(u => NecrophagyAction(f, u, u.region).as(u, "from", u.region)(Necrophagy, "to", arena))
                        .done(BattleDoneAction(f))
                }

                // CS Insanity pain fold: arm here, right after Necrophagy and before pain
                // assignment, so overflow is measured against the final pain count (Necrophagy +
                // any added pains) and the enemy units still alive after kills. Live (None) or a
                // fold-era recording (marker next) arms; a pre-fold recording (any other next
                // action) stays on the legacy MadnessPhase auto-reflect. Placed before the XSS
                // block so a fold-era CS game emits the marker first; XSS games (no CS) skip this.
                if (!csInsanityPainFoldDecided && factions.has(CS) && CS.can(Insanity) && csInsanityMeteorOrGlobulePresent) {
                    csInsanityPainFoldDecided = true
                    // Emit via Then(...) so the marker is recorded to the server (see the matching
                    // note on the kill-fold arm). A bare return would be an unrecorded Force, which
                    // is exactly the "soft, not hard" bug: it showed locally but never persisted, so
                    // other clients / reload lost the reflected pains and DC's assignment was skipped.
                    game.nextReplayActionHint match {
                        case None                                                 => return Then(CSInsanityPainFoldAction(CS))
                        case Some(h) if h.startsWith("CSInsanityPainFoldAction")  => return Then(CSInsanityPainFoldAction(CS))
                        case Some(_)                                              => // pre-fold recording: legacy path
                    }
                }

                // Xyrious Storm (XSS) — Distant Thunderclap (§3.4.3):
                // Fires before pain assignment (NecrophagyPhase window) so excess-pain count
                // is computed against un-pained opponent forces. After XSS resolves, battle
                // continues to AssignDefenderPains. Pained XSS units retreat in the normal
                // retreat phase. ES check is independent (PostBattlePhase).
                if (factions.has(XSS) && sides.has(XSS) && !XSS.oncePerAction.has(DistantThunderclap) && versusWild(XSS).not) {
                    val xssSide = if (attacker == XSS) attackers else defenders
                    val opponentSide = if (attacker == XSS) defenders else attackers
                    val opponent = if (attacker == XSS) defender else attacker
                    val petrichorParticipated = (xssSide.forces ++ eliminated.%(_.faction == XSS) ++ exempted.%(_.faction == XSS)).%(_.uclass == Petrichor).any
                    if (petrichorParticipated) {
                        val xssPainRolls = xssSide.rolls.count(_ == Pain)
                        val opponentAvailableForPain = opponentSide.forces.num
                        val excessPains = (xssPainRolls - opponentAvailableForPain).max(0)
                        val opponentHadNonCultist = (opponentSide.forces ++ eliminated.%(_.faction == opponent) ++ exempted.%(_.faction == opponent))
                            .%(_.uclass.utype != Cultist).any
                        val xssAlive = xssSide.forces.%(_.faction == XSS).%(_.health == Alive)
                        if (excessPains > 0 && xssAlive.any) {
                            XSS.oncePerAction :+= DistantThunderclap
                            return Ask(XSS)
                                .add(DistantThunderclapOfferAction(XSS, excessPains, arena, opponent, opponentHadNonCultist))
                                .add(DistantThunderclapSkipAction(XSS))
                        }
                    }
                }

                jump(TBAutotomyPhase)

            case TBAutotomyPhase =>
                // Post-kill: now that every Kill has been assigned this battle, grant
                // Autotomy's Elder Signs — 1 per Segment in the pool. Counting here (not
                // at the moment of transfer) ensures a Segment killed by normal kill
                // assignment is included. Guarded so it fires at most once per battle.
                if (tbAutotomyUsed && !tbAutotomyESGranted) {
                    tbAutotomyESGranted = true
                    val segmentsInPool = TB.pool(ShuddeMellSegment).num
                    if (segmentsInPool > 0) {
                        TB.takeES(segmentsInPool)
                        log(Autotomy.styled(TB) + ": gained", segmentsInPool.es, "for", segmentsInPool, "Segment".s(segmentsInPool), "in pool")
                    }
                }
                // Post-kill: if Autotomy was used, retreat all surviving TB units
                if (tbAutotomyUsed) {
                    val toRetreat = TB.at(arena)
                    if (toRetreat.any) {
                        val tentacleAreas = TB.has(Subterrane).??(TB.onMap(Tentacle)./(_.region).distinct)
                        val mantleEdges : $[Region] =
                            if (!game.tbMantleInPlay) Nil
                            else if (arena == TB.mantle) (game.tbMantleAreas ++ tentacleAreas).distinct
                            else if (game.tbMantleAreas.has(arena) || tentacleAreas.has(arena)) $(TB.mantle)
                            else Nil
                        val adjacent = (game.board.connected(arena) ++ mantleEdges).distinct
                        return Ask(TB).each(adjacent)(r =>
                            TBAutotomyRetreatExecuteAction(TB, r, arena)
                                .as("Retreat all units to " + r))
                    }
                }
                jump(AssignDefenderPains)

            case AssignDefenderPains =>
                // Standard CW pain-assignment order (per-battle order set at the kill
                // phase). XSS no longer reorders this: Precipitation was replaced by
                // Condensation in the v18 designer update (2026-11-19).
                // Zoogs first: their Pains are reflected onto the other side.
                val painFirst = if (sides.has(ZoogFaction)) ZoogFaction else if (assignAttackerFirst) attacker else defender
                assignPains(painFirst, AssignAttackerPains)

            case AssignAttackerPains =>
                val painFirst = if (sides.has(ZoogFaction)) ZoogFaction else if (assignAttackerFirst) attacker else defender
                val painSecond = if (painFirst == attacker) defender else attacker
                assignPains(painSecond, AllPainsAssignedPhase)

            case AllPainsAssignedPhase =>
                // Sphinx Worshippers (SW) — Mummies Curse (side A of the dual-power SB6). Offered once
                // all Pains are assigned and before anyone retreats: a unit that retreated is no longer
                // Pained, and the added Pains still have to be assigned. Not after Life from Death.
                if (factions.has(SW) && sides.has(SW) && SW.can(MummiesCurse) && !game.swLifeFromDeathUsedThisBattle && !SW.oncePerAction.has(MummiesCurse) &&
                    game.nextReplayActionHint.forall(_.startsWith("SWMummiesCurse"))) {
                    val painedMummies = SW.forces.%(u => u.uclass == HybridMummy && u.health == Pained)./(_.ref)
                    if (painedMummies.any) {
                        SW.oncePerAction :+= MummiesCurse
                        return Ask(SW).each(painedMummies)(m => SWMummiesCurseAction(SW, m)).add(SWMummiesCurseSkipAction(SW))
                    }
                }

                sides.foreach { s =>
                    s.forces.foreach(u => u.health match {
                        case DoubleHP(Alive, Alive) =>
                        case DoubleHP(Pained, Pained) => log(u, "was assigned two", "" + Pain + "s".styled("pain"))
                        case DoubleHP(Killed, Alive) => log(u, "was assigned", Kill, "and was", "pained".styled("pain"))
                        case DoubleHP(Pained, Alive) => log(u, "was assigned", Pain, "and was", "pained".styled("pain"))
                        case DoubleHP(Killed, Pained) => log(u, "was assigned", Kill, "and", Pain, "and was", "pained".styled("pain"))
                        case DoubleHP(l, r) => log(u, "was assigned", $(l, r).%(_ != Alive).mkString(" and "), "and was", "pained".styled("pain"))
                        case _ =>
                    })

                    s.forces.foreach(u => u.health = u.health match {
                        case DoubleHP(Alive, Alive) => Alive
                        case DoubleHP(_, _) => Pained
                        case Spared(now) => now
                        case s => s
                    })

                    val pained = s.forces.%(_.health == Pained)

                    if (pained.any)
                        log(pained./(_.short).mkString(", ") + (pained.num > 1).?(" were ").|(" was ") + "pained".styled("pain"))
                }

                jump(OleaginousPhase)

            case OleaginousPhase =>
                // Oleaginous now handled during normal retreat phase (attacker-first ordering preserved)
                jump(HarbingerPainPhase)

            case HarbingerPainPhase =>
                sides.foreach { s =>
                    if (s.tag(Harbinger)) {
                        s.opponent.units.goos.%(_.health == Pained).not(Harbinged).some.foreach { l =>
                            val u = l.first
                            val cost = u.uclass match {
                                case AvatarThesis      => game.azathothTrack
                                case AvatarAntithesis  => (8 - game.azathothTrack).max(0)
                                case YgolonacDC        => DC.library.num - DC.unfulfilled.num
                                case ShuddeMellSegment => 0
                                case _                 => u.uclass.cost
                            }
                            val n = (cost + 1) / 2
                            return Ask(s)
                                .add(HarbingerPowerAction(s, u, n).as("Get", n.power)(Harbinger, "for", u))
                                .add(HarbingerESAction(s, u, 2).as("Gain", 2.es)(Harbinger, "for", u))
                        }
                    }
                }

                jump(EternalPainPhase)

            case EternalPainPhase =>
                sides.foreach { s =>
                    if (s.tag(Eternal) && s.power > 0) {
                        val rt = s.forces(RhanTegoth).%(_.health == Pained)

                        if (rt.any) {
                            if (s.power > s.enemies./(_.power).max && s.enemies.exists(_.want(DragonAscending)))
                                return DragonAscendingInstantAction(DragonAscendingDownAction(s, "" + Eternal, BattleDoneAction(s)))

                            s.remove(Eternal)

                            return Ask(s).each(rt)(u => EternalPayAction(s, u, Pain).as("Pay", 1.power, "for", Eternal)("Save", u, "from", Pain)).skip(BattleDoneAction(s))
                        }
                    }
                }

                jump(MadnessPhase)

            case MadnessPhase =>
                sides.foreach { s =>
                    s.forces.foreach(u => u.health = u.health match {
                        case Spared(now) => now
                        case s => s
                    })
                }

                sides.foreach { s =>
                    s.forces.foreach(u => u.remove(Harbinged))
                }

                // CS Insanity: overflow Pains each side rolled but could not land on the enemy
                // now reflect onto that same rolling faction's own units (set Pained here, after
                // Eternal/Harbinger saves are resolved, so they retreat via the normal retreat
                // phase below — attacker retreats first, preserving recorded retreat order). LEGACY
                // path only — when the fold is armed those overflow Pains were already added to the
                // roller's assignPains pool (player-assigned) and retreat via that same phase, so
                // skip to avoid double-reflect.
                if (!csInsanityPainFoldArmed)
                    csInsanityReflect(false)

                jump(PostBattleKidnapPhase)

            case PostBattleKidnapPhase =>
                // Sphinx Worshippers (SW) — Kidnap (UFA, Post-Battle): Two-menu flow.
                // This phase runs BEFORE retreat, so kidnapped units can be marked and protected
                // from paining out.
                if (factions.has(SW) && sides.has(SW) && !SW.oncePerAction.has(Kidnap) && versusWild(SW).not) {
                    val swSide = if (attacker == SW) attackers else defenders
                    val enemy = if (attacker == SW) defender else attacker
                    val enemySide = if (attacker == SW) defenders else attackers
                    val nitokrisHere = swSide.forces.%(_.uclass == QueenNitokris).any
                    // Design v75: the enemy chooses one of their PAINED or KILLED monsters.
                    // Killed monsters are already in the `eliminated` list (EliminatePhase ran
                    // before this phase); their figures sit in the enemy's pool.
                    val painedMonsters = enemySide.forces.%(u => u.uclass.utype == Monster && u.health == Pained)
                    val killedMonsters = eliminated.%(u => u.faction == enemy && u.uclass.utype == Monster && !u.region.onMap)
                    val candidates = (painedMonsters ++ killedMonsters)./(_.ref).distinct
                    if (nitokrisHere && candidates.any) {
                        SW.oncePerAction :+= Kidnap
                        game.swKidnapCandidates = candidates
                        return Ask(SW).add(SWKidnapOfferAction(SW, enemy)).add(SWKidnapDeclineAction(SW, enemy))
                    }
                }

                // SBR v2: the Kidnap step is over; grant held kill requirements unless kidnapped
                if (game.sbrTimingV2)
                    game.sbrFlushKillPending()

                // Proceed to retreat phase
                if (retreater(attacker) == retreater(defender) && sides.forall(_.units.exists(_.health == Pained))) {
                    val f = retreater(attacker)

                    Ask(f).add(RetreatOrderAction(f, attacker, defender)).add(RetreatOrderAction(f, defender, attacker))
                }
                else
                    jump(AttackerDefenderRetreats)

            case AttackerDefenderRetreats =>
                if (attackers.forces.%(_.health == Pained).any)
                    retreat(attacker)
                else
                if (defenders.forces.%(_.health == Pained).any)
                    retreat(defender)
                else
                    jump(PostBattlePhase)

            case DefenderAttackerRetreats =>
                if (defenders.forces.%(_.health == Pained).any)
                    retreat(defender)
                else
                if (attackers.forces.%(_.health == Pained).any)
                    retreat(attacker)
                else
                    jump(PostBattlePhase)

            case PostBattlePhase =>
                // CS Insanity: reflected surplus Pains now force the rolling faction's own
                // selected units to retreat. Done HERE — after the attacker's own recorded
                // retreats and BEFORE checkGatesLost (so any gate lost by the reflected retreat
                // is counted) — and fully DERIVED (deterministic destination, no prompt) so it
                // stays replay-safe for games recorded before this rule existed. Only units
                // still alive in the arena are retreated; if a unit has nowhere to go it is
                // eliminated, mirroring the normal "nowhere to retreat" rule.
                if (csInsanityReflectedRetreatUnits.any) {
                    csInsanityReflectedRetreatUnits.%(u => !eliminated.has(u) && u.region == arena && u.health != Killed).foreach { u =>
                        // AN.unitsAt: a still-Building Cathedral is not a Unit and does
                        // not block this forced retreat (no-op for every other faction).
                        val dests = arena.connectedForRetreat.%(r => AN.unitsAt(u.faction.opponent, r).none)
                        if (dests.any) {
                            val r = dests.first
                            retreat(u, r)
                            log(Insanity.styled(CS) + ":", u.short, "forced to retreat to", r)
                        }
                        else {
                            log(Insanity.styled(CS) + ":", u.short, "eliminated — nowhere to retreat")
                            eliminate(u)
                        }
                    }
                    csInsanityReflectedRetreatUnits = $
                }

                // Dreamlands: Pains the Zoogs reflected onto Ghouls that came with Necrophagy.
                while (zoogGhoulPains > 0 && zoogGhouls.any) {
                    val u = game.unit(zoogGhouls.head)
                    zoogGhouls = zoogGhouls.drop(1)
                    zoogGhoulPains -= 1

                    if (u.region == arena) {
                        val l = arena.connectedForRetreat.%(r => game.zoogsIn(r).not)

                        if (l.any) {
                            val chooser = factions.%(_.can(Madness)).starting.|(u.faction)
                            return Ask(chooser).each(l)(r => DreamlandsGhoulRetreatAction(chooser, u, r).as(r)("Retreat", u, "to"))
                        }

                        log(u, "had nowhere to retreat and was", "Eliminated".styled("kill"))
                        game.eliminate(u)
                    }
                }

                game.checkGatesLost()

                sides.foreach { s =>
                    if (s.tag(MillionFavoredOnes)) {
                        s.remove(MillionFavoredOnes)

                        // Mind Parasite: OW may still promote its own parasitized Acolytes in the arena
                        // (they fought on the insect side, so they are not in s.forces).
                        val heldAcolytes = MindParasite.heldFrom(s).%(u => u.region == arena && MindParasite.originalUClass(u) == Acolyte)
                        val options = (s.forces.sortA ++ heldAcolytes)./~(u => {
                            val onGateStr = if (u.onGate) " (on gate)" else ""
                            u.uclass match {
                            case MindParasiteCultist if MindParasite.originalFaction(u).has(s) && s.pool(Mutant).any => |(MillionFavoredOnesXAction(s, u.region, u, $(Mutant)).as(u.uclass.styled(u.faction) + onGateStr, "in", u.region, "to", Mutant)(MillionFavoredOnes))
                            case Acolyte if s.pool(Mutant).any      => |(MillionFavoredOnesXAction(s, u.region, u, $(Mutant)).as(u.uclass.styled(u.faction) + onGateStr, "in", u.region, "to", Mutant)(MillionFavoredOnes))
                            case Mutant if s.pool(Abomination).any  => |(MillionFavoredOnesXAction(s, u.region, u, $(Abomination)).as(u.ref.full, "in", u.region, "to", Abomination)(MillionFavoredOnes))
                            case Abomination if s.pool(SpawnOW).any => |(MillionFavoredOnesXAction(s, u.region, u, $(SpawnOW)).as(u.ref.full, "in", u.region, "to", SpawnOW)(MillionFavoredOnes))
                            case SpawnOW if s.pool(Mutant).any      => |(MillionFavoredOnesXAction(s, u.region, u, s.pool(Mutant).num.times(Mutant)).as(u.ref.full, "in", u.region, "to", "Mutant".s(s.pool(Mutant).num).styled(OW))(MillionFavoredOnes))
                            case _ => None
                        }})

                        return Ask(s).list(options).done(BattleDoneAction(s))
                    }
                }

                factions.%(_.oncePerAction.has(Cannibalism)).foreach { f =>
                    f.oncePerAction :-= Cannibalism

                    return Ask(f)
                        .when(f.pool(Acolyte).any)(CannibalismAction(f, arena, Acolyte))
                        .when(f.pool(Wendigo).any)(CannibalismAction(f, arena, Wendigo))
                        .skip(BattleDoneAction(f))
                }

                // DS Directed Energy: post-battle, Avatar Thesis survived, gain power per Chaos Gate
                if (factions.has(DS) && DS.can(DirectedEnergy) && sides.has(DS) && !DS.tag(DirectedEnergy)) {
                    val dsSide = if (attacker == DS) attackers else defenders
                    // HB Fix (2026-08-20): "survived" must include an Avatar Thesis that was PAINED
                    // and retreated, not just one still standing in the arena. A pained unit is moved
                    // out of the arena by retreat() (its region changes), so by PostBattlePhase it is
                    // no longer in dsSide.forces (which is arena-only) — the old check silently missed
                    // it and Directed Energy never prompted. A unit that retreated in THIS battle
                    // still carries the Retreated tag here (it is not cleared until battle cleanup,
                    // ~line 2194), so also count an on-map Avatar Thesis flagged Retreated.
                    val thesisSurvived = dsSide.forces(AvatarThesis).any ||
                        DS.onMap(AvatarThesis).exists(_.tag(Retreated))
                    // Replay-compat guard (2026-08-20): broadening thesisSurvived means existing
                    // games whose pained-Thesis battle predates this fix would now hit a prompt that
                    // was never recorded there — a desync. If we are replaying and the NEXT recorded
                    // action is not the Directed Energy response, suppress the prompt. Live play
                    // (nextReplayActionHint == None) and games that DID record the response are
                    // unaffected, so it still fires going forward.
                    val replayBlocksDE = game.nextReplayActionHint.exists(h =>
                        !h.startsWith("DirectedEnergyPostBattleAction") && !h.startsWith("DirectedEnergySkipAction"))
                    // V2: gain half of the Azathoth marker's position, rounded up (nothing to offer at 0).
                    // A replay that recorded a response still gets the prompt so it stays in step.
                    val dePower = DS.directedEnergyPower
                    val replayExpectsDE = game.nextReplayActionHint.exists(h =>
                        h.startsWith("DirectedEnergyPostBattleAction") || h.startsWith("DirectedEnergySkipAction"))
                    if (thesisSurvived && !replayBlocksDE && (dePower > 0 || replayExpectsDE)) {
                        DS.add(DirectedEnergy)
                        return Ask(DS).add(DirectedEnergyPostBattleAction(DS, dePower)).add(DirectedEnergySkipAction(DS))
                    }
                }

                // Firstborn (FB) Carnage spellbook: if both FB and the opponent lost units in
                // this battle, FB may pay 1 power or flip a spellbook facedown to gain an Elder Sign
                // Carnage must not trigger if it has been flipped facedown (tracked in oncePerGame)
                if (factions.has(FB) && FB.can(Carnage) && sides.has(FB) && !FB.oncePerAction.has(Carnage)) {
                    val opponent = if (attacker == FB) defender else attacker
                    val opKilled = eliminated.%(_.faction == opponent).any
                    val fbKilled = eliminated.%(_.faction == FB).any
                    if (opKilled && fbKilled) {
                        FB.oncePerAction :+= Carnage
                        return Force(FBCarnagePostBattleAction(FB))
                    }
                }

                // Bubastis (BB) Predator: if CatFromUranus fought and enemy lost ≥1 unit, BB picks
                // a lost unit class; enemy must Eliminate one of that class from anywhere on the map.
                // CRIT-3: Predator is OPTIONAL ("may select") — present a Use/Skip pair so BB can decline.
                // Mirrors the Zagazig/Savagery pre-battle Use/Skip pattern (Battle.scala:506-512).
                if (factions.has(BB) && BB.can(Predator) && sides.has(BB) && !BB.oncePerAction.has(Predator) && versusWild(BB).not) {
                    val bbSide = if (attacker == BB) attackers else defenders
                    val bbHadUranus = (bbSide.forces ++ eliminated ++ exempted).%(u => u.faction == BB && u.uclass == CatFromUranus).any
                    if (bbHadUranus) {
                        val enemy = if (attacker == BB) defender else attacker
                        // Predator eliminates ANOTHER unit of a type killed in the battle, so a
                        // lost type is only a legal target if the enemy STILL has a unit of that
                        // class in play to eliminate. A unique unit killed here (e.g. Nyarlathotep)
                        // has no surviving copy and must NOT be offered — otherwise BB is stuck on
                        // a dead-end pick that eliminates nothing and cannot cleanly proceed.
                        // HB fix 2026-08-18 (ref game 669 "Pain for Oblivion").
                        val lostTypes = eliminated.%(_.faction == enemy)./(_.uclass).distinct
                            .%(uc => enemy.allInPlay.%(_.uclass == uc).any)
                        if (lostTypes.any) {
                            BB.oncePerAction :+= Predator
                            return Ask(BB).add(PredatorUseAction(BB)).add(PredatorSkipAction(BB))
                        }
                    }
                }

                // Faceless Blight (FBE) — Succor SBR is now satisfied on ANY Byagoona
                // elimination; see FBEExpansion.eliminate (r_k4D9oqHe).

                // Xyrious Storm (XSS) — PetrichorBattlesAlone SBR (§3.12.1): Petrichor
                // was XSS's ONLY participating Unit in a Battle. Check all XSS units that
                // were in the battle (forces + eliminated + exempted).
                if (factions.has(XSS) && sides.has(XSS) && XSS.needs(PetrichorBattlesAloneReq)) {
                    val xssSide = if (attacker == XSS) attackers else defenders
                    val allXSSParticipants = (xssSide.forces ++ eliminated ++ exempted).%(_.faction == XSS)
                    val petrichorOnly = allXSSParticipants.%(_.uclass == Petrichor).any &&
                        allXSSParticipants.%(_.uclass != Petrichor).none
                    if (petrichorOnly)
                        XSS.satisfy(PetrichorBattlesAloneReq, "Petrichor battles alone")
                }

                // Cat from Neptune — The Final Ritual (Post-Battle): if Cat from Neptune was
                // killed in battle, owner may immediately perform a Ritual of Annihilation
                val catOwner = sides.find(s =>
                    !theFinalRitualResolvedThisBattle.has(s) &&
                    s.loyaltyCards.has(CatFromNeptuneCard) &&
                    // eliminatedByDice, not u.health == Killed: game.eliminate() resets health
                    // to Alive when the figure returns to the pool, so that test never matched.
                    eliminatedByDice.%(u => u.faction == s && u.uclass == CatFromNeptune).any &&
                    s.power >= game.ritualCost)
                if (catOwner.any) {
                    val s = catOwner.get
                    val cost = s.can(Herald).?(5).|(game.ritualCost)

                    implicit val asking = Asking(s)

                    // Standard ritual
                    + TheFinalRitualPostBattleAction(s, cost)

                    // OW: Dragon Descending (2 Doom, once per game, costs same as standard ritual)
                    if (s == OW && s.can(DragonDescending) && !s.oncePerGame.has(DragonDescending) && s.power >= cost)
                        + TheFinalRitualDragonDescendingAction(s, cost)

                    // TS: Hecatomb (can split cost between Power and Death's Head, requires all TH on map)
                    if (s == TS && s.can(Hecatomb) && game.deathsHead > 0 && s.pool(TombHerd).none) {
                        val minPower = max(0, cost - game.deathsHead)
                        val maxPower = min(cost, s.power)
                        (minPower to maxPower).foreach(p => + TheFinalRitualHecatombAction(s, p, cost - p))
                    }

                    // BB: Requires Attention (via Bastet + enemy Cultist, +4 doom + ES bonuses)
                    if (s == BB && s.power >= cost) {
                        val bastetUnits = s.allInPlay.%(_.uclass == Bastet).%(u => u.region.onMap || u.region == BB.moon)
                        bastetUnits.foreach { bastet =>
                            val r = bastet.region
                            val hasEnemyCultist = factions.but(s).exists(e => e.at(r).%(u => u.uclass.utype == Cultist).any)
                            if (hasEnemyCultist)
                                + TheFinalRitualRequiresAttentionAction(s, r, cost)
                        }
                    }

                    + TheFinalRitualSkipAction(s)

                    return asking
                }

                // Xyrious Storm (XSS) — Distant Thunderclap ES check (§3.4.3, independent):
                // If Petrichor participated AND no participants from either side remain in the
                // battle area AND opponent had a non-Cultist unit, XSS gains 1 Elder Sign.
                // This is separate from the excess-pain assignment (which fires at NecrophagyPhase).
                if (factions.has(XSS) && sides.has(XSS)) {
                    val xssSide = if (attacker == XSS) attackers else defenders
                    val opponentSide = if (attacker == XSS) defenders else attackers
                    val opponent = if (attacker == XSS) defender else attacker
                    val petrichorParticipated = (xssSide.forces ++ eliminated.%(_.faction == XSS) ++ exempted.%(_.faction == XSS)).%(_.uclass == Petrichor).any
                    if (petrichorParticipated) {
                        val xssInArena = xssSide.forces.%(_.region == arena).any
                        val opponentInArena = opponentSide.forces.%(_.region == arena).any
                        val opponentHadNonCultist = (opponentSide.forces ++ eliminated.%(_.faction == opponent) ++ exempted.%(_.faction == opponent))
                            .%(_.uclass.utype != Cultist).any
                        if (!xssInArena && !opponentInArena && opponentHadNonCultist) {
                            XSS.takeES(1)
                            log("Distant Thunderclap".styled(XSS) + ": gained", 1.es, "(battle area vacated, opponent had non-Cultist)")
                        }
                    }
                }

                // Fleshmason (FM) — Tendon Flaying (Post-Battle): for each Muscle Stitcher that received
                // a Pain, FM chooses one of three options: (1) Gain 1 Power, (2) Gain 1 Power, (3) Gain 1 Doom.
                // Options 1 and 2 are identical per the design (designer question noted). Each stitcher
                // must choose a different option; options reset after all three are used.
                if (factions.has(FM) && FM.can(TendonFlaying) && sides.has(FM) && !FM.oncePerAction.has(TendonFlaying)) {
                    val fmSide = if (attacker == FM) attackers else defenders
                    // A Pain-retreat resets health to Alive (retreat(u, r)), so by
                    // PostBattlePhase a Stitcher that merely retreated no longer reads
                    // Pained — it carries the Retreated tag until BattleEnd. Without that
                    // test Tendon Flaying only ever fired on a Killed Stitcher.
                    val painedStitchers = (fmSide.forces ++ eliminated.%(_.faction == FM)).%(u =>
                        u.uclass == MuscleStitcher && (u.health == Pained || u.health == Killed || u.tag(Retreated)))
                    if (painedStitchers.any) {
                        FM.oncePerAction :+= TendonFlaying
                        return Ask(FM).add(TendonFlayingMainAction(FM, painedStitchers./(_.ref)))
                    }
                }

                // Fleshmason (FM) — Spiteful Chisel (Post-Battle, part of Screaming Wall ability):
                // If there are no Screaming Walls in FM's pool and an enemy Great Old One was assigned
                // a result (Pain or Kill), return one of FM's captured Acolytes from the enemy's Faction Card.
                if (factions.has(FM) && sides.has(FM) && FM.pool(ScreamingWall).none && !FM.oncePerAction.has(SpitefulChisel)) {
                    val enemy = if (attacker == FM) defender else attacker
                    val enemyGOOHit = (if (attacker == FM) defenders else attackers).forces.%(u =>
                        u.uclass.isGOO && u.health != Alive).any
                    val capturedFMAcolytes = FM.units.%(u => u.region == enemy.prison && u.uclass == Acolyte)
                    if (enemyGOOHit && capturedFMAcolytes.any) {
                        FM.oncePerAction :+= SpitefulChisel
                        return Ask(FM).add(SpitefulChiselMainAction(FM, enemy))
                    }
                }


                // Sphinx Worshippers (SW) — Ceaseless Hunger: Black Sphinx advances the Hunger
                // track by 3 if Killed, else by 1 if Pained this battle (both gated by
                // SWExpansion.ceaselessHungerActive — an enemy-controlled Elder Thing sharing
                // Black Sphinx's region fully blocks this, per the design's ability interaction).
                if (factions.has(SW)) {
                    val swSide = if (attacker == SW) attackers else defenders
                    val bsKilled = (swSide.forces ++ eliminated.%(_.faction == SW)).%(u => u.uclass == BlackSphinx && u.health == Killed).any
                    val bsPained = swSide.forces.%(u => u.uclass == BlackSphinx && u.health == Pained).any
                    if (bsKilled)
                        SWExpansion.gainHunger(SWValues.Hunger_killedGain, BlackSphinx.name + " killed")
                    else if (bsPained)
                        SWExpansion.gainHunger(SWValues.Hunger_painedGain, BlackSphinx.name + " pained")
                }

                // Sphinx Worshippers (SW) — Convert the faithless (Post-Battle SB, design v75).
                // In a battle with Pharoah Kephren: replace one killed/eliminated enemy Cultist
                // with a Hybrid Mummy from the pool, OR take one killed/eliminated enemy Monster
                // as an SW-controlled mummified monster.
                if (factions.has(SW) && SW.can(ConvertTheFaithless) && sides.has(SW) && !SW.oncePerAction.has(ConvertTheFaithless) && versusWild(SW).not) {
                    val swSide = if (attacker == SW) attackers else defenders
                    val kephrenHere = (swSide.forces ++ eliminated.%(_.faction == SW)).%(_.uclass == PharoahKephren).any
                    val enemy = if (attacker == SW) defender else attacker
                    val killedEnemy = eliminated.%(u => u.faction == enemy && !u.region.onMap)
                    val killedCultists = killedEnemy.%(_.uclass.utype == Cultist)./(_.ref)
                    val killedMonsters = killedEnemy.%(_.uclass.utype == Monster)./(_.ref)
                    var opts : $[Action] = $
                    if (killedCultists.any && SW.pool(HybridMummy).any)
                        opts :+= SWConvertCultistAction(SW, killedCultists.head)
                    killedMonsters.foreach(ur => opts :+= SWConvertMonsterAction(SW, ur))
                    if (kephrenHere && opts.any) {
                        SW.oncePerAction :+= ConvertTheFaithless
                        return Ask(SW).list(opts).add(SWConvertSkipAction(SW))
                    }
                }

                // Faceless Blight (FBE) — v16 "Necromantic Spores" (Post-Battle, now
                // bound to identifier AnimatedRush — see FactionFBE.scala header note):
                // if FBE participated, has the SB, controls a Monster in the arena, and
                // an enemy Unit was Killed, offer to Eliminate a controlled Monster and
                // spawn 1 Fungal Thrall per enemy Killed. FBEExpansion resolves it.
                if (factions.has(FBE) && FBE.can(AnimatedRush) && sides.has(FBE) && !FBE.oncePerAction.has(AnimatedRush)) {
                    val enemy = if (attacker == FBE) defender else attacker
                    // A Shapestolen enemy Monster fought FOR FBE this Battle, so if it died it
                    // was NOT an "enemy Killed" — exclude it from the Fungal-Thrall spawn count
                    // (fbeShapestolen still holds these refs here; it is cleared at battle-end,
                    // below the revert loop). Per creator: stolen units must not inflate the count.
                    val enemyKilled = eliminated.%(u => u.faction == enemy && !game.fbeShapestolen.contains(u.ref)).num
                    val fbeMonstersHere = FBE.at(arena).%(_.uclass.utype == Monster).any
                    if (enemyKilled > 0 && fbeMonstersHere) {
                        FBE.oncePerAction :+= AnimatedRush
                        return Ask(FBE)
                            .add(NecromanticSporesMainAction(FBE, enemyKilled))
                            .add(NecromanticSporesSkipAction(FBE))
                    }
                }

                // Faceless Blight (FBE) — Grinning Ghouls (Shapestealing identifier, v16,
                // Pre-Battle, §1.10 SB3): if FBE chose an enemy UnitClass this battle and
                // a Unit of that type was Killed, place a Fungal Thrall in the arena
                // (pool-capped, mirroring Necromantic Spores' spawn cap above).
                if (fbeGrinningGhoulsChosenType.any) {
                    val chosenType = fbeGrinningGhoulsChosenType.get
                    val typeKilled = eliminated.%(u => u.faction != FBE && u.uclass == chosenType).any
                    if (typeKilled && FBE.pool(FungalThrall).any) {
                        FBE.place(FungalThrall, arena)
                        log(Shapestealing.styled(FBE) + " (Grinning Ghouls): placed a", FungalThrall.name.styled(FBE), "in", arena, "—", chosenType.styled(FBE), "was Killed")
                    }
                    fbeGrinningGhoulsChosenType = None
                }

                // Bubastis (BB) Carnivore (alt spellbook): BB gains 1 Doom for each enemy Monster
                // killed or eliminated in this battle.
                // Log-ordering convention (BB Implementation Guide §3.18.16): emit the log line
                // before applying the doom mutation so the player sees the announcement in the
                // expected order relative to the doom delta in the UI.
                if (factions.has(BB) && BB.can(Carnivore) && sides.has(BB) && !BB.oncePerAction.has(Carnivore)) {
                    val enemy = if (attacker == BB) defender else attacker
                    val monstersKilled = eliminatedBy(BB).%(u => u.faction == enemy && u.uclass.utype == Monster).num
                    if (monstersKilled > 0) {
                        BB.oncePerAction :+= Carnivore
                        log(Carnivore.styled(BB) + ": gained", monstersKilled.doom, "for", monstersKilled, "enemy Monster".s(monstersKilled), "killed")
                        BB.doom += monstersKilled
                    }
                }

                // Alt Ancients Sanguinessence: after kills finalized, if AN killed >= 1 enemy unit
                // in or adjacent to a Cathedral area, gain 1 Doom (or 1 Elder Sign if a GOO was killed).
                // Fixed: Check attacker/defender directly instead of sides.has(AN) to handle case where all AN units died
                if (factions.has(AN) && AN.can(Sanguinessence) && (attacker == AN || defender == AN) && !AN.oncePerAction.has(Sanguinessence)) {
                    val enemy = if (attacker == AN) defender else attacker
                    val enemyKilled = eliminated.%(_.faction == enemy)
                    if (enemyKilled.any) {
                        val cathedralAdjacent = game.cathedrals.exists(cr => cr == arena || game.board.connected(cr).has(arena))
                        if (cathedralAdjacent) {
                            AN.oncePerAction :+= Sanguinessence
                            val gooKilled = enemyKilled.%(u => u.uclass.isGOO || (u.uclass == Cathedral && AN.can(HolyGround))).any
                            if (gooKilled) {
                                log(Sanguinessence.styled(AN) + ": gained", 1.es, "(Great Old One killed near Cathedral)")
                                AN.takeES(1)
                            }
                            else {
                                log(Sanguinessence.styled(AN) + ": gained", 1.doom, "(enemy killed near Cathedral)")
                                AN.doom += 1
                            }
                        }
                    }
                }

                // Bug fix Round 4 (Bug 1): Cyclopean Gaze must also fire when an enemy battles FB
                // in a region containing FB's Revenants/Ghatanothoa. The action that triggered the
                // battle "ends" in the arena, so any enemy units still present in the arena after
                // the battle qualify as targets. Build the per-source pain queue from the FB
                // Revenants and Ghatanothoa in the arena and dispatch FBCyclopeanGazePhaseAction
                // with fromBattle=true so it returns to battle flow via FBCyclopeanGazeBattleDoneAction.
                // Round 8 Bug 45: guard with fbCyclopeanGazeFiredThisBattle flag so the
                // CG hook only fires ONCE per battle. After CG completes, FBCyclopeanGazeBattleDoneAction
                // calls proceed() which resumes the battle from PostBattlePhase — this hook would
                // otherwise re-fire with the same sources, causing CG to loop until the enemy
                // had no units left to pain. Set the flag before dispatching CG.
                //
                // Round 8 Bug 59: removed the `sides.has(FB)` check. CG now fires when ANY
                // battle happens in a gaze region (a region with FB Revenants/Ghatanothoa),
                // not just battles where FB is one of the two sides. Per the user: if two
                // non-FB factions battle in a gaze region, CG should still trigger against
                // the attacker. The arena's rev/ghato presence (`revsHere + ghatosHere > 0`)
                // is the only requirement for CG; FB doesn't need to be a battle participant.
                // The `attacker != FB` check remains so FB can't pain themselves if they
                // somehow attacked into a gaze region they own.
                if (factions.has(FB) && FB.can(CyclopeanGaze) && attacker != FB && !fbCyclopeanGazeFiredThisBattle) {
                    // Only count surviving (non-Zeroed) FB Revenants/Ghatanothoa as pain sources.
                    val revsHere = FB.at(arena, RevenantOfKnaa).not(Zeroed).num
                    val ghatosHere = FB.at(arena, Ghatanothoa).not(Zeroed).num
                    val enemyHere = attacker.at(arena).not(Zeroed).%(u => u.uclass.utype != Building).any
                    if ((revsHere + ghatosHere) > 0 && enemyHere) {
                        fbCyclopeanGazeFiredThisBattle = true
                        // SBR v2 (owner ruling 2026-12-25): Cyclopean Gaze happens after the
                        // action has ended, so requirements are checked before it.
                        if (game.sbrTimingV2) {
                            game.sbrFlushKillPending()
                            game.triggers()
                        }
                        // One source per Revenant + one per Ghatanothoa, all in the arena
                        val sources : $[FBCyclopeanGazeSource] =
                            revsHere.times(FBCyclopeanGazeSource(arena, RevenantOfKnaa)) ++
                            ghatosHere.times(FBCyclopeanGazeSource(arena, Ghatanothoa))
                        return Force(FBCyclopeanGazePhaseAction(FB, attacker, sources, fromBattle = true))
                    }
                }

                // TT Fulmination: if Ubbo was killed this battle and TT has Fulmination, offer permanent removal
                // Fire here (after all kills/pains assigned) so totalKills is the final count
                if (game.ttFulminationPending) {
                    game.ttFulminationPending = false
                    val totalKills = ttFulminationKillCount
                    return DelayedContinue(50, Ask(TT)
                        .add(TTFulminationTakeAction(TT, totalKills))
                        .add(TTFulminationDeclineAction(TT)))
                }

                // Colour Out of Space (CS) Spectral Collapse (§3.10.4): post-battle, if a Globule
                // sits in the arena and 1+ units were killed/eliminated this battle, offer the
                // trigger sequentially — CS always first (whether or not it was in this battle),
                // then the attacker, then the defender. The first to accept rolls one combat die
                // (Kill → 1 Elder Sign, Pain → 1 Doom) and the Globule collapses. Once any accepts
                // (or all decline) the chain resumes the battle via proceed(). Guarded once-per-action
                // so re-entering PostBattlePhase after proceed() does not re-arm it.
                if (factions.has(CS) && CS.can(SpectralCollapse) && !CS.oncePerAction.has(SpectralCollapse) &&
                    CS.at(arena).%(_.uclass == LuminousGlobule).not(Zeroed).any && eliminated.any) {
                    CS.oncePerAction :+= SpectralCollapse
                    val queue = $(CS) ++ $(attacker, defender).%(_ != CS).%!(DreamlandsExpansion.wild)
                    if (queue.any)
                        return Ask(queue.head)
                            .add(CSSpectralCollapseUseAction(queue.head, arena, queue.tail))
                            .add(CSSpectralCollapseSkipAction(queue.head, arena, queue.tail))
                }

                // DGT Mayhem (White Rider → God's Plague): During Post-Battle, if Pestilence
                // is present and 2+ Pains are assigned to enemy Units in total, flip and gain 1 ES.
                if (game.setup.has(DGT) && sides.has(DGT) && DGT.has(WhiteRider) && !DGT.has(GodsPlague)) {
                    val pestilencePresent = DGT.forces.exists(_.uclass == Pestilence)
                    if (pestilencePresent) {
                        // Count pains assigned to enemy units (health == Pained)
                        val enemyPains = sides.but(DGT)./~(_.forces).count(_.health == Pained)
                        if (enemyPains >= DGTValues.Mayhem_pains) {
                            DGTExpansion.flipSpellbook(DGT, WhiteRider, GodsPlague, "Mayhem")
                        }
                    }
                }

                // Tribulation v16 (TRB) White Rider flip: During Post-Battle, if Pestilence is
                // present and 2+ Pains are assigned to enemy Units in total, flip and gain 1 ES.
                // Same shape as DGT's Mayhem above, unrelated faction/design — own flip tracking
                // (game.trbFlipped, see FactionTRB.scala header note).
                if (game.setup.has(TRB) && sides.has(TRB) && TRB.has(TRBWhiteRider) && !game.trbFlipped.contains(TRBWhiteRider)) {
                    val trbPestilencePresent = TRB.forces.exists(_.uclass == TRBPestilence)
                    if (trbPestilencePresent) {
                        val trbEnemyPains = sides.but(TRB)./~(_.forces).count(_.health == Pained)
                        if (trbEnemyPains >= TRBValues.WhiteRider_painsToFlip) {
                            TRBExpansion.flipRider(TRBWhiteRider, "Post-Battle")
                        }
                    }
                }

                jump(BattleEnd)

            case BattleEnd =>
                // Firstborn (FB): reset the Carnage once-per-battle flag at end of battle
                if (factions.has(FB))
                    FB.oncePerAction :-= Carnage

                // NOTE: CS Insanity result-reflection now happens at RESOLUTION time, not here —
                // Kills in EliminatePhase and Pains in MadnessPhase (see csInsanityReflect). The
                // reflected-Kill counters (csInsanityAtkKillsReflected / csInsanityDefKillsReflected)
                // are consumed by Firstborn's Augury just below so reflected (now-applied) Kills are
                // not ALSO banked as "unapplied".

                // Firstborn (FB) Augury: after battle ends, count Kill results that were not applied
                // (e.g. more kills than enemy units) and store them on the Augury spellbook for later use.
                // Round 5 bug fix: surplus kills must be computed PER SIDE SEPARATELY, then summed,
                // with each per-side surplus clamped at zero so one side's undercount doesn't cancel
                // the other side's surplus. By the time BattleEnd runs, EliminatePhase has already moved
                // every killed unit into the battle-level `exempted` list (see EliminatePhase, line ~768),
                // so counting `exempted` units by faction gives the true per-side kill/elimination total.
                if (factions.has(FB) && FB.can(Augury) && sides.has(FB)) {
                    // Attacker side: kills rolled minus defender units actually killed/eliminated,
                    // minus any of the attacker's surplus Kills CS Insanity reflected onto the
                    // attacker's own units at EliminatePhase (already applied, so not unapplied).
                    val attackerKillsRolled = attackers.rolls.count(_ == Kill)
                    val defenderUnitsKilled = exempted.count(_.faction == defender)
                    val attackerSurplus = max(0, attackerKillsRolled - defenderUnitsKilled - csInsanityAtkKillsReflected)

                    // Defender side: kills rolled minus attacker units actually killed/eliminated,
                    // minus any of the defender's surplus Kills CS Insanity reflected onto the
                    // defender's own units at EliminatePhase (already applied, so not unapplied).
                    val defenderKillsRolled = defenders.rolls.count(_ == Kill)
                    val attackerUnitsKilled = exempted.count(_.faction == attacker)
                    val defenderSurplus = max(0, defenderKillsRolled - attackerUnitsKilled - csInsanityDefKillsReflected)

                    val unapplied = attackerSurplus + defenderSurplus
                    if (unapplied > 0) {
                        game.fbAuguryKills += unapplied
                        log(FB, Augury.styled(FB) + ": stored", unapplied, "Kill" + (unapplied > 1).?("s").|(("")), "(" + game.fbAuguryKills, "total)")
                    }
                }

                sides.foreach(_.forces.foreach(u => u.health = Alive))
                sides.foreach(_.forces.foreach(_.remove(Retreated)))
                sides.foreach(_.forces.foreach(_.remove(Zeroed)))
                game.factions.foreach(_.units.foreach(u => if (u.health == Pained) u.health = Alive))
                game.factions.foreach(_.units.foreach(_.remove(Retreated)))

                // Defilers Court (DC) Eschar (§1.10 + §3.10.4): post-battle, DC
                // gains 1 Sin per Mindless Husk that was Killed in Battle.
                if (factions.has(DC) && DC.can(Eschar) && sides.has(DC)) {
                    val killedHusks = eliminated.count(u => u.faction == DC && u.uclass == MindlessHusk)
                    if (killedHusks > 0) {
                        // HB Fix 96: clamp Sin grant to dcSinCap = 2 * ritualMarker
                        val gained = game.grantDCSin(killedHusks)
                        if (gained > 0)
                            log(DC, Eschar.styled(DC) + ": gained", gained.toString.styled("dc"), "Sin from", killedHusks, "killed", MindlessHusk.styled(DC),
                                "(now", game.dcSin.toString.styled("dc") + ")")
                        if (gained < killedHusks)
                            log(DC, Eschar.styled(DC) + ": Sin capped at", game.dcSinCap.toString.styled("dc"), "(2 × Ritual Marker " + game.dcRitualMarkerPosition + ")")
                    }
                }

                exempted.foreach(_.remove(Hidden))
                // A Flying Polyp that hid itself (or was hidden by another) is not in its side's forces when
                // those are cleared, so it kept its "used" mark and could never use Invisibility again.
                exempted.foreach(_.remove(Invised))
                exempted.foreach(_.remove(Absorbed))

                attacker.battled :+= arena

                if (game.nexed.none && attacker.hasAllSB.not)
                    attacker.acted = true

                // Albino Penguins: return surviving transferred penguins to original owner
                // Check each battle side for penguins that have an original owner recorded
                val processedRefs = scala.collection.mutable.Set[UnitRef]()
                sides.foreach { battleSide =>
                    battleSide.units.%(_.uclass == AlbinoPenguins).foreach { u =>
                        penguinOriginalOwner.get(u.ref).foreach { originalOwner =>
                            if (originalOwner != battleSide && !processedRefs.contains(u.ref)) {
                                processedRefs += u.ref
                                // Transfer back: remove from battle side, create under original owner
                                battleSide.units :-= u
                                val returned = new UnitFigure(originalOwner, AlbinoPenguins, u.index, u.region)
                                originalOwner.units :+= returned
                                log("Laughingstock".styled("nt") + ":", AlbinoPenguins.styled(originalOwner), "returned to", originalOwner.full)
                            }
                        }
                    }
                }

                // Faceless Blight (FBE): clear per-battle state. Shapestolen units revert
                // to their original owner when battle ends (Shapestealing is battle-scoped only).
                // First, restore shapestolen units to their original sides.
                game.fbeShapestolen.foreach { ref =>
                    // Find the unit in FBE's forces list (it was moved there during combat)
                    val fbeSide = if (attacker == FBE) attackers else defenders
                    fbeSide.forces.%(_.ref == ref).foreach { u =>
                        // Move it back to its original owner's side
                        val originalFaction = u.faction  // .faction still holds the original owner
                        val originalSide = if (originalFaction == attacker) attackers else defenders
                        if (originalFaction != FBE) {
                            fbeSide.forces :-= u
                            originalSide.forces :+= u
                        }
                    }
                }
                game.fbeShapestolen = $
                game.fbeByagoonaKillPrevented = false

                // Sphinx Worshippers (SW): clear the dual-power (Mummies Curse / Life from
                // Death) same-battle mutual-exclusion flag — it only applies within one battle.
                game.swLifeFromDeathUsedThisBattle = false

                game.battle = None

                // Fix: refresh CG snapshot after battle. Retreats/pains moved units
                // to new regions — those arrivals are NOT actions and must not trigger CG.
                if (game.factions.has(FB) && game.fbHasCGActive) {
                    val gazeRegions = game.board.regions.%(r => FB.at(r, RevenantOfKnaa).any || FB.at(r, Ghatanothoa).any)
                    game.factions.but(FB).foreach { f =>
                        gazeRegions.foreach { r =>
                            game.fbCyclopeanGazeSnapshot += (f, r) -> f.at(r).%(_.uclass.utype != Building).num
                        }
                    }
                }

                val battleTerminus : ForcedAction =
                    // Cat from Neptune: The Final Ritual — if ritual reached Instant Death, end game
                    if (theFinalRitualResolvedThisBattle.any && game.ritualTrack(game.ritualMarker) == 999)
                        GameOverPhaseAction
                    else if (game.csCorruptedRendingActor.any) {
                        // Corrupted Rending (§1.8): this battle was FORCED by CS between two other
                        // factions. Post-battle control returns to CS's own turn, not the declarant.
                        val cs = game.csCorruptedRendingActor.get
                        game.csCorruptedRendingActor = None
                        AfterAction(cs)
                    }
                    else if (game.watcherForcedBattleThen.any) {
                        // Yuggoth (The Watcher): this battle was FORCED by its own Attack sequence,
                        // not by `attacker`'s (TheWatcherFaction's) own turn — same escape hatch as
                        // Corrupted Rending above. Post-battle control returns to the forced-sequence
                        // continuation (re-checks remaining Factions present, or the next Attack).
                        val then = game.watcherForcedBattleThen.get
                        game.watcherForcedBattleThen = None
                        // No AfterAction here, so settle YS Passion now (a Cultist Killed by
                        // The Watcher must give 1 Power at once, not after the next Action).
                        YSExpansion.awardPassion()(game)
                        then
                    }
                    else if (game.queue.starting.?(_.effect.has(FromBelow)))
                        ProceedBattlesAction
                    else
                        AfterAction(attacker)

                // Post-battle Chronophage: a mid-battle move (e.g. Necrophagy) armed this.
                // The battle is now fully resolved (game.battle = None above), so fire the
                // ordinary Gate→Gate Hound teleport offer for each armed owner, chaining the
                // battle terminus after it. (The battle object with these vars is discarded.)
                houndPostBattleMoveArmed.distinct.foldRight(battleTerminus)((f, then) => CronophageAfterMoveAction(f, then))

        }
    }

    def perform(a : Action) : Continue = a match {
        // PROCEED
        case VelvetFanCaptureAction(self, uRef) =>
            val u = game.unit(uRef)
            // Moonbeast: capturing a Moonbeast that is blocking an enemy Spellbook must
            // release that block — the figure is now out of play (on the capturer's Loyalty
            // Card), so it can no longer be "on" the victim's Spellbook. Without this, the
            // block lingers forever (no premature return, no Doom Phase auto-return can ever
            // find it, since both key off the same moonbeastOnSpellbook map).
            if (game.moonbeastOnSpellbook.contains(uRef)) {
                val (mbTarget, mbSb) = game.moonbeastOnSpellbook(uRef)
                mbTarget.oncePerGame = mbTarget.oncePerGame.but(mbSb)
                game.moonbeastOnSpellbook -= uRef
            }
            // Non-standard capture: trigger YS Passion if applicable (skip if already eliminated)
            if (u.uclass.utype == Cultist && !eliminated.exists(_.ref == u.ref))
                YSExpansion.passionOnCapture(u)(game)
            // Card: "place it on this card; that Unit is considered to be out of play"
            // Penguin: if transferred, return to original owner first
            val origOwner = penguinOriginalOwner.get(u.ref)
            if (origOwner.any) {
                penguinOriginalOwner -= u.ref
                u.faction.units :-= u
                val returned = new UnitFigure(origOwner.get, u.uclass, u.index, VelvetFanHold(self))
                origOwner.get.units :+= returned
                exempt(u)
                log(self.full, "Velvet Fan".styled("nt") + ": captured", u.uclass.styled(origOwner.get), "onto Loyalty Card")
            } else {
                exempt(u)
                u.region = VelvetFanHold(self)
                u.health = Alive
                log(self.full, "Velvet Fan".styled("nt") + ": captured", u.uclass.styled(u.faction), "onto Loyalty Card")
            }
            // ONE unit only — jump past Velvet Fan phase
            jump(CthughaFireVampiresPhase)

        case VelvetFanSkipAction(self) =>
            jump(CthughaFireVampiresPhase)

        case FireVampiresSpareAction(self, uRef) =>
            val u = game.unit(uRef)
            u.health = Spared(Pained)
            self.power += 1
            // Firestorm spellbook: also gain 1 ES per spare
            if (self.upgrades.has(Firestorm) && !self.oncePerGame.has(Firestorm)) {
                self.takeES(1)
                log(self.full, "Fire Vampires".styled("nt") + " + " + Firestorm.styled(self) + ": spared", u.uclass.styled(u.faction), "for", 1.power, "and", 1.es)
            } else {
                log(self.full, "Fire Vampires".styled("nt") + ": spared", u.uclass.styled(u.faction), "for", 1.power)
            }
            // Re-offer remaining killed
            val moreKilled = self.opponent.forces.%(_.health == Killed)
            if (moreKilled.any)
                Ask(self)
                    .each(moreKilled)(u2 => FireVampiresSpareAction(self, u2.ref))
                    .add(FireVampiresSkipAction(self))
            else {
                fireVampiresUsed :+= self
                proceed()
            }

        case FireVampiresSkipAction(self) =>
            fireVampiresUsed :+= self
            proceed()

        case PrimeCauseChooseUnitAction(self, uRef) =>
            // [2026-05-23] Show pool units AS WELL AS faction GOOs whose awaken
            // conditions are met in the battle region. Per user: faction GOOs
            // that have been awakened once (and are now in pool) can be
            // re-awakened via Prime Cause IF the standard awaken conditions
            // for THIS region are met. `self.awakenCost(uc, r)` returns Some
            // only when the awaken conditions are satisfied; we filter on that.
            val battleRegion = game.unit(uRef).region
            val poolNonGoo  = self.pool.%(!_.uclass.isGOO)./(_.uclass).distinct
            val poolGooKnown = self.pool.%(_.uclass.isGOO).%(u =>
                u.uclass.isInstanceOf[FactionUnitClass] && self.awakenCost(u.uclass, battleRegion).nonEmpty
            )./(_.uclass).distinct
            val poolUnits = (poolNonGoo ++ poolGooKnown).distinct
            Ask(self).each(poolUnits)(uc => PrimeCauseChooseReplacementAction(self, uRef, uc)).add(PrimeCauseCancelReplacementAction(self))

        case PrimeCauseChooseReplacementAction(self, oldRef, newUC) =>
            primeCauseUsed :+= self
            val oldUnit = game.unit(oldRef)
            val r = oldUnit.region
            val isES = oldUnit.uclass == ElderShoggoth
            // [2026-05-23] Cost is half the CURRENT cost of the NEW unit:
            //   awakenCost(newUC, r)/2 for faction GOOs (so GC re-awakening
            //   Cthulhu for 2 = 4/2; awakening conditions enforced by the
            //   filter in PrimeCauseChooseUnitAction).
            //   summonCost(newUC, r)/2 for everything else (already applies
            //   faction discounts: BG Brainless drops Reanimated to 0; Yothan
            //   without Extinction → 3 = 6/2; with Extinction → 2 = 4/2; etc.).
            //   Replacing an Elder Shoggoth itself still costs 0.
            val cost = if (isES) 0
                       else if (newUC.isGOO) self.awakenCost(newUC, r).getOrElse(self.gooValue(newUC)) / 2
                       else self.summonCost(newUC, r) / 2
            // [2026-05-23] Prime Cause logs split into 4 separate events per user spec:
            //   1) unit removed, 2) unit replaced, 3) ES given (GOO penalty), 4) doom given (Terror penalty)
            //   Cost-paid log kept as a 5th (cost > 0 only).
            // Remove old unit
            game.eliminate(oldUnit)
            self.forces :-= oldUnit
            log(self.full, "Prime Cause".styled("nt") + ": removed", oldUnit.uclass.styled(self), "from", r)
            // Place new unit (guard: ensure pool has the unit)
            val newUnit = if (self.pool(newUC).any) {
                val u = self.pool(newUC).first
                self.place(newUC, r)
                u
            } else {
                val u = new UnitFigure(self, newUC, self.units.%(_.uclass == newUC).num + 1, r)
                self.units :+= u
                u
            }
            self.forces :+= newUnit
            log(self.full, "Prime Cause".styled("nt") + ": replaced with", newUC.styled(self), "in", r)
            // Cost
            if (cost > 0) {
                self.power -= cost
                log(self.full, "Prime Cause".styled("nt") + ": paid", cost.power)
            }
            // Penalties (based on the REPLACED unit's type; ES replacement = no penalty).
            if (!isES) {
                if (oldUnit.uclass.utype == Terror) {
                    val enemy = self.opponent
                    enemy.doom += 1
                    log(enemy.full, "Prime Cause".styled("nt") + ": gained", 1.doom, "(Terror replaced)")
                }
                if (oldUnit.uclass.isGOO) {
                    val enemy = self.opponent
                    enemy.takeES(1)
                    log(enemy.full, "Prime Cause".styled("nt") + ": gained", 1.es, "(GOO replaced)")
                }
            }
            proceed()

        case PrimeCauseSkipAction(self) =>
            // Mark this side as having used (declined) Prime Cause so the re-evaluated
            // ElderShoggothPrimeCausePhase advances past it instead of re-asking the same
            // menu forever. Without this the Skip option loops back to the choose-unit menu.
            primeCauseUsed :+= self
            proceed()

        case PrimeCauseCancelReplacementAction(self) =>
            val units = self.forces.%(_.health != Killed)./(_.ref)
            Ask(self)
                .each(units)(u => PrimeCauseChooseUnitAction(self, u))
                .add(PrimeCauseSkipAction(self))

        case QuachilDustToDustRemoveAction(self, uRef, quOwner) =>
            val u = game.unit(uRef)
            // Remove from battle forces first
            exempt(u)
            // Permanently remove from game
            self.units = self.units.%(_.ref != uRef)
            log(self.full, "permanently removed", u.uclass.styled(self), "from the game via", "Dust to Dust".styled("nt"))
            proceed()

        case QuachilDustToDustESAction(self, uRef, quOwner) =>
            val u = game.unit(uRef)
            if (game.tiFuryFilter(quOwner, $(u)).none)
                return proceed()
            quOwner.takeES(1)
            log(quOwner.full, "gained", 1.es, "from", "Dust to Dust".styled("nt"), "(", u.uclass.styled(self), "killed)")
            // Unit is still killed — exempt from forces and eliminate normally
            exempt(u)
            eliminate(u)
            proceed()

        case DholePlanetaryESAction(self, e, opponent) =>
            // Now that the owner has acted, mark the side processed and exempt the killed Dhole so
            // the phase won't re-trigger. (Kept out of the phase itself to keep it idempotent while
            // the Ask is pending — see DholePlanetaryDestructionPhase.) Don't eliminate here;
            // a later phase handles that (avoids stale UnitRef crash).
            dholePlanetaryProcessed :+= self
            self.forces(Dhole).%(_.health == Killed).foreach(exempt)
            // Award the Elder Signs inside a recorded action, so the journal/admin log and player
            // log stay in sync (mirrors QuachilDustToDustESAction / HarbingerESAction).
            self.takeES(e)
            log(Dhole.styled(self), "Planetary Destruction".styled("nt") + ":", self.full, "gained", e.es)
            // Dreamlands: the Bhole and the Zoogs have no Doom or Power to gain.
            if (DreamlandsExpansion.wild(opponent))
                return proceed()
            // Mandatory: owner chooses what the enemy gains; enemy gains it.
            Ask(self)
                .add(DholePlanetaryDestructionDoomAction(self, opponent))
                .add(DholePlanetaryDestructionPowerAction(self, opponent))

        case DholePlanetaryDestructionDoomAction(self, opponent) =>
            opponent.doom += 2
            log(self.full, "chose", 2.doom, "for", opponent.full, "from", "Planetary Destruction".styled(self))
            proceed()

        case DholePlanetaryDestructionPowerAction(self, opponent) =>
            opponent.power += 2
            log(self.full, "chose", "2 Power".styled("power"), "for", opponent.full, "from", "Planetary Destruction".styled(self))
            proceed()

        case BloodthirstChooseFactionAction(self, target) =>
            // Convert 2 of target's Pains to 1 Kill (implicit converts target Faction to Side)
            target.rolls = target.rolls.diff($(Pain, Pain))
            target.rolls :+= Kill
            self.bloodthirstUsed += 1
            log(self.full, "Bloodthirst".styled("nt") + ": converted", target.full + "'s 2", Pain, "→ 1", Kill)
            proceed()

        case BloodthirstDoneAction(self) =>
            // Skip remaining Bloodthirst for this side
            val spiders = self.forces.%(_.uclass == LengSpiderUnit).num
            self.bloodthirstUsed = spiders
            proceed()

        case LaughingstockMoveAction(self, uRef) =>
            val u = game.unit(uRef)
            u.region = arena
            log(self.full, "Laughingstock".styled("nt") + ": moved", AlbinoPenguins.styled(self), "to battle area")
            if (sides.has(self)) {
                // Owner IS in battle — penguin stays with owner, loop back for more
                jump(LaughingstockPhase)
            } else {
                // Owner NOT in battle — choose which faction to transfer penguin to
                Ask(self)
                    .add(LaughingstockSideAction(self, attacker))
                    .add(LaughingstockSideAction(self, defender))
            }

        case LaughingstockSideAction(self, side) =>
            // Full faction transfer (same pattern as Y'Golonac Orifices)
            // Penguin "belongs to that player until the battle's end"
            val penguinsInArena = self.at(arena).%(_.uclass == AlbinoPenguins).%(u => !penguinOriginalOwner.contains(u.ref))
            penguinsInArena.headOption.foreach { u =>
                // Record original owner for post-battle return
                val origRef = u.ref
                penguinOriginalOwner += (origRef -> self)
                // Remove from original owner
                self.units :-= u
                // Create under new owner (same pattern as Y'Golonac line 645)
                val transferred = new UnitFigure(side, AlbinoPenguins, u.index, arena)
                side.units :+= transferred
                // Also record the new ref for return lookup
                penguinOriginalOwner += (transferred.ref -> self)
                log(self.full, "Laughingstock".styled("nt") + ":", AlbinoPenguins.styled(side), "transferred to", side.full, "for battle")
            }
            // Loop back for more penguins
            jump(LaughingstockPhase)

        case LaughingstockDoneAction(self) =>
            jump(BattleStart)

        case BattleDoneAction(self) =>
            proceed()

        case BattleProceedAction(bf) =>
            jump(bf)

        case BattleAssignOrderAction(af) =>
            assignOrderDecided = true
            assignAttackerFirst = af
            jump(AssignDefenderKills)

        case CSInsanityKillFoldAction(self) =>
            // Kill-fold trigger — armed right after the roll, before any Kill lands. Compute Kill
            // overflow here (kills are final once channel-power has resolved) and re-enter the kill
            // phase to fold it into normal player-driven Kill assignment. Runs identically on live
            // and replay. Pain overflow is armed by its own trigger at Necrophagy, where the pain
            // count and surviving enemy capacity are final (measuring earlier under-reflects).
            csInsanityKillFoldDecided = true
            csInsanityKillFoldArmed = true
            csInsanityComputeFold(true)
            jump(AssignDefenderKills)

        case CSInsanityPainFoldAction(self) =>
            // Pain-fold trigger — armed right after Necrophagy, before pain assignment, so overflow
            // is measured against the final pain count and surviving enemy units.
            csInsanityPainFoldDecided = true
            csInsanityPainFoldArmed = true
            csInsanityComputeFold(false)
            // Insanity reflection log: one line per rolling faction that had unassignable overflow,
            // combining its reflected Kills and Pains and omitting a zero component (so a pains-only
            // or kills-only reflection never prints "0 kills"/"0 pains"). Emitted here, post-Necrophagy,
            // where BOTH overflow counts are final — Kills were computed at the earlier kill-fold
            // trigger and persist; Pains were just computed above. The reflected results then fold
            // into each side's normal player-driven assignment. Deterministic on live and replay.
            $(attacker, defender).foreach { roller =>
                if (roller != CS && DreamlandsExpansion.wild(roller).not) {
                    val k = csInsanityFoldedKills(roller)
                    val p = csInsanityFoldedPains(roller)
                    if (k > 0 || p > 0) {
                        val kStr = (k > 0).?(k + " Kill" + (k > 1).?("s").|("")).|("")
                        val pStr = (p > 0).?(p + " Pain" + (p > 1).?("s").|("")).|("")
                        val what = if (k > 0 && p > 0) kStr + " and " + pStr else kStr + pStr
                        log(CS, Insanity.styled(CS) + ": reflected", what, "back onto", roller.full + "'s own units in", arena)
                    }
                }
            }
            jump(NecrophagyPhase)

        case PreBattleDoneAction(self, bf) =>
            // Energy Nexus Pre-Battle variant: fires after all other pre-battle powers
            // Gives SL a full turn, then battle resumes at PreRoll (skipping pre-battle)
            sides.foreach { f =>
                val side = if (f == attacker) attackers else defenders
                if (f.can(EnergyNexusPB) && side.tag(EnergyNexusPB).not && side.forces(Wizard).any) {
                    side.add(EnergyNexusPB)
                    game.nexed = $(arena)
                    game.battleResumePhase = |("PreRoll")
                    f.log("used", EnergyNexus, "in", arena)
                    return Force(PreMainAction(f))
                }
            }
            jump(bf)

        case EnergyNexusPreBattleAction(self) =>
            // Sleeper interrupts THIS battle (per region, before every battle incl. each
            // Grasping Dead region) to take a full turn; the battle then resumes at PreRoll.
            // Mirrors the EnergyNexusPB auto-fire in PreBattleDoneAction, but triggered by an
            // explicit menu choice so it surfaces at each arena's pre-battle rather than only
            // at the batch-start queue interrupt.
            // Re-queue THIS battle and clear game.battle exactly as the auto-fire path does, so
            // that when Sleeper's interrupt turn ends the battle is pulled back off the queue via
            // ProceedBattlesAction, which clears game.nexed. Without this, nexed stayed set after
            // the turn and the NEXT player's turn prompt rendered as "Energy Nexus" (a Sleeper-only
            // power leaking onto e.g. Firstborn).
            game.nexed = $(arena)
            game.battleResumePhase = |("PreRoll")
            self.log("used", EnergyNexus, "in", arena)
            game.queue = $(game.battle.get) ++ game.queue
            game.battle = None
            // Energy Nexus grants ONE action originating in the arena. Reset acted so Sleeper
            // reaches its FULL MainAction menu even when it already acted this round (e.g. a
            // Grasping Dead chain battle). The single action taken flips acted back to true via
            // EndAction, so MainAction then lands on the Sleeper terminator branch (controls +
            // Skip) — Sleeper cannot take a second action. Without this reset, an already-acted
            // Sleeper went straight to the terminator and Energy Nexus did nothing.
            self.acted = false
            Force(PreMainAction(self))

        // ROLL
        case BattleRollAction(f, rolls, next) =>
            f.rolls ++= rolls

            // Hagarg Ryonis: adds 3 Pains automatically (rolls no dice)
            val hr = f.forces(HagargRyonis).not(Zeroed)
            if (hr.any) {
                val pains = $(Pain, Pain, Pain)
                f.rolls ++= pains
                log(HagargRyonis.styled(f), "adds", pains.mkString(" "))
            }

            // Sphinx Worshippers (SW) — Queen Nitokris rolls (combatBase + current Hunger)
            // real dice (counted in SW.strength) AND adds Pains equal to the current Hunger
            // Track (design v75: resultsCalc "Adds pains = Current Hunger Track").
            if (game.factions.has(SW)) {
                val nk = f.forces(QueenNitokris).not(Zeroed)
                if (nk.any) {
                    val n = game.swHunger * SWValues.QueenNitokris_painsPerHunger
                    if (n > 0) {
                        val pains = n.times(Pain)
                        f.rolls ++= pains
                        log(QueenNitokris.styled(f), "adds", pains.mkString(" "))
                    }
                }

                // Sphinx Worshippers (SW) — Black Sphinx: adds 1 Kill plus Pains equal to the
                // current Hunger Track automatically (rolls no dice; design v75 resultsCalc
                // "Adds 1 kill + pains = current Hunger Track"). Elder Thing Mind Control can
                // fully suppress this (Ceaseless Hunger is an Ongoing ability).
                val bs = f.forces(BlackSphinx).not(Zeroed)
                if (bs.any && !ElderThingMindControl.suppresses(bs.head)) {
                    val kills = SWValues.BlackSphinx_kills.times(Kill)
                    val pains = (game.swHunger * SWValues.BlackSphinx_painsPerHunger).times(Pain)
                    if (kills.any || pains.any) {
                        f.rolls ++= kills ++ pains
                        log(BlackSphinx.styled(f), "adds", (kills ++ pains).mkString(" "))
                    }
                }
            }

            val sv = f.forces(StarVampire)

            if (rolls.num > sv.num)
                log(f, "rolled", rolls.drop(sv.num).mkString(" "))

            0.until(sv.num).foreach { i =>
                log(StarVampire.styled(f), "rolled", rolls(i))

                if (f.opponent.real)
                    rolls(i) match {
                        case Pain if f.opponent.power > 0 =>
                            f.opponent.power -= 1
                            f.power += 1
                            log(StarVampire.styled(f), "Sapping".styled("nt") + ": drained", 1.power, "from", f.opponent, "with a", "Pain".styled("pain"))
                        case Kill if f.opponent.doom > 0 =>
                            f.opponent.doom -= 1
                            f.doom += 1
                            log(StarVampire.styled(f), "Sapping".styled("nt") + ": drained", 1.doom, "from", f.opponent, "with a", "Kill".styled("kill"))
                        case _ =>
                    }
            }

            if (rolls.num >= 6)
                f.satisfy(Roll6DiceInBattle, "Roll " + rolls.num + " dice in Battle")

            // DGT Ruin (Red Rider → God's Sword): During Battle, if War is present and
            // DGT rolls 10 or more combat dice total, flip the spellbook and gain 1 ES.
            if (game.setup.has(DGT) && f == DGT && DGT.has(RedRider) && !DGT.has(GodsSword)) {
                val warPresent = f.forces.exists(_.uclass == War)
                if (warPresent && f.rolls.num >= DGTValues.Ruin_dice) {
                    DGTExpansion.flipSpellbook(DGT, RedRider, GodsSword, "Ruin")
                }
            }

            // Tribulation v16 (TRB) Red Rider flip: During Battle, if War is present and TRB
            // rolls 13 or more combat dice total, flip and gain 1 ES. Same shape as DGT's Ruin
            // above, unrelated faction/design — own value key, own unit class (TRBWar).
            if (game.setup.has(TRB) && f == TRB && TRB.has(TRBRedRider) && !game.trbFlipped.contains(TRBRedRider)) {
                val trbWarPresent = f.forces.exists(_.uclass == TRBWar)
                if (trbWarPresent && f.rolls.num >= TRBValues.RedRider_diceToFlip) {
                    TRBExpansion.flipRider(TRBRedRider, "Battle")
                }
            }

            // FM Crumbling Yawp: satisfied by FM rolling N+ combat dice in a single roll.
            if (game.setup.has(FM) && f == FM && FM.needs(CrumblingYawpReq) && rolls.num >= FMValues.CrumblingYawpReq_dice) {
                FM.satisfy(CrumblingYawpReq, CrumblingYawpReq.text)
            }

            jump(next)

        // ASSIGN
        case AssignKillAction(_, _, _, u) =>
            assignKill(u)

            // DGT Despair (Pale Rider → God's Hand): During Post-Battle, if Death is present
            // and a Kill is assigned to a 3-cost or higher enemy Unit, flip and gain 1 ES.
            if (game.setup.has(DGT) && sides.has(DGT) && DGT.has(PaleRider) && !DGT.has(GodsHand)) {
                val deathPresent = DGT.forces.exists(_.uclass == Death)
                val enemyUnit = game.unit(u)
                val isEnemy = enemyUnit.faction != DGT
                val is3PlusCost = enemyUnit.uclass.cost >= DGTValues.Despair_minCost
                if (deathPresent && isEnemy && is3PlusCost && enemyUnit.health == Killed) {
                    DGTExpansion.flipSpellbook(DGT, PaleRider, GodsHand, "Despair")
                }
            }

            // Tribulation v16 (TRB) Pale Rider flip: During Post-Battle, if Death is present
            // and a Kill is assigned to a 3-cost or higher enemy Unit, flip and gain 1 ES. Same
            // shape as DGT's Despair above, unrelated faction/design — own unit class (TRBDeath).
            if (game.setup.has(TRB) && sides.has(TRB) && TRB.has(TRBPaleRider) && !game.trbFlipped.contains(TRBPaleRider)) {
                val trbDeathPresent = TRB.forces.exists(_.uclass == TRBDeath)
                val trbEnemyUnit = game.unit(u)
                val trbIsEnemy = trbEnemyUnit.faction != TRB
                val trbIs3PlusCost = trbEnemyUnit.uclass.cost >= TRBValues.PaleRider_minCostToFlip
                if (trbDeathPresent && trbIsEnemy && trbIs3PlusCost && trbEnemyUnit.health == Killed) {
                    TRBExpansion.flipRider(TRBPaleRider, "Post-Battle")
                }
            }

            // TT Martyrdom: if TT's High Priest is killed, convert all kills on TT's other units to pains
            if (u.faction == TT && u.uclass == HighPriest && (u : UnitFigure).health == Killed && TT.can(Martyrdom)) {
                val ttSide = if (attacker == TT) attackers else defenders
                ttSide.forces.%(u2 => u2.ref != u && u2.health == Killed).foreach { u2 =>
                    u2.health = Pained
                    log(Martyrdom.styled(TT) + ": kill on", u2.uclass.styled(TT), "converted to Pain")
                }
            }
            // TT Fulmination: if Ubbo-Sathla is killed, set pending flag — prompt fires at PostBattlePhase
            // so totalKills includes all kills assigned this battle, not just those assigned before Ubbo
            if (u.faction == TT && u.uclass == UbboSathla && (u : UnitFigure).health == Killed && TT.can(Fulmination) && !game.ttUbboFulminated) {
                game.ttFulminationPending = true
            }
            if (azathothNeedsKillRoll) {
                azathothNeedsKillRoll = false
                RollD6(_ => "Daemon Sultan — roll for Azathoth glyph reduction", roll => AzathothDaemonSultanKillRollAction(u.faction, roll))
            }
            else
                proceed()

        case AssignPainAction(_, _, _, u) =>
            assignPain(u)
            proceed()

        case AzathothDaemonSultanKillRollAction(self, roll) =>
            game.azathothGlyphPosition -= roll
            log("Azathoth Daemon Sultan".styled("nt") + ":", "Azathoth".styled(self), "hit — rolled", s"$roll, glyph now at", game.azathothGlyphPosition)
            if (game.azathothGlyphPosition <= 0) {
                game.azathothGlyphPosition = 0
                log("Azathoth".styled(self), "glyph reached 0 — eliminated!")
                val azUnit = sides.flatMap(_.forces).%(_.uclass == AzathothIGOO).head
                azUnit.health = Killed
            }
            proceed()

        // RETREAT
        case RetreatOrderAction(self, a, b) =>
            if (a == attacker)
                jump(AttackerDefenderRetreats)
            else
                jump(DefenderAttackerRetreats)

        case RetreatUnitAction(self, u, r) =>
            // Guard: unit may have been eliminated mid-battle (e.g. Dhole Planetary Destruction)
            val exists = u.faction.units.exists(uf => uf.uclass == u.uclass && uf.index == u.index)
            if (exists) {
                val origin = u.region
                val subterraneTag = (u.faction == TB).??(TBExpansion.tbSubterraneTag(origin, r))
                retreat(u, r)
                log(u, "retreated to", r, subterraneTag)
            }
            proceed()

        case RetreatAllAction(self, f, r) =>
            val refugees = f.forces.%(_.health == Pained)

            if (refugees.any) {
                val origins = refugees./(_.region)
                val subterraneTag = (f == TB).??(origins./(o => TBExpansion.tbSubterraneTag(o, r)).%(_.any).headOption.|(""))
                refugees.foreach(u => retreat(u, r))
                log(refugees./(_.short).mkString(", "), "retreated to", r, subterraneTag)
            }

            proceed()

        case RetreatSeparatelyAction(self, f, l) =>
            val pained = f.forces.%(_.health == Pained)
            // TB Subterrane (owner request): mantleDest above is recomputed fresh each
            // time retreat(s) runs, and only offers the Mantle when this arena currently
            // contains a TB Tentacle. If a Tentacle is retreated first here, the arena
            // loses that Tentacle before the REST of the pained units get their turn,
            // silently taking away their Mantle option. Fix: when retreating "separately"
            // and both Tentacle and non-Tentacle units are pained together, always send a
            // non-Tentacle unit through first; Tentacles retreat last, once nothing else
            // in this arena still needs the Subterrane/Mantle edge.
            val u = if (f == TB && TB.has(Subterrane) && pained.exists(_.uclass == Tentacle) && pained.exists(_.uclass != Tentacle))
                pained.%(_.uclass != Tentacle).first
            else
                pained.first
            Ask(self).each(l)(r => RetreatUnitAction(self, u, r).as(r)("Retreat", u, "to"))

        // Tombstalker (TS) Oleaginous: execute retreat for a pained Gla'aki or Deep Tendril, then re-check for more
        case OleaginousRetreatAction(self, ur, r) =>
            val u = game.unit(ur)
            retreat(u, r)
            log(u, "retreated to", r, "with", Oleaginous, "(Pain became Retreat)")
            // Chronophage: this Pain-became-Retreat moved TS's own Gla'aki/Deep Tendril mid-
            // battle. Per owner direction, fire the Hound offer AFTER the battle fully resolves.
            houndPostBattleMoveArmed = (houndPostBattleMoveArmed :+ self).distinct
            proceed()

        case EliminateNoWayAction(self, u) =>
            if (self == DS && u.goo && u.uclass.isInstanceOf[FactionUnitClass] && DS.all(AvatarSynthesis).any) {
                val sacrificeOptions = DS.goos.%(o => o.ref != u && o.health == Alive && o.uclass.isInstanceOf[FactionUnitClass])
                if (sacrificeOptions.any) {
                    val options = sacrificeOptions./(sacrificed =>
                        CosmicRulerSacrificeAction(DS, u, sacrificed)
                            .as("Eliminate", sacrificed)(CosmicRuler.styled(DS), "save", u, "from elimination")
                    )
                    return Ask(DS).list(options).skip(CosmicRulerDeclineNoWayAction(DS, u))
                }
            }
            if (self.tag(Emissary) && u.uclass == Nyarlathotep) {
                self.log("had nowhere to retreat but", u, "remained as an", Emissary)
            }
            else {
                if (furySpares(u).not) {
                    self.log("had nowhere to retreat and eliminated", u)
                    eliminate(u)
                }
            }
            self.forces.foreach(_.health = Alive)
            proceed()

        case CosmicRulerDeclineAction(_) =>
            jump(BloatedWomanVelvetFanPhase)

        case CosmicRulerDeclineNoWayAction(self, u) =>
            if (furySpares(u).not) {
                self.log("had nowhere to retreat and eliminated", u)
                eliminate(u)
            }
            self.forces.foreach(_.health = Alive)
            proceed()

        // DEVOUR
        case DevourPreBattleAction(self) =>
            Ask(answers(self.opponent)).each(self.opponent.forces.vulnerable.sortP)(u => DevourAction(self.opponent, u).as(u.ref.full)(Devour))

        case DevourAction(self, u) =>
            u.faction.opponent.add(Devour)
            if (furySpares(u).not) {
                eliminate(u)
                log(u, "was devoured by", self.opponent)
            }
            proceed()

        // ABSORB
        case AbsorbPreBattleAction(self) =>
            val shoggoths = self.forces(Shoggoth)
            val actions = shoggoths./(u => AbsorberAction(self, u).as(u.ref.full)("Absorb with"))

            if (shoggoths./(_.state.sorted).distinct.num == 1)
                Ask(self).list(actions.take(1))
            else
                Ask(self).list(actions).cancel

        case AbsorberAction(self, u) =>
            Ask(self).each(self.forces.but(u).vulnerable)(t => AbsorbeeAction(self, u, t).as((t.uclass == Shoggoth).??("Another"), t)("Absorb with", u.ref.full)).cancel

        case AbsorbeeAction(self, u, t) =>
            0.to(t.count(Absorbed)).foreach(_ => u.add(Absorbed))
            eliminateBy(t, t.faction)
            log(u, "absorbed", t, "and increased its strength by", (3 + t.count(Absorbed) * 3).str)
            proceed()

        // ABDUCT
        case AbductPreBattleAction(self) =>
            val u = self.forces(Nightgaunt).head
            Ask(answers(self.opponent)).each(self.opponent.forces.vulnerable)(t => AbductAction(self.opponent, u, t))

        case AbductAction(self, u, t) =>
            eliminateBy(u, u.faction)
            if (furySpares(t).not) {
                eliminate(t)
                log(t, "was abducted by", u)
            }
            proceed()

        // INVISIBILITY
        case InvisibilityPreBattleAction(self) =>
            val u = self.forces(FlyingPolyp).not(Invised).head
            Ask(self).each((self.opponent.forces ++ self.forces).vulnerable)(t => InvisibilityAction(self, u, t).as(t.ref.full, (u == t).?("(self)"))(u, "makes invisible")).cancel

        case InvisibilityAction(self, u, t) =>
            t.add(Hidden)
            exempt(t)

            u.add(Invised)

            if (u == t)
                log(u, "hid itself")
            else
                log(t, "was hidden by", u)

            proceed()

        // SEEK AND DESTROY
        // Dunwich: Wizard "Magician" — first menu: Muster or Skip
        case MagicianMainAction(self) =>
            Ask(self).group("Wizard Whateley: Magician".styled("nt") + " — muster a unit as if it were the Doom Phase")
                .add(MagicianChooseUnitAction(self))
                .cancel

        // Dunwich: Wizard "Magician" — second menu: categorized units (all costs already reflect
        // Lavinia's Doom-Phase halving when she is controlled).
        case MagicianChooseUnitAction(self) =>
            implicit val asking = Asking(self)

            val onMap = game.factions./~(_.units).%(_.region.inPlay)./(_.uclass).distinct

            // 1) Awaken unclaimed iGOOs (Monsters by type)
            val igoos = game.loyaltyCards.of[IGOOLoyaltyCard]
                .%(c => !(c == GhatanotoaIGOOCard && game.factions.has(FB)))
                .%(c => !(c == GlaakiIGOOCard && game.factions.has(TS)))
                .%(c => c != DireYogSothothCard)
                .%(c => onMap.has(c.unit).not)
                ./(c => (c.unit, (Some(c) : |[LoyaltyCard]), game.laviniaCost(self, game.igooCost(self, c), true), 0))
                .%(t => t._3 <= self.power)

            // 2) Summon neutral units whose card `self` already holds
            val held = self.loyaltyCards.%(c => c.is[NeutralMonsterLoyaltyCard] || c.is[NeutralTerrorLoyaltyCard] || c.is[WhateleyLoyaltyCard])
                .%(c => self.pool.%(_.uclass == c.unit).any)
                ./(c => (c.unit, (None : |[LoyaltyCard]), game.laviniaCost(self, c.unit.cost, true), 0))
                .%(t => t._3 <= self.power)

            // 3) Take unclaimed neutral Monster/Terror Loyalty Cards
            val neutralCards = (game.loyaltyCards.of[NeutralMonsterLoyaltyCard] ++ game.loyaltyCards.of[NeutralTerrorLoyaltyCard])
                ./(c => (c.unit, (Some(c) : |[LoyaltyCard]), game.laviniaCost(self, c.power, true), game.laviniaCost(self, c.doom, true)))
                .%(t => t._3 <= self.power && t._4 <= self.doom)

            // 4) Take Whateley Clan cards (Cultists)
            val whateleys = game.whateleyCardsAvailable(self).%(c => onMap.has(c.unit).not)
                ./(c => (c.unit, (Some(c) : |[LoyaltyCard]), game.laviniaCost(self, c.cost, true), 0))
                .%(t => t._3 <= self.power)

            // Categorize by unit type
            val monsters = (igoos ++ held ++ neutralCards.%(t => t._1.utype == Monster))
                .distinctBy(_._1).sortBy(_._1.name)
            val terrors = neutralCards.%(t => t._1.utype == Terror)
                .distinctBy(_._1).sortBy(_._1.name)
            val cultists = whateleys
                .distinctBy(_._1).sortBy(_._1.name)

            // Ask is immutable (group/list return a NEW Ask) — must reassign, or the unit rows
            // (and their ? icons) are silently dropped and the menu renders empty.
            var ask = Ask(self).group("Choose a loyalty card")

            // Add categories only if they have units
            if (monsters.any)
                ask = ask.group("Neutral Monsters").list(monsters.map{ case (uc, card, power, doom) => MagicianMusterAction(self, uc, card, power, doom) })
            if (terrors.any)
                ask = ask.group("Neutral Terrors").list(terrors.map{ case (uc, card, power, doom) => MagicianMusterAction(self, uc, card, power, doom) })
            if (cultists.any)
                ask = ask.group("Neutral Cultists").list(cultists.map{ case (uc, card, power, doom) => MagicianMusterAction(self, uc, card, power, doom) })

            ask.cancel

        case MagicianMusterAction(self, uc, card, power, doom) =>
            self.power -= power
            self.doom -= doom
            // Claim any acquired Loyalty Card (a Whateley may be taken from a rival's card).
            val prior = card./~(c => game.factions.find(_.loyaltyCards.has(c)))
            card.foreach { c =>
                game.factions.foreach(o => o.loyaltyCards :-= c)
                game.loyaltyCards :-= c
                self.loyaltyCards :+= c
            }
            magicianMusteredThisBattle = (magicianMusteredThisBattle :+ self).distinct
            // Bring a Pool copy (creating one for an iGOO / freshly-claimed card) into the arena so
            // it joins the current battle. Strength is recomputed from forces at PreRoll.
            if (self.pool.%(_.uclass == uc).none)
                self.units :+= new UnitFigure(self, uc, self.units.%(_.uclass == uc).num + 1, self.reserve)
            val u = self.pool.%(_.uclass == uc).head
            u.region = arena
            self.forces :+= u
            val paid = $((power > 0).??(power.power), (doom > 0).??(doom.doom)).but("").some./(_.mkString(" and ")).|("no cost")
            log(self, "Magician".styled("nt") + ": mustered", uc.styled(self), "into the battle for", paid, prior./(o => "(card taken from " + o.full + ")").|(""))
            proceed()

        case SeekAndDestroyPreBattleAction(self) =>
            val us = self.all(HuntingHorror).%(_.region != arena)
            Ask(self).each(us)(u => SeekAndDestroyAction(self, u.uclass, u.region)).cancel

        case SeekAndDestroyAction(self, uc, r) =>
            val u = self.at(r).one(uc)
            u.region = arena
            self.forces :+= u
            log(u, "flew from", r)
            // Chronophage: a pre-battle move happened → arm the Hound-join offer for self.
            houndPreBattleMoveArmed = (houndPreBattleMoveArmed :+ self).distinct
            proceed()

        // CAT FROM MERCURY — NEEDS AFFECTION (Pre-Battle)
        case NeedsAffectionPreBattleAction(self) =>
            val monsters = self.forces.%(_.uclass.utype == Monster)
            Ask(self).each(monsters)(m => NeedsAffectionReplaceAction(self, m.ref)).cancel

        case NeedsAffectionReplaceAction(self, uRef) =>
            val monster = self.forces.%(_.ref == uRef).head
            eliminateBy(monster, self)
            log("Needs Affection".styled("nt") + ":", monster.uclass.styled(self), "in", arena, "eliminated")

            // Place acolyte from pool into battle, mirroring Magician pattern
            val acolyte = self.pool(Acolyte).head
            acolyte.region = arena
            self.forces :+= acolyte
            log("Needs Affection".styled("nt") + ":", Acolyte.styled(self), "placed in", arena)

            // Re-offer if more monsters and acolytes available
            if (self.forces.%(_.uclass.utype == Monster).any && self.pool(Acolyte).any)
                Force(NeedsAffectionPreBattleAction(self))
            else
                proceed()

        // Chronophage: teleport the owner's Hound into this battle (Gate→Gate). Mirrors
        // Seek & Destroy's join: set region, add to that side's forces, resume. `self` is
        // the side of the battle that owns the Hound card.
        case HoundJoinBattleAction(self) =>
            self.allInPlay.%(u => u.uclass == HoundOfTindalos && u.region != arena && HoundOfTindalosGates.has(u.region)).headOption.foreach { hound =>
                val from = hound.region
                hound.region = arena
                hound.onGate = false
                self.forces :+= hound
                log(hound, "Cronophage".styled("nt") + ": teleported from", from, "into the battle")
            }
            houndJoinedThisBattle = (houndJoinedThisBattle :+ self).distinct
            // Strength is (re)computed at PreRoll from forces, mirroring Seek & Destroy.
            proceed()

        // YIG SNAKEBITE — enemy assigns extra kill
        case YigSnakebiteAssignAction(self, yigOwner, uc) =>
            val u = self.forces.%(_.uclass == uc).%(u => canAssignKills(u) > 0).sortBy(_.uclass.cost).head
            assignKill(u)
            log(u.uclass.styled(self), "was", "killed".styled("kill"), "by", "Snakebite".styled("nt"))
            if (azathothNeedsKillRoll) {
                azathothNeedsKillRoll = false
                if (game.nextReplayActionHint.exists(h => h.contains("AzathothDaemonSultanKillRoll"))) {
                    RollD6(_ => "Daemon Sultan — roll for Azathoth glyph reduction", roll => AzathothDaemonSultanKillRollAction(u.faction, roll))
                }
                else {
                    val roll = (1::2::3::4::5::6).shuffleSeed(game.azathothGlyphPosition * 7 + 31).first
                    game.azathothGlyphPosition -= roll
                    log("Azathoth Daemon Sultan".styled("nt") + ":", "Azathoth".styled(u.faction), "hit — rolled", s"$roll, glyph now at", game.azathothGlyphPosition)
                    if (game.azathothGlyphPosition <= 0) {
                        game.azathothGlyphPosition = 0
                        log("Azathoth".styled(u.faction), "glyph reached 0 — eliminated!")
                        u.health = Killed
                    }
                    jump(HarbingerKillPhase)
                }
            }
            else
                jump(HarbingerKillPhase)

        // CTHUGHA COMBAT CHOICE (pre-battle)
        case CthughaCombatChooseGOOAction(self, enemy, goo, combat) =>
            val mySide = if (self == attacker) attackers else defenders
            mySide.str += combat
            mySide.cthughaCombatBonus = combat
            log(self, "Cthugha".styled("nt") + ": combat =", combat, "(matching", goo.styled(enemy) + ")")
            jump(PreRoll)

        // DIRECTED ENERGY (DS alternate post-battle)
        case DirectedEnergyPostBattleAction(self, n) =>
            self.power += n
            self.oncePerTurn :+= DirectedEnergy
            // Older games recorded the V1 amount (1 per Chaos Gate); only cite the marker when it set the amount
            if (n == DS.directedEnergyPower)
                self.log("gained", n.power, "from", DirectedEnergy.styled(self), "(Azathoth marker " + game.azathothTrack + ")")
            else
                self.log("gained", n.power, "from", DirectedEnergy.styled(self))
            proceed()

        // Skipping does NOT flip the spellbook facedown; flipping is the cost of using it.
        // The per-battle guard is the Side tag added at the offer site (DS.add(DirectedEnergy)).
        case DirectedEnergySkipAction(self) =>
            proceed()

        // CAT FROM NEPTUNE — THE FINAL RITUAL (Post-Battle)
        case TheFinalRitualPostBattleAction(self, cost) =>
            theFinalRitualResolvedThisBattle = (theFinalRitualResolvedThisBattle :+ self).distinct
            game.theFinalRitualInProgress = true
            log("The Final Ritual".styled("nt") + ":", self, "performs Ritual of Annihilation")
            Force(RitualAction(self, cost, 1))

        case TheFinalRitualSkipAction(self) =>
            theFinalRitualResolvedThisBattle = (theFinalRitualResolvedThisBattle :+ self).distinct
            log("The Final Ritual".styled("nt") + ":", self, "declined the ritual")
            proceed()

        // CAT FROM NEPTUNE — THE FINAL RITUAL SPECIAL VARIANTS (Post-Battle)
        case TheFinalRitualDragonDescendingAction(self, cost) =>
            theFinalRitualResolvedThisBattle = (theFinalRitualResolvedThisBattle :+ self).distinct
            game.theFinalRitualInProgress = true
            OW.oncePerGame :+= DragonDescending
            OW.log("used", DragonDescending)
            log("The Final Ritual".styled("nt") + ":", self, "performs Ritual with", DragonDescending)
            Force(RitualAction(self, cost, 2))

        case TheFinalRitualHecatombAction(self, power, dh) =>
            theFinalRitualResolvedThisBattle = (theFinalRitualResolvedThisBattle :+ self).distinct
            game.theFinalRitualInProgress = true
            game.deathsHead -= dh
            if (dh > 0)
                self.log("Hecatomb: using", dh.toString.styled("kill"), "Death's Head toward Ritual of Annihilation")
            log("The Final Ritual".styled("nt") + ":", self, "performs Ritual with", Hecatomb)
            if (power == 0) {
                // Pure DH Hecatomb path: same logic as FactionTS.scala TSHecatombRitualCostAction
                val brood = self.enemies.%(_.has(TheBrood))
                val gates = self.allGates
                val valid = gates.%!(r => brood.exists(_.at(r)(Filth).any))
                val doom = valid.num
                val esGoo = if (self == TB) self.goos.factionGOOs.any.??(1) else self.goos.factionGOOs.num
                val es = esGoo + self.can(Consecration).??($(0, 1, 1, 1, 2)(game.cathedrals.num))
                val sycophants = game.factions.but(self).%(_.has(Sycophancy))
                if (sycophants.any)
                    Force(TTSycophancyChainAction(sycophants, self, doom, SycHecatombResume(es)))
                else
                    Force(TSHecatombResumeAction(self, doom, es))
            } else
                Force(RitualAction(self, power, 1))

        case TheFinalRitualRequiresAttentionAction(self, r, cost) =>
            theFinalRitualResolvedThisBattle = (theFinalRitualResolvedThisBattle :+ self).distinct
            game.theFinalRitualInProgress = true
            val enemyGate  = factions.but(self).exists(_.gates.has(r))
            val enemyGOO   = factions.but(self).exists(e => e.at(r).%(_.uclass.isGOO).any || (AN.can(HolyGround) && e.at(r, Cathedral).any))
            val esBonus    = enemyGate.??(1) + enemyGOO.??(2)
            self.power -= cost
            log("The Final Ritual".styled("nt") + ":", self, "performs Ritual with", RequiresAttention.styled(BB), "in", r)
            val sycophants = game.factions.but(self).%(_.has(Sycophancy))
            if (sycophants.any)
                Force(TTSycophancyChainAction(sycophants, self, 4, SycRequiresAttentionResume(r, esBonus)))
            else
                Force(RequiresAttentionResumeAction(self, r, 4, esBonus))

        // FIENDISH SPAWN (DS alternate pre-battle)
        // V2: place exactly half of (8 minus the Azathoth marker), rounded up, Monsters or Acolytes
        // of your choice (fewer only if the pool runs out). No "Done" until all are placed.
        // Replay-safe: old V1 games had a Done button; it is shown only when a replay's next recorded action is Done.
        case FiendishSpawnPreBattleAction(self) =>
            val types = DS.fiendishSpawnPool(self)./(_.uclass).distinct
            val replayExpectsDone = game.nextReplayActionHint.exists(_.startsWith("FiendishSpawnDoneAction"))
            Ask(self).each(types)(uc => FiendishSpawnChooseAction(self, uc, 0)).when(replayExpectsDone)(FiendishSpawnDoneAction(self))

        case FiendishSpawnChooseAction(self, uc, placed) =>
            val u = self.pool(uc).head
            u.region = arena
            // Add to battle forces so the larva participates in combat
            self.forces :+= u
            self.log("placed", uc.styled(self), "in", arena, "via", FiendishSpawn.styled(self))
            val totalPlaced = placed + 1
            // Older games (V1: up to 2 Larvae, with a Done button) recorded fewer placements;
            // when replaying and the next recorded action is not another placement, stop here.
            val replayStops = game.nextReplayActionHint.exists(h => !h.startsWith("FiendishSpawnChooseAction"))
            if (totalPlaced >= DS.fiendishSpawnCount || replayStops) {
                self.add(FiendishSpawn)
                self.oncePerTurn :+= FiendishSpawn
                proceed()
            } else {
                val pool = DS.fiendishSpawnPool(self)
                if (pool.any) {
                    val types = pool./(_.uclass).distinct
                    Ask(self).each(types)(uc2 => FiendishSpawnChooseAction(self, uc2, totalPlaced))
                } else {
                    self.add(FiendishSpawn)
                    self.oncePerTurn :+= FiendishSpawn
                    proceed()
                }
            }

        case FiendishSpawnDoneAction(self) =>
            self.add(FiendishSpawn)
            self.oncePerTurn :+= FiendishSpawn
            proceed()

        // DEMAND SACRIFICE
        case DemandSacrificePreBattleAction(self) =>
            Ask(self.opponent)
                .add(DemandSacrificeKillsArePainsAction(self.opponent).as("Rolled", "Kills".styled("kill"), "become", "Pains".styled("pain"))(DemandSacrifice))
                .add(DemandSacrificeProvideESAction(self.opponent).as(self, "gains", 1.es)(DemandSacrifice))

        case DemandSacrificeProvideESAction(self) =>
            self.opponent.takeES(1)
            self.opponent.add(DemandSacrifice)
            self.opponent.log("got", 1.es, "from", DemandSacrifice)
            proceed()

        case DemandSacrificeKillsArePainsAction(self) =>
            self.add(KillsArePains)
            self.log("will roll", "Kills".styled("kill"), "as", "Pains".styled("pain"), "due to", DemandSacrifice)
            proceed()

        // HOWL
        case HowlPreBattleAction(self) =>
            self.add(Howl)

            val e = self.opponent
            val l = e.forces.%(_.canBeMoved)

            Ask(e.real.?(e).|(self)).each(e.forces.%(_.canBeMoved))(u => HowlUnitAction(e, u).as(u)("Retreat unit from", Howl))

        case HowlUnitAction(self, u) =>
            Ask(answers(self)).each(arena.connectedForRetreat)(r => HowlAction(self, u, r).as(r)("Retreat", u.ref.full, "to"))

        case HowlAction(self, u, r) =>
            self.forces :-= u
            game.fbSuppressCGForPlacement = true
            u.region = r
            game.fbSuppressCGForPlacement = false
            u.onGate = false
            log(u, "was howled to", r)
            // Dreamlands: a Zoog outside the Citadels is Eliminated, without reflecting a Pain
            DreamlandsExpansion.cullZoogs()
            DreamlandsExpansion.stripZoogGates()
            // Chronophage: Howl forced `self` (the enemy) to move its own unit pre-battle, so
            // arm the Hound-join offer for that faction. `self` is a battle side (the Howler's
            // opponent). No-op unless it owns the Hound card with a Hound in a Gate area.
            houndPreBattleMoveArmed = (houndPreBattleMoveArmed :+ self).distinct
            proceed()

        // FM: Terrifying Shriek (Pre-Battle with Bone Sculptor)
        case TerrifyingShriekPreBattleAction(self) =>
            val e = self.opponent
            val retreatableUnits = e.forces.%(_.canBeMoved)
            // Log on ACTIVATION (not only after the retreat resolves) so the affected
            // player sees why they are being asked to retreat a unit (bug r_YH9zNpDf).
            log(self, "used", TerrifyingShriek.styled(FM) + " (Bone Sculptor present):", e, "must retreat a unit")
            Ask(e.real.?(e).|(self)).each(retreatableUnits)(u => TerrifyingShriekUnitAction(e, u).as(u)("Retreat unit from", TerrifyingShriek))

        case TerrifyingShriekUnitAction(self, u) =>
            // This is a PAIN retreat, so it uses the normal Pain adjacency rule: the unit
            // may not retreat into an Area containing the opponent's (FM's) Units. Howl
            // offers every connected Area unfiltered; Terrifying Shriek must not. If every
            // adjacent Area is occupied, the unit is eliminated for having nowhere to go,
            // exactly as a regular Pain would (bugHistory 14/31).
            val dests = arena.connectedForRetreat.%(r => AN.unitsAt(self.opponent, r).none)
            if (dests.none) {
                // The ability is still spent even when the unit has nowhere to go.
                FM.oncePerAction :+= TerrifyingShriek
                Ask(answers(self)).add(EliminateNoWayAction(self, u).as(u)("Nowhere to retreat, a terrified unit is eliminated"))
            }
            else
                Ask(answers(self)).each(dests)(r => TerrifyingShriekRetreatAction(self, u, r).as(r)("Retreat", u.ref.full, "to"))

        case TerrifyingShriekRetreatAction(self, u, r) =>
            self.forces :-= u
            game.fbSuppressCGForPlacement = true
            u.region = r
            game.fbSuppressCGForPlacement = false
            u.onGate = false
            log(self, TerrifyingShriek.styled(FM) + ":", u, "was terrified and retreated to", r)
            DreamlandsExpansion.cullZoogs()
            DreamlandsExpansion.stripZoogGates()
            FM.oncePerAction :+= TerrifyingShriek
            proceed()

        // HARBINGER
        case HarbingerPowerAction(self, u, n) =>
            self.power += n
            self.log("got", n.power, "as", Harbinger)

            HarbingerAction(self, u)

        case HarbingerESAction(self, u, e) =>
            self.takeES(e)
            self.log("gained", e.es, "as", Harbinger)

            HarbingerAction(self, u)

        case HarbingerAction(self, u) =>
            u.add(Harbinged)

            if (u.uclass == Nyogtha)
                u.faction.forces(Nyogtha).but(u).foreach(_.add(Harbinged))

            if (u.uclass == ShuddeMellHead || u.uclass == ShuddeMellSegment)
                u.faction.units.%(x => x.uclass == ShuddeMellHead || x.uclass == ShuddeMellSegment).but(u).foreach(_.add(Harbinged))

            proceed()

        // NECROPHAGY
        case NecrophagyAction(self, u, r) =>
            self.oncePerAction :+= Necrophagy

            // Parallel-guide Fix 38: Necrophagy is a Pain-driven forced move; it must NOT trigger
            // FB Cyclopean Gaze.
            game.fbSuppressCGForPlacement = true
            u.region = arena
            game.fbSuppressCGForPlacement = false
            exempt(u)
            sides.foreach(_.rolls :+= Pain)
            if (sides.has(ZoogFaction) && sides.has(self).not)
                zoogGhouls :+= u.ref
            log(u, "came from", "" + r + ",", "causing additonal", Pain, "to both sides")

            // Chronophage: Necrophagy moved a Ghoul into the arena. Per owner direction the
            // Hound trigger fires AFTER the battle fully resolves (not mid-battle) — arm it
            // here; BattleEnd fires the ordinary Gate→Gate teleport offer for self.
            houndPostBattleMoveArmed = (houndPostBattleMoveArmed :+ self).distinct

            proceed()

        // ETERNAL
        case EternalPayAction(self, u, result) =>
            self.power -= 1
            u.health = Spared(Alive)
            self.log("payed", 1.power, "for", Eternal, "to cancel", result, "on", u)
            proceed()

        // BERSERKERGANG
        case BerserkergangAction(self, n, u) =>
            if (furySpares(u).not) {
                eliminate(u)
                log(u, "was eliminated with", Berserkergang)
            }
            // Follow-up picks when more than one Gnoph-Keh was killed: label each option
            // the same way as the first pick (unlabelled options rendered as "N/A"), and
            // proceed if no Monster or Cultist is left to eliminate (an empty Ask would hang).
            val more = self.forces.vulnerable
            if (n > 1 && more.any)
                Ask(self).each(more)(t => BerserkergangAction(self, n - 1, t).as(t.ref.full)(Berserkergang, "eliminates", (n - 1 > 1).?("" + (n - 1) + " more units").|("1 more unit")))
            else
                proceed()

         case CannibalismAction(self, r, uc) =>
             self.log("spawned", uc.styled(self), "in", r, "with", Cannibalism)
             self.place(uc, r)
             proceed()

        // WHIRLWIND (XSS) — passive retreat-destination expansion (§1.10 SB1).
        // "While in Land Areas, Twisters may Retreat to Sea Areas containing enemy Units."
        // No action handlers needed — logic is in the retreat() function above.

        // CHANNEL POWER
        case ChannelPowerAction(self, n) =>
            self.add(ChannelPower)
            self.power -= 1
            self.rolls = self.rolls.%(_ != Miss)
            self.log("rerolled", (n > 0).?("Misses").|("Miss").styled("miss"), "with", ChannelPower)
            RollBattle(self, "" + ChannelPower, n, x => BattleRollAction(self, x, ChannelPowerPhase))

        // MILLION FAVORED ONES
        case MillionFavoredOnesAction(self, r, uc, nw) =>
            self.add(MillionFavoredOnes)
            val t = self.forces(uc).%(_.region == r).first
            exempt(t)
            game.eliminate(t)
            nw.foreach(n => self.place(n, r))
            self.log("promoted", t, "in", r, "to", nw./(_.styled(self)).mkString(", "))
            proceed()

        case MillionFavoredOnesXAction(self, r, ur, nw) =>
            self.add(MillionFavoredOnes)
            val u0 = game.unit(ur)
            exempt(u0)
            val u = MindParasite.reclaim(u0)
            exempt(u)
            // MF1 is a REPLACEMENT, not a kill/elimination — move to reserve directly
            // without calling game.eliminate() which triggers Death March, Passion, etc.
            u.region = self.reserve
            u.onGate = false
            u.health = Alive
            u.state = $
            nw.foreach(n => self.place(n, r))
            self.log("promoted", u, "in", r, "to", nw./(_.styled(self)).mkString(", "))
            proceed()

        // UNHOLY GROUND
        case UnholyGroundSkipAction(self) =>
            self.remove(UnholyGround)
            proceed()

        case UnholyGroundAction(self, o, cr) =>
            self.add(UnholyGround)
            game.cathedrals :-= cr
            AN.at(cr, Building).%(_.uclass == Cathedral).starting.foreach(u => game.eliminate(u))
            log("Cathedral".styled(self), "in", cr, "was removed with", UnholyGround)
            // Oct 2026: Watcher immune to elimination; lower position by 1 instead
            if (o == TheWatcherFaction) {
                val prev = game.watcherPosition
                game.watcherPosition = math.max(0, prev - 1)
                game.watcherKillsThisBattle += 1
                log("The Watcher".styled("nt") + ":", UnholyGround, "lowers Combat by 1 (", prev, "→", game.watcherPosition + ")")
                if (game.watcherPosition == 0) {
                    log("The Watcher".styled("nt") + ": eliminated (Combat reached 0)")
                    TheWatcherFaction.units.head.region = TheWatcherFaction.reserve
                    game.watcherAsleep = true
                    game.watcherPosition = 12
                    game.watcherAttackQueue = $
                }
                proceed()
            }
            else
                Ask(o)
                    .each(o.forces.goos.distinctBy(_.uclass))(u => UnholyGroundEliminateAction(o, self, u).as(u)(UnholyGround, "eliminates in", arena))
                    .bail(Then(BattleDoneAction(self)))

        case UnholyGroundEliminateAction(self, f, u) =>
            // Round 8 Bug 68: log BEFORE eliminate. For IGOO units (Nyogtha,
            // Tulzscha, Ygolonac), `IGOOsExpansion.eliminate()` actually REMOVES
            // the unit from `f.units` (it doesn't just move it to reserve like
            // normal eliminate). So if we logged after eliminating, the log's
            // attempt to render the UnitRef back to a unit (`Game.unit(ur)`)
            // would throw `None.get` from `.only` because the unit is no longer
            // in `f.units`. Pre-format the log line first, then eliminate.
            if (furySpares(u)) {}
            else
            if (u.uclass == Nyogtha && self.all(Nyogtha).num > 1) {
                log("All", u, "were eliminated with", UnholyGround)

                self.forces(Nyogtha).foreach(eliminate)

                self.all(Nyogtha).foreach(game.eliminate)
            }
            else {
                log(u, "was eliminated with", UnholyGround)

                eliminate(u)
            }

            proceed()

        // SHRIVELING
        case ShrivelingPreBattleAction(self) =>
            Ask(self).each(self.opponent.forces.vulnerable.sortP)(u => ShrivelingAction(self, u).as(u)(Shriveling)).cancel

        case ShrivelingAction(self, u) =>
            self.add(Shriveling)

            val p = u.cultist.?(self.opponent.recruitCost(u.uclass, arena)).|(self.opponent.summonCost(u.uclass, arena))

            val spared = furySpares(u)

            if (spared.not)
                eliminate(u)

            if (spared) {}
            else
            if (self.opponent.real) {
                self.opponent.power += p

                log(u, "was shriveled and", self.opponent, "got", p.power)
            }
            else
                log(u, "was shriveled")

            proceed()

        // COSMIC UNITY
        case CosmicUnityPreBattleAction(self) =>
            Ask(self).each(self.opponent.forces.goos.distinctBy(_.uclass).sortA)(u => CosmicUnityAction(self, u).as(u)(CosmicUnity, "unites")).cancel

        case CosmicUnityAction(self, u) =>
            self.add(CosmicUnity)

            if (u.uclass == Nyogtha && self.opponent.forces(Nyogtha).num > 1) {
                self.opponent.forces(Nyogtha).foreach(_.add(Zeroed))
                self.log("targeted both", Nyogtha.styled(u.faction), "units with", CosmicUnity.styled(self))
            } else {
                u.add(Zeroed)
                self.log("targeted", u, "with", CosmicUnity.styled(self))
            }

            proceed()

        // Firstborn (FB) Augury in battle: replace n Miss dice with Kills from the augury pool
        case FBAuguryBattleReplaceAction(self, n) =>
            val fbSide : Side = if (attacker == FB) attackers else defenders
            var remaining = n
            fbSide.rolls = fbSide.rolls.map { r =>
                if (r == Miss && remaining > 0) { remaining -= 1; Kill }
                else r
            }
            // Skip back to PostRoll re-entry would loop; jump directly to kill assignment
            jump(AssignDefenderKills)

        // Firstborn (FB) Augury: player declined to use augury in battle
        case FBAuguryBattleCancelAction(self) =>
            jump(AssignDefenderKills)

        // Firstborn (FB) Carnage post-battle: FBExpansion handles the Ask/ES logic and returns
        // UnknownContinue; these cases resume battle flow by calling proceed()
        case FBCarnagePayPowerAction(self) =>
            proceed()

        case FBCarnageChooseSpellbookAction(self, _) =>
            proceed()

        case FBCarnageCancelAction(self) =>
            proceed()

        // Bug fix Round 4 (Bug 1): Cyclopean Gaze battle-mode dispatchers. The FB expansion
        // handles the actual chain (FBCyclopeanGazePhaseAction etc.); we just resume battle
        // flow when the marker FBCyclopeanGazeBattleDoneAction fires at the end of the chain.
        case FBCyclopeanGazeBattleDoneAction(self) =>
            proceed()

        // TT TERROR: pre-battle choice — reduce enemy OR boost own combat (1 per Proto-Shoggoth)
        case TTTerrorPreBattleAction(self) =>
            val n = (self : Side).forces(ProtoShoggoth).not(Zeroed).num
            Ask(self)
                .when(versusBhole(self).not)(TTTerrorReduceEnemyAction(self, n))
                .add(TTTerrorBoostOwnAction(self, n))

        case TTTerrorReduceEnemyAction(self, n) =>
            (self : Side).add(TTReduceEnemyCombat)
            self.log(TerrorSB.styled(TT), ": will reduce enemy combat by", n)
            proceed()

        case TTTerrorBoostOwnAction(self, n) =>
            (self : Side).add(TTBoostOwnCombat)
            self.log(TerrorSB.styled(TT), ": will boost own combat by", n)
            proceed()

        // TT FULMINATION: offer when Ubbo-Sathla is assigned a Kill in battle
        case TTFulminationOfferAction(self, totalKills) =>
            Ask(self)
                .add(TTFulminationTakeAction(self, totalKills))
                .add(TTFulminationDeclineAction(self))

        case TTFulminationTakeAction(self, totalKills) =>
            game.ttUbboFulminated = true
            game.factions.%(f => f == self).foreach { f =>
                f.units = f.units.%(u => u.uclass != UbboSathla)
            }
            self.takeES(totalKills)
            self.log(Fulmination.styled(TT), ": removed", UbboSathla.styled(TT), "permanently for", totalKills.es)
            proceed()

        case TTFulminationDeclineAction(self) =>
            self.log(Fulmination.styled(TT), ": declined")
            proceed()

        // BUBASTIS (BB): ZAGAZIG — pre-battle declare (task 3.10.2 / 3.14.2)
        case ZagazigUseAction(self) =>
            (self : Side).add(Zagazig)
            self.log(Zagazig.styled(BB) + ": will swap Kills and Pains after roll")
            proceed()

        case ZagazigSkipAction(self) =>
            battle.zagazigSkipped = true
            self.log(Zagazig.styled(BB) + ": skipped")
            proceed()

        // BUBASTIS (BB): SAVAGERY — pre-battle pay 1 Power for +4 per CatFromSaturn (task 3.10.3 / 3.14.3)
        case SavageryUseAction(self) =>
            val saturnCount = (self : Side).forces.%(_.uclass == CatFromSaturn).num
            val bonus = saturnCount * 4
            self.power -= 1
            (self : Side).add(Savagery)
            (self : Side).str += bonus
            (self : Side).savageryBonus += bonus
            self.log(Savagery.styled(BB) + ": paid", 1.power, "for +" + bonus.str, "strength (" + saturnCount + " Cat".s(saturnCount) + " from Saturn)")
            proceed()

        case SavagerySkipAction(self) =>
            // HB Fix (2026-08-17): mark Savagery handled so the pre-battle offer
            // (gated on !s.tag(Savagery)) does not re-appear. Without this the
            // Skip option looped forever — ref game 669. tag(Savagery) is read
            // ONLY at the offer site, so tagging here has no effect on combat.
            (self : Side).add(Savagery)
            self.log(Savagery.styled(BB) + ": skipped")
            proceed()

        // BUBASTIS (BB): PREDATOR — post-battle chain. BBExpansion handles the Ask/eliminate
        // logic and returns UnknownContinue; these cases resume battle flow by calling proceed().
        case PredatorUseAction(self) =>
            proceed()

        case PredatorSkipAction(self) =>
            proceed()

        case PredatorPickEnemyTypeAction(self, _) =>
            proceed()

        case PredatorTypeChoiceAction(self, _) =>
            proceed()

        case PredatorEnemyEliminateAction(self, _, _) =>
            proceed()

        // ── FACELESS BLIGHT (FBE) battle-action resume cases ──────────────────
        // FBEExpansion performs the FBE-side logic and returns UnknownContinue (or
        // an Ask/Force for sub-menus). These cases resume the battle via proceed().
        // Grinning Ghouls (v16, Shapestealing identifier): the chosen UnitClass is
        // tracked in fbeGrinningGhoulsChosenType; the payoff check (place a Fungal
        // Thrall if a Unit of that type was Killed) happens in PostBattlePhase below.
        case GrinningGhoulsPreBattleAction(self) =>
            proceed()

        case GrinningGhoulsChooseTypeAction(self, _) =>
            proceed()

        case GrinningGhoulsSkipAction(self) =>
            proceed()

        // [LEGACY REPLAY ONLY] old Shapestealing die-roll-steal mechanic, retired in
        // v16. The actual control swap is applied here (Battle owns the live forces
        // lists): the resolved enemy Monster (recorded in game.fbeShapestolen) is
        // moved into FBE's side for this Combat.
        case ShapestealingPreBattleAction(self) =>
            proceed()

        case ShapestealingSkipAction(self) =>
            game.fbeShapestealingUsedThisActionPhase = true
            proceed()

        case ShapestealingTargetAction(self, _) =>
            proceed()

        case ShapestealingRollAction(self, _, _) =>
            proceed()

        case ShapestealingResolveAction(self, enemyMonster, _) =>
            // Shapestealing grants temporary battle-scoped control (FBE rolls combat dice
            // for the stolen unit and assigns its hits). The unit stays owned by its
            // original faction; the tracking in game.fbeShapestolen is cleared at
            // battle-end so control reverts automatically (§1.10 SB3 / §3.10.3).
            // Mark as used for this Action Phase (hard ability).
            game.fbeShapestealingUsedThisActionPhase = true
            // Move any successfully-shapestolen enemy Monster from its owner's side into
            // FBE's side so it rolls and assigns hits as FBE this Combat. Battle owns
            // the live forces lists, so the swap is applied here (not in FactionFBE).
            // Check if this specific unit is in game.fbeShapestolen (set by FactionFBE's
            // handler when roll > cost). Use the enemyMonster from THIS action for replay safety.
            if (game.fbeShapestolen.contains(enemyMonster)) {
                sides.foreach { fac =>
                    val side = if (fac == attacker) attackers else defenders
                    side.forces.%(_.ref == enemyMonster).foreach { u =>
                        if (fac != FBE) {
                            side.forces :-= u
                            val fbeSide = if (attacker == FBE) attackers else defenders
                            fbeSide.forces :+= u
                            log(u.uclass.styled(u.faction), "fights for", FBE.full, "(Shapestealing)")
                        }
                    }
                }
            }
            proceed()

        case NecromanticSporesMainAction(self, _) =>
            proceed()

        case NecromanticSporesSkipAction(self) =>
            proceed()

        // FLESHMASON (FM): TENDON FLAYING & SPITEFUL CHISEL — post-battle chains. FMExpansion handles
        // the option selection and Acolyte return logic; these cases resume battle flow via proceed().
        case TendonFlayingMainAction(self, _) =>
            proceed()

        case TendonFlayingOption1Action(self, _, _, _) =>
            proceed()

        case TendonFlayingOption2Action(self, _, _, _) =>
            proceed()

        case TendonFlayingOption3Action(self, _, _, _) =>
            proceed()

        case SpitefulChiselMainAction(self, _) =>
            proceed()

        case SpitefulChiselReturnAction(self, _) =>
            proceed()

        case SpitefulChiselSkipAction(self) =>
            proceed()

        // COLOUR OUT OF SPACE (CS): SPECTRAL COLLAPSE — post-battle chain. CSExpansion handles the
        // roll/doom/ES/Globule-collapse logic and the decline-chaining (returning the next Ask, or
        // UnknownContinue when the chain is exhausted); these cases resume battle flow via proceed().
        case CSSpectralCollapseSkipAction(self, _, _) =>
            proceed()

        case CSSpectralCollapseRollAction(self, _, _) =>
            proceed()

        case TBAutotomySkipAction(self) =>
            proceed()

        case TBSubterranePainUseAction(self) =>
            // FactionTB set tbSubterranePainConsent; re-run the retreat with the
            // Mantle now available as a destination for the enemy to choose.
            proceed()

        case TBSubterranePainSkipAction(self) =>
            proceed()

        case TBAutotomyAction(self, _, _, _) =>
            proceed()

        case TBAutotomyRetreatExecuteAction(self, _, _) =>
            // Replay safety: if tbAutotomyUsed is still false here, the TBAutotomyAction
            // was missing from the server log. The FactionTB handler performs the fallback
            // kill reduction before this point, so just ensure the flag is set.
            if (!tbAutotomyUsed)
                tbAutotomyUsed = true
            proceed()

        case TBAutotomyTurnEndAction(self) =>
            proceed()

        case NecromanticSporesEliminateAction(self, _, _, _) =>
            proceed()

        // Faceless Blight (FBE) — Byagoona "Overlord of Death" innate result swap
        // (v17, §1.8). One recorded swap: exchange ONE rolled Battle result face with
        // ONE Faction-Card die (1-for-1, pool size unchanged). The card die's face
        // replaces the Battle result; the swapped-out result becomes a card pip. Then
        // re-offer (for "swap any number"). Defensive contains-checks keep replay from
        // diverging if the exact value is somehow absent. Mirrors FB Augury's recorded
        // result-replacement; choices are baked into the action, so replay is exact.
        case OverlordSwapMainAction(self, battleFace, cardPip) =>
            val fbeSide : Side = if (attacker == FBE) attackers else defenders
            if (fbeSide.rolls.contains(battleFace) && game.fbeCardDice.contains(cardPip)) {
                fbeSide.rolls = fbeSide.rolls.diff($(battleFace)) :+ FBEExpansion.face(cardPip)
                game.fbeCardDice = game.fbeCardDice.diff($(cardPip)) :+ FBEExpansion.pipFor(battleFace)
                log(FBE, "Overlord of Death".styled(FBE) + ": swapped a " + battleFace + " for " +
                    FBEExpansion.face(cardPip) + " (die " + cardPip + ") from the Faction Card")
            }
            else
                log(FBE, "Overlord of Death".styled(FBE) + ": swap skipped (result or die no longer present)")
            fbeOfferOverlordSwap()

        case OverlordSwapDoneAction(self) =>
            log(FBE, "Overlord of Death".styled(FBE) + ": done swapping")
            jump(AssignDefenderKills)

        case DistributedDeathMainAction(self, n) =>
            val fbeKilled = sides./~(fac => (if (fac == attacker) attackers else defenders).forces)
                .%(u => u.faction == FBE && u.health == Killed)
            if (n < fbeKilled.num) {
                // More kills than n — player picks which units to save
                Ask(FBE).each(fbeKilled)(u => DistributedDeathPickAction(FBE, $(u.ref), fbeKilled.%(_.ref != u.ref)./(_.ref), n))
            } else {
                // Manual die selection: player chooses which dice to discard
                fbeDistributedDeathSaveWithManualDice(fbeKilled, n)
            }

        case DistributedDeathPickAction(self, toSave, remaining, diceToDiscard) =>
            if (toSave.num < diceToDiscard && remaining.any) {
                // Still need to pick more units to save
                Ask(FBE).each(remaining./(r => game.unitOpt(r)).flatten)(u => DistributedDeathPickAction(FBE, toSave :+ u.ref, remaining.%(r => r != u.ref), diceToDiscard))
            } else {
                val units = toSave./~(r => game.unitOpt(r))
                // Manual die selection: player chooses which dice to discard
                fbeDistributedDeathSaveWithManualDice(units, diceToDiscard)
            }

        case DistributedDeathSkipAction(self) =>
            proceed()

        // Manual die selection finished (fbeDistributedDeathSaveWithManualDice's
        // continuation) — the saves and dice discard are already applied, so
        // resume the battle.
        case DistributedDeathDiceSelectedAction(self) =>
            proceed()

        // ── XYRIOUS STORM (XSS) battle-action resume cases ───────────────────────
        // XSSExpansion performs the XSS-side logic and returns UnknownContinue;
        // these cases resume the battle via proceed().
        case StaticAccumulatorSkipAction(self) =>
            proceed()

        case StaticAccumulatorAction(self, _, _) =>
            // Units have been moved by XSSExpansion; add to battle forces
            val xssSide : Side = if (attacker == XSS) attackers else defenders
            xssSide.forces = XSS.at(arena)
            xssSide.add(StaticAccumulator)
            // Chronophage: a pre-battle move happened → arm the Hound-join offer for XSS.
            houndPreBattleMoveArmed = (houndPreBattleMoveArmed :+ self).distinct
            proceed()

        case CloudOfAshesHoldAction(self, _) =>
            // XSSExpansion logs the hold; re-enter CloudOfAshesPromptPhase for next monster
            jump(CloudOfAshesPromptPhase)

        case CloudOfAshesDeclineAction(self, _) =>
            // XSSExpansion moved unit to pool; re-enter CloudOfAshesPromptPhase for next
            jump(CloudOfAshesPromptPhase)

        // Sphinx Worshippers (SW) — Kidnap (Post-Battle, from PostBattleKidnapPhase).
        // SWExpansion performs the kidnap/decline logic and returns UnknownContinue; these
        // cases resume the battle via proceed(). Phase is still PostBattleKidnapPhase and
        // SW.oncePerAction already holds Kidnap, so proceed() skips the offer and advances
        // to retreat. WITHOUT these cases the action returns UnknownContinue, falls through
        // the expansion dispatch to the core Game handler, and routes here to Battle.perform,
        // which has no default case — crashing with a scala.MatchError on the SWKidnap action
        // (the reported crash: SWKidnapAction of a killed enemy monster).
        case SWKidnapAction(self, _, _) =>
            proceed()

        case SWKidnapDeclineAction(self, _) =>
            proceed()

        case SWKidnapSkipAction(self, _) =>
            proceed()

        // Sphinx Worshippers (SW) — the other Battle choices resume the same way
        case SWMummiesCurseAction(self, _) =>
            // the added Pains are assigned like rolled ones
            jump(AssignDefenderPains)

        case SWMummiesCurseSkipAction(self) =>
            proceed()

        case SWLifeFromDeathAction(self, _) =>
            proceed()

        case SWLifeFromDeathSkipAction(self) =>
            proceed()

        case SWConvertCultistAction(self, _) =>
            proceed()

        case SWConvertMonsterAction(self, _) =>
            proceed()

        case SWConvertSkipAction(self) =>
            proceed()

    }

    // Faceless Blight (FBE) — Byagoona "Overlord of Death" innate (v17, §1.8): build
    // the swap offer from the current Battle results and Faction-Card dice. Lists every
    // distinct (Battle result face, card die pip) exchange that would actually change
    // the Battle result (no-op swaps where the card die's face already equals the
    // Battle face are omitted), plus a Done. Called first from PostRoll and then again
    // after each OverlordSwapMainAction so the player may "swap any number." Returns
    // Done-only (jumps to kill assignment) when nothing useful remains.
    def fbeOfferOverlordSwap() : Continue = {
        val fbeSide : Side = if (attacker == FBE) attackers else defenders
        val faces = fbeSide.rolls.distinct
        val pips  = game.fbeCardDice.distinct
        val swaps = faces./~(bf => pips.%(pip => FBEExpansion.face(pip) != bf)./(pip => OverlordSwapMainAction(FBE, bf, pip)))
        if (swaps.none)
            jump(AssignDefenderKills)
        else
            Ask(FBE).list(swaps).add(OverlordSwapDoneAction(FBE))
    }

    // Faceless Blight (FBE) Distributed Death (§1.8 / §3.4.4): cancel n Kills
    // currently assigned to FBE Units (set their health back to Alive) and discard
    // n card dice (lowest values, deterministic for replay). If a cancelled Kill
    // was on Byagoona, flag it so Succor's SBR is NOT satisfied (§3.12.5).
    def fbeDistributedDeathSave(toSave : $[UnitFigure], diceToDiscard : Int) {
        if (toSave.none) return
        toSave.foreach { u =>
            // Spared(Alive): unit cannot receive any further combat result this battle
            // (same immunity as Eternal — prevents excess pains being assigned to saved units)
            u.health = Spared(Alive)
            // Record that a Kill was cancelled on this Unit: the Kill was still
            // applied, so enemy Kill-triggered rewards (e.g. CC Harbinger) still fire.
            fbeDistributedDeathPrevented :+= u.ref
            if (u.uclass == Byagoona) game.fbeByagoonaKillPrevented = true
            log(u.uclass.styled(FBE), "saved by", "Distributed Death".styled(FBE))
        }
        val discard = math.min(diceToDiscard, game.fbeCardDice.num)
        game.fbeCardDice = game.fbeCardDice.sortBy(x => x).drop(discard)
        log("Distributed Death".styled(FBE) + ": discarded", discard, (discard == 1).?("die").|("dice") + ", prevented", toSave.num, ("Kill".s(toSave.num)).styled("kill"))
    }

    def fbeDistributedDeathSaveWithManualDice(toSave : $[UnitFigure], diceToDiscard : Int) : Continue = {
        if (toSave.none)
            return proceed()

        val discard = math.min(diceToDiscard, game.fbeCardDice.num)

        // REPLAY COMPATIBILITY: the manual die-selection actions (ManualDiePick/
        // Choose/UndoLast + DistributedDeathDiceSelected) are Soft and therefore
        // NEVER recorded in the game log. Games recorded before manual selection was
        // activated (and every game, since the picks aren't logged) have no die-pick
        // action to replay — the next recorded action is the following battle action.
        // So during replay we must auto-resolve deterministically (discard the lowest
        // dice, exactly as the pre-e4f1866 behaviour did) and proceed(); only offer the
        // interactive menu during genuine live play.
        val replaying = game.nextReplayActionHint.any
        if (replaying) {
            fbeDistributedDeathSave(toSave, discard)
            return proceed()
        }

        // Live play: player manually chooses which dice to discard.
        Force(ManualDiePickAction(FBE, DistributedDeathContext, discard, $, selectedDice => {
            toSave.foreach { u =>
                // Spared(Alive): unit cannot receive any further combat result this battle
                // (same immunity as Eternal — prevents excess pains being assigned to saved units)
                u.health = Spared(Alive)
                // Record that a Kill was cancelled on this Unit: the Kill was still
                // applied, so enemy Kill-triggered rewards (e.g. CC Harbinger) still fire.
                fbeDistributedDeathPrevented :+= u.ref
                if (u.uclass == Byagoona) game.fbeByagoonaKillPrevented = true
                log(u.uclass.styled(FBE), "saved by", "Distributed Death".styled(FBE))
            }
            game.fbeCardDice = game.fbeCardDice.diff(selectedDice)
            log("Distributed Death".styled(FBE) + ": discarded", discard, (discard == 1).?("die").|("dice") + ", prevented", toSave.num, ("Kill".s(toSave.num)).styled("kill"))
            // Create an action that will resume the battle after the manual die selection
            DistributedDeathDiceSelectedAction(FBE)
        }))
    }
}
