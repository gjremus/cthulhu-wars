package cws

import hrf.colmat._

import html._


@scala.scalajs.reflect.annotation.EnableReflectiveInstantiation
trait Record extends Product with GoodMatch


sealed abstract class Glyph(val inPlay : Boolean, val onMap : Boolean)

trait AreaGlyph extends Glyph
case object Ocean extends Glyph(true, true) with AreaGlyph
case object GlyphAA extends Glyph(true, true) with AreaGlyph
case object GlyphOO extends Glyph(true, true) with AreaGlyph
case object GlyphWW extends Glyph(true, true) with AreaGlyph
case object NoGlyph extends Glyph(true, true) with AreaGlyph
case object Pool extends Glyph(false, false)
case object Prison extends Glyph(false, false)
case object Deep extends Glyph(true, false)
case object Slumber extends Glyph(true, false)
case object Sorcery extends Glyph(true, false)
case object Extinct extends Glyph(false, false)
case object MoonGlyph extends Glyph(true, false)

trait Region extends GoodMatch {
    val id : String
    val name : String
    val glyph : Glyph
    def elem : String

    def +(ia : IceAges) = elem + ia.toString

    override def toString = elem
}

case class Area(name : String, glyph : AreaGlyph) extends Region {
    // Only signs that Serialize can read back ("Ocean Belt: Red" -> OceanBeltRed, "Mt. Ngranek" -> MtNgranek)
    val id = name.replace("\u00eb", "e").replaceAll("[^A-Za-z0-9'-]", "")
    def elem = glyph @@ {
        case Ocean => name.styled("sea")
        case _ => name.styled("region")
    }
}

trait FactionRegion extends Region {
    val faction : Faction
    def elem = name.styled(faction)
}

case class Pool(faction : Faction) extends FactionRegion {
    val glyph = Pool
    val id = "???"
    val name = faction.name + " Pool"
}

case class Prison(faction : Faction) extends FactionRegion {
    val glyph = Prison
    val id = "???"
    val name = faction.name + " Prison"
}

case class Deep(faction : Faction) extends FactionRegion {
    val glyph = Deep
    val id = "Deep"
    val name = "Ocean Deep"
}

case class Slumber(faction : Faction) extends FactionRegion {
    val glyph = Slumber
    val id = "Slumber"
    val name = "Cursed Slumber"
}

case class Sorcery(faction : Faction) extends FactionRegion {
    val glyph = Sorcery
    val id = "???"
    val name = "Ancient Sorcery"
}

case class ShamblerHold(faction : Faction) extends FactionRegion {
    val glyph = Pool
    val id = "ShamblerHold"
    val name = faction.name + " Shambler Hold"
}

// HB Fix 78 (2026-06-06): DC Acolyte faction-card pool. Per user-corrected DC
// spec — DC's standard cultist pool starts EMPTY. All 6 Acolytes start in this
// separate faction-card pool, ungated for summon/recruit/deploy/capture. When
// DC satisfies a Spellbook requirement, the matching Acolyte transfers from
// here to the chosen Area on the map. If killed in play, the Acolyte returns
// to DC's STANDARD pool (f.reserve) — NOT here — and from then on is summonable
// via normal mechanics. Pool glyph (inPlay=false, onMap=false) — this keeps
// DCFactionCardHold acolytes invisible to allInPlay/onMap/pool-recruit queries.
case class DCFactionCardHold(faction : Faction) extends FactionRegion {
    val glyph = Pool
    val id = "DCFactionCardHold"
    val name = faction.name + " Faction Card"
}

case class VelvetFanHold(faction : Faction) extends FactionRegion {
    val glyph = Pool
    val id = "VelvetFanHold"
    val name = faction.name + " Velvet Fan"
}

// XSS Cloud Of Ashes: Monsters held on the Faction Card (invisible to allInPlay/onMap/pool).
case class XSSFactionCardHold(faction : Faction) extends FactionRegion {
    val glyph = Pool
    val id = "XSSFactionCardHold"
    val name = faction.name + " Faction Card"
}

case class Extinct(faction : Faction) extends FactionRegion {
    val glyph = Extinct
    val id = "???"
    val name = "Extinct"
}

// BUBASTIS: Moon — off-map region that holds BB's Earth Cats at setup and
// catnapped enemy units. onMap=false is used to keep Moon out of map-iteration
// queries (Bastet awakening prerequisites, Ailurophobia non-Moon scoring,
// etc.) but the Moon DOES count as a Bubastis-Controlled Gate "for all
// purposes" per the Moon Tile rule — Earth Cats on the Moon still generate
// Gather Power per their unit-card Special, are still in-play, and the Moon
// is still a valid controlled-Gate Summon target.
case class MoonHold(faction : Faction) extends FactionRegion {
    val glyph = MoonGlyph
    val id    = "MoonHold"
    val name  = "the Moon"
}


trait Board {
    def id : String
    def name : String
    def regions : $[Region]
    def connected(region : Region) : $[Region]
    def connectedForRetreat(region : Region) : $[Region] = connected(region)
    def starting(faction : Faction) : $[Region]
    def distance(a : Region, b : Region) : Int
    def gateXYO(r : Region) : (Int, Int)
    val width : Int = 1791
    val nonFactionRegions : $[Region]
    val west : $[Region]
    val east : $[Region]
    val isLibraryMap : Boolean = false
    val isYuggothMap : Boolean = false
    // Primeval Map: Glaciers. glacierAreas = the Areas printed with a Glacier glyph.
    val isPrimevalMap : Boolean = false
    def glacierAreas : $[Region] = $
    // Shaggai Map: Worms of Ghroth and Eradication. wormStartArea = The Worm That Gnaws in the Night.
    val isShaggaiMap : Boolean = false
    def wormStartArea : |[Region] = None
    // Dreamlands Map: Citadels, the Bhole and Zoogs. west = Underworld, east = Surface.
    val isDreamlandsMap : Boolean = false
    // Citadels by board half: die result -> Area ("1-2" and "5-6" are each one Area).
    def underworldCitadels : Map[Int, Region] = Map()
    def surfaceCitadels : Map[Int, Region] = Map()
    def bholeStartArea : |[Region] = None
    // Flat boards with a separate landscape picture ("-h"): Library and Dreamlands. Layout only, no rules.
    def isJoinedMap : Boolean = isLibraryMap || isDreamlandsMap
    // Centres of small printed marks that must stay visible: nothing is drawn over them. Layout only.
    def tunnelMarks(horizontal : Boolean) : $[(Int, Int)] = $
    // An Area may have a printed engine glyph besides its own (a Sea with a thorn on Dreamlands 33 and 35).
    def extraGlyphs(r : Region) : $[Glyph] = $
    def hasGlyph(r : Region, g : Glyph) : Boolean = r.glyph == g || extraGlyphs(r).has(g)
    // The one glyph an Area counts as where a rule sorts Areas by glyph: the extra printed one wins over the Sea.
    def glyphKind(r : Region) : Glyph = extraGlyphs(r).headOption.getOrElse(r.glyph)
    // Yuggoth Phase 2 (The Watcher): Green Pyramid Areas (incl. The Watcher's Postern)
    // for this board variant, and the die-roll number printed on each that matches the
    // Watcher-Awaken check (Section 1.7/I6 of the Yuggoth Map Creation Guide — a plain
    // 1d6, matched against the printed number of any such Area that currently has a
    // Controlled Gate or Yog-Sothoth present). Defaults empty/none for non-Yuggoth boards.
    val greenPyramidRegions : $[Region] = $()
    val watcherAwakenNumbers : Map[Region, Set[Int]] = Map()
    val watcherPostern : |[Region] = None
    def gateXYOHorizontal(r : Region) : (Int, Int) = gateXYO(r)
    def silenceTokenMax(f : Faction) : Int = 0
    val unitScale : Double = 1.0
    val archways : Set[Region] = Set()
    def allows6PowerAltForBB : Boolean = false
}

case class ElderSign(value : Int) {
    def short = "[" + (value > 0).?(value.toString).|("?").styled("es") + "]"
}


trait LoyaltyCard {
    val icon : UnitClass
    val unit : UnitClass
    def name = unit.name
    val doom : Int = 0
    val power : Int = 0
    val cost : Int
    val quantity : Int
    val combat : Int

    def short = name.styled("nt")
}

abstract class IGOOLoyaltyCard(val icon : UnitClass, val unit : UnitClass, override val power : Int, val quantity : Int = 1, val combat : Int = 0) extends LoyaltyCard {
    override val doom = 0
    override val cost = power
}

abstract class NeutralMonsterLoyaltyCard(val icon : UnitClass, val unit : UnitClass, val cost : Int, val quantity : Int, val combat : Int) extends LoyaltyCard {
    override val doom = 2
    override val power = 0
}

abstract class NeutralTerrorLoyaltyCard(val icon : UnitClass, val unit : UnitClass, val cost : Int, val powerCost : Int, val quantity : Int, val combat : Int) extends LoyaltyCard {
    override val doom = cost
    override val power = powerCost
}

// Dunwich Horror — the Whateley Clan. Shared neutral Cultist/Terror cards that are
// recruited in the Doom Phase by paying Power (not Doom), and that can change hands
// between owners. doom = 0 keeps them out of the ordinary doom-cost hire step; the
// Whateley recruit flow is handled separately.
abstract class WhateleyLoyaltyCard(val icon : UnitClass, val unit : UnitClass, powerCost : Int, val combat : Int) extends LoyaltyCard {
    override val doom = 0
    override val power = powerCost
    override val cost = powerCost
    val quantity = 1
}


sealed trait UnitType {
    def name = toString
    def plural = name + "s"
    val priority : Int
}
case object Cultist extends UnitType { val priority = 10 }
case object Monster extends UnitType { val priority = 20 }
case object Terror extends UnitType { val priority = 30 }
case object GOO extends UnitType { val priority = 40 }
// BUBASTIS: ElderGod UnitType — same priority as GOO; Bastet uses this type.
// isGOO helper below includes ElderGod so GOO-targeted effects fire for Bastet.
case object ElderGod extends UnitType { val priority = 40 }
case object Token extends UnitType { val priority = 2 }
case object Building extends UnitType { val priority = 5 }
case object MapUnit extends UnitType { val priority = 1 }

trait IGOO

abstract class UnitClass(val name : String, val utype : UnitType, val cost : Int) extends Record {
    def plural = name + "s"
    def styled(f : Faction) = name.styled(f)
    val priority = utype.priority * 1_00_00_00 + cost * 1_00 + this.is[NeutralMonster].??(1_00_00)

    // BUBASTIS: isGOO includes ElderGod so every GOO-targeted check fires for Bastet
    def isGOO     : Boolean = utype == GOO || utype == ElderGod
    def isElderGod: Boolean = utype == ElderGod

    // The Invasion: Demon Larvae count as Acolytes for all purposes but building and controlling Gates
    def asAcolyte : Boolean = this == Acolyte || this == DemonLarvae

    // Sphinx Worshippers (SW) Kidnap: a kidnapped enemy Monster "lies sideways" — exempt from
    // battle (including abilities), cannot be moved by its own owner or any other means, and
    // moves only via SW's own direct carry (SWCarryAction in FactionSW.scala, which mutates
    // .region directly and so never calls through this gate). Same shared-gate idiom as
    // game.mummifiedCultists / MindParasite above.
    def canMove(u : UnitFigure)(implicit game : Game) : Boolean = !game.mummifiedCultists.has(u.ref) && !MindParasite.isParasitized(u) && !game.swKidnapped.has(u.ref) && !game.swMummified.has(u.ref)
    def canBeMoved(u : UnitFigure)(implicit game : Game) : Boolean = !game.mummifiedCultists.has(u.ref) && !MindParasite.isParasitized(u) && !game.swKidnapped.has(u.ref) && !game.swMummified.has(u.ref)
    def canBattle(u : UnitFigure)(implicit game : Game) : Boolean = !game.mummifiedCultists.has(u.ref) && !game.swKidnapped.has(u.ref)
    def canCapture(u : UnitFigure)(implicit game : Game) : Boolean = true
    def canBeCaptured(u : UnitFigure)(implicit game : Game) : Boolean = true
    def canControlGate(u : UnitFigure)(implicit game : Game) : Boolean = false
    def canBeRecruited(f : Faction)(implicit game : Game) : Boolean = utype == Cultist
    def canBeSummoned(f : Faction)(implicit game : Game) : Boolean = utype == Monster || utype == Terror
}


case object Acolyte extends UnitClass("Acolyte", Cultist, 1) {
    override def canCapture(u : UnitFigure)(implicit game : Game) = false
    override def canControlGate(r : UnitFigure)(implicit game : Game) : Boolean = true
}

case object HighPriest extends UnitClass("High Priest", Cultist, 3) {
    override def canCapture(u : UnitFigure)(implicit game : Game) = false
    // A Chaos Gate (Daemon Sultan) can only be occupied by an Acolyte (bug r_oPzIP-n3).
    override def canControlGate(u : UnitFigure)(implicit game : Game) = game.chaosGateRegions.has(u.region).not
}

case object HighPriestIcon extends UnitClass(HighPriest.name + " Icon", Token, 0)
case object HighPriestCard extends LoyaltyCard {
    val icon = HighPriestIcon
    val unit = HighPriest
    val cost = 3
    val quantity = 1
    val combat = 0
}


abstract class FactionUnitClass(val faction : Faction, name : String, utype : UnitType, cost : Int) extends UnitClass(name, utype, cost) {
    def elem = name.styled(faction)
    override def toString = elem
}

abstract class MapUnitClass(name : String) extends UnitClass(name, MapUnit, 0) {
    override def canMove(u : UnitFigure)(implicit game : Game) : Boolean = false
    override def canBeMoved(u : UnitFigure)(implicit game : Game) : Boolean = false
    override def canBattle(u : UnitFigure)(implicit game : Game) : Boolean = false
    override def canCapture(u : UnitFigure)(implicit game : Game) : Boolean = false
    override def canControlGate(u : UnitFigure)(implicit game : Game) : Boolean = false
    override def canBeRecruited(f : Faction)(implicit game : Game) : Boolean = false
    override def canBeSummoned(f : Faction)(implicit game : Game) : Boolean = false

    def elem = name.styled("lb")
    override def toString = elem
}

sealed class UnitState(val text : String) extends Ordered[UnitState]  {
    def elem = text
    override def toString = elem

    def compare(that : UnitState) = text.compare(that.text)
}

case object Moved extends UnitState("moved")
case object Retreated extends UnitState("retreated")
case object Absorbed extends UnitState("absorbed")
case object Harbinged extends UnitState("harbinged")
case object Invised extends UnitState("invised")
case object Hidden extends UnitState("hidden")
case object Zeroed extends UnitState("zeroed")
case object MovedForFree extends UnitState("moved-for-free")
case object MovedForExtra extends UnitState("moved-for-extra")
case object Eliminated extends UnitState("eliminated")
case object Mummified extends UnitState("mummified")

class UnitFigure(val faction : Faction, val uclass : UnitClass, val index : Int, initialRegion : Region, var onGate : Boolean = false, var state : $[UnitState] = $, var health : UnitHealth = Alive) {
    // Round 9 bug fix (user-reported): every region change for an enemy unit
    // landing in an FB Cyclopean Gaze region must fire CG, regardless of
    // which action path caused it (MoveAction, SummonAction, self.place,
    // Avatar sn.region, Screaming Dead, Arctic Wind, Undulate, etc.). Wrap
    // the `region` assignment in a setter that runs the CG edge-case hook
    // whenever an enemy non-Building unit enters a gaze region. The previous
    // per-action hooks missed many direct-assignment paths.
    private var _region : Region = initialRegion
    def region : Region = _region
    def region_=(r : Region)(implicit game : Game) : Unit = {
        val prev = _region
        _region = r
        // CG edge-case hook: only check when FB is in game with active CG
        // Optimized: short-circuit early, single-pass unit check
        if (prev != r && faction != FB && uclass.utype != Building &&
            !game.fbSuppressCGForPlacement &&
            game.fbHasCGActive &&
            FB.units.exists(u => u.region == r && (u.uclass == RevenantOfKnaa || u.uclass == Ghatanothoa)))
            game.fbCyclopeanGazeActionRegions :+= r
        // Cyclopean Gaze must NOT fire on Pains (rulebook): a Pain-driven forced retreat
        // is not a Move/placement into the gaze region. The forced-retreat callers set
        // fbSuppressCGForPlacement, which already blocks the edge-case path above — but the
        // AfterAction snapshot-DELTA path (FactionFB) compares before/after unit counts and
        // would still see this arrival as +1 and fire CG. Keep the snapshot in lockstep with
        // the suppressed arrival so the later delta nets zero. (E.g. Opener of the Way's
        // Dread Curse of Azathoth pains an enemy unit into a Revenant/Ghatanothoa region.)
        if (game.fbSuppressCGForPlacement && prev != r && faction != FB &&
            uclass.utype != Building && game.fbHasCGActive &&
            game.fbCyclopeanGazeSnapshot.contains((faction, r)))
            game.fbCyclopeanGazeSnapshot += (faction, r) -> faction.at(r).%(_.uclass.utype != Building).num
    }

    override def toString = short

    def dbg = faction.short + "/" + uclass.name + "/" + index

    def short = uclass.name.styled(faction)

    def full = uclass.name.styled(faction) + onGate.??(" (on the gate)") + state.some./(_.mkString(" (", "/", ")")).|("") + (health != Alive && health != DoubleHP(Alive, Alive)).??(" (" + health + ")")

    def styledName(implicit game : Game) : String = if (uclass == MindParasiteCultist) {
        MindParasite.styledUnit(this)
    } else uclass.name.styled(faction)

    // Parasite-aware version of `full` for menu labels: a parasitized cultist
    // renders its split (original/insect) color exactly as the game log does;
    // any other unit falls through to the normal full rendering. Use this at
    // direct g.unit(x).full label sites where a parasitized cultist can appear.
    def styledFull(implicit game : Game) : String =
        if (uclass == MindParasiteCultist) MindParasite.styledUnit(this) else full

    def tag(s : UnitState) = state.has(s)
    def add(s : UnitState) { state :+= s }
    def add(l : $[UnitState]) { state ++= l }
    def remove(s : UnitState) { state = state.but(s) }
    def count(s : UnitState) = state.count(_ == s)
    def ref = UnitRef(faction, uclass, index)
}

case class UnitRef(faction : Faction, uclass : UnitClass, index : Int) {
    def short = uclass.styled(faction)
    def full = UnitRefFull(this)
}

case class UnitRefShort(r : UnitRef)
case class UnitRefFull(r : UnitRef)

// Yuggoth Phase 3 — Slime Mold reference. Each Slime Mold is NOT a normal UnitFigure
// (they're map-neutral tokens controlled by whoever holds the Slime Sea Overlook gate),
// so they need their own ID/region/controller tuple separate from the UnitFigure pool.
case class SlimeMoldRef(id : Int, region : Region, controller : |[Faction])

sealed abstract class Spellbook(val name : String) extends Record {
    def elem : String
    override def toString = elem
    def styled(f : Faction) = name.styled(f)
}

trait BattleSpellbook extends Spellbook

abstract class NeutralSpellbook(name : String) extends Spellbook(name) {
    override def elem = name.styled("nt")
}

abstract class FactionSpellbook(val faction : Faction, name : String) extends Spellbook(name) {
    override def elem = name.styled(faction)
}

abstract class Requirement(val text : String, val es : Int = 0) {
    // Optional dynamic label override — subclasses can vary by game options
    // (e.g. OW UnitsAtEnemyGates threshold changes with CheapMutants).
    // The static `text` remains the stable pattern-match key for overlay
    // dispatch; displayText is what gets rendered to the user.
    def displayText(implicit game : Game) : String = text
}

trait Faction { f =>
    def name : String
    def short : String
    def style : String
    def abbr : String = style.toUpperCase.styled(style)
    val reserve = Pool(f)
    val prison = Prison(f)
    // The Unit this Faction has in place of Acolytes
    def acolyteClass : UnitClass = Acolyte

    def full = name.styled(style, "inline-block")
    def ss = short.styled(style)

    override def toString = full

    def allUnits : $[UnitClass]
    def abilities : $[Spellbook]
    def baseLibrary : $[Spellbook]
    def library(implicit game : Game) : $[Spellbook] = baseLibrary
    def requirements(options : $[GameOption]) : $[Requirement]
    def canRecruitHP : Boolean = true
    // Dunwich: Wizard Whateley "Clan Patriarch" — recruiting a Cultist (or a cultist-equivalent:
    // a Bubastis Earth Cat, or a BG Dark Young under the Red Sign) in a region where THIS faction
    // controls a Wizard costs 1 less Power. Threaded into recruitCost so it drives both the menu
    // label and the payment; a 0-cost cultist path (DS Psychosis) is handled at its own site.
    def clanPatriarchDelta(u : UnitClass, r : Region)(implicit game : Game) : Int = {
        val cultistLike = u.utype == Cultist || u == EarthCat || (u == DarkYoung && f.can(RedSign))
        if (cultistLike && f.loyaltyCards.has(WizardWhateleyCard) && f.units.exists(w => w.uclass == WizardWhateley && w.region == r)) -1 else 0
    }
    def recruitCost(u : UnitClass, r : Region)(implicit game : Game) = u.cost + clanPatriarchDelta(u, r)
    def summonCost(u : UnitClass, r : Region)(implicit game : Game) = u.cost
    def awakenCost(u : UnitClass, r : Region)(implicit game : Game) : |[Int] = None
    def gooValue(u : UnitClass)(implicit game : Game) : Int = u.cost
    def awakenDesc(u : UnitClass) : |[String] = None
    def canAwakenIGOO(r : Region)(implicit game : Game) : Boolean = {
        val hasGate = f.gates.has(r)
        val hasGOO = f.at(r, GOO, ElderGod).any
        // DGT: Death counts as a GOO for iGOO awakening
        val hasDeath = game.setup.has(DGT) && f == DGT && f.at(r, Death).any
        // Tribulation v16 (TRB) — unrelated designer faction, own Death unit (TRBDeath):
        // "Death count has a Great Old One to Awaken Independent Great Old Ones" (unit ability,
        // always on, not Spellbook-gated).
        val hasTrbDeath = game.setup.has(TRB) && f == TRB && f.at(r, TRBDeath).any
        hasGate && (hasGOO || hasDeath || hasTrbDeath)
    }
    // Regions eligible for iGOO awakening. `areas` = board.regions, which EXCLUDES
    // the Moon (MoonGlyph.onMap=false). The Moon is a BB-Controlled Gate "for all
    // purposes" (Moon Tile rule), so BB must be able to awaken an iGOO there when a
    // GOO/Elder God (e.g. Bastet — Elder Gods count as GOOs for all purposes except
    // combat and ES) already sits on it. Append BB.moon for BB, same idiom as
    // summonRegions, so the awaken scans see it.
    def awakenIGOORegions(implicit game : Game) : $[Region] =
        (areas.nex ++ (f == BB).??($(BB.moon))).distinct
    def strength(units : $[UnitFigure], opponent : Faction)(implicit game : Game) : Int
    def neutralStrength(units : $[UnitFigure], opponent : Faction)(implicit game : Game) =
        units(Ghast).num * 0 +
        units(Gug).num * 3 +
        units(Shantak).num * 2 +
        units(StarVampire).num * 1 +
 	units(Voonith).num * 1 +
    units(DimensionalShamblerUnit).num * 2 +
        units(Gnorri).num * 2 +
        units(Ygolonac).not(Zeroed).num * 1 +
        units(Tulzscha).not(Zeroed).num * 1 +
        units(Byatis).not(Zeroed).num * 4 +
        units(Abhoth).not(Zeroed).num * f.all(Filth).num +
        units(Daoloth).not(Zeroed).num * 0 +
        units(Nyogtha).not(Zeroed).num * game.battle./(_.attacker).has(f).?(4).|(1) +
        // New Terrors
        units(Dhole).not(Zeroed).num * 5 +
        units(GreatRaceOfYith).not(Zeroed).num * 3 +
        units(QuachilUttaus).not(Zeroed).num * 1 +
        units(HoundOfTindalos).not(Zeroed).num * 4 +
        units(ElderShoggoth).not(Zeroed).num * 2 +
        units(ShadowPharaoh).not(Zeroed).num * 2 +
        // New Monsters
        units(AlbinoPenguins).num * -2 +
        units(MoonbeastUnit).num * 0 +
        units(ElderThing).num * 2 +
        units(LengSpiderUnit).num * 1 +
        units(Satyr).num * 1 +
        units(ServitorUnit).num * -1 +
        // Something About Cats — Monsters
        units(AsteroidCat).num * 1 +
        units(CatFromMercury).num * 1 +
        units(CatFromVenus).num * 1 +
        // Something About Cats — Terror
        units(CatFromNeptune).not(Zeroed).num * 1 +
        // New IGOOs
        units(Yig).not(Zeroed).num * 2 +
        units(BloatedWoman).not(Zeroed).num * 1 +
        // Mother Hydra: max(1, 6 - enemy units in area)
        units(MotherHydra).not(Zeroed)./(u => max(1, 6 - opponent.at(u.region).%(_.uclass.utype != MapUnit).num)).sum +
        // Father Dagon: 2 land / 6 ocean
        units(FatherDagon).not(Zeroed)./(u => if (u.region.glyph == Ocean) 6 else 2).sum +
        // Ghatanothoa IGOO: = enemy cultists on map
        units(GhatanotoaIGOO).not(Zeroed).num * opponent.allInPlay.%(_.uclass.utype == Cultist).num +
        // Cthugha: pre-battle combat = 1 if enemy GOO present in region (enables battle declaration)
        // Actual combat is calculated dynamically during battle (picks highest enemy GOO)
        // HIGH-2 revised: ElderGod (Bastet) counts as GOO per spec §1.3.
        units(Cthugha).not(Zeroed).%(u => opponent.at(u.region).%(_.uclass.isGOO).any || (AN.can(HolyGround) && opponent.at(u.region, Cathedral).any)).num +
        0 +
        // Atlach-Nacha: combat 4
        units(AtlachNacha).not(Zeroed).num * 4 +
        // Bokrug: combat 1
        units(Bokrug).not(Zeroed).num * 1 +
        // Gla'aki IGOO: combat 0
        units(GlaakiIGOO).not(Zeroed).num * 0 +
        // Hagarg Ryonis: rolls no dice (adds 3 Pains in Battle.scala BattleRollAction)
        units(HagargRyonis).not(Zeroed).num * 0 +
        // Azathoth IGOO: = glyph position
        units(AzathothIGOO).not(Zeroed).num * game.azathothGlyphPosition +
        // Dunwich — Dire Yog-Sothoth: = number of enemy-controlled faction Great Old Ones in play
        units(DireYogSothoth).not(Zeroed).num * game.factions.but(f)./(fac => if (fac == TB) fac.factionGOOs.any.??(1) else fac.factionGOOs.num).sum +
        // Colour Out of Space (CS) Effervescent Excrescence: its combat must count for WHICHEVER
        // faction holds it in a battle — excrescences fully transfer ownership via Prismatic Wells,
        // so the combat lives here in the shared strength, not only in CS.strength. Otherwise an
        // excrescence fighting for (say) Firstborn joins the side but rolls no dice. Vermiculite
        // Hypertrophy (a CS spellbook) raises each excrescence's combat from 2 to 6 globally.
        units(EffervescentExcrescence).not(Zeroed).num * (CS.can(VermiculiteHypertrophy).?(CSValues.VermiculiteHypertrophy_excrescenceCombat).|(CSValues.EffervescentExcrescence_combat)) +
        // Yuggoth Slime Molds (Combat 2): ownership follows the Slime Sea Overlook gate, so a
        // controlled Slime Mold is a unit of the CONTROLLER (like a loyalty-card neutral). Its
        // combat must live in the shared strength, otherwise the controller's strength with
        // only Slime Molds in an area is 0 and Game.canAttack never offers Battle (r_LDPXq0Gv).
        units(SlimeMoldMonster).not(Zeroed).num * 2
}

// Elder Thing Mind Control: suppress GOO special abilities when Elder Thing shares area
// HIGH-2 revised: ElderGod (Bastet) counts as GOO for ETMC suppression per spec §3.18.44.
object ElderThingMindControl {
    def suppresses(u : UnitFigure)(implicit game : Game) : Boolean =
        u.uclass.isGOO && game.factions.exists(f2 => f2 != u.faction && f2.at(u.region, ElderThing).any)
}

// Insects from Shaggai Mind Parasite
// When an off-gate Acolyte shares area with enemy Insect, it's converted to MindParasiteCultist
// under the insect owner. When it leaves the insect area, it converts back.
object MindParasite {
    // Check if a unit is a parasitized cultist
    def isParasitized(u : UnitFigure)(implicit game : Game) : Boolean = u.uclass == MindParasiteCultist

    // Alternating-color styled text for parasitized cultist menu items
    def styledAlt(text : String, origFaction : Faction, insectFaction : Faction) : String = {
        text.zipWithIndex.map { case (c, i) =>
            val style = if (i % 2 == 0) origFaction.style else insectFaction.style
            s"<span class='$style'>$c</span>"
        }.mkString("") + " <span class='" + insectFaction.style + "'>controlled by Mind Parasite</span>"
    }

    // Get styled name for a unit — uses alternating color if parasitized
    def styledUnit(u : UnitFigure)(implicit game : Game) : String = {
        if (isParasitized(u)) {
            val origFac = originalFaction(u).|(u.faction)
            styledAlt("Acolyte", origFac, u.faction)
        } else {
            u.uclass.styled(u.faction)
        }
    }

    // Get the original faction of a parasitized unit
    def originalFaction(u : UnitFigure)(implicit game : Game) : |[Faction] =
        game.mindParasiteOriginalFaction.get(u.ref)

    // TRUE owner of a cultist for ownership-based effects (Agony Sting, Tsunami):
    // a parasitized cultist belongs to its ORIGINAL faction, not the insect
    // controller its figure currently lives under. Any other unit is owned by
    // its own faction. Mind Parasite control is limited (§ loyalty card) and must
    // NOT redirect original-ownership effects (task #110).
    def trueOwner(u : UnitFigure)(implicit game : Game) : Faction =
        if (u.uclass == MindParasiteCultist) originalFaction(u).|(u.faction) else u.faction

    // Check if an Acolyte SHOULD be parasitized (off-gate, shares area with enemy Insect)
    // BB Fix 80 (ported to HB) — Mind Parasite affects Earth Cats. Earth Cats are
    // BB's Cultist-equivalent (Lunacy rule), so the Acolyte filter is extended to
    // also match EarthCat. The Moon (BB.moon) is flagged off-map (region.onMap ==
    // false) but is a real play area: off-gate Earth Cats on the Moon CAN be
    // parasitized, so the off-map exclusion explicitly permits BB.moon (while still
    // excluding pool / limbo). On-gate units stay immune per the core rule.
    def shouldParasitize(u : UnitFigure)(implicit game : Game) : |[Faction] = {
        if ((u.uclass.asAcolyte.not && u.uclass != EarthCat) || u.onGate || (!u.region.onMap && u.region != BB.moon)) return None
        game.factions.find(f => f != u.faction && f.loyaltyCards.has(InsectsFromShaggaiCard) && f.at(u.region, InsectsFromShaggai).any)
    }

    // Convert an Acolyte (or BB Earth Cat) to MindParasiteCultist under the insect owner
    // BB Fix 80 (ported to HB) — track the original UnitClass so unparasitize restores it.
    def parasitize(u : UnitFigure, insectOwner : Faction)(implicit game : Game) : Unit = {
        val originalFac = u.faction
        val originalUClass = u.uclass
        val region = u.region
        val origIndex = u.index
        // Remove original unit
        originalFac.units :-= u
        // Create parasitized version under insect owner with unique index
        val mpIndex = game.mindParasiteNextIndex
        game.mindParasiteNextIndex += 1
        val parasitized = new UnitFigure(insectOwner, MindParasiteCultist, mpIndex, region)
        insectOwner.units :+= parasitized
        // Track original faction, index, and UnitClass for restoration
        game.mindParasiteOriginalFaction += (parasitized.ref -> originalFac)
        game.mindParasiteOriginalIndex += (parasitized.ref -> origIndex)
        game.mindParasiteOriginalUClass += (parasitized.ref -> originalUClass)
        game.appendLog($(styledAlt(originalUClass.name, originalFac, insectOwner), "in", region, "afflicted with", "Mind Parasite".styled("nt")))
    }

    // Convert a MindParasiteCultist back to its original UnitClass under original faction
    // BB Fix 80 (ported to HB) — restore using the tracked original UnitClass (Acolyte
    // or EarthCat); fallback Acolyte for saves from before this fix.
    def unparasitize(u : UnitFigure, quiet : Boolean = false)(implicit game : Game) : UnitFigure = {
        val origFac = game.mindParasiteOriginalFaction.getOrElse(u.ref, u.faction)
        val region = u.region
        val origIndex = game.mindParasiteOriginalIndex.getOrElse(u.ref, u.index)
        val origUClass = game.mindParasiteOriginalUClass.getOrElse(u.ref, Acolyte)
        // Remove parasitized unit from insect owner
        u.faction.units :-= u
        // Create restored unit under original faction with original index and class
        val restored = new UnitFigure(origFac, origUClass, origIndex, region)
        origFac.units :+= restored
        // Clean up tracking
        game.mindParasiteOriginalFaction -= u.ref
        game.mindParasiteOriginalIndex -= u.ref
        game.mindParasiteOriginalUClass -= u.ref
        if (!quiet)
            game.appendLog($(styledAlt(origUClass.name, origFac, u.faction), "in", region, "freed from", "Mind Parasite".styled("nt")))
        restored
    }

    // Mind Parasite control is limited (insects move them and fight with them only).
    // The ORIGINAL owner keeps its own sacrifice / replace / Writhe abilities over its
    // parasitized cultists: Shub-Niggurath awaken + Blood Sacrifice (BG), Devolve (GC),
    // Million Favored Ones (OW), Writhe kill + pain (FB).
    // Parasitized cultists currently on the map whose original owner is f.
    def heldFrom(f : Faction)(implicit game : Game) : $[UnitFigure] =
        game.factions.but(f)./~(_.units.%(u => u.uclass == MindParasiteCultist && (u.region.onMap || u.region == BB.moon) && originalFaction(u).has(f)))

    def originalUClass(u : UnitFigure)(implicit game : Game) : UnitClass =
        if (u.uclass == MindParasiteCultist) game.mindParasiteOriginalUClass.getOrElse(u.ref, Acolyte) else u.uclass

    // Hand a parasitized cultist back to its original owner in place (no log line) so the
    // owner's ability then acts on its own figure; any other unit is returned unchanged.
    // If it is left standing next to the Insects, checkConversions re-parasitizes it.
    def reclaim(u : UnitFigure)(implicit game : Game) : UnitFigure =
        if (isParasitized(u)) unparasitize(u, quiet = true) else u

    // Send a parasitized cultist straight to its original owner's pool.
    def returnToPool(u : UnitFigure)(implicit game : Game) : Unit = {
        val origFac = game.mindParasiteOriginalFaction.get(u.ref).|(u.faction)
        val origIndex = game.mindParasiteOriginalIndex.getOrElse(u.ref, u.index)
        val origUClass = game.mindParasiteOriginalUClass.getOrElse(u.ref, Acolyte)
        u.faction.units :-= u
        game.mindParasiteOriginalFaction -= u.ref
        game.mindParasiteOriginalIndex -= u.ref
        game.mindParasiteOriginalUClass -= u.ref
        origFac.units :+= new UnitFigure(origFac, origUClass, origIndex, origFac.reserve)
    }

    // Run conversion check — called from triggers()
    // BB Fix 80 (ported to HB) — candidate filter extended to EarthCat + BB.moon.
    def checkConversions()(implicit game : Game) : Unit = {
        // Convert Acolytes / Earth Cats that should be parasitized
        game.factions.foreach { f =>
            f.units.%(u => (u.uclass.asAcolyte || u.uclass == EarthCat) && (u.region.onMap || u.region == BB.moon) && !u.onGate).foreach { u =>
                val sp = shouldParasitize(u)
                sp.foreach { insectOwner =>
                    parasitize(u, insectOwner)
                }
            }
        }
        // Un-parasitize MindParasiteCultists that are no longer in an insect area
        game.factions.foreach { f =>
            f.units.%(_.uclass == MindParasiteCultist).foreach { u =>
                val stillInInsectArea = f.at(u.region, InsectsFromShaggai).any
                if (!stillInInsectArea) {
                    unparasitize(u)
                }
            }
        }
    }

    // Old compatibility — check by Acolyte position (for canMove etc.)
    // BB Fix 80 (ported to HB) — Acolyte filter extended to also match EarthCat.
    def controller(u : UnitFigure)(implicit game : Game) : |[Faction] = {
        if (u.uclass == MindParasiteCultist) |(u.faction)
        else if ((u.uclass.asAcolyte.not && u.uclass != EarthCat) || u.onGate) None
        else game.factions.find(f => f != u.faction && f.loyaltyCards.has(InsectsFromShaggaiCard) && f.at(u.region, InsectsFromShaggai).any)
    }
}

object NoFaction extends Faction {
    def name = "No Faction"
    def short = "NF"
    def style = "nt"

    def abilities = $
    def baseLibrary = $
    def requirements(options : $[GameOption]) = $

    val allUnits = $

    def strength(units : $[UnitFigure], opponent : Faction)(implicit game : Game) = 0
}

trait Action extends Record {
    def question(implicit game : Game) : String
    def safeQ(implicit game : Game) = question(game).some.|("").splt("<br/>").first
    def option(implicit game : Game) : String
    def unwrap : Action = this

    def isMore : Boolean = this match {
        case a : Wrapped => unwrap.isMore
        case a : More => true
        case _ => false
    }

    def isCancel : Boolean = this match {
        case a : Wrapped => unwrap.isCancel
        case a : Cancel => true
        case _ => false
    }

    def isSoft : Boolean = this match {
        case a : Wrapped => unwrap.isSoft
        case a : Soft => true
        case _ => false
    }

    def isInfo : Boolean = this match {
        case a : Wrapped => unwrap.isInfo
        case a : Info => true
        case _ => false
    }

    def isVoid : Boolean = this match {
        case a : Wrapped => unwrap.isVoid
        case a : Void => true
        case _ => false
    }

    def isOutOfTurn : Boolean = this match {
        case a : Wrapped => unwrap.isOutOfTurn
        case a : OutOfTurn => true
        case _ => false
    }

    def isNoClear : Boolean = this match {
        case a : Wrapped => unwrap.isNoClear
        case a : NoClear => true
        case _ => false
    }

    def isRecorded = (isMore || isCancel || isSoft || isVoid).not

    def unary_+(implicit wrapper : AskWrapper) = wrapper.ask = wrapper.ask.add(this)
}

trait FactionAction extends Action {
    def self : Faction
}

trait Soft extends Action
trait Cancel extends Action
trait Info extends Action
trait More extends Soft
trait PowerNeutral extends Action
trait Wrapped extends Action
trait NoClear extends Action

trait Continue

object Info {
    def apply(l : Any*)(g : Any*) = InfoAction(g.$, l.$)
}

case class MultiAsk(asks : $[Ask]) extends Continue

case class Ask(faction : Faction, actions : $[Action] = $) extends Continue {
    def add(a : Action) = Ask(faction, actions :+ a)
    def when(c : Boolean)(a : Action) = c.?(add(a)).|(this)
    def list(l : $[Action]) = Ask(faction, actions ++ l)
    def prepend(a : Action) = Ask(faction, a +: actions)
    def each[T](l : IterableOnce[T])(a : T => Action) = list(l.iterator.map(a).$)
    def each[T, U](l : IterableOnce[(T, U)])(a : (T, U) => Action) = list(l.iterator.map { case (t, u) => a(t, u) }.$)
    def some[T](l : IterableOnce[T])(a : T => IterableOnce[Action]) = list(l.iterator.flatMap(a).$)
    def group(t : Any*) = add(GroupAction(t.$.but("").mkString(" ")))
    def done(a : ForcedAction) = add(a.as("Done")(" "))
    def doneIf(c : Boolean)(a : ForcedAction) = c.?(add(a.as("Done"))).|(this)
    def skip(a : ForcedAction) = add(a.as("Skip"))
    def skipIf(c : Boolean)(a : ForcedAction) = c.?(add(a.as("Skip"))).|(this)
    def cancel = add(CancelAction)
    def cancelIf(c : Boolean) = c.?(add(CancelAction)).|(this)
    def bail(c : Continue) = actions.none.?(c).|(this)
}

case object StartContinue extends Continue
case class Force(action : Action) extends Continue
case class Then(action : Action) extends Continue
case class DelayedContinue(delay : Int, continue : Continue) extends Continue
case class RollD6(question : Game => String, roll : Int => ForcedAction) extends Continue
case class RollAgony(question : Game => String, roll : Int => ForcedAction) extends Continue
case class RollBattle(question : Game => String, n : Int, roll : $[BattleRoll] => ForcedAction) extends Continue
case class DrawES(question : Game => String, es1 : Int, es2 : Int, es3 : Int, draw : (Int, Boolean) => ForcedAction) extends Continue
case class GameOver(winners : $[Faction]) extends Continue
case object UnknownContinue extends Continue
case object TryAgain extends Continue

class AskWrapper(var ask : Ask)

object Asking {
    def apply(f : Faction) = new AskWrapper(Ask(f))
}

object RollBattle {
    def apply(faction : Faction, side : String, n : Int, roll : $[BattleRoll] => ForcedAction) : RollBattle = RollBattle("" + faction + " rolls " + (n == 0).?(" no dice").|((n == 1).?(" one die").|("" + n + " dice")) + " for " + side, n, roll)
}

trait SelfPerform { self : Action =>
    def perform(soft : VoidGuard)(implicit game : Game) : Continue
}

abstract class ForcedAction extends Action {
    def question(implicit game : Game) = "N/A"
    def option(implicit game : Game) = "N/A"
    def as(o : Any*) = new WrappedForcedAction(this, o.$)
}

case object CancelAction extends Action with Cancel {
    def question(implicit game : Game) = ""
    def option(implicit game : Game) = "Cancel"
}

case class GroupAction(t : String) extends Action with Info {
    def question(implicit game : Game) = t
    def option(implicit game : Game) = ""
}

case class InfoAction(g : $[Any], o : $[Any]) extends Action with Info {
    def question(implicit game : Game) = g./(game.desc).but("").mkString(" ")
    def option(implicit game : Game) = o./(game.desc).but("").mkString(" ")
}

trait HiddenAction extends Action with Info {
    def question(implicit game : Game) = ""
    def option(implicit game : Game) = ""
}

case object NeedOk extends HiddenAction


case class WrappedForcedAction(action : ForcedAction, o : $[Any]) extends Action with Wrapped {
    override def unwrap = action.unwrap
    def apply(q : Any*) = new WrappedQForcedAction(action, q.$, o)
    def question(implicit game : Game) = ""
    def option(implicit game : Game) = o./(game.desc).but("").mkString(" ")
}

case class WrappedQForcedAction(action : ForcedAction, q : $[Any], o : $[Any]) extends Action with Wrapped {
    override def unwrap = action.unwrap
    def question(implicit game : Game) = q./(game.desc).but("").mkString(" ")
    def option(implicit game : Game) = o./(game.desc).but("").mkString(" ")
}

trait Void { self : ForcedAction => }
trait OutOfTurn { self : Action => }

case object OutOfTurnReturn extends ForcedAction with Soft
case object OutOfTurnDone extends ForcedAction
case class OutOfTurnRepeat(faction : Faction, action : Action with Soft with OutOfTurn) extends ForcedAction with Soft



case object ReloadAction extends ForcedAction with Void
case object UpdateAction extends ForcedAction with Void
case class CommentAction(comment : String) extends ForcedAction with Void


trait Plan extends Record {
    val label : String
    val unselected : String = label
    val selected : String = label.hl
    val info : String = label.hh
    val group : String
    val requires : $[$[Plan]] = $($)
    def followers : $[Plan] = $
    def unfollowers : $[Plan] = $
}
trait DefaultPlan extends Plan
trait OnlyOnPlan extends Plan
trait OneOfPlan extends Plan with OnlyOnPlan


sealed abstract class GateDiplomacyPlan(val label : String) extends Plan {
    val group = "Gate Diplomacy".hh
}
case object GateDiplomacyPrompt extends GateDiplomacyPlan("Display all options") with DefaultPlan with OneOfPlan
case object GateDiplomacySkipAbandon extends GateDiplomacyPlan("Don't prompt abandoning gates") with OneOfPlan
case object GateDiplomacyCling extends GateDiplomacyPlan("Cling to the gates") with OneOfPlan
// HB Fix (2026-08-11): "Only Manual Gate Control" — when set, a unit moving into
// a region with an empty gate (or a unit left standing when a gate is abandoned)
// does NOT automatically occupy the gate. The gate stays uncontrolled until the
// player explicitly uses the "Control gates" menu. Suppresses the auto-assign in
// checkGatesGained; the manual AdjustGateControlAction path is unchanged.
case object GateDiplomacyOnlyManual extends GateDiplomacyPlan("Only Manual Gate Control") with OneOfPlan


sealed abstract class HighPriestGatesPlan(val label : String) extends Plan {
    val group = "High Priests".hh
}
case object HighPriestGatesPrompt extends HighPriestGatesPlan("Prompt controlling a gate") with DefaultPlan with OneOfPlan
case object HighPriestGatesSkip extends HighPriestGatesPlan("Always prefer Acolytes on the gates") with OneOfPlan


// HB Fix 79 (2026-06-06): DC Proselytize per-enemy drag command-plan menu.
// When a DC Acolyte moves out of an area carrying enemy Acolytes along, the
// per-enemy choice between off-gate vs on-gate Acolyte respects this plan.
sealed abstract class DCProselytizePlan(val label : String) extends Plan {
    val group = "DC Proselytize".styled(DC)
}
case object DCProselytizePrompt extends DCProselytizePlan("Always prompt") with DefaultPlan with OneOfPlan
case object DCProselytizePreferOnGate  extends DCProselytizePlan("Prefer Acolytes on Gate")  with OneOfPlan
case object DCProselytizePreferOffGate extends DCProselytizePlan("Prefer Acolytes off Gate") with OneOfPlan


sealed abstract class DevolvePlan(val label : String) extends Plan {
    val group = "Devolve".styled(GC)
}
case object DevolvePrompt extends DevolvePlan("Always prompt") with DefaultPlan with OneOfPlan
case object DevolveSkip extends DevolvePlan("Skip, unless Acolyte is under...") with OneOfPlan { override val followers = $(DevolveThreatOfCapture) }
trait DevolveThreat extends DevolvePlan { override val requires = $($(DevolveSkip)) }
case object DevolveThreatOfCapture extends DevolvePlan("...threat of capture") with DevolveThreat
case object DevolveThreatOfZingaya extends DevolvePlan("...threat of Zingaya") with DevolveThreat
case object DevolveThreatOfBeyondOne extends DevolvePlan("...threat of Beyond One") with DevolveThreat
case object DevolveThreatOfAttackOnGate extends DevolvePlan("...credible threat to the controlled gate") with DevolveThreat
case object DevolveThreatOfAttackOnGOO extends DevolvePlan("...credible threat of battle against GOO") with DevolveThreat


sealed abstract class DragonAscendingPlan(val label : String) extends Plan {
    val group = "Dragon Ascending".styled(OW)
}
case object DragonAscendingPrompt extends DragonAscendingPlan("Always prompt") with DefaultPlan with OneOfPlan
case object DragonAscendingSkip extends DragonAscendingPlan("Skip this action phase, unless...") with OneOfPlan { override val followers = $(DragonAscendingPowerPlus2) }
trait DragonAscendingPower extends DragonAscendingPlan with OnlyOnPlan {
    override val requires = $($(DragonAscendingSkip))
    override def unfollowers = $(DragonAscendingPowerPlus2, DragonAscendingPowerPlus3, DragonAscendingPowerPlus5, DragonAscendingPowerPlus7, DragonAscendingPowerPlus9).diff($(this))
    val power : Int
}
case object DragonAscendingPowerPlus2 extends DragonAscendingPlan("...to gain 2+ power") with DragonAscendingPower { val power = 2 }
case object DragonAscendingPowerPlus3 extends DragonAscendingPlan("...to gain 3+ power") with DragonAscendingPower { val power = 3 }
case object DragonAscendingPowerPlus5 extends DragonAscendingPlan("...to gain 5+ power") with DragonAscendingPower { val power = 5 }
case object DragonAscendingPowerPlus7 extends DragonAscendingPlan("...to gain 7+ power") with DragonAscendingPower { val power = 7 }
case object DragonAscendingPowerPlus9 extends DragonAscendingPlan("...to gain 9+ power") with DragonAscendingPower { val power = 9 }


sealed abstract class UnspeakableOathPlan(val label : String) extends Plan {
    val group = "Unspeakable Oath".hh
}
case object UnspeakableOathImmediately extends UnspeakableOathPlan("Queue Activation") with OneOfPlan {
    override val unselected = "§".styled("pain") + " " + label + " " + "§".styled("pain")
    override val selected = "§".styled("highlight") + " " + label.styled("kill") + " " + "§".styled("highlight")
    override val info = selected
}
case object UnspeakableOathPrompt extends UnspeakableOathPlan("Always prompt") with DefaultPlan with OneOfPlan
case object UnspeakableOathSkip extends UnspeakableOathPlan("Skip, unless...") with OneOfPlan { override val followers = $(UnspeakableOathThreatOfHPCapture, UnspeakableOathThreatOfAcolyteCapture, UnspeakableOathThreatOfAttackOnHighPriest, UnspeakableOathOpportunityEndOfPhase, UnspeakableOathThreatOfCatnapping) }
trait UnspeakableThreat extends UnspeakableOathPlan { override val requires = $($(UnspeakableOathSkip)) }
case object UnspeakableOathThreatOfHPCapture extends UnspeakableOathPlan("...threat of High Priest capture") with UnspeakableThreat
case object UnspeakableOathThreatOfGhroth extends UnspeakableOathPlan("...threat of Ghroth eliminating High Priest") with UnspeakableThreat
case object UnspeakableOathThreatOfThousandForms extends UnspeakableOathPlan("...threat of unopposed Thousand Forms") with UnspeakableThreat
case object UnspeakableOathThreatOfDryEternal extends UnspeakableOathPlan("...threat of battle again Rhan-Tegoth with no power") with UnspeakableThreat
case object UnspeakableOathOpportunityOfDreadCurse extends UnspeakableOathPlan("...opportunity for Dread Curse") with UnspeakableThreat
case object UnspeakableOathOpportunityEndOfPhase extends UnspeakableOathPlan("...end of Action Phase") with UnspeakableThreat
case object UnspeakableOathOpportunityFirstPlayer extends UnspeakableOathPlan("...become eligible First Player") with UnspeakableThreat

case object UnspeakableOathThreatOfAcolyteCapture extends UnspeakableOathPlan("...threat of Acolyte capture") with UnspeakableThreat
case object UnspeakableOathThreatOfAttackOnHighPriest extends UnspeakableOathPlan("...credible threat of High Priest being killed") with UnspeakableThreat
case object UnspeakableOathThreatOfAttackOnGate extends UnspeakableOathPlan("...credible threat to the controlled gate") with UnspeakableThreat
case object UnspeakableOathThreatOfAttackOnGOO extends UnspeakableOathPlan("...credible threat of battle against GOO") with UnspeakableThreat
case object UnspeakableOathThreatOfCatnapping extends UnspeakableOathPlan("...threat of Catnapping to the Moon") with UnspeakableThreat


sealed abstract class TBStalkPlan(val label : String) extends Plan {
    val group = "Stalk".styled(TB)
}
case object TBStalkPrompt extends TBStalkPlan("Always prompt") with DefaultPlan with OneOfPlan
case object TBStalkSkipAll extends TBStalkPlan("Skip, unless...") with OneOfPlan { override val followers = $(TBStalkThreatToGate) }
trait TBStalkThreat extends TBStalkPlan { override val requires = $($(TBStalkSkipAll)) }
case object TBStalkThreatToGate extends TBStalkPlan("...enemy moves to a Gated Area") with TBStalkThreat
case object TBStalkThreatToGOO extends TBStalkPlan("...enemy moves to GOO's Area") with TBStalkThreat
case object TBStalkThreatOfCapture extends TBStalkPlan("...threat of capture to a Cultist") with TBStalkThreat
case object TBStalkThreatNoTBUnit extends TBStalkPlan("...no TB Unit in the Area moved to") with TBStalkThreat
case object TBStalkThreatTBMoves extends TBStalkPlan("...TB moves a Unit") with TBStalkThreat

sealed abstract class TBRemoveGatePlan(val label : String) extends Plan {
    val group = "Remove Gate, Place Chthonian".styled(TB)
}
case object TBRemoveGatePrompt extends TBRemoveGatePlan("Always prompt") with DefaultPlan with OneOfPlan
case object TBRemoveGateSkip extends TBRemoveGatePlan("Skip, unless...") with OneOfPlan { override val followers = $(TBRemoveGateThreatOfCapture) }
trait TBRemoveGateThreat extends TBRemoveGatePlan { override val requires = $($(TBRemoveGateSkip)) }
case object TBRemoveGateThreatOfCapture extends TBRemoveGatePlan("...threat of capture") with TBRemoveGateThreat
case object TBRemoveGateThreatOfAttackOnGate extends TBRemoveGatePlan("...credible threat to a controlled gate") with TBRemoveGateThreat
case object TBRemoveGateThreatOfAttackOnGOO extends TBRemoveGatePlan("...credible threat of battle against GOO") with TBRemoveGateThreat
case object TBRemoveGateThreatOfCatnapping extends TBRemoveGatePlan("...threat of Catnapping to the Moon") with TBRemoveGateThreat
case object TBRemoveGateOpportunityEndOfPhase extends TBRemoveGatePlan("...end of Action Phase") with TBRemoveGateThreat


class Player(private val f : Faction)(implicit game : Game) {
    var gates : $[Region] = $
    var abandoned : $[Region] = $

    var spellbooks : $[Spellbook] = $
    var upgrades : $[Spellbook] = $
    var borrowed : $[Spellbook] = $

    var oncePerBattle : $[Spellbook] = $
    var oncePerAction : $[Spellbook] = $
    var oncePerRound : $[Spellbook] = $
    var oncePerTurn : $[Spellbook] = $
    var oncePerGame : $[Spellbook] = $

    var ignorePerInstant : $[Spellbook] = $
    var ignorePerTurn : $[Spellbook] = $

    var ignorePerGame : $[Spellbook] = $
    var ignorePerGameNew : $[Spellbook] = $

    def clings = options.has(GateDiplomacy).not || commands.has(GateDiplomacyCling)

    var unfulfilled : $[Requirement] = f.requirements(game.options)

    var power : Int = 8
    var doom : Int = 0
    var es : $[ElderSign] = $
    var revealed : $[ElderSign] = $
    var loyaltyCards : $[LoyaltyCard] = $
    var hired : Boolean = false
    // Dunwich Horror — guards Junior Whateley "Growth" so his controller banks exactly one
    // token per Doom Phase (reset in DoomDoneAction alongside `hired`).
    var juniorGrowthDone : Boolean = false

    var battled : $[Region] = $
    var acted : Boolean = false

    var units : $[UnitFigure] = f.allUnits.indexed./((uc, i) => new UnitFigure(f, uc, f.allUnits.take(i).count(uc) + 1, f.reserve))

    var hibernating = false
    var iceAge : |[Region] = None
    var unitGate : |[UnitFigure] = None

    var active = true

    var plans : $[Plan] = $
    var commands : $[Plan] = $

    def allGates = gates ++ unitGate./(_.region).$
    // Gate areas usable for placing/summoning this faction's units. The Moon is a
    // controlled Gate "for all purposes" (Moon Tile rule) and lives in BB.gates, so
    // .onMapOrMoon includes it by default — no per-faction special-casing needed.
    def neutralPlacementGates(implicit game : Game) : $[Region] = allGates.onMapOrMoon.distinct
    // SBR stage 2: while game.sbrHold is set (a mid-action triggers() poll under the v2
    // timing), no requirement counts as needed, so nothing is ticked off and no
    // requirement-guarded side effect (e.g. BB's Cat-in-every-start Power bonus) runs.
    def needs(rq : Requirement) = unfulfilled.contains(rq) && game.sbrHold.not
    // 2026-06-06 Fix 75 (Fix 2): slPermanentBorrowed lets SL retain DC unique
    // abilities (Tenebrosum + Depravity) PERMANENTLY when they were copied via
    // the Ancient Sorcery DC-bundle. Skips the normal "borrowed cleared at
    // end of doom phase" reset and skips the AncientSorcery oncePerGame guard.
    def has(sb : Spellbook) = f.abilities.contains(sb) || spellbooks.contains(sb) || upgrades.contains(sb) || (borrowed.contains(sb) && spellbooks.contains(AncientSorcery) && !used(AncientSorcery)) || (f == SL && game.slPermanentBorrowed.contains(sb))
    def used(sb : Spellbook) = oncePerGame.contains(sb) || oncePerTurn.contains(sb) || oncePerRound.contains(sb) || oncePerAction.contains(sb)
    def can(sb : Spellbook) = has(sb) && !used(sb)
    def ignored(sb : Spellbook) = ignorePerGame.contains(sb) || ignorePerTurn.contains(sb) || ignorePerInstant.contains(sb)
    def want(sb : Spellbook) = can(sb) && !ignored(sb)
    def hasAllSB = unfulfilled.none
    def unclaimedSB = f.library.num - spellbooks.num - unfulfilled.num
    def present(region : Region) = units.exists(_.region == region)
    def at(region : Region) = units.%(_.region == region)
    def at(region : Region, uclass : UnitClass) = units.%(_.region == region).%(_.uclass == uclass)
    def at(region : Region, utype : UnitType) = units.%(_.region == region).%(_.uclass.utype == utype)
    def at(region : Region, utype : UnitType, utype2 : UnitType) = units.%(_.region == region).%(u => u.uclass.utype == utype || u.uclass.utype == utype2)
    def pool = units.%(_.region == f.reserve)
    def onMap(uclass : UnitClass) = units.%(u => u.region.onMap && u.uclass == uclass)
    def onMap(utype : UnitType) = units.%(u => u.region.onMap && u.uclass.utype == utype)
    // Power-targeting variants: physical map PLUS the Moon (see implicits.onMapOrMoon).
    def onMapOrMoon(uclass : UnitClass) = units.%(u => u.region.onMapOrMoon && u.uclass == uclass)
    def onMapOrMoon(utype : UnitType) = units.%(u => u.region.onMapOrMoon && u.uclass.utype == utype)
    def all(uclass : UnitClass) = units.%(u => u.region.inPlay && u.uclass == uclass)
    def all(utype : UnitType) = units.%(u => u.region.inPlay && u.uclass.utype == utype)
    def allInPlay = units.%(_.region.inPlay)
    // HIGH-2 revised: ElderGod (Bastet) counts as GOO per spec §1.3 for capture-blocking,
    // Nyarlathotep Harbinger 2-ES, multi-GOO checks, etc.
    // Alt Ancients Holy Ground: Cathedrals with Holy Ground are true GOOs (with restrictions:
    // cannot be pained/moved/retreated, do not generate ES via RoA). They block capture, satisfy
    // GooMeetsGoo, and participate in all GOO-presence checks.
    def goos = units.%(_.region.inPlay).%(u => u.uclass.isGOO || (u.uclass == Cathedral && u.faction.spellbooks.contains(HolyGround)))
    def cultists = units.%(_.region.inPlay).%(_.uclass.utype == Cultist)
    // Lunacy (BB): Earth Cats count as Cultists for enemy-targeting effects.
    def cultistsForEnemyTargeting = units.%(_.region.inPlay).%(_.targetableAsCultistByEnemy)
    def acolytes = units.%(_.region.inPlay).%(_.uclass == Acolyte)

    def goo(uclass : UnitClass) = all(uclass).headOption.getOrElse(new UnitFigure(f, uclass, 1, f.reserve))
    def has(uclass : UnitClass) = all(uclass).any

    def satisfy(rq : Requirement, text : String, es : Int = 0) {
        if (f.needs(rq)) {
            f.unfulfilled = f.unfulfilled.but(rq)
            f.log("achieved", text.styled(f), ((es + rq.es) > 0).??("and gained " + (es + rq.es).es))
            f.takeES(es + rq.es)
            if (f == DC)
                game.dcLastFulfilledSBR = Some(rq)
        }
    }

    def satisfyIf(rq : Requirement, text : String, c : => Boolean, p : Int = 0) {
        if (f.needs(rq)) {
            if (c) {
                f.satisfy(rq, text, 0)
                if (p != 0) {
                    f.power += p
                    f.log("got", p.power)
                }
            }
        }
    }

    def takeES(n : Int) {
        val total = factions./(f => f.es.num + f.revealed.num).sum + game.tiBloodOfferingDiscardedES.num
        var count = n

        if (total + count > 36) {
            f.log("got", (total + count - 36).doom, "instead of", (total + count - 36).es)
            f.doom += (total + count - 36)
            // The Invasion (TI): Baphomet's Combat = 4 + Doom earned from Elder Signs
            // this Action Phase (§1.8). Elder Signs that overflow the 36-pool convert to
            // Doom — that is Doom earned from Elder Signs — so accumulate it for TI
            // within the Action Phase (the counter resets each Action Phase). Overflow
            // Signs convert 1:1 to Doom, so record one 1-value entry per converted Sign.
            if (f == TI && game.inActionPhase)
                game.tiElderSignValuesThisActionPhase ++= (total + count - 36).times(1)
            count = 36 - total
        }

        f.es ++= count.times(ElderSign(0))
    }

    def place(uc : UnitClass, r : Region) {
        // Bubastis Moon Guard (Fix 45 revised, v2.4.32): the Moon blocks
        // MOVEMENT for non-BB units (enforced at MoveAction), and blocks
        // TOKEN/BUILDING/OBJECT placement (Cathedrals, Craters, Gates, etc.)
        // for non-BB factions. UNIT placement (recruit, summon, devolve,
        // dimensional shambler, etc.) is ALLOWED for any faction on the Moon
        // if it would otherwise be legal in a map region with an enemy gate.
        // The Moon blocks movement, not placement. A cultist could be
        // recruited there, a dimensional shambler placed there, etc.
        // This guard is defense-in-depth for non-unit placement only.
        if (f != BB && r == BB.moon && (uc.utype == Token || uc.utype == Building || uc.utype == MapUnit)) {
            f.log("placement of", uc.styled(f), "on", BB.moon, "blocked: non-BB factions may not place tokens, buildings, or map objects on the Moon")
        }
        else {
            val poolUnits = f.pool(uc)
            if (poolUnits.isEmpty) {
                f.log("could not place", uc.styled(f), "in", r, "(none in reserve)")
                return
            }
            val u = poolUnits.first
            if (game.shaggaiEradicated.has(r)) {
                f.log("[SHAGGAI-ERROR] blocked placing", uc.styled(f), "in the Eradicated Area", r)
                return
            }
            u.region = r
            // Universal CG trigger — single chokepoint for all placements. Any
            // non-FB placement of a non-Building unit into a region with an FB
            // Revenant or Ghatanothoa must register the region for CG dispatch.
            // Covers: SummonAction, AwakenAction, RecruitAction (via Game.scala),
            // StartAction's initial acolyte placement (skipped — FB check guards),
            // plus every expansion that calls `self.place(...)` directly
            // (BG Avatar's replacement, AN Cathedral/Festival, YS Screaming Dead,
            // TS Undulate/Hecatomb, SL Lethargy, etc.).
            if (f != FB && uc.utype != Building &&
                game.fbHasCGActive &&
                FB.units.exists(u => u.region == r && (u.uclass == RevenantOfKnaa || u.uclass == Ghatanothoa)))
                game.fbCyclopeanGazeActionRegions :+= r
            game.logElderThingMovementBlocks(u, r)
        }
    }

    def canAccessGate(r : Region) = gates.contains(r) || f.unitGate.?(_.region == r) || (has(TheyBreakThrough) && game.gates.contains(r)) || (f == BB && r == BB.moon)

    // A Battle is only legal against a faction that actually has a Unit in the Area.
    // e.at(r) includes figures that are currently just Buildings (AN Cathedral until
    // Holy Ground, FM Screaming Wall), so use AN.figureIsUnit — the single source of
    // truth for "does this figure count as a Unit right now?" (r_d_homebrews_2e02ab6b:
    // a lone Cathedral could be attacked because the Building still satisfied `any`).
    def canAttack(r : Region)(e : Faction) =
        e.at(r).%(u => AN.figureIsUnit(u)).any && f.strength(at(r), e) > 0 && at(r).%(_.canBattle).any

    def canCapture(r : Region)(e : Faction) : Boolean =
        if (f == e)
            false
        else
        // Thousand Writhing Maws: Tentacles cannot be Captured — exclude from capture eligibility
        if (e.at(r, Cultist).%(u => u.uclass.canBeCaptured(u)).none)
            false
        else
        // Great Race of Yith: Possession — captures ignoring all protection
        if (f.at(r, GreatRaceOfYith).any)
            true
        else
        // Alt Ancients Holy Ground: Cathedrals with Holy Ground are true GOOs for capture purposes.
        if (e.goos.%(_.region == r).any)
            false
        else
        if (f.at(r).goos.any)
            true
        else
        if (f == AN && AN.can(HolyGround) && f.at(r, Cathedral).any)
            true
        else
        // DGT Black Rider: In Famine's Area, ignore enemy Monsters/Terrors when capturing
        if (game.setup.has(DGT) && f == DGT && DGT.has(BlackRider)) {
            val famineArea = DGT.units.%(_.uclass == Famine)./(_.region).headOption
            if (famineArea.has(r))
                true // Can capture despite enemy Monsters/Terrors
            else if (e.at(r, Terror).any)
                false
            else if (e.at(r, Monster).any)
                e.at(r, Monster).none
            else
                f.at(r, Terror).any || f.at(r, Monster).%(u => u.uclass.canCapture(u)).any
        }
        else
        if (e.at(r, Terror).any)
            false
        else
        if (e.at(r, Monster).any)
            e.at(r, Monster).none
        else
        // Elder Thing Mind Control: Ferox suppressed if Ithaqua shares area with enemy Elder Thing
        if (e.has(Ferox) && e.has(Ithaqua) && e.allInPlay.%(_.uclass == Ithaqua).any && !ElderThingMindControl.suppresses(e.goo(Ithaqua)))
            false
        else
        if (f.at(r, Terror).any)
            true
        else
        // Xyrious Storm (XSS) Frozen Solid: XSS Acolytes controlling Gates in Faction Glyph Areas
        // cannot be captured by Monsters. GOO/Cultist/Terror captures still apply (checked above).
        if (e == XSS && e.can(FrozenSolid) && e.at(r, Acolyte).%(_.onGate).any && XSSExpansion.isFactionGlyphArea(r)(game))
            false
        else {
            f.at(r, Monster).%(u => u.uclass.canCapture(u)).any
    }

    def summonRegions : $[Region] = (f.allGates.onMapOrMoon ++ f.can(TheyBreakThrough).??(f.enemies./~(_.allGates) ++ game.abandonedGates)).nex.distinct

    def iced(r : Region) : IceAges = {
        if (game.anyIceAge.not)
            NoIceAges
        else {
            val movedHere = f.at(r).tag(Moved).any
            // Show Ice Age unless explicitly moved here this turn *and* it's a normal (paid) move.
            if (movedHere && !f.oncePerAction.contains(FromBelow))
                NoIceAges
            else
                IceAges(factions.%(f => f.iceAge./(_ == r).|(false) && f.can(IceAge)).but(f))
        }
    }

    def taxIn(r : Region) : Int = f.iced(r).tax

    // Firstborn Infernal Pact: unspent discount this faction may put toward a cost.
    // The discount is its own pool — it is never added to Power. Zero inside FB's
    // menu-building blocks, which already count it once (fbIPMenuBoost).
    def ipCredit : Int = (f == FB && !game.fbIPMenuBoost).??(game.fbEffectiveIPDiscount)

    def affords(n : Int)(r : Region) = f.power + min(ipCredit, max(0, n)) >= f.taxIn(r) + n

    // Power check for costs with no region tax
    def canSpend(n : Int) = f.power + min(ipCredit, max(0, n)) >= n

    // Pay an Action's Power cost the Writhe way: Infernal Pact discount first,
    // real Power covers the rest. Returns the discount used.
    def payPower(n : Int, what : String) : Int = {
        val used = (f == FB).??(min(game.fbEffectiveIPDiscount, max(0, n)))
        if (used > 0) {
            game.fbInfernalPactDiscount -= used
            FB.log("Infernal Pact".styled(FB), "discounted", used.power, what)
        }
        f.power -= n - used
        used
    }

    def payTax(r : Region) : Int = {
        val s = iced(r)
        if (s.any) {
            // HB Fix 101 (2026-06-08): on a Tenebrosum repeat (sin-paid), skip
            // the IceAge power tax — Sin was paid in lieu of power per §1.5.1.
            // Also keeps the tax log line from consuming the one-shot Tenebrosum
            // prefix that's reserved for the headline action log.
            if (game.dcTenebrosumGuard) 0
            else {
                f.power -= s.tax
                f.log("lost", s.tax.power, "due to", s.list./(IceAge.styled).mkString(", "))
                s.tax
            }
        }
        else
            0
    }
}

object RitualTrack {
    val for3 = 5 :: 6 :: 7 :: 8 :: 9 :: 10 :: 999
    val for4 = 5 :: 6 :: 7 :: 7 :: 8 :: 8 :: 9 :: 10 :: 999
    val for5 = 5 :: 6 :: 6 :: 7 :: 7 :: 8 :: 8 :: 9 :: 9 :: 10 :: 999
}

case class IceAges(list : $[Faction]) {
    def any = list.any
    def tax = list.num
    def elem = list./(e => " (" + IceAge.styled(e) + ")").mkString("")
    override def toString = elem
}

object NoIceAges extends IceAges($)


sealed trait GameOption extends Record

case object QuickGame extends GameOption

case object GateDiplomacy extends GameOption
case object AsyncActions extends GameOption

case object HighPriests extends GameOption
case object NeutralSpellbooks extends GameOption
case object NeutralMonsters extends GameOption
case object NeutralTerrors extends GameOption
case object IGOOs extends GameOption
// Dunwich Horror — new "Neutral Cultists (Whateley Clan)" category toggle.
case object WhateleyClan extends GameOption
// Something About Cats task — Whateley "theft" toggle. Present = a Whateley Loyalty Card
// MAY be taken from a rival faction (theft ON). Absent (the DEFAULT) = theft OFF, so the
// setup row "Whateley Clan Unit Theft - Disable" reads "yes" by default and only unclaimed
// pool cards may be recruited. Modelled as "allowed" (deviation from default) so the
// default needs no reactive seeding — mere absence means disabled.
case object WhateleyTheftAllowed extends GameOption

case object IceAgeAffectsLethargy extends GameOption
case object Opener4P10Gates extends GameOption
case object OpenerCheapMutants extends GameOption
case object OpenerYogCurseDie extends GameOption
case object DemandTsathoggua extends GameOption
case object SleeperEasierSBR extends GameOption
case object SleeperEnergyNexusPreBattle extends GameOption
case object DSAlternateSpellbooks extends GameOption
// BUBASTIS: alt-variant spellbook option (Syzygy replaces Catabolism, Carnivore replaces Ailurophobia)
case object BBAlternateSpellbooks extends GameOption
// ALT ANCIENTS: alt-variant spellbook option (HolyGround replaces UnholyGround, Sanguinessence replaces Consecration, Crusade replaces WorshipServices)
case object ANAlternateSpellbooks extends GameOption
// THE INVASION: semi-official rebalance. Skips placing TI's starting Fiend unless the
// game also has the High Priests option enabled.
case object TINoFiendWithoutHighPriests extends GameOption


trait MapOption extends GameOption
case object MapEarth33 extends MapOption
case object MapEarth35 extends MapOption
case object MapEarth53 extends MapOption
case object MapEarth55 extends MapOption
case object MapLibrary33 extends MapOption
case object MapLibrary35 extends MapOption
case object MapLibrary53 extends MapOption
case object MapLibrary55 extends MapOption
case object MapYuggoth3 extends MapOption
case object MapYuggoth35 extends MapOption
case object MapYuggoth53 extends MapOption
case object MapYuggoth5 extends MapOption
case object MapPrim33 extends MapOption
case object MapPrim35 extends MapOption
case object MapPrim53 extends MapOption
case object MapPrim55 extends MapOption
case object MapShaggai33 extends MapOption
case object MapShaggai35 extends MapOption
case object MapShaggai53 extends MapOption
case object MapShaggai55 extends MapOption
case object MapDreamlands33 extends MapOption
case object MapDreamlands35 extends MapOption
case object MapDreamlands53 extends MapOption
case object MapDreamlands55 extends MapOption
// Primeval: the map can be played without its Glacier mechanic (default is with).
case object PrimevalNoGlaciers extends GameOption

abstract class LoyaltyCardGameOption(val lc : LoyaltyCard) extends GameOption

sealed trait NeutralMonsterOption extends LoyaltyCardGameOption
case object UseGhast extends LoyaltyCardGameOption(GhastCard) with NeutralMonsterOption
case object UseGug extends LoyaltyCardGameOption(GugCard) with NeutralMonsterOption
case object UseShantak extends LoyaltyCardGameOption(ShantakCard) with NeutralMonsterOption
case object UseStarVampire extends LoyaltyCardGameOption(StarVampireCard) with NeutralMonsterOption
case object UseVoonith extends LoyaltyCardGameOption(VoonithCard) with NeutralMonsterOption
case object UseDimensionalShamblers extends LoyaltyCardGameOption(DimensionalShamblerCard) with NeutralMonsterOption
case object UseGnorri extends LoyaltyCardGameOption(GnorriCard) with NeutralMonsterOption

// Something About Cats — Neutral Monsters
case object UseAsteroidCat extends LoyaltyCardGameOption(AsteroidCatCard) with NeutralMonsterOption
case object UseCatFromMercury extends LoyaltyCardGameOption(CatFromMercuryCard) with NeutralMonsterOption
case object UseCatFromVenus extends LoyaltyCardGameOption(CatFromVenusCard) with NeutralMonsterOption

// New Terrors
sealed trait NeutralTerrorOption extends LoyaltyCardGameOption
case object UseDhole extends LoyaltyCardGameOption(DholeCard) with NeutralTerrorOption
case object UseGreatRaceOfYith extends LoyaltyCardGameOption(GreatRaceOfYithCard) with NeutralTerrorOption
case object UseQuachilUttaus extends LoyaltyCardGameOption(QuachilUttausCard) with NeutralTerrorOption
case object UseShadowPharaoh extends LoyaltyCardGameOption(ShadowPharaohCard) with NeutralTerrorOption
case object UseHoundOfTindalos extends LoyaltyCardGameOption(HoundOfTindalosCard) with NeutralTerrorOption
case object UseBrownJenkin extends LoyaltyCardGameOption(BrownJenkinCard) with NeutralTerrorOption
case object UseElderShoggoth extends LoyaltyCardGameOption(ElderShoggothCard) with NeutralTerrorOption

// Something About Cats — Terror
case object UseCatFromNeptune extends LoyaltyCardGameOption(CatFromNeptuneCard) with NeutralTerrorOption

// New Monsters
case object UseMoonbeast extends LoyaltyCardGameOption(MoonbeastCard) with NeutralMonsterOption
case object UseAlbinoPenguins extends LoyaltyCardGameOption(AlbinoPenguinsCard) with NeutralMonsterOption
case object UseElderThing extends LoyaltyCardGameOption(ElderThingCard) with NeutralMonsterOption
case object UseLengSpider extends LoyaltyCardGameOption(LengSpiderCard) with NeutralMonsterOption
case object UseSatyr extends LoyaltyCardGameOption(SatyrCard) with NeutralMonsterOption
case object UseInsectsFromShaggai extends LoyaltyCardGameOption(InsectsFromShaggaiCard) with NeutralMonsterOption
case object UseServitor extends LoyaltyCardGameOption(ServitorCard) with NeutralMonsterOption

sealed trait IGOOOption extends LoyaltyCardGameOption
case object UseByatis extends LoyaltyCardGameOption(ByatisCard) with IGOOOption
case object UseAbhoth extends LoyaltyCardGameOption(AbhothCard) with IGOOOption
case object UseDaoloth extends LoyaltyCardGameOption(DaolothCard) with IGOOOption
case object UseNyogtha extends LoyaltyCardGameOption(NyogthaCard) with IGOOOption
case object UseTulzscha extends LoyaltyCardGameOption(TulzschaCard) with IGOOOption
case object UseYgolonac extends LoyaltyCardGameOption(YgolonacCard) with IGOOOption
case object UseAzathothIGOO extends LoyaltyCardGameOption(AzathothIGOOCard) with IGOOOption
case object UseCthugha extends LoyaltyCardGameOption(CthughaCard) with IGOOOption
case object UseMotherHydra extends LoyaltyCardGameOption(MotherHydraCard) with IGOOOption
case object UseYig extends LoyaltyCardGameOption(YigCard) with IGOOOption
case object UseFatherDagon extends LoyaltyCardGameOption(FatherDagonCard) with IGOOOption
case object UseGhatanotoaIGOO extends LoyaltyCardGameOption(GhatanotoaIGOOCard) with IGOOOption
case object UseBloatedWoman extends LoyaltyCardGameOption(BloatedWomanCard) with IGOOOption
case object UseAtlachNacha extends LoyaltyCardGameOption(AtlachNachaCard) with IGOOOption
case object UseBokrug extends LoyaltyCardGameOption(BokrugCard) with IGOOOption
case object UseGlaakiIGOO extends LoyaltyCardGameOption(GlaakiIGOOCard) with IGOOOption
// Something About Cats — Hagarg Ryonis (Independent Elder God)
case object UseHagargRyonis extends LoyaltyCardGameOption(HagargRyonisCard) with IGOOOption
// Dunwich Horror — Dire Yog-Sothoth is an Independent Great Old One.
case object UseDireYogSothoth extends LoyaltyCardGameOption(DireYogSothothCard) with IGOOOption

// Dunwich Horror — the four Whateley Clan cards (own category).
sealed trait WhateleyClanOption extends LoyaltyCardGameOption
case object UseLaviniaWhateley extends LoyaltyCardGameOption(LaviniaWhateleyCard) with WhateleyClanOption
case object UseWilburWhateley extends LoyaltyCardGameOption(WilburWhateleyCard) with WhateleyClanOption
case object UseWizardWhateley extends LoyaltyCardGameOption(WizardWhateleyCard) with WhateleyClanOption
// Something About Cats task — Junior Whateley is a Terror, so its setup checkbox lives in the
// "Neutral Terrors" menu group (NeutralTerrorOption), not the Neutral Cultists group. It remains
// a Whateley clan unit mechanically (its .lc is a WhateleyLoyaltyCard, so it is still recruited /
// stealable through the Whateley Doom-Phase flow).
case object UseJuniorWhateley extends LoyaltyCardGameOption(JuniorWhateleyCard) with NeutralTerrorOption

case class PlayerCount(n : Int) extends GameOption

object GameOptions {
    val all = $(
        QuickGame,
        GateDiplomacy,
        AsyncActions,
        HighPriests,
        NeutralSpellbooks,
        NeutralMonsters,
        NeutralTerrors,
        IGOOs,
        WhateleyClan,
        WhateleyTheftAllowed,
        IceAgeAffectsLethargy,
        Opener4P10Gates,
        OpenerCheapMutants,
        OpenerYogCurseDie,
        DemandTsathoggua,
        SleeperEasierSBR,
        SleeperEnergyNexusPreBattle,
        DSAlternateSpellbooks,
        // BUBASTIS: alt-variant spellbook option
        BBAlternateSpellbooks,
        // ALT ANCIENTS: alt-variant spellbook option
        ANAlternateSpellbooks,
        // THE INVASION: semi-official rebalance, no starting Fiend without High Priests
        TINoFiendWithoutHighPriests,
        PrimevalNoGlaciers,
        MapEarth33,
        MapEarth35,
        MapEarth53,
        MapEarth55,
        MapLibrary33,
        MapLibrary35,
        MapLibrary53,
        MapLibrary55,
        MapYuggoth3,
        MapYuggoth35,
        MapYuggoth53,
        MapYuggoth5,
        MapPrim33,
        MapPrim35,
        MapPrim53,
        MapPrim55,
        MapShaggai33,
        MapShaggai35,
        MapShaggai53,
        MapShaggai55,
        MapDreamlands33,
        MapDreamlands35,
        MapDreamlands53,
        MapDreamlands55,
        UseGhast,
        UseGug,
        UseShantak,
        UseStarVampire,
	UseVoonith,
        UseDimensionalShamblers,
        UseGnorri,
        UseAsteroidCat,
        UseCatFromMercury,
        UseCatFromVenus,
        UseDhole,
        UseGreatRaceOfYith,
        UseQuachilUttaus,
        UseShadowPharaoh,
        UseHoundOfTindalos,
        UseBrownJenkin,
        UseElderShoggoth,
        UseCatFromNeptune,
        UseMoonbeast,
        UseAlbinoPenguins,
        UseElderThing,
        UseLengSpider,
        UseSatyr,
        UseInsectsFromShaggai,
        UseServitor,
        UseByatis,
        UseAbhoth,
        UseDaoloth,
        UseNyogtha,
        UseTulzscha,
        UseYgolonac,
        UseAzathothIGOO,
        UseCthugha,
        UseMotherHydra,
        UseYig,
        UseFatherDagon,
        UseGhatanotoaIGOO,
        UseBloatedWoman,
        UseAtlachNacha,
        UseBokrug,
        UseGlaakiIGOO,
        UseHagargRyonis,
        UseDireYogSothoth,
        UseLaviniaWhateley,
        UseWilburWhateley,
        UseWizardWhateley,
        UseJuniorWhateley,
        PlayerCount(3),
        PlayerCount(4),
        PlayerCount(5),
    )
}

trait Expansion {
    def perform(a : Action, soft : VoidGuard)(implicit game : Game) : Continue

    def triggers()(implicit game : Game) : Unit = {}

    def eliminate(u : UnitFigure)(implicit game : Game) : Unit = {}

    def afterAction()(implicit game : Game) : Unit = {}

    implicit class ActionMatch(val a : Action) {
        def @@(t : Action => Continue) = t(a)
        def @@(t : Action => Boolean) = t(a)
    }
}


case object StartAction extends ForcedAction
case object SetupFactionsAction extends ForcedAction
case class CheckSpellbooksAction(then : ForcedAction) extends ForcedAction
// SBR timing v2 marker (see Game.sbrCheckpoint). A recorded no-op: from the journal line
// that holds it onward, spellbook requirements are polled at the end of every action.
// Journals without it replay with the old (scattered) timing throughout.
case class SBRTimingV2Action(then : ForcedAction) extends ForcedAction
case object AfterPowerGatherAction extends ForcedAction
case class BeforeFirstPlayerAction(l : $[Faction]) extends ForcedAction
case object FirstPlayerDeterminationAction extends ForcedAction
case object PlayOrderAction extends ForcedAction
case object HagargSubversionPhaseAction extends ForcedAction
case class HagargSubversionChooseAction(self : Faction, f : Faction) extends BaseFactionAction("Subversion".hl, "Target " + f.name)
case object DoomPhaseStartAction extends ForcedAction
case class PowerGatherAction(then : Faction) extends ForcedAction
case object DoomPhaseAction extends ForcedAction
// Yuggoth: the rest of the Doom Phase start, after the Watcher's Decay roll
case object DoomPhaseAfterDecayAction extends ForcedAction
case object ActionPhaseAction extends ForcedAction
case object GameOverPhaseAction extends ForcedAction

abstract class BaseFactionAction(private val q : Game => String, private val o : Game => String) extends FactionAction {
    def question(implicit game : Game) = q(game)
    def option(implicit game : Game) = o(game)
}
abstract class OptionFactionAction(private val o: Game => String) extends FactionAction {
    def option(implicit game : Game) = o(game)
}

case class StartingRegionAction(self : Faction, r : Region) extends ForcedAction
case class FirstPlayerAction(self : Faction, f : Faction) extends BaseFactionAction("First player", f)
case class PlayDirectionAction(self : Faction, order : $[Faction]) extends BaseFactionAction("Order of play", order.mkString(" > "))

trait MainQuestion extends FactionAction {
    def question(implicit game : Game) = game.nexed.some./(n => "" + EnergyNexus + " in " + n.mkString(", ")).|("" + self + (self.acted || self.battled.any).??(" unlimited") + " action") + " (" + {
        if (game.dcTenebrosumGuard && (self == DC || self == SL)) {
            val sin = if (self == SL) game.slSin else game.dcSin
            (sin > 0).?(sin.toString.styled("dc") + " Sin").|(("0 Sin").styled("dc"))
        } else
            (self.power > 0).?(self.power.power).|("0 power")
    } + ")"
    override def safeQ(implicit game : Game) = self @@ {
        case f if game.nexed.any => "" + EnergyNexus + " in " + game.nexed.mkString(", ")
        case f if f.acted => "Unlimited actions"
        case f => "Main action"
    }
}

trait DoomQuestion extends FactionAction {
    def question(implicit game : Game) = "" + self + " doom phase (" + (self.power > 0).?(self.power.power).|("0 power") + ")"
    override def safeQ(implicit game : Game) = "" + self + " doom phase"
}

case class SpellbookAction(self : Faction, sb : Spellbook, then : ForcedAction) extends BaseFactionAction(implicit g => (self.unclaimedSB == 1).?("Receive spellbook").|("Receive " + self.unclaimedSB + " spellbooks"), {
    val p = s""""${self.short}", "${sb.name.replace('\\'.toString, '\\'.toString + '\\'.toString)}"""".replace('"'.toString, "&quot;")
    val qm = Overlays.imageSource("question-mark")
    "<div class=sbdiv>" +
        sb +
        s"""<img class=explain src="${qm}" onclick="event.stopPropagation(); onExternalClick(${p})" onpointerover="onExternalOver(${p})" onpointerout="onExternalOut(${p})" />""" +
    "</div>"
})

case class ElderSignAction(f : Faction, n : Int, value : Int, public : Boolean, then : ForcedAction) extends ForcedAction

case class DoomAction(faction : Faction) extends ForcedAction
case class DoomNextPlayerAction(faction : Faction) extends ForcedAction
case class DoomDoneAction(self : Faction) extends BaseFactionAction(" ", "Done".styled("power")) with PowerNeutral
// Doom phase mandatory choices — shown in DoomAction menu, must resolve before Done
case class InnsmouthLookDoomAction(self : Faction) extends OptionFactionAction("The Innsmouth Look".styled("nt") + " (mandatory)") with DoomQuestion
case class MessengerOfYigDoomAction(self : Faction, yigOwner : Faction) extends OptionFactionAction("Messenger of Yig".styled("nt") + " (mandatory)") with DoomQuestion

case class PreMainAction(faction : Faction) extends ForcedAction
case class PreActionPromptsAction(faction : Faction, l : $[Faction]) extends ForcedAction
case class MainGatesAction(faction : Faction) extends ForcedAction
case class MainAction(faction : Faction) extends ForcedAction

case class EndPhasePromptsAction(last : Faction, l : $[Faction]) extends ForcedAction


case class OutOfTurnRefresh(action : Action) extends HiddenAction

case class EndAction(self : Faction) extends ForcedAction
case class AfterAction(self : Faction) extends ForcedAction

case object ProceedBattlesAction extends ForcedAction

case class EndTurnAction(self : Faction) extends BaseFactionAction(" ", "Done".styled("power")) with PowerNeutral
case class NextPlayerAction(faction : Faction) extends ForcedAction

case class AdjustGateControlAction(self : Faction, changed : Boolean, then : ForcedAction) extends OptionFactionAction("Control gates") with MainQuestion with Soft
case class ControlGateAction(self : Faction, r : Region, u : UnitRef, then : ForcedAction) extends ForcedAction with NoClear
case class AbandonGateAction(self : Faction, r : Region, then : ForcedAction) extends ForcedAction with NoClear

case class RitualAction(self : Faction, cost : Int, k : Int) extends OptionFactionAction(implicit g => {
    val ipDiscount = if (self == FB) min(g.fbEffectiveIPDiscount, cost) else 0
    // [LEGACY REPLAY ONLY] fbeOverlordDiscount: HB Fix 127 cost-discount mechanic,
    // retired in the v16 FBE redesign — no fresh-play offer site can set it > 0
    // anymore, kept only so an old in-progress save's pending discount still previews.
    val oodDiscount = if (self == FBE) min(g.fbeOverlordDiscount, cost) else 0
    val effectiveCost = cost - ipDiscount - oodDiscount
    val base = "Perform " + "Ritual of Annihilation".styled("doom") + " for " + effectiveCost.power +
        (ipDiscount > 0).??(" (" + "IP discounted".styled(FB.style) + ")") +
        (oodDiscount > 0).??(" (" + "OoD discounted".styled(FBE.style) + ")")
    // TT Tablets of the Gods: show bonus ES count and HP elimination warning
    val tabletsExtra = (self == TT && self.can(TabletsOfTheGods)).??{
        val bonus = self.gates.count(r => self.at(r, HighPriest).any)
        " — " + TabletsOfTheGods.styled(TT) + ": +" + bonus.es + ", eliminate all " + HighPriest.styled(TT)
    }
    // TT Inerrant: show bonus ES count
    val inerrantExtra = (self == TT && self.can(Inerrant)).??{
        val bonus = g.board.regions.count(r => self.at(r).goos.any && g.factions.but(TT).exists(e => e.gates.has(r)))
        " — " + Inerrant.styled(TT) + ": +" + bonus.es
    }
    base + tabletsExtra + inerrantExtra
}) with DoomQuestion

case class RevealESMainAction(self : Faction, then : ForcedAction) extends BaseFactionAction("", "View " + "Elder Signs".styled("es")) with Soft with PowerNeutral
case class RevealESOutOfTurnAction(self : Faction) extends BaseFactionAction("Elder Signs", "View " + "Elder Signs".styled("es")) with Soft
case class InfoESOutOfTurnAction(self : Faction) extends BaseFactionAction("Elder Signs", "View " + "Elder Signs".styled("es")) with Soft
case class RevealESAction(self : Faction, es : $[ElderSign], power : Boolean, next : Action) extends BaseFactionAction(implicit g => "Elder Signs".styled("es") + " " + self.es./(_.short).mkString(" "), implicit g => (es.%(_.value > 0).num == 1).?("Reveal " + es(0).short).|("Reveal all for " + self.es./(_.value).sum.doom)) with OutOfTurn
case class InfoESAction(self : Faction, es : $[ElderSign], power : Boolean, next : Action) extends BaseFactionAction(implicit g => "Elder Signs".styled("es") + " " + self.es./(_.short).mkString(" "), implicit g => (es.%(_.value > 0).num == 1).?("Reveal " + es(0).short).|("Reveal all for " + self.es./(_.value).sum.doom)) with Info

case class PassAction(self : Faction) extends OptionFactionAction("Pass and lose remaining power") with MainQuestion

case class MoveMainAction(self : Faction) extends OptionFactionAction("Move") with MainQuestion with Soft
case class MoveContinueAction(self : Faction, moved : Boolean) extends ForcedAction with Soft
case class MoveSelectAction(self : Faction, u : UnitRef, r : Region, cost : Int) extends ForcedAction with Soft
case class MoveAction(self : Faction, u : UnitRef, from : Region, to : Region, cost : Int) extends ForcedAction
case class MovedAction(self : Faction, u : UnitRef, from : Region, to : Region) extends ForcedAction
case class MoveDoneAction(self : Faction) extends ForcedAction

case class AttackMainAction(self : Faction, l : $[Region], effect : |[Spellbook]) extends OptionFactionAction("Battle") with MainQuestion with Soft
case class AttackAction(self : Faction, r : Region, f : Faction, effect : |[Spellbook]) extends BaseFactionAction(implicit g => "Battle in " + r + effect./(" with " + _).|("") + self.iced(r), f)

case class BuildGateMainAction(self : Faction, l : $[Region]) extends OptionFactionAction("Build Gate") with MainQuestion with Soft
case class BuildGateAction(self : Faction, r : Region) extends BaseFactionAction(implicit g => {
    val baseCost = 3 - self.has(UmrAtTawil).??(1)
    "Build gate" + g.forNPowerWithTax(r, self, baseCost) + " in"
}, implicit g => r + g.newGateNote(r))

case class CaptureMainAction(self : Faction, l : $[Region], effect : |[Spellbook]) extends OptionFactionAction("Capture") with MainQuestion with Soft
case class CaptureAction(self : Faction, r : Region, f : Faction, effect : |[Spellbook]) extends ForcedAction
case class CaptureTargetAction(self : Faction, r : Region, f : Faction, ur : UnitRef, effect : |[Spellbook]) extends ForcedAction
// Mind Parasite: separate capture flow for parasitized cultists
case class MindParasiteCaptureMainAction(self : Faction) extends OptionFactionAction("Attempt to Capture Acolyte with Mind Parasite") with MainQuestion with Soft
case class MindParasiteCaptureTargetAction(self : Faction, r : Region, ur : UnitRef) extends ForcedAction
// Mind Parasite: original faction can block capture of their parasitized cultist
case class MindParasiteBlockCaptureAction(self : Faction, captor : Faction, r : Region, ur : UnitRef) extends BaseFactionAction("Mind Parasite", "Block capture of parasitized Acolyte")
case class MindParasiteAllowCaptureAction(self : Faction, captor : Faction, r : Region, ur : UnitRef) extends BaseFactionAction("Mind Parasite", "Allow capture")
// Brain Cylinder (Yuggoth): capturing a Brain Cylinder lets the capturing Faction choose
// to Convert it into their own color (up to their own 4-Cylinder cap) instead of a normal
// capture. Only offered while the capturing Faction is under that cap.
case class BrainCylinderConvertAction(self : Faction, r : Region, victimOwner : Faction, ur : UnitRef, yithPresent : Boolean, overrideUsed : Boolean, effect : |[Spellbook]) extends BaseFactionAction("Brain Cylinder captured", "Convert into your own Brain Cylinder")
case class BrainCylinderSacrificeAction(self : Faction, r : Region, victimOwner : Faction, ur : UnitRef, yithPresent : Boolean, overrideUsed : Boolean, effect : |[Spellbook]) extends BaseFactionAction("Brain Cylinder captured", "Capture normally (for Sacrifice)")
// Cat from Venus: Honeymoon — special capture that grants +1 Power and returns cultist to pool
case class CatFromVenusCaptureMainAction(self : Faction) extends OptionFactionAction("Cat from Venus - Capture cultist") with MainQuestion with Soft
case class CatFromVenusCaptureAction(self : Faction, r : Region, f : Faction) extends ForcedAction
case class CatFromVenusCaptureTargetAction(self : Faction, r : Region, f : Faction, ur : UnitRef) extends ForcedAction

case class RecruitMainAction(self : Faction, uc : UnitClass, l : $[Region]) extends OptionFactionAction("Recruit " + uc.styled(self)) with MainQuestion with Soft
case class RecruitAction(self : Faction, uc : UnitClass, r : Region) extends BaseFactionAction(implicit g => {
    val baseCost = self.recruitCost(uc, r)
    "Recruit " + uc.styled(self) + g.forNPowerWithTax(r, self, baseCost) + " in"
}, implicit g => r + self.iced(r))

case class SummonMainAction(self : Faction, uc : UnitClass, l : $[Region], suffix : String = "") extends OptionFactionAction("Summon " + uc.styled(self) + suffix) with MainQuestion with Soft
case class SummonAction(self : Faction, uc : UnitClass, r : Region) extends BaseFactionAction(implicit g => {
    val baseCost = self.summonCost(uc, r)
    "Summon " + uc.styled(self) + g.forNPowerWithTax(r, self, baseCost) + " in"
}, implicit g => r + self.iced(r))
case class SummonFromPoolAction(self : Faction, uc : UnitClass, r : Region) extends BaseFactionAction(implicit g => {
    val baseCost = self.summonCost(uc, r)
    "Summon " + uc.styled(self) + " from pool" + g.forNPowerWithTax(r, self, baseCost) + " in"
}, implicit g => r + self.iced(r))
case class SummonFromVelvetFanAction(self : Faction, uc : UnitClass, r : Region) extends BaseFactionAction(implicit g => {
    val baseCost = self.summonCost(uc, r)
    "Summon " + uc.styled(self) + " from Velvet Fan" + g.forNPowerWithTax(r, self, baseCost) + " in"
}, implicit g => r + self.iced(r))
case class SummonedAction(self : Faction, uc : UnitClass, r : Region, l : $[Region]) extends ForcedAction

case class AwakenMainAction(self : Faction, uc : UnitClass, l : $[Region]) extends OptionFactionAction("Awaken " + uc.styled(self)) with MainQuestion with Soft
case class AwakenAction(self : Faction, uc : UnitClass, r : Region, cost : Int) extends BaseFactionAction(g => "Awaken " + uc.styled(self) + g.forNPowerWithTax(r, self, cost) + " in", implicit g => r + self.iced(r))
case class AwakenedAction(self : Faction, uc : UnitClass, r : Region, cost : Int) extends ForcedAction

case class Offer(f : Faction, n : Int)

case class SacrificeHighPriestDoomAction(self : Faction) extends OptionFactionAction("Sacrifice " + "High Priest".styled(self)) with DoomQuestion with Soft with PowerNeutral
case class SacrificeHighPriestMainAction(self : Faction) extends OptionFactionAction("Sacrifice " + "High Priest".styled(self)) with MainQuestion with Soft
case class SacrificeHighPriestPromptAction(self : Faction, then : ForcedAction) extends ForcedAction with Soft
case class SacrificeHighPriestAction(self : Faction, r : Region, then : ForcedAction) extends BaseFactionAction("Sacrifice to gain " + 2.power, HighPriest.styled(self) + " in " + r)

case object SacrificeHighPriestAllowedAction extends HiddenAction
case class SacrificeHighPriestOutOfTurnMainAction(self : Faction) extends BaseFactionAction("Unspeakable Oath".hl, "Sacrifice " + "High Priest".styled(self)) with Soft

case class CommandsMainAction(self : Faction) extends BaseFactionAction("  ", "Commands".styled(self)) with OutOfTurn with Soft
case class CommandsAddAction(self : Faction, plan : Plan) extends BaseFactionAction(plan.group, plan.unselected) with OutOfTurn with NoClear
case class CommandsRemoveAction(self : Faction, plan : Plan) extends BaseFactionAction(plan.group, plan.selected) with OutOfTurn with NoClear
case class CommandsInfoAction(self : Faction, plan : Plan) extends BaseFactionAction(plan.group, plan.unselected) with Info

// Player names: set by the alternative faction picker (recorded at game creation) or via
// Commands -> "Change Name". An empty name means "default", and nothing is shown.
object PlayerNames {
    // Plain printable ASCII only (the server strips anything else), no quotes/backslashes
    // (log serialization) and no HTML special characters (names are shown as raw HTML).
    def clean(s : String) : String = s.filter(c => c >= 32 && c < 127 && "\"\\<>&".contains(c).not).trim.take(24)
    def isDefault(s : String) : Boolean = clean(s).isEmpty || clean(s).matches("(?i)player\\s*[0-9]+")
}

case class PlayerNameMainAction(self : Faction) extends BaseFactionAction("Player Name", "Change Name") with OutOfTurn with Soft
case class PlayerNameEditAction(self : Faction) extends BaseFactionAction("Player Name", "Edit Name") with OutOfTurn with Soft
case class SetPlayerNameAction(self : Faction, name : String) extends BaseFactionAction("Player Name", "Save") with OutOfTurn


class Game(rawBoard : Board, val ritualTrack : $[Int], val setup : $[Faction], val logging : Boolean, val providedOptions : $[GameOption]) extends Expansion {
    // The printed board, with every Area.
    val baseBoard : Board = rawBoard match {
        case s : ShaggaiBoard => s.base
        case b => b
    }
    // Shaggai: Eradicated Areas, permanent. Declared here because `board` reads it.
    var shaggaiEradicated : $[Region] = $
    // On Shaggai, a view of the board without the Eradicated Areas.
    val board : Board = if (baseBoard.isShaggaiMap) new ShaggaiBoard(baseBoard, this) else baseBoard
    // Shaggai: Worm number -> Area, and whether the current Move skipped an Eradicated Area.
    var shaggaiWorms : Map[Int, Region] = baseBoard.wormStartArea./(r => Map(1 -> r)).|(Map[Int, Region]())
    var shaggaiSkipped : Boolean = false
    var shaggaiScreamers : $[UnitRef] = $
    // Kept apart from shaggaiSkipped so that cancelling an Animated Rush can clear it.
    var shaggaiRushSkipped : Boolean = false
    // Pilgrimage, Tsunami, Manned Battlements: the group (kept in shaggaiScreamers) skipped an Eradicated Area.
    var shaggaiGroupSkipped : Boolean = false
    // "Awaken X" requirements skipped with Cosmic Power while X has never been Awakened.
    var shaggaiNotAwakened : $[(Faction, Requirement)] = $

    // An open "Awaken X" requirement is how the engine knows X was never Awakened. Cosmic Power
    // closes the requirement without an Awakening, so prices must ask this instead of needs().
    def neverAwakened(f : Faction, rq : Requirement) : Boolean = {
        implicit val game : Game = this
        f.needs(rq) || shaggaiNotAwakened.has((f, rq))
    }

    private implicit val game : Game = this

    // ── Catnapping / Lunacy: BB gains enemy Power spent to move a unit OFF the Moon ──
    // The generic MoveAction handler already credits BB when a plain paid Move leaves
    // the Moon (o == BB.moon && cost > 0). Special-movement powers (Hastur "Heard His
    // Name", Screaming Dead, Arctic Wind, Undulate, Burrow, Omnipotence, Idolatry, BG
    // Avatar, …) mutate `.region` directly and bypass that hook, so each must call this
    // helper explicitly with the Power the mover spent, once per unit leaving the Moon.
    //   * powerSpent should be the full Power the enemy paid for THIS unit's move,
    //     ignoring any per-power discount (e.g. Burrow credits the pre-discount cost).
    //   * Only call for powers that could validly be used on the Moon — the Moon counts
    //     as a LAND area, so water-only powers (Submerge) never reach here.
    //   * Never credit BB for its own moves, or for free moves (powerSpent <= 0).
    def creditCatnappingOffMoon(mover : Faction, origin : Region, powerSpent : Int, via : Spellbook) : Unit = {
        if (factions.has(BB) && BB.can(Catnapping) && mover != BB && origin == BB.moon && powerSpent > 0) {
            BB.power += powerSpent
            BB.log(Catnapping.styled(BB) + ": gained", powerSpent.power, "from", mover.full, "using", via.styled(mover), "to move off", BB.moon)
        }
    }

    val options = providedOptions ++ $(PlayerCount(setup.num))

    var expansions : $[Expansion] =
        // Shaggai first: it watches Move actions before any other handler.
        board.isShaggaiMap.$(ShaggaiExpansion) ++
        setup./~ {
            case GC => $(GCExpansion)
            case CC => $(CCExpansion)
            case BG => $(BGExpansion)
            case YS => $(YSExpansion)
            case SL => $(SLExpansion)
            case WW => $(WWExpansion)
            case OW => $(OWExpansion)
            case AN => $(ANExpansion)
            // Tombstalker (TS): register TS expansion handler for Death March, Hecatomb, tomes, and all TS actions
            case TS => $(TSExpansion)
            // Firstborn (FB): register FB expansion handler for action dispatch, triggers, and state
            case FB => $(FBExpansion)
            // Daemon Sultan (DS): register DS expansion handler
            case DS => $(DSExpansion)
            // Tcho-Tcho (TT): register TT expansion handler
            case TT => $(TTExpansion)
            // Bubastis (BB): register BB expansion handler
            case BB => $(BBExpansion)
            // Defilers Court (DC): Homebrew faction
            case DC => $(DCExpansion)
            // Faceless Blight (FBE): Homebrew faction
            case FBE => $(FBEExpansion)
            // Fleshmason (FM): Homebrew designer faction
            case FM => $(FMExpansion)
            case PRM => $(PRMExpansion)
            // Xyrious Storm (XSS): Homebrew faction
            case XSS => $(XSSExpansion)
            // The Burrowers Beneath (TB): Homebrew faction
            case TB => $(TBExpansion)
            // Colour Out of Space (CS): Homebrew faction
            case CS => $(CSExpansion)
            // The Invasion (TI): Homebrew faction
            case TI => $(TIExpansion)
            // Desert Guardian (DGT): register DGT expansion handler for Martyr's Cry reset
            case DGT => $(DGTExpansion)
            // Sphinx Worshippers (SW): Homebrew designer faction
            case SW => $(SWExpansion)
            // Tribulation v16 (TRB): Homebrew designer faction (distinct from DGT above)
            case TRB => $(TRBExpansion)
        } ++
        options.has(NeutralSpellbooks).$(NeutralSpellbooksExpansion) ++
        (options.of[NeutralMonsterOption].any || options.of[NeutralTerrorOption].any || options.of[WhateleyClanOption].any).$(NeutralMonstersExpansion) ++
        options.of[IGOOOption].any.$(IGOOsExpansion) ++
        board.isLibraryMap.$(LibraryExpansion) ++
        board.isYuggothMap.$(YuggothExpansion) ++
        board.isPrimevalMap.$(PrimevalExpansion) ++
        board.isDreamlandsMap.$(DreamlandsExpansion) ++
        $(this)

    val players = setup./(f => f -> new Player(f)).toMap

    // Opener Buff: Cheap Mutants — pool size stays at 4 (removed reduction)
    // Old behavior removed: no longer reduces mutant pool from 4 to 3


    val noPlayer = new Player(NoFaction)

    var neutrals : Map[NeutralFaction, Player] = Map()
    def factionlike = setup ++ neutrals.keys

    // Yuggoth Phase 2 — The Watcher (neutral Great Old One). Registered permanently
    // (not lazily) the moment a Yuggoth board is in play, same idiom as NeutralAbhoth's
    // lazy registration elsewhere — here it's unconditional at construction since the
    // Watcher's (empty) unit list must be queryable (game.neutrals(f) throws on a
    // missing key) from turn 1, even while Asleep and off-board.
    // Yuggoth Phase 3 — Slime Molds (SlimeMoldFaction), same reason: uncontrolled Slime
    // Molds live under SlimeMoldFaction.units and can be Battle participants, which
    // needs game.neutrals(SlimeMoldFaction) resolvable the moment the gate is Abandoned.
    if (board.isYuggothMap) {
        neutrals += TheWatcherFaction -> new Player(TheWatcherFaction)
        neutrals += SlimeMoldFaction -> new Player(SlimeMoldFaction)
    }

    // Dreamlands: the Bhole and the Zoogs (DreamlandsExpansion). They have no Power.
    if (board.isDreamlandsMap)
        $(BholeFaction, ZoogFaction).foreach { f =>
            neutrals += f -> new Player(f)
            neutrals(f).power = 0
        }

    // Yuggoth Phase 2 — The Watcher's persistent state. ALL of it lives here on Game
    // (never on a MapExpansion singleton) so undo/redo/replay stay correct per the
    // project's hard architectural rule. The Watcher's actual board position is tracked
    // via its own UnitFigure.region (reserve = Asleep/off-board; a real Region = Awake);
    // these two fields are the only EXTRA bookkeeping that figure's region can't capture.
    //   watcherAsleep    — true until Awoken; Awake means the figure is on the board.
    //   watcherPosition  — 0-12 Doom-Track position; also the Watcher's current Combat.
    //                       Reset to 12 on every (re)Awaken. Decremented by 1 per actual
    //                       Kill landed on it in Battle (Pains are ignored — I1).
    //   watcherAttackQueue — Factions still owed one forced Attack this Action Phase's
    //                       Watcher sequence (First Player first, then turn order),
    //                       consumed one at a time; cleared when the sequence ends or
    //                       the Watcher is destroyed mid-sequence.
    var watcherAsleep : Boolean = true
    var watcherPosition : Int = 12
    var watcherAttackQueue : $[Faction] = $
    //   watcherAttackedThisVisit — Factions the Watcher has ALREADY attacked in its
    //                       current region-visit (reset on every WatcherMoveAction). Rules:
    //                       each Faction present is attacked exactly ONCE per visit, so a
    //                       survivor of the first Battle must not be re-targeted.
    var watcherAttackedThisVisit : $[Faction] = $
    // BattleEnd routing hook (Battle.scala): when set, a just-finished Battle that the
    // Watcher's forced attack sequence started returns control to THIS action instead of
    // the normal AfterAction(attacker) terminus — exactly the same "battle was forced by
    // something other than the declaring side's own turn" escape hatch already used by
    // csCorruptedRendingActor below. Cleared by Battle.scala the moment it's consumed.
    var watcherForcedBattleThen : |[ForcedAction] = None
    // Oct 2026 bug fixes: track Watcher state for proper decay/wake/battle behavior
    var watcherAwakenedThisDoom : Boolean = false  // Only read by the old end-of-phase Decay
    // Decay is rolled at the START of the Doom Phase. Doom Phases recorded before that rule
    // was corrected rolled it at the end, and must still replay that way.
    var watcherDecayAtEnd : Boolean = false
    // I5: "It never re-rolls the Awaken check on the same Doom Phase it died."
    // The decay roll (which can destroy it) runs at the start of the Doom Phase and the
    // awaken check at the end, so without this latch a decay-kill followed by a
    // 12-Doom crossing re-Awakens it in the very same Doom Phase. Set by
    // WatcherDecayRollAction, consumed by WatcherDoomPhaseCheckAction, cleared at
    // DoomPhaseAction start.
    var watcherEliminatedThisDoom : Boolean = false
    var watcherDoomCrossingPending : Boolean = false  // Detect 12-doom crossing once
    var watcherKillsThisBattle : Int = 0  // Count kills for Harbinger/spellbooks
    var watcherPrevDoomValues : Map[Faction, Int] = Map()  // Track doom at start of Doom Phase

    // Yuggoth Phase 3 — Slime Molds (controlled neutral Monsters). Controlled by whoever
    // holds the Slime Sea Overlook gate. When gate control changes, ALL Slime Molds switch
    // to the new controller. When the gate is Abandoned, they become neutral (controller = None).
    // Each SlimeMoldRef = (id, region, controllerFaction) tuple. State lives on Game so
    // `new Game()` resets it and replay rebuilds it (same undo pattern as Watcher above).
    var slimeMolds : $[SlimeMoldRef] = $

    // Yuggoth Phase 4 — Brain Cylinders (Cultist subtype). Created via Surgery action
    // (convert Cultist → Brain Cylinder). Each BC is a normal UnitFigure with a special
    // .uclass (BrainCylinderCultist), so its position is tracked via .region like any
    // other unit — no extra Game state is needed beyond the figures themselves. This
    // comment is here solely to document that Phase 4's state IS the UnitFigure pool.

    var starting = Map[Faction, Region]()
    var turn = 1
    var round = 1
    var doomPhase = false
    var gatherPowerPhase = false
    var endActionPhasePrompts = false
    def inActionPhase : Boolean = !doomPhase && !gatherPowerPhase && !endActionPhasePrompts
    var factions : $[Faction] = $
    var doomOrder : $[Faction] = $
    var first : Faction = setup.first
    var gates : $[Region] = $
    def allGates = gates ++ factions./~(_.unitGate)./(_.region) ++ tiLordsShadowRegions
    // Every Gate that exists, for spellbook requirements. The Moon is a Gate "for all
    // purposes" (Moon Tile rule) but lives only in BB.gates, never in `gates`, and is
    // off-map. Counting only - this grants no movement/build/removal rights on the Moon.
    def gatesInExistence : $[Region] = allGates.%(_.onMapOrMoon) ++ factions.has(BB).??($(BB.moon))
    var cathedrals : $[Region] = $
    var desecrated : $[Region] = $
    // Colour Out of Space (CS) Chromatic Perversion: gate-regions corrupted into
    // Prismatic Wells. State lives on Game (per undo HARD RULE) so `new Game()`
    // resets it and action/trigger replay rebuilds it — same pattern as fbCraters.
    // The Well keeps its original controller; this list just marks which gates are wells.
    var csPrismaticWellRegions : $[Region] = $

    // Colour Out of Space (CS) Cosmic Landfall (SB3, §3.10.3): the faction card fires this "any time
    // a GOO is awakened for 4 power or more." csKnownGOOCount is a running snapshot of the total
    // Great Old Ones in play across ALL factions seen last action; CSExpansion.afterAction arms the
    // pending flag whenever that count rises (a GOO just entered play — own Tulzscha or an enemy
    // GOO), and the flag is consumed at EndAction to offer CS a free Meteorite. Both live on Game so
    // `new Game()` resets them and replay rebuilds them deterministically (same undo-safety pattern
    // as csPrismaticWellRegions above). (csKnownCathedralCount is the retired v2.24 cathedral-trigger
    // snapshot, kept only so nothing else that references it breaks.)
    var csKnownCathedralCount : Int = 0
    var csKnownGOOCount : Int = 0
    var csCosmicLandfallPending : Boolean = false

    // Corrupted Rending (Tulzscha's GOO ability, §1.8): when CS forces a battle between two OTHER
    // factions, control at the end of that battle must return to CS (for its unlimited actions and
    // end of turn) — NOT to the winning declarant. This transient flag, set as CS launches the
    // forced battle and consumed at the battle terminus (Battle.scala), redirects that return.
    // None in every ordinary battle, so non-CS games and CS's own real battles are unaffected.
    var csCorruptedRendingActor : |[Faction] = None

    // ========================================================================
    // The Invasion (TI) — persistent faction state (guide §2.13 / §3.15).
    // HARD RULE: faction state lives on Game so undo/replay works — `new Game()`
    // resets these and replaying the recorded action log rebuilds them. Every
    // mutation below flows through a recorded Action handler or a deterministic
    // triggers()/afterAction() recompute, never an un-recorded side mutation.
    // All TI-reading engine hooks are guarded by `factions.has(TI)` so a game
    // without The Invasion is provably unaffected.
    // ========================================================================
    // Areas that currently contain a Lord's Shadow (the gate-like object, §1.2).
    // The Shadow persists here until destroyed; TI-default control is reflected by
    // ALSO keeping the region in TI.gates (see tiShadowController + triggers()).
    var tiLordsShadowRegions : $[Region] = $
    // Portent token count per Area (1..3; a 4th converts to a Lord's Shadow + Fiend, §1.7).
    var tiPortents : Map[Region, Int] = Map()
    // Count of Lord's Shadows CREATED via Portend's 4th-Portent conversion. The
    // Setup-placed Shadow does NOT count (creator-confirmed §3.12) — this drives
    // Spellbook Requirements 5 and 6 only.
    var tiLordsShadowCreated : Int = 0
    // Elder Sign values TI has earned Doom from during the current Action Phase —
    // revealed Signs (RevealESAction) plus Signs converted to Doom because the pool
    // was empty (which count 1 each). Baphomet's Combat = 4 + the sum (guide
    // §1.8/§2.12), recomputed live at battle time. The list itself is also what the
    // faction card prints in brackets, e.g. "(2,2)", so it must stay per-Sign.
    // Reset at the start of each Doom Phase and each Action Phase.
    var tiElderSignValuesThisActionPhase : $[Int] = $
    def tiElderSignDoomThisActionPhase : Int = tiElderSignValuesThisActionPhase.sum
    // Number of Doom Phases elapsed. Spellbook Requirement 2 auto-awards at the end
    // of the SECOND Doom Phase (guide §1.9/§3.12).
    var tiDoomPhaseCount : Int = 0
    var tiSecondDoomPhaseOver : Boolean = false
    // Baphomet's Fury (two-sided card, §1.8): flips permanently the first time the
    // Ritual Track Marker hits 7 (one-way historical flag, distinct from the live
    // marker). tiFuryOwner None = TI (default); Transference can move it to an enemy.
    var tiFuryFlipped : Boolean = false
    var tiFuryOwner : |[Faction] = None
    // Transference (§2.12): the enemy that killed one of the Fury owner's units this
    // Action, to whom ownership transfers at end of Action. Overwritten by each later
    // qualifying kill so the LAST one in resolution order wins (the documented tie-break).
    // Reset by new Game() and cleared once resolved in TIExpansion.afterAction().
    var tiFuryTransferTo : |[Faction] = None
    // The opponent Portent-placement setup micro-phase (§2.5/§4.1) has completed —
    // set true once the per-player loop finishes so the base seating loop can proceed
    // to seat Opener of the Way last. Replay-safe (set inside the recorded flow).
    var tiPortentSetupDone : Boolean = false
    // Sacrament of Flesh (§1.8): "Spare 1 Unit for each Cultist that was on your
    // Faction Card during Gather Power" (guide's exact wording) — set from the
    // `captured` value already computed for TI inside the per-faction Power-calc
    // loop, BEFORE the universal release-captured-cultists step that runs later in
    // the same Gather Power (Game.scala's PowerGatherAction) returns every captured
    // Cultist to its owner's pool. A Cultist captured during TI's OWN Action Phase
    // (after this round's Gather Power already ran) correctly does not spare this
    // round's removal under this wording — it spares NEXT round's, once it has
    // actually produced Power for TI at that round's Gather Power.
    var tiSacramentSpared : Int = 0
    // Sacrament of Flesh has already resolved this Doom Phase (guards the re-entrant
    // Force(DoomAction(TI)) that hands control back to the normal doom flow). Reset
    // to false at the start of every Doom Phase.
    var tiSacramentDoneThisDoom : Boolean = false
    // Eclipse (§1.10, one-shot library spellbook): armed by playing the spellbook at
    // any time before a Doom Phase. While armed, all OTHER factions (except Sleeper if
    // it is copying Eternal Servitude) gain no Doom from their Unit-Controlled Gates at
    // the next Doom Phase. Consumed (reset to false) at that Doom Phase after the gate
    // income is awarded; the spellbook itself is separately marked used forever
    // (TI.oncePerGame) so it can never be replayed.
    var tiEclipseArmed : Boolean = false

    // Eternal Servitude (§1.5): true only for the span of a single broke-TI turn, while
    // TI is holding its temporary 2 Power. Set when TI's main menu grants the Power,
    // cleared (and any leftover reclaimed) the instant the turn ends. Reset by new Game()
    // so undo replay re-derives it deterministically. See tiEternalServitudeApplies.
    var tiEternalServitudeGranted : Boolean = false
    // Sleeper (SL) copying TI's Eternal Servitude via Ancient Sorcery gets the same per-turn 2-Power
    // floor. Separate flag (never reuse TI's) so undo-replay re-derives each deterministically.
    var slEternalServitudeGranted : Boolean = false

    // Scavenge (§1.10 / §3.10.1): Areas already resolved (Battle enqueued or Capture taken)
    // during the CURRENT Scavenge Action, so the per-Area follow-up loop offers each Gryllus
    // Area at most once ("not more than one Battle or Capture per Area"). Set only by the
    // recorded leaf actions (TIScavengeBattleAction/TIScavengeCaptureTargetAction), so undo
    // replay re-derives the same set; cleared when the Scavenge Action ends and reset by
    // new Game(). Needed because a queued-but-not-yet-proceeded Scavenge Battle leaves the
    // enemy target present, so "still has a target" alone cannot tell the loop an Area is done.
    var tiScavengeResolvedAreas : $[Region] = $
    // Blood Offering (§1.10 / §3.10.5): Elder Signs TI has accepted an enemy's offer
    // for (creator correction, 2026-10-27) are discarded permanently, not returned to
    // the pool — kept here (rather than on any faction's es/revealed) so they count
    // against the shared 36-token pool forever without being owned by anyone. Reset
    // by new Game() so undo replay re-derives it from the recorded TIBloodOfferingAcceptAction log.
    var tiBloodOfferingDiscardedES : $[ElderSign] = $

    // Per-game DS / TS / TT state (kept off the faction/expansion singletons)
    var azathothTrack : Int = 0
    var azathothDieRoll : Int = 0
    var chaosGateRegions : $[Region] = $
    // Primeval Map: Areas holding a Glacier (permanent), and whether the first Doom Phase
    // has placed the Start Area Glaciers. Both rebuilt by replay.
    var glaciers : $[Region] = $
    var primevalFirstGlaciersDone : Boolean = false
    var dsStartingDecided : Boolean = false
    var shepherdDoneThisGather : Boolean = false       // stops Shepherd of the Crypt firing twice per gather
    var pgrLastFaction : Faction = null                // `last` arg to re-enter PowerGatherAction after Shepherd
    var pureDHRitualsDone : Int = 0
    var pureDHMarkerIndices : $[Int] = $               // ritual marker index of each pure DH ritual
    var graspingDeadRemaining : $[Region] = $()
    var graspingDeadFought : $[Region] = $()
    var graspingDeadActive : Boolean = false
    var ttDarkRitualsFlipped : Boolean = false
    var ttUbboEverAwakened : Boolean = false           // Hell's Banquet stays on once true
    var ttUbboFulminated : Boolean = false
    var ttFulminationPending : Boolean = false         // resolved at PostBattlePhase
    var ttTribePicked : Boolean = false                // ttTribe reads TribeLeng before the pick
    var ritualMarker = 0
    var ritualHistory : $[Faction] = $
    var ritualHistoryCeremony : $[Boolean] = $

    // ── Cross-faction "any/another player performs a Ritual of Annihilation" hook ──
    // A STANDARD RoA (RitualAction) trips the cross-faction spellbook requirements
    // that react to it automatically: DC Pilgrimage via the RitualAction intercept
    // in FactionDC, and TT Sycophancy via the ritualHistory poll in
    // TTExpansion.triggers(). A NON-STANDARD RoA that resolves its doom directly —
    // Tombstalker Hecatomb pure-Death's-Head (no ritualHistory glyph, no RitualAction)
    // and Bubastis Requires Attention (no RitualAction) — bypasses one or both of
    // those channels, so those requirements never fire even though a Ritual of
    // Annihilation genuinely happened. Every such path must call this so the
    // reacting factions are notified exactly as a standard ritual would.
    //   NOTE: Opener Dragon Descending re-dispatches a real RitualAction, so it is
    //   already covered and does NOT call this (calling it would just be idempotent).
    //   `performer` is the faction that performed the RoA.
    def notifyRoAReactors(performer : Faction) : Unit = {
        if (setup.has(DC))
            DC.satisfyIf(PilgrimageReq, "A player performed a Ritual of Annihilation", true)
        if (setup.has(TT) && performer != TT)
            TT.satisfyIf(TTSycophancyTrigger, "Another faction ritualed or reached 15 Doom", true)
        // CRASH/BUG FIX (2026-10-14): dropped the "!DGT.pool.exists(_.uclass == Death)"
        // clause — Death starts in f.reserve (= f.pool) like every unit and nothing ever
        // moves it out, so that clause was always false and PaleRiderReq could never be
        // satisfied. satisfyIf() already no-ops once needs(rq) is false, so the extra
        // check was both redundant and broken. Death's actual pool-gating is now done via
        // UnitClass.canBeSummoned in FactionDGT.scala.
        if (setup.has(DGT) && DGT.needs(PaleRiderReq))
            DGT.satisfyIf(PaleRiderReq, "A player performed a Ritual of Annihilation", true)
        if (setup.has(TRB))
            TRB.satisfyIf(TRBPaleRiderReq, "A player performed a Ritual of Annihilation", true)
    }
    var battle : |[Battle] = None
    var nexed : $[Region] = $
    var battleResumePhase : |[String] = None  // Energy Nexus PB: resume battle at this phase after SL turn
    var queue : $[Battle] = $
    var anyIceAge : Boolean = false
    var lastDaolothRegion : |[Region] = None
    var nextReplayActionHint : |[String] = None
    // client: the next recorded in-turn action after the one being performed (None in live play)
    var replayNext : () => |[Action] = () => None
    // SBR end-of-action checkpoint (see sbrCheckpoint below).
    var sbrTimingV2 : Boolean = false       // set only by performing SBRTimingV2Action (journal marker)
    var sbrLiveTail : Boolean = false       // client: the action being performed is the newest one (live play)
    var sbrNextIsMarker : Boolean = false   // client: the recorded action after this one is SBRTimingV2Action
    var sbrTopRecorded : Boolean = false    // the top-level action being performed is a recorded one
    // SBR stage 2 (v2 timing only):
    var sbrHold : Boolean = false           // mid-action triggers() poll: requirements are not ticked
    // "unit was killed/lost" requirements earned in a battle where SW may still Kidnap the unit:
    // held until the Kidnap step is over, then granted unless that unit was kidnapped.
    var sbrKillPending : $[(Faction, Requirement, String, UnitRef)] = $
    var sbrKidnappedRefs : $[UnitRef] = $   // units kidnapped (kill/pain cancelled) in this battle
    var tulzschaFlameTurn : Int = 1
    var neutralSpellbooks : $[Spellbook] = options.contains(NeutralSpellbooks).$(MaoCeremony, Recriminations, Shriveling, StarsAreRight, UmrAtTawil, Undimensioned)
    // Faceless Blight (FBE) GLOBAL GHAST BAN (§1.6, creator-approved): when FBE is
    // present in a game, Ghasts become unavailable to ALL factions. This is enforced
    // ONCE at setup by dropping GhastCard from the loyalty-card list, so every FBE
    // rule that refers to "Monster" applies uniformly to faction Monsters and
    // controlled Neutral Monsters with no per-ability Ghast guard.
    var loyaltyCards : $[LoyaltyCard] =
        options.of[LoyaltyCardGameOption]./(_.lc).%(lc => !(setup.has(FBE) && lc == GhastCard))

    // Solution for keeping track of use cases for dematerialization, for the AN bot.
    var demCaseMap : Map[Region, Int] = areas.map(r => r -> 0).toMap

    // Tcho-Tcho (TT) state: tribe selection and Ubbo-Sathla Growth counter
    var ttTribe : TTTribe = TribeLeng  // default; overwritten by TTChooseTribeAction
    var ubboGrowth : Int = 0           // Ubbo-Sathla's combat value; starts at 0, grows via Hell's Banquet
    var ttHellsBanquetDone : Boolean = false  // sentinel: prevents Hell's Banquet re-firing when DoomAction re-entered after roll
    var ttTribeChosen : Boolean = false        // sentinel: tribe selection asked once on first DoomAction

    // Bubastis (BB) doom-phase passive sentinels — prevent Ailurophobia / Syzygy from
    // re-firing each time DoomAction(BB) is re-entered (CRIT-7). Reset at end of BB's
    // doom phase via DoomDoneAction(BB).
    var bbAilurophobiaDone : Boolean = false
    var bbSyzygyDone       : Boolean = false

    // Dunwich Horror — Lavinia "Bride of the Old Ones" snapshot. Recomputed at the
    // per-action boundary (AfterAction, beside the oncePerAction reset): true while any
    // in-play Lavinia shares an Area with a Great Old One at the start of the Action.
    // Read at BattleStart (and by the non-battle eliminate guard) to keep her immune to
    // Kills, Pains, and Eliminations for the whole Action.
    var laviniaBrideActive : Boolean = false

    // Dunwich: Wilbur Whateley "Yr and Nhnngr" banks a Gate on his Loyalty Card each time
    // his controller resolves a Ritual of Annihilation; "Open the Way" later spends a banked
    // Gate as a cost-0 action to place a Gate in a gate-less Area.
    var wilburStoredGates : Int = 0
    // Dunwich: Junior Whateley "Growth" banks a token each Doom Phase while he is in play;
    // "Transmogrification" spends the banked tokens on a d6 to trade Junior for any Great Old One.
    var juniorTokens : Int = 0
    // Dunwich: Whateley Clan theft limiting — tracks which cards were stolen this Doom Phase
    var whateleyCardsTheftThisDoom : Set[WhateleyLoyaltyCard] = Set()

    // Player names per faction (absent = default, not shown). See PlayerNames.
    var playerNames : Map[Faction, String] = Map()

    // Factions driven by a bot in this game (set by the UI from Setup.difficulty
    // before StartAction; empty in JVM harnesses). Used by StartAction to give
    // bot factions the "Cling to the gates" Gate Diplomacy command instead of
    // "Display all options": bots should never voluntarily abandon a gate, and
    // a bot that abandons one also loses auto-control of that region forever
    // (Player.abandoned suppresses checkGatesGained), which is what left CC
    // sitting on uncontrolled gates in game "Destiny of Space" (2026-11-19).
    var botFactions : $[Faction] = $

    // Faceless Blight (FBE) state (§1.6 / §2.4 / §3.6) — kept on Game.scala for
    // undo/replay safety (mirrors the DC dcSin pattern), NOT on FBEExpansion.
    //  • fbeCardDice : Faction-Card dice pool, stored as pip values 1-6. The combat
    //    FACE is derived (6=Kill, 4/5=Pain, else Miss). Byagoona's Combat = count of
    //    pips >= 4; Shapestealing compares a pip directly to a Monster Cost.
    //  • fbeFeastDeaths : Feast Upon Death (v16, was Self Consuming) per-Action
    //    death tally — one entry per Area holding a Unit Eliminated this Action by
    //    a means other than Capture (capture exclusion via fbeCaptureInProgress).
    //    Flat trigger: afterAction awards 1 Power per distinct Area in this list
    //    where the collecting faction has a Unit present.
    //  • fbeShapestolen : enemy Monsters temporarily fighting for FBE this Battle only.
    //    Shapestealing is a hard ability (once per Action Phase), but control is
    //    battle-scoped — stolen units revert to original owner at battle-end.
    //  • fbeLastRecruitOrSummon : the (UnitClass, Region, Cost) of FBE's just-resolved
    //    Recruit/Summon, recorded for Dimorphic Gestation's free-repeat offer (v16,
    //    Succor identifier). Self-contained (mirrors the recording half of DC's
    //    dcLastActionForTenebrosum, but the repeat itself does NOT reuse Game.scala's
    //    shared Recruit/Summon handlers — see FBEExpansion for why). Cleared once
    //    offered/consumed/expired so a stale repeat can't be clicked twice.
    var fbeCardDice : $[Int] = $
    var fbeFeastDeaths : $[Region] = $
    var fbeShapestolen : $[UnitRef] = $
    var fbeLastRecruitOrSummon : Option[(UnitClass, Region, Int)] = None
    var dcSatiateCaptureFactions : $[Faction] = $

    // Permeation (PRM) state — spellbook manipulation and Ycgn'àgnnisssz control
    var prmFlippedDownSpellbooks : $[Spellbook] = $
    var prmYcgnaTemporaryController : |[Faction] = None
    var prmMakeAsOneFlips : Int = 0
    // Speak Reality tracking
    var prmSpeakRealityTarget : |[Faction] = None
    var prmSpeakRealityAction : String = ""
    var prmSpeakRealityPower : Int = 0
    var prmSpeakRealityMoveSpent : Int = 0  // Power spent during enforced Move action
    var prmSpeakRealityLogged : Boolean = false  // Log restriction message only once

    // Xyrious Storm (XSS) state — Cloud Of Ashes holding zone (§1.10 SB3).
    // Monsters placed on the Faction Card during elimination; returned to map at Doom.
    var xssFactionCardMonsters : $[UnitRef] = $
    // Katabatic Winds edge-trigger latch (designer v18 SB1). The ability fires
    // WHEN XSS drops to 0 Power during the Action Phase, so it must fire once per
    // 0-crossing — not once per action while XSS sits at 0. Set when the offer is
    // made; cleared as soon as XSS has Power again (and at Gather).
    var xssKatabaticZeroLatched : Boolean = false

    // Fleshmason (FM) state — designer faction dcylxgn1wkqs.
    // fmGateJustCreated: tracks the region where FM just created a Gate so the
    // afterAction hook can auto-place a Screaming Wall there (+1 Power).
    var fmGateJustCreated : Option[Region] = None

    // The Burrowers Beneath (TB) state — per FactionTB.scala §2.4 / undo HARD RULE.
    var tbMantleInPlay : Boolean = false
    var tbMantleAreas : $[Region] = $
    var tbShuddeMellEverAwakened : Boolean = false
    var tbEnsnareTargetedThisPhase : $[Faction] = $
    var tbShriekTargetedThisPhase : $[Faction] = $
    var tbSBR4Gates : $[Region] = $
    var tbAutotomyPendingSegments : Boolean = false
    // One-shot latch (§3.6.3 / §3.12.3): set when the Remove-Gate-Place-Chthonian
    // SBR banks its 2 Power without clearing f.acted, so that Power's one-time
    // shot at reaching Thousand Writhing Maws in the post-Action menu can be
    // told apart from TB's ordinary leftover Power sitting in that same menu.
    // Cleared as soon as that menu is shown once, win or lose.
    var tbChthonianSwapPending : Boolean = false
    // Behemoth edge-trigger latch (§3.4.3). Behemoth places a Segment WHENEVER
    // TB's Power reaches 0, so it must fire once per 0-crossing — not once per
    // action while TB happens to be sitting at 0. Set when a Segment is placed
    // for reaching 0; cleared as soon as TB has Power again (and at Gather).
    var tbBehemothZeroLatched : Boolean = false
    // Set true when Distributed Death cancels a Kill assigned to Byagoona, so
    // Succor's SBR ("Byagoona Dies … do not fulfill if the Kill is prevented") is
    // NOT satisfied (§3.12.5). Reset per battle.
    var fbeByagoonaKillPrevented : Boolean = false
    // Changeling Adherents Gather-Power sentinel — prevents the roll-and-place from
    // re-firing when AfterPowerGatherAction is re-entered. Reset each Gather Power.
    var fbeChangelingDoneThisGather : Boolean = false
    // HB Fix 127: Overlord of Death redesigned as Infernal-Pact-style cost discount.
    // Stores the current discount (number of Monsters eliminated this session).
    // Applied to the NEXT power-spending action, then reset to 0 in afterAction.
    var fbeOverlordDiscount : Int = 0
    // High Priest sacrifice suppress flag — set during Unspeakable Oath HP
    // sacrifices so Feast Upon Death ignores the death (not part of an Action).
    var fbeHPSacrificeInProgress : Boolean = false
    // Capture suppress flag — set around every Capture-flow eliminate() call so
    // Feast Upon Death's "Eliminated by a means OTHER than Capture" exclusion
    // (v16 redesign) can tell a Capture-caused death from any other elimination.
    var fbeCaptureInProgress : Boolean = false
    // Self Consuming action-scope flag: true only while an Action is resolving
    // (between action start and AfterAction). Deaths outside this window (CG,
    // triggers, phase transitions) do not count.
    var fbeActionInProgress : Boolean = false
    // Shapestealing "hard" ability tracking — once used in an Action Phase, cannot
    // be used again until the next Action Phase. Reset at PreMainAction.
    var fbeShapestealingUsedThisActionPhase : Boolean = false

    // Defilers Court (DC) state — per guide G29 (CRIT): Sin pool lives on Game.scala
    // for undo safety (NOT on DCExpansion singleton). HB Fix 96 (2026-06-07):
    // Sin is CAPPED at 2 × the current Ritual Marker POSITION on the doom track
    // per user directive ("yes, cap it to current ritual marker x2") and the
    // long-standing faction-card tooltip text ("max equal to twice the Ritual
    // Marker"). HB Fix 98 (2026-06-08): the cap formula now reads the Ritual
    // Marker POSITION via `ritualTrack(ritualMarker)` — which is the value the
    // user sees on the doom track (5, 6, 7, ... 10, 999). Fix 96 INCORRECTLY
    // used the raw index `ritualMarker`, which starts at 0 (so the cap was
    // showing 0 at game start instead of 10 = 2 × 5). The cap is re-evaluated
    // at every grant site. If a grant would push Sin over the cap, the result
    // is CLAMPED to the cap (the grant is partially absorbed, not discarded).
    // The cap dropping does NOT retroactively shrink existing Sin — preserved
    // per "no faction loses power" spirit. All ADD sites must go through
    // grantDCSin so the clamp is applied consistently.
    var dcSin : Int = 0
    /** Current Ritual Marker POSITION on the doom track (5, 6, 7, ... 10).
     *  Once the marker reaches 999 (Instant Death), the cap collapses to its
     *  last finite ceiling of 20 (= 2 × 10) so an end-game spike doesn't
     *  uncap Sin. */
    def dcRitualMarkerPosition : Int = {
        val v = ritualTrack(ritualMarker)
        if (v == 999) 10 else v
    }
    def dcSinCap : Int = 2 * dcRitualMarkerPosition
    /** Grants n Sin to DC, clamped to dcSinCap. Returns the actual amount
     *  added (may be less than n if cap was hit; never negative). */
    def grantDCSin(n : Int) : Int = {
        if (n <= 0) 0
        else {
            val cap     = dcSinCap
            val headroom = math.max(0, cap - dcSin)
            val granted  = math.min(n, headroom)
            dcSin += granted
            granted
        }
    }
    // Reserved Acolyte tracking — each SB starts with a reserved Acolyte on its
    // requirement slot; on SB acquisition, the Acolyte enters play.
    var dcReservedSpellbookAcolytes : $[Spellbook] = $
    var dcLastFulfilledSBR : |[Requirement] = None
    // Dark Bargain face-down state — flips back face-up at Gather Power.
    var dcDarkBargainFacedown : Boolean = false
    // Tenebrosum afterAction tracking — records the just-resolved Common/SB
    // Action so the post-action repeat prompt can be offered. Cleared on EndAction.
    // dcTenebrosumGuard prevents the repeat itself from triggering another
    // Tenebrosum prompt (NON-RECURSIVE per §1.5.1 RESOLVED).
    // 2026-06-06 Fix 75: triple now stores (action, cost, actionName) so the
    // repeat-button label can show "Repeat <name>" verbatim per user spec.
    var dcLastActionForTenebrosum : Option[(Action, Int, String)] = None
    var dcTenebrosumGuard : Boolean = false
    // Cat from Neptune: The Final Ritual — set when performing a mid-battle ritual so
    // TTSycophancyResumeRitualAction returns to the battle instead of continuing doom phase
    var theFinalRitualInProgress : Boolean = false
    // HB Fix 101 (2026-06-08): one-shot log-prefix flag. When set, the very next
    // appendLog call prefixes the line with "Defilers Court used Tenebrosum to "
    // and then clears the flag. Per user spec: "the game log for tenbrosum needs
    // to always start with 'Defilers Court used Tenebrosum to'". This makes the
    // engine-side action log line unmistakably a Tenebrosum repeat (sin-paid,
    // not power-paid) so no serializer/replay path can mistake it for a normal
    // power-paid action. Paired with the dcTenebrosumGuard-conditioned power
    // skips in each action handler (no power debit on a Tenebrosum repeat).
    var dcTenebrosumPrefixPending : Boolean = false
    var dcTenebrosumPrefixCost : Int = 0
    // HB Fix 109.B (2026-06-11): track which faction is using Tenebrosum for
    // the log prefix (DC vs SL via Ancient Sorcery).
    var dcTenebrosumPrefixFaction : Faction = DC
    // HB Fix 108 (2026-06-10): set true while resolving a Tenebrosum-paid Move
    // repeat. When set, the MoveAction handler charges 1 Sin per unit moved
    // (DC: dcSin, SL: slSin) instead of the prior flat 1-Sin-for-all-units
    // model, and MoveContinueAction stops offering further moves once Sin is
    // exhausted. Cleared in EndAction / PreMainAction alongside the guard.
    var dcTenebrosumMovePerUnit : Boolean = false
    // After Tenebrosum-paid repeat, grant ONE extra main-menu turn (treats DC
    // as not-yet-acted for the next MainAction). Cleared by EndAction(DC).
    var dcTenebrosumExtraTurn : Boolean = false
    // 2026-06-06 Fix 75: per-TURN used flag (NOT per-action). Once Tenebrosum
    // has been used this turn the option is hidden until the next PreMainAction
    // resets it. Tracked per faction (DC + SL via Ancient Sorcery permanent).
    var dcTenebrosumUsedThisTurn : Boolean = false
    var slTenebrosumUsedThisTurn : Boolean = false
    // Dark Bargain round-of-prompts: collected per-enemy D6 picks during the
    // current DarkBargainAction resolution. Cleared at start of each DB cast.
    var dcDarkBargainPicks : $[(Faction, Int)] = $
    // Pilgrimage aggregated Proselytize: track how many DC Acolytes moved and
    // their common source region so a single aggregated proselytize fires at end.
    var dcPilgrimageSrc : Region = null
    var dcPilgrimageMovedAcolytes : Int = 0
    // Catnapping guard: DS Omnipotence pays a flat 1 Power for the WHOLE activation
    // but can move several Avatars off the Moon via separate handlers. Credit BB only
    // once per activation (the Power actually spent). Reset when Omnipotence is paid.
    var dsOmnipotenceMoonCredited : Boolean = false
    // Catnapping guard: DC Pilgrimage pays a flat 1 Power for the whole activation but
    // can move several units off the Moon (all from the Prophet's area). Credit BB once.
    var dcPilgrimageMoonCredited : Boolean = false
    // Pending reserved-Acolyte placements after SB acquisition (queue of SBs).
    var dcPendingAcolytePlacements : $[Spellbook] = $

    // 2026-06-06 Fix 75 (Fix 2): SL Ancient Sorcery DC-bundle. When SL takes
    // the DC bundle via Ancient Sorcery, 2 Serpentmen go to DC's faction card
    // (sentinel region) PERMANENTLY (skip doom-phase return) and SL retains
    // both Tenebrosum + Depravity for the rest of the game (skip the standard
    // _.borrowed = $ clear at end of doom phase). SL gets its own Sin pool.
    var slDCBundleTaken : Boolean = false
    var slSin : Int = 0
    // Spellbooks held by SL via the permanent-bundle path (NOT cleared in
    // the doom-phase borrowed-reset). Used in addition to f.borrowed.
    var slPermanentBorrowed : $[Spellbook] = $

    // Tombstalker (TS) state: Death's Head counter, Cursed Tome stack index, and per-faction tome ownership
    var tsInDeathMarch : Boolean = false
    var deathsHead : Int = 0
    var tsTomesOnCard : Int = 0
    var cursedTomesOwned : Map[Faction, $[(Int, Boolean)]] = Map()

    // Firstborn (FB) state — all stored on Game so undo (which creates a new Game and replays
    // recorded actions) properly resets it. NEVER use FBExpansion singleton vars for state
    // that needs to survive undo, as the singleton persists across `new Game()` instances.
    var fbAuguryKills : Int = 0
    var fbGhatnothoaAwakenings : Int = 0
    var fbCraters : $[Region] = $
    var fbInfernalPactDiscount : Int = 0
    // True only while FB's menu is being built with the discount folded into FB.power
    var fbIPMenuBoost : Boolean = false
    // Elder Thing Mind Control: effective discount is 0 if Ghatanothoa suppressed
    def fbEffectiveIPDiscount : Int =
        if (factions.has(FB) && FB.has(Ghatanothoa) && FB.all(Ghatanothoa).any && ElderThingMindControl.suppresses(FB.goo(Ghatanothoa))(this)) 0
        else fbInfernalPactDiscount
    // Round 8 Bug 75: removed fbInfernalPactPowerAdded — discount is no longer
    // added to self.power on flip. It's a separate pool that only becomes
    // "power" temporarily during cost-bearing action intercepts (transient boost
    // pattern). fbInfernalPactStartPower is still used by Cancel to clamp power
    // back if needed, though with separate pools the clamp is a no-op.
    var fbInfernalPactStartPower : Int = -1
    // Round 8 Bug 40: widened from $[FactionSpellbook] to $[Spellbook] to support
    // IGOO spellbooks (NeutralSpellbook) being flipped facedown via Infernal Pact
    var fbInfernalPactFlipped : $[Spellbook] = $
    // Round 8 Bug 72: snapshots of FB.spellbooks and FB.unfulfilled taken on the
    // first flip of an IP session. Used by IP Cancel handlers to revert any
    // spellbook awarded mid-session (when flipping the 2nd spellbook facedown
    // satisfied FBTwoFacedownSpellbooks). Without these, cancel reverts the
    // flipped spellbooks and refunded power but LEAVES the newly-earned
    // spellbook in place, which breaks "cancel restores pre-IP state".
    var fbInfernalPactSpellbooksBeforeSession : $[Spellbook] = $
    var fbInfernalPactUnfulfilledBeforeSession : $[Requirement] = $
    // Round 9 bug fix: IP can be used both BEFORE and AFTER the main action
    // (the after-main IP is for unlimited actions like FBTheAllSpellbooks
    // battles). When the main action commits, any pre-main flips must become
    // NON-CANCELABLE — cancelling a post-main IP session must NOT undo the
    // pre-main flips. Mechanism: this var is the "floor" discount that can't
    // be refunded by a subsequent Cancel, set when the main action's state
    // mutates (EndAction) and cleared at end of turn.
    var fbInfernalPactCommittedDiscount : Int = 0
    // Library tomes flipped via Infernal Pact. Cleared on commit (EndAction) and end of turn.
    var fbInfernalPactFlippedTomes : $[LibraryTome] = $
    // §19b: per-turn cancel flag to prevent IP cancel→reenter loop
    var fbInfernalPactCancelledThisTurn : Boolean = false

    // DGT (Tribulation) God's Scale face-down state
    var dgtGodsScaleFaceDown : Boolean = false
    // DGT (Tribulation) Rampage offer guard: prevents re-offering after decline/sacrifice
    var dgtRampageOfferedThisGather : Boolean = false
    // DGT Martyr's Cry guard: AfterPowerGatherAction re-runs after Rampage, so pay out once per Gather Power
    var dgtMartyrsCryDoneThisGather : Boolean = false

    // Tribulation v16 (TRB) — unrelated designer faction, also Four-Horsemen themed, but a
    // DIFFERENT design (designer Daganisoraan, fid lklqd2fbdudf) from DGT above. Kept fully
    // separate: its own flip-state set (no "God's X" back-side spellbooks — TRB's two-sided
    // Riders keep the same name on both sides, so a flip is tracked here instead of swapping
    // held Spellbook objects) and its own once-per-gather guards.
    var trbFlipped : Set[Spellbook] = Set()
    // TRB Black Rider sacrifice-to-flip offer guard (mirrors dgtRampageOfferedThisGather)
    var trbBlackRiderOfferedThisGather : Boolean = false
    // TRB Black Rider: running count of enemy Cultists sacrificed, compared against
    // TRBValues.BlackRider_sacrificeToFlip (Simple Update value) before flipping — not
    // reset per-gather, since the flip is once-only for the whole game anyway.
    var trbBlackRiderSacrificedCount : Int = 0
    // Round 9 bug fix: some action handlers (e.g. AN GiveWorstMonster /
    // GiveBestMonster SBRs) place units into other factions' pools/regions
    // as a game-level effect, not as a region-targeting action by the
    // receiving or summoning faction. CG must NOT fire for those. Set this
    // flag true before a qualifying `place()` or `u.region = r` call, false
    // after. The UnitFigure region setter skips the CG append when true.
    var fbSuppressCGForPlacement : Boolean = false
    // Performance: cached flag for CG active check. Updated when spellbooks change.
    // Avoids repeated factions.has(FB) + FB.has(CG) + oncePerGame checks per unit move.
    def fbHasCGActive : Boolean = factions.has(FB) && FB.can(CyclopeanGaze)
    // Yuggoth Surgery: converting a Cultist into a Brain Cylinder calls game.eliminate()
    // to remove the original Cultist figure, but this is a CONVERSION, not a genuine
    // Kill/Capture — it must not trigger Yellow Sign's Passion (which should only fire
    // when a Cultist is actually killed/captured). Set true for the duration of
    // SurgeryPerformAction's elimination loop (MapExpansion.scala); checked by
    // YSExpansion.eliminate (FactionYS.scala) before awarding Passion.
    var yuggothSurgeryConversionInProgress : Boolean = false
    var fbDevilsMarkUsedThisDoom : Boolean = false

    // ── Library at Celaeno state ──
    var silenceTokens : Map[Faction, Int] = Map()
    var tomeHolders : Map[LibraryTome, |[Faction]] = Map(
        TomeBarrier -> None, TomeGuardian -> None, TomeLarvae -> None, TomeYr -> None)
    var tomeOverdue : Map[LibraryTome, Boolean] = Map(
        TomeBarrier -> false, TomeGuardian -> false, TomeLarvae -> false, TomeYr -> false)
    var tomeFaceUp : Map[LibraryTome, Boolean] = Map(
        TomeBarrier -> true, TomeGuardian -> true, TomeLarvae -> true, TomeYr -> true)
    var libraryFirstDoomGatesDone : Boolean = false
    var custodianRegion : |[Region] = None
    var librarianRegion : |[Region] = None
    var barrierPaid : Boolean = false
    var fbWritheUsedUnits : $[UnitRef] = $
    var fbWritheRerolled : Boolean = false
    var fbWritheHadRerolled : Boolean = false  // true if reroll was used before kills/pains started
    // Writhe undo: track (originalUnitRef, originalRegion, originalClass, replacementRef) for reversal
    var fbWritheKillLog : $[FBWritheKillEntry] = $
    // Writhe undo: track pain selections for reversal
    var fbWrithePainLog : $[FBWrithePainEntry] = $ // (unit, fromRegion, toRegion)
    // Writhe undo: save rolls and dice count for "undo all back to dice roll"
    var fbWritheRolls : $[BattleRoll] = $
    var fbWritheNumDice : Int = 0
    // Ghatanothoa IGOO: mummified cultists
    var mummifiedCultists : $[UnitRef] = $
    // Atlach-Nacha: web token regions
    var webTokens : $[Region] = $
    // Moonbeast: spellbook suppression tracking
    var moonbeastOnSpellbook : Map[UnitRef, (Faction, Spellbook)] = Map()
    // Moonbeasts placed THIS doom phase — excluded from auto-return at end of doom
    var moonbeastPlacedThisDoom : Set[UnitRef] = Set()
    // Asteroid Cat: requirement slot blocking (cat sits on unfulfilled requirement, returns when earned)
    var asteroidCatOnSpellbook : Map[UnitRef, (Faction, Requirement)] = Map()
    // Hagarg Ryonis: Subversion target for this Doom Phase (reset each First Player Phase)
    var hagargSubversionTarget : |[Faction] = None

    // Hagarg Ryonis: Laziness — track factions that reached 0 Power during the Action Phase
    // (reset each Action Phase like reachedZeroPowerFirst)
    var hagargReachedZeroPower : $[Faction] = $
    // Gla'aki IGOO: first faction to reach 0 power during action phase (SBR tracking)
    var reachedZeroPowerFirst : |[Faction] = None
    // Azathoth IGOO: glyph position on doom track (= combat value)
    var azathothGlyphPosition : Int = 0
    // Azathoth IGOO: awakening state (enemy choices accumulated + gate region)
    var azathothAwakenChoices : $[Offer] = $
    var azathothAwakenGateRegion : |[Region] = None
    // Messenger of Yig: track which enemies have been asked this Doom Phase
    var messengerOfYigAsked : $[Faction] = $

    // Sphinx Worshippers (SW) state — all kept on Game so undo/replay rebuild it correctly.
    // Hunger track (SW's alternate economy). +1 on Black Sphinx awaken or assigned a pain,
    // +3 on kill/elimination, -1 on Bottomless Pit, +1 on Hunger
    // Discounted Ritual (Starvation). Doom phase forces a sacrifice of cultists and/or doom
    // equal to this value (see swHungerSacrificeDoneThisDoom below / FactionSW DoomAction).
    var swHunger : Int = 0
    // Units kidnapped via SW's "Kidnap" UFA: exempt from battle, move only with Nitokris,
    // cannot be moved by any other means. Kept as a plain list (not Set) to match the
    // existing $[UnitRef] convention used by fbCraters / fbWritheUsedUnits etc.
    // The figures live in SW.units (re-created under SW control, same idiom as MindParasite);
    // the original owner/index are tracked below so they can be handed back if eliminated.
    var swKidnapped : $[UnitRef] = $
    // Monsters converted by SW's "Convert the faithless" spellbook: fight for SW at one less
    // combat, move for free with Pharoah Kephren, returned to their owner's pool during
    // Gather Power (see SWExpansion.returnMummified).
    var swMummified : $[UnitRef] = $
    // Original faction / unit index for every SW-controlled enemy figure (kidnapped OR
    // mummified), so the figure can be returned to its owner's pool unchanged.
    var swControlledOriginalFaction : Map[UnitRef, Faction] = Map()
    var swControlledOriginalIndex : Map[UnitRef, Int] = Map()
    // Index range for SW-controlled figures (SW's own units use small indices).
    var swControlledNextIndex : Int = 10000
    // Kidnap candidate refs captured when Battle.scala offers the post-battle menu (killed
    // monsters are no longer in the battle forces by then, so they must be stored here).
    var swKidnapCandidates : $[UnitRef] = $
    // Dual-power SB6 (Mummies Curse / Life from Death) same-battle mutual exclusion: true for
    // the rest of THIS battle once Life from Death is used in pre-battle. Cleared at battle end.
    var swLifeFromDeathUsedThisBattle : Boolean = false
    // Re-armed each Doom Phase (DoomPhaseAction) — guards the once-per-doom-phase forced
    // Hunger sacrifice, same idiom as tiSacramentDoneThisDoom.
    var swHungerSacrificeDoneThisDoom : Boolean = false
    // Re-armed each Doom Phase — guards the once-per-doom-phase optional Starvation ritual
    // (now an optional doom-menu button rather than a forced post-sacrifice step).
    var swStarvationDoneThisDoom : Boolean = false
    // Tracks whether Queen Nitokris has been killed or eliminated (SBR requirement).
    var swNitokrisEliminated : Boolean = false
    // Mind Parasite: track original faction for each parasitized cultist
    var mindParasiteOriginalFaction : Map[UnitRef, Faction] = Map()
    var mindParasiteCaptureRejected : $[UnitRef] = $
    var mindParasiteNextIndex : Int = 100
    var mindParasiteOriginalIndex : Map[UnitRef, Int] = Map()
    // BB Fix 80 (ported to HB) — track the original UnitClass so an Earth Cat
    // parasitized by Insects from Shaggai restores as an Earth Cat, not an Acolyte.
    var mindParasiteOriginalUClass : Map[UnitRef, UnitClass] = Map()
    // Bug fix Round 6: track last Writhe pain destination for "join" UI hint when paining separately
    var fbWritheLastPainRegion : |[Region] = None
    var fbWritheLastPainedUnit : String = ""
    // Bug fix: Ghatanothoa combat = FB power BEFORE the battle began (not current power, which decreases as battle costs are paid)
    var fbPowerAtBattleStart : Int = 0
    // Bug fix: Cyclopean Gaze must only fire when an action MOVED enemy units into FB ghato/revenant regions,
    // not merely when units happen to be present. Snapshot enemy unit counts at PreMainAction; AfterAction compares.
    var fbCyclopeanGazeSnapshot : Map[(Faction, Region), Int] = Map()
    // Round 8 Bug 54: unified edge-case region list. Replaces the 3 separate vars
    // (fbCyclopeanGazeIceAgeRegion, fbCyclopeanGazeLethargyRegion, fbCyclopeanGazeDreadCurseRegion).
    // Action handlers that perform a "zero-delta" action — one that targets a region
    // without moving units — append the target region here. The AfterAction CG handler
    // reads this list, fires CG for any region that's a gaze region with actor units,
    // and clears the list.
    //
    // Zero-delta actions tracked:
    //   - WW IceAgeAction (FactionWW.scala)
    //   - SL LethargyMainAction (FactionSL.scala)
    //   - OW DreadCurseAction (FactionOW.scala)
    //   - Game.scala BuildGateAction (any faction)
    //   - AN BuildCathedralAction (FactionAN.scala)
    //
    // Pattern for new zero-delta actions: in the action handler, after the state mutation,
    //   if (factions.has(FB)) game.fbCyclopeanGazeActionRegions :+= r
    // Anti-ping-pong: track Ghato's last paid-move origin within this AP
    var fbGhatoLastMoveOrigin : |[Region] = None
    var fbCyclopeanGazeActionRegions : $[Region] = $
    // Two-pass CG: FBExpansion.AfterAction computes sources and stores here;
    // Game.scala.AfterAction fires CG AFTER triggers()/SBRs resolve.
    var fbCyclopeanGazePendingSources : $[FBCyclopeanGazeSource] = $
    var fbCyclopeanGazePendingActor : |[Faction] = None

    // Fix 30: Elder Thing passive-block movement logging.
    // Fire-once guard: (mover ref, suppressed-GOO ref, ability label) triples already logged this tick.
    var elderThingBlockGuard : $[(UnitRef, UnitRef, String)] = $


    def elderThingBlockedAbilities(uc : UnitClass) : $[String] = uc match {
        case Cthulhu        => $("Devour")
        case ShubNiggurath  => $("Avatar")
        case Nyarlathotep   => $("Harbinger")
        case Hastur         => $()
        case KingInYellow   => $("Desecrate")
        case Tsathoggua     => $("Lethargy")
        case RhanTegoth     => $()
        case Ithaqua        => $("Eternal")
        case Ghatanothoa    => $("Cyclopean Gaze")
        case Yig            => $("Snakebite")
        case FatherDagon    => $("Tsunami")
        case MotherHydra    => $("Toad of Berkeley")
        case Glaaki         => $("Shepherd of the Crypt")
        case GhatanotoaIGOO => $("Blot Out the Sun")
        case AzathothIGOO   => $("Nuclear Chaos combat boost")
        case Cthugha        => $("Prime Cause")
        case Tulzscha       => $("Undying Flame")
        case Nyogtha        => $("From Below")
        case AtlachNacha    => $("Place Spinneret")
        case Bokrug         => $("Agony Sting")
        case Daoloth        => $("Mummify")
        case Ygolonac       => $("Velvet Fan")
        case BloatedWoman   => $("Fire Vampires")
        case Byatis         => $("Execration of Mu")
        case Abhoth         => $("Filth spawn")
        case _              => $()
    }

    def logElderThingBlocksForGOO(mover : UnitFigure, goo : UnitFigure, r : Region) {
        val abilities = elderThingBlockedAbilities(goo.uclass)
        abilities.foreach { ability =>
            val key = (mover.ref, goo.ref, ability)
            if (!elderThingBlockGuard.has(key) && ElderThingMindControl.suppresses(goo)) {
                elderThingBlockGuard :+= key
                goo.faction.log(ability.styled("nt"), "blocked by", "Elder Thing".styled("nt"), "in", r)
            }
        }
    }

    def logElderThingMovementBlocks(mover : UnitFigure, to : Region) {
        if (mover.uclass == ElderThing) {
            // ET moved into `to` — log every enemy GOO in `to` that is now suppressed
            factions.but(mover.faction).foreach { f =>
                f.allInPlay.%(u => u.region == to && ElderThingMindControl.suppresses(u) && elderThingBlockedAbilities(u.uclass).any).foreach { goo =>
                    logElderThingBlocksForGOO(mover, goo, to)
                }
            }
        } else if (elderThingBlockedAbilities(mover.uclass).any) {
            // A GOO moved into `to` — log if any enemy ET is in `to`
            factions.but(mover.faction).foreach { f =>
                f.allInPlay.%(u => u.region == to && u.uclass == ElderThing).foreach { et =>
                    if (ElderThingMindControl.suppresses(mover)) {
                        logElderThingBlocksForGOO(et, mover, to)
                    }
                }
            }
        }
    }

    def forNPowerWithTax(r : Region, f : Faction, n : Int) : String = {
        // Firstborn Infernal Pact: show the price after the unspent discount
        val ip = min(f.ipCredit, max(0, n))
        val p = n - ip + f.taxIn(r)
        // HB Fix 109 (2026-06-11): When rendering inside a Tenebrosum repeat
        // (dcTenebrosumGuard), display cost as Sin (styled "dc") instead of Power.
        // Tax is waived under Tenebrosum (payTax returns 0), so show raw n only.
        if (dcTenebrosumGuard && (f == DC || f == SL))
            " for " + n.toString.styled("dc") + " Sin"
        else
            " for " + p.power + (ip > 0).??(" (" + "IP discounted".styled(FB.style) + ")")
    }
    def for1PowerWithTax(r : Region, f : Faction) : String = {
        val p = 1 + f.taxIn(r)
        if (dcTenebrosumGuard && (f == DC || f == SL))
            " for " + 1.toString.styled("dc") + " Sin"
        else if (p != 1) " for " + p.power
        else ""
    }

    def unit(ur : UnitRef) = {
        val matches = ur.faction.units.%(u => u.uclass == ur.uclass && u.index == ur.index)
        if (matches.none) {
            // Unit was permanently removed (e.g. Quachil Uttaus Dust to Dust)
            new UnitFigure(ur.faction, ur.uclass, ur.index, ur.faction.reserve)
        } else if (matches.num > 1) {
            // Duplicate units (shouldn't happen but guard against crash)
            matches.head
        } else matches.only
    }
    def unitOpt(ur : UnitRef) = ur.faction.units.%(u => u.uclass == ur.uclass && u.index == ur.index).single

    def desc(x : Any) : String = x @@ {
        case s : String => s
        case r : Region => r.toString
        case f : Faction => f.full
        case b : Spellbook => b.elem
        case |(n) => desc(n)
        case None => ""
        case u : UnitFigure => if (u.uclass == MindParasiteCultist) u.styledName(game) else u.short
        case ur : UnitRef => val u = unit(ur); if (u.uclass == MindParasiteCultist) u.styledName(game) else u.short
        case ur : UnitRefShort => val u = unit(ur.r); if (u.uclass == MindParasiteCultist) u.styledName(game) else u.short
        case ur : UnitRefFull =>
            val u = unit(ur.r)
            if (u.uclass == MindParasiteCultist) u.styledName(game) else u.full
        case x => x.toString
    }

    val undoubled = $(CthulhuWarsSolo.DottedLine, CthulhuWarsSolo.DoubleLine)
    var mlog : $[String] = $
    var last : |[String] = None
    var pendingLine : |[String] = None

    def appendLog(args : $[Any]) {
        if (logging) {
            val raw = args./(desc).mkString(" ")
            // HB Fix 101 (2026-06-08): one-shot Tenebrosum prefix. Per user spec
            // "HB DC- the game log for tenbrosum needs to always start with
            // 'Defilers Court used Tenebrosum to'. Right now, because the game
            // log just shows the action, the game engine (serializer? Something
            // like that) is seeing it as a normal action, deducting power, and
            // even running DC into negative power situations." This prefix tags
            // the resolved action's log line so the engine/replay path cannot
            // confuse the Tenebrosum repeat with a normal power-paid action.
            // Power is NOT deducted on a Tenebrosum repeat — the dcTenebrosumGuard
            // branches in each action handler skip self.power -= cost; Sin
            // (already debited in DCTenebrosumRepeatAction) is the only cost.
            val line =
                if (dcTenebrosumPrefixPending) {
                    dcTenebrosumPrefixPending = false
                    val sinTag = if (dcTenebrosumPrefixCost > 0)
                        " (" + dcTenebrosumPrefixCost + " Sin)"
                    else
                        " (free repeat)"
                    // HB Fix 109.B (2026-06-11): strip the leading faction name
                    // from raw to avoid "DC used Tenebrosum to DC built a gate..."
                    // FactionEx.log prepends f (→ f.full) as the first arg; strip
                    // that prefix so the final line reads e.g. "Defilers Court used
                    // Tenebrosum to build a gate in Africa (3 Sin)".
                    val tenFaction = dcTenebrosumPrefixFaction
                    val factionPrefix = tenFaction.full + " "
                    val stripped = if (raw.startsWith(factionPrefix)) raw.stripPrefix(factionPrefix) else raw
                    // HB Fix 120 (2026-06-19): grammar — "used Tenebrosum to move"
                    // not "to moved". Convert leading past-tense verb to infinitive.
                    val corrected = stripped
                        .replaceFirst("^moved ", "move ")
                        .replaceFirst("^built ", "build ")
                        .replaceFirst("^summoned ", "summon ")
                        .replaceFirst("^recruited ", "recruit ")
                        .replaceFirst("^awakened ", "awaken ")
                        .replaceFirst("^captured ", "capture ")
                    tenFaction.full + " used Tenebrosum to " + corrected + sinTag
                } else raw

            if (undoubled.has(line).not && pendingLine.any)
                mlog = pendingLine.get +: mlog

            pendingLine = None

            if (last.has(line).not || undoubled.has(line).not)
                mlog = line +: mlog

            last = |(line)
        }
    }

    def ritualCost = min(10, ritualTrack(ritualMarker))

    // A built Gate is held if a faction has it. Exception: TI's unit-less default hold on a
    // Lord's Shadow (the entry triggers() keeps in TI.gates) is the Shadow, not the built
    // Gate sharing its Area, so it must not hide that Gate from other factions.
    def builtGateHeld(r : Region) : Boolean = factions.exists(f => f.gates.has(r) &&
        (f == TI && tiLordsShadowRegions.has(r) && f.at(r).%(_.onGate).none).not)

    // Primeval: a Lord's Shadow under a Glacier is Abandoned too (owner ruling 2026-12-28).
    // An Area holding both a Gate and a Shadow is listed twice, once for each.
    // Dreamlands: so is a Lord's Shadow in an Area with Zoogs.
    def abandonedGates = gates.%(g => builtGateHeld(g).not) ++ tiLordsShadowRegions.%(shadowUnheld)

    def eliminate(u : UnitFigure) {
        // Dunwich Lavinia "Bride of the Old Ones": while protected (shared an Area with a
        // GOO at the start of the Action), she cannot be Eliminated. Battles already exempt
        // her at BattleStart; this guards the rare non-battle elimination path.
        if (u.uclass == LaviniaWhateley && laviniaBrideActive)
            return

        val f = u.faction

        u.add(Eliminated)

        if (u.uclass == QueenNitokris && u.faction == SW)
            swNitokrisEliminated = true

        expansions.foreach(_.eliminate(u))

        if (u.tag(Eliminated)) {
            // Sphinx Worshippers: a Kidnapped or Converted enemy figure eliminated while under
            // SW control goes back to its ORIGINAL owner's pool (not SW's).
            if (u.faction == SW && swControlledOriginalFaction.contains(u.ref)) {
                SWExpansion.releaseControlled(u)(this)
                return
            }

            // Mind Parasite: unparasitize on elimination — return to original faction's reserve
            // BB Fix 80 (ported to HB) — restore using the tracked original UnitClass so an
            // Earth Cat parasitized by Insects from Shaggai returns to BB's pool as an Earth Cat.
            if (u.uclass == MindParasiteCultist) {
                MindParasite.returnToPool(u)(this)
                return
            }

            // Penguin transfer: if a transferred penguin is eliminated in battle, return to original owner's pool
            if (u.uclass == AlbinoPenguins && battle.any && battle.get.penguinOriginalOwner.get(u.ref).exists(_ != u.faction)) {
                val originalOwner = battle.get.penguinOriginalOwner(u.ref)
                u.faction.units :-= u
                val returned = new UnitFigure(originalOwner, AlbinoPenguins, u.index, originalOwner.reserve)
                originalOwner.units :+= returned
                battle.get.penguinOriginalOwner -= u.ref
                return
            }

            u.region = u.faction.reserve
            u.onGate = false
            u.state = $
            u.health = Alive

            if (u.uclass == HighPriest && f.all(HighPriest).none) {
                f.plans = f.plans.notOf[UnspeakableOathPlan]
                // !! // f.commands = f.commands.notOf[UnspeakableOathPlan]

                f.plans = f.plans.notOf[HighPriestGatesPlan]
                // !! // f.commands = f.commands.notOf[HighPriestGatesPlan]
            }
        }
    }

    // Shared capture epilogue (Yith Possession logging, Capture Cultist satisfaction,
    // Faceless Blight Cyclopean Gaze tracking, Nyogtha chained-capture re-entry). Factored
    // out so the Brain Cylinder Convert/Sacrifice branches (which fork before this point)
    // and the normal/Mind-Parasite capture branches all finish the same way.
    def afterCapture(f : Faction, r : Region, yithPresent : Boolean, overrideUsed : Boolean, effect : |[Spellbook]) : Continue = {
        if (yithPresent) {
            if (overrideUsed)
                f.log("Possession".styled("nt") + ":", GreatRaceOfYith.styled(f), "captured in", r, "(overrode normal capture restrictions)")
            else
                f.log("Possession".styled("nt") + ":", GreatRaceOfYith.styled(f), "captured in", r)
        }

        f.satisfy(CaptureCultist, "Capture Cultist")

        if (factions.has(FB))
            fbCyclopeanGazeActionRegions :+= r

        if (effect.has(FromBelow).not)
            f.all(Nyogtha)./(_.region).diff($(r)).foreach { x =>
                return Force(CaptureMainAction(f, $(x), |(FromBelow)))
            }

        EndAction(f)
    }

    def compareUnitsActive(a : UnitFigure, b : UnitFigure) : Boolean = {
        if (a.uclass.priority != b.uclass.priority)
            a.uclass.priority > b.uclass.priority
        else
        if (a.onGate != b.onGate)
            a.onGate < b.onGate
        else
            areas.indexOf(a.region) < areas.indexOf(b.region)
    }

    def compareUnitsPassive(a : UnitFigure, b : UnitFigure) : Boolean = {
        if (a.uclass.priority != b.uclass.priority)
            a.uclass.priority < b.uclass.priority
        else
        if (a.onGate != b.onGate)
            a.onGate < b.onGate
        else
            areas.indexOf(a.region) < areas.indexOf(b.region)
    }

    def regionStatus(r : Region) : $[String] = {
        val gate = gates.contains(r)
        val cathedral = cathedrals.contains(r)
        val ds = desecrated.contains(r)
        val controler = factions.%(f => f.gates.contains(r)).single
        // Gate Keeper label (The Invasion's Fiend, granted gate control by Entropy
        // Siphon, is a Monster, not a Cultist/DarkYoung) -- use the same canControlGate
        // check the engine itself uses to decide gate control, so any legitimate
        // controlling unit is named instead of falling back to the generic "[[[ GATE ]]]"
        // placeholder (owner-reported 2026-10-31: a Fiend-controlled gate looked
        // uncontrolled on screen).
        val keeper = controler./~(f => f.at(r).%(_.health == Alive).%(_.canControlGate).starting)
        val others = factions.%(f => !f.gates.contains(r)).%(_.at(r).num > 0).sortBy(f => f.strength(f.at(r), f))
        if (gate || !others.none || ds) {
            $("" + r + ":" + gate.??(" " + keeper./(u => ("[[[".styled(u.faction.style) + " " + u + " " + "]]]".styled(u.faction.style))).|("[[[ GATE ]]]".styled("power"))) + ds.??(" " + ")|(".styled(YS))) ++
            controler./(f => "    " + f.at(r).diff(keeper.$)./(u => u.short).mkString(", ")).$ ++
            others.sortBy(_.units.%(_.region == r).num)./ { f =>  "    " + f.at(r)./(u => u.short).mkString(", ") } ++ $("&nbsp;")
        }
        else
            $
    }

    def direction(from : Region, to : Region) = {
        // BB Moon Undo Fix: the Moon is off-map and has no gate XY coordinates.
        // Any caller that reaches direction() with from=Moon or to=Moon (e.g.
        // a stale arrow-overlay calculation during undo replay) would have
        // thrown "Unknown region". Return 0 as a safe default — Moon moves
        // are rendered without direction arrows by callers anyway.
        if (from.is[MoonHold] || to.is[MoonHold] || from.is[MantleHold] || to.is[MantleHold]) 0
        else {
            val (ax, ay) = board.gateXYO(from)
            val (bx, by) = board.gateXYO(to)

            val shift = board.width * 13 / 11

            val (cx, cy) = ($(bx - shift, bx, bx + shift).minBy(x => (ax - x).abs), by)

            (((180 - math.atan2(cx - ax, 2*(cy - ay)) / math.Pi * 180) / 15).round * 15).toInt % 360
        }
    }

    def showROAT() {
        def vv(v : Int) = (v == 999).?("Instant Death").|(v)
        log("Ritual of Annihilation".styled("doom"), "track", ritualTrack.zipWithIndex./{ case (v, n) => (n == ritualMarker).?(("[" + vv(v) + "]").styled("str")).|("[".styled("xxxhighlight") + vv(v) + "]".styled("xxxhighlight")) }.mkString("-".styled("highlight")))
    }

    // The Invasion (TI) Lord's Shadow control (guide §1.2 / §2.2). A Shadow is
    // Controlled by TI by DEFAULT with no Controlling Unit, UNLESS a Controlled
    // Gate shares its Area — then that Gate's controller Controls the Shadow "as an
    // additional Gate." Yog-Sothoth counts as that Gate only if he is the only
    // non-Shadow Gate present. Returns the controlling faction, or None if r has no
    // Shadow / TI is not in the game. `gates.has(r)` marks a real BUILT gate (Shadows
    // are never added to game.gates), so it never self-references TI's default control.
    def tiShadowController(r : Region) : |[Faction] =
        if (!factions.has(TI) || !tiLordsShadowRegions.has(r) || shadowUnheld(r)) None
        else {
            val builtGate = if (gates.has(r)) factions.find(e => e.at(r).%(_.onGate).any) else None
            val yog       = factions.find(e => e.unitGate.exists(_.region == r))
            builtGate.orElse(yog).orElse(Some(TI))
        }

    // Income the Lord's Shadow grants a faction AS AN ADDITIONAL GATE — i.e. only
    // in the "a Controlled Gate shares the Shadow's Area" case (§1.2 rule 3). The
    // default-TI-control case is NOT counted here; that Shadow lives in TI.gates and
    // is already counted by the normal f.gates.num income path. Guarded so non-TI
    // games get 0. Used additively in both the Doom-Phase and Gather-Power calcs.
    // [2026-11-01] The "shares the Area" check used to be gates.has(r) alone, which
    // only recognizes a real BUILT gate. tiShadowController(r) can also hand the
    // Shadow to a faction via a unit-Gate (Yog-Sothoth, matched through unitGate —
    // never added to the global `gates` set), so that takeover case fell through
    // this filter entirely: triggers() correctly dropped the region from TI.gates
    // the moment Yog-Sothoth moved in, but this method never picked it up for the
    // new controller, so the Shadow's 2 Power simply vanished instead of
    // transferring. Recognize a unit-Gate sharing the Area too, matching exactly
    // what tiShadowController(r) itself already checks (owner-reported 2026-11-01,
    // The Invasion short 2 Power in "Dread versus Time" after Opener of the Way's
    // Yog-Sothoth moved into The Invasion's starting Lord's Shadow Area).
    // The Invasion (TI): may f Awaken an Independent Great Old One that adds `added` to its
    // total Great Old Ones (0 when it replaces one)? True for every other Faction.
    def tiRoomForGOO(f : Faction, added : Int) : Boolean =
        f != TI || TI.allInPlay.goos.num + added <= tiLordsShadowRegions.count(r => tiShadowController(r) == Some(TI))

    def tiShadowAdditionalGates(f : Faction) : Int = tiShadowAdditionalRegions(f).num

    def tiShadowAdditionalRegions(f : Faction) : $[Region] =
        if (!factions.has(TI)) $
        else tiLordsShadowRegions.%(r =>
            (gates.has(r) || factions.exists(e => e.unitGate.exists(_.region == r))) &&
            tiShadowController(r) == Some(f))

    // The Invasion (TI): every effect that destroys a Gate calls this BEFORE it clears onGate
    // or strips game.gates, or the controller check sees no Gate. Destroys the Lord's Shadow in
    // the Area; The Invasion gains 2 Elder Signs only for a Shadow it Controlled (designer
    // ruling r_uVoI4-jn, all gate-destroyers). Portents are not Gates and stay (owner ruling
    // 2026-12-30); an Eradicated Area pays for them in ShaggaiExpansion.
    def tiGateDestroyed(r : Region, byLabel : String) : Unit = {
        if (factions.has(TI)) {
            if (tiLordsShadowRegions.has(r)) {
                val controller = tiShadowController(r)
                tiLordsShadowRegions :-= r
                // Only an Invasion-Controlled Shadow pays, and nobody Controls one under a Glacier
                if (glaciated(r))
                    TI.log("lost a", "Lord's Shadow".styled(TI), "in", r, "to", byLabel, "— it was under a", "Glacier".styled("lb"), "so no", "Elder Signs".styled("es"), "gained")
                else
                if (shadowUnheld(r))
                    TI.log("lost a", "Lord's Shadow".styled(TI), "in", r, "to", byLabel, "— nobody Controlled it among the", "Zoogs".styled("nt") + ",", "so no", "Elder Signs".styled("es"), "gained")
                else
                if (controller.exists(_ != TI)) {
                    TI.log("lost a", "Lord's Shadow".styled(TI), "in", r, "to", byLabel, "— it was Controlled by", controller.get, "so no", "Elder Signs".styled("es"), "gained")
                }
                else {
                    TI.takeES(2)
                    TI.log("lost a", "Lord's Shadow".styled(TI), "in", r, "to", byLabel, "— gained", 2.es)
                }
            }
        }
    }

    // The Invasion (TI) — Baphomet's Fury (§1.8/§2.12). The two-sided card is inactive
    // until the Ritual Track Marker's VALUE first reaches 7, then flips to active and
    // stays active permanently (a one-way historical flag — the live marker can later
    // drop below 7 without reverting it). Called right after every ritualMarker advance.
    // Guarded → never fires in a game without TI.
    def tiCheckFuryFlip() : Unit = {
        if (factions.has(TI) && !tiFuryFlipped && ritualTrack(ritualMarker) >= 7) {
            tiFuryFlipped = true
            log(BaphometsFury.styled(TI) + " is now active (Ritual Track reached 7)")
        }
    }

    // The Invasion (TI) — Unquenchable Thirst (§1.8/§3.4.2): TI pays 1 Doom instead of
    // 1 Power to Attack or Capture in Baphomet's current Area. Mandatory, cannot be
    // disabled. Baphomet's Area is evaluated FRESH at every payment (he can move), so
    // this is a live check, never cached. Guarded → only ever true for TI.
    def tiUnquenchable(self : Faction, r : Region) : Boolean =
        factions.has(TI) && self == TI && TI.onMap(Baphomet).not(Zeroed).exists(_.region == r)

    // Affordability of the 1-cost Attack/Capture with Unquenchable Thirst folded in: in
    // Baphomet's Area the 1 is paid in Doom (so needs Doom, not Power), but the region's
    // ice tax is still paid in Power. Everywhere else this is the normal affords(1).
    def tiAffordsUnit1(self : Faction, r : Region) : Boolean =
        if (tiUnquenchable(self, r)) self.doom >= 1 && self.power >= self.taxIn(r)
        else self.affords(1)(r)

    // The Invasion (TI) — Eternal Servitude (§1.5/§3.6): while TI has 0 Power, Baphomet
    // is in play, and at least one other faction is still active (still holds Power AND
    // is not Hibernating — a Hibernating faction, e.g. Windwalker, is not "Active" per
    // §1.5 even while it still holds Power), TI must keep taking its turns "as if holding
    // 2 Power." Modeled as: (a) this predicate keeps TI's action-phase active flag set at
    // 0 Power, so TI still gets its turn, and (b) TIEternalServitudeGrantAction (folded
    // into TI's main menu) hands TI a REAL 2 Power for that one turn, reclaimed to 0 the
    // instant the turn ends (tiReclaimEternalServitude). Because the 2 Power never
    // survives the turn, it cannot leak into Gather Power or the Doom Phase — where a
    // Ritual of Annihilation is gated on real Power and therefore stays unaffordable,
    // satisfying "cannot perform Rituals of Annihilation."
    // Guarded → only ever true for TI. Checks power>0 && hibernating.not directly (the
    // same formula that defines every non-TI faction's own .active flag) rather than
    // reading .active itself, since all factions' .active flags are recomputed in one
    // foreach pass each round and TI's slot in that pass is not guaranteed to run after
    // every other faction's.
    def tiEternalServitudeApplies(self : Faction) : Boolean =
        factions.has(TI) && self == TI && self.power == 0 && self.hibernating.not &&
        TI.allInPlay.%(_.uclass == Baphomet).not(Zeroed).any &&
        factions.but(TI).exists(e => e.power > 0 && e.hibernating.not)

    // Sleeper (SL) copying Eternal Servitude via Ancient Sorcery — SL.has(EternalServitude), the same
    // test the Eclipse carve-out (Game.scala ~L4951) uses — gets the identical 0-Power participation:
    // TI's Baphomet in play and another faction still active. Borrowed ES ends with the Action Phase
    // (the Serpentman returns), so SL.has(EternalServitude) goes false and this stops applying on its
    // own. Separate from the TI predicate; only ever true for SL.
    def slEternalServitudeApplies(self : Faction) : Boolean =
        factions.has(TI) && self == SL && SL.has(EternalServitude) && self.power == 0 && self.hibernating.not &&
        TI.allInPlay.%(_.uclass == Baphomet).not(Zeroed).any &&
        factions.but(SL).exists(e => e.power > 0 && e.hibernating.not)

    // Drop any leftover Eternal-Servitude Power the instant TI's turn ends (§1.5). The
    // grant is a per-turn floor, never real income, so nothing carries forward.
    def tiReclaimEternalServitude(self : Faction) : Unit = {
        if (self == TI && tiEternalServitudeGranted) {
            tiEternalServitudeGranted = false
            if (TI.power > 0) TI.power = 0
        }
        if (self == SL && slEternalServitudeGranted) {
            slEternalServitudeGranted = false
            if (SL.power > 0) SL.power = 0
        }
    }

    // Baphomet's Fury (§1.8/§2.12) — Torment and Transference are live only once the
    // card has flipped (tiFuryFlipped, one-way from Ritual Track hitting 7). Ownership
    // starts with TI and can move to an enemy via Transference; tiFuryOwnerF resolves the
    // current owner (None = TI). Both effects read the CURRENT owner, so a transferred
    // card curses/aids whoever now holds it. Guarded → both inert in any game without TI.
    def tiFuryActive : Boolean = factions.has(TI) && tiFuryFlipped
    def tiFuryOwnerF : Faction = tiFuryOwner.getOrElse(TI)

    // Baphomet's Fury for every Kill or Elimination by an enemy outside the dice Kills of a
    // Battle (those are in Battle.scala). Give it all the Units `killer` would remove at once;
    // it returns the ones that still go. Torment: the holder's victims stay if their owner can
    // pay the total. Transference: an enemy removing the holder's Unit takes the card at the
    // end of the Action. Never call it for a Capture or for a Faction's own sacrifice.
    def tiFuryFilter(killer : Faction, victims : $[UnitFigure]) : $[UnitFigure] =
        if (tiFuryActive.not || killer.real.not)
            victims
        else
            victims./(_.faction).distinct./~ { e =>
                val l = victims.%(_.faction == e)

                if (e == killer || e.real.not)
                    l
                else
                if (killer == tiFuryOwnerF) {
                    val loss = l./(u => (u.uclass.cost + 1) / 2).sum
                    if (e.power >= loss) {
                        e.power -= loss
                        l.foreach(_.health = Alive)
                        log(BaphometsFury.styled(killer) + " Torment:", e.full, "loses", loss.power, "instead of losing", l.mkString(", "))
                        $
                    }
                    else
                        l
                }
                else {
                    if (e == tiFuryOwnerF)
                        tiFuryTransferTo = |(killer)
                    l
                }
            }

    def checkGatesLost() {
        // Primeval safety net: nobody holds a Gate under a Glacier.
        if (board.isPrimevalMap)
            glaciers.foreach(stripGlaciatedGate)

        // Dreamlands safety net: nobody holds a Gate in an Area with Zoogs.
        if (board.isDreamlandsMap)
            DreamlandsExpansion.stripZoogGates()

        // Chaos Gates can only be occupied by an Acolyte (bug r_oPzIP-n3): a Brain Cylinder
        // or High Priest standing on one steps off. An Acolyte in the Area takes over the
        // Gate silently; if there is none, the loop below drops control as usual.
        chaosGateRegions.distinct.foreach { r =>
            factions.foreach { f =>
                val bad = f.at(r).%(u => u.onGate && (u.uclass == BrainCylinderCultist || u.uclass == HighPriest))
                if (bad.any) {
                    bad.foreach(_.onGate = false)
                    if (f.gates.has(r) && f.at(r).%(_.onGate).none)
                        f.at(r).%(_.canControlGate).sortBy(u => (u.uclass == Acolyte).?(0).|(1)).starting.foreach(_.onGate = true)
                }
            }
        }

        factions.foreach { f =>
            f.gates.foreach { r =>
                // Bubastis Moon Gate: control cannot be seized/lost per the Moon Tile rule
                // (source/bubastis.txt line 108) + FAQ #19 ("Bubastis' Moon Gate is inherent
                // and always present"). Skip the abandon-on-no-onGate-unit check for BB.moon.
                // TB Mantle Gate: normal gate — can be lost if no onGate unit is present.
                // TB SBR4 Gate: follows normal gate-control rules. It is only controlled
                // while TB has a gate-controlling Cultist (Cadavolyte) on it. Once that
                // controller is captured/killed/moved and only Tentacles remain (which
                // cannot control Gates), the Gate becomes uncontrolled — same as any other
                // faction. (The previous SBR4 exemption wrongly kept such Gates controlled,
                // over-counting TB's Gather Power; owner-reported 2026-08-04.)
                val bbMoonExempt = f == BB && r == BB.moon
                // The Invasion (TI) Lord's Shadow: TI-default-controlled Shadows have
                // NO Controlling Unit by design (§1.2), so the normal "no onGate unit →
                // abandon the gate" rule must not drop them. triggers() removes r from
                // TI.gates itself if a Controlled Gate in the Area takes the Shadow over,
                // so any Shadow region still in TI.gates here is legitimately TI-default-
                // controlled and must survive. Exempt only TI, only Shadow regions.
                val tiShadowExempt = f == TI && tiLordsShadowRegions.has(r)
                if (!bbMoonExempt && !tiShadowExempt && f.at(r).%(_.onGate).none) {
                    f.gates :-= r
                    f.log("lost control of the gate in", r)
                }
            }
        }
    }

    // ── PRIMEVAL: GLACIERS ──
    def glaciersOn : Boolean = board.isPrimevalMap && options.has(PrimevalNoGlaciers).not
    def glaciated(r : Region) : Boolean = board.isPrimevalMap && glaciers.has(r)

    // ── DREAMLANDS: ZOOGS ──
    def zoogsIn(r : Region) : Boolean = board.isDreamlandsMap && ZoogFaction.at(r).any

    // Nobody can Control the built Gate (or the Lord's Shadow) here. Yog-Sothoth still Controls himself.
    def gateUnheld(r : Region) : Boolean = glaciated(r) || zoogsIn(r)
    // Said beside the Area in Build Gate: a new Gate here would not be Controlled.
    def newGateNote(r : Region) : String =
        if (glaciated(r)) " (under a " + "Glacier".styled("lb") + ", no Control)"
        else
        if (zoogsIn(r)) " (" + "Zoogs".styled("nt") + ", no Control)"
        else
        if (board.isDreamlandsMap && BholeFaction.at(r).any) " (the " + "Bhole".styled("nt") + " is here)"
        else ""

    def shadowUnheld(r : Region) : Boolean = glaciated(r) || (zoogsIn(r) && DreamlandsExpansion.zoogsCoverShadows)

    // A Gate under a Glacier stays on the map (so it counts as Abandoned at Gather Power)
    // but nobody Controls it. A Chaos Gate is first exchanged for a normal Gate. Yog-Sothoth
    // (unitGate) is never covered. A Lord's Shadow is covered just like a Gate.
    def stripGlaciatedGate(r : Region) {
        if (glaciated(r) && (gates.has(r) || tiLordsShadowRegions.has(r))) {
            if (chaosGateRegions.has(r)) {
                chaosGateRegions = chaosGateRegions.%(c => c != r)
                log("The", "Chaos Gate".styled(DS), "in", r, "was exchanged for a normal Gate")
            }
            factions.foreach { f =>
                val shadowOnly = f == TI && tiLordsShadowRegions.has(r) && f.at(r).%(_.onGate).none
                if (f.gates.has(r)) {
                    f.gates :-= r
                    f.log("lost control of the", shadowOnly.?("Lord's Shadow".styled(TI)).|("gate"), "in", r, "to the", "Glacier".styled("lb"))
                }
                f.at(r).%(u => u.onGate && u.uclass != YogSothoth).foreach(_.onGate = false)
            }
        }
    }

    // Call right after any Gate is created in, or moved into, an Area.
    def coverGate(r : Region) {
        if (glaciated(r) && (gates.has(r) || tiLordsShadowRegions.has(r))) {
            val what = $(gates.has(r).?("the Gate"), tiLordsShadowRegions.has(r).?("the " + "Lord's Shadow".styled(TI))).flatten.mkString(" and ")
            log("The", "Glacier".styled("lb"), "covers", what, "in", r)
            stripGlaciatedGate(r)
        }
    }

    def gateControlBlockers(r : Region) : $[String] = {
        val library : $[String] = if (board.isLibraryMap) {
            $(librarianRegion.has(r).?("The Librarian"), custodianRegion.has(r).?("The Custodian")).flatten
        } else $()

        val sp : $[String] = factions.exists(f2 => f2.allInPlay.%(_.uclass == ShadowPharaoh).exists(_.region == r)).?($("The Shadow Pharaoh")).|($())

        val ice : $[String] = if (glaciated(r)) $("The Glacier") else $()

        val zoogs : $[String] = if (zoogsIn(r)) $("The Zoogs") else $()

        library ++ sp ++ ice ++ zoogs
    }

    def triggers() {
        expansions.foreach(_.triggers())
    }

    // ── SBR END-OF-ACTION CHECKPOINT ──
    // Owner's rule: a spellbook requirement is met if it is true AT THE END of a player's
    // action (any Action-phase action incl. unlimited ones, any Doom-phase action, and the
    // Gather Power and First Player / play-order steps). The checkpoint fires when control
    // reaches one of these "next top-level decision" points and runs triggers() (state
    // requirements) followed by the spellbook / Elder Sign hand-out (CheckSpellbooksAction).
    //   PreMainAction(f)            next Action-phase turn
    //   MainAction(f)               Action-phase menu (also after unlimited actions that
    //                               Force(MainAction(..)) directly, bypassing AfterAction)
    //   DoomAction(f)               every Doom-phase player menu (incl. re-entry after a
    //                               ritual / reveal / other Doom action, and between turns)
    //   ActionPhaseAction           after the last Doom-phase turn
    //   BeforeFirstPlayerAction(_)  end of the Gather Power step (after raise-to-half and
    //                               Mao Ceremony; not earlier, because a spellbook award
    //                               clears ignorePerInstant and would re-offer Mao Ceremony)
    //   HagargSubversionPhaseAction end of the First Player / play-order step
    // RULE VERSION: the checkpoint is only active once the game has performed the recorded
    // marker SBRTimingV2Action. Without it the engine behaves exactly as before, so recorded
    // games replay unchanged. The marker is emitted (as the continuation Then(marker(point)))
    // the first time a checkpoint is reached in LIVE play, or when replaying the journal
    // position where it was recorded; performing it switches the mode on and continues to
    // the checkpoint, now in v2.
    def sbrCheckpointPoint(action : Action) : Boolean = action match {
        case PreMainAction(_) | MainAction(_) | DoomAction(_) => true
        // ActionPhaseAction ends the game when doom >= 30 / the ritual track is exhausted:
        // that is not a decision point, and a finished game must still show its result
        // without anyone writing a marker into its journal.
        case ActionPhaseAction => (factions.%(_.doom >= 30).any || ritualTrack(ritualMarker) == 999).not
        case HagargSubversionPhaseAction => true
        case BeforeFirstPlayerAction(_) => true
        case _ => false
    }

    // Firstborn Infernal Pact: flips made for a discount are mid-action until the action
    // that spends them ends (EndAction / EndTurnAction / DoomDoneAction commit or clear
    // them). Returning to MainAction / DoomAction inside such a session is not the end of
    // an action, so the checkpoint is skipped (FB's own snapshot/restore stays in charge).
    def sbrMidAction : Boolean = fbInfernalPactStartPower >= 0 || fbInfernalPactFlipped.any || fbInfernalPactFlippedTomes.any

    def sbrOwed : Boolean = factions.exists(f => f.unfulfilled.num + f.spellbooks.num < f.library.num) || factions.exists(_.es.exists(_.value == 0))

    // Old-timing games: emit the marker only (a) in live play, i.e. performing the newest
    // recorded action, or (b) when replaying the action the marker was recorded after.
    // Both flags are set by the client around perform(); every other perform (replay of the
    // middle of a journal, undo previews, bots exploring menus, the JVM sim) leaves them
    // false and so behaves exactly as before.
    def sbrMarkerDue : Boolean =
        sbrLiveTail ||
        sbrNextIsMarker ||
        nextReplayActionHint.exists(_.startsWith("SBRTimingV2Action"))

    // A mid-action triggers() poll. Under the v2 timing the requirements it would tick are
    // left for the end-of-action check; other effects of triggers() still run.
    def sbrMidActionTriggers() {
        if (sbrTimingV2) {
            sbrHold = true
            try triggers() finally sbrHold = false
        }
        else
            triggers()
    }

    // "Unit killed/lost" requirements (OW Lose unit in battle, TS Tomb-Herd killed, BB Cat
    // lost). Owner ruling 2026-12-18: if SW's Kidnap saves the unit, the kill is cancelled
    // and the requirement is not met. Under v2, in a battle with SW in the game, hold the
    // grant until the Kidnap step has run.
    def sbrKillSatisfy(f : Faction, rq : Requirement, text : String, u : UnitFigure) {
        if (sbrTimingV2 && battle.any && factions.has(SW)) {
            if (f.needs(rq))
                sbrKillPending :+= ((f, rq, text, u.ref))
        }
        else
            f.satisfy(rq, text)
    }

    def sbrFlushKillPending() {
        if (sbrKillPending.any) {
            val pending = sbrKillPending
            sbrKillPending = $
            val kept = pending.%(p => sbrKidnappedRefs.has(p._4).not)
            kept.foreach { case (f, rq, text, _) => f.satisfy(rq, text) }
            pending.%(p => sbrKidnappedRefs.has(p._4)).foreach { case (f, rq, text, _) =>
                if (f.needs(rq))
                    f.log("did not achieve", text.styled(f), "(the kill was cancelled by Kidnap)")
            }
        }
        sbrKidnappedRefs = $
    }

    def sbrCheckpoint(action : Action) : |[Continue] = action match {
        case a : ForcedAction if sbrTopRecorded && sbrCheckpointPoint(a) && sbrMidAction.not =>
            if (sbrTimingV2) {
                sbrFlushKillPending()
                triggers()
                if (sbrOwed)
                    |(Force(CheckSpellbooksAction(a)))
                else
                    None
            }
            else
            if (sbrMarkerDue)
                |(Then(SBRTimingV2Action(a)))
            else
                None
        case _ => None
    }

    def dsDeployReason(f : Faction) : |[String] = {
        var bestReason : |[String] = None
        var bestPriority = 99
        def consider(priority : Int, reason : String) {
            if (priority < bestPriority) { bestPriority = priority; bestReason = Some(reason) }
        }
        if (f.commands.has(ShamblerPrompt))
            consider(7, "always prompted")
        f.enemies.foreach { e =>
            if (f.commands.has(ShamblerThreatOfDreadCurse))
                if (e == OW && e.can(DreadCurse)) {
                    val dreadDice = e.all(Abomination).num + e.all(SpawnOW).num
                    if (dreadDice > 0)
                        (f.onMap(GOO) ++ f.onMap(ElderGod))./(_.region).%(r => e.at(r).any).%(r => dreadDice / 2 + 1 > f.at(r).notGOOs.num).some./{ l =>
                            consider(1, "" + e + " might " + DreadCurse + " GOO " + ("in " + l.mkString(", ")).inline)
                        }
                }
            if (f.commands.has(ShamblerThreatOfAttackOnGOO))
                (f.onMap(GOO) ++ f.onMap(ElderGod))./(_.region).%(r => e.canAttack(r)(f)).%(r => e.strength(e.at(r), f) / 2 + 1 > f.at(r).notGOOs.num).%{ r =>
                    // Exclude Nyarlathotep with Emissary when no enemy GOO is in the battle
                    val nyaSafe = f == CC && f.can(Emissary) && e.at(r).%(u => u.uclass.isGOO || (u.uclass == Cathedral && AN.can(HolyGround))).none
                    // Exclude Rhan-Tegoth with Eternal when WW has power to pay
                    val rtSafe = f == WW && f.can(Eternal) && f.power >= 1
                    !nyaSafe && !rtSafe
                }.some./{ l =>
                    consider(2, "GOO might be in danger from " + e + " " + ("in " + l.mkString(", ")).inline)
                }
            if (f.commands.has(ShamblerThreatOfAttackOnGate))
                f.gates.%(r => e.canAttack(r)(f)).some./{ l =>
                    consider(3, "" + e + " might attack the gate " + ("in " + l.mkString(", ")).inline)
                }
            if (f.commands.has(ShamblerThreatOfCapture))
                f.onMap(Acolyte)./(_.region).distinct.%(r => e.canCapture(r)(f)).some./{ l =>
                    consider(4, "" + e + " might capture " + ("in " + l.mkString(", ")).inline)
                }
            if (f.commands.has(ShamblerThreatOfBeyondOne))
                if (e == OW && e.can(BeyondOne))
                    f.gates.%(r => f.at(r).goos.none && e.at(r).%(_.uclass.cost >= 3).any).some./{ l =>
                        consider(5, "" + e + " might " + BeyondOne + " " + ("from " + l.mkString(", ")).inline)
                    }
            if (f.commands.has(ShamblerThreatOfLosingBattle))
                f.units.%(_.region.glyph.onMap)./(_.region).distinct.%(r => e.at(r).any && e.strength(e.at(r), f) >= f.strength(f.at(r), e)).some./{ l =>
                    consider(6, "" + e + " could win a battle " + ("in " + l.mkString(", ")).inline)
                }
        }
        bestReason
    }

    var gateBlockedLog : $[String] = $

    def checkGatesGained(self : Faction, suppressGainAt : $[Region] = $()) {
        checkGatesLost()

        sbrMidActionTriggers()

        gates.nex.foreach { r =>
            if (r.toString.contains("Mantle")) {
                println(s"[GATE CONTROL TRACE] Checking Mantle gate control for ${self.name}")
                println(s"[GATE CONTROL TRACE] - Is it BB.moon? ${r == BB.moon}")
                println(s"[GATE CONTROL TRACE] - Abandoned by ${self.name}? ${self.abandoned.has(r)}")
                println(s"[GATE CONTROL TRACE] - Self units at Mantle: ${self.at(r).map(u => s"${u.uclass}(canControl=${u.canControlGate})").mkString(", ")}")
                println(s"[GATE CONTROL TRACE] - Factions with gate at Mantle: ${factions.%(_.gates.has(r)).map(_.name).mkString(", ")}")
            }
            if (r != BB.moon && suppressGainAt.has(r).not && glaciated(r).not) {
                if (self.abandoned.has(r).not) {
                    if (game.chaosGateRegions.has(r).not || self == DS) {
                        if (builtGateHeld(r).not) {
                            val blockers = gateControlBlockers(r)
                            if (r.toString.contains("Mantle")) {
                                println(s"[GATE CONTROL TRACE] - No faction has gate at Mantle yet, blockers: ${blockers.mkString(", ")}")
                            }

                            if (blockers.any) {
                                val key = self.name + "|" + r.name
                                if (self.at(r).%(_.canControlGate).any && gateBlockedLog.has(key).not) {
                                    gateBlockedLog :+= key
                                    self.log("gate control in", r, "blocked by", blockers.mkString(" and ").styled("nt"))
                                }
                            }
                            else if (self.commands.has(GateDiplomacyOnlyManual)) {
                                // "Only Manual Gate Control": the player opted out of
                                // automatic gate capture. A unit entering a region with an
                                // empty/abandoned gate does NOT occupy it — the gate stays
                                // uncontrolled until the player uses the "Control gates"
                                // menu. Suppress the auto-assign entirely.
                            }
                            else {
                                self.at(r).%(_.canControlGate).sortBy(_.uclass @@ {
                                    case DarkYoung => 1
                                    case Acolyte => 2
                                    case HighPriest => 3
                                    case _ => 4
                                }).starting.foreach { u =>
                                    // TI may already list r for its Lord's Shadow
                                    if (self.gates.has(r).not)
                                        self.gates :+= r
                                    u.onGate = true

                                    if (self.oncePerAction.has(UmrAtTawil).not)
                                        self.log("gained control of the gate in", r)

                                    if (board.isLibraryMap)
                                        LibraryExpansion.checkTomeAcquisition()
                                }
                            }
                        }
                    }
                }
            }
        }

        sbrMidActionTriggers()

        // PRM: Control 2 Gates in Land Areas (v2: polled in PRMExpansion.triggers instead)
        if (factions.has(PRM) && self == PRM && sbrTimingV2.not) {
            val landGates = PRM.gates.%(r => !r.glyph.is[Ocean.type])
            if (landGates.num >= PRMValues.Control2LandGatesReq_gates)
                PRM.satisfy(Control2LandGatesReq, Control2LandGatesReq.text)
        }
    }

    def extraActions(f : Faction, outOfTurn : Boolean, highPriests : Boolean) : $[Action] = {
        if (moonbeastOnSpellbook.values.exists(_._1 == f)) println(s"[MB-TRACE] extraActions f=$f doom=${f.doom} beastsOnSB=${moonbeastOnSpellbook.size} willOfferRemove=${f.doom >= 1} outOfTurn=$outOfTurn")
        (f.can(DragonAscending) && f.power < f.enemies./(_.power).max && (outOfTurn.not || options.has(AsyncActions))).$(DragonAscendingOutOfTurnAction(f.sure[OW])) ++
        f.es.exists(_.value > 0).$((outOfTurn && options.has(AsyncActions).not).?(InfoESOutOfTurnAction(f)).|(RevealESOutOfTurnAction(f))) ++
        // Windwalker "Anytime Spellbook" requirement — available any time, any phase, out of turn.
        (f.is[WW] && f.needs(AnytimeGainElderSigns)).$(AnytimeGainElderSignsOutOfTurnAction(f.sure[WW])) ++
        // The Invasion: Eclipse, any time before the Doom Phase
        (f == TI && f.can(Eclipse) && doomPhase.not && tiEclipseArmed.not).$(TIEclipseOutOfTurnAction(f)) ++
        // Moonbeast: premature return available any time (pay 1 Doom)
        (moonbeastOnSpellbook.values.exists(_._1 == f) && f.doom >= 1).$(MoonbeastPrematureReturnAction(f)) ++
        // Bokrug: give to another player (ever-present, one-time: not if already earned DoomThatCameToSarnath)
        (f.loyaltyCards.has(BokrugCard) && f.upgrades.has(DoomThatCameToSarnath).not).$(GiveBokrugMainAction(f)) ++
        (options.has(AsyncActions) || outOfTurn.not).??(
            (highPriests && f.all(HighPriest).any).$(SacrificeHighPriestOutOfTurnMainAction(f)) ++
            { val vp = f.plans
                .%(p => p.is[ShamblerPlan].not || f.at(ShamblerHold(f), DimensionalShamblerUnit).any)
                .%(p => inActionPhase || (p.is[GateDiplomacyPlan].not && p.is[HighPriestGatesPlan].not))
            vp.%(f.commands.has)./(p => Info(p.info)(p.group)) ++
            // Always offered: Commands also holds "Change Name", even with no plans.
            $(CommandsMainAction(f)) }
        )
    }

    var continue : Continue = StartContinue
    // The menu to restore after a RECORDED out-of-turn action chain (e.g. WW Anytime
    // Spellbook taken mid-battle on another faction's turn). `continue` is overwritten by
    // the chain's forced award actions (SpellbookAction/ElderSignAction), so it cannot be
    // used for the return; keep the pre-chain menu separately. Unlike the client's
    // transient savedUIAction this survives a reload/replay of the recorded log.
    var outOfTurnReturn : |[Continue] = None
    // Phase-agnostic out-of-turn return (generic "do an anytime thing, then go back exactly where
    // you were"). `continue` only tracks RECORDED non-out-of-turn actions, so during phases driven by
    // unrecorded ForcedAction chains (Gather Power, Doom, first-player select) the pending ask (e.g.
    // TS choosing a Shepherd region) is NOT in `continue` — `continue` still holds the stale last
    // Action-Phase menu, whose OutOfTurnRefresh sends the resume back into the Action Phase. So track
    // the real terminal ask shown to a player, in any phase, and snapshot it + the phase flags when an
    // anytime action starts; restore on OutOfTurnReturn.
    var currentAsk : |[Continue] = None
    var outOfTurnPhase : |[(Boolean, Boolean, Boolean)] = None

    def perform(action : Action) : ($[String], Continue) = {
        val c = performContinue(action)

        val l = mlog.reverse

        mlog = $

        (l, c)
    }

    // Follow a chain of Force continues to the next real decision (or a roll/draw).
    def resolveForces(action : Action, first : Continue) : Continue = {
        var result = first
        var depth = 0
        while (result.isInstanceOf[Force] && depth < 100) {
            result = internalPerform(result.asInstanceOf[Force].action, NoVoid)
            depth += 1
        }
        if (result.isInstanceOf[Force])
            println(s"[FORCE-LOOP] Force chain exceeded 100 depth on ${action.getClass.getSimpleName}")
        result
    }

    def performContinue(action : Action) : Continue = {
        // SBR checkpoint: only a recorded top-level action (never a Soft menu step or a bot's
        // exploratory perform) can pass a checkpoint, so every client evaluates it identically.
        sbrTopRecorded = action.isRecorded

        if (action == CancelAction)
            return continue

        // The refreshed menu action can open with a Force (e.g. the SBR checkpoint's
        // Force(CheckSpellbooksAction(DoomAction(f))) when an Elder Sign draw is owed), so it
        // goes through the same Force loop as every other action. Returning the raw Force
        // crashed the client ("force escaped ...", game 1055 Shift through Lunacy).
        if (action == OutOfTurnDone)
            return resolveForces(action, continue match {
                case MultiAsk(aa) if aa.exists(_.actions.of[OutOfTurnRefresh].any) => internalPerform(aa./~(_.actions.of[OutOfTurnRefresh]).distinct.only.action, NoVoid)
                case Ask(f, l) if l.of[OutOfTurnRefresh].any => internalPerform(l.of[OutOfTurnRefresh].only.action, NoVoid)
                case c => c
            })

        // Entering a recorded out-of-turn action: remember the menu we must come back to.
        // `continue` is the last non-out-of-turn action's menu and is what the player was
        // looking at before taking the out-of-turn action.
        // Save ONLY for the one chain that needs it (WW out-of-turn Anytime Spellbook, whose
        // recorded SpellbookAction overwrites `continue` and always ends in OutOfTurnReturn).
        // Saving for every OutOfTurn action (ES reveals, Commands toggles...) left a stale menu
        // behind, which a later out-of-turn Unspeakable Oath returned to, skipping turns.
        val needsSavedMenu = action match {
            case AnytimeGainElderSignsAction(_, _, OutOfTurnReturn) => true
            case RevealESAction(_, _, _, OutOfTurnReturn)           => true
            case InfoESAction(_, _, _, OutOfTurnReturn)             => true
            case SacrificeHighPriestAction(_, _, OutOfTurnReturn)   => true
            case DragonAscendingAction(_, _, _, _, OutOfTurnReturn) => true
            case MoonbeastReturnLoopAction(_, OutOfTurnReturn)      => true
            case TIEclipseAnytimeAction(_, OutOfTurnReturn)         => true
            case _ => false
        }
        if (needsSavedMenu) {
            // Prefer the real current ask (works in every phase) over the stale `continue`.
            outOfTurnReturn = |(currentAsk.|(continue))
            outOfTurnPhase = |((gatherPowerPhase, doomPhase, endActionPhasePrompts))
            println("[OOT-SAVE] action=" + action.getClass.getSimpleName + " savedAsk=" + currentAsk.|(continue).getClass.getSimpleName + " gp=" + gatherPowerPhase + " dp=" + doomPhase)
        }

        val resolved = resolveForces(action, internalPerform(action, NoVoid))

        // Dreamlands: the four-Citadel win ends the game at once.
        val result = resolved match {
            case GameOver(_) => resolved
            case _ => DreamlandsExpansion.citadelWin.|(resolved)
        }

        if (action.isRecorded && action.is[OutOfTurn].not)
            continue = result

        // Phase-agnostic anchor for out-of-turn return: remember the actual ask shown to a player,
        // from ANY non-out-of-turn action (including one reached via a Force chain in Gather Power /
        // Doom, which `continue` above does not capture). Never updated during the out-of-turn action
        // itself, so it still points at where the acting player was.
        if (action.is[OutOfTurn].not && action != OutOfTurnReturn && (result.isInstanceOf[Ask] || result.isInstanceOf[MultiAsk]))
            currentAsk = |(result)

        result
    }

    // PRM Speak Reality: check if the commanded action is legal (can spend >= N power on it)
    def speakRealityLegal(f : Faction) : Boolean = {
        val requiredPower = prmSpeakRealityPower
        val commandedAction = prmSpeakRealityAction

        commandedAction match {
            case "Move" =>
                // Move is multi-step: can spend N+ power across multiple units
                f.power >= requiredPower && (f.units.nex.onMap.not(Moved).%(_.canMove).any ||
                    (factions.has(BB) && f.at(BB.moon).not(Moved).%(_.canMove).any))

            case "Battle" =>
                // Battle normally costs 1 (or 0 with Crusade), so only legal if requiredPower <= 1
                if (requiredPower > 1) false
                else {
                    val battleAreas = areas.nex ++ game.factions.has(BB).??($(BB.moon)) ++ tbMantleInPlay.??($(TB.mantle))
                    battleAreas.exists(r => factionlike.but(f).exists(e => f.canAttack(r)(e) && affordsAttack(f, r, e)))
                }

            case "Capture" =>
                // Capture costs 1, so only legal if requiredPower <= 1
                if (requiredPower > 1) false
                else {
                    val captureAreas = areas.nex ++ tbMantleInPlay.??($(TB.mantle)) ++ game.factions.has(BB).??($(BB.moon))
                    captureAreas.exists(r => tiAffordsUnit1(f, r) && factionlike.but(f).exists(f.canCapture(r)))
                }

            case "Build Gate" =>
                val gateCost = 3 - f.has(UmrAtTawil).??(1)
                // Build Gate costs gateCost, so only legal if requiredPower <= gateCost
                requiredPower <= gateCost && f.power >= gateCost &&
                    areas.nex.%!(gates.has).exists(r => f.at(r).%(_.canControlGate).any)

            case "Recruit" =>
                val availableCultists = (if (f == FB) f.pool.cultists.%(_.uclass != HighPriest) else f.pool.cultists).%(_.uclass.canBeRecruited(f))
                val recruitAreas = areas ++ ((f == TB && tbMantleInPlay).??($(TB.mantle)))
                // Check if any recruitable unit costs >= requiredPower
                availableCultists.exists { u =>
                    recruitAreas.exists { r =>
                        val cost = f.recruitCost(u.uclass, r)
                        cost >= requiredPower && f.affords(cost)(r)
                    }
                }

            case "Summon" =>
                val summonAreas = (areas ++ ((f == BB || (f == OW && f.can(TheyBreakThrough))).??($(BB.moon))) ++
                    ((f == TB && tbMantleInPlay).??($(TB.mantle)))).diff(factions.has(CS).??(csPrismaticWellRegions.%(r => f.gates.has(r))))
                // Check if any summonable monster costs >= requiredPower
                f.pool.monsters.exists { u =>
                    val cost = u.uclass.cost
                    cost >= requiredPower && summonAreas.exists(r => f.gates.has(r) && f.affords(cost)(r))
                }

            case _ => false
        }
    }

    // PRM Speak Reality: filter an Ask to only keep actions that cost >= N power
    def speakRealityFilterAsk(asking : Ask) : Ask = {
        val requiredPower = prmSpeakRealityPower
        val commandedAction = prmSpeakRealityAction
        val f = asking.faction

        // Filter actions based on their cost
        val filteredActions = asking.actions.filter {
            case a : RecruitAction =>
                val cost = f.recruitCost(a.uc, a.r)
                cost >= requiredPower

            case a : SummonAction =>
                val cost = f.summonCost(a.uc, a.r)
                cost >= requiredPower

            case a : BuildGateAction =>
                val cost = 3 - f.has(UmrAtTawil).??(1)
                cost >= requiredPower

            case a if a.isInstanceOf[Cancel] => true  // Keep cancel actions
            case a if a.isInstanceOf[Info] => true    // Keep info/group entries
            case _ : GroupAction => true    // Keep group entries
            case _ => true  // Keep other actions (Move, Battle, Capture don't need filtering)
        }

        Ask(f, filteredActions)
    }

    def internalPerform(action : Action, soft : VoidGuard) : Continue = {
        // Dreamlands: Control may have changed in the step before this one.
        DreamlandsExpansion.citadelWin.foreach(c => return c)

        if (action == OutOfTurnReturn) {
            // Prefer the menu saved when the recorded out-of-turn action started: the
            // chain's forced award actions overwrite `continue`, so after a reload/replay
            // `continue` is the tail of the chain (Then(OutOfTurnReturn)) and returning it
            // would loop/leave an empty menu. Fall back to `continue` for the soft
            // (unrecorded) out-of-turn actions, which never set outOfTurnReturn.
            val base = outOfTurnReturn.|(continue)
            println("[OOT-RETURN] usedSaved=" + outOfTurnReturn.any + " base=" + base.getClass.getSimpleName + " continue=" + continue.getClass.getSimpleName)
            outOfTurnReturn = None
            // Restore the phase we were in when the anytime action started (generic: Action / Gather
            // Power / Doom / first-player — whatever it was), so returning the saved ask resumes that
            // phase rather than falling into the Action Phase.
            if (outOfTurnPhase.any) {
                val (g, d, e) = outOfTurnPhase.get
                gatherPowerPhase = g; doomPhase = d; endActionPhasePrompts = e
            }
            outOfTurnPhase = None
            base match {
                case MultiAsk(aa) => println("[OOT-RETURN] MultiAsk refreshCount=" + aa./~(_.actions.of[OutOfTurnRefresh]).distinct.num)
                case Ask(_, l) => println("[OOT-RETURN] Ask refreshCount=" + l.of[OutOfTurnRefresh].num)
                case _ => println("[OOT-RETURN] return menu has no Ask/MultiAsk")
            }
            return base match {
                case MultiAsk(aa) if aa.exists(_.actions.of[OutOfTurnRefresh].any) => internalPerform(aa./~(_.actions.of[OutOfTurnRefresh]).distinct.only.action, NoVoid)
                case Ask(f, l) if l.of[OutOfTurnRefresh].any => internalPerform(l.of[OutOfTurnRefresh].only.action, NoVoid)
                case c => c
            }
        }

        if (battle.none) action match {
            case _ : RetreatUnitAction | _ : RetreatAllAction | _ : RetreatSeparatelyAction | _ : BattleProceedAction | _ : RetreatOrderAction => return StartContinue
            case _ =>
        }

        // SBR end-of-action checkpoint (single shared hook for every checkpoint point).
        sbrCheckpoint(action).foreach(c => return c)

        // PRM Speak Reality enforcement: intercept MainAction when a faction is commanded
        if (prmSpeakRealityTarget.any) action match {
            case MainAction(f) if prmSpeakRealityTarget.contains(f) && f.active && f.acted.not && speakRealityLegal(f) =>
                val requiredPower = prmSpeakRealityPower
                val commandedAction = prmSpeakRealityAction

                // Log restriction only once
                if (!prmSpeakRealityLogged) {
                    f.log("must", commandedAction, "(Speak Reality, at least " + requiredPower.power + ")")
                    prmSpeakRealityLogged = true
                }

                // Reset move spent counter at start of move action
                if (commandedAction == "Move" && prmSpeakRealityMoveSpent == 0)
                    prmSpeakRealityMoveSpent = 0

                // Build the restricted menu
                implicit val asking = Asking(f)
                commandedAction match {
                    case "Move"       => game.moves(f)
                    case "Battle"     => game.battles(f)
                    case "Capture"    => game.captures(f)
                    case "Build Gate" => game.builds(f)
                    case "Recruit"    => game.recruits(f)
                    case "Summon"     => game.summons(f)
                }

                // Filter the built Ask to only keep options that cost >= requiredPower
                val filtered = commandedAction match {
                    case "Recruit" | "Summon" | "Build Gate" => speakRealityFilterAsk(asking.ask)
                    case _ => asking.ask
                }

                return Ask(f, filtered.actions)

            case _ => // Not MainAction or not the target: fall through to normal handling
        }

        expansions.foreach { e =>
            e.perform(action, soft) @@ {
                case UnknownContinue =>
                case Force(OutOfTurnReturn) => return Force(OutOfTurnReturn)
                case Force(another) =>
                    if (action.isSoft.not && another.isSoft)
                        soft()

                    return another.as[SelfPerform]./(_.perform(soft)).|(internalPerform(another, soft))
                case TryAgain => return internalPerform(action, soft)
                case c => return c
            }
        }

        println(s"[FATAL-TRACE] unknown continue on: ${action.getClass.getSimpleName}. battle=${battle.isDefined}. expansions=${expansions.map(_.getClass.getSimpleName).mkString(",")}")
        throw new Error("unknown continue on " + action)
    }

    def controls(f : Faction)(implicit w : AskWrapper) {
        // BB Fix (v2.4.10): Bubastis has no Cultists or Acolytes — the only units it
        // could ever place "on the gate" are Earth Cats stuck on the Moon (which is
        // its permanent gate-equivalent home, not a Map gate). So the "Control gates"
        // menu option is meaningless for BB and was offered redundantly. Suppress
        // for BB always, regardless of board state.
        // Exception: Brain Cylinders (Yuggoth) and other Units that can Control Gates on the Map.
        if (f == BB && f.units.%(_.region.glyph.onMap).exists(_.canControlGate).not) return
        val heldGates = f.gates.nex.%(_ != BB.moon)
        if (gates.nex.%(r => game.chaosGateRegions.has(r).not || f == DS).exists(r => builtGateHeld(r).not && gateUnheld(r).not && f.at(r).exists(_.canControlGate))
            || heldGates.exists(r => f.at(r).%(_.canControlGate)./(_.uclass).distinct.diff(f.commands.has(HighPriestGatesSkip).$(HighPriest)).num > 1)
            || (f.commands.has(GateDiplomacyPrompt) && heldGates.any)
            || (f.commands.has(GateDiplomacyOnlyManual) && heldGates.any)
        )
            + AdjustGateControlAction(f, false, MainAction(f))
    }

    def battles(f : Faction)(implicit w : AskWrapper) {
        val enough = nexed.any.?(queue.%(_.attacker == f).%(_.effect.has(EnergyNexus))./(_.arena)).|(f.battled)

        // The Moon (BB) and Mantle (TB) are off-map FactionRegions not in
        // board.regions, so battle-eligibility must explicitly include them or
        // battles there are silently unreachable. (Regression: HB was forked
        // from tcho-tcho before BB's moon-battle fix and cd4b011 later rewrote
        // this line for the Mantle without restoring the BB.moon clause.)
        val battleAreas = areas.nex ++ game.factions.has(BB).??($(BB.moon)) ++ tbMantleInPlay.??($(TB.mantle))
        battleAreas.diff(enough).%(r => factionlike.but(f).exists(e => f.canAttack(r)(e) && affordsAttack(f, r, e))).some.foreach { r =>
            + AttackMainAction(f, r, nexed.any.?(EnergyNexus))
        }
    }

    // Alt Ancients Crusade: declaring Battle against a player with equal or more Power
    // costs 0, so it stays on offer when AN can't pay 1 Power (e.g. at 0 Power).
    def crusadeFreeBattle(self : Faction, e : Faction) : Boolean = self == AN && AN.can(Crusade) && e.power >= self.power
    def affordsAttack(self : Faction, r : Region, e : Faction) : Boolean =
        tiAffordsUnit1(self, r) || (crusadeFreeBattle(self, e) && self.affords(0)(r))

    def moves(f : Faction)(implicit w : AskWrapper) {
        // Include own units + parasitized enemy acolytes that this faction controls via Mind Parasite
        val parasitized : $[UnitFigure] = if (f.loyaltyCards.has(InsectsFromShaggaiCard))
            factions.but(f)./~(e => e.units.nex.onMap.not(Moved).%(u => MindParasite.controller(u).has(f)))
        else $
        // Any faction may move a unit OFF the Moon (only BB may move a unit TO it).
        val moonUnits = factions.has(BB).??(f.at(BB.moon).not(Moved).%(_.canMove))
        if ((f.units.nex.onMap.not(Moved).%(_.canMove).any || moonUnits.any || parasitized.any) && f.power > 0)
            + MoveMainAction(f)
    }

    def captures(f : Faction)(implicit w : AskWrapper) {
        val captureAreas = areas.nex ++ tbMantleInPlay.??($(TB.mantle)) ++ game.factions.has(BB).??($(BB.moon))
        captureAreas.%(r => tiAffordsUnit1(f, r)).%(r => factionlike.but(f).%(f.canCapture(r)).any).some.foreach { l =>
            + CaptureMainAction(f, l, None)
        }
        // Mind Parasite: separate capture action for parasitized cultists
        if (f.loyaltyCards.has(InsectsFromShaggaiCard) && f.power > 0) {
            val mpTargets = f.units.%(_.uclass == MindParasiteCultist).%(_.region.onMapOrMoon).%(u => !mindParasiteCaptureRejected.has(u.ref))
            if (mpTargets.any)
                + MindParasiteCaptureMainAction(f)
        }
        // Cat from Venus: Honeymoon — special capture that grants +1 Power and returns cultist to pool
        if (f.loyaltyCards.has(CatFromVenusCard) && f.power > 0) {
            val venusRegions = f.all(CatFromVenus)./(_.region).distinct
            val captureAreas = (areas.nex ++ tbMantleInPlay.??($(TB.mantle)) ++ game.factions.has(BB).??($(BB.moon)))
            val venusAreas = venusRegions.intersect(captureAreas).%(r => tiAffordsUnit1(f, r)).%(r => factionlike.but(f).%(f.canCapture(r)).any)
            if (venusAreas.any)
                + CatFromVenusCaptureMainAction(f)
        }
    }

    def recruits(f : Faction)(implicit w : AskWrapper) {
        // Firstborn (FB): FB cannot recruit High Priests, so filter them out of available cultists
        // Brain Cylinders (Yuggoth): never recruitable — they only enter play via Surgery or
        // capture-Convert (BrainCylinderCultist.canBeRecruited is false); a Cylinder Killed in
        // battle otherwise falls back into the normal pool and must be excluded here too.
        val availableCultists = (if (f == FB) f.pool.cultists.%(_.uclass != HighPriest) else f.pool.cultists).%(_.uclass.canBeRecruited(f))
        val recruitAreas = areas ++ ((f == TB && tbMantleInPlay).??($(TB.mantle)))
        // HB Fix 130 (2026-09-07): under a DC/SL Tenebrosum repeat (dcTenebrosumGuard)
        // the action is paid in Sin, not Power — mirrors the same bypass already
        // applied to summons()/awakens() under Fix 113, extended here so a broadened
        // Recruit repeat (DCTenebrosumRecruitChooserAction) can offer every cultist
        // self actually has in its own pool, not just the recorded one.
        availableCultists./(_.uclass).distinct.reverse.foreach { uc =>
            val ucAreas = if (uc.utype == Cultist) recruitAreas.%!(_.is[MoonHold]) else recruitAreas
            ucAreas.%(r => f.at(r).%(_.uclass.utype != Building).any).some.|(ucAreas).nex.%(r => (if (dcTenebrosumGuard) (if (f == SL) slSin else dcSin) >= f.recruitCost(uc, r) else f.affords(f.recruitCost(uc, r))(r))).some.foreach { l =>
                + RecruitMainAction(f, uc, l)
            }
        }

        // Bubastis (BB): Catabolism enables Recruiting Monster classes (CatFromMars/Saturn/Uranus).
        // Inert when BBAlternateSpellbooks is on (Catabolism replaced by Syzygy in that variant).
        if (f == BB && f.can(Catabolism) && !options.has(BBAlternateSpellbooks)) {
            $(CatFromMars, CatFromSaturn, CatFromUranus).foreach { uc =>
                if (f.pool(uc).any) {
                    areas.%(r => f.at(r).%(_.uclass.utype != Building).any).some.|(areas).nex.%(r => f.affords(f.recruitCost(uc, r))(r)).some.foreach { l =>
                        + RecruitMainAction(f, uc, l)
                    }
                }
            }
        }

        // Bloated Woman Velvet Fan: offer recruit for cultists held on any faction's Velvet Fan
        // Skip if pool already has the same unit class (normal recruit already offered)
        val poolCultistClasses = availableCultists./(_.uclass).distinct
        val velvetFanCultists = f.units.%(u => u.region.is[VelvetFanHold] && u.uclass.utype == Cultist)
        velvetFanCultists./(_.uclass).distinct.diff(poolCultistClasses).foreach { uc =>
            areas.%(r => f.at(r).%(_.uclass.utype != Building).any).some.|(areas).nex.%(r => f.affords(f.recruitCost(uc, r))(r)).some.foreach { l =>
                + RecruitMainAction(f, uc, l)
            }
        }
    }

    def builds(f : Faction)(implicit w : AskWrapper) {
        // The Invasion can never Build Gates (designer bug r_NFqmcqWz) — covers the
        // normal TI menu and forced paths such as PRM Speak Reality "Build Gate".
        if (factions.has(TI) && f == TI) return
        areas.nex.%(f.affords(3 - f.has(UmrAtTawil).??(1))).%!(gates.has).%(r => f.at(r).%(_.canControlGate).any).%(r => zoogsIn(r).not || DreamlandsExpansion.buildAmongZoogs).some.foreach { r =>
            + BuildGateMainAction(f, r)
        }
    }

    def summons(f : Faction)(implicit w : AskWrapper) {
        // Servitor of the Outer Gods (Adulation): "You may not Summon any Monsters
        // except for Servitors if any Servitors remain in your Pool." While the block
        // held, the top-level menu still OFFERED the monster-summon options (the block
        // only fired in the sub-menu handler), so the player saw summonable monsters
        // and reported the menu "was not blocked". Fix: suppress every Monster Summon
        // Action offer here too — except the Servitor itself, so the pool can be cleared.
        // (GOO awakens and ability-based placements like Filth are NOT Summon Actions and
        //  are correctly left alone; the sub-menu handler at SummonMainAction stays as a
        //  backstop.)
        val servitorBlocking = f.loyaltyCards.has(ServitorCard) && f.pool(ServitorUnit).any

        // Colour Out of Space (CS): a Prismatic Well this faction controls may ONLY summon
        // Effervescent Excrescences (offered separately below via CSWellSummonMainAction), so
        // exclude those Well regions from the normal monster-summon targets. Guarded on CS being
        // in the game, so it is a no-op for every non-CS game.
        val summonAreas = (areas ++ ((f == BB || (f == OW && f.can(TheyBreakThrough))).??($(BB.moon))) ++ ((f == TB && tbMantleInPlay).??($(TB.mantle)))).diff(factions.has(CS).??(csPrismaticWellRegions.%(r => f.gates.has(r))))

        // HB Fix 113 (2026-06-13): under a DC/SL Tenebrosum repeat (dcTenebrosumGuard),
        // the action is paid in Sin, not Power — so the per-region power-affordability
        // filter must be bypassed (downstream SummonAction already skips the Power
        // debit under the guard). This lets a Sin-paid Summon repeat offer a DIFFERENT
        // unit than the one just summoned, per owner spec (broadens Fix 106).
        f.pool.monsterly.sortP./(_.uclass).distinct.%(_.canBeSummoned(f)).%(uc => f.all(uc).num < f.units./(_.uclass).count(uc)).foreach { uc =>
            // Skip non-Servitor monsters when Servitor blocking is active
            if (!servitorBlocking || uc == ServitorUnit || uc.utype == Terror) {
                // HB Fix 117 (2026-06-15): under a Sin-paid Summon repeat, gate on
                // whether the caster has enough SIN for the picked unit's cost (Sin =
                // the unit's power cost) rather than bypassing the affordability check
                // entirely — so a unit the caster can't pay for isn't offered.
                summonAreas.nex.%(r => (if (dcTenebrosumGuard) (if (f == SL) slSin else dcSin) >= f.summonCost(uc, r) else f.affords(f.summonCost(uc, r))(r))).%(f.canAccessGate).some.foreach { l =>
                    val suffix = if (uc == ServitorUnit && servitorBlocking) " — other summons blocked" else ""
                    + SummonMainAction(f, uc, l, suffix)
                }
            }
        }

        // Abhoth Filth: Special Ability — suppressed by Elder Thing
        // Completely hidden when Servitor blocking (don't show menu item at all)
        if (f.has(Abhoth) && f.pool(Filth).any && f.allInPlay.%(_.uclass == Abhoth).exists(u => ElderThingMindControl.suppresses(u)))
            + GroupAction("Filth".styled("nt") + " blocked by " + "Elder Thing".styled("nt"))
        else if (f.has(Abhoth) && f.pool(Filth).any && !servitorBlocking && !f.allInPlay.%(_.uclass == Abhoth).exists(u => ElderThingMindControl.suppresses(u))) {
            areas.nex.%(r => f.affords(f.summonCost(Filth, r))(r)).some.foreach { l =>
                + FilthMainAction(f, l)
            }
        }

        // Dimensional Shambler: completely hidden when Servitor blocking
        if (!servitorBlocking && f.loyaltyCards.has(DimensionalShamblerCard) && f.pool(DimensionalShamblerUnit).any && f.power >= f.summonCost(DimensionalShamblerUnit, f.reserve))
            + ShamblerSummonMainAction(f)

        // Moonbeast: completely hidden when Servitor blocking
        val availableMoonbeasts = f.pool(MoonbeastUnit).%(u => !game.moonbeastOnSpellbook.contains(u.ref))
        if (!servitorBlocking && f.loyaltyCards.has(MoonbeastCard) && availableMoonbeasts.any && f.power >= 2 && f.allGates.onMapOrMoon.any) {
            val hasTarget = f.enemies.exists(e => e.spellbooks.any || e.unfulfilled.any)
            if (hasTarget)
                + MoonbeastSummonMainAction(f)
        }

        // Moonbeast: premature return moved to extraActions (available any time, not just own turn)

        // Asteroid Cat: Abandoned to Lusts — cost 0 action, place cat on enemy unfulfilled requirement slot
        if (!servitorBlocking && f.loyaltyCards.has(AsteroidCatCard) && f.all(AsteroidCat).any) {
            // Check if any enemy has ≤5 FACTION spellbooks and shares an area with an ON-MAP Asteroid Cat
            val catRegions = f.all(AsteroidCat)./(_.region).distinct
            val validTargets = f.enemies.filter { e =>
                e.spellbooks.count(_.isInstanceOf[FactionSpellbook]) <= 5 && catRegions.exists(r => e.at(r).any)
            }
            val hasUnblockedSlot = validTargets.exists { e =>
                val blockedReqs = game.asteroidCatOnSpellbook.values.%(t => t._1 == e)./(t => t._2).toList
                val unblocked = e.unfulfilled.diff(blockedReqs)
                unblocked.any
            }
            if (hasUnblockedSlot)
                + AsteroidCatAbandonedMainAction(f)
        }

        // Bloated Woman Velvet Fan: skip monster summons when Servitor blocking
        if (!servitorBlocking) {
            val poolMonsterClasses = f.pool.monsterly./(_.uclass).distinct
            val velvetFanMonsters = f.units.%(u => u.region.is[VelvetFanHold] && u.uclass.utype == Monster)
            velvetFanMonsters./(_.uclass).distinct.diff(poolMonsterClasses).foreach { uc =>
                // HB Fix 113 (2026-06-13): Tenebrosum-repeat affords bypass (Sin-paid).
                // HB Fix 117 (2026-06-15): gate on SIN affordability under the guard.
                summonAreas.nex.%(r => (if (dcTenebrosumGuard) (if (f == SL) slSin else dcSin) >= f.summonCost(uc, r) else f.affords(f.summonCost(uc, r))(r))).%(f.canAccessGate).some.foreach { l =>
                    + SummonMainAction(f, uc, l)
                }
            }
        }

        // Colour Out of Space (CS) — Chromatic Perversion (Task 3.8.3): a Prismatic Well may
        // ONLY summon Effervescent Excrescences, drawn from CS's pool, by whichever faction
        // controls that Well's Gate (any faction, including CS itself), for 2 Power. Guarded on
        // CS being in the game and still holding an Excrescence in its pool; offered only where
        // THIS faction controls a Well-gate it can afford to summon into.
        if (factions.has(CS) && CS.pool(EffervescentExcrescence).any) {
            val wellRegions = csPrismaticWellRegions.%(r => f.gates.has(r)).%(r => f.affords(EffervescentExcrescence.cost)(r))
            if (wellRegions.any)
                + CSWellSummonMainAction(f, wellRegions)
        }

        // Dunwich: Wilbur Whateley "Open the Way" — a cost-0 action. Spend one Gate banked on
        // Wilbur's card to place a Gate in any gate-less Area (normal placement rules: no Area
        // may hold two Gates). Offered while a banked Gate remains and a gate-less Area exists.
        if (!servitorBlocking && f.loyaltyCards.has(WilburWhateleyCard) && wilburStoredGates > 0 && areas.nex.%!(gates.has).any)
            + WilburOpenTheWayMainAction(f)

        // Dunwich: Junior Whateley "Transmogrification" — a cost-0 action. Roll a d6; on a roll
        // <= banked tokens, trade Junior for any Great Old One not on the map. One token is always
        // discarded. Offered while Junior is in play, at least one token is banked, and at least one
        // Great Old One / iGOO / Elder God is off the map to trade for (card ignores all requirements).
        if (!servitorBlocking && f.loyaltyCards.has(JuniorWhateleyCard) && juniorTokens > 0 && f.units.exists(u => u.uclass == JuniorWhateley && u.region.inPlay) && transmogGreatOldOnes(f).any)
            + JuniorTransmogrifyMainAction(f)
    }

    def awakens(f : Faction)(implicit w : AskWrapper) {
        // HB Fix 113 (2026-06-13): under a DC/SL Tenebrosum repeat (dcTenebrosumGuard),
        // Awaken is paid in Sin, not Power — bypass the power-affordability filter so a
        // Sin-paid Awaken repeat can offer a DIFFERENT GOO than the one just awakened
        // (downstream AwakenAction already skips the Power debit under the guard).
        f.pool.goos.factionGOOs./(_.uclass).distinct.reverse.foreach { uc =>
            val awakenAreas = areas.nex ++ (f == TB && tbMantleInPlay).??($(TB.mantle))
            awakenAreas.%(r => dcTenebrosumGuard || f.affords(f.awakenCost(uc, r).|(999))(r)).some.foreach { l =>
                + AwakenMainAction(f, uc, l)
            }
        }
        // ElderGod units (Bastet) use a custom awakenCost but are not in factionGOOs.
        // Bastet can awaken on BB.moon (a valid Area for BB); include it like summon/battle.
        f.pool.%(_.uclass.utype == ElderGod)./(_.uclass).distinct.foreach { uc =>
            val elderAreas = areas ++ (f == BB).??($(BB.moon))
            elderAreas.nex.%(r => dcTenebrosumGuard || f.affords(f.awakenCost(uc, r).|(999))(r)).some.foreach { l =>
                + AwakenMainAction(f, uc, l)
            }
        }
    }

    def igooCost(f : Faction, igoo : IGOOLoyaltyCard) : Int = igoo match {
        // Cthugha: "6 minus your Great Old One's Awakening Cost"
        // Use the faction's awakenCost for their GOO (dynamic, accounts for rituals/discounts)
        case CthughaCard =>
            // HIGH-2 revised: ElderGod (Bastet) counts as GOO per spec §1.3.
            val factionGOOs = f.units./(_.uclass).%(_.isGOO).%(_.isInstanceOf[FactionUnitClass]).distinct
            val gooCost = factionGOOs.headOption./~(uc => f.allGates.onMap.headOption./~(r => f.awakenCost(uc, r))).|(factionGOOs.headOption./(uc => f.gooValue(uc)).|(0))
            6 - gooCost
        case _ => igoo.power
    }

    // Dunwich Horror — Lavinia "Mother of Monsters". A faction controls Lavinia iff it
    // holds her Loyalty Card. Her discount halves (rounded up) the Power/Doom of any
    // acquisition that resolves as-if-Doom-Phase — a real Doom-Phase recruit/hire, or a
    // Wizard "Magician" muster. It never touches ordinary action-phase costs.
    def controlsLavinia(f : Faction) : Boolean = f.loyaltyCards.has(LaviniaWhateleyCard)
    def laviniaCost(f : Faction, base : Int, asIfDoomPhase : Boolean) : Int =
        if (asIfDoomPhase && controlsLavinia(f)) (base + 1) / 2 else base

    // Mother of Monsters halved (Doom, Power) for a Monster/Terror Loyalty Card. The Shadow
    // Pharaoh CC special (no Doom) carries over, with its Power halved too.
    def motherOfMonstersCost(f : Faction, lc : LoyaltyCard) : (Int, Int) = {
        val d = if (lc.unit == ShadowPharaoh && f == CC) 0 else (lc.doom + 1) / 2
        (d, (lc.power + 1) / 2)
    }
    def motherOfMonstersCards(f : Faction) : $[LoyaltyCard] =
        (loyaltyCards.of[NeutralMonsterLoyaltyCard].sortBy(_.name) ++ loyaltyCards.of[NeutralTerrorLoyaltyCard].sortBy(_.name))
            .%{ c => val (d, p) = motherOfMonstersCost(f, c); f.doom >= d && f.power >= p }

    // Dunwich Horror — the Whateley Clan cards f can recruit right now: the four cards
    // NOT currently held by f, whether still unclaimed (game pool) or held by another
    // faction (which can be taken away, the miniature staying put).
    // Theft limiting: once a Whateley card is stolen in the current Doom Phase, no other
    // Whateley cards can be stolen that same phase. First-time theft during initial acquisition
    // is always allowed.
    def whateleyCardsAvailable(f : Faction) : $[WhateleyLoyaltyCard] = {
        val pool = loyaltyCards.of[WhateleyLoyaltyCard]
        val others = factions.but(f)./~(_.loyaltyCards.of[WhateleyLoyaltyCard])
        // Each card can be stolen once per Doom Phase. Filter out:
        // 1. Cards already stolen this phase (in whateleyCardsTheftThisDoom)
        // 2. Cards already owned by this faction (cannot steal from self)
        val ownedByThisFaction = f.loyaltyCards.of[WhateleyLoyaltyCard]
        val availableFromOthers = others.%(c => !whateleyCardsTheftThisDoom.contains(c) && !ownedByThisFaction.contains(c))
        (pool ++ availableFromOthers).distinct
    }

    // Dunwich Horror — dynamic recruit-menu label: "Lavinia Whateley for 2 Power", or
    // "… for 1 Power (take from Crawling Chaos)" when another faction currently owns it.
    // Cost reflects Lavinia's Doom-Phase halving when f controls her.
    def whateleyRecruitLabel(f : Faction, card : WhateleyLoyaltyCard) : String = {
        val cost = laviniaCost(f, card.cost, true)
        val prior = factions.find(_.loyaltyCards.has(card))
        card.unit.styled(f) + " for " + cost.power + prior./(o => " (take from " + o.full + ")").|("")
    }

    // Dunwich Horror — Junior "Transmogrification" targets: every Great Old One (faction GOO or
    // neutral iGOO) that is NOT currently on the map, paired with the faction it would enter play
    // under. A faction GOO always enters under its home faction (so a rival's GOO stays under that
    // rival's Control); a neutral iGOO enters under its current card-holder, or under `f` if the
    // card is still unclaimed. De-duplicated by unit class (Ghatanothoa/Gla'aki can appear as both
    // a faction GOO and an iGOO card).
    def transmogGreatOldOnes(f : Faction) : $[(UnitClass, Faction)] = {
        val onMap = factions./~(_.units).%(_.region.inPlay)./(_.uclass).distinct
        val factionGOOs = factions./~(f2 => f2.pool.%(_.uclass.isGOO)./(u => (u.uclass, f2)))
        val igooCards = (loyaltyCards.of[IGOOLoyaltyCard] ++ factions./~(_.loyaltyCards.of[IGOOLoyaltyCard])).distinct
        val igoos = igooCards./(c => (c.unit, factions.find(_.loyaltyCards.has(c)).|(f)))
        (factionGOOs ++ igoos).%((uc : UnitClass, fac : Faction) => onMap.has(uc).not && uc != ShuddeMellSegment).distinctBy(_._1).sortBy(_._1.name)
    }

    // Dunwich Horror — Wizard "Magician" muster options. Each tuple is (unit, card-to-claim, Power,
    // Doom): the card is Some(...) when the muster also acquires a Loyalty Card (an iGOO to awaken,
    // an unclaimed neutral card, or a Whateley card that may be taken from a rival), or None when
    // the unit is simply summoned from a card `f` already holds. Costs are the normal Doom-Phase
    // costs, already halved (rounded up) when `f` controls Lavinia. Only affordable options appear.
    def magicianMusterOffers(f : Faction) : $[(UnitClass, |[LoyaltyCard], Int, Int)] = {
        val onMap = factions./~(_.units).%(_.region.inPlay)./(_.uclass).distinct

        // 1) Awaken an unclaimed Independent Great Old One (the one path Lavinia discounts an iGOO).
        val igoos = loyaltyCards.of[IGOOLoyaltyCard]
            .%(c => !(c == GhatanotoaIGOOCard && factions.has(FB)))
            .%(c => !(c == GlaakiIGOOCard && factions.has(TS)))
            .%(c => c != DireYogSothothCard)   // Dunwich: Dire Yog-Sothoth has custom awaken routes; not musterable via Magician
            .%(c => onMap.has(c.unit).not)
            ./(c => (c.unit, (Some(c) : |[LoyaltyCard]), laviniaCost(f, igooCost(f, c), true), 0))
            .%(t => t._3 <= f.power)

        // 2) Summon a neutral unit whose card `f` already holds but that is not on the map.
        val held = f.loyaltyCards.%(c => c.is[NeutralMonsterLoyaltyCard] || c.is[NeutralTerrorLoyaltyCard] || c.is[WhateleyLoyaltyCard])
            .%(c => f.pool.%(_.uclass == c.unit).any)
            ./(c => (c.unit, (None : |[LoyaltyCard]), laviniaCost(f, c.unit.cost, true), 0))
            .%(t => t._3 <= f.power)

        // 3) Take an unclaimed neutral Monster/Terror Loyalty Card (Doom-, and for Terrors Power-, paid).
        val neutralCards = (loyaltyCards.of[NeutralMonsterLoyaltyCard] ++ loyaltyCards.of[NeutralTerrorLoyaltyCard])
            ./(c => (c.unit, (Some(c) : |[LoyaltyCard]), laviniaCost(f, c.power, true), laviniaCost(f, c.doom, true)))
            .%(t => t._3 <= f.power && t._4 <= f.doom)

        // 4) Take a Whateley Clan card — even one held by a rival (Power-paid, like a Doom-Phase
        // recruit). Restricted to Whateleys NOT already on the Map: Magician musters a NEW unit into
        // the battle, so an in-play Whateley (whose card can still be taken in the Doom Phase) is
        // excluded here to avoid reparenting a figure that may be fighting on the other side.
        val whateleys = whateleyCardsAvailable(f).%(c => onMap.has(c.unit).not)
            ./(c => (c.unit, (Some(c) : |[LoyaltyCard]), laviniaCost(f, c.cost, true), 0))
            .%(t => t._3 <= f.power)

        (igoos ++ held ++ neutralCards ++ whateleys).distinctBy(_._1).sortBy(_._1.name)
    }

    // Dire Yog-Sothoth (Dunwich) awaken routes — shared by the Awaken iGOO button and its menu.
    // [owner 2026-10-05] Opener of the Way: same requirements as awakening Yog-Sothoth —
    // a Spawn of Yog-Sothoth in the Area and 6 Power (plus tax there); any such Area.
    def direYogOpenerRegions(f : Faction) : $[Region] =
        (f == OW).??(areas.nex.%(r => f.at(r, SpawnOW).any && f.affords(6)(r)))

    // [owner 2026-10-05] All other Factions: a Great Old One in play plus your most expensive
    // Monster or Terror in play; awaken in any Area holding one of those. No Gate needed.
    // Cost = 10 - that unit's cost (may be negative → gain Power).
    def direYogGenericOptions(f : Faction) : $[(Region, UnitClass, Int)] = (f != OW).??({
        val victims = f.allInPlay.%(u => u.uclass.utype == Monster || u.uclass.utype == Terror)
        // DGT: Death counts as a GOO for iGOO awakening
        val hasGOO = f.allInPlay.goos.any || (setup.has(DGT) && f == DGT && f.allInPlay.%(_.uclass == Death).any)
        (hasGOO && victims.any).??({
            val maxCost = victims./(_.uclass.cost).max
            val cost = 10 - maxCost
            f.canSpend(cost).??(victims.%(_.uclass.cost == maxCost)./(u => (u.region, u.uclass, cost)).distinct)
        })
    })

    def independents(f : Faction)(implicit w : AskWrapper) {
        // [2026-05-23] All awakenable iGOOs — including Azathoth and Cthugha
        // (which used to be top-level menu entries) — are routed through the
        // single AwakenIGOOMainAction sub-menu so they sort alphabetically
        // alongside the others. Ghatanothoa IGOO still excluded when FB is
        // in the game (FB uses Ghatanothoa as faction GOO); Glaaki IGOO
        // excluded when TS is in the game.
        // HB Fix 113 (2026-06-13): under a DC/SL Tenebrosum repeat (dcTenebrosumGuard),
        // iGOO awaken is paid in Sin — bypass the two power-affordability filters so a
        // Sin-paid Awaken repeat can also offer a DIFFERENT iGOO (per owner spec).
        val availableStandardIGOOs = loyaltyCards.of[IGOOLoyaltyCard]
            .%(igoo => dcTenebrosumGuard || igooCost(f, igoo) <= f.power)
            .%(igoo => !(igoo == GhatanotoaIGOOCard && factions.has(FB)))
            .%(igoo => !(igoo == GlaakiIGOOCard && factions.has(TS)))
            .%(igoo => igoo != AzathothIGOOCard)
            .%(igoo => igoo != CthughaCard)
            .%(igoo => igoo != DireYogSothothCard)  // Dunwich: custom awaken only
            .%(igoo => {
                val cost = igooCost(f, igoo)
                f.awakenIGOORegions.%(f.canAwakenIGOO).%(r => dcTenebrosumGuard || f.affords(cost)(r)).any
            })

        // Cthugha: replace any non-Cthugha GOO at one of f's gates (cost = 6 - replaced.cost)
        val cthughaAvailable = loyaltyCards.has(CthughaCard) && tiRoomForGOO(f, 0) && {
            // HIGH-2 revised: ElderGod (Bastet) counts as GOO per spec §1.3.
            val allGOOs = f.allInPlay.%(_.uclass.isGOO).%(u => u.uclass != Cthugha)
            allGOOs.%(goo => {
                val gooCost = if (goo.uclass.isInstanceOf[FactionUnitClass]) f.awakenCost(goo.uclass, goo.region).|(f.gooValue(goo.uclass)) else goo.uclass.cost
                val cthughaCost = 6 - gooCost
                f.power >= cthughaCost && f.gates.has(goo.region)
            }).any
        }

        // Azathoth: needs ≥8 power and an own GOO at a controlled gate to "replace"
        val azathothAvailable = loyaltyCards.has(AzathothIGOOCard) && tiRoomForGOO(f, 0) && f.power >= 8 &&
            f.allGates.onMapOrMoon.%(r => f.at(r).goos.any).any

        // Dire Yog-Sothoth (Dunwich): custom awaken routes (built inside AwakenIGOOMainAction).
        // Same helpers as the menu, so the button only shows when a route is really open.
        // Not offered under a Tenebrosum (Sin-paid) repeat.
        val direYogAvailable = loyaltyCards.has(DireYogSothothCard) && tiRoomForGOO(f, 1) && !dcTenebrosumGuard &&
            (direYogOpenerRegions(f).any || direYogGenericOptions(f).any)

        if (availableStandardIGOOs.any || cthughaAvailable || azathothAvailable || direYogAvailable)
            + AwakenIGOOMainAction(f)

        // Dire Yog-Sothoth (Dunwich): To Rule Them All (Action: Cost 4) — capture an enemy
        // GOO sharing Dire Yog's Area (Capture Cultist economy).
        if (f.allInPlay.%(_.uclass == DireYogSothoth).any && f.power >= 4 &&
            areas.nex.exists(r => f.at(r).%(_.uclass == DireYogSothoth).any && f.enemies./~(_.at(r).goos).any))
            + ToRuleThemAllMainAction(f)

        // Round 8 Bug 40: also check facedown state for IGOO spellbooks
        if (f.has(NightmareWeb) && !f.oncePerGame.has(NightmareWeb) && f.pool(Nyogtha).any) {
            areas.nex.%(f.affords(2)).%(f.present).some.foreach { l =>
                + NightmareWebMainAction(f, l)
            }
        }

        if (f.has(Tulzscha) && f.upgrades.has(CeremonyOfAnnihilation).not) {
            + TulzschaGivePowerMainAction(f)
        }

        // Yig: spellbook requirement — remove a Controlled Gate
        if (f.has(Yig) && f.upgrades.has(MessengerOfYig).not && f.allGates.onMap.any)
            + YigRemoveGateMainAction(f)

        // Ghatanothoa IGOO: SBR — pay 4 Power as Action (doom-phase auto-satisfy handled in DoomAction)
        if (f.has(GhatanotoaIGOO) && f.upgrades.has(ExecrationOfMu).not && f.power >= 4)
            + GhatanotoaSBRPayAction(f)

        // Azathoth: Nuclear Chaos spellbook (Action: Cost 0)
        // Card: every player rolls 1d6, highest gets Power, lowest gets ES, owner may adjust +/-1
        if (f.has(NuclearChaos) && !f.oncePerGame.has(NuclearChaos) && f.has(AzathothIGOO) && f.allInPlay.%(_.uclass == AzathothIGOO).any)
            + NuclearChaosMainAction(f)

        // Hagarg Ryonis: Laziness spellbook (Action: Cost 0)
        // Req: You earned this upgrade by reaching 0 Power (during Action Phase).
        // Offered when:
        // - Has Laziness spellbook (can be blocked by Moonbeast)
        // - Hagarg Ryonis is in play somewhere in the game (neutral IGOO)
        // - Can take a normal action (power >= 1)
        // - NO once-per-turn limit (card has none; entry 445). f.can() still lets Moonbeast block it.
        // - AND (Windwalker in game + Hibernating + not owner + has 1+ Power) OR (some enemy has exactly 1 Power)
        if (f.can(Laziness) && factions./~(_.units).%(u => u.region.inPlay && u.uclass == HagargRyonis).any && f.power >= 1) {
            val wwInGame = factions.has(WW)
            val wwCondition = wwInGame && WW.hibernating && f != WW && WW.power >= 1
            val enemyOnePower = f.enemies.%(_.power == 1).any
            if (wwCondition || enemyOnePower)
                + LazynessMainAction(f)
        }

        // [2026-05-23] Azathoth top-level entry removed — now offered inside
        // AwakenIGOOMainAction sub-menu (alphabetical, with the others).

        // Bokrug: re-awakening (owner keeps card, Bokrug in pool)
        if (f.loyaltyCards.has(BokrugCard) && f.pool(Bokrug).any && f.power >= 4) {
            f.awakenIGOORegions.%(f.canAwakenIGOO).%(f.affords(4)).some.foreach { gates =>
                + IndependentGOOMainAction(f, BokrugCard, gates)
            }
        }

        // Father Dagon: Tsunami
        // Father Dagon Tsunami: Special Ability — suppressed by Elder Thing
        if (f.has(FatherDagon) && f.power >= 1 && f.allInPlay.%(_.uclass == FatherDagon).exists(u => ElderThingMindControl.suppresses(u)))
            + GroupAction("Tsunami".styled("nt") + " blocked by " + "Elder Thing".styled("nt"))
        else if (f.has(FatherDagon) && f.power >= 1 && !f.allInPlay.%(_.uclass == FatherDagon).exists(u => ElderThingMindControl.suppresses(u))) {
            val landNearOcean = areas.%(r => r.glyph != Ocean && ShaggaiExpansion.forcedConnected(r)(this).exists(_.glyph == Ocean))
            if (landNearOcean.any)
                + FatherDagonTsunamiMainAction(f)
        }

        // Mother Hydra Agony Sting: Special Ability — suppressed by Elder Thing
        if (f.has(MotherHydra) && f.power >= 1 && f.allInPlay.%(_.uclass == MotherHydra).exists(u => ElderThingMindControl.suppresses(u)))
            + GroupAction("Agony Sting".styled("nt") + " blocked by " + "Elder Thing".styled("nt"))
        else if (f.has(MotherHydra) && f.power >= 1 && !f.allInPlay.%(_.uclass == MotherHydra).exists(u => ElderThingMindControl.suppresses(u))) {
            val oceanAreas = areas.%(_.glyph == Ocean).%(r => f.enemies.exists(_.at(r).%(_.uclass.utype == Cultist).any))
            if (oceanAreas.any)
                + MotherHydraAgonyStingMainAction(f)
        }

        // Mother Hydra: The Zygote spellbook — place all Acolytes from Pool (Action: Cost 1)
        if (f.has(TheZygote) && !f.oncePerGame.has(TheZygote) && f.has(MotherHydra) && f.power >= 1 && f.pool(Acolyte).any) {
            val ownAreas = areas.%(r => f.at(r).any)
            if (ownAreas.any)
                + TheZygoteMainAction(f)
        }

        // Ghatanothoa IGOO Mummify: Special Ability — suppressed by Elder Thing (must share area)
        if (f.has(GhatanotoaIGOO) && f.power >= 1 && f.allInPlay.%(_.uclass == GhatanotoaIGOO).exists(u => ElderThingMindControl.suppresses(u)))
            + GroupAction("Mummify".styled("nt") + " blocked by " + "Elder Thing".styled("nt"))
        else if (f.has(GhatanotoaIGOO) && f.power >= 1 && !f.allInPlay.%(_.uclass == GhatanotoaIGOO).exists(u => ElderThingMindControl.suppresses(u))) {
            val ghatRegion = f.allInPlay.%(_.uclass == GhatanotoaIGOO).headOption./(_.region)
            ghatRegion.foreach { r =>
                // Lunacy (BB): Earth Cats are targetable as Cultists by enemy spellbooks.
                if (f.enemies.exists(_.at(r).%(_.targetableAsCultistByEnemy).%(u => !game.mummifiedCultists.has(u.ref)).any))
                    + GhatanotoaMummifyAction(f)
            }
        }

        // Atlach-Nacha Place Spinneret: Special Ability — suppressed by Elder Thing
        if (f.has(AtlachNacha) && f.power >= 1 && f.allInPlay.%(_.uclass == AtlachNacha).exists(u => ElderThingMindControl.suppresses(u)))
            + GroupAction("Place Spinneret".styled("nt") + " blocked by " + "Elder Thing".styled("nt"))
        else if (f.has(AtlachNacha) && f.power >= 1 && !f.allInPlay.%(_.uclass == AtlachNacha).exists(u => ElderThingMindControl.suppresses(u))) {
            val anRegion = f.allInPlay.%(_.uclass == AtlachNacha).headOption./(_.region)
            anRegion.foreach { r =>
                if (r.onMap && !webTokens.has(r) && !desecrated.has(r))
                    + PlaceSpinneretMainAction(f)
            }
        }

        // Round 8 Bug 40: also check facedown state for IGOO spellbooks
        if (f.has(GodOfForgetfulness) && !f.oncePerGame.has(GodOfForgetfulness) && f.has(Byatis) && f.allInPlay.%(_.uclass == Byatis).any) {
            // God of Forgetfulness pulls enemy cultists FROM an adjacent Area INTO
            // Byatis's Area. The Moon is adjacent to all regions, so it is a valid
            // SOURCE (pull cultists off the Moon) when BB is in the game — but Byatis
            // on the Moon may NOT pull cultists ONTO the Moon, so skip when br is Moon.
            $(f.goo(Byatis).region).nex.%(f.affords(1)).%(_ != BB.moon).foreach { br =>
                (ShaggaiExpansion.forcedConnected(br)(this) ++ game.factions.has(BB).??($(BB.moon))).%(r => factionlike.but(f).exists(_.at(r).cultists.any)).some.foreach { l =>
                    + GodOfForgetfulnessMainAction(f, br, l)
                }
            }
        }

    }

    // HB Fix 128: Tenebrosum Awaken chooser — offers ONLY iGOO awakening
    // options (the AwakenIGOOMainAction submenu + Bokrug re-awaken), NOT
    // iGOO SBR actions (Yig gate removal, Ghatanothoa pay-4, Tulzscha, etc.).
    def tenebrosumIndependentAwakensOnly(f : Faction)(implicit w : AskWrapper) {
        val availableStandardIGOOs = loyaltyCards.of[IGOOLoyaltyCard]
            .%(igoo => dcTenebrosumGuard || igooCost(f, igoo) <= f.power)
            .%(igoo => !(igoo == GhatanotoaIGOOCard && factions.has(FB)))
            .%(igoo => !(igoo == GlaakiIGOOCard && factions.has(TS)))
            .%(igoo => igoo != AzathothIGOOCard)
            .%(igoo => igoo != CthughaCard)
            .%(igoo => igoo != DireYogSothothCard)  // Dunwich: custom awaken only
            .%(igoo => {
                val cost = igooCost(f, igoo)
                f.awakenIGOORegions.%(f.canAwakenIGOO).%(r => dcTenebrosumGuard || f.affords(cost)(r)).any
            })
        val cthughaAvailable = loyaltyCards.has(CthughaCard) && tiRoomForGOO(f, 0) && {
            val allGOOs = f.allInPlay.%(_.uclass.isGOO).%(u => u.uclass != Cthugha)
            allGOOs.%(goo => {
                val gooCost = if (goo.uclass.isInstanceOf[FactionUnitClass]) f.awakenCost(goo.uclass, goo.region).|(f.gooValue(goo.uclass)) else goo.uclass.cost
                val cthughaCost = 6 - gooCost
                (dcTenebrosumGuard || f.power >= cthughaCost) && f.gates.has(goo.region)
            }).any
        }
        val azathothAvailable = loyaltyCards.has(AzathothIGOOCard) && tiRoomForGOO(f, 0) && (dcTenebrosumGuard || f.power >= 8) &&
            f.allGates.onMapOrMoon.%(r => f.at(r).goos.any).any
        if (availableStandardIGOOs.any || cthughaAvailable || azathothAvailable)
            + AwakenIGOOMainAction(f)
        // Bokrug re-awakening (owner keeps card, Bokrug in pool)
        if (f.loyaltyCards.has(BokrugCard) && f.pool(Bokrug).any && (dcTenebrosumGuard || f.power >= 4)) {
            f.awakenIGOORegions.%(f.canAwakenIGOO).%(r => dcTenebrosumGuard || f.affords(4)(r)).some.foreach { gates =>
                + IndependentGOOMainAction(f, BokrugCard, gates)
            }
        }
    }

    def neutralSpellbooks(f : Faction)(implicit w : AskWrapper) {
        if (board.isShaggaiMap)
            ShaggaiExpansion.menu(f)(w, this)

        // Undimensioned must count the off-map Moon as a distinct region, else a
        // BB unit split between one Map area and the Moon sees distinct-count = 1
        // and the action is never offered though a valid Moon<->Map rearrange exists.
        val undimRegions = f.units./(_.region).distinct.%(r => r.glyph.onMap || r == BB.moon)
        if (f.has(Undimensioned) && undimRegions.num > 1 && undimRegions.%(f.affords(2)).any)
            + UndimensionedMainAction(f)

        if (f.has(Recriminations))
            + RecriminationsMainAction(f)

        // Tombstalker (TS): Cursed Tome actions — each face-up tome held by any faction is a one-time free action
        if (factions.has(TS))
            cursedTomesOwned.get(f).|(Nil).filter(!_._2).foreach { case (n, _) =>
                + TSUseTomeAction(f, n)
            }

        // Colour Out of Space (CS): Effulgent Sacrifice — once CS has earned the spellbook, ANY
        // faction may take this 0-cost action on its own turn in a region holding a Prismatic Well
        // controlled by a faction OTHER than CS where the acting faction has at least one Cultist.
        if (factions.has(CS) && CS.has(EffulgentSacrifice))
            csPrismaticWellRegions.foreach { r =>
                if (factions.but(CS).exists(_.gates.has(r)) && f.at(r).%(_.uclass.utype == Cultist).not(Zeroed).any)
                    + CSEffulgentSacrificeAction(f, r)
            }

        // Sphinx Worshippers (SW): Bottomless Pit — once SW has earned the spellbook, ANY
        // faction may use it (SW's own use is instead offered from its own MainAction in
        // FactionSW.scala, gated the same way). Only offered here for non-SW factions to avoid
        // double-offering SW the same menu twice in one turn.
        if (factions.has(SW) && f != SW && SW.has(BottomlessPit) && swHunger > 0) {
            val pitRegions = SWExpansion.bottomlessPitRegions.%(r => zoogsIn(r) || factions.but(f).exists(e => e.at(r).%(_.uclass.utype == Monster).not(Zeroed).any))
            if (f.power >= SWValues.BottomlessPit_cost && pitRegions.any)
                + SWBottomlessPitMainAction(f, pitRegions)
        }

        // Permeation (PRM): Make as One — enemies may activate PRM's face-up spellbooks by paying
        // their Power cost. Only offer this during the enemy's action phase (not doom phase).
        // Must check oncePerAction to see which books are face-up.
        if (factions.has(PRM) && f != PRM && !doomPhase) {
            val eligibleSBs = PRM.library.%(sb => !PRM.used(sb) && !prmFlippedDownSpellbooks.has(sb))
            if (eligibleSBs.any)
                + MakeAsOneOfferAction(PRM, f, eligibleSBs)
        }

        // Permeation (PRM): Mother's Aid — enemies may pay PRM 1 Power to control Ycgn'àgnnisssz
        // this turn. Only offer if Ycgn'àgnnisssz is on the map and not already controlled by someone.
        if (factions.has(PRM) && f != PRM && prmYcgnaTemporaryController.none && !doomPhase) {
            val ycgna = PRM.goo(Ycgnagnnisssz)
            if (ycgna.region != null && f.power >= 1)
                + MothersAidOfferAction(PRM, f)
        }
    }

    def yuggothActions(f : Faction)(implicit w : AskWrapper) {
        if (!board.isYuggothMap) return

        // Phase 3: Call Slime Mold — for the Faction that Controls the Slime Sea Overlook
        // (Yog-Sothoth only if nobody Controls a Gate there); there are 6 Slime Molds.
        val slimeMoldCost = YuggothExpansion.slimeMoldCost
        if (YuggothExpansion.slimeController.has(f) && YuggothExpansion.slimesOutOfPool.num < 6 && f.power >= slimeMoldCost)
            + CallSlimeMoldMainAction(f)

        // Phase 4: Surgery — available if controlling Laboratory gate,
        // or if Yog-Sothoth is in Laboratory (Opener only)
        val lab = board.regions.find(_.name == "Laboratory")
        val canPerformSurgery = lab.exists { l =>
            f.gates.contains(l) ||
            (f == OW && f.at(l).exists(_.uclass == YogSothoth))
        }
        val hasCultistsToConvert = f.units.exists(u => YuggothExpansion.surgeryEligible(u))
        if (canPerformSurgery && f.power >= 1 && hasCultistsToConvert && YuggothExpansion.canTakeCylinder(f))
            + SurgeryMainAction(f)
    }

    def libraryActions(f : Faction)(implicit w : AskWrapper) {
        // Also call Yuggoth actions if on Yuggoth map (map-specific actions are grouped here)
        yuggothActions(f)

        if (board.isLibraryMap && silenceTokens.getOrElse(f, 0) > 0) {
            + SpendOnCustodianAction(f)
            val librarianAvailable = factions.but(f).exists(ff =>
                tomeOverdue.exists { case (tome, overdue) => overdue && tomeHolders.get(tome).flatten.has(ff) })
            if (librarianAvailable)
                + SpendOnLibrarianAction(f)
        }

        // Library Tome actions (cost 1 Power each, flippable tomes must be face-up)
        if (board.isLibraryMap) {
            // Guardian under the Lake: move enemy units between Archway regions
            if (tomeHolders.get(TomeGuardian).flatten.has(f) && tomeFaceUp.getOrElse(TomeGuardian, true) && f.power >= 1) {
                val arches = board.regions.%(board.archways.contains)
                // A Cathedral can never be moved, so a region holding only enemy Cathedrals
                // is not a valid Guardian target (mirrors the move handler in MapExpansion).
                if (arches.exists(r => factions.but(f).exists(_.at(r).%(u => u.uclass.utype != MapUnit && u.uclass != Cathedral).any)))
                    + UseTomeGuardianMainAction(f)
            }
            // Larvae of the Outer Gods: spend 1 Power, gain 1 ES if any opponent has more Power
            // Always offered when held and face-up (even if no opponent has more power — costs 1 power, does nothing)
            if (tomeHolders.get(TomeLarvae).flatten.has(f) && tomeFaceUp.getOrElse(TomeLarvae, true) && f.power >= 1)
                + UseTomeLarvaeAction(f)
            // Yr and the Nhhngr: place Monster or gain Power if any opponent has more Doom
            if (tomeHolders.get(TomeYr).flatten.has(f) && tomeFaceUp.getOrElse(TomeYr, true) && f.power >= 1)
                if (factions.but(f).exists(_.doom > f.doom))
                    + UseTomeYrMainAction(f)

            // Flip face-down flippable tomes back up (unlimited actions)
            $(TomeGuardian, TomeLarvae, TomeYr).foreach { tome =>
                if (tomeHolders.get(tome).flatten.has(f) && !tomeFaceUp.getOrElse(tome, true)) {
                    val hasCaptured = factions./~(ff => ff.at(ff.prison).%(_.uclass.utype == Cultist)).any
                    if (hasCaptured)
                        + FlipTomeReleaseCultistMainAction(f, tome)
                    if (f.es.any)
                        + FlipTomeDiscardESAction(f, tome)
                    if (silenceTokens.getOrElse(f, 0) > 0)
                        + FlipTomeDiscardTokenAction(f, tome)
                }
            }
        }
    }

    def highPriests(f : Faction)(implicit w : AskWrapper) {
        if (f.all(HighPriest).any) {
            if (doomPhase) {
                if (f.commands.has(UnspeakableOathPrompt))
                    + SacrificeHighPriestPromptAction(f, DoomAction(f)).as("Sacrifice", HighPriest.styled(f))("Unspeakable Oath".hl)
                else
                    + SacrificeHighPriestDoomAction(f)
            } else
                + SacrificeHighPriestMainAction(f)
        }
    }

    def initHighPriestPlans(f : Faction) {
        f.plans ++= $(
            UnspeakableOathPrompt,
            UnspeakableOathSkip,
            UnspeakableOathThreatOfHPCapture,
            UnspeakableOathThreatOfAttackOnHighPriest,
            UnspeakableOathThreatOfAcolyteCapture,
            UnspeakableOathOpportunityEndOfPhase,
            UnspeakableOathOpportunityFirstPlayer,
        ) ++
        (f == WW).$(UnspeakableOathThreatOfDryEternal) ++
        (f == OW).$(UnspeakableOathOpportunityOfDreadCurse) ++
        f.enemies.has(CC).$(UnspeakableOathThreatOfThousandForms) ++
        f.enemies.has(BG).$(UnspeakableOathThreatOfGhroth) ++
        f.enemies.has(BB).$(UnspeakableOathThreatOfCatnapping) ++
        (f != AN).$(UnspeakableOathThreatOfAttackOnGOO) ++
        $(UnspeakableOathThreatOfAttackOnGate)

        if (f.commands.of[UnspeakableOathPlan].none)
            f.commands ++= $(UnspeakableOathSkip, UnspeakableOathThreatOfHPCapture, UnspeakableOathThreatOfAcolyteCapture, UnspeakableOathThreatOfAttackOnHighPriest, UnspeakableOathOpportunityEndOfPhase) ++
            f.enemies.has(BB).$(UnspeakableOathThreatOfCatnapping)

        f.plans ++= $(
            HighPriestGatesPrompt,
            HighPriestGatesSkip,
        )

        if (f.commands.of[HighPriestGatesPlan].none)
            if (options.has(QuickGame))
                f.commands :+= HighPriestGatesSkip
            else
                f.commands :+= HighPriestGatesPrompt
    }

    def reveals(f : Faction)(implicit w : AskWrapper) {
        if (f.es.exists(_.value > 0) && (doomPhase || f.doom + f.es./(_.value).sum >= 30))
            + RevealESMainAction(f, doomPhase.?(DoomAction(f)).|(PreMainAction(f)))
    }

    def endTurn(f : Faction)(end : Boolean)(implicit w : AskWrapper) {
        if (end)
            + EndTurnAction(f)
        else
            + PassAction(f)

        + SacrificeHighPriestAllowedAction

        + OutOfTurnRefresh(PreMainAction(f))
    }

    def rituals(f : Faction)(implicit w : AskWrapper) {
        // Tribulation v16 (TRB) The Martyr's Altar: 1 less Power per Unit in TRB's pool.
        val cost = (f == TRB).?(TRBExpansion.ritualCost(f.can(Herald).?(5).|(ritualCost))).|(f.can(Herald).?(5).|(ritualCost))

        // The Invasion (TI) — Eternal Servitude (§1.5): "You cannot perform Rituals
        // of Annihilation. This is not optional." This is an unconditional ban, not
        // limited to the broke-at-0-Power window the rest of Eternal Servitude's
        // virtual-2-Power grant applies to — TI must never be offered a Ritual of
        // Annihilation even when it genuinely holds enough real Power to afford one.
        if (f.power >= cost && f.acted.not && f != TI)
            + RitualAction(f, cost, 1)

        // Round 8 Bug 40: also check that CeremonyOfAnnihilation is not flipped facedown
        // via Infernal Pact (oncePerGame tracks facedown state for IGOO spellbooks)
        if (f.upgrades.has(CeremonyOfAnnihilation) && !f.oncePerGame.has(CeremonyOfAnnihilation) && f.acted.not)
            + CeremonyOfAnnihilationChoiceAction(f)

        // Bubastis Requires Attention: Bastet ritual — optional doom-phase action.
        // It IS a Ritual of Annihilation, so it is only offered when BB can afford
        // the standard ritual cost.
        if (f == BB && f.acted.not && f.power >= f.can(Herald).?(5).|(ritualCost)) {
            val bastetUnits = f.allInPlay.%(_.uclass == Bastet).%(u => u.region.onMap || u.region == BB.moon)
            bastetUnits.foreach { bastet =>
                val r = bastet.region
                val hasEnemyCultist = factions.but(f).exists(e => e.at(r).%(u => u.uclass.utype == Cultist).any)
                if (hasEnemyCultist)
                    + RequiresAttentionMainAction(f)
            }
        }

        + SacrificeHighPriestAllowedAction

        + OutOfTurnRefresh(DoomAction(f))
    }

    def hires(f : Faction)(implicit w : AskWrapper) {
        if (f.hired.not && controlsLavinia(f).not && game.loyaltyCards.%(_.doom > 0).exists(c => f.doom >= c.doom && f.power >= c.power))
            + LoyaltyCardDoomAction(f)
    }

    // Dunwich Horror — Whateley Clan recruit (Doom Phase, once per unit per phase). A
    // separate group from the neutral-card hire because a Whateley can be taken from
    // another owner. Each unit can only be stolen/recruited once per Doom Phase, but different
    // units in the same faction can be recruited in the same phase. Offered only when at least
    // one available Whateley is affordable at its current (possibly Lavinia-halved) Power cost.
    def recruitsWhateley(f : Faction)(implicit w : AskWrapper) {
        val availableWhateleys = whateleyCardsAvailable(f).%(c =>
            f.power >= laviniaCost(f, c.cost, true) &&
            // Don't show recruitment option if the unit is already on the map under our control
            f.units.find(u => u.uclass == c.unit && u.region.inPlay).none)
        if (availableWhateleys.any && controlsLavinia(f).not)
            + WhateleyRecruitMainAction(f)
    }

    // Dunwich: Lavinia "Mother of Monsters" — for her controller this single Doom menu item
    // replaces the regular hire + Whateley recruit items (see MotherOfMonstersMainAction).
    def motherOfMonsters(f : Faction)(implicit w : AskWrapper) {
        val availableWhateleys = whateleyCardsAvailable(f).%(c =>
            f.power >= laviniaCost(f, c.cost, true) &&
            // Don't show recruitment option if the unit is already on the map under our control
            f.units.find(u => u.uclass == c.unit && u.region.inPlay).none)
        if (controlsLavinia(f) && (motherOfMonstersCards(f).any && f.hired.not ||
            availableWhateleys.any))
            + MotherOfMonstersMainAction(f)
    }

    def doomDone(f : Faction, blockDone : Boolean = false)(implicit w : AskWrapper) {
        if (f.has(GhatanotoaIGOO) && f.upgrades.has(ExecrationOfMu).not) {
            val gatesOnMap = f.allGates.onMapOrMoon.num
            val cultistsOnMap = f.units.%(u => u.region.onMapOrMoon && u.uclass.utype == Cultist).num
            if (gatesOnMap + cultistsOnMap < 6) {
                f.upgrades :+= ExecrationOfMu
                f.log("gained", ExecrationOfMu.styled(f), "for", GhatanotoaIGOO.styled(f), "(" + (gatesOnMap + cultistsOnMap) + " Gates + Cultists on map)")
            }
        }

        val hasInnsmouth = f.has(TheInnsmouthLook) && !f.oncePerGame.has(TheInnsmouthLook) && f.has(FatherDagon) && f.allInPlay.%(_.uclass.asAcolyte).any && !f.oncePerTurn.has(TheInnsmouthLook)
        if (hasInnsmouth)
            + InnsmouthLookDoomAction(f)

        val yigOwner = factions.but(f).find(yf => yf.has(MessengerOfYig) && !yf.oncePerGame.has(MessengerOfYig) && yf.has(Yig))
        // Messenger of Yig: a responder with 0 Power can't donate, so it's an automatic refuse (Yig owner gains 1 Doom)
        if (yigOwner.isDefined && !f.oncePerTurn.has(MessengerOfYig) && f.power <= 0) {
            yigOwner.get.doom += 1
            f.oncePerTurn :+= MessengerOfYig
            log("Yig Messenger".styled("nt"), "-", f.full, "had no power to donate,", yigOwner.get.full, "gained", 1.doom)
        }
        val hasMessenger = yigOwner.isDefined && !f.oncePerTurn.has(MessengerOfYig)
        if (hasMessenger)
            + MessengerOfYigDoomAction(f, yigOwner.get)

        // Sphinx Worshippers (SW) — Ceaseless Hunger is a MANDATORY doom action: it is shown as a
        // button ("Ceaseless Hunger - Mandatory") and blocks the Done button until resolved, but
        // SW may take other doom actions (rituals, hires, loyalty, Starvation) first. This mirrors
        // the Innsmouth-Look / Messenger-of-Yig gating above. Starvation is an OPTIONAL doom button
        // surfaced alongside it (previously a forced post-sacrifice step).
        val hasSWHunger = f == SW && swHunger > 0 && !swHungerSacrificeDoneThisDoom
        if (hasSWHunger)
            + SWCeaselessHungerDoomAction(f)
        if (f == SW && SW.can(Starvation) && swHunger > 0 && !swStarvationDoneThisDoom)
            + SWStarvationUseAction(f)

        if (!hasInnsmouth && !hasMessenger && !hasSWHunger && !blockDone)
            + DoomDoneAction(f)
    }

    def perform(action : Action, soft : VoidGuard)(implicit game : Game) : Continue = action @@ {
        // INIT
        case StartAction =>
            log("Options", options./(_.toString.hh).mkString(" "))

            if (options.has(GateDiplomacy)) {
                setup.foreach { f =>
                    f.plans ++= $(
                        GateDiplomacyPrompt,
                        GateDiplomacySkipAbandon,
                        GateDiplomacyCling,
                        GateDiplomacyOnlyManual,
                    )

                    // Bots default to Cling: never abandon a gate (and protect the
                    // gate keeper from capture). Humans keep the prompt and can
                    // switch to "Cling to the gates" in the Commands menu.
                    if (options.has(QuickGame) || botFactions.has(f))
                        f.commands :+= GateDiplomacyCling
                    else
                        f.commands :+= GateDiplomacyPrompt
                }
            }

            if (options.has(HighPriests)) {
                setup.foreach { f =>
                    // Factions that cannot recruit a High Priest (BB, FB) skip HP card and unit
                    if (f.canRecruitHP) {
                        f.loyaltyCards = f.loyaltyCards :+ HighPriestCard

                        // TT: pool is always 3 HPs regardless of expansion — HP already in allUnits
                        if (f != TT)
                            f.units :+= new UnitFigure(f, HighPriest, 1, f.reserve)
                    }
                }
            }

            SetupFactionsAction

        case SetupFactionsAction if setup.forall(f => starting.contains(f) || board.starting(f).none) =>
            PlayOrderAction

        case SetupFactionsAction =>
            // ── FACTION SETUP / PLACEMENT (SEATING) ORDER ────────────────────
            // Setup placement order is NOT a hardcoded list. Each pass picks the
            // still-unplaced faction with the FEWEST legal starting regions
            // (`minBy(board.starting(_).num)`), so the most-constrained factions
            // seat first and the least-constrained seat last. Because
            // `board.starting(OW) == regions` (Opener of the Way may start in ANY
            // region — see Map.scala), OW always has the most options and is
            // therefore ALWAYS the last faction to place during setup.
            //
            // Canonical / intended setup-seating tail (newest homebrew factions
            // included), placing in this left-to-right order, OW last:
            //     … standard factions … -> Progenitus -> Faceless Blight (FBE) -> Opener of the Way (OW)
            //
            // Notes (per master-task owner decision 2026-06-10):
            //   • Progenitus and Faceless Blight (FBE) are planned homebrew
            //     factions that are NOT yet in this build. When added, FBE seats
            //     immediately AFTER Progenitus and immediately BEFORE OW; only OW
            //     ever places after FBE.
            //   • Until Progenitus exists, FBE falls back to the second-to-last
            //     seat (directly before OW).
            //   • More factions may be inserted between Progenitus and FBE later;
            //     OW remaining last is the only fixed invariant. Update this list
            //     when new homebrew setup-seating factions are wired in.
            val unplaced = setup.%!(starting.contains).%(f => board.starting(f).any)
            if (unplaced.none)
                return PlayOrderAction
            // OW always seats last; FBE always seats second-to-last (§1.6).
            val f = unplaced.minBy(f => if (f == OW) Int.MaxValue else if (f == FBE) Int.MaxValue - 1 else board.starting(f).num)

            /*
            if (f == CC)
            areas.foreach { r =>
                var destinations = board.connected(r)

                destinations = destinations ++ destinations.flatMap(board.connected)

                destinations = destinations.distinct//.but(region).diff(destinations)

                log("From " + r, "cant fly to " + areas.diff(destinations).mkString(", "))
            }
            */

            // FBE setup area restriction (§1.6): any area NOT adjacent to any enemy
            // start area (includes faction-glyph areas of absent factions).
            val legalAreas = if (f == FBE) {
                val enemyStarts = starting.values.$.%(_.glyph.onMap)
                val adjacentToEnemy = enemyStarts./~(board.connected).distinct
                val allAreas = board.regions.diff(enemyStarts).diff(adjacentToEnemy)
                // Fallback (§2.0a): if no area qualifies, use all regions minus taken.
                if (allAreas.any) allAreas else board.regions.diff(enemyStarts)
            }
            else {
                // Dreamlands: The Ancients may not set up in a Citadel Area.
                val all = if (f == AN && board.isDreamlandsMap) board.starting(f).diff(DreamlandsExpansion.citadels) else board.starting(f)
                val base = all.diff(starting.values.$)
                if (base.any) base else all
            }

            Ask(f).each(legalAreas)(r => StartingRegionAction(f, r).as(r)(f, "starts in"))

        case StartingRegionAction(f, r) =>
            starting += f -> r
            f.log("places its starting region glyph in", r)

            // TT with HP expansion: 5 Acolytes + 1 High Priest. All others: 6 Acolytes.
            if (f == TT && options.has(HighPriests)) {
                1.to(5).foreach(_ => f.place(Acolyte, r))
                f.place(HighPriest, r)
                f.log(f.full, "automatically starts with a", HighPriest.styled(f), "(High Priests expansion)")
                initHighPriestPlans(f)
            } else {
                1.to(6).foreach(_ => f.place(Acolyte, r))
            }
            f.at(r).one(Acolyte).onGate = true

            // Temp starting setup (for debug)
            // if (f.has(Immortal)) {
            //     f.place(Cthulhu, r)
            //     f.satisfy(FirstDoomPhase, "Debug")
            //     f.satisfy(KillDevour1, "Debug")
            //     f.satisfy(KillDevour2, "Debug")
            //     f.satisfy(AwakenCthulhu, "Debug")
            //     f.satisfy(OceanGates, "Debug")
            //     f.satisfy(FiveSpellbooks, "Debug")
            // }

            gates :+= r

            f.gates :+= r

            f.log("started in", r)

            SetupFactionsAction

        case PowerGatherAction(last) =>
            fbeActionInProgress = false
            // [2026-05-24] Guard the whole power-calc / per-turn-reset / log
            // block so it only fires on FIRST entry. The TS Shepherd of the
            // Crypt re-enters PowerGatherAction via
            // Force(PowerGatherAction(game.pgrLastFaction)) after the
            // Shepherd phase completes — without this guard, that re-entry
            // doubled turn increment (skipping odd turns 3/5/7…), re-logged
            // POWER GATHER, re-computed power (effectively giving every
            // faction double power), and re-released captives. On re-entry
            // (shepherdDoneThisGather == true), we skip directly to
            // raise-to-half + triggers + AfterPowerGatherAction.
            if (!game.shepherdDoneThisGather) {
                turn += 1

                // Reset Gla'aki IGOO SBR tracking for the new turn
                reachedZeroPowerFirst = None

                // Reset Hagarg Ryonis Laziness SBR tracking for the new turn
                hagargReachedZeroPower = $

                // TB Behemoth: re-arm the 0-crossing latch for the new turn.
                tbBehemothZeroLatched = false

                // XSS Katabatic Winds: re-arm the 0-crossing latch for the new turn.
                xssKatabaticZeroLatched = false

                // Faceless Blight (FBE): re-arm Changeling Adherents for this Gather.
                fbeChangelingDoneThisGather = false

                // DGT (Tribulation): reset Martyr's Cry guard for this Gather Power.
                // Rampage guard is NOT reset here to prevent re-entry during the same Gather Power.
                dgtMartyrsCryDoneThisGather = false

                factions.foreach { f =>
                    f.oncePerTurn = $
                    f.ignorePerTurn = $
                }

                log(CthulhuWarsSolo.DoubleLine)
                log("POWER GATHER")

            // Library at Celaeno: discard all Silence Tokens before power is gathered
            if (board.isLibraryMap) {
                factions.foreach { f =>
                    if (silenceTokens.getOrElse(f, 0) > 0) {
                        silenceTokens = silenceTokens + (f -> 0)
                        f.log("discarded", "Silence Token".styled("lb"))
                    }
                }
            }

            // DGT per-gather-phase reset
            if (setup.has(DGT))
                dgtMartyrsCryDoneThisGather = false

            log(CthulhuWarsSolo.DoubleLine)
            log("POWER GATHER")
            factions.foreach { f =>
                val hibernate = f.power
                // Only a faction that actually Hibernated kept its Power on purpose.
                // Anything else carrying Power in is leftover, and must not be logged
                // as "hibernate" (TB has no Hibernate and was being mislabelled).
                val wasHibernating = f.hibernating
                // Ghatanothoa IGOO: mummified cultists produce no Power during Gather Power
                // Exclude mummified AND parasitized cultists from power calc
                // Parasitized cultists generate power for their ORIGINAL faction, not insect owner
                // Thousand Writhing Maws: TB's Cadavolytes and Tentacles generate no Power during Gather
                val ownCultists = f.cultists.%(u => !mummifiedCultists.has(u.ref) && u.uclass != MindParasiteCultist && !(f == TB && (u.uclass == Cadavolyte || u.uclass == Tentacle))).num
                // Add parasitized cultists that originally belonged to this faction
                val parasitizedForMe = factions./~(e => e.units.%(u => u.uclass == MindParasiteCultist && u.region.onMap && mindParasiteOriginalFaction.get(u.ref).has(f))).num
                val cultists = ownCultists + parasitizedForMe
                val allCaptured = factions./~(w => w.at(f.prison)).num
                // Tombstalker (TS) Green Decay: captured enemy cultists give ES instead of power (requires Gla'aki awakened)
                val greenDecayCultists = if (f == TS && factions.has(TS) && TS.can(GreenDecay) && TS.has(Glaaki))
                    factions./~(w => w.at(f.prison)).%(_.cultist).num
                else 0
                // Gla'aki IGOO Green Decay: captured enemy cultists give ES instead of power
                val glaakiIGOOGreenDecayCultists = if (f.can(GlaakiGreenDecay) && f.has(GlaakiIGOO))
                    factions./~(w => w.at(f.prison)).%(_.cultist).num
                else 0
                // TT Soulless: TT's captured cultists provide 0 Power to their captors
                val soullessCultists = if (factions.has(TT) && TT.can(Soulless))
                    factions./~(w => w.at(f.prison)).%(u => u.faction == TT && u.cultist).num
                else 0
                val captured = allCaptured - greenDecayCultists - glaakiIGOOGreenDecayCultists - soullessCultists
                // Sacrament of Flesh (§1.8): snapshot the exact count that is about to
                // produce Power for TI this Gather Power — the universal release step
                // later in this same PowerGatherAction empties TI.prison right after,
                // so this must be captured here, not re-derived from prison afterward.
                if (f == TI) tiSacramentSpared = captured
                // Disaster Looms (Bloated Woman spellbook): Gates earn 1 ES instead of 2 Power
                val disasterLooms = f.can(DisasterLooms)
                val yogGateSuppressed = f.unitGate.any && f.unitGate.exists(u => ElderThingMindControl.suppresses(u))
                val yogGateCount = f.unitGate.any.??(if (yogGateSuppressed) 0 else 1)
                val ownGates = if (disasterLooms) 0 else f.gates.num + yogGateCount
                val disasterLoomsGates = if (disasterLooms) f.gates.num + yogGateCount else 0
                // Colour Out of Space (CS) Chromatic Perversion: any faction's Gate that is a
                // Prismatic Well yields 3 Power total (not 2). Each well-gate is already counted
                // once in ownGates*2 (=2); add +1 each to make it 3. Applies to whichever faction
                // controls the well-gate. Suppressed under Disaster Looms (which zeroes ownGates).
                // (well Power comes from faction-values/cs.json PrismaticWell.gatherPower; the extra over a normal Gate's 2)
                val csWellGateCount = if (disasterLooms || !factions.has(CS)) 0 else f.gates.%(r => csPrismaticWellRegions.has(r)).num
                val csWellGates = csWellGateCount * (CSValues.PrismaticWell_gatherPower - 2)
                // Colour Out of Space (CS): a GOO acting as a Gate (e.g. Opener of the Way's
                // Yog-Sothoth, held in unitGate — not a real gate, so it never enters
                // csPrismaticWellRegions) also becomes a Prismatic Well when a live Luminous
                // Globule shares its region, yielding 3 Power total. The unit-Gate's base 2 is
                // already counted via yogGateCount in ownGates; add +1 here. Suppressed under
                // Disaster Looms and when the unit-Gate is mind-controlled (matches yogGateCount).
                val csUnitGateWell = (!disasterLooms && factions.has(CS) && !yogGateSuppressed &&
                    f.unitGate.exists(u => CS.at(u.region).%(_.uclass == LuminousGlobule).not(Zeroed).any)).??(CSValues.PrismaticWell_gatherPower - 2)
                val oceanGates = (f.can(YhaNthlei) && f.has(Cthulhu)).??(f.enemies./(f => f.allGates.%(_.glyph == Ocean).num).sum)
                val darkYoungs = f.can(RedSign).??(f.all(DarkYoung).num)
                val feast = f.has(Feast).??(desecrated.%(r => f.at(r).any).num)
                val abandoned = abandonedGates.num
                var worship = 0

                if (f.can(WorshipServices) && !options.has(ANAlternateSpellbooks))
                    f.enemies.foreach { e =>
                        areas.%(cathedrals.contains).%(e.gates.has).some.foreach { l => worship += l.num }
                    }
                else
                if (factions.%(_.can(WorshipServices)).num > 0 && !options.has(ANAlternateSpellbooks))
                    areas.%(cathedrals.contains).%(f.gates.has).some.foreach { l => worship += l.num }

                // Firstborn (FB): grant +1 power during Gather Power if the High Priests game option is enabled
                val fbHPBonus = (f == FB && options.has(HighPriests)).??(1)

                // Thousand Writhing Maws: TB gains +1 Power per Area containing a Tentacle
                val tbTentacleAreas = (f == TB).??(f.onMap(Tentacle)./(_.region).distinct.num)

                val bbCats = if (f == BB) f.allInPlay.%(u => u.uclass.utype == Monster).num else 0
                val bbHP = if (f == BB && options.has(HighPriests)) 1 else 0

                // The Invasion (TI): a Lord's Shadow held as an ADDITIONAL gate (a
                // Controlled Gate shares its Area, §1.2) yields 2 Power like a gate, on
                // top of that Area's own gate already in ownGates. Default-TI-controlled
                // Shadows are in TI.gates and already counted in ownGates. Guarded → 0.
                val tiShadowPower = tiShadowAdditionalGates(f) * 2

                // Yuggoth Phase 5 — Pyramid Power: Controlled Gates in Green Pyramid Areas
                // yield +1 Power (3 total = 2 base + 1 Pyramid bonus). Yog-Sothoth acting
                // as a gate in a Green Pyramid Area also gets +1. Suppressed under Disaster Looms.
                val pyramidGateCount = if (disasterLooms || !board.isYuggothMap) 0 else (f.gates ++ tiShadowAdditionalRegions(f)).%(r => board.greenPyramidRegions.has(r)).num
                val pyramidYogBonus = (!disasterLooms && board.isYuggothMap && !yogGateSuppressed &&
                    f.unitGate.exists(u => board.greenPyramidRegions.has(u.region))).??(1)
                val pyramidPower = pyramidGateCount + pyramidYogBonus

                f.power = hibernate + ownGates * 2 + csWellGates + csUnitGateWell + tiShadowPower + pyramidPower + abandoned + cultists + captured + oceanGates + darkYoungs + feast + worship + fbHPBonus + tbTentacleAreas + bbCats + bbHP
                f.hibernating = false

                val fromHibernate = (hibernate > 0).?(hibernate.styled("region") + (wasHibernating.?(" hibernate").|(" carried over")))
                val fromGates = (ownGates > 0).?((("2 x " + ownGates).styled("region") + " gate".s(ownGates)))
                val fromAbandoned = (abandoned > 0).?(abandoned.styled("region") + " abandoned")
                val fromCultist = (cultists > 0).?(cultists.styled("region") + " cultist".s(cultists))
                val fromCaptured = (captured > 0).?(captured.styled("region") + " captured")
                val fromTiShadow = (tiShadowPower > 0).?(tiShadowAdditionalGates(f).styled("region") + " Lord's Shadow".s(tiShadowAdditionalGates(f)) + " taken over")
                val fromGreenDecay = (greenDecayCultists > 0).?(greenDecayCultists.styled("region") + " captured cultist".s(greenDecayCultists) + " → " + greenDecayCultists.es + " (Green Decay)")
                val fromGlaakiIGOOGreenDecay = (glaakiIGOOGreenDecayCultists > 0).?(glaakiIGOOGreenDecayCultists.styled("region") + " captured cultist".s(glaakiIGOOGreenDecayCultists) + " → " + glaakiIGOOGreenDecayCultists.es + " (Green Decay)")
                val fromYhaNthlei = (oceanGates > 0).?(oceanGates.styled("region") + " enemy controlled ocean gate".s(oceanGates))
                val fromDarkYoungs = (darkYoungs > 0).?(darkYoungs.styled("region") + " Dark Young".s(darkYoungs))
                val fromFeast = (feast > 0).?(feast.styled("region") + " desecrated")
                val fromWorship = (worship > 0).?(worship.styled("region") + " cathedral".s(worship))
                // Firstborn (FB): log line for the High Priest power bonus
                val fromFBHP = (fbHPBonus > 0).?(fbHPBonus.styled("region") + " High Priest bonus")
                // Thousand Writhing Maws: +1 Power per Area containing Tentacle
                val fromTBTentacles = (tbTentacleAreas > 0).?(tbTentacleAreas.styled("region") + " Tentacle area".s(tbTentacleAreas))
                val fromBBCats = (bbCats > 0).?(bbCats.styled("region") + " Cat".s(bbCats))
                val fromBBHP = (bbHP > 0).?(bbHP.styled("region") + " High Priest Bonus")
                // Colour Out of Space (CS): log the +1-per-Prismatic-Well bonus (each well-gate = 3 Power total)
                val fromWells = (csWellGates > 0).?(csWellGateCount.styled("region") + " Prismatic Well".s(csWellGateCount) + " (+" + (CSValues.PrismaticWell_gatherPower - 2) + " each → " + CSValues.PrismaticWell_gatherPower + " Power)")
                // Colour Out of Space (CS): log the +1 when a GOO unit-Gate (Yog-Sothoth) sits on a Prismatic Well
                val fromUnitGateWell = (csUnitGateWell > 0).?(1.styled("region") + " Prismatic Well gate (+" + csUnitGateWell + " → " + CSValues.PrismaticWell_gatherPower + " Power)")
                // Yuggoth Phase 5 — Pyramid Power: log +1 Power per Green Pyramid gate
                val fromPyramid = (pyramidPower > 0).?(pyramidPower.styled("region") + " Green Pyramid gate".s(pyramidPower) + " (+1 each → 3 Power)")

                f.log(if (f == BB) "gained" else "got", f.power.power, "(" + $(fromHibernate, fromGates, fromWells, fromUnitGateWell, fromPyramid, fromAbandoned, fromCultist, fromCaptured, fromTiShadow, fromYhaNthlei, fromDarkYoungs, fromFeast, fromWorship, fromFBHP, fromTBTentacles, fromBBCats, fromBBHP).flatten.mkString(" + ") + ")")

                if (greenDecayCultists > 0) {
                    f.log("Green Decay".styled("nt") + ":", greenDecayCultists, "captured " + "cultist".s(greenDecayCultists), "→", greenDecayCultists.es, "(not power)")
                    f.takeES(greenDecayCultists)
                }

                // Gla'aki IGOO Green Decay: captured enemy cultists give ES instead of power
                if (glaakiIGOOGreenDecayCultists > 0) {
                    f.log("Green Decay".styled("nt") + ":", glaakiIGOOGreenDecayCultists, "captured " + "cultist".s(glaakiIGOOGreenDecayCultists), "→", glaakiIGOOGreenDecayCultists.es, "(not power)")
                    f.takeES(glaakiIGOOGreenDecayCultists)
                }

                // TT Soulless: log blocked power from TT's captured cultists
                if (soullessCultists > 0)
                    f.log("power from" , soullessCultists, "captured " + "cultist".s(soullessCultists) + " blocked by", Soulless.styled(TT))

                // Disaster Looms: gates earn ES instead of Power
                if (disasterLoomsGates > 0) {
                    f.takeES(disasterLoomsGates)
                    f.log("Disaster Looms".styled("nt") + ":", disasterLoomsGates, "gate".s(disasterLoomsGates), "→", disasterLoomsGates.es, "(instead of Power)")
                }

                // Brown Jenkin: Loathsome Titter — bonus Power if BJ is at enemy-controlled gate
                if (f.loyaltyCards.has(BrownJenkinCard)) {
                    f.allInPlay.%(_.uclass == BrownJenkin).foreach { bj =>
                        val r = bj.region
                        val enemyGateOwner = factions.but(f).find(_.gates.has(r))
                        enemyGateOwner.foreach { _ =>
                            // Card: "+1 more power for each enemy Cultist in the area" — ALL enemies
                            val enemyCultists = factions.but(f)./~(_.at(r).%(_.uclass.utype == Cultist)).num
                            val bonus = 2 + enemyCultists
                            f.power += bonus
                            f.log("rose to", f.power.power, "(" + bonus.power, "from", "Brown Jenkin's Loathsome Titter".styled("nt"), "in", r.toString + ")")
                        }
                    }
                }

                // Great Race of Yith: Possession — +1 Power per captive during Gather Power
                if (f.loyaltyCards.has(GreatRaceOfYithCard) && f.allInPlay.%(_.uclass == GreatRaceOfYith).any) {
                    val groyBonus = allCaptured
                    if (groyBonus > 0) {
                        f.power += groyBonus
                        f.log("rose to", f.power.power, "(" + groyBonus.power, "from", "Great Race of Yith's Possession".styled("nt"), "(" + groyBonus, "captive".s(groyBonus) + "))")
                    }
                }


                // Defilers Court (DC): Depravity (+1 Sin per DC Acolyte on map) + Bacchanal
                // (+1 Power +1 Sin while Y'Golonac in play).
                // Per guide §1.5.2 + §2.6: Acolytes only (Husks/Prophets are Monsters).
                if (f == DC) {
                    val dcAcolytes = f.onMap(Acolyte).num
                    if (dcAcolytes > 0) {
                        // HB Fix 96: clamp to dcSinCap = 2 * ritualMarker
                        val gained = grantDCSin(dcAcolytes)
                        if (gained > 0)
                            f.log("Depravity: gained", gained.toString.styled("dc"), "Sin (now", dcSin.toString.styled("dc") + ")")
                        if (gained < dcAcolytes)
                            f.log("Depravity: Sin capped at", dcSinCap.toString.styled("dc"), "(2 × Ritual Marker " + dcRitualMarkerPosition + ")")
                    }
                    val ygolonacInPlay = f.allInPlay.%(_.uclass == YgolonacDC).any
                    if (ygolonacInPlay) {
                        f.power += 1
                        // HB Fix 96: clamp Sin portion only; Power grant is unaffected
                        val gained = grantDCSin(1)
                        if (gained > 0)
                            f.log("Bacchanal: gained", 1.power, "and", "1".styled("dc"), "Sin (Y'Golonac in play)")
                        else
                            f.log("Bacchanal: gained", 1.power, "(Sin at cap", dcSinCap.toString.styled("dc") + ")")
                    }
                }

                // Xyrious Storm (XSS) Torrential Downpour (Gather Power, §1.10 SB6):
                // Gain 1 Power if you have Amphibian Crawlers in BOTH a Land Area AND a Sea Area.
                // Gain +1 additional Power for each of those Amphibian Crawler Areas that
                // contain an Enemy-Controlled Gate.
                if (f == XSS && f.can(TorrentialDownpour)) {
                    val crawlers = f.onMap(AmphibianCrawler)
                    val crawlerRegions = crawlers./(_.region).distinct
                    val crawlersInLand = crawlerRegions.%(_.glyph != Ocean).any
                    val crawlersInSea = crawlerRegions.%(_.glyph == Ocean).any
                    if (crawlersInLand && crawlersInSea) {
                        // Base: 1 Power for having Crawlers in both Land and Sea
                        var bonus = 1
                        // v18 text: "+1 additional Power for each of those Units at
                        // Enemy Controlled Gates" — per Crawler, not per Area.
                        val crawlersAtEnemyGates = crawlers.%(u =>
                            factions.but(f).exists(e => e.gates.has(u.region))).num
                        bonus += crawlersAtEnemyGates
                        f.power += bonus
                        f.log(TorrentialDownpour.styled(XSS) + ": gained", bonus.power,
                            "(Crawlers in Land + Sea" + (crawlersAtEnemyGates > 0).??(", " + crawlersAtEnemyGates + " at enemy gate" + (crawlersAtEnemyGates > 1).??("s")) + ")")
                    }
                }

                // 2026-06-06 Fix 75 (Fix 2): SL with permanent DC bundle gets
                // Depravity (+1 Sin per SL Acolyte on map) into its own Sin
                // pool slSin. Separate tracker from DC's.
                if (f == SL && slPermanentBorrowed.has(Depravity)) {
                    val slAcolytes = f.onMap(Acolyte).num
                    if (slAcolytes > 0) {
                        slSin += slAcolytes
                        f.log("Depravity (via Ancient Sorcery): gained", slAcolytes.toString.styled("dc"),
                            "Sin (now", slSin.toString.styled("dc") + ")")
                    }
                }
            }

            // Gla'aki IGOO Tomb Herd: BEFORE captured cultists returned, gain power = pool cultists count
            factions.foreach { f =>
                if (f.has(GlaakiIGOO)) {
                    val poolCultists = f.pool.%(_.uclass.utype == Cultist).num
                    if (poolCultists > 0) {
                        f.power += poolCultists
                        f.log("rose to", f.power.power, "(" + poolCultists.power, "from", "Gla'aki's Tomb Herd".styled("nt"), "(" + poolCultists, "cultist".s(poolCultists), "in pool))")
                    }
                }
            }

            // DGT Rampage: BEFORE releasing captured cultists, DGT may sacrifice one enemy Cultist
            // to flip Black Rider to God's Scale (once only). Offered only if DGT has Black Rider
            // (not yet flipped) and at least one captured enemy Cultist. The sacrificed cultist is
            // eliminated here (returned to owner's pool) so the normal release loop skips it.
            if (setup.has(DGT) && DGT.has(BlackRider) && !DGT.has(GodsScale) && !dgtRampageOfferedThisGather) {
                val capturedCultists = factions./~(_.at(DGT.prison)).%(_.cultist)
                if (capturedCultists.any) {
                    dgtRampageOfferedThisGather = true
                    return Force(RampageCheckAction(DGT, last))
                }
            }

            // Tribulation v16 (TRB) Black Rider: BEFORE releasing captured cultists, TRB may
            // sacrifice one enemy Cultist to flip The Black Rider (once only) and gain 1 Elder
            // Sign. Same shape as DGT's Rampage above, but a separate, unrelated faction/design —
            // own guard flag, own flip tracking (trbFlipped), own action case class.
            if (setup.has(TRB) && TRB.has(TRBBlackRider) && !trbFlipped.contains(TRBBlackRider) && !trbBlackRiderOfferedThisGather) {
                val trbCapturedCultists = factions./~(_.at(TRB.prison)).%(_.cultist)
                if (trbCapturedCultists.any) {
                    trbBlackRiderOfferedThisGather = true
                    return Force(TRBBlackRiderSacrificeCheckAction(TRB, last))
                }
            }

            // Sphinx Worshippers (SW) — Convert the faithless: mummified enemy monsters are
            // returned to their original owner's pool during Gather Power.
            if (setup.has(SW) && swMummified.any)
                SWExpansion.returnMummified()

            factions.foreach { f =>
                // Dreamlands: a Zoog caught with Capture Monster goes back out of play too.
                val captured = factions./~(_.at(f.prison)) ++ board.isDreamlandsMap.??(ZoogFaction.at(f.prison))

                if (captured.any) {
                    captured.foreach(eliminate)

                    // Log release — split Soulless-blocked TT cultists out for clarity
                    val soullessReleased = (factions.has(TT) && TT.can(Soulless)).??(captured.%(u => u.faction == TT && u.cultist))
                    val otherReleased = captured.diff(soullessReleased)
                    if (soullessReleased.any)
                        f.log("released", soullessReleased.mkString(", "), "(Soulless: provided no power)")
                    if (otherReleased.any)
                        f.log("released", otherReleased.mkString(", "))
                }
            }
            } // end of `if (!shepherdDoneThisGather)` — closes the initial-entry guard

            // TS Shepherd of the Crypt: must run BEFORE raise-to-half.
            // Gather Power ordering: power calc → Shepherd → raise-to-half → triggers → AfterPowerGatherAction (MaoCeremony).
            // Nothing should grant power AFTER raise-to-half.
            // [2026-05-23] Guarded by !shepherdDoneThisGather so the re-entry
            // path from TSExpansion.TSShepherdGatherAction (after Shepherd
            // completes) doesn't loop. `last` is stashed into TSExpansion so
            // the re-entry can rebuild PowerGatherAction(last). See FactionTS.scala.
            if (factions.has(TS) && TS.onMap(Glaaki).any && TS.onMap(TombHerd).any && !game.shepherdDoneThisGather) {
                val replayBlocksShepherd = nextReplayActionHint.exists(h => !h.startsWith("TSShepherdGather"))
                if (replayBlocksShepherd) {
                    // noop
                } else if (ElderThingMindControl.suppresses(TS.onMap(Glaaki).head)) {
                    TS.log("Shepherd of the Crypt".styled("nt"), "blocked by", "Elder Thing".styled("nt"))
                } else {
                    val regions = areas.nex.%(r => TS.at(r, TombHerd).any)
                    if (regions.any) {
                        game.pgrLastFaction = last
                        return Force(TSShepherdGatherPhaseAction(TS, regions))
                    }
                }
            }

            val max = factions./(_.power).max
            val min = (max + 1) / 2

            if (min == 0) {
                log("Humanity won")

                return GameOver($)
            }

            factions.foreach { f =>
                if (f.power < min) {
                   f.log("power increased to", min.power)
                   f.power = min
                }

                f.active = true
            }

            gatherPowerPhase = true
            triggers()
            gatherPowerPhase = false

            AfterPowerGatherAction // Then(...)

        case TSShepherdDoneAction =>
            game.shepherdDoneThisGather = true

            val max = factions./(_.power).max
            val min = (max + 1) / 2

            if (min == 0) {
                log("Humanity won")
                return GameOver($)
            }

            factions.foreach { f =>
                if (f.power < min) {
                   f.log("power increased to", min.power)
                   f.power = min
                }
                f.active = true
            }

            gatherPowerPhase = true
            triggers()
            gatherPowerPhase = false

            AfterPowerGatherAction

        // AfterPowerGatherAction runs AFTER raise-to-half.
        // MaoCeremony MUST be after raise-to-half — do not move it before.
        case AfterPowerGatherAction =>
            game.shepherdDoneThisGather = false
            dgtRampageOfferedThisGather = false  // Reset for next Gather Power
            trbBlackRiderOfferedThisGather = false  // Reset for next Gather Power (TRB)

            factions.foreach { f =>
                if (f.want(MaoCeremony)) {
                    f.cultists.onMapOrMoon.some.foreach { l =>
                        return Ask(f).each(l)(c => MaoCeremonyAction(f, c.region, c.uclass)).add(MaoCeremonyDoneAction(f))
                    }
                }
            }

            factions.foreach(_.ignorePerInstant = $)

            BeforeFirstPlayerAction(factions)

        case BeforeFirstPlayerAction(l) =>
            val max = factions./(_.power).max
            val asks = l./~{ f =>
                implicit val asking = Asking(f)

                + GroupAction("Before First Player determination")

                if (f.power + 2 >= max && f.power <= f.enemies./(_.power).max)
                    if (f.onMap(HighPriest).any)
                        if (f.commands.has(UnspeakableOathOpportunityFirstPlayer) || f.commands.has(UnspeakableOathPrompt))
                            + SacrificeHighPriestPromptAction(f, BeforeFirstPlayerAction(factions)).as("Sacrifice", HighPriest.styled(f))("Unspeakable Oath".hl)

                f << [OW] { f =>
                    if (f.can(DragonAscending) && f.power < max)
                        + DragonAscendingAction(f, None, None, max, BeforeFirstPlayerAction(factions))
                }

                |(asking.ask).%(_.actions.%!(_.isInfo).any)./{ _
                    .add(NeedOk)
                    .add(OutOfTurnRefresh(BeforeFirstPlayerAction(l)))
                    .add(SacrificeHighPriestAllowedAction)
                    .group(" ")
                    .skip(BeforeFirstPlayerAction(l.but(f)))
                }
            }

            if (asks.any)
                MultiAsk(asks)
            else
                FirstPlayerDeterminationAction // Then(...)

        case DoomPhaseAction | DoomPhaseAfterDecayAction =>
            doomPhase = true

            // The Watcher: if already Awake, it Decays before anything else in the Doom Phase.
            if (action == DoomPhaseAction && board.isYuggothMap) {
                watcherEliminatedThisDoom = false  // I5 latch: fresh Doom Phase
                watcherDecayAtEnd = watcherAsleep.not && replayNext().exists {
                    case WatcherDecayRollAction(_, DoomPhaseAfterDecayAction) => false
                    case _ => true
                }
                if (watcherAsleep.not && watcherDecayAtEnd.not)
                    return RollD6(_ => "The Watcher — Decay roll", roll => WatcherDecayRollAction(roll, DoomPhaseAfterDecayAction))
            }

            fbeActionInProgress = false
            fbeFeastDeaths = $
            dcSatiateCaptureFactions = $

            // The Invasion (TI): Baphomet's Combat bonus is "this Action Phase" only, so
            // it is spent once the Doom Phase begins. Clearing here (not just at the next
            // Action Phase) means the faction card shows "(-)" throughout the Doom Phase.
            tiElderSignValuesThisActionPhase = $

            // Oct 2026: snapshot doom values for Watcher 12-doom crossing detection
            watcherPrevDoomValues = factions.map(f => f -> f.doom).toMap

            // The Invasion (TI): count Doom Phases so Spellbook Requirement 2 can fire
            // at the second one (§1.9/§3.12). The award itself (and "all other players
            // lose 1 Doom") is applied in TIExpansion.triggers() once this reaches 2, so
            // it routes through the normal Requirement→spellbook-offer flow. Guarded.
            if (factions.has(TI)) {
                tiDoomPhaseCount += 1
                // Sacrament of Flesh (§1.8): re-arm the forced removal for this Doom Phase.
                tiSacramentDoneThisDoom = false
            }

            // Sphinx Worshippers (SW): re-arm the mandatory Ceaseless Hunger sacrifice and the
            // optional Starvation ritual for this Doom Phase.
            if (factions.has(SW)) {
                swHungerSacrificeDoneThisDoom = false
                swStarvationDoneThisDoom = false
            }

            // Library at Celaeno: distribute Silence Tokens at start of Doom Phase
            if (board.isLibraryMap) {
                factions.foreach { f =>
                    val max = board.silenceTokenMax(f)
                    val current = silenceTokens.getOrElse(f, 0)
                    if (current < max) {
                        silenceTokens = silenceTokens + (f -> (current + 1))
                        f.log("received", "Silence Token".styled("lb"))
                    }
                }
                // Auto-flip Library Tomes face-up at Doom Phase start
                tomeFaceUp = tomeFaceUp + (TomeGuardian -> true) + (TomeLarvae -> true) + (TomeYr -> true)
            }

            factions.foreach { f =>
                // Round 8 Bug 40: also check facedown state for IGOO spellbooks
                val brood = f.enemies.%(e => e.has(TheBrood) && !e.oncePerGame.has(TheBrood))
                val yogDoomSuppressed = f.unitGate.exists(u => ElderThingMindControl.suppresses(u))
                // BB.moon is ONE controlled gate for BB and is already in f.gates
                // (added in FactionBB), so it counts here exactly once — as a
                // controlled gate, for both power and doom. Do NOT append it again.
                // Yog-Sothoth (OW's unitGate) is an ADDITIONAL controlled gate and is
                // appended additively so it always counts, even when Yog stands in a
                // region OW already holds a physical gate in (matches upstream/HRF and
                // the power calc's yogGateCount).
                val gates = f.gates ++ (if (yogDoomSuppressed) $ else f.unitGate./(_.region))
                val valid = gates.%!(r => brood.exists(_.at(r)(Filth).any))

                // The Invasion (TI): a Lord's Shadow controlled by a faction AS AN
                // ADDITIONAL gate (a Controlled Gate shares its Area, §1.2) grants +1
                // Doom on top of that Area's own gate. The default-TI-controlled Shadow
                // is already in TI.gates and counted in `valid`. Guarded → 0 without TI.
                val tiShadowDoom = tiShadowAdditionalGates(f)

                // The Invasion (TI) — Eclipse (§1.10): while TI has this one-shot spellbook
                // armed, every OTHER faction gains no Doom from its Unit-Controlled Gates
                // this Doom Phase. The narrow carve-out (worth keeping so it isn't
                // simplified away later): Sleeper is still paid IF it is copying Eternal
                // Servitude specifically. Rituals and other non-gate Doom are separate code
                // paths and are unaffected. Guarded → never fires in a game without TI.
                val tiEclipsed = factions.has(TI) && tiEclipseArmed && f != TI &&
                    !(f == SL && SL.has(EternalServitude))
                // Eclipse only denies UNIT-Controlled Gates. Yog-Sothoth (unitGate) is itself
                // the Gate and a Lord's Shadow has no Controlling Unit, so both still pay.
                // Counted from the unitGate part of `valid` (same suppression/Filth filters).
                val yogDoom = if (yogDoomSuppressed) 0 else f.unitGate./(_.region).$.%!(r => brood.exists(_.at(r)(Filth).any)).num
                val unitControlledDoom = valid.num - yogDoom
                val eclipseDenied = if (tiEclipsed) unitControlledDoom else 0
                val gateDoom = valid.num + tiShadowDoom - eclipseDenied

                f.doom += gateDoom
                if (eclipseDenied > 0)
                    f.log("gained no Doom from Unit-Controlled Gates —", Eclipse.styled(TI))
                if (eclipseDenied == 0 || gateDoom > 0)
                    f.log("got", gateDoom.doom)

                if (f.loyaltyCards.has(GnorriCard)) {
                    val gnorriCount = f.all(Gnorri).num
                    if (gnorriCount >= 3) {
                        f.doom += 2
                        f.log("gained", 2.doom, "from", "Grottos".styled("neutral"), "(3 Gnorri in play)")
                    } else if (gnorriCount >= 2) {
                        f.doom += 1
                        f.log("gained", 1.doom, "from", "Grottos".styled("neutral"), "(2 Gnorri in play)")
                    }
                }

                if (f.has(Byatis) && f.allInPlay.%(_.uclass == Byatis).any) {
                    if (ElderThingMindControl.suppresses(f.goo(Byatis))) {
                        f.log(ToadOfBerkeley, "blocked by", "Elder Thing".styled("nt"))
                    } else {
                        val r = f.goo(Byatis).region
                        if (factionlike.but(f).exists(_.present(r)).not) {
                            f.log("gained", 1.es, "from", Byatis.styled(f), "and", ToadOfBerkeley)
                            f.takeES(1)
                        }
                    }
                }

                // Round 8 Bug 40: also check facedown state for IGOO spellbooks
                if (f.upgrades.has(TheRevelations) && !f.oncePerGame.has(TheRevelations)) {
                    f.enemies.foreach { e =>
                        e.takeES(1)
                        e.log("gained", 1.es, "from", TheRevelations.styled(f))
                    }
                }
            }

            // The Invasion (TI) — Eclipse is consumed here: it only suppressed the gate
            // income for the Doom Phase just awarded above. Disarm it now (the spellbook
            // itself stays used-forever via TI.oncePerGame, set when it was played).
            tiEclipseArmed = false

            log(CthulhuWarsSolo.DottedLine)
            showROAT()

            // Firstborn (FB) Bug fix Round 3: after doom is distributed at the start of the
            // doom phase, check FBMostDoomOrMoreGates so the requirement can be satisfied
            // immediately (not delayed until FB's next action-phase turn).
            FBExpansion.checkMostDoomOrGates()

            // DGT God's Scale: flip face-up at end of Doom Phase
            if (setup.has(DGT) && dgtGodsScaleFaceDown) {
                dgtGodsScaleFaceDown = false
                DGT.log(GodsScale.styled(DGT), "flipped face-up")
            }

            CheckSpellbooksAction(DoomNextPlayerAction(game.first))

        case ActionPhaseAction =>
            if (factions.%(_.doom >= 30).any || ritualTrack(ritualMarker) == 999)
                return GameOverPhaseAction

            doomPhase = false
            endActionPhasePrompts = false
            // The Invasion (TI): Baphomet's Combat = 4 + Doom earned from Elder Signs
            // THIS Action Phase (§1.8/§2.12). Reset the running list at the start of
            // every Action Phase; it is re-accumulated within the phase (see takeES
            // and RevealESAction). Also reset at the start of the Doom Phase so the
            // faction card shows "(-)" there.
            tiElderSignValuesThisActionPhase = $
            fbGhatoLastMoveOrigin = None
            fbeFeastDeaths = $
            fbeActionInProgress = true
            if (doomOrder.any)
                factions = doomOrder

            // Nuclear Chaos (Azathoth spellbook): flip back face-up at start of Action Phase
            factions.foreach { f =>
                if (f.oncePerGame.has(NuclearChaos) && f.upgrades.has(NuclearChaos)) {
                    f.oncePerGame = f.oncePerGame.but(NuclearChaos)
                }
            }

            // Whateley Clan theft limiting: clear theft tracking at start of Action Phase
            // so theft can happen again in the next Doom Phase
            whateleyCardsTheftThisDoom = Set()

            log(CthulhuWarsSolo.DoubleLine)
            log("Turn", turn)
            log("ACTIONS")

            round = 0

            // Recalculate active flags for all factions now that power has been gathered
            // in the Doom Phase. This ensures factions that passed in the previous action
            // phase (and had active=false) are correctly marked active if they now have power.
            factions.foreach { f =>
                f.active = (f.power > 0 || tiEternalServitudeApplies(f) || slEternalServitudeApplies(f)) && f.hibernating.not
            }

            // Watcher hook ONLY on Yuggoth maps: YuggothExpansion (its handler) is only
            // registered when board.isYuggothMap, so any other map hit a MatchError here.
            val afterWatcher = CheckSpellbooksAction(PreMainAction(game.first))
            Force(if (board.isYuggothMap) WatcherAttackPhaseStartAction(afterWatcher) else afterWatcher)

        case GameOverPhaseAction =>
            factions.%(_.needs(AnytimeGainElderSigns)).foreach { f =>
                f.satisfy(AnytimeGainElderSigns, "Anytime Spellbook", f.enemies.%(_.hasAllSB).num.upTo(3))
                return CheckSpellbooksAction(GameOverPhaseAction)
            }

            factions.%(_.es.any).foreach { f =>
                val sum = f.es./(_.value).sum
                f.log("revealed", f.es./(_.short).mkString(" "), "for", sum.doom)
                f.doom += sum
                f.revealed ++= f.es
                f.es = $
            }

            // Tombstalker (TS) Cursed Tomes: at final revelation, each face-down tome costs its holder 1 Doom
            // TS itself is exempt since tomes are their pool/resource, never a penalty for them
            if (ritualTrack(ritualMarker) != 999) {
                factions.%(f => f != TS).foreach { f =>
                    val faceDownCount = cursedTomesOwned.get(f).|(Nil).count { case (_, fd) => fd }
                    if (faceDownCount > 0) {
                        f.doom -= faceDownCount
                        f.log("lost", faceDownCount.doom, "from", faceDownCount, "face-down " + "Cursed Tome".s(faceDownCount).styled(TS))
                        val remaining = cursedTomesOwned.get(f).|(Nil).filter { case (_, fd) => !fd }
                        if (remaining.any)
                            cursedTomesOwned = cursedTomesOwned + (f -> remaining)
                        else
                            cursedTomesOwned = cursedTomesOwned - f
                    }
                }
            }

            val contenders = factions.%(_.hasAllSB)
            val winners = contenders.%(_.doom == contenders./(_.doom).max)

            if (winners.none)
                log("Humanity won")
            else
                log(winners.mkString(", "), "won")

            GameOver(winners)

        case FirstPlayerDeterminationAction =>
            val max = factions./(_.power).max
            val fs = factions.%(f => f.power == max)

            if (fs.num > 1) {
                Ask(game.first).each(fs)(f => FirstPlayerAction(game.first, f))
            }
            else {
                val old = game.first

                game.first = fs.only

                if (old != game.first)
                    game.first.log("became the first player")

                PlayOrderAction // Then(...)
            }

        case FirstPlayerAction(f, first) =>
            game.first = first

            if (f == first)
                f.log("decided to remain the first player")
            else
                f.log("chose", first, "as the first player")

            PlayOrderAction // Then(...)

        case PlayOrderAction =>
            game.first.satisfy(FirstPlayer, "Become First Player")

            val forward = setup.dropWhile(_ != game.first) ++ setup.takeWhile(_ != game.first)
            val backward = forward.take(1) ++ forward.drop(1).reverse

            Ask(game.first)
                .add(PlayDirectionAction(game.first, forward))
                .add(PlayDirectionAction(game.first, backward))

        case PlayDirectionAction(_, l) =>
            factions = l
            doomOrder = l

            log("Play order", factions.mkString(", "))

            // Reset Hagarg Subversion target at the start of each First Player Phase
            hagargSubversionTarget = None

            HagargSubversionPhaseAction // Then(...)

        case HagargSubversionPhaseAction =>
            // Hagarg Ryonis: Subversion — if any faction has Hagarg in play, they choose a target
            val hagargOwners = factions.filter(f => f.loyaltyCards.has(HagargRyonisCard) && f.allInPlay.exists(_.uclass == HagargRyonis))
            if (hagargOwners.any) {
                // For now, assume only one faction can have Hagarg (standard IGOO rules)
                val owner = hagargOwners.head
                Ask(owner).each(owner.enemies)(f => HagargSubversionChooseAction(owner, f))
            } else {
                // No Hagarg in play: proceed to Doom Phase start (or skip to Action Phase on turn 1)
                if (turn == 1)
                    ActionPhaseAction // Then(...)
                else
                    DoomPhaseStartAction
            }

        case HagargSubversionChooseAction(self, f) =>
            hagargSubversionTarget = Some(f)
            self.log("Subversion".styled("nt") + ":", HagargRyonis.styled(self), "targets", f)
            if (turn == 1)
                ActionPhaseAction // Then(...)
            else
                DoomPhaseStartAction

        case DoomPhaseStartAction =>
            log(CthulhuWarsSolo.DottedLine)
            log("DOOM PHASE")

            // Clear moonbeast placed-this-doom tracker at start of doom phase
            moonbeastPlacedThisDoom = Set()

            // Ghatanothoa IGOO: un-mummify all cultists at Doom Phase
            if (mummifiedCultists.any) {
                mummifiedCultists = $
                log("Mummify".styled("nt") + ": all mummified cultists are freed at Doom Phase")
            }

            factions.foreach(f => f.satisfyIf(FirstDoomPhase, "The first Doom phase", turn == 2))
            factions.foreach(f => f.satisfyIf(FiveSpellbooks, "Have five spellbooks", f.unfulfilled.num == 1))

            // Moonbeast: return blocking moonbeasts from spellbooks to the map at the START
            // of the Doom phase, before anyone's turn. Only for live play — replaying an
            // existing game keeps its recorded end-of-doom return so old game logs stay valid.
            // moonbeastPlacedThisDoom was just cleared above, so every blocked spellbook qualifies;
            // moonbeasts placed during this same Doom phase are added afterward and so wait for next Doom.
            // Oct 2026: Watcher wake check moved to END of Doom Phase (after decay)
            val afterDoomStart : Action = CheckSpellbooksAction(DoomPhaseAction)
            if (!nextReplayActionHint.any && moonbeastOnSpellbook.any) {
                val refs = moonbeastOnSpellbook.keys.toList
                return Force(MoonbeastReturnLoopAction(refs, afterDoomStart))
            }

            Force(afterDoomStart)

        // SBR timing v2 marker: switch the end-of-action checkpoint on from here onward and
        // continue to the checkpoint point it was emitted at (now evaluated in v2).
        case SBRTimingV2Action(next) =>
            if (sbrTimingV2.not) {
                sbrTimingV2 = true
                println("[SBR] end-of-action spellbook requirement checkpoint active from action " + next)
            }
            Force(next)

        // SPELLBOOK
        case CheckSpellbooksAction(next) =>

            val fs = factions.%(f => f.unfulfilled.num + f.spellbooks.num < f.library.num)
            val fe = factions.%(f => f.es.%(_.value == 0).any)

            if (fs.any) {
                val f = fs(0)
                // Asteroid Cat: check if a cat is blocking a requirement that was just fulfilled
                // (i.e., a cat entry exists for f with a requirement NOT in f.unfulfilled)
                val catEntry = asteroidCatOnSpellbook.find { case (catRef, (target, req)) =>
                    target == f && !f.unfulfilled.contains(req)
                }
                if (catEntry.isDefined) {
                    val (catRef, (target, req)) = catEntry.get
                    val catOwner = unit(catRef).faction
                    f.log("fulfilled", req.text.styled(f), "but slot blocked by", AsteroidCat.styled(catOwner), "via", "Abandoned to Lusts".styled("nt"))
                    return Force(AsteroidCatReturnChooseRegionAction(catOwner, catRef, f, req, CheckSpellbooksAction(next)))
                }
                // Map library names for buff option spellbook swaps before filtering
                val effectiveLibrary = f.library.map { sb => (f, sb) match {
                    case (DS, Traitors) if options.has(DSAlternateSpellbooks) => Omnipotence
                    case (DS, FiendishGrowth) if options.has(DSAlternateSpellbooks) => FiendishSpawn
                    case (DS, UndirectedEnergy) if options.has(DSAlternateSpellbooks) => DirectedEnergy
                    case (SL, EnergyNexus) if options.has(SleeperEnergyNexusPreBattle) => EnergyNexusPB
                    // BUBASTIS: alt-variant swaps Catabolism→Syzygy and Ailurophobia→Carnivore
                    case (BB, Catabolism)   if options.has(BBAlternateSpellbooks) => Syzygy
                    case (BB, Ailurophobia) if options.has(BBAlternateSpellbooks) => Carnivore
                    // ALT ANCIENTS: swaps UnholyGround→HolyGround, Consecration→Sanguinessence, WorshipServices→Crusade
                    case (AN, UnholyGround)    if options.has(ANAlternateSpellbooks) => HolyGround
                    case (AN, Consecration)    if options.has(ANAlternateSpellbooks) => Sanguinessence
                    case (AN, WorshipServices) if options.has(ANAlternateSpellbooks) => Crusade
                    case _ => sb
                }}
                var bs = (effectiveLibrary.%!(f.has) ++ neutralSpellbooks).diff(f.ignorePerInstant)
                // TT tribe spellbook filtering: only offer the 6 active library books (3 shared + 3 tribal)
                if (f == TT && ttTribePicked)
                    bs = bs.%(b => f.library.has(b) || neutralSpellbooks.has(b))
                // The Invasion (TI): Scavenge and Entropy Siphon are unit-linked (§1.10 /
                // §3.10, creator-confirmed §2.8). Fulfilling any Requirement still lets TI
                // pick any other book, but Scavenge is selectable only once a Gryllus is in
                // play, and Entropy Siphon only once a Fiend is in play. Acquisition is NOT
                // automatic on having the unit — the Requirement must be fulfilled as normal.
                if (f == TI) {
                    if (TI.all(Gryllus).none) bs = bs.%!(_ == Scavenge)
                    if (TI.all(Fiend).none)   bs = bs.%!(_ == EntropySiphon)
                    // HB Fix (2026-10-27): vs. Daemon Sultan (DS), 3-player games only,
                    // TI may not choose Scavenge as its very first Spellbook pick (guide's
                    // Final Gap List note, 2026-10-24). Only the first pick is blocked;
                    // later picks of Scavenge (once a Gryllus is out) are unaffected.
                    if (f.spellbooks.num == 0 && factions.num == 3 && factions.has(DS))
                        bs = bs.%!(_ == Scavenge)
                }
                // OW lost-2nd-spellbook fix: attach an OutOfTurnRefresh so that if an
                // out-of-turn power (e.g. OW Dragon Ascending) is taken between two owed
                // spellbook awards, returning via OutOfTurnReturn re-enters CheckSpellbooks
                // and re-prompts any still-owed book instead of silently dropping it.
                Ask(f).each(bs)(b => SpellbookAction(f, b, next)).add(OutOfTurnRefresh(CheckSpellbooksAction(next)))
            }
            else
            if (fe.any) {
                val f = fe(0)
                val n = f.es.%(_.value == 0).num
                val es = factions./~(f => f.es ++ f.revealed) ++ tiBloodOfferingDiscardedES

                // The Invasion (TI): Infernolatreia (Ongoing, §1.10) — before resolving
                // TI's next plain blind draw for Elder Sign(s) it is owed, offer TI the
                // option to instead draw-and-look-at (Lord's Shadow count + 1) real
                // cards and keep only the amount originally owed (see FactionTI.scala's
                // TIInfernolatreiaMainAction and its handlers for the full mechanic and
                // design notes). Optional ("may instead") — declining falls through to
                // the exact same plain blind draw below, unchanged.
                if (f == TI && TI.has(Infernolatreia) && n > 0)
                    TIInfernolatreiaMainAction(n, next)
                else
                    DrawES("" + f + " gets " + n.es, 18 - es.%(_.value == 1).num, 12 - es.%(_.value == 2).num, 6 - es.%(_.value == 3).num, (x, public) => ElderSignAction(f, n, x, public, next))
            }
            else {
                Then(next)
            }

        case SpellbookAction(f, sb, next) =>
            f.spellbooks = f.spellbooks :+ sb

            // Moonbeast: if a Moonbeast was on this slot (unfulfilled), it now blocks the earned spellbook
            if (moonbeastOnSpellbook.values.exists(t => t._1 == f && t._2 == sb)) {
                f.oncePerGame :+= sb
                f.log("received", sb, "but blocked by", "Moonbeast".styled("nt"))
            } else {
                f.log("received", sb)
            }

            neutralSpellbooks = neutralSpellbooks.but(sb)

            if (f.hasAllSB)
                factions.foreach(_.satisfy(AnotherFactionAllSpellbooks, "Another faction has all spellbooks"))

            // PRM: Another Faction has 3 or more Spellbooks
            if (factions.has(PRM) && f != PRM) {
                if (f.spellbooks.num >= PRMValues.EnemyHas3SpellbooksReq_spellbooks)
                    PRM.satisfy(EnemyHas3SpellbooksReq, "Another Faction has " + PRMValues.EnemyHas3SpellbooksReq_spellbooks + " or more Spellbooks")
            }

            f.ignorePerInstant = $

            // TT Hierophants: when TT earns a Faction Spellbook, place HP at gate or grow counter
            if (f == TT && f.has(Hierophants) && sb.isInstanceOf[FactionSpellbook]) {
                val sbNext = CheckSpellbooksAction(next)
                // If Hierophants was just earned and HP expansion active, also prompt all other factions first
                if (sb == Hierophants && options.has(HighPriests)) {
                    val others = factions.but(TT).%(_.canRecruitHP).%(_.pool(HighPriest).any)
                    if (others.any)
                        return Force(TTHierophantsOtherFactionsAction(f, others, sbNext))
                }
                return Force(TTHierophantsPlaceHPAction(f, f.gates, sbNext))
            }

            // HB Fix 104 (2026-06-10): DC reserved-Acolyte IMMEDIATE forced
            // delivery. The moment DC earns a library Spellbook whose reserved
            // Acolyte is still on the Faction Card, prompt DC to place it NOW
            // (forced, no Cancel) before the SB/ES loop continues — replacing
            // the prior unlimited-action delivery model per user spec. Mirrors
            // the TT Hierophants immediate-placement pattern just above and
            // AN's immediate-grant SBR flow. The placement action wraps the
            // downstream CheckSpellbooksAction(next) as its continuation.
            if (f == DC && DCExpansion.dcShouldDeliverOnAcquire(sb))
                return Force(DCDeliverReservedAcolyteForceAction(DC, sb, CheckSpellbooksAction(next)))

            // HB Fix (2026-10-27): vs. Bubastis (BB), 3-player games only. The moment TI
            // earns its 5th Spellbook, the "Captured Cultists from 2+ factions" Requirement
            // is satisfied automatically instead of needing to be met through normal play,
            // so the 6th (final) book is freed up immediately rather than requiring a
            // separate capture (guide's Final Gap List note, 2026-10-24).
            if (f == TI && f.spellbooks.num == 5 && factions.num == 3 && factions.has(BB))
                TI.satisfy(TICapturedTwoFactions, "Captured Cultists from 2+ factions (automatic vs. Bubastis)")

            CheckSpellbooksAction(next)

        case ElderSignAction(f, _, v, public, next) =>
            if (v == 0) {
                val n = f.es.%(_.value == 0).num
                f.es = f.es.%(_.value > 0)
                f.doom += n
                log("No more", "Elder Signs".styled("es") + ",", f, "got", n.doom, "instead")
            }
            else {
                f.es = f.es.%(_.value > 0) ++ f.es.%(_.value == 0).drop(1) :+ ElderSign(v)
                if (public)
                    f.log("got", 1.es, "worth", v.doom)
            }
            CheckSpellbooksAction(next)


        // REVEAL
        case RevealESMainAction(f, then) =>
            Ask(f).each(f.es.%(_.value > 0).any.$($()) ++ f.es.%(_.value > 0)./(e => $(e)))(RevealESAction(f, _ , doomPhase && f.has(StarsAreRight), then)).cancel

        case RevealESOutOfTurnAction(f) =>
            Ask(f).each(f.es.%(_.value > 0).any.$($()) ++ f.es.%(_.value > 0)./(e => $(e)))(RevealESAction(f, _ , doomPhase && f.has(StarsAreRight), OutOfTurnReturn)).cancel

        case InfoESOutOfTurnAction(f) =>
            Ask(f).each(f.es.%(_.value > 0).any.$($()) ++ f.es.%(_.value > 0)./(e => $(e)))(InfoESAction(f, _ , doomPhase && f.has(StarsAreRight), OutOfTurnReturn)).add(NeedOk).cancel

        // Nil = reveal all. A repeated "reveal all" has nothing left and must not force itself forever.
        case RevealESAction(f, Nil, power, next) =>
            val all = f.es.%(_.value > 0)

            if (all.any)
                Force(RevealESAction(f, all, power, next))
            else
                Force(next)

        case RevealESAction(f, es, power, next) =>
            val sum = es./(_.value).sum
            f.doom += sum

            // The Invasion (TI): Baphomet's Combat = 4 + Doom earned from Elder Signs
            // this Action Phase (§1.8). Revealing Signs IS earning Doom from Elder
            // Signs, so accumulate their face values for TI. Keep them per-Sign so the
            // faction card can print "(2,2)". Only during the Action Phase — a reveal
            // in the Doom Phase (Stars Are Right) belongs to no Action Phase.
            if (f == TI && game.inActionPhase)
                game.tiElderSignValuesThisActionPhase ++= es./(_.value)

            f.revealed ++= es
            f.es = f.es.diff(es)

            if (power)
                f.power += sum

            // The Invasion (TI): make the Baphomet Combat link traceable in the game log
            // (d_homebrews_7cea2750). The generic line already says what was revealed and
            // for how much Doom; append the effect on Baphomet's Combat so a reader can
            // tie the reveal to the Combat increase without cross-referencing the card.
            if (f == TI && game.inActionPhase)
                f.log("revealed", es./(_.short).mkString(" "), "for", sum.doom,
                      "which increased", Baphomet.styled(TI), "'s combat by", sum)
            else
                f.log("revealed", es./(_.short).mkString(" "), "for", sum.doom, power.??("and " + sum.power))

            Force(next)

        // DOOM
        case DoomAction(f) =>
            implicit val asking = Asking(f)

            // Dunwich: Junior Whateley "Growth" — his controller banks one token per Doom Phase
            // while he is in play. Guarded so re-entry of DoomAction does not double-bank.
            if (f.juniorGrowthDone.not && f.loyaltyCards.has(JuniorWhateleyCard) && f.units.exists(u => u.uclass == JuniorWhateley && u.region.inPlay)) {
                f.juniorGrowthDone = true
                game.juniorTokens += 1
                f.log("Growth".styled("nt") + ":", "banked a token on", JuniorWhateley.styled(f), "(" + game.juniorTokens.toString + " total)")
            }

            game.rituals(f)

            game.reveals(f)

            game.highPriests(f)

            game.hires(f)

            game.recruitsWhateley(f)

            game.motherOfMonsters(f)

            game.doomDone(f)

            asking

        case DoomDoneAction(f) =>
            // Tombstalker (TS) Hecatomb
            if (f == TS && factions.has(TS) && TS.can(Hecatomb) && game.deathsHead > 0) {
                TS.log("Hecatomb: remaining", game.deathsHead.toString.styled("kill"), "Death's Head discarded")
                game.deathsHead = 0
            }

            FBExpansion.checkMostDoomOrGates()

            if (game.factions.has(FB) && FB.needs(FBTwoFacedownSpellbooks) && FBExpansion.faceDownCount >= 2)
                FB.satisfy(FBTwoFacedownSpellbooks, "2 Facedown Spellbooks")

            f.acted = false
            f.hired = false
            f.juniorGrowthDone = false

            val order = if (doomOrder.any) doomOrder else factions
            val doomIdx = order.indexOf(f)
            val next = order((doomIdx + 1) % order.size)
            factions = order.drop(doomIdx + 1) ++ order.take(doomIdx + 1)

            if (next != game.first) {
                pendingLine = |(CthulhuWarsSolo.DottedLine)

                DoomNextPlayerAction(next)
            }
            else {
                // Library at Celaeno: place gates in Special Collection rooms at end of first Doom Phase
                if (board.isLibraryMap && !libraryFirstDoomGatesDone) {
                    libraryFirstDoomGatesDone = true
                    import LibraryCelaeno55._
                    val tomeRegions = $(YrAndTheNhhngr, GuardianUnderLake, BarrierOfNaachTith, LarvaeOfOuterGods)
                    tomeRegions.foreach { r =>
                        if (!gates.has(r) && board.regions.has(r)) {
                            gates :+= r
                            log("Gate placed in", r, "(first Doom Phase)")
                        }
                    }
                }

                factions.foreach(_.borrowed = $)

                if (tiDoomPhaseCount >= 2)
                    tiSecondDoomPhaseOver = true

                // The Invasion (TI) — Entropy Siphon (§1.10/§3.10.6): at the very end of the
                // Doom Phase (after gate Doom, moonbeast return and Bokrug), enemies collectively
                // lose 4 Power per Fiend-Controlled Gate, with any shortfall converting to Doom
                // for players ahead of TI. The start action no-ops (falls straight through to the
                // Action Phase) whenever TI is absent, lacks the Spellbook, or controls no
                // Fiend-Controlled Gate, so routing through it is always safe. Guarded here too so
                // no TIEntropySiphonStartAction is even recorded in a game without TI holding it.
                // Watcher awaken check at END of Doom Phase (before TI Entropy Siphon)
                val afterDecayAndWake : ForcedAction =
                    if (factions.has(TI) && TI.has(EntropySiphon)) TIEntropySiphonStartAction(CheckSpellbooksAction(ActionPhaseAction))
                    else CheckSpellbooksAction(ActionPhaseAction)
                val afterDoom : ForcedAction =
                    if (watcherDecayAtEnd) WatcherDecayCheckAction(WatcherDoomPhaseCheckAction(afterDecayAndWake))
                    else if (board.isYuggothMap) WatcherDoomPhaseCheckAction(afterDecayAndWake)
                    else if (glaciersOn) PrimevalDoomAction(afterDecayAndWake)
                    else if (board.isShaggaiMap) ShaggaiDoomAction(afterDecayAndWake)
                    else if (board.isDreamlandsMap) DreamlandsDoomAction(afterDecayAndWake)
                    else afterDecayAndWake

                // Bokrug: Ghosts of Ib + Doom that Came to Sarnath fire after moonbeast return (only if Bokrug is in game)
                val bokrugOwner = factions.find(_.loyaltyCards.has(BokrugCard))
                val postMoonbeast = bokrugOwner./(owner => GhostsOfIbPlaceAction(owner, DoomSarnathMainAction(owner, afterDoom))).|(afterDoom)

                // Moonbeast: return moonbeasts from spellbooks to map after ALL doom turns
                // Exclude moonbeasts placed THIS doom phase — they return next doom phase
                val returnable = moonbeastOnSpellbook.filter { case (ref, _) => !moonbeastPlacedThisDoom.contains(ref) }
                moonbeastPlacedThisDoom = Set()
                if (returnable.any) {
                    val refs = returnable.keys.toList
                    return Force(MoonbeastReturnLoopAction(refs, postMoonbeast))
                }

                Force(postMoonbeast)
            }

        case DoomNextPlayerAction(f) =>
            DoomAction(f)

        // RITUAL
        case RitualAction(f, cost, k) =>
            // HB Fix 101 (2026-06-08): on a Tenebrosum repeat (sin-paid), skip the
            // power debit — Sin was already debited in DCTenebrosumRepeatAction.
            if (!dcTenebrosumGuard)
                f.payPower(cost, "on ritual")

            // Round 8 Bug 40: also check facedown state for IGOO spellbooks
            val brood = f.enemies.%(e => e.has(TheBrood) && !e.oncePerGame.has(TheBrood))
            val gates = f.allGates
            val valid = gates.%!(r => brood.exists(_.at(r)(Filth).any))

            // The Invasion (TI): a Lord's Shadow controlled by another faction AS AN
            // ADDITIONAL gate (a Controlled Gate/unit-Gate shares its Area, §1.2)
            // grants Ritual of Annihilation Doom too, same as it already does in the
            // Doom Phase gate-income calc (tiShadowDoom above). f.allGates only
            // tracks real built gates and this faction's own unit-Gate, not a Lord's
            // Shadow held via that takeover rule, so it was silently dropped from
            // Ritual Doom. Owner-reported: Opener of the Way's Yog-Sothoth took over
            // The Invasion's starting Lord's Shadow in "Dread versus Time" and was
            // short Doom on ritual.
            val doom = (valid.num + tiShadowAdditionalGates(f)) * k

            val esGoo = if (f == TB) f.goos.factionGOOs.any.??(1) else f.goos.factionGOOs.num
            // Tribulation v16 (TRB) The Martyr's Altar: +1 ES with all four Horsemen in play.
            val trbAltarES = TRBExpansion.martyrsAltarES(f)
            if (trbAltarES > 0)
                f.log("The Martyr's Altar".styled(TRB) + ": Pestilence, War, Famine and Death are in play —", trbAltarES.es)
            val es = esGoo + trbAltarES + (f.can(Consecration) && !options.has(ANAlternateSpellbooks)).??($(0, 1, 1, 1, 2)(cathedrals.num))

            // Sycophancy: when an ENEMY performs a ritual, pause before doom resolves and let
            // every faction that holds Sycophancy (TT natively, SL via Ancient Sorcery) react.
            // power already deducted above; doom/es not yet applied — pass them to the chain.
            val sycophants = factions.but(f).%(_.has(Sycophancy))
            if (sycophants.any)
                Force(TTSycophancyChainAction(sycophants, f, doom, SycRitualResume(es)))
            else
                Force(TTSycophancyResumeRitualAction(f, doom, es))

        // TT Sycophancy resume point — shared by normal ritual and Sycophancy-adjusted doom values
        case TTSycophancyResumeRitualAction(f, doom, es) =>
            f.doom += doom

            log(CthulhuWarsSolo.DottedLine)
            f.log("performed the ritual and gained", doom.doom, (es > 0).??("and " + es.es))

            // Hagarg Ryonis: Subversion — snapshot ES before takeES to steal from JUST EARNED
            val esBeforeRitual = f.es

            f.takeES(es)

            // Dunwich: Wilbur Whateley "Yr and Nhnngr" — his controller banks a Gate on his
            // Loyalty Card each time they resolve a Ritual of Annihilation while Wilbur is in play.
            if (f.loyaltyCards.has(WilburWhateleyCard) && f.units.exists(u => u.uclass == WilburWhateley && u.region.inPlay)) {
                game.wilburStoredGates += 1
                f.log("Yr and Nhnngr".styled("nt") + ":", "banked a Gate on", WilburWhateley.styled(f), "(" + game.wilburStoredGates.toString + " stored)")
            }

            // TT Tablets of the Gods: when TT rituals, gain bonus ES (1 per gate with any HP), then eliminate all HPs
            if (factions.has(TT) && f == TT && f.can(TabletsOfTheGods)) {
                val tabletsBonus = f.gates.count(r => f.at(r, HighPriest).any)
                if (tabletsBonus > 0) {
                    f.takeES(tabletsBonus)
                    f.log(TabletsOfTheGods.styled(TT), ": gained", tabletsBonus.es, "bonus (HP at gates)")
                }
                f.all(HighPriest).onMapOrMoon.foreach(eliminate)
                f.log(TabletsOfTheGods.styled(TT), ": eliminated all High Priests")
            }

            // TT Inerrant: when TT rituals, gain bonus ES (1 per enemy-controlled gate where TT has a GOO)
            if (factions.has(TT) && f == TT && f.can(Inerrant)) {
                val inerrantBonus = areas.count(r =>
                    f.enemies.exists(e => e.gates.has(r)) && f.at(r).goos.any
                )
                if (inerrantBonus > 0) {
                    f.takeES(inerrantBonus)
                    f.log(Inerrant.styled(TT), ": gained", inerrantBonus.es, "bonus (GOOs at enemy gates)")
                }
            }

            // Hagarg Ryonis: Subversion — steal 1 ES from targeted faction's ritual (Doom Phase only)
            // Card text: "If that player performs a Ritual of Annihilation in the Doom Phase"
            if (doomPhase && hagargSubversionTarget.has(f)) {
                val hagargOwner = factions.find(owner => owner.loyaltyCards.has(HagargRyonisCard) && owner.allInPlay.exists(_.uclass == HagargRyonis))
                if (hagargOwner.any) {
                    // Find newly earned ES: those in f.es but not in esBeforeRitual
                    // takeES appends to the end, so newly earned ES are at the end of the list
                    val earnedCount = f.es.num - esBeforeRitual.num
                    if (earnedCount > 0) {
                        // Steal the most recent newly earned ES (last one added)
                        val stolenES = f.es.last
                        f.es = f.es.dropRight(1)
                        hagargOwner.get.es :+= stolenES
                        hagargOwner.get.log("Subversion".styled("nt") + ":", HagargRyonis.styled(hagargOwner.get), "steals", 1.es, "from", f)
                    }
                }
            }

            f.acted = true

            ritualHistory :+= f
            ritualHistoryCeremony :+= false

            triggers()

            if (ritualTrack(ritualMarker) != 999)
                ritualMarker += 1

            tiCheckFuryFlip()   // The Invasion: flip Baphomet's Fury active on first 7

            showROAT()

            f.satisfy(PerformRitual, "Perform Ritual of Annihilation")

            // Cat from Neptune: The Final Ritual — if this ritual was invoked mid-battle,
            // clear the flag and return to the battle flow instead of continuing doom phase
            if (theFinalRitualInProgress) {
                theFinalRitualInProgress = false
                CheckSpellbooksAction(BattleDoneAction(f))
            } else {
                val faceDownTomes = if (f == TS) Nil else cursedTomesOwned.get(f).|(Nil).filter { case (_, fd) => fd }
                if (faceDownTomes.any) {
                    implicit val asking = Asking(f)
                    faceDownTomes.foreach { case (n, _) => + TSRemoveTomeAction(f, n) }
                    + TSSkipRemoveTomeAction(f)
                    asking
                } else
                    CheckSpellbooksAction(DoomAction(f))
            }

        // Bubastis Requires Attention: doom-phase ritual via Bastet + enemy Cultist
        case RequiresAttentionMainAction(self) =>
            val bastetRegions = self.allInPlay.%(_.uclass == Bastet).%(u => u.region.onMap || u.region == BB.moon)./(_.region)
            val eligible = bastetRegions.%(r => factions.but(self).exists(e => e.at(r).%(u => u.uclass.utype == Cultist).any))
            Ask(self).each(eligible)(r => RequiresAttentionTargetAction(self, r)).cancel

        case RequiresAttentionSkipAction(self) =>
            self.log(RequiresAttention.styled(BB) + ": declined")
            EndAction(self)

        case RequiresAttentionTargetAction(self, r) =>
            // Requires Attention IS a form of Ritual of Annihilation (like Dragon
            // Descending): charge the standard ritual cost, advance the ROA track,
            // and record it in ritual history — while keeping RA's special payload
            // (flat +4 doom and the enemy-gate/GOO ES bonus). Herald discount honoured,
            // matching the standard ritual and the BB build's Requires Attention.
            val cost       = self.can(Herald).?(5).|(ritualCost)
            val enemyGate  = factions.but(self).exists(_.gates.has(r))
            val enemyGOO   = factions.but(self).exists(e => e.at(r).%(_.uclass.isGOO).any || (AN.can(HolyGround) && e.at(r, Cathedral).any))
            val esBonus    = enemyGate.??(1) + enemyGOO.??(2)

            self.power -= cost

            // Requires Attention is a Ritual of Annihilation, so — exactly like the standard
            // RitualAction intercept — let every Sycophancy holder (TT natively, SL via Ancient
            // Sorcery) react before doom resolves, then finish in RequiresAttentionResumeAction
            // with the (possibly reduced) doom. Without this, RA bypassed Sycophancy entirely.
            val sycophants = factions.but(self).%(_.has(Sycophancy))
            if (sycophants.any)
                Force(TTSycophancyChainAction(sycophants, self, 4, SycRequiresAttentionResume(r, esBonus)))
            else
                Force(RequiresAttentionResumeAction(self, r, 4, esBonus))

        case RequiresAttentionResumeAction(self, r, doom, esBonus) =>
            // Recompute the descriptive gate/GOO flags for the log line (esBonus already fixed
            // at target time; nothing between then and now changes the units at r).
            val enemyGate = factions.but(self).exists(_.gates.has(r))
            val enemyGOO  = factions.but(self).exists(e => e.at(r).%(_.uclass.isGOO).any || (AN.can(HolyGround) && e.at(r, Cathedral).any))

            self.doom += doom

            log(CthulhuWarsSolo.DottedLine)
            self.log("performed Ritual of Annihilation with", RequiresAttention.styled(BB), "in", r, "— gained", doom.doom)
            if (esBonus > 0)
                self.log(RequiresAttention.styled(BB) + ":", esBonus.es, "bonus (" + enemyGate.??("enemy gate") + (enemyGate && enemyGOO).??(", ") + enemyGOO.??("enemy GOO") + ")")
            self.takeES(esBonus)

            self.acted = true

            // Advance the Ritual of Annihilation track and record the ritual, exactly
            // as the standard RitualAction resolution does.
            ritualHistory :+= self
            ritualHistoryCeremony :+= false
            triggers()
            // Requires Attention bypasses the RitualAction intercept, so notify the
            // cross-faction RoA reactors (DC Pilgrimage, and the TTSycophancyTrigger
            // requirement) explicitly. The Sycophancy PROMPT itself already fired above.
            notifyRoAReactors(self)
            if (ritualTrack(ritualMarker) != 999)
                ritualMarker += 1
            tiCheckFuryFlip()   // The Invasion: flip Baphomet's Fury active on first 7
            showROAT()

            // Cat from Neptune: The Final Ritual — if this ritual was invoked mid-battle,
            // clear the flag and return to the battle flow instead of continuing doom phase
            if (theFinalRitualInProgress) {
                theFinalRitualInProgress = false
                CheckSpellbooksAction(BattleDoneAction(self))
            } else {
                // Requires Attention IS a Ritual of Annihilation, so — exactly like the standard
                // RoA handler above — offer BB the choice to remove one of its own face-down
                // Tombstalker Cursed Tomes from the game. TS never holds its own tomes, so the
                // guard mirrors the standard path. Both remove/skip continue to the doom phase.
                val faceDownTomes = if (self == TS) Nil else cursedTomesOwned.get(self).|(Nil).filter { case (_, fd) => fd }
                if (faceDownTomes.any) {
                    implicit val asking = Asking(self)
                    faceDownTomes.foreach { case (n, _) => + TSRemoveTomeAction(self, n) }
                    + TSSkipRemoveTomeAction(self)
                    asking
                } else
                    CheckSpellbooksAction(DoomAction(self))
            }

        // MAIN
        case PreMainAction(f) if factions.exists(f => f.unfulfilled.num + f.spellbooks.num < f.library.num) =>
            CheckSpellbooksAction(PreMainAction(f))

        case PreMainAction(f) if f.active.not && f.hibernating.not =>
            implicit val asking = Asking(f)

            + GroupAction("Before " + f + " turn")

            if (f.all(HighPriest).any) {
                var reasons = f.commands.has(UnspeakableOathPrompt).$("always prompted")

                f.enemies.%(e => e.active || e.all(HighPriest).any).foreach { e =>
                    val canAct = true // e.acted.not
                    val canBattle = true // canAct || e.hasAllSB
                    def canBattleIn(r : Region) = true // canBattle && e.battled.has(r).not

                    if (f.commands.has(UnspeakableOathThreatOfHPCapture) && canAct)
                        f.onMap(HighPriest)./(_.region).distinct.%(r => e.canCapture(r)(f) && f.at(r).acolytes.none).some./{ l =>
                            reasons :+= "" + e + " might capture " + HighPriest.styled(f) + " " + ("in " + l.mkString(", ")).inline
                        }

                    if (f.commands.has(UnspeakableOathThreatOfAttackOnHighPriest) && canBattle)
                        f.onMap(HighPriest)./(_.region).distinct.%(r => canBattleIn(r) && e.canAttack(r)(f) && e.strength(e.at(r), f) / 2 + 1 > f.at(r).notGOOs.not(Yothan).not(HighPriest).num).some./{ l =>
                            reasons :+= "" + e + " might kill " + HighPriest.styled(f) + " " + ("in " + l.mkString(", ")).inline
                        }

                    if (f.commands.has(UnspeakableOathThreatOfAcolyteCapture) && canAct)
                        f.onMap(Acolyte)./(_.region).distinct.%(r => e.canCapture(r)(f)).some./{ l =>
                            reasons :+= "" + e + " might capture " + Acolyte.styled(f) + " " + ("in " + l.mkString(", ")).inline
                        }

                    if (f.commands.has(UnspeakableOathThreatOfAttackOnGate) && canBattle)
                        f.gates.%(r => canBattleIn(r) && e.canAttack(r)(f) && e.strength(e.at(r), f) / 2 + 1 > f.at(r).notGOOs.not(Yothan).not(HighPriest).num).some./{ l =>
                            reasons :+= "" + e + " might take the gate" + " " + ("in " + l.mkString(", ")).inline
                        }

                    if (f.commands.has(UnspeakableOathThreatOfAttackOnGate) && canBattle)
                        if (e.can(BeyondOne))
                            f.gates.intersect(areas).%(r => f.at(r).goos.none && e.at(r).%(_.uclass.cost >= 3).any).some./{ l =>
                                reasons :+= "" + e + " might " + BeyondOne + " " + ("from " + l.mkString(", ")).inline
                            }

                    if (f.commands.has(UnspeakableOathThreatOfGhroth))
                        if (e == BG && e.can(Ghroth) && e.power >= 2 && e.all(Fungi)./(_.region).distinct.num > f.acolytes.%!(_.onGate).num && f.acolytes.%(_.onGate).any)
                            reasons :+= "" + e + " might " + Ghroth + " an " + Acolyte.styled(f) + " on the Gate"

                    if (f.commands.has(UnspeakableOathThreatOfCatnapping))
                        if (e == BB && e.can(Catnapping))
                            BB.onMap(Bastet)./(_.region).%(r => f.at(r).any).some./{ l =>
                                reasons :+= "" + Bastet.styled(BB) + " might " + Catnapping.styled(BB) + " your units " + ("in " + l.mkString(", ")).inline
                            }

                    if (f.commands.has(UnspeakableOathOpportunityOfDreadCurse))
                        if (f == OW && f.can(DreadCurse) && (f.all(Abomination).any || f.all(SpawnOW).any))
                            if ((e.onMap(GOO) ++ e.onMap(ElderGod)).exists(u => (f.all(Abomination).num + f.all(SpawnOW).num) / 2 + 1 > e.at(u.region).notGOOs.num))
                                reasons :+= "" + f + " might " + DreadCurse + " a GOO of " + e

                    if (f == GC && canAct)
                        if (e == SL && e.can(CursedSlumber) && e.gates.has(game.starting(f)))
                            reasons :+= "" + e + " might whisk away the gate " + ("from " + game.starting(f)).inline

                    if (f == GC && canAct)
                        if (e.can(BeyondOne) && f.at(game.starting(f)).goos.none && e.at(game.starting(f)).%(_.uclass.cost >= 3).any)
                            reasons :+= "" + e + " might whisk away the gate " + ("from " + game.starting(f)).inline

                    if (f.commands.has(UnspeakableOathThreatOfAttackOnGOO) && canBattle)
                        (f.onMap(GOO) ++ f.onMap(ElderGod))./(_.region).%(r => canBattleIn(r) && e.canAttack(r)(f) && (e.strength(e.at(r), f) / 2 + 1 > f.at(r).notGOOs.not(Yothan).not(HighPriest).num || e.at(r).got(Hastur))).some./{ l =>
                            reasons :+= "GOO might be in danger from " + e + " " + ("in " + l.mkString(", ")).inline
                        }
                }

                if (reasons.any)
                    + SacrificeHighPriestPromptAction(f, PreMainAction(f)).as("Sacrifice", HighPriest.styled(f))("Unspeakable Oath".hl, reasons./("<br/>(" + _ + ")").mkString(""))
            }

            // 2026-11-07: creator priority -- withheld until Shudde M'ell has been
            // awakened at least once (see FactionTB.scala MainAction comments).
            // 2026-11-08: creator priority -- also withheld unless at least one
            // Segment is in play (see matching comment in FactionTB.scala MainAction).
            if (f == TB && game.tbShuddeMellEverAwakened && f.all(ShuddeMellSegment).any && f.needs(RemoveGatePlaceChthonianReq) && f.gates.any && f.pool(Chthonian).any && f.allInPlay.any) {
                var reasons = f.commands.has(TBRemoveGatePrompt).$("always prompted")

                f.enemies.%(e => e.active || e.all(HighPriest).any).foreach { e =>
                    val canAct = true
                    val canBattle = true
                    def canBattleIn(r : Region) = true

                    if (f.commands.has(TBRemoveGateThreatOfCapture) && canAct)
                        f.onMap(Cadavolyte)./(_.region).distinct.%(r => e.canCapture(r)(f)).some./{ l =>
                            reasons :+= "" + e + " might capture " + Cadavolyte.styled(f) + " " + ("in " + l.mkString(", ")).inline
                        }

                    if (f.commands.has(TBRemoveGateThreatOfAttackOnGate) && canBattle)
                        f.gates.%(r => canBattleIn(r) && e.canAttack(r)(f) && e.strength(e.at(r), f) * 3 / 4 + 1 >= f.at(r).num).some./{ l =>
                            reasons :+= "" + e + " might attack the gate" + " " + ("in " + l.mkString(", ")).inline
                        }

                    if (f.commands.has(TBRemoveGateThreatOfAttackOnGOO) && canBattle)
                        (f.onMap(GOO) ++ f.onMap(ElderGod))./(_.region).%(r => canBattleIn(r) && e.canAttack(r)(f) && (e.strength(e.at(r), f) / 2 + 1 > f.at(r).notGOOs.not(Yothan).not(HighPriest).num || e.at(r).got(Hastur))).some./{ l =>
                            reasons :+= "GOO might be in danger from " + e + " " + ("in " + l.mkString(", ")).inline
                        }

                    if (f.commands.has(TBRemoveGateThreatOfCatnapping) && canAct)
                        if (e == BB && e.can(Catnapping))
                            BB.onMap(Bastet)./(_.region).%(r => f.at(r).any).some./{ l =>
                                reasons :+= "" + Bastet.styled(BB) + " might " + Catnapping.styled(BB) + " your units " + ("in " + l.mkString(", ")).inline
                            }
                }

                if (reasons.any)
                    + TBRemoveGatePlaceChthonianPromptAction(f, PreMainAction(f)).as(RemoveGatePlaceChthonianReq.text.styled(TB))("(free)", reasons./("<br/>(" + _ + ")").mkString(""))
            }

            asking.ask.useIf(_.actions.exists(_.isInfo.not))(_.add(NeedOk).add(OutOfTurnRefresh(PreMainAction(f))).add(SacrificeHighPriestAllowedAction).group(" ")).skip(MainAction(f))

        case PreMainAction(f) if f.active && f.power > 0 =>
            PreActionPromptsAction(f, f.enemies)

        case PreActionPromptsAction(e, l) =>
            val canAct = e.acted.not
            val canBattle = canAct || e.hasAllSB
            def canBattleIn(r : Region) = canBattle && e.battled.has(r).not

            val asks = l./~{ f =>
                implicit val asking = Asking(f)

                + GroupAction("After " + e + " action")

                if (f.onMap(HighPriest).any) {
                    var reasons = f.commands.has(UnspeakableOathPrompt).$("always prompted")

                    if (f.commands.has(UnspeakableOathThreatOfHPCapture) && canAct)
                        f.all(HighPriest)./(_.region).distinct.%(r => e.canCapture(r)(f) && f.at(r).acolytes.none).some./{ l =>
                            reasons :+= "" + e + " might capture " + HighPriest.styled(f) + " " + ("in " + l.mkString(", ")).inline
                        }

                    if (f.commands.has(UnspeakableOathThreatOfGhroth) && canAct)
                        if (e == BG && e.can(Ghroth) && e.power >= 2 && e.all(Fungi)./(_.region).distinct.num > f.acolytes.num)
                            reasons :+= "" + e + " might " + Ghroth + " " + HighPriest.styled(f)

                    if (f.commands.has(UnspeakableOathThreatOfCatnapping) && canAct)
                        if (e == BB && e.can(Catnapping))
                            BB.onMap(Bastet)./(_.region).%(r => f.at(r).any).some./{ l =>
                                reasons :+= "" + Bastet.styled(BB) + " might " + Catnapping.styled(BB) + " your units " + ("in " + l.mkString(", ")).inline
                            }

                    if (f.commands.has(UnspeakableOathThreatOfAttackOnHighPriest) && canBattle)
                        f.all(HighPriest)./(_.region).distinct.%(r => canBattleIn(r) && e.canAttack(r)(f) && e.strength(e.at(r), f) / 2 + 1 > f.at(r).notGOOs.not(Yothan).not(HighPriest).num).some./{ l =>
                            reasons :+= "" + e + " might kill " + HighPriest.styled(f) + " " + ("in " + l.mkString(", ")).inline
                        }

                    if (f.commands.has(UnspeakableOathThreatOfDryEternal) && canBattle)
                        if (f.has(RhanTegoth) && f.power == 0)
                            f.goos./(_.region).%(r => canBattleIn(r) && e.canAttack(r)(f) && (e.strength(e.at(r), f) / 2 + 1 > f.at(r).notGOOs.not(Yothan).not(HighPriest).num || e.at(r).got(Hastur))).some./{ l =>
                                reasons :+= "" + RhanTegoth + " might not have power for " + Eternal
                            }

                    if (f.commands.has(UnspeakableOathThreatOfThousandForms) && canAct)
                        if (e == CC && e.has(Nyarlathotep) && e.can(ThousandForms) && f.power < 6)
                            reasons :+= "" + e + " might roll for " + ThousandForms + " unopposed"

                    if (reasons.any)
                        + SacrificeHighPriestPromptAction(f, PreMainAction(e)).as("Sacrifice", HighPriest.styled(f))("Unspeakable Oath".hl, reasons./("<br/>(" + _ + ")").mkString(""))
                }

                if (f.has(Devolve) && (f.onMap(Acolyte).any || f.at(BB.moon, Acolyte).any) && f.pool(DeepOne).any) {
                    var reasons = f.commands.has(DevolvePrompt).$("always prompted")
                    var areas = (f.onMap(Acolyte) ++ f.at(BB.moon, Acolyte))./(_.region).distinct

                    if (f.commands.has(DevolveThreatOfCapture) && canAct)
                        areas.%(r => e.canCapture(r)(f)).some./{ l =>
                            reasons :+= "" + e + " might capture " + Acolyte.styled(f) + " " + ("in " + l.mkString(", ")).inline
                        }

                    if (f.commands.has(DevolveThreatOfZingaya) && canAct)
                        if (e == YS && e.can(Zingaya) && e.pool(Undead).any)
                            areas.%(r => e.at(r).got(Undead)).some./{ l =>
                                reasons :+= "" + e + " might " + Zingaya + " " + ("in " + l.mkString(", ")).inline
                            }

                    if (f.commands.has(DevolveThreatOfBeyondOne) && canAct)
                        if (e.can(BeyondOne))
                            f.gates.intersect(areas).%(r => f.at(r).goos.none && e.at(r).%(_.uclass.cost >= 3).any).some./{ l =>
                                reasons :+= "" + e + " might " + BeyondOne + " " + ("from " + l.mkString(", ")).inline
                            }

                    if (f.commands.has(DevolveThreatOfAttackOnGate) && canBattle)
                        f.gates.intersect(areas).%(r => canBattleIn(r) && e.canAttack(r)(f) && e.strength(e.at(r), f) * 3 / 4 + 1 >= f.at(r).num).some./{ l =>
                            reasons :+= "" + e + " might attack the gate" + " " + ("in " + l.mkString(", ")).inline
                        }

                    if (f.commands.has(DevolveThreatOfAttackOnGOO) && canBattle)
                        (f.onMap(GOO) ++ f.onMap(ElderGod))./(_.region).intersect(areas).%(r => canBattleIn(r) && e.canAttack(r)(f) && (e.strength(e.at(r), f) / 2 + 1 > f.at(r).notGOOs.not(Yothan).not(HighPriest).num || e.at(r).got(Hastur))).some./{ l =>
                            reasons :+= "GOO might be in danger from " + e + " " + ("in " + l.mkString(", ")).inline
                        }

                    if (reasons.any)
                        + DevolvePromptAction(f.sure[GC], PreMainAction(e)).as("Acolytes".styled(f), "to", "Deep Ones".styled(f))(Devolve, reasons./("<br/>(" + _ + ")").mkString(""))
                }

                if (f.can(DragonAscending) && f.enemies.exists(_.power > f.power))
                    if (factions./(_.power).max - f.power >= f.commands.of[DragonAscendingPower].single./(_.power).|(1))
                        + DragonAscendingPromptAction(f.sure[OW], e, PreMainAction(e)).as("Rise to", factions./(_.power).max.power)(DragonAscending)

                // DS deploy: always show when "always prompt" is set, or when conditions match
                if (f.loyaltyCards.has(DimensionalShamblerCard) && f.at(ShamblerHold(f), DimensionalShamblerUnit).any) {
                    if (f.commands.has(ShamblerPrompt))
                        + ShamblerDeployPromptAction(f, PreActionPromptsAction(e, l.but(f))).as(DimensionalShamblerUnit.styled(f), "to Map")("(always prompted)")
                    else {
                        val dsReason = dsDeployReason(f)
                        if (dsReason.any)
                            + ShamblerDeployPromptAction(f, PreActionPromptsAction(e, l.but(f))).as(DimensionalShamblerUnit.styled(f), "to Map")("(" + dsReason.get + ")")
                    }
                }

                if (f == TB && game.tbShuddeMellEverAwakened && f.all(ShuddeMellSegment).any && f.needs(RemoveGatePlaceChthonianReq) && f.gates.any && f.pool(Chthonian).any && f.allInPlay.any) {
                    var reasons = f.commands.has(TBRemoveGatePrompt).$("always prompted")

                    if (f.commands.has(TBRemoveGateThreatOfCapture) && canAct)
                        f.onMap(Cadavolyte)./(_.region).distinct.%(r => e.canCapture(r)(f)).some./{ l =>
                            reasons :+= "" + e + " might capture " + Cadavolyte.styled(f) + " " + ("in " + l.mkString(", ")).inline
                        }

                    if (f.commands.has(TBRemoveGateThreatOfAttackOnGate) && canBattle)
                        f.gates.%(r => canBattleIn(r) && e.canAttack(r)(f) && e.strength(e.at(r), f) * 3 / 4 + 1 >= f.at(r).num).some./{ l =>
                            reasons :+= "" + e + " might attack the gate" + " " + ("in " + l.mkString(", ")).inline
                        }

                    if (f.commands.has(TBRemoveGateThreatOfAttackOnGOO) && canBattle)
                        (f.onMap(GOO) ++ f.onMap(ElderGod))./(_.region).%(r => canBattleIn(r) && e.canAttack(r)(f) && (e.strength(e.at(r), f) / 2 + 1 > f.at(r).notGOOs.not(Yothan).not(HighPriest).num || e.at(r).got(Hastur))).some./{ l =>
                            reasons :+= "GOO might be in danger from " + e + " " + ("in " + l.mkString(", ")).inline
                        }

                    if (f.commands.has(TBRemoveGateThreatOfCatnapping) && canAct)
                        if (e == BB && e.can(Catnapping))
                            BB.onMap(Bastet)./(_.region).%(r => f.at(r).any).some./{ l =>
                                reasons :+= "" + Bastet.styled(BB) + " might " + Catnapping.styled(BB) + " your units " + ("in " + l.mkString(", ")).inline
                            }

                    if (reasons.any)
                        + TBRemoveGatePlaceChthonianPromptAction(f, PreMainAction(e)).as(RemoveGatePlaceChthonianReq.text.styled(TB))("(free)", reasons./("<br/>(" + _ + ")").mkString(""))
                }

                // DGT God's Scale: after any action, each enemy faction may choose to flip it face-down
                // (same pattern as Devolve — offered as an out-of-turn reaction to each enemy in turn)
                if (setup.has(DGT) && f != DGT && DGT.has(GodsScale) && !game.dgtGodsScaleFaceDown && !f.oncePerAction.has(GodsScale)) {
                    val famineArea = DGT.units.%(_.uclass == Famine)./(_.region).headOption
                    // Offer if the enemy has units in Famine's area OR if their spellbooks are affected
                    val affectedByScale = famineArea.exists(r => f.at(r).any || f.spellbooks.any)
                    if (affectedByScale)
                        + GodsScalePromptAction(f, PreMainAction(e)).as("Flip " + GodsScale.styled(DGT) + " face-down")(GodsScale, "for " + DGT.name + " to gain " + 1.es)
                }

                |(asking.ask).%(_.actions.%!(_.isInfo).any)./(_.add(NeedOk).add(OutOfTurnRefresh(PreMainAction(e))).add(SacrificeHighPriestAllowedAction).group(" ").skip(PreActionPromptsAction(e, l.but(f))))
            }

            // Also check active player's own DS (not in enemy loop)
            val selfDsAsk = {
                implicit val asking = Asking(e)

                + GroupAction("After " + e + " action")

                if (e.loyaltyCards.has(DimensionalShamblerCard) && e.at(ShamblerHold(e), DimensionalShamblerUnit).any) {
                    if (e.commands.has(ShamblerPrompt))
                        + ShamblerDeployPromptAction(e, MainGatesAction(e)).as(DimensionalShamblerUnit.styled(e), "to Map")("(always prompted)")
                    else {
                        val dsReason = dsDeployReason(e)
                        if (dsReason.any)
                            + ShamblerDeployPromptAction(e, MainGatesAction(e)).as(DimensionalShamblerUnit.styled(e), "to Map")("(" + dsReason.get + ")")
                    }
                }

                |(asking.ask).%(_.actions.%!(_.isInfo).any)./(_.add(NeedOk).add(OutOfTurnRefresh(PreMainAction(e))).add(SacrificeHighPriestAllowedAction).group(" ").skip(MainGatesAction(e)))
            }

            val allAsks = asks ++ selfDsAsk

            if (allAsks.any)
                MultiAsk(allAsks)
            else
                Then(MainGatesAction(e))

        case PreMainAction(f) if f.active.not =>
            MainAction(f)

        case PreMainAction(f) =>
            // Safety net (2026-08-05): the Retreated UnitState is a WITHIN-BATTLE
            // marker (prevents retreating the same unit twice in one battle) and is
            // normally cleared at BattleEnd. But a unit that retreated OUT of the
            // arena in a prior battle was showing up still tagged "(retreated)" in a
            // later turn's Move menu (see 'Disaster for Lunacy'). Clearing any lingering
            // Retreated tags at the start of every faction's turn guarantees the marker
            // never survives into a subsequent action, regardless of which battle-end
            // path ran. No gameplay effect — Retreated is only a display/one-retreat
            // guard, never consulted outside an active battle.
            factions.foreach(_.units.foreach(_.remove(Retreated)))
            MainGatesAction(f)

        case MainGatesAction(f) =>
            gateBlockedLog = $
            checkGatesGained(f)

            // TB: immediately trigger Mantle overlay if 2 adjacent gates now exist
            if (f == TB && TB.needs(OverlayMantleReq) && !tbMantleInPlay) {
                val ownGates = TB.gates
                val adjacentPairs = ownGates./~(r1 =>
                    ownGates.%(r2 => r1 != r2 && board.connected(r1).has(r2))./(r2 => (r1, r2)))
                    .map { case (a, b) => if (a.hashCode <= b.hashCode) (a, b) else (b, a) }.distinct
                if (adjacentPairs.any)
                    return Force(TBOverlayMantleMainAction(TB))
            }

            CheckSpellbooksAction(MainAction(f))

        case MainAction(f) if f.active.not =>
            implicit val asking = Asking(f)

            game.reveals(f)

            + NextPlayerAction(f).as("Skip")

            asking

        // HB Fix 131 (2026-09-07): Fertility Cult's monster Summon is meant to be a
        // fully unlimited action — same category as the post-6-spellbook unlimited
        // Battle handled by game.battles(f) just below, which is already offered
        // here (after the real action) as well as before it. Fertility's Summon was
        // only ever offered by game.summons(f) via the PRE-acted branches of
        // MainAction, so once a faction had taken its real action (f.acted), an
        // unused Fertility Summon vanished from the menu instead of still being
        // available to follow the real action. New case (not touching the existing
        // f.acted branch below) so an unused Fertility Summon is still offered here.
        case MainAction(f) if f.acted && f.can(Fertility) && f.oncePerRound.has(Fertility).not =>
            implicit val asking = Asking(f)

            game.summons(f)

            game.controls(f)

            if (f.hasAllSB) {
                game.battles(f)
            }

            game.reveals(f)

            game.endTurn(f)(true)

            asking

        case MainAction(f) if f.acted =>
            implicit val asking = Asking(f)

            game.controls(f)

            if (f.hasAllSB) {
                game.battles(f)
            }

            game.reveals(f)

            game.endTurn(f)(true)

            asking

        case EndAction(self) =>
            self.acted = true
            mindParasiteCaptureRejected = $
            elderThingBlockGuard = $
            AfterAction(self)

        case AfterAction(self) =>
            fbeActionInProgress = false
            checkGatesGained(self)

            // TB: immediately trigger Mantle overlay if 2 adjacent gates now exist
            if (self == TB && TB.needs(OverlayMantleReq) && !tbMantleInPlay) {
                val ownGates = TB.gates
                val adjacentPairs = ownGates./~(r1 =>
                    ownGates.%(r2 => r1 != r2 && board.connected(r1).has(r2))./(r2 => (r1, r2)))
                    .map { case (a, b) => if (a.hashCode <= b.hashCode) (a, b) else (b, a) }.distinct
                if (adjacentPairs.any) {
                    fbeActionInProgress = true
                    return Force(TBOverlayMantleMainAction(TB))
                }
            }

            if (self.power == 0) {
                self.log("ran out of power")
                // Gla'aki IGOO SBR: track first faction to reach 0 power during action phase
                if (reachedZeroPowerFirst.none)
                    reachedZeroPowerFirst = |(self)
                // Hagarg Ryonis Laziness SBR: track all factions that reach 0 power during action phase
                if (!hagargReachedZeroPower.has(self))
                    hagargReachedZeroPower :+= self
            }

            if (self.power == -1)
                self.power = 0

            if (self.power < 0) {
                self.log("somehow ran into negative power")

                self.power = 0
            }

            // TB Behemoth (§3.4.3): "WHENEVER your Power reaches 0, place a Segment
            // from your pool onto the Mantle." This is a generic 0-crossing watcher,
            // not a per-ability hook — TB's Power can reach 0 through any spend
            // (declaring a battle, a Move, a Summon, an enemy effect), and the
            // per-handler tbCheckBehemoth calls only cover TB's own abilities. That
            // gap meant a second Segment was never placed when TB hit 0 by attacking.
            // Checked after the negative-power clamps so a -1 -> 0 correction counts.
            if (setup.has(TB))
                TBExpansion.tbBehemothWatch()

            // XSS Katabatic Winds (designer v18 SB1): "When you drop to 0 Power
            // during the Action Phase, Move any number of Twisters from Land Areas
            // into a Single Sea Area." Generic 0-crossing watcher (same shape as
            // TB Behemoth): XSS's Power can reach 0 through its own spend or an
            // enemy effect, and AfterAction is the only per-action boundary. The
            // latch makes it an edge trigger and re-arms as soon as XSS has Power.
            if (setup.has(XSS)) {
                if (XSS.power > 0)
                    xssKatabaticZeroLatched = false
                else if (!xssKatabaticZeroLatched && XSSExpansion.katabaticEligible) {
                    xssKatabaticZeroLatched = true
                    return Force(KatabaticWindsMainAction(XSS, self))
                }
            }

            expansions.foreach(_.afterAction())

            factions.foreach(_.oncePerAction = $)

            // Dunwich Lavinia "Bride of the Old Ones": recompute the per-action protection
            // snapshot at this boundary so the NEXT action reads whether Lavinia shares an
            // Area with any Great Old One at its start. Only scan when Lavinia is enabled.
            if (options.contains(UseLaviniaWhateley))
                laviniaBrideActive = factions./~(_.units).%(u => u.uclass == LaviniaWhateley && u.region.inPlay)
                    .exists(u => factions.exists(_.at(u.region).goos.any))

            if (sbrTimingV2)
                sbrFlushKillPending()

            triggers()

            // Atlach-Nacha: Cosmic Web — immediate victory
            factions.find(f => f.upgrades.has(CosmicWeb)).foreach { winner =>
                log(winner.full, "won the game via", "Cosmic Web".styled("nt"))
                return GameOver($(winner))
            }

            // Two-pass CG: fire pending CG sources AFTER triggers/SBRs resolved
            if (fbCyclopeanGazePendingSources.any && fbCyclopeanGazePendingActor.isDefined) {
                val sources = fbCyclopeanGazePendingSources
                val actor = fbCyclopeanGazePendingActor.get
                fbCyclopeanGazePendingSources = $
                fbCyclopeanGazePendingActor = None
                CheckSpellbooksAction(FBCyclopeanGazePhaseAction(FB, actor, sources, fromBattle = false))
            }
            else if (game.nexed.any) {
                BBExpansion.postCGTriggers()
                fbeActionInProgress = true
                NextPlayerAction(self)
            }
            else {
                BBExpansion.postCGTriggers()
                fbeActionInProgress = true
                // Brown Jenkin Familiar: forced respawn for any faction with BJ in pool + 2 Power
                val bjFaction = factions.find(f => f.loyaltyCards.has(BrownJenkinCard) && f.allInPlay.%(_.uclass == BrownJenkin).none && f.pool(BrownJenkin).any && f.power >= 2 && f.allGates.onMapOrMoon.any)
                val afterBJ = bjFaction match {
                    case Some(f) => BrownJenkinFamiliarCheckAction(f, CheckSpellbooksAction(PreMainAction(self)))
                    case None => CheckSpellbooksAction(PreMainAction(self))
                }
                // CS Cosmic Landfall (SB3): the Ancients just built their 4th cathedral (armed by
                // CSExpansion.afterAction). Thread CS's free-Meteorite offer ahead of the normal
                // end-of-action continuation; the flag stays set if a rarer nexed/CG branch above
                // preempts this one, so the offer is never lost.
                val afterCS = if (setup.has(CS) && csCosmicLandfallPending)
                    CSCosmicLandfallCheckAction(CS, afterBJ)
                else
                    afterBJ

                // DGT God's Scale: now handled as an out-of-turn reaction in PreActionPromptsAction (like Devolve)
                afterCS
            }

        case EndTurnAction(f) =>
            f.acted = true

            tiReclaimEternalServitude(f)

            NextPlayerAction(f)

        case NextPlayerAction(_) if queue.any || game.nexed.any || game.battleResumePhase.any =>
            ProceedBattlesAction

        case NextPlayerAction(_) if factions.%(_.doom >= 30).any =>
            CheckSpellbooksAction(GameOverPhaseAction)

        case NextPlayerAction(prev) =>
            factions.foreach(_.acted = false)
            factions.foreach(_.battled = $)
            factions.foreach(_.oncePerRound = $)
            fbeShapestealingUsedThisActionPhase = false

            // PRM Speak Reality cleanup: clear state at end of target's turn
            if (prmSpeakRealityTarget.contains(prev)) {
                prmSpeakRealityTarget = None
                prmSpeakRealityAction = ""
                prmSpeakRealityPower = 0
                prmSpeakRealityMoveSpent = 0
                prmSpeakRealityLogged = false
            }

            // PRM Mother's Aid cleanup: clear controller at end of their turn
            if (prmYcgnaTemporaryController.contains(prev)) {
                prmYcgnaTemporaryController = None
                if (factions.has(PRM))
                    PRM.log(prev.name + "'s control of", Ycgnagnnisssz.name.styled(PRM), "ended")
            }

            round += 1

            factions.foreach { f =>
                f.active = (f.power > 0 || tiEternalServitudeApplies(f) || slEternalServitudeApplies(f)) && f.hibernating.not
                if (f.name.contains("Firstborn"))
                    println(s"[FB-TRACE] round=$round set-active: power=${f.power} hibernating=${f.hibernating} -> active=${f.active}")
            }

            // General turn-order guard (applies to every faction, not any one GOO/ability):
            // always rotate PAST the faction whose turn just ended (prev), wherever they
            // currently sit in the list. The old code blindly dropped factions.first,
            // assuming prev was always at the front. If anything re-enters
            // NextPlayerAction for prev while the list had already moved on (e.g. a
            // forced follow-up continuation firing after an out-of-turn interrupt),
            // dropping factions.first would rotate the WRONG faction out and leave prev
            // parked near the front — handing prev an extra turn and permanently
            // desyncing whose turn comes next. Rotating by prev's own index is a no-op
            // in the normal case (prev == factions.first, same result as before) and
            // self-corrects the rare desynced case. (Main build commit — DS Avatar
            // Thesis / Sleeper reactivation bug, 2026-11-01.)
            val prevIdx = factions.indexOf(prev)
            if (prevIdx > 0)
                log("[warn] turn order: " + prev + " was not at the front of the rotation (index " + prevIdx + ") — rotating past it anyway to avoid granting an extra turn")

            factions = if (prevIdx >= 0) factions.drop(prevIdx + 1) ++ factions.take(prevIdx + 1)
                       else factions.drop(1) ++ factions.take(1)

            val next = factions.first

            if (factions.exists(_.active)) {
                if (next.active)
                    log(CthulhuWarsSolo.DottedLine)

                CheckSpellbooksAction(PreMainAction(next))
            }
            else
                CheckSpellbooksAction(DragonAscendingInstantAction(DragonAscendingUpAction("power gather", EndPhasePromptsAction(next, factions))))

        case EndPhasePromptsAction(next, Nil) =>
            endActionPhasePrompts = false

            if (factions.exists(_.active))
                CheckSpellbooksAction(PreMainAction(factions.%(_.active).head))
            else
                Then(PowerGatherAction(next))

        case EndPhasePromptsAction(next, l) =>
            endActionPhasePrompts = true
            val asks = l./~{ f =>
                implicit val asking = Asking(f)

                + GroupAction("Before the end of Action Phase")

                if (f.onMap(HighPriest).any)
                    if (f.commands.has(UnspeakableOathOpportunityEndOfPhase) || f.commands.has(UnspeakableOathPrompt))
                        + SacrificeHighPriestPromptAction(f, EndPhasePromptsAction(next, l.but(f))).as("Sacrifice", HighPriest.styled(f))("Unspeakable Oath".hl)

                if (f.loyaltyCards.has(DimensionalShamblerCard) && f.at(ShamblerHold(f), DimensionalShamblerUnit).any)
                    if (f.commands.has(ShamblerOpportunityEndOfPhase) || f.commands.has(ShamblerPrompt))
                        + ShamblerDeployPromptAction(f, CheckSpellbooksAction(EndPhasePromptsAction(next, l.but(f)))).as(DimensionalShamblerUnit.styled(f), "to Map")("End of Action Phase")

                if (f == TB && game.tbShuddeMellEverAwakened && f.all(ShuddeMellSegment).any && f.needs(RemoveGatePlaceChthonianReq) && f.gates.any && f.pool(Chthonian).any && f.allInPlay.any)
                    if (f.commands.has(TBRemoveGateOpportunityEndOfPhase) || f.commands.has(TBRemoveGatePrompt))
                        + TBRemoveGatePlaceChthonianPromptAction(f, EndPhasePromptsAction(next, l.but(f))).as(RemoveGatePlaceChthonianReq.text.styled(TB))("End of Action Phase")

                |(asking.ask).%(_.actions.%!(_.isInfo).any)./(_.add(NeedOk).add(OutOfTurnRefresh(EndPhasePromptsAction(next, l))).add(SacrificeHighPriestAllowedAction).group(" ").skip(EndPhasePromptsAction(next, l.but(f))))
            }

            if (asks.any)
                MultiAsk(asks)
            else
                EndPhasePromptsAction(next, Nil)


        // PASS
        case PassAction(self) =>
            val p = self.power

            self.power = -1

            self.log("passed and forfeited", p.power)

            tiReclaimEternalServitude(self)

            EndAction(self)

        // CONTROL
        case AdjustGateControlAction(f, changed, then) if !inActionPhase =>
            // Bug fix: outside the action phase (Doom Phase, Gather Power, or
            // end-of-action-phase prompt window where endActionPhasePrompts=true),
            // the gate-control menu should be a no-op pass-through. Returning
            // UnknownContinue when changed=false caused a hard crash
            // ("unknown continue on AdjustGateControlAction(...,false,MainAction(...))")
            // when this option was reached after Action Phase wound down (e.g.
            // pending in continue queue or re-entered via OutOfTurnRefresh after
            // Tombstalker's Shepherd of the Crypt resolved during the gather→doom
            // transition). Match sibling cases ControlGateAction / AbandonGateAction
            // (lines below) which both Force(then) unconditionally outside action phase.
            Force(then)

        case AdjustGateControlAction(f, changed, then) =>
            Ask(f)
                .some((areas ++ tbMantleInPlay.??($(TB.mantle))).%(r => f.gates.has(r) || (abandonedGates.has(r) && (game.chaosGateRegions.has(r).not || f == DS) && gateControlBlockers(r).none))) { r =>
                    val blockers = gateControlBlockers(r)
                    val blocked = blockers.any
                    val l = f.at(r).%(_.canControlGate).sortBy(_.onGate.not).distinctBy(_.uclass)
                    val g = $[Any](f.gates.has(r).not.?("Abandoned gate").|("Gate"), "in", r)

                    val controlOptions = if (blocked) l./(u => Info(u.ref.full)(g : _*))
                    else l./(u =>
                        if (l.%(_.onGate).single./(_.uclass).has(u.uclass))
                            Info(u.ref.full)(g : _*)
                        else
                        if (l.%(_.onGate).single./(_.uclass).has(Acolyte) && u.uclass == HighPriest && f.commands.has(HighPriestGatesSkip))
                            Info(u.ref.full)(g : _*)
                        else
                            ControlGateAction(f, r, u, then).as(u.ref.full)(g : _*)
                    )

                    val abandonLabel = if (blockers.any) "Abandon - " + blockers.mkString(" & ").styled("lb") + " blocks taking control again"
                        else "Abandon"
                    controlOptions ++
                    (f.gates.has(r) && f.clings.not && f.commands.has(GateDiplomacySkipAbandon).not).$(AbandonGateAction(f, r, then).as(abandonLabel)(""))
                }
                .useIf(_ => inActionPhase)(_.add(OutOfTurnRefresh(AdjustGateControlAction(f, changed, then))))
                .group(" ")
                .doneIf(changed)(then)
                .cancelIf(changed.not)

        case ControlGateAction(f, r, u, then) if !inActionPhase =>
            Force(then)

        case ControlGateAction(f, r, u, then) if u.onGate =>
            Force(AdjustGateControlAction(f, true, then))

        case ControlGateAction(f, r, u, then) =>
            f.at(r).foreach(_.onGate = false)
            u.onGate = true

            if (f.gates.has(r).not) {
                f.gates :+= r
                f.abandoned :-= r

                f.log("took control of the gate in", r, "with", u)
            }
            else
                f.log("changed control of the gate in", r, "to", u)

            // Library at Celaeno: immediate tome acquisition when controlling a gate in a tome region
            if (board.isLibraryMap)
                LibraryExpansion.checkTomeAcquisition()

            // Gate occupy/abandon are unlimited free actions (place/remove
            // cultist on gate). They do NOT trigger CG — no unit movement occurs.
            Force(AdjustGateControlAction(f, true, then))

        case AbandonGateAction(f, r, then) if !inActionPhase =>
            Force(then)

        case AbandonGateAction(f, r, then) =>
            f.at(r).foreach(_.onGate = false)

            f.gates :-= r
            f.abandoned :+= r
            tbSBR4Gates = tbSBR4Gates.but(r)

            f.log("abandoned gate in", r)

            Force(AdjustGateControlAction(f, true, then))

        // MOVE
        case MoveMainAction(self) =>
            MoveContinueAction(self, false)

        case MoveContinueAction(self, moved) =>
            // HB Fix 108 (2026-06-10): during a Tenebrosum Move repeat, Sin (not
            // Power) funds each unit move (1 Sin per unit). Stop offering further
            // moves once the casting faction's Sin is exhausted. Otherwise use
            // the normal Power==0 stop condition.
            val tenebrosumMoveSin = dcTenebrosumGuard && dcTenebrosumMovePerUnit
            val outOfFunds = if (tenebrosumMoveSin) ((if (self == SL) slSin else dcSin) < 1) else self.canSpend(1).not
            if (outOfFunds)
                Then(MoveDoneAction(self))
            else {
                // Any faction may move a unit OFF the Moon (only BB may move TO it).
                val moonUnits = factions.has(BB).??(self.at(BB.moon).not(Moved).%(_.canMove))
                // PRM Mother's Aid: PRM cannot move Ycgn'àgnnisssz when she's controlled by an enemy
                val ownUnits = (self.units.nex.onMap.not(Moved).%(u =>
                    u.canMove && !(u.uclass == Ycgnagnnisssz && prmYcgnaTemporaryController.isDefined && prmYcgnaTemporaryController.get != self)
                ) ++ moonUnits).sortA
                // Mind Parasite: include parasitized enemy acolytes that this faction controls
                val parasitized : $[UnitFigure] = if (self.loyaltyCards.has(InsectsFromShaggaiCard))
                    factions.but(self)./~(e => e.units.nex.onMap.not(Moved).%(u => MindParasite.controller(u)(game).has(self)))
                else $
                // PRM Mother's Aid: include Ycgn'àgnnisssz when controlled by this faction
                val ycgnaControlled : $[UnitFigure] = if (factions.has(PRM) && prmYcgnaTemporaryController.contains(self) && self != PRM) {
                    val ycgna = PRM.goo(Ycgnagnnisssz)
                    if (ycgna.region.inPlay && !ycgna.tag(Moved)) $(ycgna) else $
                } else $
                val units = ownUnits ++ parasitized ++ ycgnaControlled

                if (units.none)
                    Then(MoveDoneAction(self))
                else
                if (moved) {
                    // PRM Speak Reality: during an enforced Move action, only allow "Done" if power >= required
                    val speakRealityActive = prmSpeakRealityTarget.contains(self) && prmSpeakRealityAction == "Move"
                    val canFinish = !speakRealityActive || prmSpeakRealityMoveSpent >= prmSpeakRealityPower

                    val askWithGroup = Ask(self)
                        .group("Moved", self.units.tag(Moved).mkString(", "))

                    val askWithButton = if (canFinish)
                        askWithGroup.add(MoveDoneAction(self).as("Done"))
                    else
                        askWithGroup.add(GroupAction("Must spend at least " + (prmSpeakRealityPower - prmSpeakRealityMoveSpent).power + " more (Speak Reality)"))

                    askWithButton
                        .each(units)(u => {
                            // DGT Cosmic Chaos: Conquests move for free during Move action with 1+ Power spent
                            val isCosmicChaos = setup.has(DGT) && self == DGT && DGT.can(CosmicChaos) && u.uclass == Conquest
                            val moveCost = isCosmicChaos.?(0).|(1)
                            MoveSelectAction(u.faction, u, u.region, moveCost).as(u.ref.full, "from", u.region)("Move", "another".hl, "unit", isCosmicChaos.??("(free via " + CosmicChaos.styled(DGT) + ")"))
                        })
                        // No .cancel here (matches original HRF): after a unit has moved, Cancel
                        // was a dead button that just re-showed this same Done / Move-another menu.
                } else
                    Ask(self)
                        .group("Move unit")
                        .each(units)(u => MoveSelectAction(u.faction, u, u.region, 1).as(u.ref.full, "from", u.region))
                        .cancel
            }

        case MoveSelectAction(self, u, from, cost) =>
            // PRM Mother's Aid: when an enemy controls Ycgn'àgnnisssz, moving her costs 0 Power
            val adjustedCost = if (u.uclass == Ycgnagnnisssz && prmYcgnaTemporaryController.contains(self) && self != PRM) 0 else cost

            var destinations = board.connected(from)

            if (self.has(Flight))
                destinations = areas.but(from).intersect(destinations ++ destinations./~(board.connected))

            if (u.uclass == Shantak)
                destinations = areas.but(from)

            // Any faction may move a unit FROM the Moon to any map area (the Moon is
            // adjacent to all regions). Only BB may move a unit TO the Moon.
            if (from == BB.moon)
                destinations = areas
            else if (self == BB)
                destinations = destinations :+ BB.moon

            // Shaggai: skip over Eradicated Areas (before the abilities that pin a unit)
            val shaggaiSkips = ShaggaiExpansion.skipOnly(self, u.uclass, from)(this)
            destinations = (destinations ++ shaggaiSkips).distinct

            // TB: Mantle adjacency — all factions may enter/leave via the
            // nominated adjacent areas (tbMantleAreas). TB also gets tentacle
            // areas via Subterrane.
            if (tbMantleInPlay) {
                println(s"[TB-MOVE-DEBUG] self=${self.short} from=${from} tbMantleAreas=${tbMantleAreas} has=${tbMantleAreas.has(from)} hasFlight=${self.has(Flight)}")
                if (self == TB) {
                    val mantleEdges = TBExpansion.tbMantleEdges(from)
                    if (mantleEdges.any)
                        destinations = (destinations ++ mantleEdges).distinct
                    // Owner request 2026-11-15: for a Shudde M'ell Part, also surface the
                    // combined Abyssal Cline (free move to Mantle) + Subterrane (Mantle to
                    // any Tentacle Area) shortcut as direct 1-hop destinations, so the bot's
                    // Move-scoring can pick the 2-hop path as a single option.
                    val clineEdges = TBExpansion.tbAbyssalClineSubterraneEdges(from, u.uclass)
                    if (clineEdges.any)
                        destinations = (destinations ++ clineEdges).distinct
                } else if (from.is[MantleHold]) {
                    destinations = (destinations ++ tbMantleAreas).distinct
                } else if (tbMantleAreas.has(from)) {
                    destinations = (destinations ++ $(TB.mantle)).distinct
                } else if (self.has(Flight) && board.connected(from).exists(tbMantleAreas.has)) {
                    // HB Fix (2026-07-07): Flight can reach Mantle if a 1-hop
                    // ground-adjacent area is itself Mantle-adjacent (i.e. the
                    // Mantle is reachable within Flight's normal 2-hop range:
                    // one ground hop then the Mantle-entry hop). Checking
                    // board.connected(from) (true 1-hop adjacency) rather than
                    // the already Flight-expanded `destinations` (already a
                    // 2-hop set) prevents a 3rd effective hop into the Mantle.
                    destinations = (destinations ++ $(TB.mantle)).distinct
                }
            }

            // DGT Dominion: areas with DGT units are adjacent for Move actions
            if (self == DGT && setup.has(DGT)) {
                val dgtAreas = DGT.units.onMap./(_.region).distinct
                if (dgtAreas.has(from))
                    destinations = (destinations ++ dgtAreas.but(from)).distinct
            }

            // DGT White Rider: enemy Units in Pestilence's Area cannot Move out
            if (setup.has(DGT) && self != DGT && DGT.has(WhiteRider)) {
                val pestilenceArea = DGT.units.%(_.uclass == Pestilence)./(_.region).headOption
                pestilenceArea.foreach { pestiArea =>
                    val unitFig = unit(u)
                    // If the unit is IN Pestilence's area, it cannot move out
                    if (from == pestiArea) {
                        destinations = $  // No destinations available
                    }
                }
            }

            // Tribulation v16 (TRB) Dominion: Areas with TRB Units are adjacent for Move actions.
            // Distinct faction from DGT above (different designer); same shape of effect, own code.
            if (self == TRB && setup.has(TRB)) {
                val trbAreas = TRB.units.onMap./(_.region).distinct
                if (trbAreas.has(from))
                    destinations = (destinations ++ trbAreas.but(from)).distinct
            }

            // TRB White Rider: enemy Units in Pestilence's Area cannot Move out
            if (setup.has(TRB) && self != TRB && TRBExpansion.front(TRBWhiteRider)) {
                val trbPestilenceArea = TRB.units.%(_.uclass == TRBPestilence)./(_.region).headOption
                trbPestilenceArea.foreach { pestiArea =>
                    if (from == pestiArea) {
                        destinations = $  // No destinations available
                    }
                }
            }

            // Yuggoth map: Slime Molds may not use a Move Action to enter the
            // Slime Sea Overlook ("No Slime Mold Area"). Paining and movement-like
            // abilities may still put them there — only the plain Move is barred —
            // so this filter lives here in destination generation, not in the
            // MoveAction handler.
            if (u.uclass == SlimeMoldMonster)
                destinations = destinations.%(_.name != "Slime Sea Overlook")

            val arriving = self.units.%(_.region.glyph.onMap).tag(Moved)./(_.region).distinct

            val l1 = destinations.%(arriving.contains) ++ destinations.%!(arriving.contains)

            val isOffMapMove = from == BB.moon || destinations.has(BB.moon) || from.is[MantleHold] || destinations.exists(_.is[MantleHold])
            val l2 = isOffMapMove.?(destinations).|( destinations.sortBy(to => direction(from, to)) )

            // HB Fix 108 (2026-06-10): during a Tenebrosum Move repeat, Sin (not
            // Power) funds the move, so the per-destination Power affordability
            // filter must be bypassed — otherwise a 0-power DC sees no legal
            // destinations despite having Sin. Tax (if any) is still paid by the
            // handler's payTax; the move loop is bounded by Sin in MoveContinue.
            val tenebrosumMoveSin = dcTenebrosumGuard && dcTenebrosumMovePerUnit
            val l3 = if (tenebrosumMoveSin) l2 else l2.%(self.affords(adjustedCost))

            Ask(self)
                .each(l3)(to => {
                    val viaCline = self == TB && TBExpansion.tbAbyssalClineSubterraneEdges(from, u.uclass).has(to)
                    MoveAction(self, u, from, to, adjustedCost).as(
                        ConnectionGlyph(from, to) + to.toString, self.iced(to) + ShaggaiExpansion.lossNote(shaggaiSkips.has(to)),
                        (isOffMapMove || viaCline || to == BB.moon || to.is[MantleHold]).?("").|( s"""<img class=direction src="${Overlays.imageSource("move-deg-" + direction(from, to))}" />""" ),
                        (self == TB).??(TBExpansion.tbSubterraneTag(from, to, u.uclass))
                    )("Move", u, (cost == 0).??("for free"), "from", from, "to")
                })
                .cancelIf(cost > 0)
                .skipIf(cost == 0)(MoveContinueAction(self, true))

        case MoveDoneAction(self) =>
            // Burrow regains Power only for real Power the Sleeper actually SPENT moving.
            // During an Eternal-Servitude turn (slEternalServitudeGranted) the Sleeper began
            // at 0 real Power and every move was funded by the ephemeral 2-Power ES grant,
            // which is reclaimed to 0 at turn end and must never convert into retained or
            // extra resources (see tiReclaimEternalServitude / slEternalServitudeApplies).
            // So suppress Burrow's +1 for the ES turn — no real Power was spent.
            // Bug r_tFW54lHu: game "Power and Colour" ~action 1737, SL copying TI's Eternal
            // Servitude via Ancient Sorcery wrongly recovered 1 Power from Burrow.
            if (self.can(Burrow) && !(self == SL && slEternalServitudeGranted) &&
                self.units.%(u => u.tag(Moved))./(u => 1 - u.count(MovedForFree) + u.count(MovedForExtra)).sum > 1) {
                self.power += 1
                self.log("recovered", 1.power, "from", Burrow)
            }

            // Stalk (TB §1.10 SB1): "Immediately after any faction's Move Action,
            // you may relocate a single Cultist to a Moved Unit's Area."
            // Collect moved units' destinations before clearing Moved tags.
            val tbStalkDests : $[Region] = if (setup.has(TB) && TB.can(Stalk) && TB.allInPlay.%(_.uclass.utype == Cultist).any)
                self.units.%(_.tag(Moved))./(_.region).distinct
            else $()

            self.units.foreach(_.remove(Moved))
            self.units.foreach(_.remove(MovedForFree))
            self.units.foreach(_.remove(MovedForExtra))

            // Fire Stalk prompt if TB has the spellbook and units moved
            // Respects command options: Always prompt, or Skip unless conditions met
            if (tbStalkDests.any) {
                val shouldPrompt = TB.commands.has(TBStalkPrompt) || {
                    val f = TB
                    var reasons = false
                    if (f.commands.has(TBStalkThreatToGate))
                        reasons = reasons || tbStalkDests.exists(r => f.gates.has(r))
                    if (f.commands.has(TBStalkThreatToGOO))
                        reasons = reasons || tbStalkDests.exists(r => f.all(GOO).exists(_.region == r))
                    if (f.commands.has(TBStalkThreatOfCapture))
                        // Only count Cultists that can actually be Captured. Tentacles are
                        // Cultist-type but Thousand Writhing Maws makes them uncapturable, so
                        // an enemy Monster/GOO moving next to a lone Tentacle is no capture
                        // threat and must not trigger this condition.
                        reasons = reasons || tbStalkDests.exists(r => f.at(r).%(u => u.uclass.utype == Cultist && u.uclass.canBeCaptured(u)).any && self != f)
                    if (f.commands.has(TBStalkThreatNoTBUnit))
                        reasons = reasons || tbStalkDests.exists(r => f.at(r).none)
                    if (f.commands.has(TBStalkThreatTBMoves))
                        // "...TB moves a Unit": prompt when TB itself is the faction that just
                        // moved (self == TB), so TB can chain a Stalk relocation off its own Move.
                        reasons = reasons || (self == f)
                    reasons
                }
                if (shouldPrompt)
                    TBStalkMainAction(TB, tbStalkDests, self)
                else
                    EndAction(self)
            }
            else
                EndAction(self)

        // Bubastis Moon Guard (Fix 45, v2.4.13): block any non-BB unit move
        // whose destination is the Moon. MoveSelectAction already filters
        // Moon out of destination lists for non-BB factions, but this is a
        // belt-and-suspender check at the action-execution layer so any
        case MoveAction(self, u, o, r, cost) if u.region.glyph == Prison =>
            println(s"[PRISON-GUARD-TRACE] Blocked move of ${u.ref} from prison to ${r}. Unit is in ${u.region}.")
            if (cost > 0 && !dcTenebrosumGuard)
                self.payPower(cost, "on move")
            MoveContinueAction(self, true)

        // future spell/ability that constructs a MoveAction directly cannot
        // sneak a non-BB unit onto the Moon. Catnapping is the sole way for
        // a non-BB unit to enter the Moon; Catnapping mutates u.region
        // directly in FactionBB.scala, not via MoveAction.
        case MoveAction(self, u, o, r, cost) if self != BB && r == BB.moon =>
            self.log("move of", u, "to", BB.moon, "blocked: only BB units may enter the Moon (Catnapping is the sole exception)")
            EndAction(self)

        case MoveAction(self, u, o, r, cost) if self != TB && r.is[MantleHold] && !tbMantleAreas.has(o) && !self.has(Flight) =>
            self.log("move of", u, "to", TB.mantle, "blocked: must enter via adjacent areas")
            EndAction(self)

        case MoveAction(self, u, o, r, cost) =>
            if (u.region != o)
                println(s"[MOVE-MISMATCH-TRACE] ${u.ref} expected origin=${o} but actual region=${u.region} (glyph=${u.region.glyph}). Moving to ${r}.")
            val t = self.payTax(r)

            // HB Fix 101 (2026-06-08): on a Tenebrosum repeat (sin-paid), skip
            // the power debit — Sin was already debited in DCTenebrosumRepeatAction.
            if (cost > 0 && !dcTenebrosumGuard) {
                self.payPower(cost, "on move")
                // Track power spent for Speak Reality Move enforcement
                if (prmSpeakRealityTarget.contains(self) && prmSpeakRealityAction == "Move")
                    prmSpeakRealityMoveSpent += cost
            }

            // HB Fix 108 (2026-06-10): Tenebrosum Move repeat charges 1 Sin PER
            // UNIT moved (not a flat 1 Sin for all units). Debit here, once per
            // resolved unit move, from the casting faction's Sin pool.
            if (dcTenebrosumGuard && dcTenebrosumMovePerUnit) {
                if (self == SL) slSin -= 1 else dcSin -= 1
            }

            u.region = r
            u.add(Moved)
            u.onGate = false

            if (cost + t > 1)
                u.add((cost + t - 1).times(MovedForExtra))

            if (cost + t == 0)
                u.add(MovedForFree)

            // Track Ghato paid moves for anti-ping-pong
            if (self == FB && u.uclass == Ghatanothoa && cost > 0)
                fbGhatoLastMoveOrigin = Some(o)

            // HB Fix 120 (2026-06-19): Tenebrosum multi-unit move log fix.
            // The one-shot dcTenebrosumPrefixPending flag is consumed by the
            // first unit's log call; subsequent units fell through to the
            // generic "moved" log. Re-arm the prefix before EVERY unit's log
            // when inside a Tenebrosum per-unit move so all units get the
            // correct "used Tenebrosum to move ... (1 Sin)" entry.
            if (dcTenebrosumGuard && dcTenebrosumMovePerUnit) {
                dcTenebrosumPrefixPending = true
                dcTenebrosumPrefixFaction = self
                dcTenebrosumPrefixCost = 1
            }

            self.log("moved", u, "from", o, "to", r, (self == TB).??(TBExpansion.tbSubterraneTag(o, r, u.uclass)))

            // Catnapping refund: if a non-BB unit moves OFF the Moon and its owner paid
            // Power, BB gains that same amount of Power. Logged AFTER the move so the
            // credit follows the movement in the game log. (Special-movement powers that
            // bypass MoveAction credit BB via game.creditCatnappingOffMoon instead.)
            if (factions.has(BB) && BB.can(Catnapping) && self != BB && o == BB.moon && cost > 0) {
                BB.power += cost
                BB.log(Catnapping.styled(BB) + ": gained", cost.power, "from", self.full, "moving off", BB.moon)
            }

            logElderThingMovementBlocks(u, r)

            // Universal CG trigger: any non-FB unit moving into a region with
            // an FB Revenant or Ghatanothoa must fire CG. The snapshot-delta
            // path in FBExpansion can miss sub-chain moves (multi-move actions,
            // unlimited BG Dark Young relocations, etc.); record the destination
            // region unconditionally so FB's AfterAction picks it up via the
            // fbCyclopeanGazeActionRegions list.
            if (self != FB && u.uclass.utype != Building && fbHasCGActive &&
                FB.units.exists(uf => uf.region == r && (uf.uclass == RevenantOfKnaa || uf.uclass == Ghatanothoa)))
                fbCyclopeanGazeActionRegions :+= r

            // Must stay a bare (inline) Force, NOT Then(...): MovedAction and
            // MoveContinueAction are deterministic, so recording them only adds
            // a write that every client races to post, stalling the chain before
            // the "Move another unit / Done" prompt (game "Dread as Space"). Old
            // journals also never contain them, so Then broke their replays.
            // Yuggoth: offer to bring along this Faction's Brain Cylinders from the origin
            // (they cannot Move on their own); the offer resumes with MovedAction.
            if (YuggothExpansion.carriableCylinders(self, u, o, r).any)
                BrainCylinderCarryOfferAction(self, u, o, r)
            else
                MovedAction(self, u, o, r)

        case MovedAction(self, u, o, r) =>
            MoveContinueAction(self, true)

        // Base-game fallback for the Chronophage entry point. NeutralMonstersExpansion
        // handles this when neutral monsters/terrors are in play; when they are not,
        // the action still reaches here (powers wrap their continuation unconditionally),
        // so just continue to the caller's own continuation.
        case CronophageAfterMoveAction(self, then) =>
            Force(then)

        // ATTACK
        case AttackMainAction(f, l, effect) =>
            val ee = factionlike.but(f)
            val ll = l.sortBy(r => ee.%(_.present(r))./(e => f.strength(f.at(r), e)).maxOr(0)).reverse

            val variants = ll./~(r => ee.%(_.present(r)).%(f.canAttack(r)).%(e => effect.any || dcTenebrosumGuard || affordsAttack(f, r, e)).sortBy(e => -e.strength(e.at(r), f))./(e => r -> e))

            Ask(f)
                .each(variants)((r, e) =>
                    if (board.isLibraryMap && tomeHolders.get(TomeBarrier).flatten.has(e) && !tomeOverdue.getOrElse(TomeBarrier, false))
                        BarrierMenuOpenAction(f, r, e, effect)
                    else
                        AttackAction(f, r, e, effect))
                .group(" ")
                .cancelIf(effect.none)
                .cancelIf(effect.has(EnergyNexus))
                .skipIf(effect.has(FromBelow))(ProceedBattlesAction)

        case AttackAction(self, r, f, effect) =>
            // Library at Celaeno: safety-net check (BarrierMenuOpenAction is the normal
            // entry from the picker; this catches any caller bypassing the picker).
            if (board.isLibraryMap && !barrierPaid && tomeHolders.get(TomeBarrier).flatten.has(f) && !tomeOverdue.getOrElse(TomeBarrier, false)) {
                barrierPaid = true
                return Force(BarrierCheckAction(self, f, AttackAction(self, r, f, effect)))
            }
            barrierPaid = false

            if (f.at(r).none) {
                return AfterAction(self)
            }

            // Alt Ancients Crusade: battle declaration costs 0 when defending player has >= attacker's power
            val crusadeFreeBattle = this.crusadeFreeBattle(self, f)

            // HB Fix 101 (2026-06-08): on a Tenebrosum repeat (sin-paid), skip
            // the power debit — Sin was already debited in DCTenebrosumRepeatAction.
            if (effect.has(FromBelow).not && !dcTenebrosumGuard && !crusadeFreeBattle) {
                // The Invasion — Unquenchable Thirst (§1.8): in Baphomet's Area TI pays
                // 1 Doom instead of 1 Power to Attack. Mandatory, cannot be disabled.
                if (tiUnquenchable(self, r)) {
                    self.doom -= 1
                    self.log(UnquenchableThirst.styled(TI) + ": paid", 1.doom, "to Attack in", r)
                } else
                    self.payPower(1, "on attack")
            }

            if (crusadeFreeBattle)
                self.log(Crusade.styled(AN) + ": free battle (defender has equal or greater Power)")

            self.payTax(r)

            // Ghatanothoa's combat = FB's Power AFTER the battle's power cost is spent,
            // INCLUDING the Infernal Pact discount. The FBExpansion AttackAction intercept
            // pre-adds the consumed IP discount to FB.power as a transient boost (so the
            // base `self.power -= 1` nets to the discounted cost). Snapshotting BEFORE the
            // deduct therefore captured the inflated pre-cost power (e.g. real 4 power +
            // 1 IP boost = 5), giving Ghatanothoa one combat die too many. Snapshot HERE —
            // after the attack cost and tax are paid — to record the true post-payment
            // power. (Reverses Round 8 Bug 60, per owner ruling.) For a non-FB attacker
            // FB.power isn't changed by this action, so the value is unaffected.
            if (factions.has(FB))
                fbPowerAtBattleStart = FB.power

            self.log("battled", f, "in", r, effect./("with " + _).|(""))

            if (effect.has(FromBelow))
                game.queue = game.queue.take(1) ++ $(new Battle(r, self, f, effect)) ++ game.queue.drop(1)
            else
                game.queue = game.queue.take(0) ++ $(new Battle(r, self, f, effect)) ++ game.queue.drop(0)

            // Round 8 Bug 40: also check facedown state for IGOO spellbooks
            if (effect.has(FromBelow).not && self.has(FromBelow) && !self.oncePerGame.has(FromBelow) && self.at(r)(Nyogtha).any && !self.all(Nyogtha).exists(u => ElderThingMindControl.suppresses(u))) {
                val l = self.all(Nyogtha)./(_.region).but(r).diff(self.battled)
                if (l.any)
                    return Force(AttackMainAction(self, l, |(FromBelow)))
            }

            ProceedBattlesAction

        case ProceedBattlesAction =>
            if (game.nexed.any && battle.any) {
                game.nexed = $

                // Re-validate battle after Energy Nexus action (units may have been captured/removed)
                val b = battle.get
                var attackerUnits = b.attacker.at(b.arena)
                val defenderUnits = b.defender.at(b.arena)
                // Grasping Dead: only TombHerds count for TS attacker validity
                if (b.effect == |(GraspingDead) && b.attacker == TS)
                    attackerUnits = attackerUnits.%(_.uclass == TombHerd)
                if (attackerUnits.none || defenderUnits.none) {
                    if (attackerUnits.none)
                        b.attacker.log("had no units remaining in", b.arena, "after", EnergyNexus)
                    if (defenderUnits.none)
                        b.defender.log("had no units remaining in", b.arena, "after", EnergyNexus)
                    game.battleResumePhase = None
                    battle = None
                    return Force(AfterAction(b.attacker))
                }
                b.attacker.log("proceeded to battle", b.defender, "in", b.arena)
                if (game.battleResumePhase.any) {
                    game.battleResumePhase = None
                    b.attackers.forces = attackerUnits
                    b.defenders.forces = defenderUnits
                    return b.jump(PreRoll)
                } else {
                    return b.proceed()
                }
            } else {
                // REPLAY SAFETY: letting Energy Nexus interrupt here even though the faction
                // already acted (Grasping Dead chain exemption) can retroactively change what a
                // game already recorded before this exemption existed. If replay's next hint is
                // an ordinary battle-continuation action, the old game actually continued straight
                // into battle instead — honor that recorded path rather than newly diverting into
                // an Energy Nexus interrupt (desyncs replay otherwise: "unknown continue on ...").
                val graspingDeadNexusBlockedByReplay = game.nextReplayActionHint.exists(h =>
                    h.startsWith("PreBattleDoneAction") || h.startsWith("BattleRollAction") || h.startsWith("CthughaCombatChoose"))
                factions.%(f => game.nexed.none && f.can(EnergyNexus) && queue.exists(b => f.at(b.arena)(Wizard).any) && (f.acted.not || (queue.exists(_.effect.has(GraspingDead)) && !graspingDeadNexusBlockedByReplay))).foreach { f =>
                    game.nexed = queue.%(_.attacker == queue.first.attacker)./(_.arena).%(r => f.at(r)(Wizard).any)
                    f.log("interrupted battle", queue.exists(_.effect.has(EnergyNexus)).??("again"), "with", EnergyNexus)
                    // Energy Nexus grants ONE action. Reset acted so the Grasping Dead exemption
                    // (which fires this interrupt even when acted=true) reaches the FULL MainAction
                    // menu; the action taken flips acted back to true, landing on the terminator.
                    f.acted = false
                    return Force(PreMainAction(f))
                }

                battle = queue.starting

                // Round 8 Bug 60: removed the fbPowerAtBattleStart snapshot here. It used to
                // capture FB.power at battle proceed time, but that's AFTER AttackAction deducted
                // the 1 power for the attack. The snapshot is now taken in AttackAction BEFORE
                // the deduct (line ~2537), giving the correct pre-battle value.

                queue = queue.drop(1)

                if (game.nexed.any && game.nexed.has(battle.get.arena)) {
                    game.nexed = $

                    // Re-validate battle after Energy Nexus action
                    val b = battle.get
                    var attackerUnits = b.attacker.at(b.arena)
                    val defenderUnits = b.defender.at(b.arena)
                    // Grasping Dead: only TombHerds count for TS attacker validity
                    if (b.effect == |(GraspingDead) && b.attacker == TS)
                        attackerUnits = attackerUnits.%(_.uclass == TombHerd)
                    if (attackerUnits.none || defenderUnits.none) {
                        if (attackerUnits.none)
                            b.attacker.log("had no units remaining in", b.arena, "after", EnergyNexus)
                        if (defenderUnits.none)
                            b.defender.log("had no units remaining in", b.arena, "after", EnergyNexus)
                        game.battleResumePhase = None
                        battle = None
                        Force(AfterAction(b.attacker))
                    }
                    else {
                        b.attacker.log("proceeded to battle", b.defender, "in", b.arena)

                        // Energy Nexus PB: resume at PreRoll (skip pre-battle to avoid double Devour)
                        if (game.battleResumePhase.any) {
                            game.battleResumePhase = None
                            b.attackers.forces = attackerUnits
                            b.defenders.forces = defenderUnits
                            b.jump(PreRoll)
                        } else {
                            b.proceed()
                        }
                    }
                } else {
                    battle.get.proceed()
                }
            }

        // CAPTURE
        case CaptureMainAction(self, l, effect) =>
            val variants = l./~ { r =>
                self.enemies.%(self.canCapture(r))./ { f =>
                    CaptureAction(self, r, f, effect).as(f.at(r).cultists./(_.uclass).distinct.single./(_.name).|(Cultist.name).styled(f))("Capture", for1PowerWithTax(r, self), "in", r, self.iced(r))
                }
            }

            Ask(self)
                .list(variants)
                .group(" ")
                .cancelIf(effect.none)
                .skipIf(effect.has(FromBelow))(EndAction(self))

        case CaptureAction(self, r, f, effect) =>
            // HB Fix 101 (2026-06-08): on a Tenebrosum repeat (sin-paid), skip
            // the power debit — Sin was already debited in DCTenebrosumRepeatAction.
            if (effect.has(FromBelow).not && !dcTenebrosumGuard) {
                // The Invasion — Unquenchable Thirst (§1.8): in Baphomet's Area TI pays
                // 1 Doom instead of 1 Power to Capture. Mandatory, cannot be disabled.
                if (tiUnquenchable(self, r)) {
                    self.doom -= 1
                    self.log(UnquenchableThirst.styled(TI) + ": paid", 1.doom, "to Capture in", r)
                } else
                    self.payPower(1, "on capture")
            }

            if (effect.has(FromBelow).not || self.all(Nyogtha)./(_.region).but(r).any)
                self.payTax(r)

            // Tribulation v16 (TRB) God's Scales (Black Rider back side): TRB gains Power
            // whenever an enemy performs the Capture a Cultist Action while Famine is in play.
            if (setup.has(TRB) && !dcTenebrosumGuard)
                TRBExpansion.godsScalesOnCapture(self)

            // MindParasiteCultist: insect owner and original faction can't use normal capture (separate flow for insect owner)
            // Thousand Writhing Maws: Tentacles cannot be Captured — filter out units whose canBeCaptured returns false
            val l = f.at(r).cultists.%(u => u.uclass.canBeCaptured(u)).%(u => u.uclass != MindParasiteCultist || (self != f && !mindParasiteOriginalFaction.get(u.ref).has(self))).sortBy(u => u.uclass.cost * 10 + u.onGate.??(5))
            if (l.none) {
                EndAction(self)
            } else {
                val ll = f.clings.?(l.take(1)).|(l)
                Ask(f).each(ll)(u => CaptureTargetAction(f, r, self, u, effect).as(u.ref.full)(self, "captures in", r))
            }

        case CaptureTargetAction(self, r, f, u, effect) =>
            val unitFig = unit(u)
            // Great Race of Yith: detect Possession-overridden captures
            val yithPresent = f.at(r, GreatRaceOfYith).any
            // [2026-05-23] Possession overrides normal blockers (enemy GOO/Terror/Monster)
            // Enemy faction here is the unit's owner (not necessarily self)
            val victimOwner = unitFig.faction
            val overrideUsed = yithPresent && (victimOwner.at(r, GOO).any || victimOwner.at(r, Terror).any || victimOwner.at(r, Monster).any)
            // Brain Cylinder (Yuggoth): the capturing Faction (f) may Convert the captured
            // Cylinder into one of their own, instead of a normal capture -- but only while
            // f is still under their own 4-Cylinder cap. At the cap, Convert isn't offered
            // and this falls through to a normal capture (held for Sacrifice at next Gather Power).
            if (unitFig.uclass == BrainCylinderCultist && YuggothExpansion.canTakeCylinder(f)) {
                Ask(f)
                    .add(BrainCylinderConvertAction(f, r, self, u, yithPresent, overrideUsed, effect))
                    .add(BrainCylinderSacrificeAction(f, r, self, u, yithPresent, overrideUsed, effect))
            } else
            // If MPC captured by third faction, unparasitize first — restore to original faction, then capture that acolyte
            if (unitFig.uclass == MindParasiteCultist) {
                val origFac = mindParasiteOriginalFaction.get(u)
                MindParasite.unparasitize(unitFig)
                val restored = origFac./~(of => of.at(r, Acolyte).lastOption)
                if (restored.any) {
                    val victim = restored.get
                    fbeCaptureInProgress = true
                    eliminate(victim)
                    fbeCaptureInProgress = false
                    victim.region = f.prison
                    f.log("captured", victim, "in", r, effect./("with " + _).|(""))
                } else {
                    f.log("captured an Acolyte in", r, effect./("with " + _).|(""))
                }
                afterCapture(f, r, yithPresent, overrideUsed, effect)
            } else {
                fbeCaptureInProgress = true
                eliminate(unitFig)
                fbeCaptureInProgress = false
                unitFig.region = f.prison
                f.log("captured", unitFig, "in", r, effect./("with " + _).|(""))
                afterCapture(f, r, yithPresent, overrideUsed, effect)
            }

        // Brain Cylinder: capturing Faction (self) converts the captured Cylinder into
        // one of their own color, in the same place it was captured. This still counts
        // as a Capture for Spellbooks/Abilities (Capture Cultist is still satisfied below).
        case BrainCylinderConvertAction(self, r, victimOwner, ur, yithPresent, overrideUsed, effect) =>
            val unitFig = unit(ur)
            val region = unitFig.region
            val onGate = unitFig.onGate
            fbeCaptureInProgress = true
            eliminate(unitFig)
            fbeCaptureInProgress = false
            YuggothExpansion.placeCylinder(self, region, onGate)
            self.log("captured and Converted", victimOwner.full + "'s", "Brain Cylinder".styled(victimOwner), "in", r, effect./("with " + _).|(""))
            afterCapture(self, r, yithPresent, overrideUsed, effect)

        // Brain Cylinder: capturing Faction (self) instead takes a normal capture (held
        // for Sacrifice at the next Gather Power) -- offered when self chooses not to
        // Convert, or forced when self is already at their own 4-Cylinder cap.
        case BrainCylinderSacrificeAction(self, r, victimOwner, ur, yithPresent, overrideUsed, effect) =>
            val unitFig = unit(ur)
            fbeCaptureInProgress = true
            eliminate(unitFig)
            fbeCaptureInProgress = false
            unitFig.region = self.prison
            self.log("captured", unitFig, "in", r, effect./("with " + _).|(""))
            afterCapture(self, r, yithPresent, overrideUsed, effect)

        // Mind Parasite: separate capture flow — single menu with region-grouped targets
        case MindParasiteCaptureMainAction(self) =>
            val mpTargets = self.units.%(_.uclass == MindParasiteCultist).%(_.region.onMapOrMoon).%(u => !mindParasiteCaptureRejected.has(u.ref))
            val variants = mpTargets./(_.region).distinct./~ { r =>
                self.at(r).%(_.uclass == MindParasiteCultist).%(u => !mindParasiteCaptureRejected.has(u.ref))./(u =>
                    MindParasiteCaptureTargetAction(self, r, u.ref).as(u.ref.full)("Capture", for1PowerWithTax(r, self), "in", r, self.iced(r))
                )
            }
            Ask(self)
                .list(variants)
                .group(" ")
                .cancel

        case MindParasiteCaptureTargetAction(self, r, ur) =>
            self.power -= 1
            self.payTax(r)
            val unitFig = unit(ur)
            val origFac = mindParasiteOriginalFaction.get(ur)
            if (origFac.any) {
                Ask(origFac.get)
                    .add(MindParasiteBlockCaptureAction(origFac.get, self, r, ur))
                    .add(MindParasiteAllowCaptureAction(origFac.get, self, r, ur))
            } else {
                fbeCaptureInProgress = true
                eliminate(unitFig)
                fbeCaptureInProgress = false
                unitFig.region = self.prison
                self.log("captured", unitFig, "in", r)
                self.satisfy(CaptureCultist, "Capture Cultist")
                EndAction(self)
            }

        // Mind Parasite: original faction blocks capture — refund power, back to main menu
        case MindParasiteBlockCaptureAction(self, captor, r, ur) =>
            self.log("did not allow their mind parasited Acolyte to be captured in", r)
            captor.power += 1
            mindParasiteCaptureRejected :+= ur
            Force(MainAction(captor))

        // Mind Parasite: original faction allows capture
        case MindParasiteAllowCaptureAction(self, captor, r, ur) =>
            self.log("allowed their mind parasited Acolyte to be captured in", r)
            val unitFig = unit(ur)
            MindParasite.unparasitize(unitFig)
            val restored = self.at(r, Acolyte)
            if (restored.any) {
                val victim = restored.last
                fbeCaptureInProgress = true
                eliminate(victim)
                fbeCaptureInProgress = false
                victim.region = captor.prison
                captor.log("captured", victim, "in", r)
                captor.satisfy(CaptureCultist, "Capture Cultist")
                if (factions.has(FB))
                    fbCyclopeanGazeActionRegions :+= r
            }
            EndAction(captor)

        // CAT FROM VENUS — HONEYMOON
        case CatFromVenusCaptureMainAction(self) =>
            val venusRegions = self.all(CatFromVenus)./(_.region).distinct.%(_.onMapOrMoon)
            val variants = venusRegions.filter(r => self.enemies.exists(e => self.canCapture(r)(e))).flatMap { r =>
                self.enemies.filter(self.canCapture(r)).flatMap { f =>
                    val cultists = f.at(r).cultists.%(u => u.uclass.canBeCaptured(u))
                    if (cultists.any)
                        Some(CatFromVenusCaptureAction(self, r, f).as(f.name.styled(f))(r.toString))
                    else
                        None
                }
            }
            // Always ask, even for a single target: this menu step is Soft, so only the picked capture is a recorded move.
            Ask(self)
                .list(variants)
                .cancel

        case CatFromVenusCaptureAction(self, r, f) =>
            self.payPower(1, "on capture")
            self.payTax(r)
            val l = f.at(r).cultists.%(u => u.uclass.canBeCaptured(u)).%(u => u.uclass != MindParasiteCultist || (self != f && !mindParasiteOriginalFaction.get(u.ref).has(self))).sortBy(u => u.uclass.cost * 10 + u.onGate.??(5))
            if (l.none) {
                EndAction(self)
            } else {
                val ll = f.clings.?(l.take(1)).|(l)
                Ask(f).each(ll)(u => CatFromVenusCaptureTargetAction(f, r, self, u.ref).as(u.ref.full)(self, "captures in", r))
            }

        case CatFromVenusCaptureTargetAction(self, r, f, ur) =>
            val unitFig = unit(ur)
            val victimOwner = unitFig.faction
            // Handle Mind Parasite special case
            if (unitFig.uclass == MindParasiteCultist) {
                val origFac = mindParasiteOriginalFaction.get(ur)
                MindParasite.unparasitize(unitFig)
                val restored = origFac./~(of => of.at(r, Acolyte).lastOption)
                if (restored.any) {
                    val victim = restored.get
                    fbeCaptureInProgress = true
                    eliminate(victim)
                    fbeCaptureInProgress = false
                    f.power += 1
                    f.log("Honeymoon".styled("nt") + ":", CatFromVenus.styled(f), "captured", victim, "in", r + ",", f, "gained", 1.power + ",", victim, "returned to", victimOwner.name + "'s Pool")
                } else {
                    f.power += 1
                    f.log("Honeymoon".styled("nt") + ":", CatFromVenus.styled(f), "captured an Acolyte in", r + ",", f, "gained", 1.power + ", Acolyte returned to", victimOwner.name + "'s Pool")
                }
            } else {
                fbeCaptureInProgress = true
                eliminate(unitFig)
                fbeCaptureInProgress = false
                f.power += 1
                f.log("Honeymoon".styled("nt") + ":", CatFromVenus.styled(f), "captured", unitFig, "in", r + ",", f, "gained", 1.power + ",", unitFig, "returned to", victimOwner.name + "'s Pool")
            }
            f.satisfy(CaptureCultist, "Capture Cultist")
            if (factions.has(FB))
                fbCyclopeanGazeActionRegions :+= r
            EndAction(f)

        // BUILD
        case BuildGateMainAction(self, locations) =>
            Ask(self).each(locations.sortBy(self.taxIn))(r => BuildGateAction(self, r)).cancel

        case BuildGateAction(self, r) if r != BB.moon =>
            // HB Fix 101 (2026-06-08): on a Tenebrosum repeat (sin-paid), skip
            // the power debit — Sin was already debited in DCTenebrosumRepeatAction.
            if (!dcTenebrosumGuard)
                self.payPower(3 - self.has(UmrAtTawil).??(1), "on build gate")
            self.payTax(r)
            gates :+= r
            self.oncePerAction :+= UmrAtTawil
            self.log("built a gate in", r)
            // Firstborn (FB): Crater building ability -- any gate built in a Crater region is immediately destroyed
            if (factions.has(FB) && fbCraters.has(r)) {
                FBExpansion.checkCraterDestroysGate(r)
            }
            // Primeval: a Gate built on a Glacier is covered at once
            coverGate(r)
            // Round 8 Bug 54: building a gate is a zero-delta action (no unit movement),
            // so it doesn't trigger CG via the snapshot delta. Register it as a CG edge case.
            if (factions.has(FB))
                fbCyclopeanGazeActionRegions :+= r
            // TB: immediately prompt Mantle overlay if 2 adjacent gates now exist
            if (self == TB && TB.needs(OverlayMantleReq) && !tbMantleInPlay) {
                val ownGates = TB.gates
                val adjacentPairs = ownGates./~(r1 =>
                    ownGates.%(r2 => r1 != r2 && board.connected(r1).has(r2))./(r2 => (r1, r2)))
                    .map { case (a, b) => if (a.hashCode <= b.hashCode) (a, b) else (b, a) }.distinct
                if (adjacentPairs.any)
                    Force(TBOverlayMantleMainAction(TB))
                else
                    EndAction(self)
            }
            else
                EndAction(self)

        // RECRUIT
        case RecruitMainAction(self, uc, l) =>
            val (a, b) = l.partition(abandonedGates.contains)
            Ask(self).each(a ++ b)(r => RecruitAction(self, uc, r)).cancel

        case RecruitAction(self, uc, r) =>
            val cost = self.recruitCost(uc, r)
            // HB Fix 101 (2026-06-08): on a Tenebrosum repeat (sin-paid), skip
            // the power debit. HB Fix 130 (2026-09-07): like Summon (Fix 117),
            // the broadened Recruit chooser lets the player pick a DIFFERENT
            // cultist class than the one DCTenebrosumRepeatAction pre-debited
            // Sin for — so debit Sin HERE at the actual picked unit's cost
            // instead, and set the log-prefix cost so the one-line log shows
            // the real Sin spent.
            val ipUsed = if (!dcTenebrosumGuard)
                self.payPower(cost, "on recruit")
            else {
                if (self == SL) slSin -= cost else dcSin -= cost
                dcTenebrosumPrefixCost = cost
                0
            }
            self.payTax(r)
            // Bloated Woman: check if unit is on a VelvetFanHold — pay BW owner instead
            val onCard = self.units.%(u => u.uclass == uc && u.region.is[VelvetFanHold])
            if (onCard.any) {
                val u = onCard.head
                val bwOwner = u.region.asInstanceOf[VelvetFanHold].faction
                u.region = r
                // HB Fix 112b (2026-07-11): clear stale onGate when returning from VelvetFanHold
                u.onGate = false
                // Card: "no one will be paid Power for this while she is out of play"
                val bwInPlay = bwOwner.allInPlay.%(_.uclass == BloatedWoman).any
                if (bwInPlay) {
                    bwOwner.power += cost
                    self.log("recruited", uc.styled(self), "in", r, "from", "Velvet Fan".styled("nt"), "— paid", cost.power, "to", bwOwner.full)
                } else {
                    self.log("recruited", uc.styled(self), "in", r, "from", "Velvet Fan".styled("nt"), "— Bloated Woman out of play, no payment")
                }
            } else {
                if (self.pool(uc).none) {
                    self.log("recruit failed:", uc.styled(self), "— none in pool")
                    self.power += cost - ipUsed
                    fbInfernalPactDiscount += ipUsed
                } else {
                    self.place(uc, r)
                    self.log("recruited", uc.styled(self), "in", r)
                }
            }

            if (uc === HighPriest && self.onMap(HighPriest).any)
                initHighPriestPlans(self)

            EndAction(self)

        // SUMMON
        case SummonMainAction(self, uc, l, _) =>
            // Servitor of the Outer Gods: block non-terror monster summons inside this sub-menu
            val servitorBlocking = self.loyaltyCards.has(ServitorCard) && self.pool(ServitorUnit).any
            if (servitorBlocking && uc.utype == Monster && uc != ServitorUnit)
                Ask(self).add(GroupAction(uc.name + " summon blocked by " + "Servitor of the Outer Gods".styled("nt"))).cancel
            else if (dcTenebrosumGuard)
                // HB Fix (2026-08-20): a Tenebrosum repeat is paid in Sin, not
                // Power. The dac9973 parallel-summon split (SummonFromPoolAction /
                // SummonFromVelvetFanAction) has NO dcTenebrosumGuard logic — those
                // handlers always debit Power — so a repeat routed through them would
                // wrongly charge Power (and could drive the caster negative). The
                // legacy SummonAction handler is the ONLY summon path that honors the
                // guard (skips the Power debit, debits Sin at the picked unit's cost)
                // and it already handles Velvet-Fan sourcing internally. So under the
                // guard, route to it exactly as the pre-dac9973 code did.
                Ask(self).each(l)(r => SummonAction(self, uc, r)).cancel
            else {
                val hasPoolUnit = self.pool(uc).any
                val hasVelvetFanUnit = self.units.%(u => u.uclass == uc && u.region.is[VelvetFanHold]).any

                if (hasPoolUnit && hasVelvetFanUnit) {
                    // Both available: offer choice of source
                    Ask(self)
                        .each(l)(r => SummonFromPoolAction(self, uc, r))
                        .each(l)(r => SummonFromVelvetFanAction(self, uc, r))
                        .cancel
                } else if (hasVelvetFanUnit) {
                    // Only Velvet Fan available
                    Ask(self).each(l)(r => SummonFromVelvetFanAction(self, uc, r)).cancel
                } else {
                    // Only pool available (or neither, will be caught by handler)
                    Ask(self).each(l)(r => SummonFromPoolAction(self, uc, r)).cancel
                }
            }

        // SUMMON FROM POOL (explicit choice)
        case SummonFromPoolAction(self, uc, r) =>
            if (self.pool(uc).none || self.affords(self.summonCost(uc, r))(r).not)
                EndAction(self)
            else {
                val cost = self.summonCost(uc, r)
                self.payPower(cost, "on summon")
                self.payTax(r)
                self.place(uc, r)
                self.log("summoned", uc.styled(self), "in", r, "from pool")

                // Universal CG trigger: non-FB summon into a gaze region.
                if (self != FB && uc.utype != Building && fbHasCGActive &&
                    FB.units.exists(uf => uf.region == r && (uf.uclass == RevenantOfKnaa || uf.uclass == Ghatanothoa)))
                    fbCyclopeanGazeActionRegions :+= r

                SummonedAction(self, uc, r, $)
            }

        // SUMMON FROM VELVET FAN (explicit choice)
        case SummonFromVelvetFanAction(self, uc, r) =>
            val onCard = self.units.%(u => u.uclass == uc && u.region.is[VelvetFanHold])
            if (onCard.none || self.affords(self.summonCost(uc, r))(r).not)
                EndAction(self)
            else {
                val cost = self.summonCost(uc, r)
                self.payPower(cost, "on summon")
                self.payTax(r)
                val u = onCard.head
                val bwOwner = u.region.asInstanceOf[VelvetFanHold].faction
                u.region = r
                // Card: "no one will be paid Power for this while she is out of play"
                val bwInPlay = bwOwner.allInPlay.%(_.uclass == BloatedWoman).any
                if (bwInPlay) {
                    bwOwner.power += cost
                    self.log("summoned", uc.styled(self), "in", r, "from", "Velvet Fan".styled("nt"), "— paid", cost.power, "to", bwOwner.full)
                } else {
                    self.log("summoned", uc.styled(self), "in", r, "from", "Velvet Fan".styled("nt"), "— Bloated Woman out of play, no payment")
                }

                // Universal CG trigger: non-FB summon into a gaze region.
                if (self != FB && uc.utype != Building && fbHasCGActive &&
                    FB.units.exists(uf => uf.region == r && (uf.uclass == RevenantOfKnaa || uf.uclass == Ghatanothoa)))
                    fbCyclopeanGazeActionRegions :+= r

                SummonedAction(self, uc, r, $)
            }

        // SUMMON (legacy handler for backward compat — now routes to specific handlers internally)
        case SummonAction(self, uc, r) =>
            // Bloated Woman: units on VelvetFanHold count as available for summoning
            val hasVelvetFanUnit = self.units.%(u => u.uclass == uc && u.region.is[VelvetFanHold]).any
            // HB Fix 109.C (2026-06-11): bypass the affords (Power) check when
            // under Tenebrosum guard — the repeat is paid in Sin, not Power.
            // HB Fix 117 (2026-06-15): under the guard, a Summon repeat now costs
            // Sin equal to the picked unit's power cost, so gate on whether the
            // caster has enough SIN (not Power). If it can't afford the Sin, fall
            // through to EndAction so the unit isn't summoned for free.
            val sinForGuard = self.summonCost(uc, r)
            val sinPool = if (self == SL) slSin else dcSin
            val cannotAfford =
                if (dcTenebrosumGuard) sinPool < sinForGuard
                else self.affords(self.summonCost(uc, r))(r).not
            if ((self.pool(uc).none && !hasVelvetFanUnit) || cannotAfford)
                EndAction(self)
            else {
                val cost = self.summonCost(uc, r)
                // HB Fix 101 (2026-06-08): on a Tenebrosum repeat (sin-paid), skip
                // the power debit. HB Fix 117 (2026-06-15): instead of relying on
                // a flat upfront debit (which used the WRONG, recorded unit's
                // cost), debit Sin HERE at the actual picked unit's cost and set
                // the log-prefix cost so the one-line log shows the real Sin spent.
                if (!dcTenebrosumGuard)
                    self.payPower(cost, "on summon")
                else {
                    if (self == SL) slSin -= cost else dcSin -= cost
                    dcTenebrosumPrefixCost = cost
                }
                self.payTax(r)
                // Bloated Woman: check if unit is on a VelvetFanHold — pay BW owner instead
                val onCard = self.units.%(u => u.uclass == uc && u.region.is[VelvetFanHold])
                if (onCard.any) {
                    val u = onCard.head
                    val bwOwner = u.region.asInstanceOf[VelvetFanHold].faction
                    u.region = r
                    // Card: "no one will be paid Power for this while she is out of play"
                    val bwInPlay = bwOwner.allInPlay.%(_.uclass == BloatedWoman).any
                    if (bwInPlay) {
                        bwOwner.power += cost
                        self.log("summoned", uc.styled(self), "in", r, "from", "Velvet Fan".styled("nt"), "— paid", cost.power, "to", bwOwner.full)
                    } else {
                        self.log("summoned", uc.styled(self), "in", r, "from", "Velvet Fan".styled("nt"), "— Bloated Woman out of play, no payment")
                    }
                } else {
                    self.place(uc, r)
                    self.log("summoned", uc.styled(self), "in", r)
                }

                // Universal CG trigger: non-FB summon into a gaze region.
                if (self != FB && uc.utype != Building && fbHasCGActive &&
                    FB.units.exists(uf => uf.region == r && (uf.uclass == RevenantOfKnaa || uf.uclass == Ghatanothoa)))
                    fbCyclopeanGazeActionRegions :+= r

                SummonedAction(self, uc, r, $)
            }

        case SummonedAction(self, uc, r, l) =>
            // SATYR FECUND: must fire before BG Fertility's unlimited-action return
            // (BG Fertility handler below would Force(MainAction) and skip this)
            if (uc == Satyr && self.loyaltyCards.has(SatyrCard) && self.pool(Acolyte).any) {
                self.place(Acolyte, r)
                self.log("Fecund".styled("nt") + ": placed", Acolyte.styled(self), "in", r, "with", Satyr.styled(self))
            }

            // BG Fertility Cult: unlimited action (return to main menu after summon).
            // Fixed 2026-09-07 (row 13): self.name is the display string ("Black
            // Goat"), never the short code, so this was always false and every
            // Fertility summon fell through to EndAction, ending BG's turn early.
            if (self == BG && self.oncePerRound.contains(Fertility)) {
                println(s"[BG-MENU-TRACE] post-Fertility-summon re-ask: acted=${self.acted}")
                triggers()
                Force(MainAction(self))
            }
            else
                EndAction(self)

        // AWAKEN
        case AwakenMainAction(self, uc, locations) =>
            Ask(self).some(locations)(r => self.awakenCost(uc, r)./(cost => AwakenAction(self, uc, r, cost))).cancel

        case AwakenAction(self, uc, r, cost) =>
            // HB Fix 109.C (2026-06-11): bypass affords when under Tenebrosum
            // guard — Sin already paid, Power is irrelevant.
            if (self.pool(uc).none || (!dcTenebrosumGuard && self.affords(cost)(r).not))
                EndAction(self)
            else {
                // HB Fix 128: on a Tenebrosum repeat (sin-paid), debit Sin at
                // this GOO's actual cost. The upfront debit was skipped because
                // the broadened chooser lets the player pick a different GOO.
                if (!dcTenebrosumGuard)
                    self.power -= cost
                else {
                    if (self == SL) slSin -= cost else dcSin -= cost
                    dcTenebrosumPrefixCost = cost
                }

                self.payTax(r)
                self.place(uc, r)

                self.log("awakened", uc.styled(self), "in", r)

                AwakenedAction(self, uc, r, cost)
            }

        // HIGH PRIESTS
        case SacrificeHighPriestDoomAction(self) =>
            Ask(self).each(self.all(HighPriest))(u => SacrificeHighPriestAction(self, u.region, DoomAction(self))).cancel

        case SacrificeHighPriestMainAction(self) =>
            Ask(self).each(self.all(HighPriest))(u => SacrificeHighPriestAction(self, u.region, PreMainAction(self))).cancel

        case SacrificeHighPriestPromptAction(self, then) =>
            Ask(self).each(self.all(HighPriest))(u => SacrificeHighPriestAction(self, u.region, then)).cancel

        case SacrificeHighPriestOutOfTurnMainAction(self) =>
            Ask(self).each(self.all(HighPriest))(u => SacrificeHighPriestAction(self, u.region, OutOfTurnReturn)).cancel

        case SacrificeHighPriestAction(self, r, then) =>
            val c = self.at(r).one(HighPriest)

            fbeHPSacrificeInProgress = true
            eliminate(c)
            fbeHPSacrificeInProgress = false

            self.oncePerAction :-= Passion

            self.power += 2

            log(CthulhuWarsSolo.DottedLine)

            self.log("sacrificed", c, "in", r)

            if (self.hibernating.not)
                self.active = true

            triggers()

            checkGatesLost()

            if (then == OutOfTurnReturn)
                then
            else
                CheckSpellbooksAction(then)

        // COMMANDS
        case CommandsMainAction(f) =>
            // Safety catch for games saved before HP plans were initialized (any faction).
            // Also re-init plans if they were cleared when last HP was eliminated but commands were not (HP re-acquired via Hierophants).
            if (options.has(HighPriests) && f.onMap(HighPriest).any && (f.commands.of[UnspeakableOathPlan].none || f.plans.of[UnspeakableOathPlan].none))
                initHighPriestPlans(f)

            // Safety: init TB Stalk plans for games saved before they existed
            if (f == TB && f.plans.of[TBStalkPlan].none) {
                f.plans ++= $(TBStalkPrompt, TBStalkSkipAll, TBStalkThreatToGate, TBStalkThreatToGOO, TBStalkThreatOfCapture, TBStalkThreatNoTBUnit, TBStalkThreatTBMoves)
                f.commands :+= TBStalkPrompt
            }

            // Safety: add TBStalkThreatNoTBUnit to existing games (2026-07-24)
            if (f == TB && f.plans.of[TBStalkPlan].any && !f.plans.has(TBStalkThreatNoTBUnit)) {
                f.plans :+= TBStalkThreatNoTBUnit
            }

            // Safety: add TBStalkThreatTBMoves to existing games (2026-08-05)
            if (f == TB && f.plans.of[TBStalkPlan].any && !f.plans.has(TBStalkThreatTBMoves)) {
                f.plans :+= TBStalkThreatTBMoves
            }

            // Safety: add GateDiplomacyOnlyManual to existing GateDiplomacy games (2026-08-11)
            if (options.has(GateDiplomacy) && f.plans.of[GateDiplomacyPlan].any && !f.plans.has(GateDiplomacyOnlyManual)) {
                f.plans :+= GateDiplomacyOnlyManual
            }

            val visiblePlans = f.plans
                .%(p => p.is[ShamblerPlan].not || f.at(ShamblerHold(f), DimensionalShamblerUnit).any)
                .%(p => inActionPhase || (p.is[GateDiplomacyPlan].not && p.is[HighPriestGatesPlan].not))
            Ask(f)
                .each(visiblePlans) { p =>
                    if (f.commands.has(p))
                        CommandsRemoveAction(f, p)
                    else
                    if (p.requires.exists(_.forall(f.commands.has)))
                        CommandsAddAction(f, p)
                    else
                        CommandsInfoAction(f, p)
                }
                .add(PlayerNameMainAction(f))
                .group(" ")
                .cancel

        case PlayerNameMainAction(f) =>
            // The UI draws a text field + Save / Clear / Cancel for this Ask (see
            // CthulhuWarsSolo UIQuestion with PlayerNameEditAction); Save/Clear record
            // SetPlayerNameAction, Cancel returns to the main menu.
            Ask(f).add(PlayerNameEditAction(f)).cancel

        case PlayerNameEditAction(f) =>
            Ask(f).add(PlayerNameEditAction(f)).cancel

        case SetPlayerNameAction(f, name) =>
            val n = PlayerNames.clean(name)

            if (PlayerNames.isDefault(n))
                playerNames -= f
            else
                playerNames += f -> n

            Force(OutOfTurnReturn)

        case CommandsAddAction(f, plan) =>
            plan.as[OneOfPlan]./(p => f.commands = f.commands.%!(_.as[OneOfPlan].?(_.group == p.group)))

            f.commands = f.commands.diff(plan.unfollowers)

            f.commands :+= plan

            def on() = plan.followers.intersect(f.plans).diff(f.commands).%(_.requires.exists(_.forall(f.commands.has)))

            while (on().any)
                f.commands ++= on()

            def off() = f.commands.%(_.requires.exists(_.forall(f.commands.has)).not)

            while (off().any)
                f.commands = f.commands.diff(off())

            // f.log("plan added", plan.selected)
            // if (plan.followers.any)
            //     f.log("plan added extra", plan.followers.mkString(" "))

            Then(OutOfTurnRepeat(f, CommandsMainAction(f)))

        case CommandsRemoveAction(f, plan) =>
            if (plan.is[OnlyOnPlan].not) {
                f.commands :-= plan

                def off() = f.commands.%(_.requires.exists(_.forall(f.commands.has)).not)

                while (off().any)
                    f.commands = f.commands.diff(off())
            }

            // f.log("plan removed", plan.unselected)

            Then(OutOfTurnRepeat(f, CommandsMainAction(f)))

        // OW Dragon Ascending defaults
        case DragonAscendingInstantAction(then) =>
            then

        case DragonAscendingUpAction(reason, then) =>
            then

        case DragonAscendingDownAction(f, reason, then) =>
            then

        // BATTLE
        case action if battle.any =>
            battle.get.perform(action)

        // Defensive: battle-context actions performed when game.battle is None.
        // Replay or out-of-order continuation can leave a PreBattleQuestion-typed
        // action queued after the battle that owned it has already cleared. Logging
        // it and continuing is safer than an uncaught MatchError that kills the
        // whole engine on a fresh page load. Real bug remains: figure out WHY the
        // battle was cleared before the continuation ran, but at least the
        // remaining log replays.
        case action : PreBattleQuestion =>
            log("[warn] battle action " + action.getClass.getSimpleName + " skipped — no active battle")
            StartContinue

        // Defensive: same race as the PreBattleQuestion case above, but for the
        // PostBattleQuestion side (CS Spectral Collapse decline chain, BB Predator,
        // XSS Distant Thunderclap, FBE Distributed Death/Necromantic Spores, TB
        // Autotomy). A queued decline further down a multi-faction chain can outlive
        // the battle that owned it (e.g. replay/out-of-order continuation clears
        // game.battle before this action runs). The faction-specific handler already
        // did its state mutation (it returns UnknownContinue); only the battle-flow
        // resume via proceed() is unreachable with no active battle, so just continue.
        case action : PostBattleQuestion =>
            log("[warn] battle action " + action.getClass.getSimpleName + " skipped — no active battle")
            StartContinue

        // Defensive: FB Carnage/CG post-battle actions whose state mutation is
        // handled by FBExpansion (returns UnknownContinue) but whose battle-flow
        // resume (proceed()) requires an active battle. When game.battle is None
        // during replay (e.g. CG-optional desync cleared the battle early), the
        // action's game-state work was already done by FBExpansion — just continue.
        case _ : FBCarnageChooseSpellbookAction | _ : FBCarnagePayPowerAction | _ : FBCarnageCancelAction | _ : FBCyclopeanGazeBattleDoneAction =>
            println(s"[WARN] ${action.getClass.getSimpleName} with no active battle — continuing")
            StartContinue

        // Defensive: same no-active-battle race as PreBattleQuestion/PostBattleQuestion
        // above, but for BattleRollAction (row 7: fixed at the source in BattleStart's
        // replay-safety guard, kept here as a last-resort net rather than an uncaught
        // MatchError).
        case action : BattleRollAction =>
            log("[warn] battle action " + action.getClass.getSimpleName + " skipped — no active battle")
            StartContinue

    }

}
