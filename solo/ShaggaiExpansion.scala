package cws

import hrf.colmat._
import html._

// ══════════════════════════════════════════════════════════════════════════════
// SHAGGAI MAP — Worms of Ghroth, Eradication, Cosmic Power
//
//  • Setup: a Worm in The Worm That Gnaws in the Night (game.shaggaiWorms).
//  • End of each Doom Phase: one die per player. Each Worm whose number was rolled
//    Eradicates its Area (compensation, then everything there is removed). Then
//    World's End is checked once, and each player places a new Worm.
//  • Eradicated Areas are left out of board.regions / board.connected by ShaggaiBoard,
//    so nothing is offered there. game.baseBoard still has every Area.
//  • A Move may skip over Eradicated Areas, at the cost of one of the moving Units.
//  • A Gate in an Area with a Worm allows Cosmic Power and, for 2 more Power,
//    Awaken or Summon without Area restrictions.
//
// State lives on Game (shaggaiEradicated, shaggaiWorms, shaggaiSkipped, shaggaiScreamers).
// Nothing here runs, records or logs on any other map.
// ══════════════════════════════════════════════════════════════════════════════

// The board as the engine sees it on Shaggai: Eradicated Areas are not there.
// `regions` of an Eradicated Area's neighbours stay readable with connected(r).
class ShaggaiBoard(val base : Board, game : Game) extends Board {
    private def open(l : $[Region]) : $[Region] = if (game.shaggaiEradicated.none) l else l.%!(game.shaggaiEradicated.has)

    def id = base.id
    def name = base.name
    def regions = open(base.regions)
    def connected(region : Region) = open(base.connected(region))
    override def connectedForRetreat(region : Region) = open(base.connectedForRetreat(region))
    // Start Areas stay as printed (they identify a faction's glyph, even once Eradicated).
    def starting(faction : Faction) = base.starting(faction)
    def distance(a : Region, b : Region) = base.distance(a, b)
    def gateXYO(r : Region) = base.gateXYO(r)
    override val width : Int = base.width
    val nonFactionRegions : $[Region] = base.nonFactionRegions
    val west : $[Region] = base.west
    val east : $[Region] = base.east
    override val isShaggaiMap : Boolean = true
    override def wormStartArea : |[Region] = base.wormStartArea
    override def gateXYOHorizontal(r : Region) = base.gateXYOHorizontal(r)
    override def silenceTokenMax(f : Faction) = base.silenceTokenMax(f)
    override val unitScale : Double = base.unitScale
    override def allows6PowerAltForBB : Boolean = base.allows6PowerAltForBB
}

// Dice and Worms
case class ShaggaiDoomAction(then : ForcedAction) extends ForcedAction
case class ShaggaiDieAction(roll : Int, rolled : $[Int], then : ForcedAction) extends ForcedAction
case class ShaggaiWormsAction(order : $[Faction], then : ForcedAction) extends ForcedAction
case class ShaggaiWormMenuAction(self : Faction, order : $[Faction], then : ForcedAction) extends ForcedAction with Soft
case class ShaggaiWormAction(self : Faction, r : Region, order : $[Faction], then : ForcedAction) extends BaseFactionAction(implicit g => self.full + " places a Worm of Ghroth", "" + r)

// Crossing Eradicated Areas
case class ShaggaiTransitAction(self : Faction, u : UnitRef) extends BaseFactionAction("Crossed an Eradicated Area: choose the one Unit to Eliminate", implicit g => g.unit(u).styledName + " in " + g.unit(u).region)
case class ShaggaiScavengeTransitAction(self : Faction, u : UnitRef) extends BaseFactionAction("Crossed an Eradicated Area: choose the one Unit to Eliminate", implicit g => g.unit(u).styledName + " in " + g.unit(u).region)
case class ShaggaiScreamTransitAction(self : Faction, u : UnitRef) extends BaseFactionAction("Crossed an Eradicated Area: choose the one Unit to Eliminate", implicit g => g.unit(u).styledName + " in " + g.unit(u).region)
case class ShaggaiGroupTransitAction(self : Faction, u : UnitRef) extends BaseFactionAction("Crossed an Eradicated Area: choose the one Unit to Eliminate", implicit g => g.unit(u).styledName + " in " + g.unit(u).region)
case class ShaggaiPilgrimageTransitAction(self : Faction, prophet : UnitRef, dest : Region, u : UnitRef) extends BaseFactionAction("Crossed an Eradicated Area: choose the one Unit to Eliminate", implicit g => g.unit(u).styledName + " in " + g.unit(u).region)

// Cosmic Power
case class ShaggaiPowerMainAction(self : Faction) extends OptionFactionAction("Cosmic Power (" + 6.power + ")") with MainQuestion with Soft
case class ShaggaiPowerRequirementAction(self : Faction, n : Int) extends BaseFactionAction("Cosmic Power (" + 6.power + "): which requirement do you skip?", implicit g => self.unfulfilled.drop(n).headOption./(_.text).|(""))
case class ShaggaiPowerGOOAction(self : Faction, sb : Spellbook) extends BaseFactionAction("Cosmic Power (" + 6.power + "): or take a Great Old One Spellbook", "" + sb)

// Awaken / Summon without Area restrictions (+2 Power)
case class ShaggaiSummonMainAction(self : Faction, uc : UnitClass, l : $[Region]) extends OptionFactionAction(implicit g => "Summon " + uc.styled(self) + " in any Area (" + (l./(r => self.summonCost(uc, r)).min + 2).power + ")") with MainQuestion with Soft
case class ShaggaiSummonAction(self : Faction, uc : UnitClass, r : Region) extends BaseFactionAction(implicit g => "Summon " + uc.styled(self) + g.forNPowerWithTax(r, self, self.summonCost(uc, r) + 2) + " in", implicit g => r + self.iced(r))
case class ShaggaiAwakenMainAction(self : Faction, uc : UnitClass, l : $[Region]) extends OptionFactionAction(implicit g => "Awaken " + uc.styled(self) + " in any Area (" + ShaggaiExpansion.awakenTotal(self, uc) + ")") with MainQuestion with Soft
case class ShaggaiAwakenAction(self : Faction, uc : UnitClass, r : Region, cost : Int) extends BaseFactionAction(g => "Awaken " + uc.styled(self) + g.forNPowerWithTax(r, self, cost + 2) + " in", implicit g => r + self.iced(r))
case class ShaggaiShubAreaAction(self : Faction, r : Region) extends BaseFactionAction(implicit g => "Awaken " + ShubNiggurath.styled(self) + g.forNPowerWithTax(r, self, 10) + " in", implicit g => r + self.iced(r)) with Soft
case class ShaggaiShubAction(self : Faction, r : Region, a : UnitRef, b : UnitRef) extends BaseFactionAction("Eliminate two " + Cultist.plural.styled(self) + " to awaken " + ShubNiggurath.styled(self), implicit g => "From " + g.unit(a).region + " and " + g.unit(b).region)
case class ShaggaiGlaakiAction(self : Faction, r : Region, power : Int) extends BaseFactionAction("Awaken " + Glaaki.styled(self) + " (+" + 2.power + ")", implicit g => r + " for " + power.power + " and " + (7 - power).toString.styled("kill") + " Death's Head")
case class ShaggaiGhatanothoaMainAction(self : Faction, cost : Int) extends OptionFactionAction("Awaken " + Ghatanothoa.styled(self) + " in any Area (" + (cost + 2).power + ")") with MainQuestion with Soft
case class ShaggaiGhatanothoaAction(self : Faction, r : Region, cost : Int) extends BaseFactionAction(g => "Awaken " + Ghatanothoa.styled(self) + g.forNPowerWithTax(r, self, cost + 2) + " in", implicit g => r + self.iced(r))
case class ShaggaiCathedralMainAction(self : Faction, l : $[Region]) extends OptionFactionAction("Build " + "Cathedral".styled(AN) + " in any Area (+" + 2.power + ")") with MainQuestion with Soft
case class ShaggaiCathedralAction(self : Faction, r : Region) extends BaseFactionAction(implicit g => "Build cathedral" + g.forNPowerWithTax(r, self, AN.cathedralCost(r) + 2) + " in", implicit g => r + self.iced(r))

object ShaggaiExpansion extends Expansion {
    // ── OWNER RULING, may change (George, 2026-12-29) ──────────────────────
    // Abilities that force ANOTHER faction's Units to move as a group (Byatis: God of
    // Forgetfulness, Father Dagon: Tsunami, Mother Hydra: Agony Sting) never pay the
    // Eradicated Area penalty. Change this one number to flip it:
    //   0 = no penalty, and "adjacent" is as printed: they do not reach across
    //   1 = they reach across an Eradicated Area, no penalty
    //   2 = they reach across, and one of the moved Units is Eliminated (acting player picks)
    // Changing it alters what recorded Shaggai games offer: check active games first.
    // Owner ruling 2026-12-29: 1.
    var forcedGroupMoves : Int = 1

    // Owner ruling 2026-12-29: no "+2 Power, any Area" for the Cathedral, its own price already covers that.
    var cathedralAnywhere : Boolean = false

    // ── OWNER RULING (George, 2026-12-29) ──────────────────────────────────
    // "Area-based restrictions" are those naming a particular place: a Start Area, a Glyph,
    // Ocean, Land, the Mantle. Needing your own Gate or Unit in the Area is not one, so
    // Monsters and the other Great Old Ones get no +2 Power entry.
    //   true = the wider reading: every Awaken and Summon gets one.
    var bypassEverything : Boolean = false

    // lazy: naming Unit classes while this object is still loading can catch them half built
    lazy val placeBound : $[UnitClass] = $(Cthulhu, RhanTegoth, Ithaqua, Glaaki, YgolonacDC, ShuddeMellHead) // Ghatanothoa: own entry

    // Shown on the main menu: the whole price, before any tax of the Area.
    def awakenTotal(f : Faction, uc : UnitClass)(implicit game : Game) : String =
        if (uc == Glaaki)
            (game.deathsHead > 0).??((max(0, 7 - game.deathsHead) + 2).toString.styled("power") + " to ") + 9.power
        else
            (freeAwakenCost(f, uc).|(0) + 2).power

    // Areas a forced group move treats as adjacent to `from`.
    def forcedConnected(from : Region)(implicit game : Game) : $[Region] =
        game.board.connected(from) ++ (forcedGroupMoves > 0).??(skipStep(from))

    // ── Areas ──────────────────────────────────────────────────────────────
    def eradicated(r : Region)(implicit game : Game) : Boolean = game.shaggaiEradicated.has(r)
    def wormAreas(implicit game : Game) : $[Region] = game.shaggaiWorms.values.toList

    def freeWormNumber(implicit game : Game) : |[Int] = (1 to 6).toList.%!(game.shaggaiWorms.contains).headOption

    // Where a new Worm may go: next to the Worm start Area or to an Eradicated Area.
    def wormEligible(implicit game : Game) : $[Region] = {
        val base = game.baseBoard
        val anchors = base.wormStartArea.toList ++ game.shaggaiEradicated
        val adjacent = anchors./~(base.connected)
        val taken = wormAreas
        base.regions.%(r => adjacent.has(r) && eradicated(r).not && taken.has(r).not)
    }

    // ── Crossing ───────────────────────────────────────────────────────────
    // Areas within `range` of `from`. With `skip`, Eradicated Areas are passed through
    // and do not count against the range.
    private def reach(from : Region, range : Int, skip : Boolean)(implicit game : Game) : $[Region] = {
        var best = Map[Region, Int](from -> 0)
        var queue : $[Region] = $(from)

        while (queue.any) {
            val x = queue.head
            queue = queue.tail

            game.baseBoard.connected(x).foreach { n =>
                val gone = eradicated(n)
                val d = best(x) + gone.?(0).|(1)

                if ((skip || gone.not) && d <= range && best.get(n).forall(_ > d)) {
                    best += n -> d
                    queue :+= n
                }
            }
        }

        game.baseBoard.regions.%(r => best.contains(r) && r != from && eradicated(r).not)
    }

    // Destinations this unit can only reach by skipping over an Eradicated Area.
    def skipOnly(self : Faction, uc : UnitClass, from : Region)(implicit game : Game) : $[Region] =
        if (game.board.isShaggaiMap.not || game.shaggaiEradicated.none || game.baseBoard.regions.has(from).not)
            $
        else {
            val range = if (uc == Shantak) 99 else self.has(Flight).?(2).|(1)

            val dominion : $[Region] =
                if (self == DGT && game.setup.has(DGT)) DGT.units.onMap./(_.region).distinct
                else if (self == TRB && game.setup.has(TRB)) TRB.units.onMap./(_.region).distinct
                else $

            val free = reach(from, range, false) ++ dominion.has(from).??(dominion)

            reach(from, range, true).%!(free.has)
        }

    // As skipOnly, for abilities that move a Unit one Area (Flight and Shantak do not apply).
    def skipStep(from : Region)(implicit game : Game) : $[Region] =
        if (game.board.isShaggaiMap.not || game.shaggaiEradicated.none || game.baseBoard.regions.has(from).not)
            $
        else {
            val free = reach(from, 1, false)
            reach(from, 1, true).%!(free.has)
        }

    // Appended to the prompt of a destination that costs a Unit.
    def lossNote(skips : Boolean) : String = skips.??(" (lose 1 moved Unit)")

    // Eliminate the Unit that pays for a crossing. Nothing protects it.
    private def sacrifice(self : Faction, u : UnitFigure)(implicit game : Game) {
        val where = u.region
        log("Crossing an", "Eradicated".styled("kill"), "Area cost", self, "the", u, "in", where)
        game.eliminate(u)
    }

    // ── Eradication ────────────────────────────────────────────────────────
    def eradicate(r : Region, worm : Int)(implicit game : Game) {
        log("Worm", worm.toString.styled("power"), "was rolled:", r, "is", "Eradicated".styled("kill"))

        // Read who Controls what before anything is removed.
        val shadow = game.factions.has(TI) && game.tiLordsShadowRegions.has(r)
        val shadowOwner : |[Faction] = if (shadow) game.tiShadowController(r) else None
        val invasionShadow = shadowOwner.has(TI)

        val gateOwner : |[Faction] =
            if (game.gates.has(r).not) None
            else game.factions.find(f => f.gates.has(r) && (f == TI && shadow && f.at(r).%(_.onGate).none).not)

        val yogOwner : |[Faction] = game.factions.find(_.unitGate.exists(_.region == r))

        if (invasionShadow) {
            TI.takeES(2)
            TI.log("lost the", "Lord's Shadow".styled(TI), "in", r, "and got", 2.es)
        }

        shadowOwner.%(_ != TI).foreach { f =>
            f.takeES(1)
            f.log("got", 1.es, "for the", "Lord's Shadow".styled(TI), "it Controlled in", r)
        }

        gateOwner.foreach { f =>
            if ((f == TI && invasionShadow).not) {
                f.takeES(1)
                f.log("got", 1.es, "for the Controlled Gate in", r)
            }
        }

        yogOwner.foreach { f =>
            f.takeES(2)
            f.power += 1
            f.log("got", 1.power, "and", 2.es, "for", YogSothoth.styled(f), "as a Great Old One and a Gate")
        }

        if (game.factions.has(TI) && game.tiPortents.contains(r)) {
            TI.takeES(1)
            TI.log("lost the", "Portents".styled(TI), "in", r, "and got", 1.es)
        }

        if (game.factions.has(AN) && game.cathedrals.has(r)) {
            AN.doom += 1
            AN.log("got", 1.doom, "for the", "Cathedral".styled(AN), "in", r)
        }

        game.factions.foreach { f =>
            val units = f.at(r).%(u => u.uclass.utype != Building && u.uclass.utype != Token && u.uclass.utype != MapUnit && u.uclass != YogSothoth)
            val goos = units.%(u => u.uclass.utype == GOO && u.uclass.is[IGOO].not)

            if (goos.any) {
                f.takeES(goos.num)
                f.log("got", goos.num.es, "for", goos./(_.uclass.styled(f)).mkString(", "))
            }

            if (units.any) {
                f.power += units.num
                f.log("got", units.num.power, "for", units.num.toString, (units.num == 1).?("Unit").|("Units"), "in", r)
            }
        }

        game.factionlike./~(_.at(r)).foreach { u =>
            if (u.region == r) {
                log(u, "was", "Eliminated".styled("kill"))
                game.eliminate(u)
                // Abilities that save a Unit from Elimination do not save it from this.
                if (u.region == r) {
                    u.region = u.faction.reserve
                    u.onGate = false
                    u.state = $
                    u.health = Alive
                }
            }
        }

        clearArea(r)

        game.shaggaiWorms -= worm
        game.shaggaiEradicated :+= r
    }

    // Every Gate, token and marker an Area can hold.
    private def clearArea(r : Region)(implicit game : Game) {
        game.factionlike.foreach { f =>
            if (f.gates.has(r)) {
                f.gates = f.gates.but(r)
                f.log("lost the Gate in", r)
            }
            f.abandoned = f.abandoned.but(r)
            if (f.iceAge.has(r))
                f.iceAge = None
        }

        if (game.gates.has(r))
            log("The Gate in", r, "was removed")

        game.gates = game.gates.but(r)
        game.chaosGateRegions = game.chaosGateRegions.but(r)
        game.cathedrals = game.cathedrals.but(r)
        game.desecrated = game.desecrated.but(r)
        game.fbCraters = game.fbCraters.but(r)
        game.tiPortents = game.tiPortents - r
        game.tiLordsShadowRegions = game.tiLordsShadowRegions.but(r)
        game.csPrismaticWellRegions = game.csPrismaticWellRegions.but(r)
        game.webTokens = game.webTokens.but(r)
        game.tbMantleAreas = game.tbMantleAreas.but(r)
        game.tbSBR4Gates = game.tbSBR4Gates.but(r)
        game.fbeFeastDeaths = game.fbeFeastDeaths.but(r)
        game.nexed = game.nexed.but(r)

        if (game.lastDaolothRegion.has(r))
            game.lastDaolothRegion = None

        if (game.azathothAwakenGateRegion.has(r))
            game.azathothAwakenGateRegion = None
    }

    def worldsEnd(implicit game : Game) : Boolean =
        game.baseBoard.regions.num - game.shaggaiEradicated.num < 2 * game.setup.num

    private def playerOrder(implicit game : Game) : $[Faction] =
        game.factions.dropWhile(_ != game.first) ++ game.factions.takeWhile(_ != game.first)

    // ── Cosmic Power ───────────────────────────────────────────────────────
    // Controls a Gate in an Area with a Worm.
    def wormGate(f : Faction)(implicit game : Game) : Boolean =
        wormAreas.exists(r => f.allGates.has(r) || game.tiShadowController(r).has(f))

    def gooBooks(f : Faction)(implicit game : Game) : $[Spellbook] = {
        val all : $[(LoyaltyCard, Spellbook)] = $(
            (ByatisCard, GodOfForgetfulness),
            (AbhothCard, TheBrood),
            (DaolothCard, Interdimensional),
            (NyogthaCard, NightmareWeb),
            (TulzschaCard, CeremonyOfAnnihilation),
            (YgolonacCard, TheRevelations),
            (AzathothIGOOCard, NuclearChaos),
            (CthughaCard, Firestorm),
            (MotherHydraCard, TheZygote),
            (YigCard, MessengerOfYig),
            (FatherDagonCard, TheInnsmouthLook),
            (GhatanotoaIGOOCard, ExecrationOfMu),
            (BloatedWomanCard, DisasterLooms),
            (AtlachNachaCard, CosmicWeb),
            (BokrugCard, DoomThatCameToSarnath),
            (GlaakiIGOOCard, GlaakiGreenDecay),
            (HagargRyonisCard, Laziness),
            (DireYogSothothCard, ItWalksUnseen)
        )
        all.filter { case (c, sb) => f.loyaltyCards.has(c) && f.upgrades.has(sb).not }.map { case (c, sb) => sb }
    }

    // Power to Awaken this Great Old One where its Area restriction is ignored.
    // None when its other requirements are not met, or it has no such restriction.
    private def freeAwakenCost(f : Faction, uc : UnitClass)(implicit game : Game) : |[Int] = {
        def gated = f.gates.any
        uc match {
            case Cthulhu => |(game.neverAwakened(f, AwakenCthulhu).?(10).|(4))
            case Nyarlathotep => gated.?(10)
            case ShubNiggurath => (gated && f.units.%(u => u.uclass.utype == Cultist && u.region.onMapOrMoon).num + MindParasite.heldFrom(f).num >= 2).?(8)
            case KingInYellow => f.units.%(_.region.onMapOrMoon).any.?(4)
            case Hastur => f.units.%(u => u.uclass == KingInYellow && u.region.onMapOrMoon).any.?(10)
            case Tsathoggua => f.units.%(u => u.uclass == FormlessSpawn && u.region.onMapOrMoon).any.?((f.has(Immortal) && game.neverAwakened(f, AwakenTsathoggua).not).?(4).|(8))
            case RhanTegoth => |(6)
            case Ithaqua => game.neverAwakened(f, AwakenRhanTegoth).not.?(6)
            case UbboSathla => f.all(HighPriest).onMap.any.?(6)
            case YgolonacDC => |(f.spellbooks.num)
            case Bastet => $(EarthCat, CatFromMars, CatFromSaturn, CatFromUranus).forall(c => f.all(c).any).?(6)
            case BlackSphinx => |(max(0, SWValues.BlackSphinx_awakenBaseCost - game.swHunger))
            case ShuddeMellHead => game.tbMantleInPlay.?(8)
            case Petrichor => f.units.%(u => u.region.onMapOrMoon && u.uclass.cost >= 3).any.?(XSSValues.Petrichor_awakenCost)
            case _ => None
        }
    }

    // Menu entries of the active faction, added next to the neutral spellbook actions.
    def menu(f : Faction)(implicit w : AskWrapper, game : Game) {
        if (game.dcTenebrosumGuard)
            return

        val gated = wormGate(f)

        if ((gated || f == BB) && f.power >= 6 && (f.unfulfilled.any || gooBooks(f).any))
            + ShaggaiPowerMainAction(f)

        // Bubastis never gets the bypass: the Moon cannot hold a Worm.
        if (gated.not || f == BB)
            return

        val all = game.board.regions

        val servitorBlocking = f.loyaltyCards.has(ServitorCard) && f.pool(ServitorUnit).any

        if (bypassEverything)
        f.pool.monsterly./(_.uclass).distinct.%(_.canBeSummoned(f)).%(uc => f.all(uc).num < f.units./(_.uclass).count(uc)).foreach { uc =>
            if (!servitorBlocking || uc == ServitorUnit || uc.utype == Terror)
                all.%(r => f.canAccessGate(r).not).%(r => f.affords(f.summonCost(uc, r) + 2)(r)).some.foreach { l =>
                    + ShaggaiSummonMainAction(f, uc, l)
                }
        }

        f.pool.%(u => u.uclass.utype == GOO || u.uclass.utype == ElderGod)./(_.uclass).distinct.%(uc => bypassEverything || placeBound.has(uc)).foreach { uc =>
            if (uc == Glaaki) {
                val l = all.%(r => (f.gates.has(r) && r.glyph == Ocean).not).%(r => f.affords(max(0, 7 - game.deathsHead) + 2)(r))
                if (l.any)
                    + ShaggaiAwakenMainAction(f, uc, l)
            }
            else
                freeAwakenCost(f, uc).foreach { cost =>
                    all.%(r => f.awakenCost(uc, r).none)
                       .%(r => uc != Ithaqua || game.allGates.has(r))
                       // Black Sphinx normally appears at SW's own Gates.
                       .%(r => uc != BlackSphinx || f.gates.has(r).not)
                       .%(r => f.affords(cost + 2)(r)).some.foreach { l =>
                        + ShaggaiAwakenMainAction(f, uc, l)
                    }
                }
        }

        if (f == FB && f.pool(Ghatanothoa).any) {
            val cost = max(1, 11 - game.ritualCost)
            val boost = game.fbIPMenuBoost.??(game.fbEffectiveIPDiscount)
            if (f.power - boost >= cost + 2)
                + ShaggaiGhatanothoaMainAction(f, cost)
        }

        if (cathedralAnywhere && f == AN && game.cathedrals.num < 4 && f.pool(Cathedral).any) {
            val normal = all.%(r => game.cathedrals.forall(_.glyph != r.glyph)).%(r => f.at(r).%(_.canControlGate).any)
            all.%!(normal.has).%!(game.cathedrals.has).%(r => f.affords(AN.cathedralCost(r) + 2)(r)).some.foreach { l =>
                + ShaggaiCathedralMainAction(f, l)
            }
        }
    }

    private def unbound(self : Faction)(implicit game : Game) {
        self.payPower(2, "on ignoring Area restrictions")
        self.log("paid", 2.power, "to ignore Area restrictions")
    }

    // Safety net: nothing may be in an Eradicated Area.
    private def verify()(implicit game : Game) {
        if (game.shaggaiEradicated.any) {
            val units = game.factionlike./~(_.units).%(u => game.shaggaiEradicated.has(u.region))
            val gates = game.shaggaiEradicated.%(r => game.gates.has(r) || game.cathedrals.has(r) || game.factions.exists(_.gates.has(r)))

            if (units.any || gates.any)
                println("[SHAGGAI-ERROR] in Eradicated Areas: units " + units./(u => "" + u.uclass + " (" + u.faction + ") " + u.region).mkString(", ") + "; gates or cathedrals " + gates.mkString(", "))
        }
    }

    // Requirements the engine reads as "this one has been Awakened before".
    private lazy val awakenings : $[(Requirement, UnitClass)] = $(
        (AwakenCthulhu, Cthulhu), (AwakenTsathoggua, Tsathoggua), (AwakenRhanTegoth, RhanTegoth),
        (AwakenAvatarThesis, AvatarThesis), (AwakenAvatarAntithesis, AvatarAntithesis)
    )

    override def afterAction()(implicit game : Game) {
        // Skipped with Cosmic Power, and now really Awakened.
        if (game.shaggaiNotAwakened.any)
            game.shaggaiNotAwakened = game.shaggaiNotAwakened.%!{ case (f, rq) => awakenings.exists { case (q, uc) => q == rq && f.allInPlay.%(_.uclass == uc).any } }

        verify()
    }

    def perform(action : Action, soft : VoidGuard)(implicit game : Game) : Continue = action @@ {
        // ── Doom Phase ─────────────────────────────────────────────────────
        case ShaggaiDoomAction(then) =>
            RollD6(_ => "Worm Degradation die (1 of " + game.setup.num + ")", x => ShaggaiDieAction(x, $, then))

        case ShaggaiDieAction(roll, rolled, then) =>
            val all = rolled :+ roll

            if (all.num < game.setup.num)
                RollD6(_ => "Worm Degradation die (" + (all.num + 1) + " of " + game.setup.num + ")", x => ShaggaiDieAction(x, all, then))
            else {
                log("Worm Degradation dice:", all./(_.toString.styled("power")).mkString(" "))

                val hit = game.shaggaiWorms.keys.toList.sorted.%(all.has)

                if (hit.none)
                    log("No Worm matched, so no Area was", "Eradicated".styled("kill"))

                hit.foreach(n => eradicate(game.shaggaiWorms(n), n))

                if (hit.any && worldsEnd) {
                    log("World's End:", "fewer than 2 Areas per player remain, so the game ends")
                    Force(CheckSpellbooksAction(GameOverPhaseAction))
                }
                else
                    Force(CheckSpellbooksAction(ShaggaiWormsAction(playerOrder, then)))
            }

        case ShaggaiWormsAction(order, then) =>
            if (order.none || freeWormNumber.none || wormEligible.none)
                Force(then)
            else
                Force(ShaggaiWormMenuAction(order.head, order.drop(1), then))

        case ShaggaiWormMenuAction(self, order, then) =>
            Ask(self).each(wormEligible)(r => ShaggaiWormAction(self, r, order, then))

        case ShaggaiWormAction(self, r, order, then) =>
            freeWormNumber.foreach { n =>
                game.shaggaiWorms += n -> r
                self.log("placed Worm", n.toString.styled("power"), "in", r)
            }
            Force(ShaggaiWormsAction(order, then))

        // ── Crossing ───────────────────────────────────────────────────────
        case MoveAction(self, u, o, r, _) =>
            if (eradicated(r)) {
                log("[SHAGGAI-ERROR] blocked a move into the Eradicated Area", r)
                EndAction(self)
            }
            else {
                if (skipOnly(self, u.uclass, o).has(r))
                    game.shaggaiSkipped = true
                UnknownContinue
            }

        case AnimatedRushMoveAction(_, ur, dest, _, _, _, _, _, _) =>
            if (skipStep(game.unit(ur).region).has(dest))
                game.shaggaiRushSkipped = true
            UnknownContinue

        case AnimatedRushCancelAction(_, _, _, _, _) =>
            game.shaggaiRushSkipped = false
            UnknownContinue

        // It Walks Unseen is part of the Move Action, so MoveDoneAction collects the cost.
        case DireYogFreeMoveAction(_, ur, d, _) =>
            if (skipStep(game.unit(ur).region).has(d))
                game.shaggaiSkipped = true
            UnknownContinue

        case TIScavengeMoveAction(from, to) =>
            if (skipStep(from).has(to))
                game.shaggaiSkipped = true
            UnknownContinue

        case TIScavengeMoveDoneAction() if game.shaggaiSkipped =>
            val movers = TI.units.%(u => u.tag(Moved) && u.region.inPlay)

            if (movers.num > 1)
                Ask(TI).each(movers)(u => ShaggaiScavengeTransitAction(TI, u.ref))
            else {
                game.shaggaiSkipped = false
                movers.foreach(u => sacrifice(TI, u))
                Force(TIScavengeMoveDoneAction())
            }

        case ShaggaiScavengeTransitAction(self, ur) =>
            game.shaggaiSkipped = false
            sacrifice(self, game.unit(ur))
            Force(TIScavengeMoveDoneAction())

        case MoveDoneAction(self) if game.shaggaiSkipped || game.shaggaiRushSkipped =>
            val movers = game.factions./~(_.units.%(u => u.tag(Moved) && u.region.inPlay))

            if (movers.num > 1)
                Ask(self).each(movers)(u => ShaggaiTransitAction(self, u.ref))
            else {
                game.shaggaiSkipped = false
                game.shaggaiRushSkipped = false
                movers.foreach(u => sacrificeMover(self, u))
                Force(MoveDoneAction(self))
            }

        case ShaggaiTransitAction(self, ur) =>
            game.shaggaiSkipped = false
            game.shaggaiRushSkipped = false
            sacrificeMover(self, game.unit(ur))
            Force(MoveDoneAction(self))

        // The Screaming Dead moves Units without teleporting them, so it pays too.
        case ScreamingDeadAction(self, o, r) =>
            game.shaggaiScreamers = $
            game.shaggaiSkipped = skipStep(o).has(r)
            UnknownContinue

        case ScreamingDeadFollowAction(self, o, r, uc) =>
            if (game.shaggaiSkipped)
                game.shaggaiScreamers :+= self.at(o).one(uc).ref
            UnknownContinue

        case ScreamingDeadDoneAction(self) if game.shaggaiSkipped =>
            val movers = game.shaggaiScreamers./(game.unit(_))

            if (movers.num > 1)
                Ask(self).each(movers)(u => ShaggaiScreamTransitAction(self, u.ref))
            else {
                game.shaggaiSkipped = false
                movers.foreach(u => sacrifice(self, u))
                Force(ScreamingDeadDoneAction(self))
            }

        case ShaggaiScreamTransitAction(self, ur) =>
            game.shaggaiSkipped = false
            sacrifice(self, game.unit(ur))
            Force(ScreamingDeadDoneAction(self.asInstanceOf[YS]))

        // Pilgrimage moves a group too. It pays before Proselytize; the Unit still counts as moved.
        case DCPilgrimageDestAction(self, prophet, dest) =>
            game.shaggaiScreamers = $
            game.shaggaiGroupSkipped = skipStep(game.unit(prophet).region).has(dest)
            UnknownContinue

        case DCPilgrimageUnitMoveAction(_, _, _, ur, _) =>
            if (game.shaggaiGroupSkipped)
                game.shaggaiScreamers :+= ur
            UnknownContinue

        case DCPilgrimageDoneAction(self, prophet, dest) if game.shaggaiGroupSkipped =>
            Force(DCPilgrimageUnitContinueAction(self, prophet, dest, $))

        case DCPilgrimageUnitContinueAction(self, prophet, dest, remaining) if game.shaggaiGroupSkipped && remaining.none =>
            val movers = game.shaggaiScreamers./(game.unit(_))

            if (movers.num > 1)
                Ask(self).each(movers)(u => ShaggaiPilgrimageTransitAction(self, prophet, dest, u.ref))
            else {
                game.shaggaiGroupSkipped = false
                movers.foreach(u => sacrifice(self, u))
                Force(DCPilgrimageUnitContinueAction(self, prophet, dest, $))
            }

        case ShaggaiPilgrimageTransitAction(self, prophet, dest, ur) =>
            game.shaggaiGroupSkipped = false
            sacrifice(self, game.unit(ur))
            Force(DCPilgrimageUnitContinueAction(self, prophet, dest, $))

        // Tsunami and Manned Battlements pay when their action ends.
        case TsunamiAction(_, eye, source, dest, extras) =>
            game.shaggaiScreamers = eye +: extras
            game.shaggaiGroupSkipped = skipStep(source).has(dest)
            UnknownContinue

        case MannedBattlementsDestAction(_, source, units, dest) =>
            game.shaggaiScreamers = units
            game.shaggaiGroupSkipped = FMExpansion.contiguousWallGroup(source).has(dest).not
            UnknownContinue

        case MannedBattlementsSeparatelyAction(_, _, units, _) =>
            game.shaggaiScreamers = units
            game.shaggaiGroupSkipped = false
            UnknownContinue

        case MannedBattlementsUnitMoveAction(_, source, _, _, _, dest) =>
            if (FMExpansion.contiguousWallGroup(source).has(dest).not)
                game.shaggaiGroupSkipped = true
            UnknownContinue

        // Forced group moves of other factions' Units: see forcedGroupMoves.
        case GodOfForgetfulnessAction(self, d, r) if forcedGroupMoves == 2 && skipStep(r).has(d) =>
            game.shaggaiScreamers = self.enemies./~(_.at(r).cultists)./(_.ref)
            game.shaggaiGroupSkipped = true
            UnknownContinue

        case FatherDagonTsunamiTargetAction(_, r) if forcedGroupMoves == 2 =>
            game.shaggaiScreamers = $
            UnknownContinue

        case MotherHydraAgonyStingTargetAction(_, r) if forcedGroupMoves == 2 =>
            game.shaggaiScreamers = $
            UnknownContinue

        case ForcedCultistMoveProcessAction(_, from, remaining, oceanDest, _) if forcedGroupMoves == 2 && remaining.any =>
            // A lone destination is taken without a menu; the others come through ForcedCultistMoveAction.
            val dests = forcedConnected(from).%(r => (r.glyph == Ocean) == oceanDest)
            if (dests.num == 1) {
                game.shaggaiScreamers = game.shaggaiScreamers ++ remaining.head._2
                if (skipStep(from).has(dests.head))
                    game.shaggaiGroupSkipped = true
            }
            UnknownContinue

        case ForcedCultistMoveAction(_, u, dest, _, _) if forcedGroupMoves == 2 && u != null =>
            game.shaggaiScreamers = game.shaggaiScreamers :+ u
            if (game.unitOpt(u).exists(x => skipStep(x.region).has(dest)))
                game.shaggaiGroupSkipped = true
            UnknownContinue

        case EndAction(self) if game.shaggaiGroupSkipped =>
            val movers = game.shaggaiScreamers./(game.unit(_)).%(_.region.inPlay)

            if (movers.num > 1)
                Ask(self).each(movers)(u => ShaggaiGroupTransitAction(self, u.ref))
            else {
                game.shaggaiGroupSkipped = false
                movers.foreach(u => sacrifice(self, u))
                Force(EndAction(self))
            }

        case ShaggaiGroupTransitAction(self, ur) =>
            game.shaggaiGroupSkipped = false
            sacrifice(self, game.unit(ur))
            Force(EndAction(self))

        // ── Cosmic Power ───────────────────────────────────────────────────
        case ShaggaiPowerMainAction(self) =>
            Ask(self)
                .each(self.unfulfilled.indices.toList)(n => ShaggaiPowerRequirementAction(self, n))
                .each(gooBooks(self))(sb => ShaggaiPowerGOOAction(self, sb))
                .cancel

        case ShaggaiPowerRequirementAction(self, n) =>
            val rq = self.unfulfilled(n)
            self.payPower(6, "on Cosmic Power")
            self.unfulfilled = self.unfulfilled.but(rq)
            if (awakenings.exists(_._1 == rq))
                game.shaggaiNotAwakened :+= (self, rq)
            self.log("used", "Cosmic Power".styled("nt"), "instead of the requirement", rq.text.styled(self))
            CheckSpellbooksAction(EndAction(self))

        case ShaggaiPowerGOOAction(self, sb) =>
            self.payPower(6, "on Cosmic Power")
            self.upgrades :+= sb
            self.log("used", "Cosmic Power".styled("nt"), "and gained", sb)
            EndAction(self)

        // ── Summon / Awaken / Cathedral anywhere ───────────────────────────
        case ShaggaiSummonMainAction(self, uc, l) =>
            Ask(self).each(l)(r => ShaggaiSummonAction(self, uc, r)).cancel

        case ShaggaiSummonAction(self, uc, r) =>
            unbound(self)
            Force(SummonAction(self, uc, r))

        case ShaggaiAwakenMainAction(self, Glaaki, l) =>
            val pairs = l./~(r => (max(0, 7 - game.deathsHead) to 7).toList.%(p => self.affords(p + 2)(r))./(p => r -> p))
            Ask(self).each(pairs)((r, p) => ShaggaiGlaakiAction(self, r, p)).cancel

        case ShaggaiAwakenMainAction(self, ShubNiggurath, l) =>
            Ask(self).each(l)(r => ShaggaiShubAreaAction(self, r)).cancel

        case ShaggaiAwakenMainAction(self, uc, l) =>
            Ask(self).some(l)(r => freeAwakenCost(self, uc)./(cost => ShaggaiAwakenAction(self, uc, r, cost)).toList).cancel

        case ShaggaiGlaakiAction(self, r, power) =>
            unbound(self)
            Force(TSAwakenGlaakiPayAction(self, r, power, 7 - power))

        case ShaggaiShubAreaAction(self, r) =>
            val cultists = areasWithMoon./~(a => self.at(a).cultists.sortP.take(2) ++ MindParasite.heldFrom(self).%(_.region == a).take(2))
            val pairs = cultists./~(a => cultists.dropWhile(_ != a).drop(1)./(b => (a, b))).distinct.distinctBy { case (a, b) => (a.region, a.uclass, MindParasite.isParasitized(a), b.region, b.uclass, MindParasite.isParasitized(b)) }
            Ask(self).each(pairs)((a, b) => ShaggaiShubAction(self, r, a.ref, b.ref)).cancel

        case ShaggaiShubAction(self, r, a, b) =>
            unbound(self)
            $(a, b)./(ur => MindParasite.reclaim(game.unit(ur))).foreach { u =>
                log(u, "in", u.region, "was sacrificed")
                game.eliminate(u)
            }
            Force(AwakenAction(self, ShubNiggurath, r, 8))

        case ShaggaiAwakenAction(self, uc, r, cost) =>
            unbound(self)
            // Ubbo-Sathla still asks which High Priest pays.
            if (uc == UbboSathla)
                Force(TTAwakenUbboSathlaChooseHPAction(self, r, cost))
            else
            if (uc == BlackSphinx)
                Force(SWAwakenSphinxRegionAction(self, r))
            else
                Force(AwakenAction(self, uc, r, cost))

        case ShaggaiGhatanothoaMainAction(self, cost) =>
            Ask(self).each(areas.%(r => self.affords(cost + 2)(r)))(r => ShaggaiGhatanothoaAction(self, r, cost)).cancel

        case ShaggaiCathedralMainAction(self, l) =>
            Ask(self).each(l)(r => ShaggaiCathedralAction(self, r)).cancel

        case ShaggaiCathedralAction(self, r) =>
            unbound(self)
            Force(BuildCathedralAction(self.asInstanceOf[AN], r))

        case _ => UnknownContinue
    }

    // Burrow counts the Units that Moved, so the Eliminated one keeps its movement marks.
    private def sacrificeMover(self : Faction, u : UnitFigure)(implicit game : Game) {
        val marks = u.state.%(s => s == Moved || s == MovedForFree || s == MovedForExtra)
        val burrow = self.can(Burrow) && u.faction == self
        sacrifice(self, u)
        if (burrow)
            marks.foreach(u.add)
    }
}

// Bot help for every bot (BotX.askE and Bot3.askE). No effect on other maps.
object ShaggaiBots {
    // Higher is better: enemy Gates first, then enemy Units; away from our own.
    def wormScore(self : Faction, r : Region)(implicit game : Game) : Int = {
        val enemies = game.factions.but(self)
        enemies.%(_.gates.has(r)).num * 1000 + enemies./(_.at(r).num).sum * 10 - self.gates.has(r).??(500) - self.at(r).num * 20
    }

    private def unitValue(ur : UnitRef)(implicit game : Game) : Int = {
        val u = game.unit(ur)
        u.uclass.cost * 10 + u.onGate.??(100) + (u.uclass.utype == GOO).??(1000)
    }

    def crossing(a : Action)(implicit game : Game) : Boolean = a.unwrap match {
        case MoveAction(f, u, from, to, _) => ShaggaiExpansion.skipOnly(f, u.uclass, from).has(to)
        case ScreamingDeadAction(_, o, r) => ShaggaiExpansion.skipStep(o).has(r)
        case TIScavengeMoveAction(from, to) => ShaggaiExpansion.skipStep(from).has(to)
        case DCPilgrimageDestAction(_, prophet, dest) => ShaggaiExpansion.skipStep(game.unit(prophet).region).has(dest)
        case TsunamiExtrasPickAction(_, _, source, dest, _, _) => ShaggaiExpansion.skipStep(source).has(dest)
        case MannedBattlementsDestAction(_, source, _, dest) => FMExpansion.contiguousWallGroup(source).has(dest).not
        case DireYogFreeMoveAction(_, ur, d, _) => ShaggaiExpansion.skipStep(game.unit(ur).region).has(d)
        case AnimatedRushMoveAction(_, ur, d, _, _, _, _, _, _) => ShaggaiExpansion.skipStep(game.unit(ur).region).has(d)
        case _ => false
    }

    // Optional Shaggai actions the bots do not weigh.
    private def optional(a : Action) : Boolean = a.unwrap match {
        case _ : ShaggaiPowerMainAction | _ : ShaggaiPowerRequirementAction | _ : ShaggaiPowerGOOAction => true
        case _ : ShaggaiSummonMainAction | _ : ShaggaiSummonAction => true
        case _ : ShaggaiAwakenMainAction | _ : ShaggaiAwakenAction | _ : ShaggaiShubAreaAction | _ : ShaggaiShubAction | _ : ShaggaiGlaakiAction => true
        case _ : ShaggaiGhatanothoaMainAction | _ : ShaggaiGhatanothoaAction => true
        case _ : ShaggaiCathedralMainAction | _ : ShaggaiCathedralAction => true
        case _ => false
    }

    def adjust(actions : $[Action])(implicit game : Game) : $[Action] =
        if (game.board.isShaggaiMap.not)
            actions
        else {
            val worms = actions.%(_.unwrap match {
                case _ : ShaggaiWormAction => true
                case _ => false
            })

            val transit = actions.%(_.unwrap match {
                case _ : ShaggaiTransitAction | _ : ShaggaiScreamTransitAction | _ : ShaggaiScavengeTransitAction | _ : ShaggaiGroupTransitAction | _ : ShaggaiPilgrimageTransitAction => true
                case _ => false
            })

            // Cosmic Power closes out the last two Spellbooks.
            val power = actions.%(_.unwrap match {
                case ShaggaiPowerRequirementAction(f, _) => f.unfulfilled.num <= 2
                case _ => false
            })

            if (worms.any)
                $(worms.maxBy(_.unwrap match {
                    case ShaggaiWormAction(f, r, _, _) => wormScore(f, r)
                    case _ => 0
                }))
            else if (transit.any)
                $(transit.minBy(_.unwrap match {
                    case ShaggaiTransitAction(_, ur) => unitValue(ur)
                    case ShaggaiScreamTransitAction(_, ur) => unitValue(ur)
                    case ShaggaiScavengeTransitAction(_, ur) => unitValue(ur)
                    case ShaggaiGroupTransitAction(_, ur) => unitValue(ur)
                    case ShaggaiPilgrimageTransitAction(_, _, _, ur) => unitValue(ur)
                    case _ => 0
                }))
            else if (power.any)
                $(power.head)
            else {
                val kept = actions.%(a => optional(a).not && crossing(a).not)

                if (kept.any) kept else actions
            }
        }
}
