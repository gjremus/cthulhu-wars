package cws

import hrf.colmat._

import html._


case object Mutant extends FactionUnitClass(OW, "Mutant", Monster, 2)
case object Abomination extends FactionUnitClass(OW, "Abomination", Monster, 3)
case object SpawnOW extends FactionUnitClass(OW, "Spawn of Yog-Sothoth", Monster, 4) { override def plural = "Spawns of Yog-Sothoth" }
case object YogSothoth extends FactionUnitClass(OW, "Yog-Sothoth", GOO, 6)

// FACTION POWER — use .has(), NOT blocked by Moonbeast or Elder Thing
case object BeyondOne extends FactionSpellbook(OW, "The Beyond One")
// GOO UNIQUE POWER — use .has(), blocked by Elder Thing, NOT by Moonbeast
case object KeyAndGate extends FactionSpellbook(OW, "The Key and the Gate")

// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object TheyBreakThrough extends FactionSpellbook(OW, "They Break Through")
// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object MillionFavoredOnes extends FactionSpellbook(OW, "The Million Favored Ones") with BattleSpellbook
// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object ChannelPower extends FactionSpellbook(OW, "Channel Power") with BattleSpellbook
// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object DreadCurse extends FactionSpellbook(OW, "Dread Curse of Azathoth")
// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object DragonAscending extends FactionSpellbook(OW, "Dragon Ascending")
// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object DragonDescending extends FactionSpellbook(OW, "Dragon Descending")

case object EightGates extends Requirement("8 gates on the map")
case object TenGates extends Requirement("10 gates on the map")
case object TwelveGates extends Requirement("12 gates on the map")
case object UnitsAtEnemyGates extends Requirement("Units at 2 enemy gates") {
    // Cheap Mutants raises the threshold from 2 to 3; reflect that in every
    // surface this label appears (faction-card empty SB slot, satisfy log
    // line, overlay popup) so the displayed number matches the rule actually
    // being checked in OWExpansion.triggers.
    override def displayText(implicit game : Game) : String =
        if (game.options.has(OpenerCheapMutants)) "Units at 3 enemy gates"
        else "Units at 2 enemy gates"
}
case object LoseUnitInBattle extends Requirement("Lose unit in battle")
case object GooMeetsGoo extends Requirement("GOO in area with enemy GOO")
case object AwakenYogSothoth extends Requirement("Awaken Yog-Sothoth")


case object OW extends Faction { f =>
    def name = "Opener of the Way"
    def short = "OW"
    def style = "ow"

    override def abilities = $(BeyondOne, KeyAndGate)
    override def baseLibrary = $(TheyBreakThrough, DreadCurse, MillionFavoredOnes, ChannelPower, DragonAscending, DragonDescending)
    override def requirements(options : $[GameOption]) = $(EightGates) ++
        $((options.has(PlayerCount(3)) || (options.has(PlayerCount(4)) && options.has(Opener4P10Gates))).?(TenGates).|(TwelveGates)) ++
        $(UnitsAtEnemyGates, LoseUnitInBattle, GooMeetsGoo, AwakenYogSothoth)

    val allUnits =
        1.times(YogSothoth) ++
        2.times(SpawnOW) ++
        3.times(Abomination) ++
        4.times(Mutant) ++
        6.times(Acolyte)

    def mutantCost(r : Region)(implicit game : Game) = {
        // Cheap mutants: always cost 1 power regardless of gate ownership
        1
    }

    override def recruitCost(u : UnitClass, r : Region)(implicit game : Game) =
        if (u == Mutant && game.options.has(OpenerCheapMutants)) mutantCost(r) else u.cost + clanPatriarchDelta(u, r)

    override def summonCost(u : UnitClass, r : Region)(implicit game : Game) =
        if (u == Mutant && game.options.has(OpenerCheapMutants)) mutantCost(r) else u.cost

    override def awakenCost(u : UnitClass, r : Region)(implicit game : Game) = u match {
        case YogSothoth => f.at(r, SpawnOW).any.?(6)
        case _ => None
    }

    def strength(units : $[UnitFigure], opponent : Faction)(implicit game : Game) : Int =
        units(Mutant).num * 1 +
        units(Abomination).num * 2 +
        units(SpawnOW).num * 3 +
        units(YogSothoth).not(Zeroed).num * (2 * factions.but(f)./(fac => if (fac == TB) fac.factionGOOs.any.??(1) else fac.factionGOOs.num).sum) +
        neutralStrength(units, opponent)
}


case class BeyondOneMainAction(self : Faction, l : $[Region]) extends OptionFactionAction(BeyondOne.styled(self)) with MainQuestion with Soft
case class BeyondOneUnitAction(self : Faction, o : Region, uc : UnitClass) extends BaseFactionAction(BeyondOne.styled(self), uc.styled(self) + " from " + o) with Soft
case class BeyondOneAction(self : Faction, o : Region, uc : UnitClass, r : Region) extends BaseFactionAction(BeyondOne.styled(self) + " from " + o + " with " + uc.styled(self) + " to", implicit g => r + self.iced(r))

case class DreadCurseMainAction(self : OW, n : Int, l : $[Region]) extends OptionFactionAction(DreadCurse) with MainQuestion with Soft
case class DreadCurseAction(self : OW, n : Int, r : Region) extends BaseFactionAction(DreadCurse, implicit g => r + self.iced(r))
case class DreadCurseRollAction(f : OW, r : Region, x : $[BattleRoll]) extends ForcedAction
case class DreadCurseSplitAction(self : OW, r : Region, x : $[BattleRoll], e : $[Faction], k : $[Faction], p : $[Faction]) extends BaseFactionAction("" + DreadCurse + " in " + r + "<br/>" + x.any.?(x.mkString(" ")).|("None"), e.%(f => k.count(f) + p.count(f) > 0)./(f => "" + f + " - " + (k.count(f).times(Kill) ++ p.count(f).times(Pain)).mkString(" ")).mkString("<br/>"))
// TODO UnitRef
case class DreadCurseAssignAction(f : OW, r : Region, e : $[Faction], k : $[Faction], p : $[Faction], self : Faction, s : BattleRoll, uc : UnitClass) extends BaseFactionAction("Assign " + s + " in " + r, uc.styled(self))
// TODO UnitRef
case class DreadCurseRetreatAction(self : OW, r : Region, e : $[Faction], f : Faction, uc : UnitClass) extends BaseFactionAction("Retreat from " + r, uc.styled(self))
// TODO UnitRef
case class DreadCurseRetreatToAction(self : OW, r : Region, e : $[Faction], f : Faction, uc : UnitClass, d : Region) extends BaseFactionAction("Retreat " + uc.styled(f) + " from " + r + " to", d)

case class DragonDescendingDoomAction(self : OW, n : Int) extends OptionFactionAction("Ritual with " + DragonDescending) with DoomQuestion

case class DragonAscendingCommandsAction(self : OW, then : ForcedAction) extends ForcedAction

case class DragonAscendingMainAction(self : OW) extends OptionFactionAction(DragonAscending) with MainQuestion with Soft
case class DragonAscendingDoomAction(self : OW) extends OptionFactionAction(DragonAscending) with DoomQuestion with Soft

case class DragonAscendingOutOfTurnAction(self : OW) extends BaseFactionAction(DragonAscending, implicit g => "Rise to " + factions./(_.power).max.power) with Soft

case class DragonAscendingPromptAction(self : OW, e : Faction, then : ForcedAction) extends ForcedAction with Soft
case class DragonAscendingAction(self : OW, f : |[Faction], reason : |[String], n : Int, then : ForcedAction) extends BaseFactionAction("" + DragonAscending + reason./(r => " before " + f./("" + _ + " ").|("") + r).|(""), "Rise to " + n.power)
case class DragonAscendingAskAction(self : OW, f : |[Faction], reason : String, then : ForcedAction) extends ForcedAction
case class DragonAscendingInstantAction(then : ForcedAction) extends ForcedAction
case class DragonAscendingUpAction(reason : String, then : ForcedAction) extends ForcedAction
case class DragonAscendingDownAction(f : Faction, reason : String, then : ForcedAction) extends ForcedAction
case class DragonAscendingCancelAction(self : OW, then : ForcedAction) extends BaseFactionAction(None, "Cancel")


object OWExpansion extends Expansion {
    override def triggers()(implicit game : Game) {
        val f = OW
        f.satisfyIf(EightGates, "Eight Gates on the map", game.gatesInExistence.num >= 8)
        f.satisfyIf(TenGates, "Ten Gates on the map", game.gatesInExistence.num >= 10)
        f.satisfyIf(TwelveGates, "Twelve Gates on the map", game.gatesInExistence.num >= 12)
        // Nov 2026: The Watcher is a NeutralFaction stored in game.neutrals, never in
        // game.factions, so it never appears in f.enemies — check its own map presence
        // directly (guarded by isYuggothMap since game.neutrals only registers it on
        // Yuggoth boards; see TheWatcherFaction comment in MapExpansion.scala).
        f.satisfyIf(GooMeetsGoo, "GOO shares Area with another GOO", areas.%(r => f.at(r).goos.any && (f.enemies.%(_.at(r).goos.any).any || (game.board.isYuggothMap && TheWatcherFaction.at(r).goos.any))).any)
        val unitsAtEnemyGatesThreshold = if (game.options.has(OpenerCheapMutants)) 3 else 2
        val unitsAtEnemyGatesLabel = if (game.options.has(OpenerCheapMutants)) "Units at three enemy Gates" else "Units at two enemy Gates"
        f.satisfyIf(UnitsAtEnemyGates, unitsAtEnemyGatesLabel, (areas ++ game.factions.has(BB).??($(BB.moon))).%(r => f.at(r).any && f.enemies.%(_.gates.has(r)).any).num >= unitsAtEnemyGatesThreshold)
    }

    override def eliminate(u : UnitFigure)(implicit game : Game) : Unit = {
        if (OW.unitGate.has(u))
            OW.unitGate = OW.unitGate.but(u)
    }

    // The Invasion's Lord's Shadows are "identical to Gates for all purposes except
    // where stated" (Lord's Shadows card). The card says a Gate may be BUILT in an
    // Area holding a Lord's Shadow, but may NOT be MOVED there by abilities like The
    // Beyond One — the ability forbids moving the Gate to another Area with a Gate.
    // `game.gates` does not contain Shadows (they live in `game.tiLordsShadowRegions`),
    // so they must be excluded from Beyond One's destinations explicitly.
    // Reported in game "Power and Colour": Sleeper borrowed The Beyond One through
    // Ancient Sorcery and moved a Gate into The Invasion's starting Shadow in North
    // Atlantic. (Entry 615.)
    def beyondOneDestinations(self : Faction)(implicit game : Game) : $[Region] =
        areas.diff(game.gates).diff(game.tiLordsShadowRegions).%(self.affords(1))

    def perform(action : Action, soft : VoidGuard)(implicit game : Game) = action @@ {
        // DOOM
        case DoomAction(f : OW) =>
            implicit val asking = Asking(f)

            if (f.want(DragonAscending) && factions.%(_.power > f.power).any)
                + DragonAscendingDoomAction(f)

            game.rituals(f)

            if (f.can(DragonDescending))
                if (f.power >= game.ritualCost && f.acted.not)
                    + DragonDescendingDoomAction(f, game.ritualCost)

            game.reveals(f)

            game.highPriests(f)

            game.hires(f)

            game.recruitsWhateley(f)

            game.motherOfMonsters(f)

            game.doomDone(f)

            asking

        // ACTIONS
        case MainAction(f : OW) if f.active.not =>
            implicit val asking = Asking(f)

            if (f.can(DragonAscending)) {
                val raise = factions./(_.power).max - f.power
                val threshold = f.commands.of[DragonAscendingPower].single./(_.power).|(1)

                if (raise >= threshold)
                    + DragonAscendingMainAction(f)
            }

            game.reveals(f)

            + NextPlayerAction(f).as("Skip")("" + f + " action")

            asking

        case MainAction(f : OW) if f.acted =>
            UnknownContinue

        case MainAction(f : OW) =>
            implicit val asking = Asking(f)

            if (f.want(DragonAscending) && f.power < f.enemies./(_.power).max)
                + DragonAscendingMainAction(f)

            game.moves(f)

            // Nov 2026: The Watcher (NeutralFaction, excluded from f.enemies) counts as an enemy
            // GOO disqualifying an origin Gate here too, when on the board.
            if (f.can(BeyondOne) && game.gates.num < areas.num && beyondOneDestinations(f).any)
                game.gates.%(r => f.enemies.%(_.at(r, GOO, ElderGod).any).none && !(game.board.isYuggothMap && TheWatcherFaction.at(r).any)).%(r => f.at(r).%(u => u.uclass.cost >= 3 && (u.canMove || u.uclass == HoundOfTindalos)).any).some.foreach {
                    + BeyondOneMainAction(f, _)
                }

            game.captures(f)

            game.recruits(f)

            game.battles(f)

            game.controls(f)

            game.builds(f)

            game.summons(f)

            game.awakens(f)

            game.independents(f)

            if (f.can(DreadCurse)) {
                var n = f.all(Abomination).num + f.all(SpawnOW).num
                // Opener Buff: Yog Curse Die — Yog-Sothoth adds 1 die when in play
                if (game.options.has(OpenerYogCurseDie) && f.allInPlay.%(_.uclass == YogSothoth).any)
                    n += 1
                if (n > 0) {
                    val allAreas = areas ++ game.factions.has(BB).??($(BB.moon))
                    // Dread Curse of Azathoth targets enemy UNITS. A still-Building AN
                    // Cathedral is not a Unit, so a region whose only enemy presence is a
                    // dormant Cathedral is NOT a valid target (mirror AN.unitsAt below).
                    val l = allAreas.%(f.affords(2)).%(r => f.enemies.exists(e => AN.unitsAt(e, r).any) || game.zoogsIn(r))
                    if (l.any)
                        + DreadCurseMainAction(f, n, l)
                }
            }

            game.neutralSpellbooks(f)

            game.libraryActions(f)

            game.highPriests(f)

            game.reveals(f)

            game.endTurn(f)(f.battled.any)

            asking

        // AWAKEN
        case AwakenedAction(self, YogSothoth, r, cost) =>
            val s = self.at(r).one(SpawnOW)

            game.eliminate(s)

            self.log("replaced", s, "in", r)

            self.unitGate = self.at(r, YogSothoth).single

            self.satisfy(AwakenYogSothoth, "Awaken Yog-Sothoth")

            EndAction(self)

        // BEYOND ONE
        case BeyondOneMainAction(self, l) =>
            Ask(self).each(l./~(r => self.at(r).%(_.uclass.cost >= 3)).%(u => u.canMove || u.uclass == HoundOfTindalos))(u => BeyondOneUnitAction(self, u.region, u.uclass)).cancel

        case BeyondOneUnitAction(self, o, uc) =>
            Ask(self).each(beyondOneDestinations(self))(r => BeyondOneAction(self, o, uc, r)).cancel

        case BeyondOneAction(self, o, uc, r) =>
            self.power -= 1
            self.payTax(r)
            // 2026-07-23: only move the gate when the source region actually has one.
            // Without this guard a repeated Beyond One from a now-gateless source added a
            // gate at the destination while removing nothing, leaving a phantom gate behind
            // (game 540 South Pacific). Gate must LEAVE the source, not be duplicated.
            if (game.gates.has(o)) {
                game.gates :-= o
                game.gates :+= r
                factions.%(_.gates.contains(o)).foreach { f =>
                    f.gates :-= o
                    f.gates :+= r
                    f.at(o).%(_.onGate).single.foreach(_.region = r)
                }
            }
            // 2026-07-18: Beyond One must also update chaos gate tracking when moving DS chaos gates.
            // Without this, moving a chaos gate leaves it in the old location's chaosGateRegions list,
            // causing the map to show both a chaos gate (at old location) and a normal gate (at new location).
            if (game.factions.has(DS) && game.chaosGateRegions.has(o)) {
                game.chaosGateRegions = game.chaosGateRegions.%(c => c != o)
                game.chaosGateRegions :+= r
            }
            // 2026-05-27 (mirrored from Library 2026-05-11 fix): use
            // `headOption` instead of `.one` here. When OW Beyond One's its
            // own gate, the only OW unit OW can use to occupy the gate
            // (cost-3+) is a High Priest, which IS the on-gate keeper. The
            // loop above already moved that HP to `r`, so
            // `self.at(o).one(uc)` would crash with head-of-empty-list. The
            // intent of this line is "also move the unit OW spent to power
            // Beyond One" — but when that unit was the keeper, the loop did
            // it already, so we no-op. Yog-Sothoth IS a gate (not on a gate)
            // and can't be the `uc` here.
            self.at(o).%(_.uclass == uc).headOption.foreach(_.region = r)
            val gateType = if (game.factions.has(DS) && game.chaosGateRegions.has(r)) "Chaos Gate" else "gate"
            self.log("moved", gateType, "with", uc.styled(self), "from", o, "to", r)
            // Primeval: a Gate moved onto a Glacier is covered
            game.coverGate(r)

            // Firstborn Crater: immediately destroy gate if moved to crater region
            if (game.factions.has(FB) && game.fbCraters.has(r))
                FBExpansion.checkCraterDestroysGate(r)

            // Catnapping: Beyond One spent 1 Power to move OW's own cost-3+ unit off `o`.
            // Credit BB when that unit leaves the Moon (logged AFTER the move). The gate
            // leg is a non-unit and irrelevant to Catnapping; credit once.
            game.creditCatnappingOffMoon(self, o, 1, BeyondOne)
            // Chronophage: Beyond One moved own cost-3+ unit (with its gate) → offer teleport (A11).
            CronophageAfterMoveAction(self, EndAction(self))

        // DREAD CURSE
        case DreadCurseMainAction(self, n, l) =>
            Ask(self).each(l)(r => DreadCurseAction(self, n, r)).cancel

        case DreadCurseAction(self, n, r) =>
            self.power -= 2
            self.payTax(r)

            // Round 8 Bug 37/54: record Dread Curse target region for Cyclopean Gaze.
            // Dread Curse targets a region without moving OW units there (snapshot delta = 0),
            // but CG should fire if the region has FB Revenants/Ghatanothoa and OW units.
            // Recorded here (not in FBExpansion) because OWExpansion handles DreadCurseAction
            // before FBExpansion in the expansion dispatch order.
            // Bug 54: now appends to the unified fbCyclopeanGazeActionRegions list.
            if (game.factions.has(FB))
                game.fbCyclopeanGazeActionRegions :+= r

            self.log("sent", DreadCurse, "to", r)
            RollBattle(self, "" + DreadCurse, n, x => DreadCurseRollAction(self, r, x))

        case DreadCurseRollAction(self, r, x) =>
            self.log("rolled", x.mkString(" "))
            var k = x.count(Kill)
            var p = x.count(Pain)
            if (k + p == 0)
                EndAction(self)
            else {
                // Dread Curse targets UNITS only: AN.unitsAt drops any AN Cathedral that is
                // still a Building (no-op for every other figure), so a dormant Cathedral is
                // never counted, targeted, or hit by the curse.
                val e = (self.enemies ++ game.zoogsIn(r).$(ZoogFaction)).%(f => AN.unitsAt(f, r).any).sortBy(f => -AN.unitsAt(f, r).sortBy(_.uclass.cost).take(k)./(_.uclass.cost).sum)

                val kva = e./~(f => k.times(f)).combinations(k).$.sortBy(_.distinct.num)
                val pva = e./~(f => p.times(f)).combinations(p).$.sortBy(_.distinct.num)
                val kpva = kva./~(kk => pva./(pp => (kk, pp))).sortBy(v => 100 * v._1.distinct.num + 10 * v._2.distinct.num + (v._1 ++ v._2).distinct.num)

                val n = e./(f => AN.unitsAt(f, r).num).sum

                while (n < k + p && p > 0)
                    p -= 1
                while (n < k && k > 0)
                    k -= 1

                val kvb = e./~(f => min(k, AN.unitsAt(f, r).num).times(f)).combinations(k).$
                val pvb = e./~(f => min(p, AN.unitsAt(f, r).num).times(f)).combinations(p).$
                val kpvb = kvb./~(kk => pvb./(pp => (kk, pp))).%((a, b) => e.%(f => AN.unitsAt(f, r).num < (a ++ b).count(f)).none)

                Ask(self).each(kpvb)((a, b) => DreadCurseSplitAction(self, r, x, e.%(f => a.contains(f) || b.contains(f)), a, b))
            }

        case DreadCurseSplitAction(self, r, x, e, k, p) =>
            if (x.any && e.num > 1) {
                e.foreach { f =>
                    f.log("recieved", (k.count(f).times(Kill) ++ p.count(f).times(Pain)).mkString(" "))
                }
            }

            val ee = e.%(f => AN.unitsAt(f, r).%(_.health == Killed).num < k.count(f) || AN.unitsAt(f, r).%(_.health == Pained).num < p.count(f))

            val killall = ee.%(f => AN.unitsAt(f, r).num == k.count(f))

            killall.foreach(f => AN.unitsAt(f, r).foreach(_.health = Killed))

            val painall = ee.%(f => AN.unitsAt(f, r).num == p.count(f))

            painall.foreach(f => AN.unitsAt(f, r).foreach(_.health = Pained))

            val aa = ee.diff(killall).diff(painall)

            if (aa.any) {
                val f = aa(0)
                val rs = (k.count(f) - AN.unitsAt(f, r).%(_.health == Killed).num).times(Kill) ++ (p.count(f) - AN.unitsAt(f, r).%(_.health == Pained).num).times(Pain)
                val us = AN.unitsAt(f, r).%(_.health == Alive)./(_.uclass).sortBy(_.cost)
                val uu = (us.num > 1).?(us).|(us.take(1))
                // Dreamlands: nobody plays the Zoogs, and they are all alike
                Ask((f == ZoogFaction).?(self : Faction).|(f)).each((f == ZoogFaction).?(uu.take(1)).|(uu))(u => DreadCurseAssignAction(self, r, e, k, p, f, rs.first, u))
            }
            else {
                // Opener Buff: Yog Curse Die — ES for each enemy GOO killed (not pained)
                if (game.options.has(OpenerYogCurseDie)) {
                    val goosHit = e./~(f => AN.unitsAt(f, r).%(u => u.goo && u.health == Killed /* || u.health == Pained */))
                    if (goosHit.any) {
                        self.takeES(goosHit.num)
                        self.log("gained", goosHit.num.es, "from", DreadCurse, "(GOO killed)")
                    }
                }

                // Dreamlands: a Pained Zoog is Eliminated. There is no Battle, so nothing is reflected.
                if (e.has(ZoogFaction))
                    ZoogFaction.at(r).%(_.health == Pained).foreach { u =>
                        log(u, "was", "Eliminated".styled("kill"), "by a", Pain)
                        game.eliminate(u)
                    }

                e.foreach { f =>
                    game.tiFuryFilter(self, AN.unitsAt(f, r).%(_.health == Killed)).foreach { u =>
                        log(u, "was", "killed".styled("kill"))
                        game.eliminate(u)

                        if (u.goo)
                            factions.foreach { f =>
                                if (f.upgrades.has(Interdimensional).not && f.has(Daoloth)) {
                                    f.upgrades :+= Interdimensional

                                    log(f, "gained", Interdimensional.styled(f), "for", Daoloth.styled(f))
                                }
                            }
                    }
                }

                var m = e./~(f => AN.unitsAt(f, r).%(_.health == Pained))

                m = m.take(1)

                if (m.any)
                    Ask(self).each(m)(u => DreadCurseRetreatAction(self, r, e, u.faction, u.uclass))
                else
                    EndAction(self)
            }

        case DreadCurseAssignAction(f, r, e, k, p, self, s, uc) =>
            // Replay-safety: on reload the exact Alive target may no longer be
            // standing (rebuild-from-history state mismatch). Apply the kill/pain
            // if the unit is present; otherwise skip the mutation but keep the
            // flow going so the game does not crash. Live play always has the
            // target, so behavior is unchanged -- this only steps aside in the
            // exact spot that used to throw "head of empty list".
            // Replay-safety: apply the kill/pain ONLY to a genuinely Alive unit
            // of that class. If none is Alive we SKIP the mutation -- never fall
            // back to an already-Killed/Pained figure, because re-marking a killed
            // unit breaks the split's kill accounting and strands it on the board
            // (the Existence-and-Colour bug). Live play always has the Alive target.
            self.at(r, uc).%(_.health == Alive).sortP.headOption.foreach { u =>
                u.health = (s == Kill).?(Killed).|(Pained)
            }
            Ask(f).add(DreadCurseSplitAction(f, r, $, e, k, p))

        case DreadCurseRetreatAction(self, r, e, f, uc) =>
            val retreatDests = r.connectedForRetreat ++ (r == BB.moon).??(areas)
            Ask(self).each(retreatDests)(d => DreadCurseRetreatToAction(self, r, e, f, uc, d))

        case DreadCurseRetreatToAction(self, r, e, f, uc, d) =>
            // Replay-safety: the Pained unit to retreat may be absent on reload
            // (rebuild-from-history mismatch). Retreat it if present; otherwise
            // skip the placement but continue the retreat chain so the game does
            // not crash. Live play always has the unit, so behavior is unchanged.
            // Replay-safety: retreat ONLY a genuinely Pained unit of that class.
            // If none is Pained we SKIP -- never fall back to an Alive/Killed figure,
            // because moving the wrong (or already-dead) unit corrupts positions on
            // replay (the Existence-and-Colour bug). Live play always has the Pained unit.
            f.at(r, uc).%(_.health == Pained).sortP.headOption.foreach { u =>
                game.fbSuppressCGForPlacement = true
                u.region = d
                game.fbSuppressCGForPlacement = false
                u.onGate = false
                u.health = Alive
                log(u, "was", "pained".styled("pain"), "to", d)
            }

            var m = e./~(f => AN.unitsAt(f, r).%(_.health == Pained))

            m = m.take(1)

            if (m.any)
                Ask(self).each(m)(u => DreadCurseRetreatAction(self, r, e, u.faction, u.uclass))
            else {
                // Replay-safety sweep: eliminate any Killed units still standing in r
                // at the curse's terminal. On a short-board replay (e.g. a Zygote that
                // placed fewer acolytes than the recorded roll had results for), the
                // recorded stream can finish with a pain-retreat that finds no pained
                // unit, so the resolve loop never removes the already-killed units --
                // stranding them on the board forever (the Existence-and-Colour phantom
                // cultists). In live play every killed unit was already eliminated before
                // any retreat, so no Killed unit remains here and this is a no-op.
                e./~(f => AN.unitsAt(f, r).%(_.health == Killed)).foreach { u =>
                    log(u, "was", "killed".styled("kill"))
                    game.eliminate(u)
                }
                EndAction(self)
            }

        // DRAGON DESCENDING
        case DragonDescendingDoomAction(self, cost) =>
            self.oncePerGame :+= DragonDescending
            self.log("used", DragonDescending)
            Force(RitualAction(self, cost, 2))

        // DRAGON ASCENDING
        case SpellbookAction(_, _, DragonAscendingCommandsAction(_, _)) =>
            UnknownContinue

        case SpellbookAction(OW, DragonAscending, then) =>
            Force(SpellbookAction(OW, DragonAscending, DragonAscendingCommandsAction(OW, then)))

        case DragonAscendingCommandsAction(f, then) =>
            f.plans ++= $(
                DragonAscendingPrompt,
                DragonAscendingSkip,
                DragonAscendingPowerPlus2,
                DragonAscendingPowerPlus3,
                DragonAscendingPowerPlus5,
                DragonAscendingPowerPlus7,
                DragonAscendingPowerPlus9,
            )

            f.commands ++= $(DragonAscendingPrompt)

            then

        case DoomNextPlayerAction(f : OW) =>
            CheckSpellbooksAction(DragonAscendingInstantAction(DragonAscendingDownAction(f, "doom action", DoomAction(f))))

        case DragonAscendingMainAction(self) =>
            Ask(self).add(DragonAscendingAction(self, |(self), |("own action"), factions./(_.power).max, PreMainAction(self))).cancel

        case DragonAscendingDoomAction(self) =>
            Ask(self).add(DragonAscendingAction(self, |(self), |("own " + "Doom".styled("doom") + " action"), factions./(_.power).max, DoomAction(self))).cancel

        case DragonAscendingPromptAction(f, e, then) =>
            DragonAscendingAskAction(f, |(e), "action", then)

        case DragonAscendingAskAction(self, f, reason, then) =>
            val raise = factions./(_.power).max - self.power
            val threshold = self.commands.of[DragonAscendingPower].single./(_.power).|(1)

            Ask(self)
                .when(raise >= threshold)(DragonAscendingAction(self, f, |(reason), factions./(_.power).max, then))
                .add(DragonAscendingCancelAction(self, then))

        case DragonAscendingOutOfTurnAction(f) =>
            val raise = factions./(_.power).max - f.power

            Ask(f)
                .add(DragonAscendingAction(f, None, None, factions./(_.power).max, OutOfTurnReturn))
                .cancel

        case DragonAscendingAction(self, _, _, p, then) =>
            self.power = p
            self.active = self.hibernating.not
            self.oncePerGame :+= DragonAscending

            factions.foreach(_.ignorePerInstant = $)

            self.log("used", DragonAscending, "and rose to", p.power)

            self.plans = self.plans.notOf[DragonAscendingPlan]
            self.commands = self.commands.notOf[DragonAscendingPlan]

            Force(then)

        case DragonAscendingCancelAction(self, then) =>
            self.ignorePerInstant :+= DragonAscending
            Force(then)

        case DragonAscendingInstantAction(then) =>
            factions.foreach(f => f.ignorePerInstant = f.ignorePerInstant.but(DragonAscending))
            Force(then)

        case DragonAscendingUpAction(reason, then) =>
            val daf = factions.%(_.power < factions./(_.power).max).%(_.want(DragonAscending)).of[OW]

            if (daf.none)
                then
            else {
                val self = daf(0)
                DragonAscendingAskAction(self, None, reason, DragonAscendingUpAction(reason, then))
            }

        case DragonAscendingDownAction(f, reason, then) =>
            val daf = (f.power > f.enemies./(_.power).max).??(f.enemies.%(_.want(DragonAscending)).of[OW])

            if (daf.none || (f.hibernating && then == PreMainAction(f)))
                then
            else {
                val self = daf(0)
                DragonAscendingAskAction(self, |(f), reason, DragonAscendingDownAction(f, reason, then))
            }

        // ...
        case _ => UnknownContinue
    }
}
