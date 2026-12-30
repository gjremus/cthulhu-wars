package cws

import hrf.colmat._

import html._


case object Undead extends FactionUnitClass(YS, "Undead", Monster, 1)
case object Byakhee extends FactionUnitClass(YS, "Byakhee", Monster, 2)
case object KingInYellow extends FactionUnitClass(YS, "King in Yellow", GOO, 4)
case object Hastur extends FactionUnitClass(YS, "Hastur", GOO, 10)

// FACTION POWER — use .has(), NOT blocked by Moonbeast or Elder Thing
case object Feast extends FactionSpellbook(YS, "Feast")
// GOO UNIQUE POWER — use .has(), blocked by Elder Thing, NOT by Moonbeast
case object Desecrate extends FactionSpellbook(YS, "Desecrate")
// GOO UNIQUE POWER — use .has(), blocked by Elder Thing, NOT by Moonbeast
case object Vengeance extends FactionSpellbook(YS, "Vengeance") with BattleSpellbook

// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object Passion extends FactionSpellbook(YS, "Passion")
// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object Zingaya extends FactionSpellbook(YS, "Zingaya")
// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object Shriek extends FactionSpellbook(YS, "Shriek of the Byakhee")
// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object ScreamingDead extends FactionSpellbook(YS, "The Screaming Dead")
// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object ThirdEye extends FactionSpellbook(YS, "The Third Eye")
// SPELLBOOK — use .can(), CAN be blocked by Moonbeast
case object HWINTBN extends FactionSpellbook(YS, "He Who is Not to be Named")


case object Provide3Doom extends Requirement("Provide 3 Doom")
case object AwakenKing extends Requirement("Awaken King in Yellow")
case object DesecrateAA extends Requirement("Desecrate an Area with /^\\ Glyph")
case object DesecrateOO extends Requirement("Desecrate an Area with (*) Glyph")
case object DesecrateWW extends Requirement("Desecrate an Area with ||| Glyph")
case object AwakenHastur extends Requirement("Awaken Hastur", 1)


case object YS extends Faction { f =>
    def name = "Yellow Sign"
    def short = "YS"
    def style = "ys"

    override def abilities = $(Feast, Desecrate, Vengeance)
    override def baseLibrary = $(Passion, Zingaya, Shriek, ScreamingDead, ThirdEye, HWINTBN)
    override def requirements(options : $[GameOption]) = $(Provide3Doom, AwakenKing, DesecrateAA, DesecrateOO, DesecrateWW, AwakenHastur)

    val allUnits =
        1.times(Hastur) ++
        1.times(KingInYellow) ++
        4.times(Byakhee) ++
        6.times(Undead) ++
        6.times(Acolyte)

    override def awakenCost(u : UnitClass, r : Region)(implicit game : Game) = u match {
        case KingInYellow => (game.allGates.has(r).not && f.present(r)).?(4)
        case Hastur => (f.gates.has(r) && f.at(r, KingInYellow).any).?(10)
        case _ => None
    }

    def strength(units : $[UnitFigure], opponent : Faction)(implicit game : Game) : Int =
        units(Undead).num.useIf(_ > 0)(_ - 1) +
        units(Byakhee).num.useIf(_ > 0)(_ + 1) +
        units(Hastur).not(Zeroed).num * game.ritualCost +
        neutralStrength(units, opponent)
}


case class Provide3DoomMainAction(self : YS) extends OptionFactionAction("Get spellbook and another faction gets " + 3.doom) with MainQuestion with Soft
case class Provide3DoomAction(self : YS, f : Faction) extends BaseFactionAction("Get spellbook", "" + f + " gets " + 3.doom)

case class DesecrateMainAction(self : YS, r : Region, te : Boolean) extends OptionFactionAction(implicit g => "" + Desecrate + " " + r + te.??(" (" + ThirdEye + ")") + self.iced(r)) with MainQuestion
case class DesecrateRollAction(f : YS, r : Region, te : Boolean, x : Int) extends ForcedAction
case class DesecratePlaceAction(self : YS, r : Region, uc : UnitClass) extends BaseFactionAction("Place in " + r, uc.styled(self))

case class HWINTBNMainAction(self : YS, o : Region, l : $[Region]) extends OptionFactionAction(HWINTBN) with MainQuestion with Soft
case class HWINTBNAction(self : YS, o : Region, r : Region) extends BaseFactionAction(HWINTBN, implicit g => r + self.iced(r))

case class ScreamingDeadMainAction(self : YS, o : Region, l : $[Region]) extends OptionFactionAction(ScreamingDead) with MainQuestion with Soft
case class ScreamingDeadAction(self : YS, o : Region, r : Region) extends BaseFactionAction(ScreamingDead, implicit g => r + self.iced(r) + ShaggaiExpansion.lossNote(ShaggaiExpansion.skipStep(o)(g).has(r)))
case class ScreamingDeadFollowAction(self : YS, o : Region, r : Region, uc : UnitClass) extends BaseFactionAction("Follow " + KingInYellow, uc.styled(self))
case class ScreamingDeadDoneAction(self : YS) extends BaseFactionAction(None, "Done")

case class ShriekMainAction(self : YS, l : $[Region]) extends OptionFactionAction(Shriek) with MainQuestion with Soft
case class ShriekAction(self : YS, r : Region) extends BaseFactionAction(Shriek, implicit g => r + self.iced(r))
case class ShriekFromAction(self : YS, o : Region, r : Region) extends BaseFactionAction("" + Shriek + " to " + r, "" + Byakhee + " from " + o)
case class ShriekDoneAction(self : YS) extends BaseFactionAction(None, "Done")

case class ZingayaMainAction(self : YS, l : $[Region]) extends OptionFactionAction(Zingaya) with MainQuestion with Soft
case class ZingayaAction(self : YS, r : Region, f : Faction) extends BaseFactionAction(Zingaya, implicit g => Acolyte.styled(f) + " in " + r + self.iced(r))


object YSExpansion extends Expansion {
    override def eliminate(u : UnitFigure)(implicit game : Game) {
        // Yuggoth Surgery converts a Cultist into a Brain Cylinder via this same
        // game.eliminate() path, but that is NOT a real Kill/Capture — Passion must
        // not fire for it. See Game.yuggothSurgeryConversionInProgress.
        if (game.yuggothSurgeryConversionInProgress) return

        // The Moon is an off-map FactionRegion so region.glyph.onMap is false there;
        // a cultist killed on the Moon must still trigger Passion (it works in every
        // other non-Moon land Area). Include BB.moon explicitly.
        passionOnCapture(u)
    }

    // Non-standard captures that move a Cultist straight to a prison/card without game.eliminate must still trigger Passion.
    def passionOnCapture(u : UnitFigure)(implicit game : Game) {
        if (u.uclass.utype == Cultist && u.faction.has(Passion) && (u.region.glyph.onMap || u.region == BB.moon) && !MindParasite.isParasitized(u))
            u.faction.oncePerAction :+= Passion
    }

    override def afterAction()(implicit game : Game) {
        awardPassion()
    }

    // Pays out any pending Passion flags. Normally runs at the AfterAction boundary, but
    // Yuggoth's Watcher forced Attacks (start of Action Phase) never pass through
    // AfterAction — Battle.scala calls this directly when a Watcher battle ends so a
    // Cultist Killed by The Watcher gives YS its 1 Power immediately, not one Action late.
    // The flag is cleared on payout so the following AfterAction does not pay it again.
    def awardPassion()(implicit game : Game) {
        factions.%(_.has(Passion)).%(_.oncePerAction.has(Passion)).foreach { f =>
            f.oncePerAction :-= Passion
            f.power += 1

            f.log("got", 1.power, "from", Passion)

            // Fix: If a faction gains power during Action Phase and was marked inactive,
            // reactivate it so it gets turns. (Bug: YS Passion on DC Satiate while YS at 0)
            if (f.active.not && f.power > 0)
                f.active = true
        }
    }

    def perform(action : Action, soft : VoidGuard)(implicit game : Game) = action @@ {
        // ACTIONS
        case MainAction(f : YS) if f.active.not =>
            UnknownContinue

        case MainAction(f : YS) if f.acted =>
            UnknownContinue

        case MainAction(f : YS) =>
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

            if (f.has(Desecrate) && f.onMap(KingInYellow).any && game.desecrated.num <= 12 && ElderThingMindControl.suppresses(f.goo(KingInYellow)))
                + GroupAction("Desecrate".styled("nt") + " blocked by " + "Elder Thing".styled("nt"))
            else if (f.has(Desecrate) && f.onMap(KingInYellow).any && game.desecrated.num <= 12) {
                val r = f.goo(KingInYellow).region
                if (game.desecrated.has(r).not) {
                    val te = f.has(Hastur) && f.can(ThirdEye)
                    if (f.affords(te.?(1).|(2))(r))
                        + DesecrateMainAction(f, r, te)
                }
            }

            if (f.can(HWINTBN) && f.used(ScreamingDead).not && f.has(Hastur)) {
                val o = f.goo(Hastur).region
                // HWINTBN is a MOVE — it may NOT send Hastur TO the Moon (only BB may
                // move a unit to the Moon). `areas` excludes the Moon, which is correct
                // both when Hastur is on the Moon (moves OFF to any area) and on the map.
                areas.%(f.affords(1)).but(o).%(r => f.enemies.%(e => e.at(r).%(_.targetableAsCultistByEnemy).any).any).some.foreach { l =>
                    + HWINTBNMainAction(f, o, l)
                }
            }

            if (f.can(ScreamingDead) && f.used(HWINTBN).not && f.has(KingInYellow)) {
                val o = f.goo(KingInYellow).region
                // If KIY was Catnapped to the Moon, Screaming Dead may move him FROM
                // the Moon to any affordable area (the Moon is adjacent to all regions);
                // board.connected(Moon) is empty, so use all areas in that case.
                val dests = if (o == BB.moon) areas.%(f.affords(1))
                            else (game.board.connected(o) ++ ShaggaiExpansion.skipStep(o)).%(f.affords(1))
                dests.some.foreach { l =>
                    + ScreamingDeadMainAction(f, o, l)
                }
            }

            if (f.can(Zingaya) && f.pool(Undead).any) {
                val allAreas = areas ++ game.factions.has(BB).??($(BB.moon))
                allAreas.%(f.affords(1)).%(r => f.at(r, Undead).any).%(r => f.enemies.exists(e => e.at(r).%(_.targetableAsCultistByEnemy).any)).some.foreach { l =>
                    + ZingayaMainAction(f, l)
                }
            }

            if (f.can(Shriek) && f.has(Byakhee))
                areas.%(f.affords(1)).%(r => f.all(Byakhee).%(_.region != r).any).some.foreach { l =>
                    + ShriekMainAction(f, l)
                }

            if (f.needs(Provide3Doom))
                + Provide3DoomMainAction(f)

            game.neutralSpellbooks(f)

            game.libraryActions(f)

            game.highPriests(f)

            game.reveals(f)

            game.endTurn(f)(f.battled.any || f.oncePerRound.contains(HWINTBN) || f.oncePerRound.contains(ScreamingDead))

            asking

        // AWAKEN
        case AwakenedAction(self, KingInYellow, r, cost) =>
            self.satisfy(AwakenKing, "Awaken King in Yellow")

            EndAction(self)

        case AwakenedAction(self, Hastur, r, cost) =>
            self.satisfy(AwakenHastur, "Awaken Hastur")

            EndAction(self)

        // PROVIDE 3 DOOM
        case Provide3DoomMainAction(self) =>
            Ask(self).each(self.enemies)(f => Provide3DoomAction(self, f)).cancel

        case Provide3DoomAction(self, f) =>
            f.doom += 3
            self.log("supplied", f, "with", 3.doom)
            self.satisfy(Provide3Doom, "Provide 3 Doom")
            EndAction(self)

        // DESECRATE
        case DesecrateMainAction(self, r, te) =>
            self.power -= te.?(1).|(2)
            self.payTax(r)
            RollD6("Roll for " + Desecrate + " in " + r, x => DesecrateRollAction(self, r, te, x))

        case DesecrateRollAction(self, r, te, x) =>
            if (self.at(r).num >= x) {
                log(KingInYellow, "desecrated", r, "with roll [" + x.styled("power") + "]")
                if (te) {
                    self.log("gained", 1.es, "using", ThirdEye)
                    self.takeES(1)
                }
                game.board.glyphKind(r) match {
                    case GlyphAA => self.satisfy(DesecrateAA, "Desecrated /^\\ ".trim)
                    case GlyphOO => self.satisfy(DesecrateOO, "Desecrated (*)")
                    case GlyphWW => self.satisfy(DesecrateWW, "Desecrated |||")
                    case _ =>
                }
                game.desecrated :+= r
            }
            else
                log(KingInYellow, "failed", r, "desecration with roll [" + x.styled("power") + "]")

            val us = (self.pool.cultists ++ self.pool.monsters)./(_.uclass).distinct.%(_.cost <= 2)
                .%(uc => if (uc.utype == Cultist) uc.canBeRecruited(self) else uc.canBeSummoned(self))

            if (us.any)
                Ask(self).each(us)(uc => DesecratePlaceAction(self, r, uc))
            else
                EndAction(self)

        case DesecratePlaceAction(self, r, uc) =>
            self.place(uc, r)
            log(uc.styled(self), "appeared in", r)
            EndAction(self)

        // HWINTBN
        case HWINTBNMainAction(self, o, l) =>
            Ask(self).each(l)(r => HWINTBNAction(self, o, r)).cancel

        case HWINTBNAction(self, o, r) =>
            self.power -= 1
            self.payTax(r)
            self.at(o, Hastur).first.region = r
            self.oncePerRound :+= HWINTBN

            log(Hastur, "heard his name in", r)
            // Catnapping: HWINTBN moved Hastur off the Moon for 1 Power → credit BB
            // (logged AFTER the move so the credit follows the movement in the log).
            game.creditCatnappingOffMoon(self, o, 1, HWINTBN)

            // Chronophage: HWINTBN moved Hastur (own unit) → offer free Hound teleport (A8).
            CronophageAfterMoveAction(self, AfterAction(self))

        // SCREAMING DEAD
        case ScreamingDeadMainAction(self, o, l) =>
            Ask(self).each(l)(r => ScreamingDeadAction(self, o, r)).cancel

        case ScreamingDeadAction(self, o, r) =>
            self.power -= 1
            self.payTax(r)
            Force(ScreamingDeadFollowAction(self, o, r, KingInYellow))

        case ScreamingDeadFollowAction(self, o, r, uc) =>
            val u = self.at(o).one(uc)
            u.region = r
            if (uc == KingInYellow) {
                log(KingInYellow, "screamed from", o, "to", r)
                // Catnapping: Screaming Dead spent 1 Power to move the group off `o`.
                // Credit BB once (on the KIY leg), logged AFTER the move.
                game.creditCatnappingOffMoon(self, o, 1, ScreamingDead)
            }
            else
                log(u, "followed along")
            Ask(self).each(self.at(o, Undead)./(_.uclass))(uc => ScreamingDeadFollowAction(self, o, r, uc)).add(ScreamingDeadDoneAction(self))

        case ScreamingDeadDoneAction(self) =>
            self.oncePerRound :+= ScreamingDead

            // Chronophage: Screaming Dead moved own units (KIY + Undead) → offer teleport (A7).
            CronophageAfterMoveAction(self, AfterAction(self))

        // SHRIEK
        case ShriekMainAction(self, l) =>
            Ask(self).each(l)(r => ShriekAction(self, r)).cancel

        case ShriekAction(self, r) =>
            val b = self.all(Byakhee)./(_.region).but(r)
            if (b.none)
                // Chronophage: if at least one Byakhee actually moved this action, offer
                // the Hound teleport before ending (A6). oncePerAction marks a paid move.
                self.oncePerAction.has(Shriek).?(CronophageAfterMoveAction(self, EndAction(self)) : Continue).|(EndAction(self))
            else
                Ask(self)
                    .each(b)(o => ShriekFromAction(self, o, r))
                    .use(x => self.oncePerAction.contains(Shriek).?(x.add(ShriekDoneAction(self))).|(x.cancel))

        case ShriekFromAction(self, o, r) =>
            val u = self.at(o).one(Byakhee)
            val paidThisByakhee = self.oncePerAction.has(Shriek).not
            if (paidThisByakhee) {
                self.power -= 1
                self.payTax(r)
                self.oncePerAction :+= Shriek
            }
            u.region = r
            log(u, "flew to", r, "from", o)
            // Catnapping: Shriek spent 1 Power to move a Byakhee off `o` — credit BB
            // (only on the paid Byakhee), logged AFTER the move.
            if (paidThisByakhee)
                game.creditCatnappingOffMoon(self, o, 1, Shriek)
            Force(ShriekAction(self, r))

        case ShriekDoneAction(self) =>
            // Chronophage: Shriek moved own Byakhee → offer free Hound teleport (A6).
            CronophageAfterMoveAction(self, EndAction(self))

        // ZINGAYA
        case ZingayaMainAction(self, l) =>
            Ask(self).some(l)(r => self.enemies.%(e => e.at(r).%(_.targetableAsCultistByEnemy).any)./(e => ZingayaAction(self, r, e))).cancel

        case ZingayaAction(self, r, f) =>
            val c = f.at(r).%(_.targetableAsCultistByEnemy).sortBy(_.onGate).first
            self.power -= 1
            self.payTax(r)
            if (game.tiFuryFilter(self, $(c)).any) {
                game.eliminate(c)
                self.place(Undead, r)
                self.log("replaced", c, "in", r, "with", Undead)
            }
            else {
                self.place(Undead, r)
                self.log("placed", Undead, "in", r)
            }
            // Round 8 Bug 76: register as a CG edge case. Zingaya technically
            // produces a positive YS delta in the target region (Undead placed),
            // so the standard snapshot-delta detector should catch it — but
            // registering it explicitly is defensive and matches the pattern for
            // "current region" spellbooks. Harmless duplicate registration: the
            // Bug 34 re-entry snapshot update prevents double-firing CG.
            if (game.factions.has(FB))
                game.fbCyclopeanGazeActionRegions :+= r
            EndAction(self)

        // ...
        case _ => UnknownContinue
    }
}
