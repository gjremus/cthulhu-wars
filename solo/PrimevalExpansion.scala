package cws

import hrf.colmat._
import html._

// ══════════════════════════════════════════════════════════════════════════════
// PRIMEVAL MAP — Glaciers
//
//  • End of the first Doom Phase (after all Rituals): a Glacier in each player's
//    Start Area.
//  • End of every later Doom Phase: the First Player picks 2 Areas that have the
//    Glacier glyph and no Glacier.
//  • A Gate under a Glacier stays on the map, nobody can Control it, and it counts
//    as Abandoned at Gather Power (Game.coverGate / Game.gateControlBlockers).
//  • The Invasion's Lord's Shadows are covered in the same way (owner ruling).
//
// State lives on Game (game.glaciers, game.primevalFirstGlaciersDone). Nothing here
// runs, records or logs on any other map, or with the PrimevalNoGlaciers option.
// ══════════════════════════════════════════════════════════════════════════════

case class PrimevalDoomAction(then : ForcedAction) extends ForcedAction
case class PrimevalGlacierMenuAction(self : Faction, left : Int, then : ForcedAction) extends ForcedAction with Soft
case class PrimevalGlacierAction(self : Faction, r : Region, left : Int, then : ForcedAction) extends BaseFactionAction(
    implicit g => "Place " + (if (left > 1) "the first of " + left + " Glaciers".styled("lb") else "a " + "Glacier".styled("lb")) + " in",
    implicit g => r + PrimevalExpansion.coverNote(r))

object PrimevalExpansion extends Expansion {
    // Whose Gate (or Lord's Shadow) the Glacier would cover.
    def coverNote(r : Region)(implicit game : Game) : String =
        game.factions.%(_.gates.has(r)).starting./(f => " (covers " + f + " Gate)").|(game.gates.has(r).??(" (covers an Abandoned Gate)"))

    def eligible(implicit game : Game) : $[Region] = game.board.glacierAreas.%(r => game.glaciers.has(r).not)

    // The Start Area a faction really has. None for Daemon Sultan before it first places
    // an Acolyte (game.starting then holds a placeholder), and for starts that are not an
    // Area of the board (DC before Y'Golonac awakens, TB on the Mantle).
    def startArea(f : Faction)(implicit game : Game) : |[Region] =
        if (f == DS && game.dsStartingDecided.not)
            None
        else
            game.starting.get(f).filter(r => game.board.regions.has(r))

    def placeGlacier(r : Region)(implicit game : Game) {
        game.glaciers :+= r
        game.coverGate(r)
    }

    def perform(action : Action, soft : VoidGuard)(implicit game : Game) : Continue = action @@ {
        case PrimevalDoomAction(then) =>
            if (game.primevalFirstGlaciersDone.not) {
                game.primevalFirstGlaciersDone = true

                game.factions.foreach { f =>
                    if (f == BB)
                        f.log("has a", "Glacier".styled("lb"), "on the Moon, with no effect")
                    else
                        startArea(f) match {
                            case Some(r) =>
                                if (game.glaciers.has(r).not) {
                                    f.log("Start Area", r, "is covered by a", "Glacier".styled("lb"))
                                    placeGlacier(r)
                                }
                            case None =>
                                f.log("has no Start Area, so gets no", "Glacier".styled("lb"))
                        }
                }

                Force(then)
            }
            else {
                val n = math.min(2, eligible.num)

                if (n == 0)
                    Force(then)
                else
                    Force(PrimevalGlacierMenuAction(game.first, n, then))
            }

        case PrimevalGlacierMenuAction(self, left, then) =>
            if (eligible.none)
                Force(then)
            else
                Ask(self).each(eligible)(r => PrimevalGlacierAction(self, r, left, then))

        case PrimevalGlacierAction(self, r, left, then) =>
            self.log("placed a", "Glacier".styled("lb"), "in", r)
            placeGlacier(r)

            if (left > 1 && eligible.any)
                Force(PrimevalGlacierMenuAction(self, left - 1, then))
            else
                Force(then)

        case _ => UnknownContinue
    }
}

// Bot help for every bot (BotX.askE and Bot3.askE). No effect without Glaciers.
object PrimevalBots {
    // Higher is better. Cover enemy Gates, keep our own clear. Deterministic.
    def glacierScore(self : Faction, r : Region)(implicit game : Game) : Int = {
        val enemies = game.factions.but(self)
        val own = self.at(r).num
        val foes = enemies./(_.at(r).num).sum

        if (self.gates.has(r))
            -1000
        else
        if (enemies.exists(_.gates.has(r)))
            1000 + enemies.%(_.gates.has(r))./(_.doom).sum - own
        else
        if (game.gates.has(r))
            (foes - own) * 20
        else
            (foes > 0).??(5) - own * 10
    }

    def intoIce(a : Action)(implicit game : Game) : Boolean = a.unwrap match {
        case BuildGateAction(_, r) => game.glaciated(r)
        case TIPortendAction(r) => game.glaciated(r)
        case ControlGateAction(_, r, _, _) => game.glaciated(r)
        case ChaosGateSBPlaceAction(_, r) => game.glaciated(r)
        case CreateGateWithWallAction(_, r) => game.glaciated(r)
        case AnimateMatterMoveAction(_, _, r) => game.glaciated(r)
        case CursedSlumberLoadAction(_, r) => game.glaciated(r)
        case BeyondOneAction(f, o, _, r) => game.glaciated(r) && f.gates.has(o)
        case _ => false
    }

    def adjust(actions : $[Action])(implicit game : Game) : $[Action] =
        if (game.glaciersOn.not)
            actions
        else {
            val places = actions.%(_.unwrap match {
                case _ : PrimevalGlacierAction => true
                case _ => false
            })

            if (places.any)
                $(places.maxBy(_.unwrap match {
                    case PrimevalGlacierAction(f, r, _, _) => glacierScore(f, r)
                    case _ => 0
                }))
            else {
                val kept = actions.%(a => intoIce(a).not)

                if (kept.any) kept else actions
            }
        }
}
