package cws

import hrf.colmat._
import hrf.reflect._

import fastparse._, NoWhitespace._

import scalajs.reflect._


class Serialize(val game : Game) {
    import Serialize._

    def write(o : Any) : String = o match {
        // null only comes from legacy saved moves whose field was the bare "UnitFigure" token
        // (parsed back to null below); write the same token so they round-trip unchanged.
        case null => "UnitFigure"
        case b : Boolean => b.toString
        case n : Int => n.toString
        case s : String if s.contains("\"") => "\"\"\"" + s + "\"\"\""
        case s : String => "\"" + s + "\""
        case r : Region => r.id
        case f : Faction => f.short
        case sb : Spellbook => className(sb)
        case uc : UnitClass => className(uc)
        case ur : UnitRef => write(ur.faction) + "/" + write(ur.uclass) + "/" + write(ur.index)
        case br : BattleRoll => className(br)
        case bf : BattlePhase => className(bf)
        case o : Offer => write(o.f) + "->" + write(o.n)
        case o : AzathothOffer => "AzathothOffer(" + o.productIterator.$./(write).mkString(", ") + ")"
        case a : Action => className(a) + (if (a.productIterator.$.isEmpty) "()" else "(" + a.productIterator.$./(write).mkString(", ") + ")")
        case es : ElderSign => "$" + es.value

        case Some(x) => "Some(" + write(x) + ")"
        case None => "None"

        case ss : List[_] => ss./(write).mkString("[", ", ", "]")

        case (a, b) => "Pair(" + write(a) + ", " + write(b) + ")"
        case (a, b, c) => "Triple(" + write(a) + ", " + write(b) + ", " + write(c) + ")"
        case (a, b, c, d) => "Quad(" + write(a) + ", " + write(b) + ", " + write(c) + ", " + write(d) + ")"
        case (a, b, c, d, e) => "Quint(" + write(a) + ", " + write(b) + ", " + write(c) + ", " + write(d) + ", " + write(e) + ")"

        // Firstborn (FB) helper case classes (used as fields in FB actions and state).
        // Follow the AzathothOffer pattern: function-call form with productIterator.
        // Parser reconstructs via the reflection-based EApply catch-all.
        case x : FBEyeOpensTarget => "FBEyeOpensTarget(" + x.productIterator.$./(write).mkString(", ") + ")"
        case x : FBCyclopeanGazeSource => "FBCyclopeanGazeSource(" + x.productIterator.$./(write).mkString(", ") + ")"
        case x : FBCyclopeanGazePainAssignment => "FBCyclopeanGazePainAssignment(" + x.productIterator.$./(write).mkString(", ") + ")"
        case x : FBWritheKillEntry => "FBWritheKillEntry(" + x.productIterator.$./(write).mkString(", ") + ")"
        case x : FBWrithePainEntry => "FBWrithePainEntry(" + x.productIterator.$./(write).mkString(", ") + ")"

        // Tcho-Tcho (TT) Sycophancy: the RoA-resume descriptor is carried as a field
        // inside the recorded Sycophancy choice actions (give/lose Doom). Write it in
        // call form (name + params) so the parser can rebuild it. Without this the
        // catch-all below writes only the bare class name, dropping r/esBonus/es, and
        // the reader throws "Unknown symbol: Syc...Resume". One case on the trait covers
        // all three RoA paths: normal ritual, Requires Attention, and Hecatomb.
        case x : SycophancyResume => className(x) + "(" + x.productIterator.$./(write).mkString(", ") + ")"

        case m : Map[_, _] => "Map(" + m.toList./({ case (k, v) => "Pair(" + write(k) + ", " + write(v) + ")" }).mkString(", ") + ")"

        case x => x.getClass.getSimpleName.stripSuffix("$")
    }

    trait Expr
    case class ESymbol(value : String) extends Expr
    case class EInt(value : Int) extends Expr
    case class EDouble(value : Double) extends Expr
    case class EBool(value : Boolean) extends Expr
    case class EString(value : String) extends Expr
    case object ENone extends Expr
    case class ESome(value : Expr) extends Expr
    case class EList(values : $[Expr]) extends Expr
    case class EApply(f : String, params : $[Expr]) extends Expr

    case class EElderSign(value : Int) extends Expr
    case class EOffer(a : String, b : Int) extends Expr
    case class EUnitRef(a : String, b : String, c : Int) extends Expr

    def space[* : P] = P{ CharsWhileIn(" \r\n", 0) }

    // Region names can have hyphens (Naach-Tith) and apostrophes (Sn'gac).
    // Hyphen must not be followed by > so it doesn't gobble the offer arrow ->.
    def symbol[* : P] = P{ (CharIn("A-Z") ~ (CharsWhileIn("A-Za-z0-9'") | ("-" ~ !">")).rep).! }.map(ESymbol)

    def number[* : P] = P{ ("-".? ~ CharsWhileIn("0-9")).! }.map(_.toInt).map(EInt)

    def fractional[* : P] = P{ ("-".? ~ CharsWhileIn("0-9") ~ "." ~ CharsWhileIn("0-9")).! }.map(_.toDouble).map(EDouble)

    def stringQQQ[* : P] = P{ (("\"\"\"" ~/ ((AnyChar ~ !("\"\"\"")).rep ~ AnyChar).! ~ "\"\"\"")) }.map(EString)

    def string[* : P] = P{ "\"" ~/ CharsWhile(c => c != '\"' && c != '\\', 0).! ~ "\"" }.map(EString)

    def pfalse[* : P] = P{ "false" }.map(_ => EBool(false))

    def ptrue[* : P] = P{ "true" }.map(_ => EBool(true))

    def list[* : P] = P{ "[" ~/ params ~ "]" }.map(EList)

    def some[* : P] = P{ "Some" ~ space ~ "(" ~/ expr ~ ")" }.map(o => ESome(o))

    def none[* : P] = P{ "None" }.map(o => ENone)

    def base[* : P] : P[Expr] = P{ some | none | action | symbol | fractional | number | pfalse | ptrue | list | stringQQQ | string }

    def main[* : P] : P[Expr] = P{ action | symbol }

    def action[* : P] = P{ space ~ symbol ~ space ~ "(" ~/ space ~ params ~ space ~ ")" ~ space }.map(o => EApply(o._1.value, o._2))

    def params[* : P] = P{ expr.rep(sep = ","./) }.map(_.$)


    def unitref[* : P] = P( symbol ~ "/" ~ symbol ~ "/" ~ number ).map(o => EUnitRef(o._1.value, o._2.value, o._3.value))

    def es[* : P] = P( "$" ~ ("0" | "1" | "2" | "3").! ).map(_.toInt).map(EElderSign)

    def offer[* : P] = P( symbol ~ "->" ~ number ).map(o => EOffer(o._1.value, o._2.value))

    def expr[* : P] : P[Expr] = P{ space ~ ( unitref | es | offer | base ) ~ space }


    def parseAction(ss : String) : Action = {
        // Legacy log migration: agony tally used to serialize as a Map literal
        // {F->n, F->n}; it now serializes as an offer list [F->n, F->n] so the
        // grammar doesn't have to support both `offer = symbol -> number` and
        // `pair = expr -> expr` (which were ambiguous). Rewrite legacy logs in
        // place before parsing. Only Custodian/Librarian agony fields ever
        // emitted braces, so this is the only place braces appear in old logs.
        val migrated = ss
            .replaceAll("""\{\}""", "[]")
            .replaceAll("""\{([A-Z][^{}]*)\}""", "[$1]")

        val s = migrated.replace("&gt;", ">")

        if (s.startsWith("// "))
            CommentAction(s.drop("// ".length))
        else {
            val sss =
                if (s.startsWith("AwakenAction(") && s.split(",").length == 3)
                    s.replace(")", ", -1)")
                else
                if (s.startsWith("MainDoneFertilityAction("))
                    s.replace("MainDoneFertilityAction(", "EndAction(")
                else
                    s

            parse(sss, main(_)) match {
                case Parsed.Success(a, _) => parseExpr(a).asInstanceOf[Action]
                case Parsed.Failure(label, index, extra) =>
                    println(s"[Serialize] Parse failure: $label at $index: $extra")
                    CommentAction(s"Parse error: $label at $index")
            }
        }
    }

    def parseExpr(e : Expr) : Any = e match {
        case ESymbol("UnspeakableOathThreatOfAttack") => UnspeakableOathThreatOfAttackOnHighPriest
        case ESymbol("UnspeakableOathOfAttackOnGOO") => UnspeakableOathThreatOfAttackOnGOO
        case ESymbol("UnspeakableOathOfAttackOnGate") => UnspeakableOathThreatOfAttackOnGate
        case ESymbol("Tuple2") => null
        case ESymbol("UnitFigure") => null
        case ESymbol("EmptyMap") => Map.empty
        // [LEGACY REPLAY] Pre-serialization-fix games wrote zero-parameter actions
        // without parens (e.g. "TIBloodOfferingMainAction" instead of "TIBloodOfferingMainAction()").
        // The parser treats bare symbols as object lookups, not constructor calls, so they
        // throw "Unknown symbol". Map the known zero-param actions to their constructors.
        case ESymbol("TIBloodOfferingMainAction") => TIBloodOfferingMainAction()
        // [LEGACY REPLAY] XSS v18 renamed the "Whirlwind" spellbook to KatabaticWinds.
        // Games recorded before that rename still serialize the old case object by name,
        // so replaying them dies with "Unknown symbol: Whirlwind". Map the old name onto
        // the renamed object so those games load; the v18 ability is not the old
        // Post-Battle retreat expansion, so an old game's Whirlwind has no replay effect,
        // but it no longer crashes the whole replay.
        case ESymbol("Whirlwind") => KatabaticWinds
        // [LEGACY REPLAY] r_x2d3rp7l added an `opponent` field to
        // DistantThunderclapPainTargetAction (6 -> 7 params). XSS games recorded before
        // that fix wrote the 6-param shape; the legacy handler only reads self/target,
        // so supply the actor as a placeholder opponent to load the log.
        case EApply("DistantThunderclapPainTargetAction", ps) if ps.num == 6 =>
            DistantThunderclapPainTargetAction(
                parseExpr(ps(0)).asInstanceOf[Faction],
                parseExpr(ps(1)).asInstanceOf[UnitRef],
                parseExpr(ps(2)).asInstanceOf[Int],
                parseExpr(ps(3)).asInstanceOf[$[UnitRef]],
                parseExpr(ps(4)).asInstanceOf[Region],
                parseExpr(ps(0)).asInstanceOf[Faction],
                parseExpr(ps(5)).asInstanceOf[Boolean])
        case ESymbol(s) =>
            parseFaction(s).map(_.asInstanceOf[Any])
                .orElse(parseRegion(s).map(_.asInstanceOf[Any]))
                .orElse(parseLoyaltyCard(s))
                .orElse(parseSymbol(s))
                .orElse(parseRequirement(s))
                .getOrElse(throw new IllegalArgumentException(s"Unknown symbol: $s"))

        case EInt(n) => n
        case EElderSign(v) => ElderSign(v)
        case EBool(b) => b
        case EString(s) => s
        case EOffer(a, b) => Offer(parseFaction(a).get, b)
        case EUnitRef(a, b, c) => UnitRef(parseFaction(a).get, parseSymbol(b).get.asInstanceOf[UnitClass], c)
        case ESome(e) => Some(parseExpr(e))
        case ENone => None
        case EList(l) => l.map(parseExpr)
        case EApply("Pair", ps) => (parseExpr(ps(0)), parseExpr(ps(1)))
        case EApply("Triple", ps) => (parseExpr(ps(0)), parseExpr(ps(1)), parseExpr(ps(2)))
        case EApply("Quad", ps) => (parseExpr(ps(0)), parseExpr(ps(1)), parseExpr(ps(2)), parseExpr(ps(3)))
        case EApply("Quint", ps) => (parseExpr(ps(0)), parseExpr(ps(1)), parseExpr(ps(2)), parseExpr(ps(3)), parseExpr(ps(4)))
        case EApply("Map", ps) => ps.map({ case EApply("Pair", kv) => (parseExpr(kv(0)), parseExpr(kv(1))) case e => parseExpr(e).asInstanceOf[(Any, Any)] }).toMap
        case EApply("AzathothOffer", ps) => AzathothOffer(parseExpr(ps(0)).asInstanceOf[Faction], parseExpr(ps(1)).asInstanceOf[Int], parseExpr(ps(2)).asInstanceOf[Int])
        // Firstborn (FB) helper case classes — explicit parser cases mirror the
        // writer cases in Serialize.write. Same pattern as AzathothOffer above.
        case EApply("FBEyeOpensTarget", ps) => FBEyeOpensTarget(parseExpr(ps(0)).asInstanceOf[Region], parseExpr(ps(1)).asInstanceOf[Faction], parseExpr(ps(2)).asInstanceOf[UnitRef])
        case EApply("FBCyclopeanGazeSource", ps) => FBCyclopeanGazeSource(parseExpr(ps(0)).asInstanceOf[Region], parseExpr(ps(1)).asInstanceOf[UnitClass])
        case EApply("FBCyclopeanGazePainAssignment", ps) => FBCyclopeanGazePainAssignment(parseExpr(ps(0)).asInstanceOf[FBCyclopeanGazeSource], parseExpr(ps(1)).asInstanceOf[UnitRef])
        // [LEGACY REPLAY] Cyclopean Gaze batching fix widened several of these actions'
        // arity (added usedSources/appliedPending accumulator fields) and repurposed
        // FBCyclopeanGazeDestinationAction/KillChoiceAction's list field from a list of
        // not-yet-decided sources to a list of already-decided pain assignments. Old
        // games have the pre-fix shapes baked into their permanent action history, so
        // route those exact old shapes to the frozen Legacy classes (see FactionFB.scala)
        // instead of the current ones. FBCyclopeanGazeAssignPainAction was removed
        // outright by the fix — any sighting of it is always the old 6-param shape.
        // Destination/KillChoice keep the SAME arity in both shapes, so disambiguate by
        // peeking at whether their list argument holds Source or PainAssignment elements.
        case EApply("FBCyclopeanGazePhaseAction", ps) if ps.num == 4 =>
            FBCyclopeanGazePhaseActionLegacy4(parseExpr(ps(0)).asInstanceOf[Faction], parseExpr(ps(1)).asInstanceOf[Faction], parseExpr(ps(2)).asInstanceOf[$[FBCyclopeanGazeSource]], parseExpr(ps(3)).asInstanceOf[Boolean])
        case EApply("FBCyclopeanGazeUseAction", ps) if ps.num == 6 =>
            FBCyclopeanGazeUseActionLegacy6(parseExpr(ps(0)).asInstanceOf[Faction], parseExpr(ps(1)).asInstanceOf[Faction], parseExpr(ps(2)).asInstanceOf[Region], parseExpr(ps(3)).asInstanceOf[UnitClass], parseExpr(ps(4)).asInstanceOf[$[FBCyclopeanGazeSource]], parseExpr(ps(5)).asInstanceOf[Boolean])
        case EApply("FBCyclopeanGazeSkipAction", ps) if ps.num == 6 =>
            FBCyclopeanGazeSkipActionLegacy6(parseExpr(ps(0)).asInstanceOf[Faction], parseExpr(ps(1)).asInstanceOf[Faction], parseExpr(ps(2)).asInstanceOf[Region], parseExpr(ps(3)).asInstanceOf[UnitClass], parseExpr(ps(4)).asInstanceOf[$[FBCyclopeanGazeSource]], parseExpr(ps(5)).asInstanceOf[Boolean])
        case EApply("FBCyclopeanGazeAssignPainAction", ps) =>
            FBCyclopeanGazeAssignPainActionLegacy6(parseExpr(ps(0)).asInstanceOf[Faction], parseExpr(ps(1)).asInstanceOf[Faction], parseExpr(ps(2)).asInstanceOf[Region], parseExpr(ps(3)).asInstanceOf[UnitClass], parseExpr(ps(4)).asInstanceOf[$[FBCyclopeanGazeSource]], parseExpr(ps(5)).asInstanceOf[Boolean])
        case EApply("FBCyclopeanGazePainUnitAction", ps) if ps.num == 7 =>
            FBCyclopeanGazePainUnitActionLegacy7(parseExpr(ps(0)).asInstanceOf[Faction], parseExpr(ps(1)).asInstanceOf[Faction], parseExpr(ps(2)).asInstanceOf[UnitRef], parseExpr(ps(3)).asInstanceOf[Region], parseExpr(ps(4)).asInstanceOf[UnitClass], parseExpr(ps(5)).asInstanceOf[$[FBCyclopeanGazeSource]], parseExpr(ps(6)).asInstanceOf[Boolean])
        case EApply("FBCyclopeanGazeDestinationAction", ps) if ps.num == 7 && (ps(4) match { case EList(e) => e.headOption.exists { case EApply("FBCyclopeanGazeSource", _) => true; case _ => false }; case _ => false }) =>
            FBCyclopeanGazeDestinationActionLegacy7(parseExpr(ps(0)).asInstanceOf[Faction], parseExpr(ps(1)).asInstanceOf[UnitRef], parseExpr(ps(2)).asInstanceOf[Region], parseExpr(ps(3)).asInstanceOf[UnitClass], parseExpr(ps(4)).asInstanceOf[$[FBCyclopeanGazeSource]], parseExpr(ps(5)).asInstanceOf[Faction], parseExpr(ps(6)).asInstanceOf[Boolean])
        case EApply("FBCyclopeanGazeKillChoiceAction", ps) if ps.num == 8 && (ps(5) match { case EList(e) => e.headOption.exists { case EApply("FBCyclopeanGazeSource", _) => true; case _ => false }; case _ => false }) =>
            FBCyclopeanGazeKillChoiceActionLegacy8(parseExpr(ps(0)).asInstanceOf[Faction], parseExpr(ps(1)).asInstanceOf[Faction], parseExpr(ps(2)).asInstanceOf[UnitRef], parseExpr(ps(3)).asInstanceOf[Region], parseExpr(ps(4)).asInstanceOf[UnitClass], parseExpr(ps(5)).asInstanceOf[$[FBCyclopeanGazeSource]], parseExpr(ps(6)).asInstanceOf[Faction], parseExpr(ps(7)).asInstanceOf[Boolean])
        case EApply("FBWritheKillEntry", ps) => FBWritheKillEntry(parseExpr(ps(0)).asInstanceOf[UnitRef], parseExpr(ps(1)).asInstanceOf[Region], parseExpr(ps(2)).asInstanceOf[UnitClass], parseExpr(ps(3)).asInstanceOf[|[UnitRef]])
        case EApply("FBWrithePainEntry", ps) => FBWrithePainEntry(parseExpr(ps(0)).asInstanceOf[UnitRef], parseExpr(ps(1)).asInstanceOf[Region], parseExpr(ps(2)).asInstanceOf[Region])
        // [LEGACY REPLAY] The abandoned MNU v2.0.1 engine (commit a779f68) logged a 5-param
        // TSPlaceTomeUnitAction(self=TS, uc, r, tomeNum, flipper) where the 5th param is the faction
        // that used the Cursed Tome and whose turn must end. Canonical v2.5 reverted to 4-param. Map
        // the 4-param form to the current action (catch-all also handles it), and the 5-param form to
        // TSPlaceTomeUnitActionLegacy5 so the flipper's turn ends (EndAction(flipper)) — dropping the
        // 5th param would do EndAction(TS) and desync replays such as game 454.
        case EApply("TSPlaceTomeUnitAction", ps) if ps.num == 4 => TSPlaceTomeUnitAction(parseExpr(ps(0)).asInstanceOf[Faction], parseExpr(ps(1)).asInstanceOf[UnitClass], parseExpr(ps(2)).asInstanceOf[Region], parseExpr(ps(3)).asInstanceOf[Int], TS)
        case EApply("TSPlaceTomeUnitAction", ps) if ps.num == 5 => TSPlaceTomeUnitAction(parseExpr(ps(0)).asInstanceOf[Faction], parseExpr(ps(1)).asInstanceOf[UnitClass], parseExpr(ps(2)).asInstanceOf[Region], parseExpr(ps(3)).asInstanceOf[Int], parseExpr(ps(4)).asInstanceOf[Faction])
        case EApply("TsunamiMoveCultistAction", ps) => ForcedCultistMoveAction(parseExpr(ps(0)).asInstanceOf[Faction], parseExpr(ps(1)).asInstanceOf[UnitRef], parseExpr(ps(2)).asInstanceOf[Region], parseExpr(ps(3)).asInstanceOf[$[UnitRef]], parseExpr(ps(4)).asInstanceOf[Action])
        case EApply("TsunamiProcessAction", ps) => ForcedCultistMoveProcessAction(parseExpr(ps(0)).asInstanceOf[Faction], parseExpr(ps(1)).asInstanceOf[Region], parseExpr(ps(2)).asInstanceOf[$[(Faction, $[UnitRef])]], parseExpr(ps(3)).asInstanceOf[Boolean], parseExpr(ps(4)).asInstanceOf[Action])
        case EApply("ForcedCultistMoveAction", ps) => ForcedCultistMoveAction(parseExpr(ps(0)).asInstanceOf[Faction], parseExpr(ps(1)).asInstanceOf[UnitRef], parseExpr(ps(2)).asInstanceOf[Region], parseExpr(ps(3)).asInstanceOf[$[UnitRef]], parseExpr(ps(4)).asInstanceOf[Action])
        case EApply("ForcedCultistMoveProcessAction", ps) => ForcedCultistMoveProcessAction(parseExpr(ps(0)).asInstanceOf[Faction], parseExpr(ps(1)).asInstanceOf[Region], parseExpr(ps(2)).asInstanceOf[$[(Faction, $[UnitRef])]], parseExpr(ps(3)).asInstanceOf[Boolean], parseExpr(ps(4)).asInstanceOf[Action])
        case EApply("ForcedCultistMoveOrderAction", ps) => ForcedCultistMoveOrderAction(parseExpr(ps(0)).asInstanceOf[Faction], parseExpr(ps(1)).asInstanceOf[Faction], parseExpr(ps(2)).asInstanceOf[Region], parseExpr(ps(3)).asInstanceOf[$[(Faction, $[UnitRef])]], parseExpr(ps(4)).asInstanceOf[Boolean], parseExpr(ps(5)).asInstanceOf[Action])
        // [LEGACY REPLAY] Pre-632df8c FBE Animated Rush actions had fewer params (no cancel/refund fields).
        case EApply("AnimatedRushMoveAction", ps) if ps.num == 5 =>
            val dest = parseExpr(ps(2)).asInstanceOf[Region]
            AnimatedRushMoveAction(parseExpr(ps(0)).asInstanceOf[Faction], parseExpr(ps(1)).asInstanceOf[UnitRef], dest, parseExpr(ps(3)).asInstanceOf[Int], parseExpr(ps(4)).asInstanceOf[$[UnitRef]], $, $, dest, dest)
        case EApply("AnimatedRushUnitPickAction", ps) if ps.num == 3 =>
            AnimatedRushUnitPickAction(parseExpr(ps(0)).asInstanceOf[Faction], parseExpr(ps(1)).asInstanceOf[Int], parseExpr(ps(2)).asInstanceOf[$[UnitRef]], $, $, game.board.regions.head, game.board.regions.head)
        case EApply("AnimatedRushDestPickAction", ps) if ps.num == 4 =>
            AnimatedRushDestPickAction(parseExpr(ps(0)).asInstanceOf[Faction], parseExpr(ps(1)).asInstanceOf[UnitRef], parseExpr(ps(2)).asInstanceOf[Int], parseExpr(ps(3)).asInstanceOf[$[UnitRef]], $, $, game.board.regions.head, game.board.regions.head)
        // [LEGACY REPLAY] Pre-632df8c "Done early" — single param (self).
        case EApply("AnimatedRushDoneEarlyAction", ps) =>
            AnimatedRushDoneEarlyAction(parseExpr(ps(0)).asInstanceOf[Faction])
        // [LEGACY REPLAY] Pre-6d1ee19 "Done" — old move-all-at-once (self, source, dest, k, picked).
        case EApply("AnimatedRushDoneAction", ps) =>
            AnimatedRushDoneAction(parseExpr(ps(0)).asInstanceOf[Faction], parseExpr(ps(1)).asInstanceOf[Region], parseExpr(ps(2)).asInstanceOf[Region], parseExpr(ps(3)).asInstanceOf[Int], parseExpr(ps(4)).asInstanceOf[$[UnitRef]])
        case EApply("FBWritheRollResultAction", ps) if ps.num == 3 => FBWritheRollResultAction(parseExpr(ps(0)).asInstanceOf[Faction], parseExpr(ps(1)).asInstanceOf[Int], parseExpr(ps(2)).asInstanceOf[$[BattleRoll]])
        case EApply("FBWritheRollResultAction", ps) if ps.num == 4 => FBWritheRollResultAction(parseExpr(ps(0)).asInstanceOf[Faction], parseExpr(ps(1)).asInstanceOf[Int], parseExpr(ps(2)).asInstanceOf[$[BattleRoll]], parseExpr(ps(3)).asInstanceOf[Boolean])
        // [LEGACY REPLAY] Pre-#81 games recorded a 3-param CronophageTeleportAction(self, houndRef,
        // dest) whose handler ended with MoveContinueAction(self, true). #81 made it 4-param (…, then)
        // with the handler doing Force(then). Map the old 3-param form to the new one with
        // then = MoveContinueAction(self, true), reproducing the original post-teleport behavior exactly.
        case EApply("CronophageTeleportAction", ps) if ps.num == 3 => CronophageTeleportAction(parseExpr(ps(0)).asInstanceOf[Faction], parseExpr(ps(1)).asInstanceOf[UnitRef], parseExpr(ps(2)).asInstanceOf[Region], MoveContinueAction(parseExpr(ps(0)).asInstanceOf[Faction], true))
        // [LEGACY REPLAY] Pre-2026-08-10 DC Proselytize new-flow "Done" was 5-param
        // (self, from, to, picked, then) — one cultist per chosen faction. The fix
        // added a `perFaction` 6th param (N = DC Acolytes that moved). Old recorded
        // Dones must replay their ORIGINAL single-drag semantics (their log has only
        // one DragAction per faction), so map the 5-param form to perFaction=1.
        case EApply("DCProselytizeDoneAction", ps) if ps.num == 5 =>
            DCProselytizeDoneAction(parseExpr(ps(0)).asInstanceOf[Faction], parseExpr(ps(1)).asInstanceOf[Region], parseExpr(ps(2)).asInstanceOf[Region], parseExpr(ps(3)).asInstanceOf[$[Faction]], 1, parseExpr(ps(4)).asInstanceOf[Action])
        // Tcho-Tcho (TT) Sycophancy RoA-resume descriptors — mirror the write cases above
        // so the give/lose-Doom choice actions round-trip. These are Records (not Actions),
        // so they need explicit parser cases like the FB helper records.
        case EApply("SycRequiresAttentionResume", ps) => SycRequiresAttentionResume(parseExpr(ps(0)).asInstanceOf[Region], parseExpr(ps(1)).asInstanceOf[Int])
        case EApply("SycRitualResume", ps) => SycRitualResume(parseExpr(ps(0)).asInstanceOf[Int])
        case EApply("SycHecatombResume", ps) => SycHecatombResume(parseExpr(ps(0)).asInstanceOf[Int])
        // A zero-param EApply is ambiguous: it could be a bare object reference (e.g. a Faction
        // constant like TI) or a zero-constructor-param case class (e.g. TIPayPowerDoomMainAction()).
        // Try the object lookup first; only if that fails (not a known object) fall back to
        // constructing a zero-arg case class the same way the non-empty branch below does — a
        // bare parseSymbol(f).get crashed outright on any zero-param action class with
        // "NoSuchElementException: None.get" instead of falling back.
        case EApply(f, params) if params.none => parseSymbol(f).getOrElse(parseActionConstructor(f, 0).|!("unknown class " + f).apply($()))
        case EApply(f, params) => parseActionConstructor(f, params.num).|!("unknown class " + f).apply(params.map(parseExpr))
    }

    def parseRegion(s : String) : |[Region] = (game.board.regions :+ SL.slumber :+ GC.deep :+ TB.mantle :+ BB.moon).find(_.id == s)

    // Requirement is not a Record, so reflection can't load it (Asteroid Cat "Abandoned to Lusts"
    // saves one, e.g. Spread4 -> "Unknown symbol: Spread4"). Match the written class name against
    // the requirements of the factions in this game.
    def parseRequirement(s : String) : |[Any] =
        (game.setup./~(f => f.requirements(game.providedOptions)) ++ game.setup./~(f => f.requirements($)))
            .find(r => r.getClass.getSimpleName.stripSuffix("$") == s)
}

object Serialize {
    val factions = $(GC, CC, BG, YS, SL, WW, OW, AN, TS, FB, DS, TT, BB, DC, FBE, XSS, TB, CS, TI, FM, DGT, PRM, SW, TRB) ++ $(NeutralAbhoth, LibraryFaction, TheWatcherFaction)

    val loyaltyCards = $(
        // Base neutral monsters
        GhastCard, GugCard, ShantakCard, StarVampireCard, VoonithCard, DimensionalShamblerCard,
        HighPriestCard,
        // Base IGOOs
        ByatisCard, AbhothCard, DaolothCard, NyogthaCard, TulzschaCard, GnorriCard, YgolonacCard,
        // MNU neutral monsters
        MoonbeastCard, AlbinoPenguinsCard, ElderThingCard, LengSpiderCard, SatyrCard, ServitorCard, InsectsFromShaggaiCard,
        // MNU neutral terrors
        DholeCard, GreatRaceOfYithCard, QuachilUttausCard, ShadowPharaohCard, HoundOfTindalosCard, BrownJenkinCard, ElderShoggothCard,
        // MNU IGOOs
        AzathothIGOOCard, CthughaCard, MotherHydraCard, YigCard, FatherDagonCard, GhatanotoaIGOOCard, BloatedWomanCard, AtlachNachaCard, BokrugCard, GlaakiIGOOCard,
        // Dunwich Horror — Whateley Clan + Dire Yog-Sothoth
        LaviniaWhateleyCard, WilburWhateleyCard, WizardWhateleyCard, JuniorWhateleyCard, DireYogSothothCard,
        // Something About Cats
        AsteroidCatCard, CatFromMercuryCard, CatFromVenusCard, CatFromNeptuneCard, HagargRyonisCard
    )

    def parseFaction(s : String) : |[Faction] = factions.%(_.short == s).single

    def parseGameOption(s : String) : |[GameOption] = GameOptions.all.%(_.toString == s).single

    def parseLoyaltyCard(s : String) : |[LoyaltyCard] = loyaltyCards.find(_.productPrefix == s)

    def parseSymbol(s : String) : |[Any] = lookupObject("cws." + s)

    def parseActionConstructor(s : String, n : Int) : |[$[Any] => Any] = lookupClass("cws." + s, n)
}
