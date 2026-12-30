package cws

import hrf.colmat._

import org.scalajs.dom

// Faction panel rows (Spellbook names and Spellbook Requirements), at any screen size.
//
// General rule, applied to every row of every faction:
//   1. the full text on one line, if it fits;
//   2. else the short text below, on one line;
//   3. else (upright phones) the full text on two smaller lines;
//   4. else the short text on two smaller lines;
//   5. else (long Spellbook names) the same on three smaller lines.
// A Requirement longer than about 24 characters needs a short text here: at most 22 characters,
// splitting into two lines of about 12. Requirement.text itself is the key for the popups, so leave it alone.
object PanelText {
    val brief : Map[Requirement, String] = Map(
        CathedralWW -> "Cathedral: ||| Glyph",
        CathedralOO -> "Cathedral: (*) Glyph",
        CathedralAA -> "Cathedral: /^\\ Glyph",
        CathedralNG -> "Cathedral: no Glyph",
        GiveWorstMonster -> "Give cheapest monsters",
        GiveBestMonster -> "Give costliest monsters",

        MarsOrSaturnLost -> "Lose a Mars or Saturn Cat",
        UranusLost -> "Lose a Uranus Cat",

        Gates3Power12 -> "3 Gates / 12 Power",
        Gates4Power15 -> "4 Gates / 15 Power",

        CSMeteoriteInEnemyStart -> "Meteorite in enemy start",
        CSSacrificeGlobule -> "Action: lose a Globule",
        CSEnemyControlsExcrescence -> "Enemy runs Excrescence",

        ProselytizeReq -> "Doom: 2 Sin per GOO",
        SatiateReq -> "Doom: gain per SB",
        LureReq -> "No Husks in Pool",
        EscharReq -> "No Prophets in Pool",
        PilgrimageReq -> "Any Ritual performed",
        DarkBargainReq -> "Awaken Y'Golonac",

        WhiteRiderReq -> "Dragon Glyph Gate",
        RedRiderReq -> "Thorn Glyph Gate",
        BlackRiderReq -> "Chevron Glyph Gate",
        PaleRiderReq -> "Any Ritual performed",
        MartyrsCryReq -> "Action: give Power away",
        CosmicChaosReq -> "Action: give Doom away",

        TRBWhiteRiderReq -> "Gate at (*) Glyph",
        TRBRedRiderReq -> "Gate at ||| Glyph",
        TRBBlackRiderReq -> "Gate at /^\\ Glyph",
        TRBPaleRiderReq -> "Any Ritual performed",
        TRBMartyrsAltarReq -> "Action: give Power away",
        TRBCosmicChaosReq -> "Action: give Doom away",

        AbandonedGateGP -> "Abandoned Gate, Gather",
        PowerDoomOffer -> "Doom Phase giveaway",

        FBMostDoomOrMoreGates -> "Most Doom or Gates > 1stP",

        ChangelingAdherentsReq -> "3+ Kills in a Battle",
        NecromanticSporesReq -> "Action: lose Thrall + die",
        ShapestealingReq -> "3 Units in enemy Start",
        AnimatedRushReq -> "Action: lose Thrall + die",

        CrumblingYawpReq -> ("Roll " + FMValues.CrumblingYawpReq_dice + "+ dice in Combat"),
        HymnOfSufferingReq -> ("Units have " + FMValues.HymnOfSufferingReq_combat + "+ Combat"),
        TerrifyingShriekReq -> ("Walls at " + FMValues.TerrifyingShriekReq_glyphs + " Glyph types"),
        TendonFlayingReq -> ("Action: Pay " + FMValues.TendonFlayingReq_power + " less Walls"),
        BlueprintsInBloodReq -> ("" + FMValues.BlueprintsInBloodReq_walls + " Screaming Walls"),
        MannedBattlementsReq -> ("" + FMValues.MannedBattlementsReq_walls + " Screaming Walls"),

        NoFledglingsInPoolReq -> "No Fledglings in Pool",
        YcgnaAttackerInBattleReq -> "Ycgn'àgnnisssz attacks",

        Pay3SomeoneGains3 -> "Pay 3, one gains 3 Power",
        Pay3EverybodyGains1 -> "Pay 3, all gain 1 Power",
        Pay3EverybodyLoses1 -> "Pay 3, all lose 1 Power",

        NitokrisReq -> "Nitokris is killed",

        OverlayMantleReq -> "2 adjacent Gates: Mantle",
        TenTentaclesReq -> "10 Tentacles in play",
        RemoveGatePlaceChthonianReq -> "Swap Gate for Chthonian",
        GatesAtGOOsReq -> "Pay 8, Gates at all GOOs",
        ShuddeMellInThreeGlyphsReq -> "Shudde M'ell at 3 Glyphs",

        TIPayPowerDoom -> "Pay 4 Power, 1 Doom",
        TICapturedTwoFactions -> "Captives from 2 factions",

        AnotherFactionAllSpellbooks -> "Enemy has 6 Spellbooks",

        PetrichorBattlesAloneReq -> "Petrichor battles alone",
        FourGlyphFootprintReq -> "Units at 4 Glyph Areas",
        SeaGatesReq -> "3 Gates at Sea*",
        LandGatesReq -> "3 Gates on Land*",
        MonsterMassReq -> "10 Cost of Monsters",

        DesecrateAA -> "Desecrate /^\\ Glyph",
        DesecrateOO -> "Desecrate (*) Glyph",
        DesecrateWW -> "Desecrate ||| Glyph",

        GooMeetsGoo -> "GOO with enemy GOO",
        TSRitualOrEnemyGate -> "Ritual or enemy Gate",
        SpreadSocial -> "Share Areas with all",
        FBSecondAwakening -> "Ghatanothoa 2nd time",
        FBThirdAwakening -> "Ghatanothoa 3rd time",
        Pay2ForBB -> "Action: Pay 2 Power",
        TTGOOKilledInBattle -> "Any GOO Killed",
        TISecondDoomPhase -> "2nd Doom Phase ends",
        TICreateShadow2 -> "2nd Lord's Shadow",
        BottomlessPitReq -> "Bottomless Pit used",
        AwakenYcgnaReq -> "Awaken Ycgn'à",
        HungerReq2 -> ("Hunger Track at " + SWValues.HungerReq2_threshold),
        HungerReq4 -> ("Hunger Track at " + SWValues.HungerReq4_threshold),
        Control2LandGatesReq -> ("" + PRMValues.Control2LandGatesReq_gates + " Gates on Land"),
        Pay2DoomFlipSpellbookReq -> ("Pay " + PRMValues.Pay2DoomFlipSpellbookReq_doom + " Doom, flip a SB"),
        EnemyHas3SpellbooksReq -> ("Enemy has " + PRMValues.EnemyHas3SpellbooksReq_spellbooks + " Spellbooks"),
    )

    // Requirement text as shown in the panel. `shown` can differ from r.text in some variants.
    def requirement(r : Requirement, shown : String) : String =
        "<span class='panel-full'>" + shown + "</span>" + brief.get(r).filter(_ => shown == r.text)./(s => "<span class='panel-brief' style='display:none'>" + s + "</span>").|("")

    // Row and panel size -> which of the five steps fits. Rows are redrawn often, so measure each once.
    private val known = scala.collection.mutable.Map[String, Int]()

    private def show(row : dom.html.Element, step : Int) {
        val full = row.querySelector(".panel-full").asInstanceOf[dom.html.Element]
        val short = row.querySelector(".panel-brief").asInstanceOf[dom.html.Element]
        val useShort = short != null && (step == 2 || step >= 4)
        if (short != null) {
            full.style.display = useShort.?("none").|("")
            short.style.display = useShort.?("").|("none")
        }
        if (step > 2) row.classList.add("panel-small") else row.classList.remove("panel-small")
        if (step == 5) row.classList.add("panel-three") else row.classList.remove("panel-three")
    }

    private def fits(row : dom.html.Element) = row.scrollWidth <= row.clientWidth + 1 && row.scrollHeight <= row.clientHeight + 1

    def fit(panel : dom.html.Element) {
        val fontsReady = scala.util.Try(dom.document.asInstanceOf[scalajs.js.Dynamic].fonts.status.toString == "loaded").getOrElse(true)
        val size = panel.clientWidth + "x" + panel.clientHeight + ":"
        val rows = panel.querySelectorAll(".spellbook, .panel-note")

        if (known.size > 3000) known.clear()

        0.until(rows.length).foreach { i =>
            val row = rows(i).asInstanceOf[dom.html.Element]
            val key = size + row.innerHTML

            known.get(key) match {
                case Some(step) => if (step != 1) show(row, step)
                case None =>
                    // A hidden panel measures 0 and must not be remembered
                    if (row.clientWidth > 0) {
                        val step = 1.to(4).find { n => show(row, n); fits(row) }.getOrElse(5)
                        show(row, step)
                        if (fontsReady) known(key) = step
                    }
            }
        }
    }
}
