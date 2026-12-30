package cws

import hrf.colmat._

import org.scalajs.dom

// Faction panel rows (Spellbook names and Spellbook Requirements), at any screen size.
//
// General rule, applied to every row of every faction:
//   1. the full text on one line, if it fits;
//   2. else the short text on one line;
//   3. else (upright phones) two smaller lines, short text if there is one;
//   4. else the same on up to four smaller lines.
//
// The short texts are the designers' own: "Shortened Card Text" in the faction designer
// (design.sbr.rows[n].shortText). Copy them exactly and never write one here. A faction whose
// design has none shows its full text. Requirement.text is the key for the popups: leave it alone.
object PanelText {
    val brief : Map[Requirement, String] = Map(
        // Faceless Blight, design tg3w6z5wmg v17
        ChangelingAdherentsReq -> "3+ Kills in Any Battle",
        NecromanticSporesReq -> "Eliminate Thrall + Discard Die",
        ShapestealingReq -> "3 Units in Enemy Start Area",
        AnimatedRushReq -> "Eliminate Thrall + Discard Die",
        SuccorReq -> "Byagoona is Slain",
        OverlordOfDeathReq -> "Awaken Byagoona",

        // Xyrious Storm, design vywut5pm5zos v19
        PetrichorBattlesAloneReq -> "Petrichor Battles Alone",
        FourGlyphFootprintReq -> "Units in 4 Faction Glyph Areas",
        SeaGatesReq -> "3 Sea/Glyph Gates",
        LandGatesReq -> "3 Land/Glyph Gates",
        MonsterMassReq -> "10 Monster Cost",
        AwakenPetrichorReq -> "Awaken Petrichor",

        // Fleshmason, design dcylxgn1wkqs v16
        CrumblingYawpReq -> "Roll 9 in Battle",
        HymnOfSufferingReq -> "Have 12 Combat",
        TerrifyingShriekReq -> "Wall in 2 Glyph Type Areas",
        TendonFlayingReq -> "Pay Power = Walls in Pool",
        BlueprintsInBloodReq -> "3 Walls in Play",
        MannedBattlementsReq -> "6 Walls in Play",

        // Permeation, design icyvsw2jgh v23
        Control2LandGatesReq -> "2 Land Gates",
        Pay2DoomFlipSpellbookReq -> "Pay 2 Doom + Flip",
        NoFledglingsInPoolReq -> "No Pool Fledglings",
        EnemyHas3SpellbooksReq -> "3 Spellbook Enemy",
        YcgnaAttackerInBattleReq -> "Ycgnàgnnisssz Attacks",
        AwakenYcgnaReq -> "Awaken Ycgnàgnnisssz",

        // Tribulation, design 46lllknws5qi v32
        WhiteRiderReq -> "Control a Gate in (*) Area",
        RedRiderReq -> "Control a Gate in ||| Area",
        BlackRiderReq -> "Control a Gate in /^\\ Area",
        PaleRiderReq -> "A player performs a Ritual",
        MartyrsCryReq -> "Distribute Power to enemy",
        CosmicChaosReq -> "Distribute Doom to enemy",

        // Tribulation v16, design lklqd2fbdudf v11
        TRBWhiteRiderReq -> "Control a Gate in (*) Area + Pestilence",
        TRBRedRiderReq -> "Control a Gate in ||| Area + War",
        TRBBlackRiderReq -> "Control a Gate in /^\\ Area + Famine",
        TRBPaleRiderReq -> "A player performs a Ritual + Death",
        TRBMartyrsAltarReq -> "Distribute Power to enemy",
        TRBCosmicChaosReq -> "Distribute Doom to enemy",
    )

    // Requirement text as shown in the panel. `shown` can differ from r.text in some variants.
    def requirement(r : Requirement, shown : String) : String =
        "<span class='panel-full'>" + shown + "</span>" + brief.get(r).filter(_ => shown == r.text)./(s => "<span class='panel-brief' style='display:none'>" + s + "</span>").|("")

    // Row and panel size -> which of the four steps fits. Rows are redrawn often, so measure each once.
    private val known = scala.collection.mutable.Map[String, Int]()

    private def show(row : dom.html.Element, step : Int) {
        val full = row.querySelector(".panel-full").asInstanceOf[dom.html.Element]
        val short = row.querySelector(".panel-brief").asInstanceOf[dom.html.Element]
        val useShort = short != null && (step >= 2)
        if (short != null) {
            full.style.display = useShort.?("none").|("")
            short.style.display = useShort.?("").|("none")
        }
        if (step > 2) row.classList.add("panel-small") else row.classList.remove("panel-small")
        if (step == 4) row.classList.add("panel-four") else row.classList.remove("panel-four")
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
                        val step = 1.to(3).find { n => show(row, n); fits(row) }.getOrElse(4)
                        show(row, step)
                        if (fontsReady) known(key) = step
                    }
            }
        }

        // Xyrious Storm's note explains the * in the full texts; the short texts already say it
        val note = panel.querySelector(".panel-note").asInstanceOf[dom.html.Element]
        if (note != null) {
            val starred = 0.until(rows.length)./(i => rows(i).asInstanceOf[dom.html.Element]).exists(r => r != note && r.innerText.contains("*"))
            note.style.display = starred.?("").|("none")
        }

        // All rows must stay inside the panel: smaller text first, then at most two lines a row
        if (rows.length > 0 && panel.clientHeight > 0) {
            val text = panel.firstElementChild.asInstanceOf[dom.html.Element]
            val last = rows(rows.length - 1).asInstanceOf[dom.html.Element]
            def set(level : Int) {
                if (level >= 1) text.classList.add("panel-tight") else text.classList.remove("panel-tight")
                if (level >= 2) text.classList.add("panel-tighter") else text.classList.remove("panel-tighter")
            }
            def inside = {
                val end = if (last.clientHeight > 0) last else rows(rows.length - 2).asInstanceOf[dom.html.Element]
                end.getBoundingClientRect().bottom <= panel.getBoundingClientRect().bottom
            }
            val key = "panel:" + size + 0.until(rows.length)./(i => rows(i).asInstanceOf[dom.html.Element].innerHTML).mkString("|")

            known.get(key) match {
                case Some(level) => if (level != 0) set(level)
                case None =>
                    val level = 0.to(1).find { n => set(n); inside }.getOrElse(2)
                    set(level)
                    if (fontsReady) known(key) = level
            }
        }
    }
}
