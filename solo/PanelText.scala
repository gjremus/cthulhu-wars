package cws

import hrf.colmat._

import org.scalajs.dom

// Faction panel Spellbook Requirements, at any screen size: the full text if it fits on its line,
// else the designer's short text. Font size and row layout are the same for both (owner ruling
// 2026-12-30: do not change them); a text that is still too long is cut with "...".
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

    // Row width -> does the full text fit. Rows are redrawn often, so measure each once.
    private val known = scala.collection.mutable.Map[String, Boolean]()

    def fit(panel : dom.html.Element) {
        val fontsReady = scala.util.Try(dom.document.asInstanceOf[scalajs.js.Dynamic].fonts.status.toString == "loaded").getOrElse(true)
        val shorts = panel.querySelectorAll(".panel-brief")

        if (known.size > 3000) known.clear()

        0.until(shorts.length).foreach { i =>
            val short = shorts(i).asInstanceOf[dom.html.Element]
            val row = short.parentNode.asInstanceOf[dom.html.Element]
            val full = row.querySelector(".panel-full").asInstanceOf[dom.html.Element]
            val key = panel.clientWidth + "x" + panel.clientHeight + ":" + row.innerHTML

            // A hidden panel measures 0 and must not be remembered
            if (row.clientWidth > 0) {
                val fits = known.getOrElse(key, row.scrollWidth <= row.clientWidth + 1)
                if (fontsReady) known(key) = fits
                if (!fits) {
                    full.style.display = "none"
                    short.style.display = ""
                }
            }
        }

        // Xyrious Storm's note explains the * in the full texts; the short texts already say it
        val note = panel.querySelector(".panel-note").asInstanceOf[dom.html.Element]
        if (note != null) {
            val rows = panel.querySelectorAll(".spellbook")
            val starred = 0.until(rows.length)./(i => rows(i).asInstanceOf[dom.html.Element]).exists(_.innerText.contains("*"))
            note.style.display = starred.?("").|("none")
        }
    }
}
