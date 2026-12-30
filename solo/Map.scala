package cws

import hrf.colmat._

object EarthMap3 extends Board {
    val id = "earth33"
    val name = "Earth Map (3 players)"

    val ArcticOcean = Area("Arctic Ocean", Ocean)
    val Europe = Area("Europe", GlyphWW)
    val Asia = Area("Asia", GlyphWW)
    val Africa = Area("Africa", GlyphAA)
    val NorthAtlantic = Area("North Atlantic", Ocean)
    val SouthAtlantic = Area("South Atlantic", Ocean)
    val Antarctica = Area("Antarctica", NoGlyph)
    val SouthPacific = Area("South Pacific", Ocean)
    val SouthAmerica = Area("South America", GlyphOO)
    val NorthAmerica = Area("North America", GlyphOO)
    val NorthPacific = Area("North Pacific", Ocean)
    val IndianOcean = Area("Indian Ocean", Ocean)
    val Australia = Area("Australia", GlyphAA)

    val regions = $(ArcticOcean, NorthAtlantic, SouthAtlantic, NorthPacific, IndianOcean, SouthPacific, Europe, Asia, Africa, NorthAmerica, SouthAmerica, Australia, Antarctica)
    val nonFactionRegions = $(NorthAtlantic, SouthAtlantic, NorthPacific, IndianOcean, SouthAmerica, Australia)
    val west = $(ArcticOcean, NorthPacific, NorthAmerica, NorthAtlantic, Australia, SouthPacific, SouthAmerica, SouthAtlantic, Antarctica)
    val east = $(Europe, Asia, Africa, IndianOcean)

    def connected(region : Region) = region match {
        case ArcticOcean => $(NorthAmerica, NorthAtlantic, Europe, Asia, NorthPacific)
        case NorthAtlantic => $(NorthPacific, NorthAmerica, ArcticOcean, Europe, Asia, Africa, SouthAtlantic, SouthAmerica)
        case SouthAtlantic => $(Antarctica, SouthPacific, SouthAmerica, NorthAtlantic, Africa, IndianOcean)
        case NorthPacific => $(ArcticOcean, NorthAmerica, NorthAtlantic, SouthAmerica, SouthPacific, IndianOcean, Asia)
        case IndianOcean => $(Antarctica, SouthAtlantic, Africa, Asia, NorthPacific, SouthPacific, Australia)
        case SouthPacific => $(Antarctica, SouthAtlantic, SouthAmerica, NorthPacific, IndianOcean, Australia)
        case Europe => $(ArcticOcean, NorthAtlantic, Asia)
        case Asia => $(ArcticOcean, NorthAtlantic, NorthPacific, IndianOcean, Europe, Africa)
        case Africa => $(NorthAtlantic, Asia, SouthAtlantic, IndianOcean)
        case NorthAmerica => $(ArcticOcean, NorthAtlantic, SouthAmerica, NorthPacific)
        case SouthAmerica => $(NorthAmerica, NorthAtlantic, SouthAtlantic, SouthPacific, NorthPacific)
        case Australia => $(SouthPacific, IndianOcean)
        case Antarctica => $(SouthPacific, SouthAtlantic, IndianOcean)
        // BB: the Moon is not a normal map region — it has no map adjacency.
        // BB-specific movement (`MoveSelectAction`) and retreat (`Battle.retreat`)
        // override destinations explicitly when from/to is BB.moon, so returning
        // the empty set here is safe for all callers (distance falls through to 4,
        // gate-control / cathedral / faction logic skips the Moon naturally).
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def distance(a : Region, b : Region) =
        if (a == b)
            0
        else
        if (connected(a).contains(b))
            1
        else
        if (connected(a)./~(connected).contains(b))
            2
        else
        if (connected(a)./~(connected)./~(connected).contains(b))
            3
        else
            4

    def starting(faction : Faction) = faction match {
        case GC => $(SouthPacific)
        case CC => $(Asia)
        case BG => $(Africa)
        case YS => $(Europe)
        case SL => $(NorthAmerica)
        case WW => $(ArcticOcean, Antarctica)
        case OW => regions
        case AN => nonFactionRegions
        // Colour Out of Space (CS): starts in one empty Area (no printed faction glyph).
        // Already-taken setup areas removed by .diff(starting.values.$) in Game.scala.
        case CS => regions
        // Tombstalker (TS): starting areas are ocean-only non-faction regions (Gla'aki requires ocean gate)
        case PRM => regions.%(_.glyph == Ocean)
        case TS => nonFactionRegions.%(_.glyph == Ocean)
        // Firstborn (FB): starting areas are ANY area on the map. The faction card only
        // requires "an empty area" — meaning any area not already chosen by another faction.
        // The .diff(starting.values.$) in Game.scala (line ~1554) filters out areas already
        // taken. Bug 43 fix: was nonFactionRegions which incorrectly excluded printed-glyph
        // areas (e.g., Europe, Africa) even when those factions weren't in the game.
        // Same pattern as OW which uses `regions`.
        case FB => regions
        // Daemon Sultan (DS): no starting area restrictions
        case DS => $()
        // Bubastis (BB): no map starting area — Earth Cats start on the Moon (handled in BBExpansion)
        case BB => $()
        // Tcho-Tcho (TT): can start in any unoccupied area containing a core faction glyph (BG/CC/GC/YS/SL/WW areas)
        case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW)
        // Defilers Court (DC): no map starting area — Start Area is set by Y'Golonac's first awaken (handled in DCExpansion)
        case DC => $()
        // Faceless Blight (FBE): returns regions (same count as OW) so FBE seats
        // second-to-last via minBy tie-break in Game.scala. Actual legal areas
        // (non-faction, not adjacent to ANY enemy start area) filtered at selection
        // time in Game.scala SetupFactionsAction (§1.6).
        case FBE => regions; case FM => regions.%(r => r.glyph == GlyphWW || r.glyph == GlyphOO)
        // Sphinx Worshippers (SW): multi-area setup, land areas only (no Ocean)
        case SW => regions.%(_.glyph != Ocean)
        // Xyrious Storm (XSS): no map starting area — Setup handled by XSSExpansion (picks a Sea Area)
        case XSS => $()
        // Tribulation (DGT): regular multi-area setup
        case DGT => regions; case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }
        // The Burrowers Beneath (TB): no map starting area — TB handles own setup (8 Tentacles placed in TBExpansion)
        case TB => $(); case TI => $()
    }

    def gateXYO(r : Region) : (Int, Int) = r match {
        case ArcticOcean => (933, 77)
        case Europe => (1240,245)
        case Asia => (1605, 350)
        case Africa => (1110, 480)
        case NorthAtlantic => (690, 390)
        case SouthAtlantic => (855, 665)
        case Antarctica => (970, 815)
        case SouthPacific => (540, 830)
        case SouthAmerica => (590, 680)
        case NorthAmerica => (380, 290)
        case NorthPacific => (105, 355)
        case IndianOcean => (1610, 730)
        case Australia => (215, 707)
        case _ => throw new Error("Unknown region " + r)
    }
}

object EarthMap4v35 extends Board {
    val id = "earth35"
    val name = "Earth Map (4 players 3/5 variant)"

    val ArcticOcean = Area("Arctic Ocean", Ocean)
    val Scandinavia = Area("Scandinavia", GlyphWW)
    val Europe = Area("Europe", GlyphWW)
    val NorthAsia = Area("North Asia", GlyphWW)
    val SouthAsia = Area("South Asia", GlyphWW)
    val Arabia = Area("Arabia", GlyphWW)
    val EastAfrica = Area("East Africa", GlyphAA)
    val WestAfrica = Area("West Africa", GlyphAA)
    val NorthAtlantic = Area("North Atlantic", Ocean)
    val SouthAtlantic = Area("South Atlantic", Ocean)
    val Antarctica = Area("Antarctica", NoGlyph)
    val SouthPacific = Area("South Pacific", Ocean)
    val SouthAmerica = Area("South America", GlyphOO)
    val NorthAmerica = Area("North America", GlyphOO)
    val NorthPacific = Area("North Pacific", Ocean)
    val IndianOcean = Area("Indian Ocean", Ocean)
    val Australia = Area("Australia", GlyphAA)

    val regions = $(ArcticOcean, NorthAtlantic, SouthAtlantic, NorthPacific, IndianOcean, SouthPacific, Scandinavia, Europe, NorthAsia, SouthAsia, Arabia, WestAfrica, EastAfrica, NorthAmerica, SouthAmerica, Australia, Antarctica)
    val nonFactionRegions = $(NorthAtlantic, SouthAtlantic, NorthPacific, IndianOcean, Scandinavia, NorthAsia, Arabia, EastAfrica, SouthAmerica, Australia) 
    val west = $(ArcticOcean, NorthPacific, NorthAmerica, NorthAtlantic, Australia, SouthPacific, SouthAmerica, SouthAtlantic, Antarctica)
    val east = $(Scandinavia, Europe, NorthAsia, SouthAsia, Arabia, WestAfrica, EastAfrica, IndianOcean)

    def connected(region : Region) = region match {
        case ArcticOcean => $(NorthAmerica, NorthAtlantic, Scandinavia, NorthAsia, NorthPacific)
        case NorthAtlantic => $(NorthPacific, NorthAmerica, ArcticOcean, Scandinavia, Europe, Arabia, WestAfrica, SouthAtlantic, SouthAmerica)
        case SouthAtlantic => $(Antarctica, SouthPacific, SouthAmerica, NorthAtlantic, WestAfrica, EastAfrica, IndianOcean)
        case NorthPacific => $(ArcticOcean, NorthAmerica, NorthAtlantic, SouthAmerica, SouthPacific, IndianOcean, SouthAsia, NorthAsia)
        case IndianOcean => $(Antarctica, SouthAtlantic, EastAfrica, Arabia, SouthAsia, NorthPacific, SouthPacific, Australia)
        case SouthPacific => $(Antarctica, SouthAtlantic, SouthAmerica, NorthPacific, IndianOcean, Australia)
        case Scandinavia => $(Europe, NorthAtlantic, ArcticOcean, NorthAsia)
        case Europe => $(NorthAtlantic, Scandinavia, NorthAsia, Arabia)
        case NorthAsia => $(ArcticOcean, NorthPacific, SouthAsia, Arabia, Europe, Scandinavia)
        case SouthAsia => $(NorthAsia, NorthPacific, IndianOcean, Arabia)
        case Arabia => $(NorthAtlantic, Europe, NorthAsia, SouthAsia, IndianOcean, EastAfrica, WestAfrica)
        case WestAfrica => $(NorthAtlantic, Arabia, EastAfrica, SouthAtlantic)
        case EastAfrica => $(Arabia, IndianOcean, SouthAtlantic, WestAfrica)
        case NorthAmerica => $(ArcticOcean, NorthAtlantic, SouthAmerica, NorthPacific)
        case SouthAmerica => $(NorthAmerica, NorthAtlantic, SouthAtlantic, SouthPacific, NorthPacific)
        case Australia => $(SouthPacific, IndianOcean)
        case Antarctica => $(SouthPacific, SouthAtlantic, IndianOcean)
        // BB Moon: off-map region; no map adjacency. See note on EarthMap3.connected.
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def distance(a : Region, b : Region) =
        if (a == b)
            0
        else
        if (connected(a).contains(b))
            1
        else
        if (connected(a)./~(connected).contains(b))
            2
        else
        if (connected(a)./~(connected)./~(connected).contains(b))
            3
        else
            4

    def starting(faction : Faction) = faction match {
        case GC => $(SouthPacific)
        case CC => $(SouthAsia)
        case BG => $(WestAfrica)
        case YS => $(Europe)
        case SL => $(NorthAmerica)
        case WW => $(ArcticOcean, Antarctica)
        case OW => regions
        case AN => nonFactionRegions
        // Colour Out of Space (CS): starts in one empty Area (no printed faction glyph).
        // Already-taken setup areas removed by .diff(starting.values.$) in Game.scala.
        case CS => regions
        // Tombstalker (TS): starting areas are ocean-only non-faction regions (Gla'aki requires ocean gate)
        case PRM => regions.%(_.glyph == Ocean)
        case TS => nonFactionRegions.%(_.glyph == Ocean)
        // Firstborn (FB): starting areas are ANY area on the map. The faction card only
        // requires "an empty area" — meaning any area not already chosen by another faction.
        // The .diff(starting.values.$) in Game.scala (line ~1554) filters out areas already
        // taken. Bug 43 fix: was nonFactionRegions which incorrectly excluded printed-glyph
        // areas (e.g., Europe, Africa) even when those factions weren't in the game.
        // Same pattern as OW which uses `regions`.
        case FB => regions
        // Daemon Sultan (DS): no starting area restrictions
        case DS => $()
        // Bubastis (BB): no map starting area — Earth Cats start on the Moon (handled in BBExpansion)
        case BB => $()
        // Tcho-Tcho (TT): can start in any unoccupied area containing a core faction glyph (BG/CC/GC/YS/SL/WW areas)
        case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW)
        // Defilers Court (DC): no map starting area — Start Area is set by Y'Golonac's first awaken (handled in DCExpansion)
        case DC => $()
        // Faceless Blight (FBE): returns regions (same count as OW) so FBE seats
        // second-to-last via minBy tie-break in Game.scala. Actual legal areas
        // (non-faction, not adjacent to ANY enemy start area) filtered at selection
        // time in Game.scala SetupFactionsAction (§1.6).
        case FBE => regions; case FM => regions.%(r => r.glyph == GlyphWW || r.glyph == GlyphOO)
        // Sphinx Worshippers (SW): multi-area setup, land areas only (no Ocean)
        case SW => regions.%(_.glyph != Ocean)
        // Xyrious Storm (XSS): no map starting area — Setup handled by XSSExpansion (picks a Sea Area)
        case XSS => $()
        // Tribulation (DGT): regular multi-area setup
        case DGT => regions; case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }
        // The Burrowers Beneath (TB): no map starting area — TB handles own setup (8 Tentacles placed in TBExpansion)
        case TB => $(); case TI => $()
    }

    def gateXYO(r : Region) : (Int, Int) = r match {
        case ArcticOcean => (933, 77)
        case Scandinavia => (1135, 165)
        case Europe => (1110, 255)
        case NorthAsia => (1595, 150)
        case SouthAsia => (1620, 360)
        case Arabia => (1455, 460)
        case EastAfrica => (1235, 665)
        case WestAfrica => (1115, 525)
        case NorthAtlantic => (690, 390)
        case SouthAtlantic => (855, 665)
        case Antarctica => (970, 815)
        case SouthPacific => (540, 830)
        case SouthAmerica => (590, 680)
        case NorthAmerica => (380, 290)
        case NorthPacific => (105, 355)
        case IndianOcean => (1610, 730)
        case Australia => (215, 707)
        case _ => throw new Error("Unknown region " + r)
    }
}

object EarthMap4v53 extends Board {
    val id = "earth53"
    val name = "Earth Map (4 players 5/3 variant)"

    val ArcticOcean = Area("Arctic Ocean", Ocean)
    val Europe = Area("Europe", GlyphWW)
    val Asia = Area("Asia", GlyphWW)
    val Africa = Area("Africa", GlyphAA)
    val NorthAtlantic = Area("North Atlantic", Ocean)
    val SouthAtlantic = Area("South Atlantic", Ocean)
    val Antarctica = Area("Antarctica", NoGlyph)
    val SouthPacific = Area("South Pacific", Ocean)
    val SouthAmericaWest = Area("South America West", GlyphOO)
    val SouthAmericaEast = Area("South America East", GlyphOO)
    val NorthAmericaWest = Area("North America West", GlyphOO)
    val NorthAmericaEast = Area("North America East", GlyphOO)
    val CentralAmerica = Area("Central America", GlyphOO)
    val NorthPacific = Area("North Pacific", Ocean)
    val IndianOcean = Area("Indian Ocean", Ocean)
    val Australia = Area("Australia", GlyphAA)
    val NewZealand = Area("New Zealand", GlyphAA)

    val regions = $(ArcticOcean, NorthAtlantic, SouthAtlantic, NorthPacific, IndianOcean, SouthPacific, Europe, Asia, Africa, NorthAmericaWest, NorthAmericaEast, CentralAmerica, SouthAmericaWest, SouthAmericaEast, Australia, NewZealand, Antarctica)
    val nonFactionRegions = $(NorthAtlantic, SouthAtlantic, NorthPacific, IndianOcean, NorthAmericaEast, CentralAmerica, SouthAmericaWest, SouthAmericaEast, Australia, NewZealand)
    val west = $(ArcticOcean, NorthPacific, NorthAmericaWest, NorthAmericaEast, CentralAmerica, NorthAtlantic, Australia, NewZealand, SouthPacific, SouthAmericaWest, SouthAmericaEast, SouthAtlantic, Antarctica)
    val east = $(Europe, Asia, Africa, IndianOcean)

    def connected(region : Region) = region match {
        case ArcticOcean => $(NorthAmericaWest, NorthAmericaEast, NorthAtlantic, Europe, Asia, NorthPacific)
        case NorthAtlantic => $(NorthPacific, NorthAmericaWest, NorthAmericaEast, CentralAmerica, ArcticOcean, Europe, Asia, Africa, SouthAtlantic, SouthAmericaEast)
        case SouthAtlantic => $(Antarctica, SouthPacific, SouthAmericaWest, SouthAmericaEast, NorthAtlantic, Africa, IndianOcean)
        case NorthPacific => $(ArcticOcean, NorthAmericaWest, CentralAmerica, NorthAtlantic, SouthAmericaWest, SouthPacific, IndianOcean, Asia)
        case IndianOcean => $(Antarctica, SouthAtlantic, Africa, Asia, NorthPacific, SouthPacific, Australia, NewZealand)
        case SouthPacific => $(Antarctica, SouthAtlantic, SouthAmericaWest, NorthPacific, IndianOcean, NewZealand)
        case Europe => $(ArcticOcean, NorthAtlantic, Asia)
        case Asia => $(ArcticOcean, NorthAtlantic, NorthPacific, IndianOcean, Europe, Africa)
        case Africa => $(NorthAtlantic, Asia, SouthAtlantic, IndianOcean)
        case NorthAmericaWest => $(ArcticOcean, NorthAtlantic, NorthPacific, NorthAmericaEast, CentralAmerica)
        case NorthAmericaEast => $(ArcticOcean, NorthAtlantic, NorthAmericaWest)
        case CentralAmerica => $(NorthAtlantic, NorthPacific, NorthAmericaWest, SouthAmericaWest, SouthAmericaEast)
        case SouthAmericaWest => $(NorthPacific, SouthPacific, CentralAmerica, SouthAmericaEast, SouthAtlantic)
        case SouthAmericaEast => $(NorthAtlantic, SouthAtlantic, CentralAmerica, SouthAmericaWest)
        case Australia => $(IndianOcean, NewZealand)
        case NewZealand => $(IndianOcean, SouthPacific, Australia)
        case Antarctica => $(SouthPacific, SouthAtlantic, IndianOcean)
        // BB Moon: off-map region; no map adjacency. See note on EarthMap3.connected.
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def distance(a : Region, b : Region) =
        if (a == b)
            0
        else
        if (connected(a).contains(b))
            1
        else
        if (connected(a)./~(connected).contains(b))
            2
        else
        if (connected(a)./~(connected)./~(connected).contains(b))
            3
        else
            4

    def starting(faction : Faction) = faction match {
        case GC => $(SouthPacific)
        case CC => $(Asia)
        case BG => $(Africa)
        case YS => $(Europe)
        case SL => $(NorthAmericaWest)
        case WW => $(ArcticOcean, Antarctica)
        case OW => regions
        case AN => nonFactionRegions
        // Colour Out of Space (CS): starts in one empty Area (no printed faction glyph).
        // Already-taken setup areas removed by .diff(starting.values.$) in Game.scala.
        case CS => regions
        // Tombstalker (TS): starting areas are ocean-only non-faction regions (Gla'aki requires ocean gate)
        case PRM => regions.%(_.glyph == Ocean)
        case TS => nonFactionRegions.%(_.glyph == Ocean)
        // Firstborn (FB): starting areas are ANY area on the map. The faction card only
        // requires "an empty area" — meaning any area not already chosen by another faction.
        // The .diff(starting.values.$) in Game.scala (line ~1554) filters out areas already
        // taken. Bug 43 fix: was nonFactionRegions which incorrectly excluded printed-glyph
        // areas (e.g., Europe, Africa) even when those factions weren't in the game.
        // Same pattern as OW which uses `regions`.
        case FB => regions
        // Daemon Sultan (DS): no starting area restrictions
        case DS => $()
        // Bubastis (BB): no map starting area — Earth Cats start on the Moon (handled in BBExpansion)
        case BB => $()
        // Tcho-Tcho (TT): can start in any unoccupied area containing a core faction glyph (BG/CC/GC/YS/SL/WW areas)
        case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW)
        // Defilers Court (DC): no map starting area — Start Area is set by Y'Golonac's first awaken (handled in DCExpansion)
        case DC => $()
        // Faceless Blight (FBE): returns regions (same count as OW) so FBE seats
        // second-to-last via minBy tie-break in Game.scala. Actual legal areas
        // (non-faction, not adjacent to ANY enemy start area) filtered at selection
        // time in Game.scala SetupFactionsAction (§1.6).
        case FBE => regions; case FM => regions.%(r => r.glyph == GlyphWW || r.glyph == GlyphOO)
        // Sphinx Worshippers (SW): multi-area setup, land areas only (no Ocean)
        case SW => regions.%(_.glyph != Ocean)
        // Xyrious Storm (XSS): no map starting area — Setup handled by XSSExpansion (picks a Sea Area)
        case XSS => $()
        // Tribulation (DGT): regular multi-area setup
        case DGT => regions; case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }
        // The Burrowers Beneath (TB): no map starting area — TB handles own setup (8 Tentacles placed in TBExpansion)
        case TB => $(); case TI => $()
    }

    def gateXYO(r : Region) : (Int, Int) = r match {
        case ArcticOcean => (933, 77)
        case Europe => (1240,245)
        case Asia => (1605, 350)
        case Africa => (1110, 480)
        case NorthAtlantic => (690, 390)
        case SouthAtlantic => (855, 665)
        case Antarctica => (970, 815)
        case SouthPacific => (540, 830)
        case SouthAmericaWest => (550, 675)
        case SouthAmericaEast => (670, 615)
        case CentralAmerica => (305, 410)
        case NorthAmericaWest => (330, 180)
        case NorthAmericaEast => (565, 255)
        case NorthPacific => (105, 355)
        case IndianOcean => (1610, 730)
        case Australia => (125, 685)
        case NewZealand => (265, 710)
        case _ => throw new Error("Unknown region " + r)
    }
}

object EarthMap5 extends Board {
    val id = "earth55"
    val name = "Earth Map (5 players)"

    val ArcticOcean = Area("Arctic Ocean", Ocean)
    val Scandinavia = Area("Scandinavia", GlyphWW)
    val Europe = Area("Europe", GlyphWW)
    val NorthAsia = Area("North Asia", GlyphWW)
    val SouthAsia = Area("South Asia", GlyphWW)
    val Arabia = Area("Arabia", GlyphWW)
    val EastAfrica = Area("East Africa", GlyphAA)
    val WestAfrica = Area("West Africa", GlyphAA)
    val NorthAtlantic = Area("North Atlantic", Ocean)
    val SouthAtlantic = Area("South Atlantic", Ocean)
    val Antarctica = Area("Antarctica", NoGlyph)
    val SouthPacific = Area("South Pacific", Ocean)
    val SouthAmericaWest = Area("South America West", GlyphOO)
    val SouthAmericaEast = Area("South America East", GlyphOO)
    val NorthAmericaWest = Area("North America West", GlyphOO)
    val NorthAmericaEast = Area("North America East", GlyphOO)
    val CentralAmerica = Area("Central America", GlyphOO)
    val NorthPacific = Area("North Pacific", Ocean)
    val IndianOcean = Area("Indian Ocean", Ocean)
    val Australia = Area("Australia", GlyphAA)
    val NewZealand = Area("New Zealand", GlyphAA)

    val regions = $(ArcticOcean, NorthAtlantic, SouthAtlantic, NorthPacific, IndianOcean, SouthPacific, Scandinavia, Europe, NorthAsia, SouthAsia, Arabia, WestAfrica, EastAfrica, NorthAmericaWest, NorthAmericaEast, CentralAmerica, SouthAmericaWest, SouthAmericaEast, Australia, NewZealand, Antarctica)
    val nonFactionRegions = $(NorthAtlantic, SouthAtlantic, NorthPacific, IndianOcean, Scandinavia, NorthAsia, Arabia, EastAfrica, NorthAmericaEast, CentralAmerica, SouthAmericaWest, SouthAmericaEast, Australia, NewZealand) 
    val west = $(ArcticOcean, NorthPacific, NorthAmericaWest, NorthAmericaEast, CentralAmerica, NorthAtlantic, Australia, NewZealand, SouthPacific, SouthAmericaWest, SouthAmericaEast, SouthAtlantic, Antarctica)
    val east = $(Scandinavia, Europe, NorthAsia, SouthAsia, Arabia, WestAfrica, EastAfrica, IndianOcean)

    def connected(region : Region) = region match {
        case ArcticOcean => $(NorthAmericaWest, NorthAmericaEast, NorthAtlantic, Scandinavia, NorthAsia, NorthPacific)
        case NorthAtlantic => $(NorthPacific, NorthAmericaWest, NorthAmericaEast, CentralAmerica, ArcticOcean, Scandinavia, Europe, Arabia, WestAfrica, SouthAtlantic, SouthAmericaEast)
        case SouthAtlantic => $(Antarctica, SouthPacific, SouthAmericaWest, SouthAmericaEast, NorthAtlantic, WestAfrica, EastAfrica, IndianOcean)
        case NorthPacific => $(ArcticOcean, NorthAmericaWest, CentralAmerica, NorthAtlantic, SouthAmericaWest, SouthPacific, IndianOcean, SouthAsia, NorthAsia)
        case IndianOcean => $(Antarctica, SouthAtlantic, EastAfrica, Arabia, SouthAsia, NorthPacific, SouthPacific, Australia, NewZealand)
        case SouthPacific => $(Antarctica, SouthAtlantic, SouthAmericaWest, NorthPacific, IndianOcean, NewZealand)
        case Scandinavia => $(Europe, NorthAtlantic, ArcticOcean, NorthAsia)
        case Europe => $(NorthAtlantic, Scandinavia, NorthAsia, Arabia)
        case NorthAsia => $(ArcticOcean, NorthPacific, SouthAsia, Arabia, Europe, Scandinavia)
        case SouthAsia => $(NorthAsia, NorthPacific, IndianOcean, Arabia)
        case Arabia => $(NorthAtlantic, Europe, NorthAsia, SouthAsia, IndianOcean, EastAfrica, WestAfrica)
        case WestAfrica => $(NorthAtlantic, Arabia, EastAfrica, SouthAtlantic)
        case EastAfrica => $(Arabia, IndianOcean, SouthAtlantic, WestAfrica)
        case NorthAmericaWest => $(ArcticOcean, NorthAtlantic, NorthPacific, NorthAmericaEast, CentralAmerica)
        case NorthAmericaEast => $(ArcticOcean, NorthAtlantic, NorthAmericaWest)
        case CentralAmerica => $(NorthAtlantic, NorthPacific, NorthAmericaWest, SouthAmericaWest, SouthAmericaEast)
        case SouthAmericaWest => $(NorthPacific, SouthPacific, CentralAmerica, SouthAmericaEast, SouthAtlantic)
        case SouthAmericaEast => $(NorthAtlantic, SouthAtlantic, CentralAmerica, SouthAmericaWest)
        case Australia => $(IndianOcean, NewZealand)
        case NewZealand => $(IndianOcean, SouthPacific, Australia)
        case Antarctica => $(SouthPacific, SouthAtlantic, IndianOcean)
        // BB Moon: off-map region; no map adjacency. See note on EarthMap3.connected.
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def distance(a : Region, b : Region) =
        if (a == b)
            0
        else
        if (connected(a).contains(b))
            1
        else
        if (connected(a)./~(connected).contains(b))
            2
        else
        if (connected(a)./~(connected)./~(connected).contains(b))
            3
        else
            4

    def starting(faction : Faction) = faction match {
        case GC => $(SouthPacific)
        case CC => $(SouthAsia)
        case BG => $(WestAfrica)
        case YS => $(Europe)
        case SL => $(NorthAmericaWest)
        case WW => $(ArcticOcean, Antarctica)
        case OW => regions
        case AN => nonFactionRegions
        // Colour Out of Space (CS): starts in one empty Area (no printed faction glyph).
        // Already-taken setup areas removed by .diff(starting.values.$) in Game.scala.
        case CS => regions
        // Tombstalker (TS): starting areas are ocean-only non-faction regions (Gla'aki requires ocean gate)
        case PRM => regions.%(_.glyph == Ocean)
        case TS => nonFactionRegions.%(_.glyph == Ocean)
        // Firstborn (FB): starting areas are ANY area on the map. The faction card only
        // requires "an empty area" — meaning any area not already chosen by another faction.
        // The .diff(starting.values.$) in Game.scala (line ~1554) filters out areas already
        // taken. Bug 43 fix: was nonFactionRegions which incorrectly excluded printed-glyph
        // areas (e.g., Europe, Africa) even when those factions weren't in the game.
        // Same pattern as OW which uses `regions`.
        case FB => regions
        // Daemon Sultan (DS): no starting area restrictions
        case DS => $()
        // Bubastis (BB): no map starting area — Earth Cats start on the Moon (handled in BBExpansion)
        case BB => $()
        // Tcho-Tcho (TT): can start in any unoccupied area containing a core faction glyph (BG/CC/GC/YS/SL/WW areas)
        case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW)
        // Defilers Court (DC): no map starting area — Start Area is set by Y'Golonac's first awaken (handled in DCExpansion)
        case DC => $()
        // Faceless Blight (FBE): returns regions (same count as OW) so FBE seats
        // second-to-last via minBy tie-break in Game.scala. Actual legal areas
        // (non-faction, not adjacent to ANY enemy start area) filtered at selection
        // time in Game.scala SetupFactionsAction (§1.6).
        case FBE => regions; case FM => regions.%(r => r.glyph == GlyphWW || r.glyph == GlyphOO)
        // Sphinx Worshippers (SW): multi-area setup, land areas only (no Ocean)
        case SW => regions.%(_.glyph != Ocean)
        // Xyrious Storm (XSS): no map starting area — Setup handled by XSSExpansion (picks a Sea Area)
        case XSS => $()
        // Tribulation (DGT): regular multi-area setup
        case DGT => regions; case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }
        // The Burrowers Beneath (TB): no map starting area — TB handles own setup (8 Tentacles placed in TBExpansion)
        case TB => $(); case TI => $()
    }

    def gateXYO(r : Region) : (Int, Int) = r match {
        case ArcticOcean => (933, 77)
        case Scandinavia => (1135, 165)
        case Europe => (1110, 255)
        case NorthAsia => (1595, 150)
        case SouthAsia => (1620, 360)
        case Arabia => (1455, 460)
        case EastAfrica => (1235, 665)
        case WestAfrica => (1115, 525)
        case NorthAtlantic => (690, 390)
        case SouthAtlantic => (855, 665)
        case Antarctica => (970, 815)
        case SouthPacific => (540, 830)
        case SouthAmericaWest => (550, 675)
        case SouthAmericaEast => (670, 615)
        case CentralAmerica => (305, 410)
        case NorthAmericaWest => (330, 180)
        case NorthAmericaEast => (565, 255)
        case NorthPacific => (105, 355)
        case IndianOcean => (1610, 730)
        case Australia => (125, 685)
        case NewZealand => (265, 710)
        case _ => throw new Error("Unknown region " + r)
    }
}

object EarthMap6 extends Board {
    val id = "earth66"
    val name = "Earth Map (6 players)"

    val BeringSea = Area("Bering Sea", Ocean)
    val ArcticOcean = Area("Arctic Ocean", Ocean)
    val Scandinavia = Area("Scandinavia", GlyphWW)
    val Europe = Area("Europe", GlyphWW)
    val NorthAsia = Area("North Asia", GlyphWW)
    val SouthAsia = Area("South Asia", GlyphWW)
    val Arabia = Area("Arabia", GlyphWW)
    val EastAfrica = Area("East Africa", GlyphAA)
    val WestAfrica = Area("West Africa", GlyphAA)
    val NorthAtlantic = Area("North Atlantic", Ocean)
    val MediterraneanSea = Area("Mediterranean Sea", Ocean)
    val SouthAtlantic = Area("South Atlantic", Ocean)
    val Antarctica = Area("Antarctica", NoGlyph)
    val MountainsOfMadness = Area("Mountains of Madness", NoGlyph)
    val SouthPacific = Area("South Pacific", Ocean)
    val SouthAmericaWest = Area("South America West", GlyphOO)
    val SouthAmericaEast = Area("South America East", GlyphOO)
    val NorthAmericaWest = Area("North America West", GlyphOO)
    val NorthAmericaEast = Area("North America East", GlyphOO)
    val CentralAmerica = Area("Central America", GlyphOO)
    val NorthPacific = Area("North Pacific", Ocean)
    val IndianOcean = Area("Indian Ocean", Ocean)
    val Australia = Area("Australia", GlyphAA)
    val NewZealand = Area("New Zealand", GlyphAA)

    val regions = $(BeringSea, ArcticOcean, NorthAtlantic, MediterraneanSea, SouthAtlantic, NorthPacific, IndianOcean, SouthPacific, Scandinavia, Europe, NorthAsia, SouthAsia, Arabia, WestAfrica, EastAfrica, NorthAmericaWest, NorthAmericaEast, CentralAmerica, SouthAmericaWest, SouthAmericaEast, Australia, NewZealand, Antarctica, MountainsOfMadness)
    val nonFactionRegions = $(BeringSea, NorthAtlantic, MediterraneanSea, SouthAtlantic, NorthPacific, IndianOcean, Scandinavia, NorthAsia, Arabia, EastAfrica, NorthAmericaEast, CentralAmerica, SouthAmericaWest, SouthAmericaEast, Australia, NewZealand, Antarctica) 
    val west = $(BeringSea, ArcticOcean, NorthPacific, NorthAmericaWest, NorthAmericaEast, CentralAmerica, NorthAtlantic, MediterraneanSea, Australia, NewZealand, SouthPacific, SouthAmericaWest, SouthAmericaEast, SouthAtlantic, Antarctica)
    val east = $(Scandinavia, Europe, NorthAsia, SouthAsia, Arabia, WestAfrica, EastAfrica, IndianOcean, MountainsOfMadness)

    def connected(region : Region) = region match {
        case BeringSea => $(ArcticOcean, NorthAmericaEast, NorthAmericaWest, NorthPacific)
        case ArcticOcean => $(BeringSea, NorthAmericaEast, NorthAtlantic, Scandinavia, NorthAsia)
        case NorthAtlantic => $(NorthPacific, NorthAmericaWest, NorthAmericaEast, CentralAmerica, ArcticOcean, Scandinavia, Europe, MediterraneanSea, WestAfrica, SouthAtlantic, SouthAmericaEast)
        case MediterraneanSea => $(NorthAtlantic, Europe, Arabia, WestAfrica)
        case SouthAtlantic => $(Antarctica, MountainsOfMadness, SouthPacific, SouthAmericaWest, SouthAmericaEast, NorthAtlantic, WestAfrica, EastAfrica, IndianOcean)
        case NorthPacific => $(BeringSea, NorthAmericaWest, CentralAmerica, NorthAtlantic, SouthAmericaWest, SouthPacific, IndianOcean, SouthAsia, NorthAsia)
        case IndianOcean => $(MountainsOfMadness, SouthAtlantic, EastAfrica, Arabia, SouthAsia, NorthPacific, SouthPacific, Australia, NewZealand)
        case SouthPacific => $(Antarctica, SouthAtlantic, SouthAmericaWest, NorthPacific, IndianOcean, NewZealand)
        case Scandinavia => $(Europe, NorthAtlantic, ArcticOcean, NorthAsia)
        case Europe => $(NorthAtlantic, Scandinavia, NorthAsia, Arabia, MediterraneanSea)
        case NorthAsia => $(ArcticOcean, BeringSea, NorthPacific, SouthAsia, Arabia, Europe, Scandinavia)
        case SouthAsia => $(NorthAsia, NorthPacific, IndianOcean, Arabia)
        case Arabia => $(MediterraneanSea, Europe, NorthAsia, SouthAsia, IndianOcean, EastAfrica, WestAfrica)
        case WestAfrica => $(NorthAtlantic, MediterraneanSea, Arabia, EastAfrica, SouthAtlantic)
        case EastAfrica => $(Arabia, IndianOcean, SouthAtlantic, WestAfrica)
        case NorthAmericaWest => $(BeringSea, NorthAtlantic, NorthPacific, NorthAmericaEast, CentralAmerica)
        case NorthAmericaEast => $(BeringSea, ArcticOcean, NorthAtlantic, NorthAmericaWest)
        case CentralAmerica => $(NorthAtlantic, NorthPacific, NorthAmericaWest, SouthAmericaWest, SouthAmericaEast)
        case SouthAmericaWest => $(NorthPacific, SouthPacific, CentralAmerica, SouthAmericaEast, SouthAtlantic)
        case SouthAmericaEast => $(NorthAtlantic, SouthAtlantic, CentralAmerica, SouthAmericaWest)
        case Australia => $(IndianOcean, NewZealand)
        case NewZealand => $(IndianOcean, SouthPacific, Australia)
        case Antarctica => $(SouthPacific, SouthAtlantic, MountainsOfMadness)
        case MountainsOfMadness => $(Antarctica, SouthAtlantic, IndianOcean)
        // BB Moon: off-map region; no map adjacency. See note on EarthMap3.connected.
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def distance(a : Region, b : Region) =
        if (a == b)
            0
        else
        if (connected(a).contains(b))
            1
        else
        if (connected(a)./~(connected).contains(b))
            2
        else
        if (connected(a)./~(connected)./~(connected).contains(b))
            3
        else
            4

    def starting(faction : Faction) = faction match {
        case GC => $(SouthPacific)
        case CC => $(SouthAsia)
        case BG => $(WestAfrica)
        case YS => $(Europe)
        case SL => $(NorthAmericaWest)
        case WW => $(ArcticOcean, MountainsOfMadness)
        case OW => regions
        case AN => nonFactionRegions
        // Colour Out of Space (CS): starts in one empty Area (no printed faction glyph).
        // Already-taken setup areas removed by .diff(starting.values.$) in Game.scala.
        case CS => regions
        // Tombstalker (TS): starting areas are ocean-only non-faction regions (Gla'aki requires ocean gate)
        case PRM => regions.%(_.glyph == Ocean)
        case TS => nonFactionRegions.%(_.glyph == Ocean)
        // Firstborn (FB): starting areas are ANY area on the map. The faction card only
        // requires "an empty area" — meaning any area not already chosen by another faction.
        // The .diff(starting.values.$) in Game.scala (line ~1554) filters out areas already
        // taken. Bug 43 fix: was nonFactionRegions which incorrectly excluded printed-glyph
        // areas (e.g., Europe, Africa) even when those factions weren't in the game.
        // Same pattern as OW which uses `regions`.
        case FB => regions
        // Daemon Sultan (DS): no starting area restrictions
        case DS => $()
        // Bubastis (BB): no map starting area — Earth Cats start on the Moon (handled in BBExpansion)
        case BB => $()
        // Tcho-Tcho (TT): can start in any unoccupied area containing a core faction glyph (BG/CC/GC/YS/SL/WW areas)
        case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW)
        // Defilers Court (DC): no map starting area — Start Area is set by Y'Golonac's first awaken (handled in DCExpansion)
        case DC => $()
        // Faceless Blight (FBE): returns regions (same count as OW) so FBE seats
        // second-to-last via minBy tie-break in Game.scala. Actual legal areas
        // (non-faction, not adjacent to ANY enemy start area) filtered at selection
        // time in Game.scala SetupFactionsAction (§1.6).
        case FBE => regions; case FM => regions.%(r => r.glyph == GlyphWW || r.glyph == GlyphOO)
        // Sphinx Worshippers (SW): multi-area setup, land areas only (no Ocean)
        case SW => regions.%(_.glyph != Ocean)
        // Xyrious Storm (XSS): no map starting area — Setup handled by XSSExpansion (picks a Sea Area)
        case XSS => $()
        // Tribulation (DGT): regular multi-area setup
        case DGT => regions; case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }
        // The Burrowers Beneath (TB): no map starting area — TB handles own setup (8 Tentacles placed in TBExpansion)
        case TB => $(); case TI => $()
    }

    def gateXYO(r : Region) : (Int, Int) = r match {
        case BeringSea => (85, 55)
        case ArcticOcean => (1075, 60)
        case Scandinavia => (1135, 165)
        case Europe => (1110, 255)
        case NorthAsia => (1595, 150)
        case SouthAsia => (1620, 360)
        case Arabia => (1455, 460)
        case EastAfrica => (1235, 665)
        case WestAfrica => (1115, 525)
        case NorthAtlantic => (665, 385)
        case MediterraneanSea => (1130, 360)
        case SouthAtlantic => (855, 665)
        case Antarctica => (870, 845)
        case MountainsOfMadness => (1240, 855)
        case SouthPacific => (540, 830)
        case SouthAmericaWest => (550, 675)
        case SouthAmericaEast => (670, 615)
        case CentralAmerica => (305, 410)
        case NorthAmericaWest => (330, 180)
        case NorthAmericaEast => (565, 255)
        case NorthPacific => (105, 355)
        case IndianOcean => (1610, 730)
        case Australia => (125, 685)
        case NewZealand => (265, 710)
        case _ => throw new Error("Unknown region " + r)
    }
}


// ══════════════════════════════════════════════════════════════════════════════
// LIBRARY AT CELAENO — Two-floor map with Archway and Stairwell adjacency
// ══════════════════════════════════════════════════════════════════════════════

// [2026-05-23] Canonical region color palette for Earth boards — Option B fix
// for the portrait/mobile glyph-misplacement bug. The placement bitmaps
// (earth33/35/53/55-place.webp) store each region as a distinct solid color
// separated by black GAP pixels. Hard-coding the canonical color per region
// per board means the glyph-placement algorithm never has to SAMPLE the
// bitmap at the gate XY to learn the region's color — eliminating the entire
// class of "sampled at a boundary or rotated coord → wrong region" bugs.
// Colors were sampled from the unrotated landscape bitmap at each board's
// gateXYO; verified visually distinct per region.
object EarthRegionPalette {
    private[cws] val byBoard : Map[String, Map[Region, Int]] = {
        import EarthMap3._
        val earth33 = Map[Region, Int](
            ArcticOcean -> 0xafbeb3, Europe -> 0x857d3f, Asia -> 0xba441e, Africa -> 0x9f9a7f,
            NorthAtlantic -> 0x505c70, SouthAtlantic -> 0x597f7d, Antarctica -> 0xcdac85,
            SouthPacific -> 0x405061, SouthAmerica -> 0xcc4438, NorthAmerica -> 0xd8952d,
            NorthPacific -> 0x274a66, IndianOcean -> 0x506a8c, Australia -> 0x8d6919,
        )
        val earth35 = {
            import EarthMap4v35._
            Map[Region, Int](
                ArcticOcean -> 0xafbeb3, Scandinavia -> 0xa3741a, Europe -> 0x857d3f,
                NorthAsia -> 0xba441e, SouthAsia -> 0x670f0b, Arabia -> 0xcba750,
                EastAfrica -> 0x9d6d63, WestAfrica -> 0x9f9a7f,
                NorthAtlantic -> 0x505c70, SouthAtlantic -> 0x597f7d, Antarctica -> 0xcdac85,
                SouthPacific -> 0x405061, SouthAmerica -> 0xcc4438, NorthAmerica -> 0xd8952d,
                NorthPacific -> 0x274a66, IndianOcean -> 0x506a8c, Australia -> 0x8d6919,
            )
        }
        val earth53 = {
            import EarthMap4v53._
            Map[Region, Int](
                ArcticOcean -> 0xafbeb3, Europe -> 0x857d3f, Asia -> 0xba441e, Africa -> 0x9f9a7f,
                NorthAtlantic -> 0x505c70, SouthAtlantic -> 0x597f7d, Antarctica -> 0xcdac85,
                SouthPacific -> 0x405061, SouthAmerica -> 0xcc4438, NorthAmerica -> 0xa6905f,
                NorthPacific -> 0x274a66, IndianOcean -> 0x506a8c, Australia -> 0x8d6919,
            )
        }
        val earth55 = {
            import EarthMap5._
            Map[Region, Int](
                ArcticOcean -> 0xafbeb3, Europe -> 0x857d3f, Asia -> 0x670f0b, Africa -> 0x9f9a7f,
                NorthAtlantic -> 0x505c70, SouthAtlantic -> 0x597f7d, Antarctica -> 0xcdac85,
                SouthPacific -> 0x405061,
                SouthAmericaWest -> 0xcc4438, SouthAmericaEast -> 0x6b5540,
                CentralAmerica -> 0xd8952d,
                NorthAmericaWest -> 0xa6905f, NorthAmericaEast -> 0xc87c5c,
                NorthPacific -> 0x274a66, IndianOcean -> 0x506a8c,
                Australia -> 0x8a3a0f, NewZealand -> 0x8d6919,
            )
        }
        Map(
            "earth33" -> earth33,
            "earth35" -> earth35,
            "earth53" -> earth53,
            "earth55" -> earth55,
        )
    }
    def get(boardId : String, r : Region) : Option[Int] =
        byBoard.get(boardId).flatMap(_.get(r)).orElse(YuggothRegionPalette.get(boardId, r)).orElse(PrimevalRegionPalette.get(boardId, r)).orElse(ShaggaiRegionPalette.get(boardId, r)).orElse(DreamlandsRegionPalette.get(boardId, r))
}


// Canonical region color palette — see Library build for context. Same palette
// applies across 3U/3L/5U/5L bitmaps; only region pixel positions shift between
// bitmaps. Used by CthulhuWarsSolo.scala pre-pass to identify region pixels by
// color (not by seed XY).
object RegionPalette {
    private[cws] val table : Map[Region, Int] = Map(
        LibraryCelaeno55.FloatingTower       -> 0xfec800,
        LibraryCelaeno55.Byakhiary           -> 0x6e5424,
        LibraryCelaeno55.Horrorium           -> 0xdc2928,
        LibraryCelaeno55.Fountain            -> 0x0150c7,
        LibraryCelaeno55.YrAndTheNhhngr      -> 0xff9a06,
        LibraryCelaeno55.GuardianUnderLake   -> 0x00ff01,
        LibraryCelaeno55.Gloomloft           -> 0x808080,
        LibraryCelaeno55.CursedHall          -> 0xfcff00,
        LibraryCelaeno55.BarrierOfNaachTith  -> 0x638c28,
        LibraryCelaeno55.LarvaeOfOuterGods   -> 0xdc6400,
        LibraryCelaeno55.LakeOfHaliOverlook  -> 0x962d90,
        LibraryCelaeno55.LakeOfHaliBalcony   -> 0x01ffff,
        LibraryCelaeno55.ChamberOfSngac      -> 0xf93cc9,
        LibraryCelaeno55.Oubliette           -> 0xf9e53c,
        LibraryCelaeno55.BlueHall            -> 0x011896,
        LibraryCelaeno55.ScorchedChamber     -> 0xcffa3c,
        LibraryCelaeno55.PorphyrHall         -> 0x2c0839,
        LibraryCelaeno55.RedHall             -> 0xc18c3c,
        LibraryCelaeno55.BlackHall           -> 0xbe97b9,
        LibraryCelaeno55.ChamberOfApkallu    -> 0xff84ad,
        LibraryCelaeno55.Hyperquarium        -> 0x01b58c,
        LibraryCelaeno55.CharnelHall         -> 0xfbc386,
        LibraryCelaeno55.TheCrawlingOnes     -> 0x5079dd,
    )
    def get(r : Region) : Option[Int] = table.get(r)
    def getOrElse(r : Region, fallback : => Int) : Int = table.getOrElse(r, fallback)
}

object LibraryCelaeno55 extends Board {
    val id = "library5"
    val name = "Library at Celaeno (5 players)"
    override val isLibraryMap = true
    override def silenceTokenMax(f : Faction) : Int = if (f == BB) 2 else 1
    override val unitScale : Double = 2.0

    // ── UPPER FLOOR ──
    val FloatingTower = Area("Floating Tower", GlyphAA)
    val Byakhiary = Area("Byakhiary", GlyphAA)
    val Horrorium = Area("Horrorium", GlyphAA)
    val Fountain = Area("Fountain", Ocean)
    val YrAndTheNhhngr = Area("Yr and the Nhhngr", GlyphOO)
    val GuardianUnderLake = Area("Guardian under the Lake", GlyphOO)
    val BarrierOfNaachTith = Area("Barrier of Naach-Tith", GlyphOO)
    val Gloomloft = Area("Gloomloft", Ocean)
    val CursedHall = Area("Cursed Hall", Ocean)
    val LarvaeOfOuterGods = Area("Larvae of the Outer Gods", GlyphOO)
    val LakeOfHaliOverlook = Area("Lake of Hali Overlook", Ocean)
    val LakeOfHaliBalcony = Area("Lake of Hali Balcony", Ocean)

    // ── LOWER FLOOR ──
    val ChamberOfSngac = Area("Chamber of Sn'gac", GlyphWW)
    val Oubliette = Area("Oubliette", Ocean)
    val BlueHall = Area("Blue Hall", GlyphWW)
    val ScorchedChamber = Area("Scorched Chamber", GlyphWW)
    val PorphyrHall = Area("Porphyr Hall", Ocean)
    val RedHall = Area("Red Hall", GlyphWW)
    val BlackHall = Area("Black Hall", GlyphWW)
    val ChamberOfApkallu = Area("Chamber of Apkallu", GlyphWW)
    val Hyperquarium = Area("Hyperquarium", Ocean)
    val CharnelHall = Area("Charnel Hall", GlyphWW)
    val TheCrawlingOnes = Area("The Crawling Ones", GlyphWW)

    val upperRegions = $(FloatingTower, Byakhiary, Horrorium, Fountain, YrAndTheNhhngr,
        GuardianUnderLake, BarrierOfNaachTith, Gloomloft, CursedHall, LarvaeOfOuterGods,
        LakeOfHaliOverlook, LakeOfHaliBalcony)
    val lowerRegions = $(ChamberOfSngac, Oubliette, BlueHall, ScorchedChamber, PorphyrHall,
        RedHall, BlackHall, ChamberOfApkallu, Hyperquarium, CharnelHall, TheCrawlingOnes)

    val regions = upperRegions ++ lowerRegions

    // Tome regions — excluded from OW/AN starting
    val tomeRegions = $(YrAndTheNhhngr, GuardianUnderLake, BarrierOfNaachTith, LarvaeOfOuterGods)
    val nonFactionRegions = regions.diff($(FloatingTower, Fountain, BlueHall, ChamberOfSngac, Hyperquarium, LakeOfHaliOverlook, Oubliette)).diff(tomeRegions)

    val west = upperRegions
    val east = lowerRegions

    // 55 arch regions: mutually adjacent for movement, NOT retreat
    // 5L boards: FloatingTower, Fountain, ChamberOfSngac, Oubliette, BlueHall, BlackHall, ScorchedChamber
    override val archways : Set[Region] = Set(FloatingTower, Fountain, ChamberOfSngac, Oubliette, BlueHall, BlackHall, ScorchedChamber)
    private val arch55 = $(FloatingTower, Fountain, ChamberOfSngac, Oubliette, BlueHall, BlackHall, ScorchedChamber)

    // Helper: for an arch region, return all other arch regions + explicit adjacencies (deduped)
    private def withArch(self : Region, explicit : $[Region]) : $[Region] =
        (arch55.%(r => r != self) ++ explicit).distinct

    // Base adjacency WITHOUT arch expansion — used for retreat/pain
    def baseConnected(region : Region) : $[Region] = region match {
        case FloatingTower => $(Byakhiary, Horrorium)
        case Byakhiary => $(FloatingTower, YrAndTheNhhngr, ChamberOfSngac)
        case Horrorium => $(FloatingTower, GuardianUnderLake, BlueHall)
        case Fountain => $(YrAndTheNhhngr, GuardianUnderLake, Gloomloft, Oubliette)
        case YrAndTheNhhngr => $(Byakhiary, Fountain, BarrierOfNaachTith)
        case GuardianUnderLake => $(Horrorium, Fountain, LarvaeOfOuterGods)
        case BarrierOfNaachTith => $(YrAndTheNhhngr, LakeOfHaliOverlook, ScorchedChamber)
        case Gloomloft => $(Fountain, CursedHall)
        case CursedHall => $(Gloomloft, LakeOfHaliOverlook, LakeOfHaliBalcony)
        case LarvaeOfOuterGods => $(GuardianUnderLake, LakeOfHaliBalcony, TheCrawlingOnes)
        case LakeOfHaliOverlook => $(BarrierOfNaachTith, CursedHall, LakeOfHaliBalcony, Hyperquarium)
        case LakeOfHaliBalcony => $(LakeOfHaliOverlook, CursedHall, LarvaeOfOuterGods)
        case ChamberOfSngac => $(ScorchedChamber, Oubliette, Byakhiary)
        case Oubliette => $(ChamberOfSngac, ScorchedChamber, PorphyrHall, BlackHall, Fountain)
        case BlueHall => $(BlackHall, RedHall, Horrorium)
        case ScorchedChamber => $(ChamberOfSngac, Oubliette, PorphyrHall, Hyperquarium, ChamberOfApkallu, BarrierOfNaachTith)
        case PorphyrHall => $(ScorchedChamber, Oubliette, BlackHall, CharnelHall, Hyperquarium)
        case RedHall => $(BlackHall, BlueHall)
        case BlackHall => $(BlueHall, RedHall, Oubliette, PorphyrHall, CharnelHall)
        case ChamberOfApkallu => $(ScorchedChamber, Hyperquarium)
        case Hyperquarium => $(ChamberOfApkallu, PorphyrHall, CharnelHall, LakeOfHaliOverlook, ScorchedChamber)
        case CharnelHall => $(BlackHall, PorphyrHall, Hyperquarium, TheCrawlingOnes)
        case TheCrawlingOnes => $(CharnelHall, LarvaeOfOuterGods)
        // BB Moon: off-map region; no map adjacency. See note on EarthMap3.connected.
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    // Full adjacency including archway connections — used for movement
    def connected(region : Region) = {
        val base = baseConnected(region)
        if (archways.contains(region)) withArch(region, base) else base
    }

    // Retreat uses base adjacency only (no archway expansion)
    override def connectedForRetreat(region : Region) : $[Region] = baseConnected(region)

    def distance(a : Region, b : Region) =
        if (a == b) 0
        else if (connected(a).contains(b)) 1
        else if (connected(a)./~(connected).contains(b)) 2
        else if (connected(a)./~(connected)./~(connected).contains(b)) 3
        else 4

    def starting(faction : Faction) = faction match {
        case GC => $(Hyperquarium)
        case CC => $(BlueHall)
        case BG => $(Fountain)
        case YS => $(FloatingTower)
        case SL => $(ChamberOfSngac)
        case WW => $(LakeOfHaliOverlook, Oubliette)
        case OW => regions.diff(tomeRegions)
        case AN => nonFactionRegions
        // Colour Out of Space (CS): starts in one empty Area (no printed faction
        // glyph); already-taken setup areas are removed by the .diff(starting.values.$)
        // filter in Game.scala SetupFactionsAction. Same option-count class as AN, so
        // CS seats after the fixed-glyph Ancients but before OW/FBE (§1 setup). Uses
        // nonFactionRegions (like AN/TS) to honour the card's "no faction glyph" rule —
        // plain `regions` wrongly allowed CS to start on a printed faction-glyph area.
        case CS => nonFactionRegions
        case PRM => regions.%(_.glyph == Ocean)
        case TS => nonFactionRegions.%(_.glyph == Ocean)
        case FB => regions.diff(tomeRegions)
        case DS => $()
        // Bubastis (BB): no map starting area — Earth Cats start on the Moon (handled in BBExpansion)
        case BB => $()
        // Tcho-Tcho (TT): can start in any unoccupied area containing a core faction glyph (BG/CC/GC/YS/SL/WW areas)
        case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW)
        // Defilers Court (DC): no map starting area — Start Area is set by Y'Golonac's first awaken (handled in DCExpansion)
        case DC => $()
        // Faceless Blight (FBE): returns regions (same count as OW) so FBE seats
        // second-to-last via minBy tie-break in Game.scala. Actual legal areas
        // (non-faction, not adjacent to ANY enemy start area) filtered at selection
        // time in Game.scala SetupFactionsAction (§1.6).
        case FBE => regions; case FM => regions.%(r => r.glyph == GlyphWW || r.glyph == GlyphOO)
        // Sphinx Worshippers (SW): multi-area setup, land areas only (no Ocean)
        case SW => regions.%(_.glyph != Ocean)
        // Xyrious Storm (XSS): no map starting area — Setup handled by XSSExpansion (picks a Sea Area)
        case XSS => $()
        // Tribulation (DGT): regular multi-area setup
        case DGT => regions; case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }
        // The Burrowers Beneath (TB): no map starting area — TB handles own setup (8 Tentacles placed in TBExpansion)
        case TB => $(); case TI => $()
    }

    def gateXYO(r : Region) : (Int, Int) = r match {
        // Upper floor (5U) — gate positions adjusted to avoid region artwork glyphs
        case FloatingTower => (806, 480)          // bottom of circular area
        case Byakhiary => (449, 311)              // upper right, inside region
        case Horrorium => (1632, 312)             // upper right, inside region
        case Fountain => (808, 746)
        case YrAndTheNhhngr => (380, 700)         // top right corner
        case GuardianUnderLake => (1600, 700)     // top right corner
        case Gloomloft => (854, 1100)             // moved up so gate doesn't cover region name
        case CursedHall => (800, 1360)
        case BarrierOfNaachTith => (158, 1260)    // top left, inside region
        case LarvaeOfOuterGods => (1441, 1430)
        case LakeOfHaliOverlook => (718, 1622)
        case LakeOfHaliBalcony => (1118, 1566)    // top middle
        // Lower floor (5L) — offset by 1792 (upper floor height)
        case ChamberOfSngac => (388, 2087)          // top middle
        case Oubliette => (907, 2213)
        case BlueHall => (1464, 2156)
        case ScorchedChamber => (422, 2694)
        case PorphyrHall => (907, 2686)
        case RedHall => (1578, 2380)              // top right
        case BlackHall => (1278, 2533)
        case ChamberOfApkallu => (387, 3238)
        case Hyperquarium => (904, 3156)
        case CharnelHall => (1321, 3132)
        case TheCrawlingOnes => (1559, 3214)
        case _ => throw new Error("Unknown region " + r)
    }

    override def gateXYOHorizontal(r : Region) : (Int, Int) = {
        // Horizontal layout: lower LEFT (x=0..1790), upper RIGHT (x=1791..3581)
        // Vertical image: 1791x3584, upper y=0..1791, lower y=1792..3583
        val (vx, vy) = gateXYO(r)
        if (vy < 1792) {
            // Upper floor → RIGHT side in horizontal
            (vx + 1791, vy)
        } else {
            // Lower floor → LEFT side in horizontal
            (vx, vy - 1792)
        }
    }
}

object LibraryCelaeno33 extends Board {
    val id = "library3"
    val name = "Library at Celaeno (3 players)"
    override val isLibraryMap = true
    override def silenceTokenMax(f : Faction) : Int = if (f == BB) 2 else 1
    override val unitScale : Double = 2.0

    import LibraryCelaeno55.{FloatingTower, Fountain, YrAndTheNhhngr, GuardianUnderLake,
        BarrierOfNaachTith, Gloomloft, LarvaeOfOuterGods, LakeOfHaliOverlook,
        ChamberOfSngac, Oubliette, BlueHall, ChamberOfApkallu, BlackHall,
        Hyperquarium, TheCrawlingOnes, tomeRegions}

    val regions = $(FloatingTower, Fountain, YrAndTheNhhngr, GuardianUnderLake,
        BarrierOfNaachTith, Gloomloft, LarvaeOfOuterGods, LakeOfHaliOverlook,
        ChamberOfSngac, Oubliette, BlueHall, ChamberOfApkallu, BlackHall,
        Hyperquarium, TheCrawlingOnes)

    // BlueHall (CC's pre-printed glyph) added to align with LibraryCelaeno55 / 53.
    val nonFactionRegions = regions.diff($(FloatingTower, Fountain, BlueHall, ChamberOfSngac, Hyperquarium, LakeOfHaliOverlook, Oubliette)).diff(tomeRegions)
    val west = $(FloatingTower, Fountain, YrAndTheNhhngr, GuardianUnderLake, BarrierOfNaachTith, Gloomloft, LarvaeOfOuterGods, LakeOfHaliOverlook)
    val east = $(ChamberOfSngac, Oubliette, BlueHall, ChamberOfApkallu, BlackHall, Hyperquarium, TheCrawlingOnes)

    // 3L arch regions (no ScorchedChamber in 3L; ChamberOfApkallu replaces it)
    override val archways : Set[Region] = Set(FloatingTower, Fountain, ChamberOfSngac, Oubliette, BlueHall, BlackHall, ChamberOfApkallu)
    private val arch33 = $(FloatingTower, Fountain, ChamberOfSngac, Oubliette, BlueHall, BlackHall, ChamberOfApkallu)
    private def withArch(self : Region, explicit : $[Region]) : $[Region] =
        (arch33.%(r => r != self) ++ explicit).distinct

    def baseConnected(region : Region) : $[Region] = region match {
        case FloatingTower => $(YrAndTheNhhngr, GuardianUnderLake)
        case Fountain => $(YrAndTheNhhngr, GuardianUnderLake, Gloomloft, Oubliette)
        case YrAndTheNhhngr => $(FloatingTower, Fountain, BarrierOfNaachTith, ChamberOfSngac)
        case GuardianUnderLake => $(FloatingTower, Fountain, LarvaeOfOuterGods, BlueHall)
        case BarrierOfNaachTith => $(YrAndTheNhhngr, LakeOfHaliOverlook, ChamberOfApkallu)
        case Gloomloft => $(Fountain, LakeOfHaliOverlook)
        case LakeOfHaliOverlook => $(BarrierOfNaachTith, Gloomloft, LarvaeOfOuterGods, Hyperquarium)
        case LarvaeOfOuterGods => $(GuardianUnderLake, LakeOfHaliOverlook, TheCrawlingOnes)
        case ChamberOfSngac => $(ChamberOfApkallu, Oubliette, YrAndTheNhhngr)
        case Oubliette => $(ChamberOfSngac, ChamberOfApkallu, Hyperquarium, BlueHall, BlackHall, TheCrawlingOnes, Fountain)
        case BlueHall => $(Oubliette, BlackHall, GuardianUnderLake)
        case BlackHall => $(BlueHall, Oubliette, TheCrawlingOnes)
        case ChamberOfApkallu => $(ChamberOfSngac, Oubliette, Hyperquarium, BarrierOfNaachTith)
        case Hyperquarium => $(ChamberOfApkallu, Oubliette, TheCrawlingOnes, LakeOfHaliOverlook)
        case TheCrawlingOnes => $(Hyperquarium, Oubliette, BlackHall, LarvaeOfOuterGods)
        // BB Moon: off-map region; no map adjacency. See note on EarthMap3.connected.
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def connected(region : Region) = {
        val base = baseConnected(region)
        if (archways.contains(region)) withArch(region, base) else base
    }

    override def connectedForRetreat(region : Region) : $[Region] = baseConnected(region)

    def distance(a : Region, b : Region) =
        if (a == b) 0 else if (connected(a).contains(b)) 1
        else if (connected(a)./~(connected).contains(b)) 2
        else if (connected(a)./~(connected)./~(connected).contains(b)) 3 else 4

    def starting(faction : Faction) = faction match {
        case GC => $(Hyperquarium); case CC => $(BlueHall); case BG => $(Fountain); case YS => $(FloatingTower)
        case SL => $(ChamberOfSngac); case WW => $(LakeOfHaliOverlook, Oubliette)
        case OW => regions.diff(tomeRegions); case AN => nonFactionRegions
        case PRM => regions.%(_.glyph == Ocean)
        case TS => nonFactionRegions.%(_.glyph == Ocean); case FB => regions.diff(tomeRegions); case DS => $(); case BB => $(); case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW); case DC => $(); case FBE => regions; case FM => regions.%(r => r.glyph == GlyphWW || r.glyph == GlyphOO); case SW => regions.%(_.glyph != Ocean); case DGT => regions; case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }; case XSS => $(); case TB => $(); case TI => $()
        case CS => regions
        case _ => regions
    }

    // 3U+3L: lower floor uses 3L gate positions
    def gateXYO(r : Region) : (Int, Int) = Library3LGates.gateXYO(r)
    override def gateXYOHorizontal(r : Region) : (Int, Int) = Library3LGates.gateXYOHorizontal(r)
}

object LibraryCelaeno53 extends Board {
    val id = "library53"
    val name = "Library at Celaeno (4 players, 5L3U)"
    override val isLibraryMap = true
    override def silenceTokenMax(f : Faction) : Int = if (f == BB) 2 else 1
    override val unitScale : Double = 2.0

    import LibraryCelaeno55.{FloatingTower, Fountain, YrAndTheNhhngr, GuardianUnderLake,
        BarrierOfNaachTith, Gloomloft, LarvaeOfOuterGods, LakeOfHaliOverlook,
        ChamberOfSngac, Oubliette, BlueHall, ScorchedChamber, PorphyrHall,
        RedHall, BlackHall, ChamberOfApkallu, Hyperquarium, CharnelHall,
        TheCrawlingOnes, tomeRegions}

    // 3U + 5L
    val regions = $(FloatingTower, Fountain, YrAndTheNhhngr, GuardianUnderLake,
        BarrierOfNaachTith, Gloomloft, LarvaeOfOuterGods, LakeOfHaliOverlook,
        ChamberOfSngac, Oubliette, BlueHall, ScorchedChamber, PorphyrHall,
        RedHall, BlackHall, ChamberOfApkallu, Hyperquarium, CharnelHall, TheCrawlingOnes)

    val nonFactionRegions = regions.diff($(FloatingTower, Fountain, BlueHall, ChamberOfSngac, Hyperquarium, LakeOfHaliOverlook, Oubliette)).diff(tomeRegions)
    val west = $(FloatingTower, Fountain, YrAndTheNhhngr, GuardianUnderLake, BarrierOfNaachTith, Gloomloft, LarvaeOfOuterGods, LakeOfHaliOverlook)
    val east = $(ChamberOfSngac, Oubliette, BlueHall, ScorchedChamber, PorphyrHall, RedHall, BlackHall, ChamberOfApkallu, Hyperquarium, CharnelHall, TheCrawlingOnes)

    // 5L arch regions (same as 55)
    override val archways : Set[Region] = Set(FloatingTower, Fountain, ChamberOfSngac, Oubliette, BlueHall, BlackHall, ScorchedChamber)
    private val arch53 = $(FloatingTower, Fountain, ChamberOfSngac, Oubliette, BlueHall, BlackHall, ScorchedChamber)
    private def withArch(self : Region, explicit : $[Region]) : $[Region] =
        (arch53.%(r => r != self) ++ explicit).distinct

    def baseConnected(region : Region) : $[Region] = region match {
        case FloatingTower => $(YrAndTheNhhngr, GuardianUnderLake)
        case Fountain => $(YrAndTheNhhngr, GuardianUnderLake, Gloomloft, Oubliette)
        case YrAndTheNhhngr => $(FloatingTower, Fountain, BarrierOfNaachTith, ChamberOfSngac)
        case GuardianUnderLake => $(FloatingTower, Fountain, LarvaeOfOuterGods, BlueHall)
        case BarrierOfNaachTith => $(YrAndTheNhhngr, LakeOfHaliOverlook, ScorchedChamber)
        case Gloomloft => $(Fountain, LakeOfHaliOverlook)
        case LakeOfHaliOverlook => $(BarrierOfNaachTith, Gloomloft, LarvaeOfOuterGods, Hyperquarium)
        case LarvaeOfOuterGods => $(GuardianUnderLake, LakeOfHaliOverlook, TheCrawlingOnes)
        case ChamberOfSngac => $(ScorchedChamber, Oubliette, YrAndTheNhhngr)
        case Oubliette => $(ChamberOfSngac, ScorchedChamber, PorphyrHall, BlackHall, Fountain)
        case BlueHall => $(BlackHall, RedHall, GuardianUnderLake)
        case ScorchedChamber => $(ChamberOfSngac, Oubliette, PorphyrHall, Hyperquarium, ChamberOfApkallu, BarrierOfNaachTith)
        case PorphyrHall => $(ScorchedChamber, Oubliette, BlackHall, CharnelHall, Hyperquarium)
        case RedHall => $(BlackHall, BlueHall)
        case BlackHall => $(BlueHall, RedHall, Oubliette, PorphyrHall, CharnelHall)
        case ChamberOfApkallu => $(ScorchedChamber, Hyperquarium)
        case Hyperquarium => $(ChamberOfApkallu, PorphyrHall, CharnelHall, LakeOfHaliOverlook, ScorchedChamber)
        case CharnelHall => $(BlackHall, PorphyrHall, Hyperquarium, TheCrawlingOnes)
        case TheCrawlingOnes => $(CharnelHall, LarvaeOfOuterGods)
        // BB Moon: off-map region; no map adjacency. See note on EarthMap3.connected.
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def connected(region : Region) = {
        val base = baseConnected(region)
        if (archways.contains(region)) withArch(region, base) else base
    }

    override def connectedForRetreat(region : Region) : $[Region] = baseConnected(region)

    def distance(a : Region, b : Region) =
        if (a == b) 0 else if (connected(a).contains(b)) 1
        else if (connected(a)./~(connected).contains(b)) 2
        else if (connected(a)./~(connected)./~(connected).contains(b)) 3 else 4

    def starting(faction : Faction) = faction match {
        case GC => $(Hyperquarium); case CC => $(BlueHall); case BG => $(Fountain)
        case YS => $(FloatingTower); case SL => $(ChamberOfSngac)
        case WW => $(LakeOfHaliOverlook, Oubliette)
        case OW => regions.diff(tomeRegions); case AN => nonFactionRegions
        case PRM => regions.%(_.glyph == Ocean)
        case TS => nonFactionRegions.%(_.glyph == Ocean); case FB => regions.diff(tomeRegions); case DS => $(); case BB => $(); case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW); case DC => $(); case FBE => regions; case FM => regions.%(r => r.glyph == GlyphWW || r.glyph == GlyphOO); case SW => regions.%(_.glyph != Ocean); case DGT => regions; case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }; case XSS => $(); case TB => $(); case TI => $()
        case CS => regions
        case _ => regions
    }

    def gateXYO(r : Region) : (Int, Int) = LibraryCelaeno55.gateXYO(r)
    override def gateXYOHorizontal(r : Region) : (Int, Int) = LibraryCelaeno55.gateXYOHorizontal(r)
}

// 3L lower floor gate positions — regions are in different positions than 5L
object Library3LGates {
    import LibraryCelaeno55._
    // Vertical coords: lower floor offset by 1792
    def gateXYO(r : Region) : (Int, Int) = r match {
        case ChamberOfSngac => (367, 1792 + 493)
        case Oubliette => (907, 1792 + 762)
        case BlueHall => (1397, 1792 + 323)
        case BlackHall => (1340, 1792 + 781)
        case ChamberOfApkallu => (361, 1792 + 1186)
        case Hyperquarium => (907, 1792 + 1359)
        case TheCrawlingOnes => (1450, 1792 + 1340)
        case _ => LibraryCelaeno55.gateXYO(r)  // upper floor regions unchanged
    }
    def gateXYOHorizontal(r : Region) : (Int, Int) = {
        val (vx, vy) = gateXYO(r)
        if (vy < 1792) (vx + 1791, vy) else (vx, vy - 1792)
    }
}

object LibraryCelaeno35 extends Board {
    val id = "library35"
    val name = "Library at Celaeno (4 players, 3L5U)"
    override val isLibraryMap = true
    override def silenceTokenMax(f : Faction) : Int = if (f == BB) 2 else 1
    override val unitScale : Double = 2.0

    import LibraryCelaeno55.{FloatingTower, Byakhiary, Horrorium, Fountain, YrAndTheNhhngr,
        GuardianUnderLake, BarrierOfNaachTith, Gloomloft, CursedHall, LarvaeOfOuterGods,
        LakeOfHaliOverlook, LakeOfHaliBalcony,
        ChamberOfSngac, Oubliette, BlueHall, ChamberOfApkallu, BlackHall,
        Hyperquarium, TheCrawlingOnes, tomeRegions}

    // 5U upper (all 12) + 3L lower (7 regions)
    val regions = $(FloatingTower, Byakhiary, Horrorium, Fountain, YrAndTheNhhngr,
        GuardianUnderLake, BarrierOfNaachTith, Gloomloft, CursedHall, LarvaeOfOuterGods,
        LakeOfHaliOverlook, LakeOfHaliBalcony,
        ChamberOfSngac, Oubliette, BlueHall, ChamberOfApkallu, BlackHall,
        Hyperquarium, TheCrawlingOnes)

    // BlueHall (CC's pre-printed glyph) added to align with LibraryCelaeno55 / 53.
    val nonFactionRegions = regions.diff($(FloatingTower, Fountain, BlueHall, ChamberOfSngac, Hyperquarium, LakeOfHaliOverlook, Oubliette)).diff(tomeRegions)
    val west = $(FloatingTower, Byakhiary, Horrorium, Fountain, YrAndTheNhhngr, GuardianUnderLake, BarrierOfNaachTith, Gloomloft, CursedHall, LarvaeOfOuterGods, LakeOfHaliOverlook, LakeOfHaliBalcony)
    val east = $(ChamberOfSngac, Oubliette, BlueHall, ChamberOfApkallu, BlackHall, Hyperquarium, TheCrawlingOnes)

    // 3L arch regions (no ScorchedChamber; ChamberOfApkallu replaces it)
    override val archways : Set[Region] = Set(FloatingTower, Fountain, ChamberOfSngac, Oubliette, BlueHall, BlackHall, ChamberOfApkallu)
    private val arch35 = $(FloatingTower, Fountain, ChamberOfSngac, Oubliette, BlueHall, BlackHall, ChamberOfApkallu)
    private def withArch(self : Region, explicit : $[Region]) : $[Region] =
        (arch35.%(r => r != self) ++ explicit).distinct

    def baseConnected(region : Region) : $[Region] = region match {
        case FloatingTower => $(Byakhiary, Horrorium)
        case Byakhiary => $(FloatingTower, YrAndTheNhhngr, ChamberOfSngac)
        case Horrorium => $(FloatingTower, GuardianUnderLake, BlueHall)
        case Fountain => $(YrAndTheNhhngr, GuardianUnderLake, Gloomloft, Oubliette)
        case YrAndTheNhhngr => $(Byakhiary, Fountain, BarrierOfNaachTith)
        case GuardianUnderLake => $(Horrorium, Fountain, LarvaeOfOuterGods)
        case BarrierOfNaachTith => $(YrAndTheNhhngr, LakeOfHaliOverlook, ChamberOfApkallu)
        case Gloomloft => $(Fountain, CursedHall)
        case CursedHall => $(Gloomloft, LakeOfHaliOverlook, LakeOfHaliBalcony)
        case LarvaeOfOuterGods => $(GuardianUnderLake, LakeOfHaliBalcony, TheCrawlingOnes)
        case LakeOfHaliOverlook => $(BarrierOfNaachTith, CursedHall, LakeOfHaliBalcony, Hyperquarium)
        case LakeOfHaliBalcony => $(LakeOfHaliOverlook, CursedHall, LarvaeOfOuterGods)
        case ChamberOfSngac => $(ChamberOfApkallu, Oubliette, Byakhiary)
        case Oubliette => $(ChamberOfSngac, ChamberOfApkallu, Hyperquarium, BlueHall, BlackHall, TheCrawlingOnes, Fountain)
        case BlueHall => $(Oubliette, BlackHall, Horrorium)
        case BlackHall => $(BlueHall, Oubliette, TheCrawlingOnes)
        case ChamberOfApkallu => $(ChamberOfSngac, Oubliette, Hyperquarium, BarrierOfNaachTith)
        case Hyperquarium => $(ChamberOfApkallu, Oubliette, TheCrawlingOnes, LakeOfHaliOverlook)
        case TheCrawlingOnes => $(Hyperquarium, Oubliette, BlackHall, LarvaeOfOuterGods)
        // BB Moon: off-map region; no map adjacency. See note on EarthMap3.connected.
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def connected(region : Region) = {
        val base = baseConnected(region)
        if (archways.contains(region)) withArch(region, base) else base
    }

    override def connectedForRetreat(region : Region) : $[Region] = baseConnected(region)

    def distance(a : Region, b : Region) =
        if (a == b) 0 else if (connected(a).contains(b)) 1
        else if (connected(a)./~(connected).contains(b)) 2
        else if (connected(a)./~(connected)./~(connected).contains(b)) 3 else 4

    def starting(faction : Faction) = faction match {
        case GC => $(Hyperquarium); case CC => $(BlueHall); case BG => $(Fountain)
        case YS => $(FloatingTower); case SL => $(ChamberOfSngac)
        case WW => $(LakeOfHaliOverlook, Oubliette)
        case OW => regions.diff(tomeRegions); case AN => nonFactionRegions
        case PRM => regions.%(_.glyph == Ocean)
        case TS => nonFactionRegions.%(_.glyph == Ocean); case FB => regions.diff(tomeRegions); case DS => $(); case BB => $(); case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW); case DC => $(); case FBE => regions; case FM => regions.%(r => r.glyph == GlyphWW || r.glyph == GlyphOO); case SW => regions.%(_.glyph != Ocean); case DGT => regions; case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }; case XSS => $(); case TB => $(); case TI => $()
        case CS => regions
        case _ => regions
    }

    def gateXYO(r : Region) : (Int, Int) = Library3LGates.gateXYO(r)
    override def gateXYOHorizontal(r : Region) : (Int, Int) = Library3LGates.gateXYOHorizontal(r)
}
// ══════════════════════════════════════════════════════════════════════════════
// YUGGOTH MAP — Phase 1 implementation
// Generated code for 4 board variants (3P, 4P 3-5, 4P 5-3, 5P)
// ══════════════════════════════════════════════════════════════════════════════

object Yuggoth3 extends Board {
    val id = "yuggoth3"
    val name = "Yuggoth Map (3 players)"
    override val isYuggothMap = true

    val SporeBadlands = Area("Spore Badlands", GlyphWW)
    val ToxinDisposal = Area("Toxin Disposal", GlyphWW)
    val WestSlimeSea = Area("West Slime Sea", Ocean)
    val SlimeSeaOverlook = Area("Slime Sea Overlook", GlyphAA)
    val EastSlimeSea = Area("East Slime Sea", Ocean)
    val Laboratory = Area("Laboratory", GlyphAA)
    val OxygenSea = Area("Oxygen Sea", Ocean)
    val RadiationWastes = Area("Radiation Wastes", GlyphOO)
    val PolarSea = Area("Polar Sea", Ocean)
    val MethaneSea = Area("Methane Sea", Ocean)
    val TheTwinDesolations = Area("The Twin Desolations", GlyphOO)
    val AmmoniaSea = Area("Ammonia Sea", Ocean)
    val GreenPyramidSlopes = Area("Green Pyramid Slopes", GlyphAA)
    val TheWatchersPostern = Area("The Watcher's Postern", GlyphAA)
    val NitrogenSea = Area("Nitrogen Sea", Ocean)

    val regions = $(SporeBadlands, ToxinDisposal, WestSlimeSea, SlimeSeaOverlook, EastSlimeSea, Laboratory, OxygenSea, RadiationWastes, PolarSea, MethaneSea, TheTwinDesolations, AmmoniaSea, GreenPyramidSlopes, TheWatchersPostern, NitrogenSea)
    val nonFactionRegions = $(ToxinDisposal, WestSlimeSea, SlimeSeaOverlook, EastSlimeSea, Laboratory, TheTwinDesolations, GreenPyramidSlopes, TheWatchersPostern)
    val west = regions
    val east = $[Region]()

    def connected(region : Region) = region match {
        case SporeBadlands => $(EastSlimeSea, GreenPyramidSlopes, Laboratory, ToxinDisposal, WestSlimeSea)
        case ToxinDisposal => $(EastSlimeSea, GreenPyramidSlopes, NitrogenSea, PolarSea, RadiationWastes, SporeBadlands, TheTwinDesolations, WestSlimeSea)
        case WestSlimeSea => $(EastSlimeSea, SlimeSeaOverlook, SporeBadlands, ToxinDisposal)
        case SlimeSeaOverlook => $(EastSlimeSea, WestSlimeSea)
        case EastSlimeSea => $(Laboratory, RadiationWastes, SlimeSeaOverlook, SporeBadlands, ToxinDisposal, WestSlimeSea)
        case Laboratory => $(AmmoniaSea, EastSlimeSea, GreenPyramidSlopes, OxygenSea, RadiationWastes, SporeBadlands, TheTwinDesolations)
        case OxygenSea => $(Laboratory, RadiationWastes, TheTwinDesolations)
        case RadiationWastes => $(EastSlimeSea, Laboratory, MethaneSea, OxygenSea, PolarSea, TheTwinDesolations, ToxinDisposal)
        case PolarSea => $(RadiationWastes, TheTwinDesolations, ToxinDisposal)
        case MethaneSea => $(RadiationWastes, TheTwinDesolations)
        case TheTwinDesolations => $(AmmoniaSea, GreenPyramidSlopes, Laboratory, MethaneSea, NitrogenSea, OxygenSea, PolarSea, RadiationWastes, ToxinDisposal)
        case AmmoniaSea => $(GreenPyramidSlopes, Laboratory, TheTwinDesolations)
        case GreenPyramidSlopes => $(AmmoniaSea, Laboratory, NitrogenSea, SporeBadlands, TheTwinDesolations, TheWatchersPostern, ToxinDisposal)
        case TheWatchersPostern => $(GreenPyramidSlopes)
        case NitrogenSea => $(GreenPyramidSlopes, TheTwinDesolations, ToxinDisposal)
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def distance(a : Region, b : Region) =
        if (a == b) 0
        else if (connected(a).contains(b)) 1
        else if (connected(a)./~(connected).contains(b)) 2
        else if (connected(a)./~(connected)./~(connected).contains(b)) 3
        else 4

    def starting(faction : Faction) = faction match {
        case BG => $(SporeBadlands)
        case SL => $(OxygenSea)
        case YS => $(RadiationWastes)
        case WW => $(PolarSea, AmmoniaSea)
        case CC => $(MethaneSea)
        case GC => $(NitrogenSea)
        case OW => $(SporeBadlands, ToxinDisposal, WestSlimeSea, EastSlimeSea, OxygenSea, RadiationWastes, PolarSea, MethaneSea, TheTwinDesolations, AmmoniaSea, NitrogenSea)
        case AN => nonFactionRegions
        case CS => regions
        case TS => nonFactionRegions.%(_.glyph == Ocean)
        case FB => regions
        case DS => $()
        case BB => $()
        case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW)
        case DC => $()
        case FBE => regions
        case XSS => $()
        case TB => $()
        case TI => $()
        case FM => regions.%(r => r.glyph == GlyphWW || r.glyph == GlyphOO)
        case PRM => regions.%(_.glyph == Ocean)
        case SW => regions.%(_.glyph != Ocean)
        case DGT => regions
        case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }
    }

    def gateXYO(r : Region) : (Int, Int) = r match {
        case SporeBadlands => (118, 114)
        case ToxinDisposal => (106, 910)
        case WestSlimeSea => (166, 578)
        case SlimeSeaOverlook => (410, 430)
        case EastSlimeSea => (510, 674)
        case Laboratory => (814, 94)
        case OxygenSea => (1042, 282)
        case RadiationWastes => (882, 678)
        case PolarSea => (846, 922)
        case MethaneSea => (1274, 742)
        case TheTwinDesolations => (1542, 906)
        case AmmoniaSea => (1558, 190)
        case GreenPyramidSlopes => (1566, 406)
        case TheWatchersPostern => (1774, 418)
        case NitrogenSea => (1894, 862)
        case _ => throw new Error("Unknown region " + r)
    }

    // Special region sets for Yuggoth mechanics
    val seaAreas = $(WestSlimeSea, EastSlimeSea, OxygenSea, PolarSea, MethaneSea, AmmoniaSea, NitrogenSea)
    override val greenPyramidRegions = $(GreenPyramidSlopes, TheWatchersPostern)
    override val watcherAwakenNumbers : Map[Region, Set[Int]] = Map(GreenPyramidSlopes -> Set(1, 2), TheWatchersPostern -> Set(3, 4))
    override val watcherPostern : |[Region] = |(TheWatchersPostern)
    val openerRestrictedRegions = $(SlimeSeaOverlook, Laboratory, GreenPyramidSlopes, TheWatchersPostern)
}

object Yuggoth4a extends Board {
    val id = "yuggoth35"
    val name = "Yuggoth Map (4 players 3-5 variant)"
    override val isYuggothMap = true

    val SporeBadlands = Area("Spore Badlands", GlyphWW)
    val ToxinDisposal = Area("Toxin Disposal", GlyphWW)
    val WestSlimeSea = Area("West Slime Sea", Ocean)
    val SlimeSeaOverlook = Area("Slime Sea Overlook", GlyphAA)
    val EastSlimeSea = Area("East Slime Sea", Ocean)
    val Laboratory = Area("Laboratory", GlyphAA)
    val OxygenSea = Area("Oxygen Sea", Ocean)
    val RadiationWastes = Area("Radiation Wastes", GlyphOO)
    val PolarSea = Area("Polar Sea", Ocean)
    val MethaneSea = Area("Methane Sea", Ocean)
    val DesolationofXax = Area("Desolation of Xax", GlyphOO)
    val DesolationofKnath = Area("Desolation of K'nath", GlyphOO)
    val GhooricZone = Area("Ghooric Zone", GlyphOO)
    val AmmoniaSea = Area("Ammonia Sea", Ocean)
    val PyramidEmeraldSlope = Area("Pyramid Emerald Slope", GlyphAA)
    val PyramidMalachiteSlope = Area("Pyramid Malachite Slope", GlyphAA)
    val PyramidPainiteSlope = Area("Pyramid Painite Slope", GlyphAA)
    val TheWatchersPostern = Area("The Watcher's Postern", GlyphAA)
    val NitrogenSea = Area("Nitrogen Sea", Ocean)

    val regions = $(SporeBadlands, ToxinDisposal, WestSlimeSea, SlimeSeaOverlook, EastSlimeSea, Laboratory, OxygenSea, RadiationWastes, PolarSea, MethaneSea, DesolationofXax, DesolationofKnath, GhooricZone, AmmoniaSea, PyramidEmeraldSlope, PyramidMalachiteSlope, PyramidPainiteSlope, TheWatchersPostern, NitrogenSea)
    val nonFactionRegions = $(ToxinDisposal, WestSlimeSea, SlimeSeaOverlook, EastSlimeSea, Laboratory, DesolationofXax, DesolationofKnath, GhooricZone, PyramidEmeraldSlope, PyramidMalachiteSlope, PyramidPainiteSlope, TheWatchersPostern)
    val west = regions
    val east = $[Region]()

    def connected(region : Region) = region match {
        case SporeBadlands => $(EastSlimeSea, GhooricZone, Laboratory, PyramidMalachiteSlope, PyramidPainiteSlope, ToxinDisposal, WestSlimeSea)
        case ToxinDisposal => $(DesolationofKnath, EastSlimeSea, NitrogenSea, PolarSea, PyramidPainiteSlope, RadiationWastes, SporeBadlands, WestSlimeSea)
        case WestSlimeSea => $(EastSlimeSea, SlimeSeaOverlook, SporeBadlands, ToxinDisposal)
        case SlimeSeaOverlook => $(EastSlimeSea, WestSlimeSea)
        case EastSlimeSea => $(Laboratory, RadiationWastes, SlimeSeaOverlook, SporeBadlands, ToxinDisposal, WestSlimeSea)
        case Laboratory => $(DesolationofXax, EastSlimeSea, GhooricZone, OxygenSea, RadiationWastes, SporeBadlands)
        case OxygenSea => $(DesolationofXax, Laboratory, RadiationWastes)
        case RadiationWastes => $(DesolationofKnath, DesolationofXax, EastSlimeSea, Laboratory, MethaneSea, OxygenSea, PolarSea, ToxinDisposal)
        case PolarSea => $(DesolationofKnath, RadiationWastes, ToxinDisposal)
        case MethaneSea => $(DesolationofKnath, DesolationofXax, RadiationWastes)
        case DesolationofXax => $(AmmoniaSea, DesolationofKnath, GhooricZone, Laboratory, MethaneSea, OxygenSea, PyramidEmeraldSlope, RadiationWastes)
        case DesolationofKnath => $(DesolationofXax, MethaneSea, NitrogenSea, PolarSea, PyramidEmeraldSlope, RadiationWastes, ToxinDisposal)
        case GhooricZone => $(AmmoniaSea, DesolationofXax, Laboratory, PyramidMalachiteSlope, SporeBadlands)
        case AmmoniaSea => $(DesolationofXax, GhooricZone, PyramidEmeraldSlope, PyramidMalachiteSlope)
        case PyramidEmeraldSlope => $(AmmoniaSea, DesolationofKnath, DesolationofXax, NitrogenSea, PyramidMalachiteSlope, PyramidPainiteSlope, TheWatchersPostern)
        case PyramidMalachiteSlope => $(AmmoniaSea, GhooricZone, PyramidEmeraldSlope, PyramidPainiteSlope, SporeBadlands, TheWatchersPostern)
        case PyramidPainiteSlope => $(NitrogenSea, PyramidEmeraldSlope, PyramidMalachiteSlope, SporeBadlands, TheWatchersPostern, ToxinDisposal)
        case TheWatchersPostern => $(PyramidEmeraldSlope, PyramidMalachiteSlope, PyramidPainiteSlope)
        case NitrogenSea => $(DesolationofKnath, PyramidEmeraldSlope, PyramidPainiteSlope, ToxinDisposal)
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def distance(a : Region, b : Region) =
        if (a == b) 0
        else if (connected(a).contains(b)) 1
        else if (connected(a)./~(connected).contains(b)) 2
        else if (connected(a)./~(connected)./~(connected).contains(b)) 3
        else 4

    def starting(faction : Faction) = faction match {
        case BG => $(SporeBadlands)
        case SL => $(OxygenSea)
        case YS => $(RadiationWastes)
        case WW => $(PolarSea, AmmoniaSea)
        case CC => $(MethaneSea)
        case GC => $(NitrogenSea)
        case OW => $(SporeBadlands, ToxinDisposal, WestSlimeSea, EastSlimeSea, OxygenSea, RadiationWastes, PolarSea, MethaneSea, DesolationofXax, DesolationofKnath, GhooricZone, AmmoniaSea, NitrogenSea)
        case AN => nonFactionRegions
        case CS => regions
        case TS => nonFactionRegions.%(_.glyph == Ocean)
        case FB => regions
        case DS => $()
        case BB => $()
        case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW)
        case DC => $()
        case FBE => regions
        case XSS => $()
        case TB => $()
        case TI => $()
        case FM => regions.%(r => r.glyph == GlyphWW || r.glyph == GlyphOO)
        case PRM => regions.%(_.glyph == Ocean)
        case SW => regions.%(_.glyph != Ocean)
        case DGT => regions
        case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }
    }

    def gateXYO(r : Region) : (Int, Int) = r match {
        case SporeBadlands => (118, 114)
        case ToxinDisposal => (106, 910)
        case WestSlimeSea => (166, 578)
        case SlimeSeaOverlook => (402, 434)
        case EastSlimeSea => (510, 678)
        case Laboratory => (814, 98)
        case OxygenSea => (1038, 286)
        case RadiationWastes => (882, 674)
        case PolarSea => (850, 922)
        case MethaneSea => (1274, 742)
        case DesolationofXax => (1266, 470)
        case DesolationofKnath => (1542, 906)
        case GhooricZone => (1786, 50)
        case AmmoniaSea => (1558, 190)
        case PyramidEmeraldSlope => (1562, 406)
        case PyramidMalachiteSlope => (1894, 234)
        case PyramidPainiteSlope => (1866, 646)
        case TheWatchersPostern => (1774, 418)
        case NitrogenSea => (1890, 862)
        case _ => throw new Error("Unknown region " + r)
    }

    // Special region sets for Yuggoth mechanics
    val seaAreas = $(WestSlimeSea, EastSlimeSea, OxygenSea, PolarSea, MethaneSea, AmmoniaSea, NitrogenSea)
    override val greenPyramidRegions = $(PyramidEmeraldSlope, PyramidMalachiteSlope, PyramidPainiteSlope, TheWatchersPostern)
    override val watcherAwakenNumbers : Map[Region, Set[Int]] = Map(TheWatchersPostern -> Set(1), PyramidEmeraldSlope -> Set(2), PyramidMalachiteSlope -> Set(3), PyramidPainiteSlope -> Set(4))
    override val watcherPostern : |[Region] = |(TheWatchersPostern)
    val openerRestrictedRegions = $(SlimeSeaOverlook, Laboratory, PyramidEmeraldSlope, PyramidMalachiteSlope, PyramidPainiteSlope, TheWatchersPostern)
}

object Yuggoth4b extends Board {
    val id = "yuggoth53"
    val name = "Yuggoth Map (4 players 5-3 variant)"
    override val isYuggothMap = true

    val SporeBadlands = Area("Spore Badlands", GlyphWW)
    val ToxinDisposal = Area("Toxin Disposal", GlyphWW)
    val WestSlimeSea = Area("West Slime Sea", Ocean)
    val SlimeSeaOverlook = Area("Slime Sea Overlook", GlyphAA)
    val NorthSlimeSea = Area("North Slime Sea", Ocean)
    val SouthSlimeSea = Area("South Slime Sea", Ocean)
    val Laboratory = Area("Laboratory", GlyphAA)
    val OxygenSea = Area("Oxygen Sea", Ocean)
    val RadiationWastes = Area("Radiation Wastes", GlyphOO)
    val TheTindalosSteppes = Area("The Tindalos Steppes", GlyphWW)
    val TheEmptiness = Area("The Emptiness", GlyphOO)
    val PolarSea = Area("Polar Sea", Ocean)
    val MethaneSea = Area("Methane Sea", Ocean)
    val TheTwinDesolations = Area("The Twin Desolations", GlyphOO)
    val AmmoniaSea = Area("Ammonia Sea", Ocean)
    val GreenPyramidSlopes = Area("Green Pyramid Slopes", GlyphAA)
    val TheWatchersPostern = Area("The Watcher's Postern", GlyphAA)
    val NitrogenSea = Area("Nitrogen Sea", Ocean)

    val regions = $(SporeBadlands, ToxinDisposal, WestSlimeSea, SlimeSeaOverlook, NorthSlimeSea, SouthSlimeSea, Laboratory, OxygenSea, RadiationWastes, TheTindalosSteppes, TheEmptiness, PolarSea, MethaneSea, TheTwinDesolations, AmmoniaSea, GreenPyramidSlopes, TheWatchersPostern, NitrogenSea)
    val nonFactionRegions = $(ToxinDisposal, WestSlimeSea, SlimeSeaOverlook, NorthSlimeSea, SouthSlimeSea, Laboratory, TheTindalosSteppes, TheEmptiness, TheTwinDesolations, GreenPyramidSlopes, TheWatchersPostern)
    val west = regions
    val east = $[Region]()

    def connected(region : Region) = region match {
        case SporeBadlands => $(GreenPyramidSlopes, Laboratory, NorthSlimeSea, ToxinDisposal, WestSlimeSea)
        case ToxinDisposal => $(GreenPyramidSlopes, NitrogenSea, PolarSea, SouthSlimeSea, SporeBadlands, TheTindalosSteppes, TheTwinDesolations, WestSlimeSea)
        case WestSlimeSea => $(NorthSlimeSea, SlimeSeaOverlook, SouthSlimeSea, SporeBadlands, ToxinDisposal)
        case SlimeSeaOverlook => $(NorthSlimeSea, SouthSlimeSea, WestSlimeSea)
        case NorthSlimeSea => $(Laboratory, SlimeSeaOverlook, SouthSlimeSea, SporeBadlands, WestSlimeSea)
        case SouthSlimeSea => $(Laboratory, NorthSlimeSea, RadiationWastes, SlimeSeaOverlook, TheTindalosSteppes, ToxinDisposal, WestSlimeSea)
        case Laboratory => $(AmmoniaSea, GreenPyramidSlopes, NorthSlimeSea, OxygenSea, RadiationWastes, SouthSlimeSea, SporeBadlands, TheTwinDesolations)
        case OxygenSea => $(Laboratory, RadiationWastes, TheEmptiness, TheTwinDesolations)
        case RadiationWastes => $(Laboratory, OxygenSea, SouthSlimeSea, TheEmptiness, TheTindalosSteppes)
        case TheTindalosSteppes => $(PolarSea, RadiationWastes, SouthSlimeSea, TheEmptiness, ToxinDisposal)
        case TheEmptiness => $(MethaneSea, OxygenSea, PolarSea, RadiationWastes, TheTindalosSteppes, TheTwinDesolations)
        case PolarSea => $(TheEmptiness, TheTindalosSteppes, TheTwinDesolations, ToxinDisposal)
        case MethaneSea => $(TheEmptiness, TheTwinDesolations)
        case TheTwinDesolations => $(AmmoniaSea, GreenPyramidSlopes, Laboratory, MethaneSea, NitrogenSea, OxygenSea, PolarSea, TheEmptiness, ToxinDisposal)
        case AmmoniaSea => $(GreenPyramidSlopes, Laboratory, TheTwinDesolations)
        case GreenPyramidSlopes => $(AmmoniaSea, Laboratory, NitrogenSea, SporeBadlands, TheTwinDesolations, TheWatchersPostern, ToxinDisposal)
        case TheWatchersPostern => $(GreenPyramidSlopes)
        case NitrogenSea => $(GreenPyramidSlopes, TheTwinDesolations, ToxinDisposal)
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def distance(a : Region, b : Region) =
        if (a == b) 0
        else if (connected(a).contains(b)) 1
        else if (connected(a)./~(connected).contains(b)) 2
        else if (connected(a)./~(connected)./~(connected).contains(b)) 3
        else 4

    def starting(faction : Faction) = faction match {
        case BG => $(SporeBadlands)
        case SL => $(OxygenSea)
        case YS => $(RadiationWastes)
        case WW => $(PolarSea, AmmoniaSea)
        case CC => $(MethaneSea)
        case GC => $(NitrogenSea)
        case OW => $(SporeBadlands, ToxinDisposal, WestSlimeSea, NorthSlimeSea, SouthSlimeSea, OxygenSea, RadiationWastes, TheTindalosSteppes, TheEmptiness, PolarSea, MethaneSea, TheTwinDesolations, AmmoniaSea, NitrogenSea)
        case AN => nonFactionRegions
        case CS => regions
        case TS => nonFactionRegions.%(_.glyph == Ocean)
        case FB => regions
        case DS => $()
        case BB => $()
        case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW)
        case DC => $()
        case FBE => regions
        case XSS => $()
        case TB => $()
        case TI => $()
        case FM => regions.%(r => r.glyph == GlyphWW || r.glyph == GlyphOO)
        case PRM => regions.%(_.glyph == Ocean)
        case SW => regions.%(_.glyph != Ocean)
        case DGT => regions
        case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }
    }

    def gateXYO(r : Region) : (Int, Int) = r match {
        case SporeBadlands => (118, 114)
        case ToxinDisposal => (106, 906)
        case WestSlimeSea => (166, 578)
        case SlimeSeaOverlook => (410, 426)
        case NorthSlimeSea => (406, 210)
        case SouthSlimeSea => (510, 678)
        case Laboratory => (814, 94)
        case OxygenSea => (1042, 282)
        case RadiationWastes => (818, 586)
        case TheTindalosSteppes => (718, 758)
        case TheEmptiness => (974, 738)
        case PolarSea => (850, 922)
        case MethaneSea => (1286, 742)
        case TheTwinDesolations => (1542, 906)
        case AmmoniaSea => (1558, 190)
        case GreenPyramidSlopes => (1562, 406)
        case TheWatchersPostern => (1774, 418)
        case NitrogenSea => (1890, 862)
        case _ => throw new Error("Unknown region " + r)
    }

    // Special region sets for Yuggoth mechanics
    val seaAreas = $(WestSlimeSea, NorthSlimeSea, SouthSlimeSea, OxygenSea, PolarSea, MethaneSea, AmmoniaSea, NitrogenSea)
    override val greenPyramidRegions = $(GreenPyramidSlopes, TheWatchersPostern)
    override val watcherAwakenNumbers : Map[Region, Set[Int]] = Map(GreenPyramidSlopes -> Set(1, 2), TheWatchersPostern -> Set(3, 4))
    override val watcherPostern : |[Region] = |(TheWatchersPostern)
    val openerRestrictedRegions = $(SlimeSeaOverlook, Laboratory, GreenPyramidSlopes, TheWatchersPostern)
}

object Yuggoth5 extends Board {
    val id = "yuggoth5"
    val name = "Yuggoth Map (5 players)"
    override val isYuggothMap = true

    val SporeBadlands = Area("Spore Badlands", GlyphWW)
    val ToxinDisposal = Area("Toxin Disposal", GlyphWW)
    val WestSlimeSea = Area("West Slime Sea", Ocean)
    val SlimeSeaOverlook = Area("Slime Sea Overlook", GlyphAA)
    val NorthSlimeSea = Area("North Slime Sea", Ocean)
    val SouthSlimeSea = Area("South Slime Sea", Ocean)
    val Laboratory = Area("Laboratory", GlyphAA)
    val OxygenSea = Area("Oxygen Sea", Ocean)
    val RadiationWastes = Area("Radiation Wastes", GlyphOO)
    val TheTindalosSteppes = Area("The Tindalos Steppes", GlyphWW)
    val TheEmptiness = Area("The Emptiness", GlyphOO)
    val PolarSea = Area("Polar Sea", Ocean)
    val MethaneSea = Area("Methane Sea", Ocean)
    val DesolationofXax = Area("Desolation of Xax", GlyphOO)
    val DesolationofKnath = Area("Desolation of K'nath", GlyphOO)
    val GhooricZone = Area("Ghooric Zone", GlyphOO)
    val AmmoniaSea = Area("Ammonia Sea", Ocean)
    val PyramidEmeraldSlope = Area("Pyramid Emerald Slope", GlyphAA)
    val PyramidMalachiteSlope = Area("Pyramid Malachite Slope", GlyphAA)
    val PyramidPainiteSlope = Area("Pyramid Painite Slope", GlyphAA)
    val TheWatchersPostern = Area("The Watcher's Postern", GlyphAA)
    val NitrogenSea = Area("Nitrogen Sea", Ocean)

    val regions = $(SporeBadlands, ToxinDisposal, WestSlimeSea, SlimeSeaOverlook, NorthSlimeSea, SouthSlimeSea, Laboratory, OxygenSea, RadiationWastes, TheTindalosSteppes, TheEmptiness, PolarSea, MethaneSea, DesolationofXax, DesolationofKnath, GhooricZone, AmmoniaSea, PyramidEmeraldSlope, PyramidMalachiteSlope, PyramidPainiteSlope, TheWatchersPostern, NitrogenSea)
    val nonFactionRegions = $(ToxinDisposal, WestSlimeSea, SlimeSeaOverlook, NorthSlimeSea, SouthSlimeSea, Laboratory, TheTindalosSteppes, TheEmptiness, DesolationofXax, DesolationofKnath, GhooricZone, PyramidEmeraldSlope, PyramidMalachiteSlope, PyramidPainiteSlope, TheWatchersPostern)
    val west = regions
    val east = $[Region]()

    def connected(region : Region) = region match {
        case SporeBadlands => $(GhooricZone, Laboratory, NorthSlimeSea, PyramidMalachiteSlope, PyramidPainiteSlope, ToxinDisposal, WestSlimeSea)
        case ToxinDisposal => $(DesolationofKnath, NitrogenSea, PolarSea, PyramidPainiteSlope, SouthSlimeSea, SporeBadlands, TheTindalosSteppes, WestSlimeSea)
        case WestSlimeSea => $(NorthSlimeSea, SlimeSeaOverlook, SouthSlimeSea, SporeBadlands, ToxinDisposal)
        case SlimeSeaOverlook => $(NorthSlimeSea, SouthSlimeSea, WestSlimeSea)
        case NorthSlimeSea => $(Laboratory, SlimeSeaOverlook, SouthSlimeSea, SporeBadlands, WestSlimeSea)
        case SouthSlimeSea => $(Laboratory, NorthSlimeSea, RadiationWastes, SlimeSeaOverlook, TheTindalosSteppes, ToxinDisposal, WestSlimeSea)
        case Laboratory => $(DesolationofXax, GhooricZone, NorthSlimeSea, OxygenSea, RadiationWastes, SouthSlimeSea, SporeBadlands)
        case OxygenSea => $(DesolationofXax, Laboratory, RadiationWastes, TheEmptiness)
        case RadiationWastes => $(Laboratory, OxygenSea, SouthSlimeSea, TheEmptiness, TheTindalosSteppes)
        case TheTindalosSteppes => $(PolarSea, RadiationWastes, SouthSlimeSea, TheEmptiness, ToxinDisposal)
        case TheEmptiness => $(DesolationofKnath, DesolationofXax, MethaneSea, OxygenSea, PolarSea, RadiationWastes, TheTindalosSteppes)
        case PolarSea => $(DesolationofKnath, TheEmptiness, TheTindalosSteppes, ToxinDisposal)
        case MethaneSea => $(DesolationofKnath, DesolationofXax, TheEmptiness)
        case DesolationofXax => $(AmmoniaSea, DesolationofKnath, GhooricZone, Laboratory, MethaneSea, OxygenSea, PyramidEmeraldSlope, TheEmptiness)
        case DesolationofKnath => $(DesolationofXax, MethaneSea, NitrogenSea, PolarSea, PyramidEmeraldSlope, TheEmptiness, ToxinDisposal)
        case GhooricZone => $(AmmoniaSea, DesolationofXax, Laboratory, PyramidMalachiteSlope, SporeBadlands)
        case AmmoniaSea => $(DesolationofXax, GhooricZone, PyramidEmeraldSlope, PyramidMalachiteSlope)
        case PyramidEmeraldSlope => $(AmmoniaSea, DesolationofKnath, DesolationofXax, NitrogenSea, PyramidMalachiteSlope, PyramidPainiteSlope, TheWatchersPostern)
        case PyramidMalachiteSlope => $(AmmoniaSea, GhooricZone, PyramidEmeraldSlope, PyramidPainiteSlope, SporeBadlands, TheWatchersPostern)
        case PyramidPainiteSlope => $(NitrogenSea, PyramidEmeraldSlope, PyramidMalachiteSlope, SporeBadlands, TheWatchersPostern, ToxinDisposal)
        case TheWatchersPostern => $(PyramidEmeraldSlope, PyramidMalachiteSlope, PyramidPainiteSlope)
        case NitrogenSea => $(DesolationofKnath, PyramidEmeraldSlope, PyramidPainiteSlope, ToxinDisposal)
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def distance(a : Region, b : Region) =
        if (a == b) 0
        else if (connected(a).contains(b)) 1
        else if (connected(a)./~(connected).contains(b)) 2
        else if (connected(a)./~(connected)./~(connected).contains(b)) 3
        else 4

    def starting(faction : Faction) = faction match {
        case BG => $(SporeBadlands)
        case SL => $(OxygenSea)
        case YS => $(RadiationWastes)
        case WW => $(PolarSea, AmmoniaSea)
        case CC => $(MethaneSea)
        case GC => $(NitrogenSea)
        case OW => $(SporeBadlands, ToxinDisposal, WestSlimeSea, NorthSlimeSea, SouthSlimeSea, OxygenSea, RadiationWastes, TheTindalosSteppes, TheEmptiness, PolarSea, MethaneSea, DesolationofXax, DesolationofKnath, GhooricZone, AmmoniaSea, NitrogenSea)
        case AN => nonFactionRegions
        case CS => regions
        case TS => nonFactionRegions.%(_.glyph == Ocean)
        case FB => regions
        case DS => $()
        case BB => $()
        case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW)
        case DC => $()
        case FBE => regions
        case XSS => $()
        case TB => $()
        case TI => $()
        case FM => regions.%(r => r.glyph == GlyphWW || r.glyph == GlyphOO)
        case PRM => regions.%(_.glyph == Ocean)
        case SW => regions.%(_.glyph != Ocean)
        case DGT => regions
        case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }
    }

    def gateXYO(r : Region) : (Int, Int) = r match {
        case SporeBadlands => (122, 114)
        case ToxinDisposal => (106, 906)
        case WestSlimeSea => (166, 578)
        case SlimeSeaOverlook => (410, 426)
        case NorthSlimeSea => (406, 210)
        case SouthSlimeSea => (510, 678)
        case Laboratory => (814, 98)
        case OxygenSea => (1042, 282)
        case RadiationWastes => (818, 582)
        case TheTindalosSteppes => (722, 758)
        case TheEmptiness => (974, 742)
        case PolarSea => (850, 922)
        case MethaneSea => (1286, 742)
        case DesolationofXax => (1266, 470)
        case DesolationofKnath => (1542, 902)
        case GhooricZone => (1786, 50)
        case AmmoniaSea => (1558, 190)
        case PyramidEmeraldSlope => (1562, 406)
        case PyramidMalachiteSlope => (1890, 238)
        case PyramidPainiteSlope => (1866, 646)
        case TheWatchersPostern => (1774, 418)
        case NitrogenSea => (1890, 862)
        case _ => throw new Error("Unknown region " + r)
    }

    // Special region sets for Yuggoth mechanics
    val seaAreas = $(WestSlimeSea, NorthSlimeSea, SouthSlimeSea, OxygenSea, PolarSea, MethaneSea, AmmoniaSea, NitrogenSea)
    override val greenPyramidRegions = $(PyramidEmeraldSlope, PyramidMalachiteSlope, PyramidPainiteSlope, TheWatchersPostern)
    override val watcherAwakenNumbers : Map[Region, Set[Int]] = Map(TheWatchersPostern -> Set(1), PyramidEmeraldSlope -> Set(2), PyramidMalachiteSlope -> Set(3), PyramidPainiteSlope -> Set(4))
    override val watcherPostern : |[Region] = |(TheWatchersPostern)
    val openerRestrictedRegions = $(SlimeSeaOverlook, Laboratory, PyramidEmeraldSlope, PyramidMalachiteSlope, PyramidPainiteSlope, TheWatchersPostern)
}

object PrimEarth33 extends Board {
    val id = "prim33"
    val name = "Primeval Map (3 players)"
    override val isPrimevalMap = true

    val MezcaleraOcean = Area("Mezcalera Ocean", Ocean)
    val Hyperborea = Area("Hyperborea", GlyphAA)
    val ParatethisOcean = Area("Paratethis Ocean", Ocean)
    val Poseidonis = Area("Poseidonis", GlyphWW)
    val Atlantis = Area("Atlantis", GlyphWW)
    val TerraAustralis = Area("Terra Australis", GlyphWW)
    val Lemuria = Area("Lemuria", GlyphAA)
    val IapetusOcean = Area("Iapetus Ocean", Ocean)
    val TethysOcean = Area("Tethys Ocean", Ocean)
    val Antarctica = Area("Antarctica", NoGlyph)
    val MiroviaOcean = Area("Mirovia Ocean", Ocean)
    val UpperMu = Area("Upper Mu", GlyphOO)
    val LowerMu = Area("Lower Mu", GlyphOO)
    val RheicOcean = Area("Rheic Ocean", Ocean)

    val regions = $(MezcaleraOcean, Hyperborea, ParatethisOcean, Poseidonis, Atlantis, TerraAustralis, Lemuria, IapetusOcean, TethysOcean, Antarctica, MiroviaOcean, UpperMu, LowerMu, RheicOcean)
    val nonFactionRegions = $(MezcaleraOcean, ParatethisOcean, Atlantis, Lemuria, TethysOcean, MiroviaOcean, RheicOcean)
    val west = $(MezcaleraOcean, Hyperborea, ParatethisOcean, Atlantis, Lemuria, IapetusOcean, TethysOcean, Antarctica)
    val east = $(Poseidonis, TerraAustralis, MiroviaOcean, UpperMu, LowerMu, RheicOcean)
    // Areas printed with a Glacier glyph
    override def glacierAreas : $[Region] = $(Hyperborea, ParatethisOcean, Poseidonis, IapetusOcean, Antarctica, MiroviaOcean, UpperMu, LowerMu, TerraAustralis)

    def connected(region : Region) = region match {
        case MezcaleraOcean => $(Hyperborea, ParatethisOcean, Atlantis, Lemuria, IapetusOcean, TethysOcean, MiroviaOcean)
        case Hyperborea => $(MezcaleraOcean, ParatethisOcean)
        case ParatethisOcean => $(MezcaleraOcean, Hyperborea, Poseidonis, Atlantis)
        case Poseidonis => $(ParatethisOcean, Atlantis, MiroviaOcean)
        case Atlantis => $(MezcaleraOcean, ParatethisOcean, Poseidonis, TerraAustralis, TethysOcean, MiroviaOcean)
        case TerraAustralis => $(Atlantis, TethysOcean, Antarctica, MiroviaOcean, RheicOcean)
        case Lemuria => $(MezcaleraOcean, IapetusOcean, TethysOcean)
        case IapetusOcean => $(MezcaleraOcean, Lemuria, TethysOcean, Antarctica, MiroviaOcean, RheicOcean)
        case TethysOcean => $(MezcaleraOcean, Atlantis, TerraAustralis, Lemuria, IapetusOcean, Antarctica)
        case Antarctica => $(TerraAustralis, IapetusOcean, TethysOcean, RheicOcean)
        case MiroviaOcean => $(MezcaleraOcean, Poseidonis, Atlantis, TerraAustralis, IapetusOcean, UpperMu, LowerMu, RheicOcean)
        case UpperMu => $(MiroviaOcean, LowerMu, RheicOcean)
        case LowerMu => $(MiroviaOcean, UpperMu, RheicOcean)
        case RheicOcean => $(TerraAustralis, IapetusOcean, Antarctica, MiroviaOcean, UpperMu, LowerMu)
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def distance(a : Region, b : Region) =
        if (a == b) 0
        else if (connected(a).contains(b)) 1
        else if (connected(a)./~(connected).contains(b)) 2
        else if (connected(a)./~(connected)./~(connected).contains(b)) 3
        else 4

    def starting(faction : Faction) = faction match {
        case GC => $(IapetusOcean)
        case CC => $(UpperMu)
        case BG => $(Hyperborea)
        case YS => $(TerraAustralis)
        case SL => $(LowerMu)
        case WW => $(Poseidonis, Antarctica)
        case OW => regions
        // Ancients may not set up on a Glacier glyph
        case AN => nonFactionRegions.diff(glacierAreas)
        case CS => regions
        case PRM => regions.%(_.glyph == Ocean)
        case TS => nonFactionRegions.%(_.glyph == Ocean)
        case FB => regions
        case DS => $()
        case BB => $()
        case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW)
        case DC => $()
        case FBE => regions
        case FM => regions.%(r => r.glyph == GlyphWW || r.glyph == GlyphOO)
        case SW => regions.%(_.glyph != Ocean)
        case XSS => $()
        case DGT => regions
        case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }
        case TB => $()
        case TI => $()
    }

    def gateXYO(r : Region) : (Int, Int) = r match {
        case MezcaleraOcean => (551, 359)
        case Hyperborea => (365, 137)
        case ParatethisOcean => (677, 164)
        case Poseidonis => (1094, 92)
        case Atlantis => (854, 440)
        case TerraAustralis => (986, 698)
        case Lemuria => (416, 626)
        case IapetusOcean => (56, 509)
        case TethysOcean => (707, 674)
        case Antarctica => (863, 839)
        case MiroviaOcean => (1460, 116)
        case UpperMu => (1553, 353)
        case LowerMu => (1373, 512)
        case RheicOcean => (1568, 782)
        case _ => throw new Error("Unknown region " + r)
    }
}

object PrimEarth35 extends Board {
    val id = "prim35"
    val name = "Primeval Map (4 players, 3 West + 5 East)"
    override val isPrimevalMap = true

    val MezcaleraOcean = Area("Mezcalera Ocean", Ocean)
    val Hyperborea = Area("Hyperborea", GlyphAA)
    val ParatethisOcean = Area("Paratethis Ocean", Ocean)
    val Lomar = Area("Lomar", NoGlyph)
    val Atlantis = Area("Atlantis", GlyphWW)
    val Rutas = Area("Rutas", GlyphWW)
    val Lemuria = Area("Lemuria", GlyphAA)
    val IapetusOcean = Area("Iapetus Ocean", Ocean)
    val TethysOcean = Area("Tethys Ocean", Ocean)
    val Antarctica = Area("Antarctica", NoGlyph)
    val Poseidonis = Area("Poseidonis", GlyphWW)
    val OceanTrench = Area("Ocean Trench", Ocean)
    val MiroviaOcean = Area("Mirovia Ocean", Ocean)
    val UpperMu = Area("Upper Mu", GlyphOO)
    val CentralMu = Area("Central Mu", GlyphOO)
    val LowerMu = Area("Lower Mu", GlyphOO)
    val RheicOcean = Area("Rheic Ocean", Ocean)
    val TerraAustralis = Area("Terra Australis", GlyphWW)

    val regions = $(MezcaleraOcean, Hyperborea, ParatethisOcean, Lomar, Atlantis, Rutas, Lemuria, IapetusOcean, TethysOcean, Antarctica, Poseidonis, OceanTrench, MiroviaOcean, UpperMu, CentralMu, LowerMu, RheicOcean, TerraAustralis)
    val nonFactionRegions = $(MezcaleraOcean, ParatethisOcean, Lomar, Atlantis, Rutas, Lemuria, TethysOcean, OceanTrench, MiroviaOcean, CentralMu, RheicOcean)
    val west = $(MezcaleraOcean, Hyperborea, ParatethisOcean, Atlantis, Lemuria, IapetusOcean, TethysOcean, Antarctica)
    val east = $(Lomar, Rutas, Poseidonis, OceanTrench, MiroviaOcean, UpperMu, CentralMu, LowerMu, RheicOcean, TerraAustralis)
    // Areas printed with a Glacier glyph
    override def glacierAreas : $[Region] = $(Hyperborea, ParatethisOcean, Lomar, IapetusOcean, Antarctica, Poseidonis, MiroviaOcean, UpperMu, LowerMu, RheicOcean, TerraAustralis)

    def connected(region : Region) = region match {
        case MezcaleraOcean => $(Hyperborea, ParatethisOcean, Atlantis, Lemuria, IapetusOcean, TethysOcean, MiroviaOcean)
        case Hyperborea => $(MezcaleraOcean, ParatethisOcean)
        case ParatethisOcean => $(MezcaleraOcean, Hyperborea, Lomar, Atlantis, Poseidonis)
        case Lomar => $(ParatethisOcean, Poseidonis)
        case Atlantis => $(MezcaleraOcean, ParatethisOcean, Rutas, TethysOcean, Poseidonis, OceanTrench)
        case Rutas => $(Atlantis, TethysOcean, Antarctica, OceanTrench, TerraAustralis)
        case Lemuria => $(MezcaleraOcean, IapetusOcean, TethysOcean)
        case IapetusOcean => $(MezcaleraOcean, Lemuria, TethysOcean, Antarctica, MiroviaOcean, RheicOcean)
        case TethysOcean => $(MezcaleraOcean, Atlantis, Rutas, Lemuria, IapetusOcean, Antarctica)
        case Antarctica => $(Rutas, IapetusOcean, TethysOcean, RheicOcean, TerraAustralis)
        case Poseidonis => $(ParatethisOcean, Lomar, Atlantis, OceanTrench, MiroviaOcean)
        case OceanTrench => $(Atlantis, Rutas, Poseidonis, MiroviaOcean, CentralMu, RheicOcean, TerraAustralis)
        case MiroviaOcean => $(MezcaleraOcean, IapetusOcean, Poseidonis, OceanTrench, UpperMu, CentralMu, RheicOcean)
        case UpperMu => $(MiroviaOcean, CentralMu, RheicOcean)
        case CentralMu => $(OceanTrench, MiroviaOcean, UpperMu, LowerMu, RheicOcean)
        case LowerMu => $(CentralMu, RheicOcean)
        case RheicOcean => $(IapetusOcean, Antarctica, OceanTrench, MiroviaOcean, UpperMu, CentralMu, LowerMu, TerraAustralis)
        case TerraAustralis => $(Rutas, Antarctica, OceanTrench, RheicOcean)
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def distance(a : Region, b : Region) =
        if (a == b) 0
        else if (connected(a).contains(b)) 1
        else if (connected(a)./~(connected).contains(b)) 2
        else if (connected(a)./~(connected)./~(connected).contains(b)) 3
        else 4

    def starting(faction : Faction) = faction match {
        case GC => $(IapetusOcean)
        case CC => $(UpperMu)
        case BG => $(Hyperborea)
        case YS => $(TerraAustralis)
        case SL => $(LowerMu)
        case WW => $(Antarctica, Poseidonis)
        case OW => regions
        // Ancients may not set up on a Glacier glyph
        case AN => nonFactionRegions.diff(glacierAreas)
        case CS => regions
        case PRM => regions.%(_.glyph == Ocean)
        case TS => nonFactionRegions.%(_.glyph == Ocean)
        case FB => regions
        case DS => $()
        case BB => $()
        case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW)
        case DC => $()
        case FBE => regions
        case FM => regions.%(r => r.glyph == GlyphWW || r.glyph == GlyphOO)
        case SW => regions.%(_.glyph != Ocean)
        case XSS => $()
        case DGT => regions
        case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }
        case TB => $()
        case TI => $()
    }

    def gateXYO(r : Region) : (Int, Int) = r match {
        case MezcaleraOcean => (551, 359)
        case Hyperborea => (365, 137)
        case ParatethisOcean => (677, 164)
        case Lomar => (935, 104)
        case Atlantis => (839, 446)
        case Rutas => (995, 689)
        case Lemuria => (416, 626)
        case IapetusOcean => (56, 509)
        case TethysOcean => (731, 668)
        case Antarctica => (857, 830)
        case Poseidonis => (1154, 131)
        case OceanTrench => (1181, 374)
        case MiroviaOcean => (1469, 116)
        case UpperMu => (1577, 341)
        case CentralMu => (1388, 506)
        case LowerMu => (1475, 593)
        case RheicOcean => (1574, 782)
        case TerraAustralis => (1160, 794)
        case _ => throw new Error("Unknown region " + r)
    }
}

object PrimEarth53 extends Board {
    val id = "prim53"
    val name = "Primeval Map (4 players, 5 West + 3 East)"
    override val isPrimevalMap = true

    val MezcaleraOcean = Area("Mezcalera Ocean", Ocean)
    val Hyperborea = Area("Hyperborea", GlyphAA)
    val Thule = Area("Thule", GlyphAA)
    val ParatethisOcean = Area("Paratethis Ocean", Ocean)
    val Poseidonis = Area("Poseidonis", GlyphWW)
    val WestAtlantis = Area("West Atlantis", GlyphWW)
    val Atlantis = Area("Atlantis", NoGlyph)
    val TerraAustralis = Area("Terra Australis", GlyphWW)
    val Shasta = Area("Shasta", GlyphAA)
    val EastLemuria = Area("East Lemuria", GlyphAA)
    val SouthLemuria = Area("South Lemuria", GlyphAA)
    val IapetusOcean = Area("Iapetus Ocean", Ocean)
    val TethysOcean = Area("Tethys Ocean", Ocean)
    val Antarctica = Area("Antarctica", NoGlyph)
    val MiroviaOcean = Area("Mirovia Ocean", Ocean)
    val UpperMu = Area("Upper Mu", GlyphOO)
    val LowerMu = Area("Lower Mu", GlyphOO)
    val RheicOcean = Area("Rheic Ocean", Ocean)

    val regions = $(MezcaleraOcean, Hyperborea, Thule, ParatethisOcean, Poseidonis, WestAtlantis, Atlantis, TerraAustralis, Shasta, EastLemuria, SouthLemuria, IapetusOcean, TethysOcean, Antarctica, MiroviaOcean, UpperMu, LowerMu, RheicOcean)
    val nonFactionRegions = $(MezcaleraOcean, Thule, ParatethisOcean, WestAtlantis, Atlantis, Shasta, EastLemuria, SouthLemuria, TethysOcean, MiroviaOcean, RheicOcean)
    val west = $(MezcaleraOcean, Hyperborea, Thule, ParatethisOcean, WestAtlantis, Shasta, EastLemuria, SouthLemuria, IapetusOcean, TethysOcean, Antarctica)
    val east = $(Poseidonis, Atlantis, TerraAustralis, MiroviaOcean, UpperMu, LowerMu, RheicOcean)
    // Areas printed with a Glacier glyph
    override def glacierAreas : $[Region] = $(Hyperborea, ParatethisOcean, Poseidonis, SouthLemuria, IapetusOcean, Antarctica, MiroviaOcean, UpperMu, LowerMu, TerraAustralis)

    def connected(region : Region) = region match {
        case MezcaleraOcean => $(Hyperborea, Thule, ParatethisOcean, WestAtlantis, Shasta, EastLemuria, IapetusOcean, TethysOcean, MiroviaOcean)
        case Hyperborea => $(MezcaleraOcean, Thule, ParatethisOcean)
        case Thule => $(MezcaleraOcean, Hyperborea, ParatethisOcean)
        case ParatethisOcean => $(MezcaleraOcean, Hyperborea, Thule, Poseidonis, WestAtlantis, Atlantis)
        case Poseidonis => $(ParatethisOcean, Atlantis, MiroviaOcean)
        case WestAtlantis => $(MezcaleraOcean, ParatethisOcean, Atlantis, TethysOcean)
        case Atlantis => $(ParatethisOcean, Poseidonis, WestAtlantis, TerraAustralis, TethysOcean, MiroviaOcean)
        case TerraAustralis => $(Atlantis, TethysOcean, Antarctica, MiroviaOcean, RheicOcean)
        case Shasta => $(MezcaleraOcean, EastLemuria, SouthLemuria, IapetusOcean)
        case EastLemuria => $(MezcaleraOcean, Shasta, SouthLemuria, IapetusOcean, TethysOcean)
        case SouthLemuria => $(Shasta, EastLemuria, IapetusOcean)
        case IapetusOcean => $(MezcaleraOcean, Shasta, EastLemuria, SouthLemuria, TethysOcean, Antarctica, MiroviaOcean, RheicOcean)
        case TethysOcean => $(MezcaleraOcean, WestAtlantis, Atlantis, TerraAustralis, EastLemuria, IapetusOcean, Antarctica)
        case Antarctica => $(TerraAustralis, IapetusOcean, TethysOcean, RheicOcean)
        case MiroviaOcean => $(MezcaleraOcean, Poseidonis, Atlantis, TerraAustralis, IapetusOcean, UpperMu, LowerMu, RheicOcean)
        case UpperMu => $(MiroviaOcean, LowerMu, RheicOcean)
        case LowerMu => $(MiroviaOcean, UpperMu, RheicOcean)
        case RheicOcean => $(TerraAustralis, IapetusOcean, Antarctica, MiroviaOcean, UpperMu, LowerMu)
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def distance(a : Region, b : Region) =
        if (a == b) 0
        else if (connected(a).contains(b)) 1
        else if (connected(a)./~(connected).contains(b)) 2
        else if (connected(a)./~(connected)./~(connected).contains(b)) 3
        else 4

    def starting(faction : Faction) = faction match {
        case GC => $(IapetusOcean)
        case CC => $(UpperMu)
        case BG => $(Hyperborea)
        case YS => $(TerraAustralis)
        case SL => $(LowerMu)
        case WW => $(Poseidonis, Antarctica)
        case OW => regions
        // Ancients may not set up on a Glacier glyph
        case AN => nonFactionRegions.diff(glacierAreas)
        case CS => regions
        case PRM => regions.%(_.glyph == Ocean)
        case TS => nonFactionRegions.%(_.glyph == Ocean)
        case FB => regions
        case DS => $()
        case BB => $()
        case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW)
        case DC => $()
        case FBE => regions
        case FM => regions.%(r => r.glyph == GlyphWW || r.glyph == GlyphOO)
        case SW => regions.%(_.glyph != Ocean)
        case XSS => $()
        case DGT => regions
        case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }
        case TB => $()
        case TI => $()
    }

    def gateXYO(r : Region) : (Int, Int) = r match {
        case MezcaleraOcean => (545, 365)
        case Hyperborea => (326, 131)
        case Thule => (359, 260)
        case ParatethisOcean => (647, 170)
        case Poseidonis => (1094, 92)
        case WestAtlantis => (800, 431)
        case Atlantis => (980, 371)
        case TerraAustralis => (986, 698)
        case Shasta => (269, 605)
        case EastLemuria => (434, 557)
        case SouthLemuria => (302, 707)
        case IapetusOcean => (500, 851)
        case TethysOcean => (689, 689)
        case Antarctica => (851, 839)
        case MiroviaOcean => (1460, 116)
        case UpperMu => (1553, 353)
        case LowerMu => (1373, 512)
        case RheicOcean => (1568, 782)
        case _ => throw new Error("Unknown region " + r)
    }
}

object PrimEarth55 extends Board {
    val id = "prim55"
    val name = "Primeval Map (5 players)"
    override val isPrimevalMap = true

    val MezcaleraOcean = Area("Mezcalera Ocean", Ocean)
    val Hyperborea = Area("Hyperborea", GlyphAA)
    val Thule = Area("Thule", GlyphAA)
    val ParatethisOcean = Area("Paratethis Ocean", Ocean)
    val Lomar = Area("Lomar", NoGlyph)
    val WestAtlantis = Area("West Atlantis", GlyphWW)
    val Atlantis = Area("Atlantis", GlyphWW)
    val Rutas = Area("Rutas", GlyphWW)
    val Shasta = Area("Shasta", GlyphAA)
    val EastLemuria = Area("East Lemuria", GlyphAA)
    val SouthLemuria = Area("South Lemuria", GlyphAA)
    val IapetusOcean = Area("Iapetus Ocean", Ocean)
    val TethysOcean = Area("Tethys Ocean", Ocean)
    val Antarctica = Area("Antarctica", NoGlyph)
    val Poseidonis = Area("Poseidonis", GlyphWW)
    val OceanTrench = Area("Ocean Trench", Ocean)
    val MiroviaOcean = Area("Mirovia Ocean", Ocean)
    val UpperMu = Area("Upper Mu", GlyphOO)
    val CentralMu = Area("Central Mu", GlyphOO)
    val LowerMu = Area("Lower Mu", GlyphOO)
    val RheicOcean = Area("Rheic Ocean", Ocean)
    val TerraAustralis = Area("Terra Australis", GlyphWW)

    val regions = $(MezcaleraOcean, Hyperborea, Thule, ParatethisOcean, Lomar, WestAtlantis, Atlantis, Rutas, Shasta, EastLemuria, SouthLemuria, IapetusOcean, TethysOcean, Antarctica, Poseidonis, OceanTrench, MiroviaOcean, UpperMu, CentralMu, LowerMu, RheicOcean, TerraAustralis)
    val nonFactionRegions = $(MezcaleraOcean, Thule, ParatethisOcean, Lomar, WestAtlantis, Atlantis, Rutas, Shasta, EastLemuria, SouthLemuria, TethysOcean, OceanTrench, MiroviaOcean, CentralMu, RheicOcean)
    val west = $(MezcaleraOcean, Hyperborea, Thule, ParatethisOcean, WestAtlantis, Shasta, EastLemuria, SouthLemuria, IapetusOcean, TethysOcean, Antarctica)
    val east = $(Lomar, Atlantis, Rutas, Poseidonis, OceanTrench, MiroviaOcean, UpperMu, CentralMu, LowerMu, RheicOcean, TerraAustralis)
    // Areas printed with a Glacier glyph
    override def glacierAreas : $[Region] = $(Hyperborea, ParatethisOcean, Lomar, SouthLemuria, IapetusOcean, Antarctica, Poseidonis, MiroviaOcean, UpperMu, LowerMu, RheicOcean, TerraAustralis)

    def connected(region : Region) = region match {
        case MezcaleraOcean => $(Hyperborea, Thule, ParatethisOcean, WestAtlantis, Shasta, EastLemuria, IapetusOcean, TethysOcean, MiroviaOcean)
        case Hyperborea => $(MezcaleraOcean, Thule, ParatethisOcean)
        case Thule => $(MezcaleraOcean, Hyperborea, ParatethisOcean)
        case ParatethisOcean => $(MezcaleraOcean, Hyperborea, Thule, Lomar, WestAtlantis, Atlantis, Poseidonis)
        case Lomar => $(ParatethisOcean, Poseidonis)
        case WestAtlantis => $(MezcaleraOcean, ParatethisOcean, Atlantis, TethysOcean)
        case Atlantis => $(ParatethisOcean, WestAtlantis, Rutas, TethysOcean, Poseidonis, OceanTrench)
        case Rutas => $(Atlantis, TethysOcean, Antarctica, OceanTrench, TerraAustralis)
        case Shasta => $(MezcaleraOcean, EastLemuria, SouthLemuria, IapetusOcean)
        case EastLemuria => $(MezcaleraOcean, Shasta, SouthLemuria, IapetusOcean, TethysOcean)
        case SouthLemuria => $(Shasta, EastLemuria, IapetusOcean)
        case IapetusOcean => $(MezcaleraOcean, Shasta, EastLemuria, SouthLemuria, TethysOcean, Antarctica, MiroviaOcean, RheicOcean)
        case TethysOcean => $(MezcaleraOcean, WestAtlantis, Atlantis, Rutas, EastLemuria, IapetusOcean, Antarctica)
        case Antarctica => $(Rutas, IapetusOcean, TethysOcean, RheicOcean, TerraAustralis)
        case Poseidonis => $(ParatethisOcean, Lomar, Atlantis, OceanTrench, MiroviaOcean)
        case OceanTrench => $(Atlantis, Rutas, Poseidonis, MiroviaOcean, CentralMu, RheicOcean, TerraAustralis)
        case MiroviaOcean => $(MezcaleraOcean, IapetusOcean, Poseidonis, OceanTrench, UpperMu, CentralMu, RheicOcean)
        case UpperMu => $(MiroviaOcean, CentralMu, RheicOcean)
        case CentralMu => $(OceanTrench, MiroviaOcean, UpperMu, LowerMu, RheicOcean)
        case LowerMu => $(CentralMu, RheicOcean)
        case RheicOcean => $(IapetusOcean, Antarctica, OceanTrench, MiroviaOcean, UpperMu, CentralMu, LowerMu, TerraAustralis)
        case TerraAustralis => $(Rutas, Antarctica, OceanTrench, RheicOcean)
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def distance(a : Region, b : Region) =
        if (a == b) 0
        else if (connected(a).contains(b)) 1
        else if (connected(a)./~(connected).contains(b)) 2
        else if (connected(a)./~(connected)./~(connected).contains(b)) 3
        else 4

    def starting(faction : Faction) = faction match {
        case GC => $(IapetusOcean)
        case CC => $(UpperMu)
        case BG => $(Hyperborea)
        case YS => $(TerraAustralis)
        case SL => $(LowerMu)
        case WW => $(Antarctica, Poseidonis)
        case OW => regions
        // Ancients may not set up on a Glacier glyph
        case AN => nonFactionRegions.diff(glacierAreas)
        case CS => regions
        case PRM => regions.%(_.glyph == Ocean)
        case TS => nonFactionRegions.%(_.glyph == Ocean)
        case FB => regions
        case DS => $()
        case BB => $()
        case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW)
        case DC => $()
        case FBE => regions
        case FM => regions.%(r => r.glyph == GlyphWW || r.glyph == GlyphOO)
        case SW => regions.%(_.glyph != Ocean)
        case XSS => $()
        case DGT => regions
        case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }
        case TB => $()
        case TI => $()
    }

    def gateXYO(r : Region) : (Int, Int) = r match {
        case MezcaleraOcean => (545, 365)
        case Hyperborea => (326, 131)
        case Thule => (359, 260)
        case ParatethisOcean => (647, 170)
        case Lomar => (935, 104)
        case WestAtlantis => (800, 431)
        case Atlantis => (965, 413)
        case Rutas => (995, 689)
        case Shasta => (269, 605)
        case EastLemuria => (434, 557)
        case SouthLemuria => (302, 707)
        case IapetusOcean => (500, 851)
        case TethysOcean => (689, 689)
        case Antarctica => (851, 830)
        case Poseidonis => (1154, 131)
        case OceanTrench => (1181, 374)
        case MiroviaOcean => (1469, 116)
        case UpperMu => (1577, 341)
        case CentralMu => (1388, 506)
        case LowerMu => (1475, 593)
        case RheicOcean => (1574, 782)
        case TerraAustralis => (1160, 794)
        case _ => throw new Error("Unknown region " + r)
    }
}

object PrimevalRegionPalette {
    private[cws] val byBoard : Map[String, Map[Region, Int]] = {
        val prim33 = {
            import PrimEarth33._
            Map[Region, Int](
                MezcaleraOcean -> 0x14325a,
                Hyperborea -> 0x1e64b4,
                ParatethisOcean -> 0x289628,
                Poseidonis -> 0x32c882,
                Atlantis -> 0x3c14dc,
                TerraAustralis -> 0x464650,
                Lemuria -> 0x5078aa,
                IapetusOcean -> 0x5aaa1e,
                TethysOcean -> 0x64dc78,
                Antarctica -> 0x6e28d2,
                MiroviaOcean -> 0x785a46,
                UpperMu -> 0x828ca0,
                LowerMu -> 0x8cbe14,
                RheicOcean -> 0x96f06e
            )
        }
        val prim35 = {
            import PrimEarth35._
            Map[Region, Int](
                MezcaleraOcean -> 0x14325a,
                Hyperborea -> 0x1e64b4,
                ParatethisOcean -> 0x289628,
                Lomar -> 0xa03cc8,
                Atlantis -> 0x3c14dc,
                Rutas -> 0xaa6e3c,
                Lemuria -> 0x5078aa,
                IapetusOcean -> 0x5aaa1e,
                TethysOcean -> 0x64dc78,
                Antarctica -> 0x6e28d2,
                Poseidonis -> 0x32c882,
                OceanTrench -> 0xb4a096,
                MiroviaOcean -> 0x785a46,
                UpperMu -> 0x828ca0,
                CentralMu -> 0xbed2f0,
                LowerMu -> 0x8cbe14,
                RheicOcean -> 0x96f06e,
                TerraAustralis -> 0x464650
            )
        }
        val prim53 = {
            import PrimEarth53._
            Map[Region, Int](
                MezcaleraOcean -> 0x14325a,
                Hyperborea -> 0x1e64b4,
                Thule -> 0xc81e64,
                ParatethisOcean -> 0x289628,
                Poseidonis -> 0x32c882,
                WestAtlantis -> 0xd250be,
                Atlantis -> 0x3c14dc,
                TerraAustralis -> 0x464650,
                Shasta -> 0xdc8232,
                EastLemuria -> 0xe6b48c,
                SouthLemuria -> 0xf0e6e6,
                IapetusOcean -> 0x5aaa1e,
                TethysOcean -> 0x64dc78,
                Antarctica -> 0x6e28d2,
                MiroviaOcean -> 0x785a46,
                UpperMu -> 0x828ca0,
                LowerMu -> 0x8cbe14,
                RheicOcean -> 0x96f06e
            )
        }
        val prim55 = {
            import PrimEarth55._
            Map[Region, Int](
                MezcaleraOcean -> 0x14325a,
                Hyperborea -> 0x1e64b4,
                Thule -> 0xc81e64,
                ParatethisOcean -> 0x289628,
                Lomar -> 0xa03cc8,
                WestAtlantis -> 0xd250be,
                Atlantis -> 0x3c14dc,
                Rutas -> 0xaa6e3c,
                Shasta -> 0xdc8232,
                EastLemuria -> 0xe6b48c,
                SouthLemuria -> 0xf0e6e6,
                IapetusOcean -> 0x5aaa1e,
                TethysOcean -> 0x64dc78,
                Antarctica -> 0x6e28d2,
                Poseidonis -> 0x32c882,
                OceanTrench -> 0xb4a096,
                MiroviaOcean -> 0x785a46,
                UpperMu -> 0x828ca0,
                CentralMu -> 0xbed2f0,
                LowerMu -> 0x8cbe14,
                RheicOcean -> 0x96f06e,
                TerraAustralis -> 0x464650
            )
        }
        Map(
            "prim33" -> prim33,
            "prim35" -> prim35,
            "prim53" -> prim53,
            "prim55" -> prim55
        )
    }
    def get(boardId : String, r : Region) : Option[Int] =
        byBoard.get(boardId).flatMap(_.get(r))
}

object Shaggai33 extends Board {
    val id = "shaggai33"
    val name = "Shaggai Map (3 players)"
    override val isShaggaiMap = true

    val UpperPole = Area("Upper Pole", GlyphWW)
    val PitsofAzathoth = Area("Pits of Azathoth", GlyphWW)
    val TheWormThatGnawsintheNight = Area("The Worm That Gnaws in the Night", GlyphWW)
    val OceanBeltGuyot = Area("Ocean Belt: Guyot", Ocean)
    val LowerPole = Area("Lower Pole", GlyphWW)
    val KorvazEmbassy = Area("Korvaz Embassy", GlyphOO)
    val OceanBeltRed = Area("Ocean Belt: Red", Ocean)
    val OceanBeltOrange = Area("Ocean Belt: Orange", Ocean)
    val HaddathicResidue = Area("Haddathic Residue", GlyphOO)
    val OceanBeltYellow = Area("Ocean Belt: Yellow", Ocean)
    val SpiresofGhroth = Area("Spires of Ghroth", GlyphAA)
    val OceanBeltViolet = Area("Ocean Belt: Violet", Ocean)
    val OceanBeltBlue = Area("Ocean Belt: Blue", Ocean)
    val CityofDoom = Area("City of Doom", GlyphAA)
    val OceanBeltGreen = Area("Ocean Belt: Green", Ocean)

    val regions = $(UpperPole, PitsofAzathoth, TheWormThatGnawsintheNight, OceanBeltGuyot, LowerPole, KorvazEmbassy, OceanBeltRed, OceanBeltOrange, HaddathicResidue, OceanBeltYellow, SpiresofGhroth, OceanBeltViolet, OceanBeltBlue, CityofDoom, OceanBeltGreen)
    val nonFactionRegions = $(PitsofAzathoth, TheWormThatGnawsintheNight, OceanBeltGuyot, OceanBeltRed, OceanBeltOrange, OceanBeltViolet, OceanBeltBlue, CityofDoom)
    val west = $(UpperPole, PitsofAzathoth, TheWormThatGnawsintheNight, OceanBeltGuyot, LowerPole, KorvazEmbassy, OceanBeltRed, OceanBeltOrange, HaddathicResidue, OceanBeltYellow)
    val east = $(SpiresofGhroth, OceanBeltViolet, OceanBeltBlue, CityofDoom, OceanBeltGreen)
    // The Worm That Gnaws in the Night: the first Worm of Ghroth starts here
    override def wormStartArea : |[Region] = |(TheWormThatGnawsintheNight)

    def connected(region : Region) = region match {
        case UpperPole => $(PitsofAzathoth, KorvazEmbassy, SpiresofGhroth)
        case PitsofAzathoth => $(UpperPole, TheWormThatGnawsintheNight, KorvazEmbassy, OceanBeltRed, SpiresofGhroth, OceanBeltViolet)
        case TheWormThatGnawsintheNight => $(PitsofAzathoth, OceanBeltGuyot, OceanBeltRed, OceanBeltOrange, OceanBeltViolet, OceanBeltBlue)
        case OceanBeltGuyot => $(TheWormThatGnawsintheNight, LowerPole, OceanBeltOrange, HaddathicResidue, OceanBeltBlue, CityofDoom)
        case LowerPole => $(OceanBeltGuyot, HaddathicResidue, CityofDoom)
        case KorvazEmbassy => $(UpperPole, PitsofAzathoth, OceanBeltRed, SpiresofGhroth)
        case OceanBeltRed => $(PitsofAzathoth, TheWormThatGnawsintheNight, KorvazEmbassy, OceanBeltOrange, OceanBeltYellow)
        case OceanBeltOrange => $(TheWormThatGnawsintheNight, OceanBeltGuyot, OceanBeltRed, HaddathicResidue, OceanBeltYellow)
        case HaddathicResidue => $(OceanBeltGuyot, LowerPole, OceanBeltOrange, CityofDoom, OceanBeltGreen)
        case OceanBeltYellow => $(OceanBeltRed, OceanBeltOrange, SpiresofGhroth, OceanBeltGreen)
        case SpiresofGhroth => $(UpperPole, PitsofAzathoth, KorvazEmbassy, OceanBeltYellow, OceanBeltViolet)
        case OceanBeltViolet => $(PitsofAzathoth, TheWormThatGnawsintheNight, SpiresofGhroth, OceanBeltBlue, OceanBeltGreen)
        case OceanBeltBlue => $(TheWormThatGnawsintheNight, OceanBeltGuyot, OceanBeltViolet, CityofDoom, OceanBeltGreen)
        case CityofDoom => $(OceanBeltGuyot, LowerPole, HaddathicResidue, OceanBeltBlue)
        case OceanBeltGreen => $(HaddathicResidue, OceanBeltYellow, OceanBeltViolet, OceanBeltBlue)
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def distance(a : Region, b : Region) =
        if (a == b) 0
        else if (connected(a).contains(b)) 1
        else if (connected(a)./~(connected).contains(b)) 2
        else if (connected(a)./~(connected)./~(connected).contains(b)) 3
        else 4

    def starting(faction : Faction) = faction match {
        case GC => $(OceanBeltGreen)
        case CC => $(HaddathicResidue)
        case BG => $(SpiresofGhroth)
        case YS => $(OceanBeltYellow)
        case SL => $(KorvazEmbassy)
        case WW => $(UpperPole, LowerPole)
        case OW => regions
        // Ancients may not set up in the Worm Area
        case AN => nonFactionRegions.but(TheWormThatGnawsintheNight)
        case CS => regions
        case PRM => regions.%(_.glyph == Ocean)
        case TS => nonFactionRegions.%(_.glyph == Ocean)
        case FB => regions
        case DS => $()
        case BB => $()
        case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW)
        case DC => $()
        case FBE => regions
        case FM => regions.%(r => r.glyph == GlyphWW || r.glyph == GlyphOO)
        case SW => regions.%(_.glyph != Ocean)
        case XSS => $()
        case DGT => regions
        case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }
        case TB => $()
        case TI => $()
    }

    def gateXYO(r : Region) : (Int, Int) = r match {
        case UpperPole => (893, 80)
        case PitsofAzathoth => (863, 269)
        case TheWormThatGnawsintheNight => (887, 443)
        case OceanBeltGuyot => (857, 608)
        case LowerPole => (890, 773)
        case KorvazEmbassy => (584, 167)
        case OceanBeltRed => (581, 338)
        case OceanBeltOrange => (581, 509)
        case HaddathicResidue => (575, 686)
        case OceanBeltYellow => (287, 425)
        case SpiresofGhroth => (1175, 167)
        case OceanBeltViolet => (1175, 335)
        case OceanBeltBlue => (1178, 509)
        case CityofDoom => (1181, 686)
        case OceanBeltGreen => (1472, 422)
        case _ => throw new Error("Unknown region " + r)
    }
}

object Shaggai35 extends Board {
    val id = "shaggai35"
    val name = "Shaggai Map (4 players, 3 West + 5 East)"
    override val isShaggaiMap = true

    val UpperPole = Area("Upper Pole", GlyphWW)
    val PitsofAzathoth = Area("Pits of Azathoth", GlyphWW)
    val TheWormThatGnawsintheNight = Area("The Worm That Gnaws in the Night", GlyphWW)
    val OceanBeltGuyot = Area("Ocean Belt: Guyot", Ocean)
    val LowerPole = Area("Lower Pole", GlyphWW)
    val KorvazEmbassy = Area("Korvaz Embassy", GlyphOO)
    val OceanBeltRed = Area("Ocean Belt: Red", Ocean)
    val OceanBeltOrange = Area("Ocean Belt: Orange", Ocean)
    val HaddathicResidue = Area("Haddathic Residue", GlyphOO)
    val OceanBeltYellow = Area("Ocean Belt: Yellow", Ocean)
    val Mondegreen = Area("Mondegreen", GlyphAA)
    val OceanBeltViolet = Area("Ocean Belt: Violet", Ocean)
    val OceanBeltBlue = Area("Ocean Belt: Blue", Ocean)
    val NurseryWarrens = Area("Nursery Warrens", GlyphAA)
    val Gaffely = Area("Gaffely", GlyphAA)
    val OceanBeltIndigo = Area("Ocean Belt: Indigo", Ocean)
    val TheDord = Area("The Dord", GlyphAA)
    val CityofDoom = Area("City of Doom", GlyphAA)
    val SpiresofGhroth = Area("Spires of Ghroth", GlyphAA)
    val OceanBeltGreen = Area("Ocean Belt: Green", Ocean)

    val regions = $(UpperPole, PitsofAzathoth, TheWormThatGnawsintheNight, OceanBeltGuyot, LowerPole, KorvazEmbassy, OceanBeltRed, OceanBeltOrange, HaddathicResidue, OceanBeltYellow, Mondegreen, OceanBeltViolet, OceanBeltBlue, NurseryWarrens, Gaffely, OceanBeltIndigo, TheDord, CityofDoom, SpiresofGhroth, OceanBeltGreen)
    val nonFactionRegions = $(PitsofAzathoth, TheWormThatGnawsintheNight, OceanBeltGuyot, OceanBeltRed, OceanBeltOrange, Mondegreen, OceanBeltViolet, OceanBeltBlue, NurseryWarrens, OceanBeltIndigo, TheDord, CityofDoom, SpiresofGhroth)
    val west = $(PitsofAzathoth, TheWormThatGnawsintheNight, OceanBeltGuyot, LowerPole, KorvazEmbassy, OceanBeltRed, OceanBeltOrange, HaddathicResidue, OceanBeltYellow)
    val east = $(UpperPole, Mondegreen, OceanBeltViolet, OceanBeltBlue, NurseryWarrens, Gaffely, OceanBeltIndigo, TheDord, CityofDoom, SpiresofGhroth, OceanBeltGreen)
    // The Worm That Gnaws in the Night: the first Worm of Ghroth starts here
    override def wormStartArea : |[Region] = |(TheWormThatGnawsintheNight)

    def connected(region : Region) = region match {
        case UpperPole => $(PitsofAzathoth, KorvazEmbassy, Mondegreen)
        case PitsofAzathoth => $(UpperPole, TheWormThatGnawsintheNight, KorvazEmbassy, OceanBeltRed, Mondegreen, OceanBeltViolet)
        case TheWormThatGnawsintheNight => $(PitsofAzathoth, OceanBeltGuyot, OceanBeltRed, OceanBeltOrange, OceanBeltViolet, OceanBeltBlue)
        case OceanBeltGuyot => $(TheWormThatGnawsintheNight, LowerPole, OceanBeltOrange, HaddathicResidue, OceanBeltBlue, NurseryWarrens)
        case LowerPole => $(OceanBeltGuyot, HaddathicResidue, NurseryWarrens)
        case KorvazEmbassy => $(UpperPole, PitsofAzathoth, OceanBeltRed, SpiresofGhroth)
        case OceanBeltRed => $(PitsofAzathoth, TheWormThatGnawsintheNight, KorvazEmbassy, OceanBeltOrange, OceanBeltYellow)
        case OceanBeltOrange => $(TheWormThatGnawsintheNight, OceanBeltGuyot, OceanBeltRed, HaddathicResidue, OceanBeltYellow)
        case HaddathicResidue => $(OceanBeltGuyot, LowerPole, OceanBeltOrange, CityofDoom, OceanBeltGreen)
        case OceanBeltYellow => $(OceanBeltRed, OceanBeltOrange, SpiresofGhroth, OceanBeltGreen)
        case Mondegreen => $(UpperPole, PitsofAzathoth, OceanBeltViolet, Gaffely)
        case OceanBeltViolet => $(PitsofAzathoth, TheWormThatGnawsintheNight, Mondegreen, OceanBeltBlue, Gaffely, OceanBeltIndigo)
        case OceanBeltBlue => $(TheWormThatGnawsintheNight, OceanBeltGuyot, OceanBeltViolet, NurseryWarrens, OceanBeltIndigo, TheDord)
        case NurseryWarrens => $(OceanBeltGuyot, LowerPole, OceanBeltBlue, TheDord, CityofDoom)
        case Gaffely => $(Mondegreen, OceanBeltViolet, OceanBeltIndigo, SpiresofGhroth)
        case OceanBeltIndigo => $(OceanBeltViolet, OceanBeltBlue, Gaffely, TheDord, SpiresofGhroth, OceanBeltGreen)
        case TheDord => $(OceanBeltBlue, NurseryWarrens, OceanBeltIndigo, CityofDoom, OceanBeltGreen)
        case CityofDoom => $(HaddathicResidue, NurseryWarrens, TheDord)
        case SpiresofGhroth => $(KorvazEmbassy, OceanBeltYellow, Gaffely, OceanBeltIndigo, OceanBeltGreen)
        case OceanBeltGreen => $(HaddathicResidue, OceanBeltYellow, OceanBeltIndigo, TheDord, SpiresofGhroth)
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def distance(a : Region, b : Region) =
        if (a == b) 0
        else if (connected(a).contains(b)) 1
        else if (connected(a)./~(connected).contains(b)) 2
        else if (connected(a)./~(connected)./~(connected).contains(b)) 3
        else 4

    def starting(faction : Faction) = faction match {
        case GC => $(OceanBeltGreen)
        case CC => $(HaddathicResidue)
        case BG => $(Gaffely)
        case YS => $(OceanBeltYellow)
        case SL => $(KorvazEmbassy)
        case WW => $(UpperPole, LowerPole)
        case OW => regions
        // Ancients may not set up in the Worm Area
        case AN => nonFactionRegions.but(TheWormThatGnawsintheNight)
        case CS => regions
        case PRM => regions.%(_.glyph == Ocean)
        case TS => nonFactionRegions.%(_.glyph == Ocean)
        case FB => regions
        case DS => $()
        case BB => $()
        case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW)
        case DC => $()
        case FBE => regions
        case FM => regions.%(r => r.glyph == GlyphWW || r.glyph == GlyphOO)
        case SW => regions.%(_.glyph != Ocean)
        case XSS => $()
        case DGT => regions
        case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }
        case TB => $()
        case TI => $()
    }

    def gateXYO(r : Region) : (Int, Int) = r match {
        case UpperPole => (896, 83)
        case PitsofAzathoth => (863, 275)
        case TheWormThatGnawsintheNight => (863, 464)
        case OceanBeltGuyot => (863, 605)
        case LowerPole => (890, 770)
        case KorvazEmbassy => (584, 167)
        case OceanBeltRed => (581, 338)
        case OceanBeltOrange => (581, 509)
        case HaddathicResidue => (575, 686)
        case OceanBeltYellow => (287, 425)
        case Mondegreen => (1100, 170)
        case OceanBeltViolet => (1091, 350)
        case OceanBeltBlue => (1100, 521)
        case NurseryWarrens => (1100, 695)
        case Gaffely => (1316, 260)
        case OceanBeltIndigo => (1313, 437)
        case TheDord => (1313, 602)
        case CityofDoom => (1307, 773)
        case SpiresofGhroth => (1532, 347)
        case OceanBeltGreen => (1517, 527)
        case _ => throw new Error("Unknown region " + r)
    }
}

object Shaggai53 extends Board {
    val id = "shaggai53"
    val name = "Shaggai Map (4 players, 5 West + 3 East)"
    override val isShaggaiMap = true

    val UpperPole = Area("Upper Pole", GlyphWW)
    val PitsofAzathoth = Area("Pits of Azathoth", GlyphWW)
    val TheWormThatGnawsintheNight = Area("The Worm That Gnaws in the Night", GlyphWW)
    val OceanBeltGuyot = Area("Ocean Belt: Guyot", Ocean)
    val LowerPole = Area("Lower Pole", GlyphAA)
    val KorvazEmbassy = Area("Korvaz Embassy", GlyphOO)
    val MoonLadder = Area("Moon Ladder", GlyphWW)
    val OceanBeltTheBoil = Area("Ocean Belt: The Boil", Ocean)
    val Fthag = Area("Fthag", GlyphAA)
    val OceanBeltYellow = Area("Ocean Belt: Yellow", Ocean)
    val HaddathicResidue = Area("Haddathic Residue", GlyphOO)
    val PainEmporium = Area("Pain Emporium", GlyphWW)
    val OceanBeltRed = Area("Ocean Belt: Red", Ocean)
    val OceanBeltOrange = Area("Ocean Belt: Orange", Ocean)
    val MagmaPools = Area("Magma Pools", GlyphAA)
    val SpiresofGhroth = Area("Spires of Ghroth", GlyphAA)
    val OceanBeltViolet = Area("Ocean Belt: Violet", Ocean)
    val OceanBeltBlue = Area("Ocean Belt: Blue", Ocean)
    val CityofDoom = Area("City of Doom", GlyphAA)
    val OceanBeltGreen = Area("Ocean Belt: Green", Ocean)

    val regions = $(UpperPole, PitsofAzathoth, TheWormThatGnawsintheNight, OceanBeltGuyot, LowerPole, KorvazEmbassy, MoonLadder, OceanBeltTheBoil, Fthag, OceanBeltYellow, HaddathicResidue, PainEmporium, OceanBeltRed, OceanBeltOrange, MagmaPools, SpiresofGhroth, OceanBeltViolet, OceanBeltBlue, CityofDoom, OceanBeltGreen)
    val nonFactionRegions = $(PitsofAzathoth, TheWormThatGnawsintheNight, OceanBeltGuyot, MoonLadder, OceanBeltTheBoil, HaddathicResidue, PainEmporium, OceanBeltRed, OceanBeltOrange, MagmaPools, OceanBeltViolet, OceanBeltBlue, CityofDoom)
    val west = $(KorvazEmbassy, MoonLadder, OceanBeltTheBoil, Fthag, OceanBeltYellow, HaddathicResidue, PainEmporium, OceanBeltRed, OceanBeltOrange, MagmaPools)
    val east = $(UpperPole, PitsofAzathoth, TheWormThatGnawsintheNight, OceanBeltGuyot, LowerPole, SpiresofGhroth, OceanBeltViolet, OceanBeltBlue, CityofDoom, OceanBeltGreen)
    // The Worm That Gnaws in the Night: the first Worm of Ghroth starts here
    override def wormStartArea : |[Region] = |(TheWormThatGnawsintheNight)

    def connected(region : Region) = region match {
        case UpperPole => $(PitsofAzathoth, PainEmporium, SpiresofGhroth)
        case PitsofAzathoth => $(UpperPole, TheWormThatGnawsintheNight, PainEmporium, OceanBeltRed, SpiresofGhroth, OceanBeltViolet)
        case TheWormThatGnawsintheNight => $(PitsofAzathoth, OceanBeltGuyot, OceanBeltRed, OceanBeltOrange, OceanBeltViolet, OceanBeltBlue)
        case OceanBeltGuyot => $(TheWormThatGnawsintheNight, LowerPole, OceanBeltOrange, MagmaPools, OceanBeltBlue, CityofDoom)
        case LowerPole => $(OceanBeltGuyot, MagmaPools, CityofDoom)
        case KorvazEmbassy => $(MoonLadder, PainEmporium, SpiresofGhroth)
        case MoonLadder => $(KorvazEmbassy, OceanBeltTheBoil, OceanBeltYellow, PainEmporium, OceanBeltRed)
        case OceanBeltTheBoil => $(MoonLadder, Fthag, OceanBeltYellow, HaddathicResidue, OceanBeltRed, OceanBeltOrange)
        case Fthag => $(OceanBeltTheBoil, HaddathicResidue, OceanBeltOrange, MagmaPools)
        case OceanBeltYellow => $(MoonLadder, OceanBeltTheBoil, HaddathicResidue, SpiresofGhroth, OceanBeltGreen)
        case HaddathicResidue => $(OceanBeltTheBoil, Fthag, OceanBeltYellow, CityofDoom, OceanBeltGreen)
        case PainEmporium => $(UpperPole, PitsofAzathoth, KorvazEmbassy, MoonLadder, OceanBeltRed)
        case OceanBeltRed => $(PitsofAzathoth, TheWormThatGnawsintheNight, MoonLadder, OceanBeltTheBoil, PainEmporium, OceanBeltOrange)
        case OceanBeltOrange => $(TheWormThatGnawsintheNight, OceanBeltGuyot, OceanBeltTheBoil, Fthag, OceanBeltRed, MagmaPools)
        case MagmaPools => $(OceanBeltGuyot, LowerPole, Fthag, OceanBeltOrange)
        case SpiresofGhroth => $(UpperPole, PitsofAzathoth, KorvazEmbassy, OceanBeltYellow, OceanBeltViolet)
        case OceanBeltViolet => $(PitsofAzathoth, TheWormThatGnawsintheNight, SpiresofGhroth, OceanBeltBlue, OceanBeltGreen)
        case OceanBeltBlue => $(TheWormThatGnawsintheNight, OceanBeltGuyot, OceanBeltViolet, CityofDoom, OceanBeltGreen)
        case CityofDoom => $(OceanBeltGuyot, LowerPole, HaddathicResidue, OceanBeltBlue)
        case OceanBeltGreen => $(OceanBeltYellow, HaddathicResidue, OceanBeltViolet, OceanBeltBlue)
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def distance(a : Region, b : Region) =
        if (a == b) 0
        else if (connected(a).contains(b)) 1
        else if (connected(a)./~(connected).contains(b)) 2
        else if (connected(a)./~(connected)./~(connected).contains(b)) 3
        else 4

    def starting(faction : Faction) = faction match {
        case GC => $(OceanBeltGreen)
        case CC => $(Fthag)
        case BG => $(SpiresofGhroth)
        case YS => $(OceanBeltYellow)
        case SL => $(KorvazEmbassy)
        case WW => $(UpperPole, LowerPole)
        case OW => regions
        // Ancients may not set up in the Worm Area
        case AN => nonFactionRegions.but(TheWormThatGnawsintheNight)
        case CS => regions
        case PRM => regions.%(_.glyph == Ocean)
        case TS => nonFactionRegions.%(_.glyph == Ocean)
        case FB => regions
        case DS => $()
        case BB => $()
        case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW)
        case DC => $()
        case FBE => regions
        case FM => regions.%(r => r.glyph == GlyphWW || r.glyph == GlyphOO)
        case SW => regions.%(_.glyph != Ocean)
        case XSS => $()
        case DGT => regions
        case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }
        case TB => $()
        case TI => $()
    }

    def gateXYO(r : Region) : (Int, Int) = r match {
        case UpperPole => (902, 89)
        case PitsofAzathoth => (917, 254)
        case TheWormThatGnawsintheNight => (914, 425)
        case OceanBeltGuyot => (923, 596)
        case LowerPole => (896, 779)
        case KorvazEmbassy => (485, 92)
        case MoonLadder => (482, 251)
        case OceanBeltTheBoil => (482, 434)
        case Fthag => (497, 596)
        case OceanBeltYellow => (287, 359)
        case HaddathicResidue => (275, 515)
        case PainEmporium => (698, 167)
        case OceanBeltRed => (698, 341)
        case OceanBeltOrange => (698, 524)
        case MagmaPools => (695, 683)
        case SpiresofGhroth => (1175, 167)
        case OceanBeltViolet => (1175, 335)
        case OceanBeltBlue => (1178, 509)
        case CityofDoom => (1181, 686)
        case OceanBeltGreen => (1472, 422)
        case _ => throw new Error("Unknown region " + r)
    }
}

object Shaggai55 extends Board {
    val id = "shaggai55"
    val name = "Shaggai Map (5 players)"
    override val isShaggaiMap = true

    val UpperPole = Area("Upper Pole", GlyphWW)
    val PitsofAzathoth = Area("Pits of Azathoth", GlyphWW)
    val TheWormThatGnawsintheNight = Area("The Worm That Gnaws in the Night", GlyphWW)
    val OceanBeltGuyot = Area("Ocean Belt: Guyot", Ocean)
    val LowerPole = Area("Lower Pole", GlyphAA)
    val KorvazEmbassy = Area("Korvaz Embassy", GlyphOO)
    val MoonLadder = Area("Moon Ladder", GlyphWW)
    val OceanBeltTheBoil = Area("Ocean Belt: The Boil", Ocean)
    val Fthag = Area("Fthag", GlyphAA)
    val OceanBeltYellow = Area("Ocean Belt: Yellow", Ocean)
    val HaddathicResidue = Area("Haddathic Residue", GlyphOO)
    val PainEmporium = Area("Pain Emporium", GlyphWW)
    val OceanBeltRed = Area("Ocean Belt: Red", Ocean)
    val OceanBeltOrange = Area("Ocean Belt: Orange", Ocean)
    val MagmaPools = Area("Magma Pools", GlyphAA)
    val Mondegreen = Area("Mondegreen", GlyphAA)
    val OceanBeltViolet = Area("Ocean Belt: Violet", Ocean)
    val OceanBeltBlue = Area("Ocean Belt: Blue", Ocean)
    val NurseryWarrens = Area("Nursery Warrens", GlyphAA)
    val Gaffely = Area("Gaffely", GlyphAA)
    val OceanBeltIndigo = Area("Ocean Belt: Indigo", Ocean)
    val TheDord = Area("The Dord", GlyphAA)
    val CityofDoom = Area("City of Doom", GlyphAA)
    val SpiresofGhroth = Area("Spires of Ghroth", GlyphAA)
    val OceanBeltGreen = Area("Ocean Belt: Green", Ocean)

    val regions = $(UpperPole, PitsofAzathoth, TheWormThatGnawsintheNight, OceanBeltGuyot, LowerPole, KorvazEmbassy, MoonLadder, OceanBeltTheBoil, Fthag, OceanBeltYellow, HaddathicResidue, PainEmporium, OceanBeltRed, OceanBeltOrange, MagmaPools, Mondegreen, OceanBeltViolet, OceanBeltBlue, NurseryWarrens, Gaffely, OceanBeltIndigo, TheDord, CityofDoom, SpiresofGhroth, OceanBeltGreen)
    val nonFactionRegions = $(PitsofAzathoth, TheWormThatGnawsintheNight, OceanBeltGuyot, MoonLadder, OceanBeltTheBoil, HaddathicResidue, PainEmporium, OceanBeltRed, OceanBeltOrange, MagmaPools, Mondegreen, OceanBeltViolet, OceanBeltBlue, NurseryWarrens, OceanBeltIndigo, TheDord, CityofDoom, SpiresofGhroth)
    val west = $(OceanBeltGuyot, KorvazEmbassy, MoonLadder, OceanBeltTheBoil, Fthag, OceanBeltYellow, HaddathicResidue, PainEmporium, OceanBeltRed, OceanBeltOrange, MagmaPools)
    val east = $(UpperPole, PitsofAzathoth, TheWormThatGnawsintheNight, LowerPole, Mondegreen, OceanBeltViolet, OceanBeltBlue, NurseryWarrens, Gaffely, OceanBeltIndigo, TheDord, CityofDoom, SpiresofGhroth, OceanBeltGreen)
    // The Worm That Gnaws in the Night: the first Worm of Ghroth starts here
    override def wormStartArea : |[Region] = |(TheWormThatGnawsintheNight)

    def connected(region : Region) = region match {
        case UpperPole => $(PitsofAzathoth, PainEmporium, Mondegreen)
        case PitsofAzathoth => $(UpperPole, TheWormThatGnawsintheNight, PainEmporium, OceanBeltRed, Mondegreen, OceanBeltViolet)
        case TheWormThatGnawsintheNight => $(PitsofAzathoth, OceanBeltGuyot, OceanBeltRed, OceanBeltOrange, OceanBeltViolet, OceanBeltBlue)
        case OceanBeltGuyot => $(TheWormThatGnawsintheNight, LowerPole, OceanBeltOrange, MagmaPools, OceanBeltBlue, NurseryWarrens)
        case LowerPole => $(OceanBeltGuyot, MagmaPools, NurseryWarrens)
        case KorvazEmbassy => $(MoonLadder, PainEmporium, SpiresofGhroth)
        case MoonLadder => $(KorvazEmbassy, OceanBeltTheBoil, OceanBeltYellow, PainEmporium, OceanBeltRed)
        case OceanBeltTheBoil => $(MoonLadder, Fthag, OceanBeltYellow, HaddathicResidue, OceanBeltRed, OceanBeltOrange)
        case Fthag => $(OceanBeltTheBoil, HaddathicResidue, OceanBeltOrange, MagmaPools)
        case OceanBeltYellow => $(MoonLadder, OceanBeltTheBoil, HaddathicResidue, SpiresofGhroth, OceanBeltGreen)
        case HaddathicResidue => $(OceanBeltTheBoil, Fthag, OceanBeltYellow, CityofDoom, OceanBeltGreen)
        case PainEmporium => $(UpperPole, PitsofAzathoth, KorvazEmbassy, MoonLadder, OceanBeltRed)
        case OceanBeltRed => $(PitsofAzathoth, TheWormThatGnawsintheNight, MoonLadder, OceanBeltTheBoil, PainEmporium, OceanBeltOrange)
        case OceanBeltOrange => $(TheWormThatGnawsintheNight, OceanBeltGuyot, OceanBeltTheBoil, Fthag, OceanBeltRed, MagmaPools)
        case MagmaPools => $(OceanBeltGuyot, LowerPole, Fthag, OceanBeltOrange)
        case Mondegreen => $(UpperPole, PitsofAzathoth, OceanBeltViolet, Gaffely)
        case OceanBeltViolet => $(PitsofAzathoth, TheWormThatGnawsintheNight, Mondegreen, OceanBeltBlue, Gaffely, OceanBeltIndigo)
        case OceanBeltBlue => $(TheWormThatGnawsintheNight, OceanBeltGuyot, OceanBeltViolet, NurseryWarrens, OceanBeltIndigo, TheDord)
        case NurseryWarrens => $(OceanBeltGuyot, LowerPole, OceanBeltBlue, TheDord, CityofDoom)
        case Gaffely => $(Mondegreen, OceanBeltViolet, OceanBeltIndigo, SpiresofGhroth)
        case OceanBeltIndigo => $(OceanBeltViolet, OceanBeltBlue, Gaffely, TheDord, SpiresofGhroth, OceanBeltGreen)
        case TheDord => $(OceanBeltBlue, NurseryWarrens, OceanBeltIndigo, CityofDoom, OceanBeltGreen)
        case CityofDoom => $(HaddathicResidue, NurseryWarrens, TheDord)
        case SpiresofGhroth => $(KorvazEmbassy, OceanBeltYellow, Gaffely, OceanBeltIndigo, OceanBeltGreen)
        case OceanBeltGreen => $(OceanBeltYellow, HaddathicResidue, OceanBeltIndigo, TheDord, SpiresofGhroth)
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def distance(a : Region, b : Region) =
        if (a == b) 0
        else if (connected(a).contains(b)) 1
        else if (connected(a)./~(connected).contains(b)) 2
        else if (connected(a)./~(connected)./~(connected).contains(b)) 3
        else 4

    def starting(faction : Faction) = faction match {
        case GC => $(OceanBeltGreen)
        case CC => $(Fthag)
        case BG => $(Gaffely)
        case YS => $(OceanBeltYellow)
        case SL => $(KorvazEmbassy)
        case WW => $(UpperPole, LowerPole)
        case OW => regions
        // Ancients may not set up in the Worm Area
        case AN => nonFactionRegions.but(TheWormThatGnawsintheNight)
        case CS => regions
        case PRM => regions.%(_.glyph == Ocean)
        case TS => nonFactionRegions.%(_.glyph == Ocean)
        case FB => regions
        case DS => $()
        case BB => $()
        case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW)
        case DC => $()
        case FBE => regions
        case FM => regions.%(r => r.glyph == GlyphWW || r.glyph == GlyphOO)
        case SW => regions.%(_.glyph != Ocean)
        case XSS => $()
        case DGT => regions
        case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }
        case TB => $()
        case TI => $()
    }

    def gateXYO(r : Region) : (Int, Int) = r match {
        case UpperPole => (902, 89)
        case PitsofAzathoth => (920, 212)
        case TheWormThatGnawsintheNight => (962, 425)
        case OceanBeltGuyot => (845, 632)
        case LowerPole => (896, 779)
        case KorvazEmbassy => (485, 92)
        case MoonLadder => (482, 251)
        case OceanBeltTheBoil => (482, 434)
        case Fthag => (497, 596)
        case OceanBeltYellow => (287, 359)
        case HaddathicResidue => (275, 515)
        case PainEmporium => (698, 167)
        case OceanBeltRed => (698, 341)
        case OceanBeltOrange => (698, 524)
        case MagmaPools => (695, 683)
        case Mondegreen => (1100, 170)
        case OceanBeltViolet => (1091, 350)
        case OceanBeltBlue => (1100, 521)
        case NurseryWarrens => (1100, 695)
        case Gaffely => (1316, 260)
        case OceanBeltIndigo => (1313, 437)
        case TheDord => (1313, 602)
        case CityofDoom => (1307, 773)
        case SpiresofGhroth => (1532, 347)
        case OceanBeltGreen => (1517, 527)
        case _ => throw new Error("Unknown region " + r)
    }
}

object ShaggaiRegionPalette {
    private[cws] val byBoard : Map[String, Map[Region, Int]] = {
        val shaggai33 = {
            import Shaggai33._
            Map[Region, Int](
                UpperPole -> 0x142c4c,
                PitsofAzathoth -> 0x1c5494,
                TheWormThatGnawsintheNight -> 0x247cdc,
                OceanBeltGuyot -> 0x2ca43c,
                LowerPole -> 0x34cc84,
                KorvazEmbassy -> 0x3cf4cc,
                OceanBeltRed -> 0x44342c,
                OceanBeltOrange -> 0x4c5c74,
                HaddathicResidue -> 0x5484bc,
                OceanBeltYellow -> 0x5cac1c,
                SpiresofGhroth -> 0x64d464,
                OceanBeltViolet -> 0x6c14ac,
                OceanBeltBlue -> 0x743cf4,
                CityofDoom -> 0x7c6454,
                OceanBeltGreen -> 0x848c9c
            )
        }
        val shaggai35 = {
            import Shaggai35._
            Map[Region, Int](
                UpperPole -> 0x142c4c,
                PitsofAzathoth -> 0x1c5494,
                TheWormThatGnawsintheNight -> 0x247cdc,
                OceanBeltGuyot -> 0x2ca43c,
                LowerPole -> 0x34cc84,
                KorvazEmbassy -> 0x3cf4cc,
                OceanBeltRed -> 0x44342c,
                OceanBeltOrange -> 0x4c5c74,
                HaddathicResidue -> 0x5484bc,
                OceanBeltYellow -> 0x5cac1c,
                Mondegreen -> 0x8cb4e4,
                OceanBeltViolet -> 0x6c14ac,
                OceanBeltBlue -> 0x743cf4,
                NurseryWarrens -> 0x94dc44,
                Gaffely -> 0x9c1c8c,
                OceanBeltIndigo -> 0xa444d4,
                TheDord -> 0xac6c34,
                CityofDoom -> 0x7c6454,
                SpiresofGhroth -> 0x64d464,
                OceanBeltGreen -> 0x848c9c
            )
        }
        val shaggai53 = {
            import Shaggai53._
            Map[Region, Int](
                UpperPole -> 0x142c4c,
                PitsofAzathoth -> 0x1c5494,
                TheWormThatGnawsintheNight -> 0x247cdc,
                OceanBeltGuyot -> 0x2ca43c,
                LowerPole -> 0x34cc84,
                KorvazEmbassy -> 0x3cf4cc,
                MoonLadder -> 0xb4947c,
                OceanBeltTheBoil -> 0xbcbcc4,
                Fthag -> 0xc4e424,
                OceanBeltYellow -> 0x5cac1c,
                HaddathicResidue -> 0x5484bc,
                PainEmporium -> 0xcc246c,
                OceanBeltRed -> 0x44342c,
                OceanBeltOrange -> 0x4c5c74,
                MagmaPools -> 0xd44cb4,
                SpiresofGhroth -> 0x64d464,
                OceanBeltViolet -> 0x6c14ac,
                OceanBeltBlue -> 0x743cf4,
                CityofDoom -> 0x7c6454,
                OceanBeltGreen -> 0x848c9c
            )
        }
        val shaggai55 = {
            import Shaggai55._
            Map[Region, Int](
                UpperPole -> 0x142c4c,
                PitsofAzathoth -> 0x1c5494,
                TheWormThatGnawsintheNight -> 0x247cdc,
                OceanBeltGuyot -> 0x2ca43c,
                LowerPole -> 0x34cc84,
                KorvazEmbassy -> 0x3cf4cc,
                MoonLadder -> 0xb4947c,
                OceanBeltTheBoil -> 0xbcbcc4,
                Fthag -> 0xc4e424,
                OceanBeltYellow -> 0x5cac1c,
                HaddathicResidue -> 0x5484bc,
                PainEmporium -> 0xcc246c,
                OceanBeltRed -> 0x44342c,
                OceanBeltOrange -> 0x4c5c74,
                MagmaPools -> 0xd44cb4,
                Mondegreen -> 0x8cb4e4,
                OceanBeltViolet -> 0x6c14ac,
                OceanBeltBlue -> 0x743cf4,
                NurseryWarrens -> 0x94dc44,
                Gaffely -> 0x9c1c8c,
                OceanBeltIndigo -> 0xa444d4,
                TheDord -> 0xac6c34,
                CityofDoom -> 0x7c6454,
                SpiresofGhroth -> 0x64d464,
                OceanBeltGreen -> 0x848c9c
            )
        }
        Map(
            "shaggai33" -> shaggai33,
            "shaggai35" -> shaggai35,
            "shaggai53" -> shaggai53,
            "shaggai55" -> shaggai55
        )
    }
    def get(boardId : String, r : Region) : Option[Int] =
        byBoard.get(boardId).flatMap(_.get(r))
}

object YuggothRegionPalette {
    private[cws] val byBoard : Map[String, Map[Region, Int]] = {
        val yuggoth3 = {
            import Yuggoth3._
            Map[Region, Int](
                SporeBadlands -> 0x733b25,
                ToxinDisposal -> 0x956b2b,
                WestSlimeSea -> 0xb886b2,
                SlimeSeaOverlook -> 0x94512f,
                EastSlimeSea -> 0xc2525e,
                Laboratory -> 0x485241,
                OxygenSea -> 0x71b9e3,
                RadiationWastes -> 0xcb5b23,
                PolarSea -> 0xdbcd8d,
                MethaneSea -> 0xa7c067,
                TheTwinDesolations -> 0x555627,
                AmmoniaSea -> 0xc9cf55,
                GreenPyramidSlopes -> 0x4c9532,
                TheWatchersPostern -> 0x27421b,
                NitrogenSea -> 0x80b4ae
            )
        }
        val yuggoth35 = {
            import Yuggoth4a._
            Map[Region, Int](
                SporeBadlands -> 0x733b25,
                ToxinDisposal -> 0x956b2b,
                WestSlimeSea -> 0xb886b2,
                SlimeSeaOverlook -> 0x94512f,
                EastSlimeSea -> 0xc2525e,
                Laboratory -> 0x485241,
                OxygenSea -> 0x71b9e3,
                RadiationWastes -> 0xcb5b23,
                PolarSea -> 0xdbcd8d,
                MethaneSea -> 0xa7c067,
                DesolationofXax -> 0x805719,
                DesolationofKnath -> 0x555627,
                GhooricZone -> 0x794820,
                AmmoniaSea -> 0xc9cf55,
                PyramidEmeraldSlope -> 0x4c9532,
                PyramidMalachiteSlope -> 0x84b434,
                PyramidPainiteSlope -> 0x1e5a24,
                TheWatchersPostern -> 0x27421b,
                NitrogenSea -> 0x80b4ae
            )
        }
        val yuggoth53 = {
            import Yuggoth4b._
            Map[Region, Int](
                SporeBadlands -> 0x733b25,
                ToxinDisposal -> 0x956b2b,
                WestSlimeSea -> 0xb886b2,
                SlimeSeaOverlook -> 0x94512f,
                NorthSlimeSea -> 0xc2525e,
                SouthSlimeSea -> 0x65718e,
                Laboratory -> 0x485241,
                OxygenSea -> 0x71b9e3,
                RadiationWastes -> 0x743c25,
                TheTindalosSteppes -> 0x5e552f,
                TheEmptiness -> 0xcb5b23,
                PolarSea -> 0xdbcd8d,
                MethaneSea -> 0xa7c067,
                TheTwinDesolations -> 0x555627,
                AmmoniaSea -> 0xc9cf55,
                GreenPyramidSlopes -> 0x4c9532,
                TheWatchersPostern -> 0x27421b,
                NitrogenSea -> 0x80b4ae
            )
        }
        val yuggoth5 = {
            import Yuggoth5._
            Map[Region, Int](
                SporeBadlands -> 0x733b25,
                ToxinDisposal -> 0x956b2b,
                WestSlimeSea -> 0xb886b2,
                SlimeSeaOverlook -> 0x94512f,
                NorthSlimeSea -> 0xc2525e,
                SouthSlimeSea -> 0x65718e,
                Laboratory -> 0x485241,
                OxygenSea -> 0x71b9e3,
                RadiationWastes -> 0x743c25,
                TheTindalosSteppes -> 0x5e552f,
                TheEmptiness -> 0xcb5b23,
                PolarSea -> 0xdbcd8d,
                MethaneSea -> 0xa7c067,
                DesolationofXax -> 0x805719,
                DesolationofKnath -> 0x555627,
                GhooricZone -> 0x794820,
                AmmoniaSea -> 0xc9cf55,
                PyramidEmeraldSlope -> 0x4c9532,
                PyramidMalachiteSlope -> 0x84b434,
                PyramidPainiteSlope -> 0x1e5a24,
                TheWatchersPostern -> 0x27421b,
                NitrogenSea -> 0x80b4ae
            )
        }
        Map(
            "yuggoth3" -> yuggoth3,
            "yuggoth35" -> yuggoth35,
            "yuggoth53" -> yuggoth53,
            "yuggoth5" -> yuggoth5,
        )
    }
    def get(boardId : String, r : Region) : Option[Int] =
        byBoard.get(boardId).flatMap(_.get(r))
}

// ── DREAMLANDS MAP (generated by map-build/tools/gen-scala.mjs) ──
// Steps along connected(), Tunnels included (the greatest distance is 5 on the 53 and 55 boards)
object DreamlandsDistance {
    def apply(board : Board, a : Region, b : Region) : Int = {
        var seen : $[Region] = $(a)
        var front : $[Region] = $(a)
        var n = 0
        while (front.any && !seen.has(b)) {
            n += 1
            front = front./~(board.connected).distinct.diff(seen)
            seen = seen ++ front
        }
        if (seen.has(b)) n else 99
    }
}

// Centres of the printed A-D tunnel marks, in pixels of each 895 x 895 half. Gates and Units are kept off them.
object DreamlandsTunnelMarks {
    type Marks = $[(Int, Int)]
    val Underworld3 : Marks = $((211, 564), (771, 170), (565, 284), (604, 600))
    val Underworld5 : Marks = $((65, 85), (760, 146), (185, 144), (595, 595))
    val Surface3 : Marks = $((321, 561), (369, 107), (408, 652), (738, 725))
    val Surface5 : Marks = $((317, 546), (366, 103), (422, 433), (726, 710))

    // Landscape: Underworld left, Surface right. Portrait: Surface on top.
    def apply(underworld : Marks, surface : Marks, horizontal : Boolean) : Marks =
        if (horizontal)
            underworld ++ surface./{ case (x, y) => (x + 895, y) }
        else
            surface ++ underworld./{ case (x, y) => (x, y + 895) }
}

object Dreamlands33 extends Board {
    val id = "dreamlands33"
    val name = "Dreamlands Map (3 players)"
    override val isDreamlandsMap = true

    val RuinsofKaroth = Area("Ruins of Karoth", GlyphWW)
    val TowerofKoth = Area("Tower of Koth", GlyphWW)
    val FungusLakeSea = Area("Fungus Lake (Sea)", Ocean)
    val ValeofPnathSea = Area("Vale of Pnath (Sea)", Ocean)
    val PeaksofThrok = Area("Peaks of Throk", GlyphWW)
    val Mnar = Area("Mnar", GlyphOO)
    val Leng = Area("Leng", GlyphAA)
    val CerenarianSea = Area("Cerenarian Sea", Ocean)
    val SeaofDawn = Area("Sea of Dawn", Ocean)
    val Celephais = Area("Celephais", GlyphAA)
    val EnchantedWoods = Area("Enchanted Woods", GlyphOO)
    val SunkenCitySea = Area("Sunken City (Sea)", Ocean)
    val MtNgranek = Area("Mt. Ngranek", GlyphAA)
    val SouthernSea = Area("Southern Sea", Ocean)
    val Zura = Area("Zura", GlyphOO)

    val regions = $(RuinsofKaroth, TowerofKoth, FungusLakeSea, ValeofPnathSea, PeaksofThrok, Mnar, Leng, CerenarianSea, SeaofDawn, Celephais, EnchantedWoods, SunkenCitySea, MtNgranek, SouthernSea, Zura)
    val nonFactionRegions = $(RuinsofKaroth, FungusLakeSea, ValeofPnathSea, Leng, CerenarianSea, EnchantedWoods, SunkenCitySea, SouthernSea)
    val west = $(RuinsofKaroth, TowerofKoth, FungusLakeSea, ValeofPnathSea, PeaksofThrok)
    val east = $(Mnar, Leng, CerenarianSea, SeaofDawn, Celephais, EnchantedWoods, SunkenCitySea, MtNgranek, SouthernSea, Zura)
    // Citadels (die result -> Area), Underworld = west, Surface = east
    override def underworldCitadels : Map[Int, Region] = Map(1 -> RuinsofKaroth, 2 -> RuinsofKaroth, 3 -> TowerofKoth, 4 -> FungusLakeSea, 5 -> PeaksofThrok, 6 -> PeaksofThrok)
    override def surfaceCitadels : Map[Int, Region] = Map(1 -> Mnar, 2 -> Mnar, 3 -> CerenarianSea, 4 -> Celephais, 5 -> SunkenCitySea, 6 -> SunkenCitySea)
    override def bholeStartArea : |[Region] = |(ValeofPnathSea)
    // Fungus Lake (Sea) is a Sea that also has a printed thorn
    override def extraGlyphs(r : Region) : $[Glyph] = if (r == FungusLakeSea) $(GlyphWW) else $

    def connected(region : Region) = region match {
        case RuinsofKaroth => $(TowerofKoth, ValeofPnathSea, PeaksofThrok, Zura)
        case TowerofKoth => $(RuinsofKaroth, FungusLakeSea, ValeofPnathSea, EnchantedWoods)
        case FungusLakeSea => $(TowerofKoth, ValeofPnathSea, PeaksofThrok, Leng)
        case ValeofPnathSea => $(RuinsofKaroth, TowerofKoth, FungusLakeSea, PeaksofThrok)
        case PeaksofThrok => $(RuinsofKaroth, FungusLakeSea, ValeofPnathSea, MtNgranek)
        case Mnar => $(Leng, CerenarianSea, EnchantedWoods, Zura)
        case Leng => $(FungusLakeSea, Mnar, CerenarianSea, SeaofDawn)
        case CerenarianSea => $(Mnar, Leng, SeaofDawn, EnchantedWoods)
        case SeaofDawn => $(Leng, CerenarianSea, Celephais, EnchantedWoods, SunkenCitySea)
        case Celephais => $(SeaofDawn, SunkenCitySea)
        case EnchantedWoods => $(TowerofKoth, Mnar, CerenarianSea, SeaofDawn, SunkenCitySea, SouthernSea, Zura)
        case SunkenCitySea => $(SeaofDawn, Celephais, EnchantedWoods, MtNgranek, SouthernSea)
        case MtNgranek => $(PeaksofThrok, SunkenCitySea, SouthernSea)
        case SouthernSea => $(EnchantedWoods, SunkenCitySea, MtNgranek, Zura)
        case Zura => $(RuinsofKaroth, Mnar, EnchantedWoods, SouthernSea)
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def distance(a : Region, b : Region) = DreamlandsDistance(this, a, b)

    def starting(faction : Faction) = faction match {
        case GC => $(SeaofDawn)
        case CC => $(MtNgranek)
        case BG => $(Zura)
        case YS => $(Celephais)
        case SL => $(TowerofKoth)
        case WW => $(PeaksofThrok, Mnar)
        case OW => regions
        // Ancients may not set up in a Citadel Area
        case AN => nonFactionRegions.diff((underworldCitadels.values ++ surfaceCitadels.values).toList)
        case CS => regions
        case PRM => regions.%(_.glyph == Ocean)
        case TS => nonFactionRegions.%(_.glyph == Ocean)
        case FB => regions
        case DS => $()
        case BB => $()
        case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW)
        case DC => $()
        case FBE => regions
        case FM => regions.%(r => hasGlyph(r, GlyphWW) || hasGlyph(r, GlyphOO))
        case SW => regions.%(_.glyph != Ocean)
        case XSS => $()
        case DGT => regions
        case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }
        case TB => $()
        case TI => $()
    }

    def gateXYO(r : Region) : (Int, Int) = r match {
        case RuinsofKaroth => (116, 1305)
        case TowerofKoth => (320, 1011)
        case FungusLakeSea => (848, 1194)
        case ValeofPnathSea => (461, 1287)
        case PeaksofThrok => (533, 1629)
        case Mnar => (64, 293)
        case Leng => (580, 71)
        case CerenarianSea => (265, 212)
        case SeaofDawn => (544, 239)
        case Celephais => (799, 425)
        case EnchantedWoods => (451, 590)
        case SunkenCitySea => (628, 575)
        case MtNgranek => (730, 665)
        case SouthernSea => (568, 830)
        case Zura => (73, 650)
        case _ => throw new Error("Unknown region " + r)
    }

    override def tunnelMarks(horizontal : Boolean) : $[(Int, Int)] = DreamlandsTunnelMarks(DreamlandsTunnelMarks.Underworld3, DreamlandsTunnelMarks.Surface3, horizontal)

    // Landscape picture: Underworld left, Surface right (portrait: Surface on top)
    override def gateXYOHorizontal(r : Region) : (Int, Int) = {
        val (x, y) = gateXYO(r)
        if (y < 895) (x + 895, y) else (x, y - 895)
    }
}

object Dreamlands35 extends Board {
    val id = "dreamlands35"
    val name = "Dreamlands Map (4 players, 3 Underworld + 5 Surface)"
    override val isDreamlandsMap = true

    val RuinsofKaroth = Area("Ruins of Karoth", GlyphWW)
    val TowerofKoth = Area("Tower of Koth", GlyphWW)
    val FungusLakeSea = Area("Fungus Lake (Sea)", Ocean)
    val ValeofPnathSea = Area("Vale of Pnath (Sea)", Ocean)
    val PeaksofThrok = Area("Peaks of Throk", GlyphWW)
    val Olathoe = Area("Olathoë", NoGlyph)
    val Sarkomand = Area("Sarkomand", GlyphAA)
    val Leng = Area("Leng", GlyphAA)
    val CerenarianSea = Area("Cerenarian Sea", Ocean)
    val SeaofDawn = Area("Sea of Dawn", Ocean)
    val Celephais = Area("Celephais", GlyphAA)
    val Mnar = Area("Mnar", GlyphOO)
    val EnchantedWoods = Area("Enchanted Woods", GlyphOO)
    val Zak = Area("Zak", GlyphOO)
    val Zura = Area("Zura", GlyphOO)
    val SunkenCitySea = Area("Sunken City (Sea)", Ocean)
    val MtNgranek = Area("Mt. Ngranek", GlyphAA)
    val SouthernSea = Area("Southern Sea", Ocean)

    val regions = $(RuinsofKaroth, TowerofKoth, FungusLakeSea, ValeofPnathSea, PeaksofThrok, Olathoe, Sarkomand, Leng, CerenarianSea, SeaofDawn, Celephais, Mnar, EnchantedWoods, Zak, Zura, SunkenCitySea, MtNgranek, SouthernSea)
    val nonFactionRegions = $(RuinsofKaroth, FungusLakeSea, ValeofPnathSea, Sarkomand, Leng, CerenarianSea, Mnar, EnchantedWoods, Zak, SunkenCitySea, SouthernSea)
    val west = $(RuinsofKaroth, TowerofKoth, FungusLakeSea, ValeofPnathSea, PeaksofThrok)
    val east = $(Olathoe, Sarkomand, Leng, CerenarianSea, SeaofDawn, Celephais, Mnar, EnchantedWoods, Zak, Zura, SunkenCitySea, MtNgranek, SouthernSea)
    // Citadels (die result -> Area), Underworld = west, Surface = east
    override def underworldCitadels : Map[Int, Region] = Map(1 -> RuinsofKaroth, 2 -> RuinsofKaroth, 3 -> TowerofKoth, 4 -> FungusLakeSea, 5 -> PeaksofThrok, 6 -> PeaksofThrok)
    override def surfaceCitadels : Map[Int, Region] = Map(1 -> Mnar, 2 -> Mnar, 3 -> CerenarianSea, 4 -> Celephais, 5 -> SunkenCitySea, 6 -> SunkenCitySea)
    override def bholeStartArea : |[Region] = |(ValeofPnathSea)
    // Fungus Lake (Sea) is a Sea that also has a printed thorn
    override def extraGlyphs(r : Region) : $[Glyph] = if (r == FungusLakeSea) $(GlyphWW) else $

    def connected(region : Region) = region match {
        case RuinsofKaroth => $(TowerofKoth, ValeofPnathSea, PeaksofThrok, Zura)
        case TowerofKoth => $(RuinsofKaroth, FungusLakeSea, ValeofPnathSea, EnchantedWoods)
        case FungusLakeSea => $(TowerofKoth, ValeofPnathSea, PeaksofThrok, Sarkomand)
        case ValeofPnathSea => $(RuinsofKaroth, TowerofKoth, FungusLakeSea, PeaksofThrok)
        case PeaksofThrok => $(RuinsofKaroth, FungusLakeSea, ValeofPnathSea, MtNgranek)
        case Olathoe => $(Sarkomand, CerenarianSea, Mnar)
        case Sarkomand => $(FungusLakeSea, Olathoe, Leng, CerenarianSea, SeaofDawn)
        case Leng => $(Sarkomand, SeaofDawn)
        case CerenarianSea => $(Olathoe, Sarkomand, SeaofDawn, Mnar, EnchantedWoods)
        case SeaofDawn => $(Sarkomand, Leng, CerenarianSea, Celephais, EnchantedWoods, SunkenCitySea)
        case Celephais => $(SeaofDawn, SunkenCitySea)
        case Mnar => $(Olathoe, CerenarianSea, EnchantedWoods, Zak, Zura)
        case EnchantedWoods => $(TowerofKoth, CerenarianSea, SeaofDawn, Mnar, Zak, SunkenCitySea)
        case Zak => $(Mnar, EnchantedWoods, Zura, SunkenCitySea, SouthernSea)
        case Zura => $(RuinsofKaroth, Mnar, Zak, SouthernSea)
        case SunkenCitySea => $(SeaofDawn, Celephais, EnchantedWoods, Zak, MtNgranek, SouthernSea)
        case MtNgranek => $(PeaksofThrok, SunkenCitySea, SouthernSea)
        case SouthernSea => $(Zak, Zura, SunkenCitySea, MtNgranek)
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def distance(a : Region, b : Region) = DreamlandsDistance(this, a, b)

    def starting(faction : Faction) = faction match {
        case GC => $(SeaofDawn)
        case CC => $(MtNgranek)
        case BG => $(Zura)
        case YS => $(Celephais)
        case SL => $(TowerofKoth)
        case WW => $(PeaksofThrok, Olathoe)
        case OW => regions
        // Ancients may not set up in a Citadel Area
        case AN => nonFactionRegions.diff((underworldCitadels.values ++ surfaceCitadels.values).toList)
        case CS => regions
        case PRM => regions.%(_.glyph == Ocean)
        case TS => nonFactionRegions.%(_.glyph == Ocean)
        case FB => regions
        case DS => $()
        case BB => $()
        case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW)
        case DC => $()
        case FBE => regions
        case FM => regions.%(r => hasGlyph(r, GlyphWW) || hasGlyph(r, GlyphOO))
        case SW => regions.%(_.glyph != Ocean)
        case XSS => $()
        case DGT => regions
        case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }
        case TB => $()
        case TI => $()
    }

    def gateXYO(r : Region) : (Int, Int) = r match {
        case RuinsofKaroth => (116, 1305)
        case TowerofKoth => (320, 1011)
        case FungusLakeSea => (848, 1194)
        case ValeofPnathSea => (461, 1287)
        case PeaksofThrok => (533, 1629)
        case Olathoe => (49, 287)
        case Sarkomand => (403, 41)
        case Leng => (628, 56)
        case CerenarianSea => (256, 188)
        case SeaofDawn => (631, 302)
        case Celephais => (784, 416)
        case Mnar => (124, 479)
        case EnchantedWoods => (511, 416)
        case Zak => (478, 662)
        case Zura => (73, 632)
        case SunkenCitySea => (625, 572)
        case MtNgranek => (718, 641)
        case SouthernSea => (556, 824)
        case _ => throw new Error("Unknown region " + r)
    }

    override def tunnelMarks(horizontal : Boolean) : $[(Int, Int)] = DreamlandsTunnelMarks(DreamlandsTunnelMarks.Underworld3, DreamlandsTunnelMarks.Surface5, horizontal)

    // Landscape picture: Underworld left, Surface right (portrait: Surface on top)
    override def gateXYOHorizontal(r : Region) : (Int, Int) = {
        val (x, y) = gateXYO(r)
        if (y < 895) (x + 895, y) else (x, y - 895)
    }
}

object Dreamlands53 extends Board {
    val id = "dreamlands53"
    val name = "Dreamlands Map (4 players, 5 Underworld + 3 Surface)"
    override val isDreamlandsMap = true

    val RuinsofKaroth = Area("Ruins of Karoth", GlyphWW)
    val TowerofKoth = Area("Tower of Koth", GlyphWW)
    val VaultsofZin = Area("Vaults of Zin", GlyphWW)
    val PlainofGhouls = Area("Plain of Ghouls", GlyphWW)
    val ValeofPnathSea = Area("Vale of Pnath (Sea)", Ocean)
    val FungusLakeSea = Area("Fungus Lake (Sea)", Ocean)
    val SeaofPitch = Area("Sea of Pitch", Ocean)
    val VastCavern = Area("Vast Cavern", GlyphWW)
    val PeaksofThrok = Area("Peaks of Throk", GlyphWW)
    val Mnar = Area("Mnar", GlyphOO)
    val Leng = Area("Leng", GlyphAA)
    val CerenarianSea = Area("Cerenarian Sea", Ocean)
    val SeaofDawn = Area("Sea of Dawn", Ocean)
    val Celephais = Area("Celephais", GlyphAA)
    val EnchantedWoods = Area("Enchanted Woods", GlyphOO)
    val SunkenCitySea = Area("Sunken City (Sea)", Ocean)
    val MtNgranek = Area("Mt. Ngranek", GlyphAA)
    val SouthernSea = Area("Southern Sea", Ocean)
    val Zura = Area("Zura", GlyphOO)

    val regions = $(RuinsofKaroth, TowerofKoth, VaultsofZin, PlainofGhouls, ValeofPnathSea, FungusLakeSea, SeaofPitch, VastCavern, PeaksofThrok, Mnar, Leng, CerenarianSea, SeaofDawn, Celephais, EnchantedWoods, SunkenCitySea, MtNgranek, SouthernSea, Zura)
    val nonFactionRegions = $(RuinsofKaroth, VaultsofZin, PlainofGhouls, ValeofPnathSea, FungusLakeSea, SeaofPitch, VastCavern, Leng, CerenarianSea, EnchantedWoods, SunkenCitySea, SouthernSea)
    val west = $(RuinsofKaroth, TowerofKoth, VaultsofZin, PlainofGhouls, ValeofPnathSea, FungusLakeSea, SeaofPitch, VastCavern, PeaksofThrok)
    val east = $(Mnar, Leng, CerenarianSea, SeaofDawn, Celephais, EnchantedWoods, SunkenCitySea, MtNgranek, SouthernSea, Zura)
    // Citadels (die result -> Area), Underworld = west, Surface = east
    override def underworldCitadels : Map[Int, Region] = Map(1 -> SeaofPitch, 2 -> SeaofPitch, 3 -> VaultsofZin, 4 -> FungusLakeSea, 5 -> VastCavern, 6 -> VastCavern)
    override def surfaceCitadels : Map[Int, Region] = Map(1 -> Mnar, 2 -> Mnar, 3 -> CerenarianSea, 4 -> Celephais, 5 -> SunkenCitySea, 6 -> SunkenCitySea)
    override def bholeStartArea : |[Region] = |(ValeofPnathSea)

    def connected(region : Region) = region match {
        case RuinsofKaroth => $(TowerofKoth, ValeofPnathSea, SeaofPitch, Zura)
        case TowerofKoth => $(RuinsofKaroth, VaultsofZin, ValeofPnathSea, EnchantedWoods)
        case VaultsofZin => $(TowerofKoth, PlainofGhouls, ValeofPnathSea)
        case PlainofGhouls => $(VaultsofZin, ValeofPnathSea, FungusLakeSea, Leng)
        case ValeofPnathSea => $(RuinsofKaroth, TowerofKoth, VaultsofZin, PlainofGhouls, FungusLakeSea, SeaofPitch, VastCavern, PeaksofThrok)
        case FungusLakeSea => $(PlainofGhouls, ValeofPnathSea, PeaksofThrok)
        case SeaofPitch => $(RuinsofKaroth, ValeofPnathSea, VastCavern)
        case VastCavern => $(ValeofPnathSea, SeaofPitch, PeaksofThrok)
        case PeaksofThrok => $(ValeofPnathSea, FungusLakeSea, VastCavern, MtNgranek)
        case Mnar => $(Leng, CerenarianSea, EnchantedWoods, Zura)
        case Leng => $(PlainofGhouls, Mnar, CerenarianSea, SeaofDawn)
        case CerenarianSea => $(Mnar, Leng, SeaofDawn, EnchantedWoods)
        case SeaofDawn => $(Leng, CerenarianSea, Celephais, EnchantedWoods, SunkenCitySea)
        case Celephais => $(SeaofDawn, SunkenCitySea)
        case EnchantedWoods => $(TowerofKoth, Mnar, CerenarianSea, SeaofDawn, SunkenCitySea, SouthernSea, Zura)
        case SunkenCitySea => $(SeaofDawn, Celephais, EnchantedWoods, MtNgranek, SouthernSea)
        case MtNgranek => $(PeaksofThrok, SunkenCitySea, SouthernSea)
        case SouthernSea => $(EnchantedWoods, SunkenCitySea, MtNgranek, Zura)
        case Zura => $(RuinsofKaroth, Mnar, EnchantedWoods, SouthernSea)
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def distance(a : Region, b : Region) = DreamlandsDistance(this, a, b)

    def starting(faction : Faction) = faction match {
        case GC => $(SeaofDawn)
        case CC => $(MtNgranek)
        case BG => $(Zura)
        case YS => $(Celephais)
        case SL => $(TowerofKoth)
        case WW => $(PeaksofThrok, Mnar)
        case OW => regions
        // Ancients may not set up in a Citadel Area
        case AN => nonFactionRegions.diff((underworldCitadels.values ++ surfaceCitadels.values).toList)
        case CS => regions
        case PRM => regions.%(_.glyph == Ocean)
        case TS => nonFactionRegions.%(_.glyph == Ocean)
        case FB => regions
        case DS => $()
        case BB => $()
        case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW)
        case DC => $()
        case FBE => regions
        case FM => regions.%(r => hasGlyph(r, GlyphWW) || hasGlyph(r, GlyphOO))
        case SW => regions.%(_.glyph != Ocean)
        case XSS => $()
        case DGT => regions
        case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }
        case TB => $()
        case TI => $()
    }

    def gateXYO(r : Region) : (Int, Int) = r match {
        case RuinsofKaroth => (95, 1170)
        case TowerofKoth => (230, 978)
        case VaultsofZin => (578, 1140)
        case PlainofGhouls => (848, 1131)
        case ValeofPnathSea => (578, 1344)
        case FungusLakeSea => (716, 1380)
        case SeaofPitch => (101, 1539)
        case VastCavern => (335, 1596)
        case PeaksofThrok => (686, 1689)
        case Mnar => (64, 293)
        case Leng => (580, 71)
        case CerenarianSea => (265, 212)
        case SeaofDawn => (544, 239)
        case Celephais => (799, 425)
        case EnchantedWoods => (451, 590)
        case SunkenCitySea => (628, 575)
        case MtNgranek => (730, 665)
        case SouthernSea => (568, 830)
        case Zura => (73, 650)
        case _ => throw new Error("Unknown region " + r)
    }

    override def tunnelMarks(horizontal : Boolean) : $[(Int, Int)] = DreamlandsTunnelMarks(DreamlandsTunnelMarks.Underworld5, DreamlandsTunnelMarks.Surface3, horizontal)

    // Landscape picture: Underworld left, Surface right (portrait: Surface on top)
    override def gateXYOHorizontal(r : Region) : (Int, Int) = {
        val (x, y) = gateXYO(r)
        if (y < 895) (x + 895, y) else (x, y - 895)
    }
}

object Dreamlands55 extends Board {
    val id = "dreamlands55"
    val name = "Dreamlands Map (5 players)"
    override val isDreamlandsMap = true

    val RuinsofKaroth = Area("Ruins of Karoth", GlyphWW)
    val TowerofKoth = Area("Tower of Koth", GlyphWW)
    val VaultsofZin = Area("Vaults of Zin", GlyphWW)
    val PlainofGhouls = Area("Plain of Ghouls", GlyphWW)
    val ValeofPnathSea = Area("Vale of Pnath (Sea)", Ocean)
    val FungusLakeSea = Area("Fungus Lake (Sea)", Ocean)
    val SeaofPitch = Area("Sea of Pitch", Ocean)
    val VastCavern = Area("Vast Cavern", GlyphWW)
    val PeaksofThrok = Area("Peaks of Throk", GlyphWW)
    val Olathoe = Area("Olathoë", NoGlyph)
    val Sarkomand = Area("Sarkomand", GlyphAA)
    val Leng = Area("Leng", GlyphAA)
    val CerenarianSea = Area("Cerenarian Sea", Ocean)
    val SeaofDawn = Area("Sea of Dawn", Ocean)
    val Celephais = Area("Celephais", GlyphAA)
    val Mnar = Area("Mnar", GlyphOO)
    val EnchantedWoods = Area("Enchanted Woods", GlyphOO)
    val Zak = Area("Zak", GlyphOO)
    val Zura = Area("Zura", GlyphOO)
    val SunkenCitySea = Area("Sunken City (Sea)", Ocean)
    val MtNgranek = Area("Mt. Ngranek", GlyphAA)
    val SouthernSea = Area("Southern Sea", Ocean)

    val regions = $(RuinsofKaroth, TowerofKoth, VaultsofZin, PlainofGhouls, ValeofPnathSea, FungusLakeSea, SeaofPitch, VastCavern, PeaksofThrok, Olathoe, Sarkomand, Leng, CerenarianSea, SeaofDawn, Celephais, Mnar, EnchantedWoods, Zak, Zura, SunkenCitySea, MtNgranek, SouthernSea)
    val nonFactionRegions = $(RuinsofKaroth, VaultsofZin, PlainofGhouls, ValeofPnathSea, FungusLakeSea, SeaofPitch, VastCavern, Sarkomand, Leng, CerenarianSea, Mnar, EnchantedWoods, Zak, SunkenCitySea, SouthernSea)
    val west = $(RuinsofKaroth, TowerofKoth, VaultsofZin, PlainofGhouls, ValeofPnathSea, FungusLakeSea, SeaofPitch, VastCavern, PeaksofThrok)
    val east = $(Olathoe, Sarkomand, Leng, CerenarianSea, SeaofDawn, Celephais, Mnar, EnchantedWoods, Zak, Zura, SunkenCitySea, MtNgranek, SouthernSea)
    // Citadels (die result -> Area), Underworld = west, Surface = east
    override def underworldCitadels : Map[Int, Region] = Map(1 -> SeaofPitch, 2 -> SeaofPitch, 3 -> VaultsofZin, 4 -> FungusLakeSea, 5 -> VastCavern, 6 -> VastCavern)
    override def surfaceCitadels : Map[Int, Region] = Map(1 -> Mnar, 2 -> Mnar, 3 -> CerenarianSea, 4 -> Celephais, 5 -> SunkenCitySea, 6 -> SunkenCitySea)
    override def bholeStartArea : |[Region] = |(ValeofPnathSea)

    def connected(region : Region) = region match {
        case RuinsofKaroth => $(TowerofKoth, ValeofPnathSea, SeaofPitch, Zura)
        case TowerofKoth => $(RuinsofKaroth, VaultsofZin, ValeofPnathSea, EnchantedWoods)
        case VaultsofZin => $(TowerofKoth, PlainofGhouls, ValeofPnathSea)
        case PlainofGhouls => $(VaultsofZin, ValeofPnathSea, FungusLakeSea, Sarkomand)
        case ValeofPnathSea => $(RuinsofKaroth, TowerofKoth, VaultsofZin, PlainofGhouls, FungusLakeSea, SeaofPitch, VastCavern, PeaksofThrok)
        case FungusLakeSea => $(PlainofGhouls, ValeofPnathSea, PeaksofThrok)
        case SeaofPitch => $(RuinsofKaroth, ValeofPnathSea, VastCavern)
        case VastCavern => $(ValeofPnathSea, SeaofPitch, PeaksofThrok)
        case PeaksofThrok => $(ValeofPnathSea, FungusLakeSea, VastCavern, MtNgranek)
        case Olathoe => $(Sarkomand, CerenarianSea, Mnar)
        case Sarkomand => $(PlainofGhouls, Olathoe, Leng, CerenarianSea, SeaofDawn)
        case Leng => $(Sarkomand, SeaofDawn)
        case CerenarianSea => $(Olathoe, Sarkomand, SeaofDawn, Mnar, EnchantedWoods)
        case SeaofDawn => $(Sarkomand, Leng, CerenarianSea, Celephais, EnchantedWoods, SunkenCitySea)
        case Celephais => $(SeaofDawn, SunkenCitySea)
        case Mnar => $(Olathoe, CerenarianSea, EnchantedWoods, Zak, Zura)
        case EnchantedWoods => $(TowerofKoth, CerenarianSea, SeaofDawn, Mnar, Zak, SunkenCitySea)
        case Zak => $(Mnar, EnchantedWoods, Zura, SunkenCitySea, SouthernSea)
        case Zura => $(RuinsofKaroth, Mnar, Zak, SouthernSea)
        case SunkenCitySea => $(SeaofDawn, Celephais, EnchantedWoods, Zak, MtNgranek, SouthernSea)
        case MtNgranek => $(PeaksofThrok, SunkenCitySea, SouthernSea)
        case SouthernSea => $(Zak, Zura, SunkenCitySea, MtNgranek)
        case _ : MoonHold => $()
        case _ : MantleHold => $()
        case _ : FactionRegion => $()
    }

    def distance(a : Region, b : Region) = DreamlandsDistance(this, a, b)

    def starting(faction : Faction) = faction match {
        case GC => $(SeaofDawn)
        case CC => $(MtNgranek)
        case BG => $(Zura)
        case YS => $(Celephais)
        case SL => $(TowerofKoth)
        case WW => $(PeaksofThrok, Olathoe)
        case OW => regions
        // Ancients may not set up in a Citadel Area
        case AN => nonFactionRegions.diff((underworldCitadels.values ++ surfaceCitadels.values).toList)
        case CS => regions
        case PRM => regions.%(_.glyph == Ocean)
        case TS => nonFactionRegions.%(_.glyph == Ocean)
        case FB => regions
        case DS => $()
        case BB => $()
        case TT => starting(GC) ++ starting(CC) ++ starting(BG) ++ starting(YS) ++ starting(SL) ++ starting(WW)
        case DC => $()
        case FBE => regions
        case FM => regions.%(r => hasGlyph(r, GlyphWW) || hasGlyph(r, GlyphOO))
        case SW => regions.%(_.glyph != Ocean)
        case XSS => $()
        case DGT => regions
        case TRB => { val ng = regions.%(r => r.glyph == NoGlyph || r.glyph == Ocean); if (ng.any) ng else regions }
        case TB => $()
        case TI => $()
    }

    def gateXYO(r : Region) : (Int, Int) = r match {
        case RuinsofKaroth => (95, 1170)
        case TowerofKoth => (230, 978)
        case VaultsofZin => (578, 1140)
        case PlainofGhouls => (848, 1131)
        case ValeofPnathSea => (578, 1344)
        case FungusLakeSea => (716, 1380)
        case SeaofPitch => (101, 1539)
        case VastCavern => (335, 1596)
        case PeaksofThrok => (686, 1689)
        case Olathoe => (49, 287)
        case Sarkomand => (403, 41)
        case Leng => (628, 56)
        case CerenarianSea => (256, 188)
        case SeaofDawn => (631, 302)
        case Celephais => (784, 416)
        case Mnar => (124, 479)
        case EnchantedWoods => (511, 416)
        case Zak => (478, 662)
        case Zura => (73, 632)
        case SunkenCitySea => (625, 572)
        case MtNgranek => (718, 641)
        case SouthernSea => (556, 824)
        case _ => throw new Error("Unknown region " + r)
    }

    override def tunnelMarks(horizontal : Boolean) : $[(Int, Int)] = DreamlandsTunnelMarks(DreamlandsTunnelMarks.Underworld5, DreamlandsTunnelMarks.Surface5, horizontal)

    // Landscape picture: Underworld left, Surface right (portrait: Surface on top)
    override def gateXYOHorizontal(r : Region) : (Int, Int) = {
        val (x, y) = gateXYO(r)
        if (y < 895) (x + 895, y) else (x, y - 895)
    }
}

object DreamlandsRegionPalette {
    private[cws] val byBoard : Map[String, Map[Region, Int]] = {
        val dreamlands33 = {
            import Dreamlands33._
            Map[Region, Int](
                RuinsofKaroth -> 0x14325a,
                TowerofKoth -> 0x1e64b4,
                FungusLakeSea -> 0x289628,
                ValeofPnathSea -> 0x32c882,
                PeaksofThrok -> 0x3c14dc,
                Mnar -> 0x464650,
                Leng -> 0x5078aa,
                CerenarianSea -> 0x5aaa1e,
                SeaofDawn -> 0x64dc78,
                Celephais -> 0x6e28d2,
                EnchantedWoods -> 0x785a46,
                SunkenCitySea -> 0x828ca0,
                MtNgranek -> 0x8cbe14,
                SouthernSea -> 0x96f06e,
                Zura -> 0xa03cc8
            )
        }
        val dreamlands35 = {
            import Dreamlands35._
            Map[Region, Int](
                RuinsofKaroth -> 0x14325a,
                TowerofKoth -> 0x1e64b4,
                FungusLakeSea -> 0x289628,
                ValeofPnathSea -> 0x32c882,
                PeaksofThrok -> 0x3c14dc,
                Olathoe -> 0xaa6e3c,
                Sarkomand -> 0xb4a096,
                Leng -> 0x5078aa,
                CerenarianSea -> 0x5aaa1e,
                SeaofDawn -> 0x64dc78,
                Celephais -> 0x6e28d2,
                Mnar -> 0x464650,
                EnchantedWoods -> 0x785a46,
                Zak -> 0xbed2f0,
                Zura -> 0xa03cc8,
                SunkenCitySea -> 0x828ca0,
                MtNgranek -> 0x8cbe14,
                SouthernSea -> 0x96f06e
            )
        }
        val dreamlands53 = {
            import Dreamlands53._
            Map[Region, Int](
                RuinsofKaroth -> 0x14325a,
                TowerofKoth -> 0x1e64b4,
                VaultsofZin -> 0xc81e64,
                PlainofGhouls -> 0xd250be,
                ValeofPnathSea -> 0x32c882,
                FungusLakeSea -> 0x289628,
                SeaofPitch -> 0xdc8232,
                VastCavern -> 0xe6b48c,
                PeaksofThrok -> 0x3c14dc,
                Mnar -> 0x464650,
                Leng -> 0x5078aa,
                CerenarianSea -> 0x5aaa1e,
                SeaofDawn -> 0x64dc78,
                Celephais -> 0x6e28d2,
                EnchantedWoods -> 0x785a46,
                SunkenCitySea -> 0x828ca0,
                MtNgranek -> 0x8cbe14,
                SouthernSea -> 0x96f06e,
                Zura -> 0xa03cc8
            )
        }
        val dreamlands55 = {
            import Dreamlands55._
            Map[Region, Int](
                RuinsofKaroth -> 0x14325a,
                TowerofKoth -> 0x1e64b4,
                VaultsofZin -> 0xc81e64,
                PlainofGhouls -> 0xd250be,
                ValeofPnathSea -> 0x32c882,
                FungusLakeSea -> 0x289628,
                SeaofPitch -> 0xdc8232,
                VastCavern -> 0xe6b48c,
                PeaksofThrok -> 0x3c14dc,
                Olathoe -> 0xaa6e3c,
                Sarkomand -> 0xb4a096,
                Leng -> 0x5078aa,
                CerenarianSea -> 0x5aaa1e,
                SeaofDawn -> 0x64dc78,
                Celephais -> 0x6e28d2,
                Mnar -> 0x464650,
                EnchantedWoods -> 0x785a46,
                Zak -> 0xbed2f0,
                Zura -> 0xa03cc8,
                SunkenCitySea -> 0x828ca0,
                MtNgranek -> 0x8cbe14,
                SouthernSea -> 0x96f06e
            )
        }
        Map(
            "dreamlands33" -> dreamlands33,
            "dreamlands35" -> dreamlands35,
            "dreamlands53" -> dreamlands53,
            "dreamlands55" -> dreamlands55
        )
    }
    def get(boardId : String, r : Region) : Option[Int] =
        byBoard.get(boardId).flatMap(_.get(r))
}
