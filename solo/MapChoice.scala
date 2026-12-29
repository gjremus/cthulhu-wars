package cws

import hrf.colmat._

// The one list of maps for both lobby menus (local and online). A new map needs one MapFamily
// here plus its case in the board selection (CthulhuWarsSolo.scala, "val board = ").
//
// `configs` are always in the order 33, 35, 53, 55.
// `flat` maps have a separate landscape picture (asset id + "-h").
// `first` / `second`: Factions with one printed Start Area, by the half it is on. "35" is a
// 3-player first half with a 5-player second half, "53" the reverse. First is West on Earth and
// Primeval, the left board on Yuggoth, the lower floor in the Library, the Underworld on
// Dreamlands.
// Windwalker is in neither: one choice on each half, or the two poles on Earth and Shaggai.
case class MapFamily(name : String, flat : Boolean, first : $[Faction], second : $[Faction], configs : $[(MapOption, String)]) {
    def options : $[MapOption] = configs.map(_._1)
}

object MapChoice {
    val labels : $[String] = $("33", "35", "53", "55")

    val Earth    = MapFamily("Earth", false, $(GC, SL), $(BG, CC, YS), $(MapEarth33 -> "earth33", MapEarth35 -> "earth35", MapEarth53 -> "earth53", MapEarth55 -> "earth55"))
    val Library  = MapFamily("Library at Celaeno", true, $(GC, CC, SL), $(BG, YS), $(MapLibrary33 -> "library3", MapLibrary35 -> "library35", MapLibrary53 -> "library53", MapLibrary55 -> "library5"))
    val Yuggoth  = MapFamily("Yuggoth", false, $(BG, YS), $(GC, CC, SL), $(MapYuggoth3 -> "yuggoth3", MapYuggoth35 -> "yuggoth35", MapYuggoth53 -> "yuggoth53", MapYuggoth5 -> "yuggoth5"))
    val Primeval = MapFamily("Primeval", false, $(GC, BG), $(CC, YS, SL), $(MapPrim33 -> "prim33", MapPrim35 -> "prim35", MapPrim53 -> "prim53", MapPrim55 -> "prim55"))
    val Shaggai  = MapFamily("Shaggai", false, $(CC, YS, SL), $(GC, BG), $(MapShaggai33 -> "shaggai33", MapShaggai35 -> "shaggai35", MapShaggai53 -> "shaggai53", MapShaggai55 -> "shaggai55"))
    val Dreamlands = MapFamily("Dreamlands", true, $(SL), $(GC, CC, BG, YS), $(MapDreamlands33 -> "dreamlands33", MapDreamlands35 -> "dreamlands35", MapDreamlands53 -> "dreamlands53", MapDreamlands55 -> "dreamlands55"))

    val families : $[MapFamily] = $(Earth, Library, Yuggoth, Primeval, Shaggai, Dreamlands)

    def family(o : MapOption) : MapFamily = families.find(_.options.has(o)).|(Earth)
    def config(o : MapOption) : Int = math.max(0, family(o).options.indexOf(o))
    def asset(o : MapOption) : String = family(o).configs(config(o))._2

    // Owner rule 2026-12-28: 33 up to 3 players, 55 for 5. With 4 players the half where more
    // Factions have a printed Start Area gets the 5-player side; a tie is 35.
    def defaultConfig(f : MapFamily, factions : $[Faction]) : Int =
        if (factions.num <= 3) 0
        else if (factions.num >= 5) 3
        else if (factions.count(f.first.has(_)) > factions.count(f.second.has(_))) 2
        else 1

    def default(f : MapFamily, factions : $[Faction]) : MapOption = f.options(defaultConfig(f, factions))
}
