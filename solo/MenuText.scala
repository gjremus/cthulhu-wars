package cws

import hrf.colmat._

// Keeps menus from repeating themselves. Works on the shown text only: titles and options are HTML.
object MenuText {
    def plain(s : String) : String = (s == null).?("").|(s).replaceAll("<[^>]*>", "").replace("&nbsp;", " ").replaceAll("\\s+", " ").trim

    // The ability a title is about: "Writhe: Choose units to pain" -> "Writhe"
    private def topic(title : String) : String = plain(title).split(" ?[:\u2014(]| - ").headOption.|("").trim

    private def capital(s : String) : String = if (s.nonEmpty && s.head.isLower) s.head.toUpper.toString + s.tail else s

    private def balanced(s : String) : Boolean = "<span".r.findAllIn(s).size == "</span>".r.findAllIn(s).size

    // An option without the ability its title already names
    def option(title : String, o : String) : String = {
        val n = topic(title)

        if (o == null || n.length < 5 || o.contains("<div") || plain(o).contains(n).not || plain(o) == n)
            return o

        val x = "(?:<span[^>]*>)*" + java.util.regex.Pattern.quote(n) + "(?:</span>)*"
        val r = o
            .replaceFirst("^Use\\s+" + x + "\\s*\\((.*)\\)$", "$1")
            .replaceFirst("^" + x + "\\s*[:\u2014]\\s*", "")
            .replaceFirst("\\s+(?:with|using)\\s+" + x + "$", "")
            .replaceFirst("\\s*\\(" + x + "\\)$", "")
            .replaceFirst("^(Cancel|Skip)\\s+" + x + "(?=\\s*\\()", "$1")
            .replaceFirst("^(Cancel|Skip|Use|Decline)\\s+" + x + "$", "$1")

        if (r == o || plain(r) == "" || balanced(r).not) o else capital(r)
    }

    // True if this option goes under the title above it, whatever its own title says:
    // Cancel, Skip or Done, or a title that only repeats the start of the one above.
    def sameTitle(above : String, title : String, o : String) : Boolean =
        plain(title) != "" && (plain(o).matches("(?:Cancel|Skip|Done|Decline)\\b.*") || plain(above).startsWith(plain(title)))

    // What another player is deciding, without the name of the Faction shown above it
    def waiting(factions : $[Faction], actions : $[Action])(implicit game : Game) : String = {
        val q = actions./(a => |(a.safeQ).|("")).%(s => plain(s) != "").starting.|("")
        val s = factions./~(f => $(f.full, f.toString, f.name)).distinct.%(_ != "").foldLeft(q)((s, n) => s.replace(n, ""))
        val r = s.replaceAll("\\s+", " ").trim.stripPrefix("'s ").replaceFirst("\\s+(?:in|to|from|for)$", "")
        if (balanced(r)) capital((r == "starts").?("Start Area").|(r)) else q
    }

    // The Factions being waited for, each with its player's name if one was entered
    def waitingFor(factions : $[Faction])(implicit game : Game) : String =
        factions./(f => "" + f + game.playerNames.get(f).%(n => PlayerNames.isDefault(n).not)./(n =>
            s"""<br/><span class="power" style="font-weight:normal;">${n}</span>""").|("")).mkString("<br/>")
}
