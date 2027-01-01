package cws

import scala.scalajs._
import scala.scalajs.js.timers._

import org.scalajs.dom
import org.scalajs.dom.html

import hrf.colmat._

import util.canvas._

import hrf.BuildInfo

import cws.html._


// Yuggoth map: the 6 clickable rules icons (overlay key -> asset id), in the fixed
// reading order used by both the draw grid (CthulhuWarsSolo.scala) and the matching
// click hit-test grid. See overlay.scala's yuggothIconOverlay cases for the text.
object YuggothIcons {
    val keys : $[(String, String)] = $(
        ("YuggothLaboratory", "yuggoth-laboratory"),
        ("YuggothBrainCylinder", "yuggoth-brain-cylinder"),
        ("YuggothSlimeMold", "yuggoth-slime-mold"),
        ("YuggothGreenPyramid", "yuggoth-green-pyramid"),
        ("YuggothWatcher", "yuggoth-watcher"),
        ("YuggothDiceGlyph", "yuggoth-dice-glyph")
    )
}

// Primeval map: the 2 clickable rules icons (overlay key -> asset id).
object PrimevalIcons {
    val keys : $[(String, String)] = $(
        ("PrimevalGlacier", "prim-glacier-icon"),
        ("PrimevalGlacierGlyph", "prim-glacier-glyph-icon")
    )
}

// Shaggai map: the 4 clickable rules icons (overlay key -> asset id).
object ShaggaiIcons {
    val keys : $[(String, String)] = $(
        ("ShaggaiHintCard", "shaggai-hint-card-icon"),
        ("ShaggaiWorm", "shaggai-worm-icon"),
        ("ShaggaiDegradationDie", "shaggai-degradation-die-icon"),
        ("ShaggaiEradicationMarker", "shaggai-eradication-icon")
    )
}

// Dreamlands map: the 4 clickable rules icons (overlay key -> asset id).
object DreamlandsIcons {
    val keys : $[(String, String)] = $(
        ("DreamlandsTunnels", "dreamlands-tunnels-icon"),
        ("DreamlandsCitadel", "dreamlands-citadel-icon"),
        ("DreamlandsBhole", "dreamlands-bhole-icon"),
        ("DreamlandsZoogs", "dreamlands-zoogs-icon")
    )
}

// Side icons of the current map, placed as in the designer's "Icon groups" table.
// Vertical view: one column below the ritual circle, on every map. Horizontal view: the corner
// set in the designer. Top left (Primeval, Shaggai) means the same column below the ritual
// circle, which would hide anything higher up; top right is a grid.
object MapRuleIcons {
    val gap = 8
    val margin = 10

    // Horizontal sizes: smaller where 90 would cover a Start glyph (Dreamlands) or Areas (Shaggai)
    def size(board : Board, horizontal : Boolean) : Int =
        if (horizontal && board.isDreamlandsMap) 70
        else if (horizontal && board.isShaggaiMap) 64
        else 90

    def isColumn(board : Board, horizontal : Boolean) : Boolean = !horizontal || board.isPrimevalMap || board.isShaggaiMap

    def keys(board : Board) : $[(String, String)] =
        if (board.isYuggothMap) YuggothIcons.keys
        else if (board.isPrimevalMap) PrimevalIcons.keys
        else if (board.isShaggaiMap) ShaggaiIcons.keys
        else if (board.isDreamlandsMap) DreamlandsIcons.keys
        else $

    // Top-left corner of icon i in map image coordinates (top-right grid)
    def position(board : Board, mapWidth : Int, i : Int) : (Int, Int) = {
        val columns = if (board.isDreamlandsMap) 2 else 3
        val step = size(board, true) + gap
        (mapWidth - margin - columns * step + gap + (i % columns) * step, margin + (i / columns) * step)
    }
}

sealed trait UIAction
case object UIStop extends UIAction
case class UILog(s : String) extends UIAction
case class UIPerform(game : Game, action : Action) extends UIAction
case class UIQuestion(faction : Faction, game : Game, actions : $[Action], waiting : $[Faction] = $) extends UIAction
case class UIQuestionDebug(faction : Faction, game : Game, actions : $[Action]) extends UIAction

case class UIRead(game : Game) extends UIAction
case class UIProcess(game : Game, recorded : $[Action]) extends UIAction

case class UIRollD6(game : Game, question : Game => String, roll : Int => Action) extends UIAction
case class UIRollAgony(game : Game, question : Game => String, roll : Int => Action) extends UIAction
case class UIRollBattle(game : Game, question : Game => String, n : Int, o : $[BattleRoll] => Action) extends UIAction
case class UIDrawES(game : Game, question : Game => String, es1 : Int, es2 : Int, es3 : Int, draw : (Int, Boolean) => Action) extends UIAction

sealed trait Difficulty extends Record {
    def elem : String
}
case object Off extends Difficulty { def elem = "Off".hl }
case object Recorded extends Difficulty { def elem = "Recorded".hl }
case object Human extends Difficulty { def elem = "Human".hl }
case object Debug extends Difficulty { def elem = "Debug".hl }
case object Easy extends Difficulty { def elem = "Easy".styled("miss") }
case object Normal extends Difficulty { def elem = "Normal".styled("pain") }
case object AllVsHuman extends Difficulty { def elem = "AllVsHuman".styled("pain") }

class Setup(factions : $[Faction], diff : Difficulty) {
    var seating : $[Faction] = factions
    var options : $[GameOption] = $(factions.num match {
        // Two-faction playtests (designer games) crashed the saved-game loader with a
        // MatchError; use the smallest Earth map, same as the three-faction default.
        case 2 => MapEarth33
        case 3 => MapEarth33
        case 4 => MapEarth35
        case 5 => MapEarth55
    })

    def toggle(go : GameOption) {
        options = if (options.has(go))
            options.but(go)
        else
            go +: options
    }

    def get(go : GameOption) = options.has(go)

    var difficulty : Map[Faction, Difficulty] = seating.map(_ -> diff).toMap

    var dice = true
    var es = true
    var confirm = false

    // Non-default player names from the alternative faction picker.
    var playerNames : Map[Faction, String] = Map()
}

class CachedBitmap(val node : dom.Element) {
    private var bitmap : Bitmap = null
    def canvas : html.Canvas = if (bitmap != null) bitmap.canvas else null

    def get(w : Int, h : Int) = {
        if (bitmap == null || bitmap.width != w || bitmap.height != h) {
            if (bitmap != null)
                if (bitmap.canvas.parentNode != null)
                    bitmap.canvas.parentNode.removeChild(bitmap.canvas)

            bitmap = new Bitmap(w, h)
        }

        node.appendChild(bitmap.canvas)

        bitmap
    }
}

case class GameOverAction(winners : $[Faction], msg : String) extends Action with NoClear with Soft {
    def question(implicit game : Game) = winners.none.?("Winner is Humanity").|((winners.num == 1).?("Winner is " + winners.head).|("Winners are " + winners.mkString(", ")))
    def option(implicit game : Game) = msg
}

object CthulhuWarsSolo {
    val original = dom.document.documentElement.outerHTML

    // [2026-05-31] Random Neutrals (alt faction picker). Picker arms this
    // closure; startSetup and startOnlineSetup invoke + clear it immediately
    // after creating their local Setup so the picked Use* options are added
    // before the Variants menu renders.
    var pendingRandomNeutrals : Option[Setup => Unit] = None

    def main(args : Array[String]) {
        if (dom.document.readyState == dom.DocumentReadyState.complete)
            setupUI()
        else
            dom.window.onload = (e) => setupUI()
    }

    def getElem(k : String) = dom.document.getElementById(k).asInstanceOf[html.Element]

    def getAsset(k : String) : html.Image = dom.document.getElementById(k).asInstanceOf[html.Image]

    case class Processing(tint : |[String], screen : |[String], overlay : |[String], multiply : |[String] = None) extends GoodMatch

    def getTintedAsset(k : String, processing : Processing) : html.Canvas = {
        val source = dom.document.getElementById(k).asInstanceOf[html.Image]

        if (source == null || source.naturalWidth == 0) {
            dom.console.warn("[getTintedAsset] missing asset: " + k)
            val fallback = dom.document.createElement("canvas").asInstanceOf[html.Canvas]
            fallback.width = 1
            fallback.height = 1
            return fallback
        }

        val result = new Bitmap(source.width, source.height)
        result.context.drawImage(source, 0, 0)

        processing.tint.foreach { tint =>
            result.context.fillStyle = tint
            result.context.globalCompositeOperation = "color"
            result.context.fillRect(0, 0, source.width, source.height)
        }

        processing.screen.foreach { screen =>
            result.context.fillStyle = screen
            result.context.globalCompositeOperation = "screen"
            result.context.fillRect(0, 0, source.width, source.height)
        }

        processing.overlay.foreach { overlay =>
            result.context.fillStyle = overlay
            result.context.globalCompositeOperation = "overlay"
            result.context.fillRect(0, 0, source.width, source.height)
        }

        processing.multiply.foreach { multiply =>
            result.context.fillStyle = multiply
            result.context.globalCompositeOperation = "multiply"
            result.context.fillRect(0, 0, source.width, source.height)
        }

        result.context.globalCompositeOperation = "destination-in"
        result.context.drawImage(source, 0, 0)
        result.canvas
    }

    // Solid-black silhouette of a sprite (used for the Mind Parasite split-color
    // divider). "color"-mode tinting can't make true black — it only shifts
    // hue/saturation — so fill opaque black and mask to the sprite's own alpha.
    def getBlackSilhouette(k : String) : html.Canvas = {
        val source = dom.document.getElementById(k).asInstanceOf[html.Image]

        // A missing or broken image has natural width 0; drawing it throws and stops the map render.
        if (source == null || source.naturalWidth == 0) {
            dom.console.warn("[getBlackSilhouette] missing asset: " + k)
            val fallback = dom.document.createElement("canvas").asInstanceOf[html.Canvas]
            fallback.width = 1
            fallback.height = 1
            return fallback
        }

        val result = new Bitmap(source.width, source.height)
        result.context.fillStyle = "#000000"
        result.context.fillRect(0, 0, source.width, source.height)
        result.context.globalCompositeOperation = "destination-in"
        result.context.drawImage(source, 0, 0)
        result.canvas
    }

    // Solid-white silhouette of a sprite, masked to its own alpha. Used to stamp a
    // thin CRISP white keyline around a unit (FBE units, DrawRect outline = true):
    // getOutline draws this at a small ring of offsets behind the real sprite. Unlike shadowBlur
    // (a soft glow) this is a hard edge, matching the baked keyline other units have.
    def getWhiteSilhouette(k : String) : html.Canvas = {
        val source = dom.document.getElementById(k).asInstanceOf[html.Image]

        // A missing or broken image has natural width 0; drawing it throws and stops the map render.
        if (source == null || source.naturalWidth == 0) {
            dom.console.warn("[getWhiteSilhouette] missing asset: " + k)
            val fallback = dom.document.createElement("canvas").asInstanceOf[html.Canvas]
            fallback.width = 1
            fallback.height = 1
            return fallback
        }

        val result = new Bitmap(source.width, source.height)
        result.context.fillStyle = "#ffffff"
        result.context.fillRect(0, 0, source.width, source.height)
        result.context.globalCompositeOperation = "destination-in"
        result.context.drawImage(source, 0, 0)
        result.canvas
    }

    // Pictures with no white edge of their own (or a broken one). They get the same thin
    // white outline that the other units have baked into their art. New unit art without a
    // baked white edge belongs in this list (or sets DrawRect outline = true).
    val outlinedAssets : Set[String] = Set(
        "prim-glacier", "shaggai-worm", "shaggai-eradication", "tt-acolyte", "dc-acolyte", "dgt-acolyte",
        "tb-cadavolyte", "gc-brain-cylinder", "cc-brain-cylinder", "bg-brain-cylinder", "ys-brain-cylinder",
        "ww-brain-cylinder", "sl-brain-cylinder", "ow-brain-cylinder", "an-brain-cylinder",
        "ds-brain-cylinder", "tt-brain-cylinder", "bb-brain-cylinder", "ts-brain-cylinder",
        "fb-brain-cylinder", "dc-brain-cylinder", "fbe-brain-cylinder", "fm-brain-cylinder",
        "prm-brain-cylinder", "xss-brain-cylinder", "cs-brain-cylinder", "ti-brain-cylinder",
        "tb-brain-cylinder", "sw-brain-cylinder", "dgt-brain-cylinder", "trb-brain-cylinder",
        "bg-high-priest", "cc-high-priest", "gc-high-priest", "ys-high-priest", "sl-high-priest",
        "ow-high-priest", "an-high-priest", "fb-high-priest", "ds-high-priest", "ts-high-priest",
        "tt-high-priest", "tb-high-priest", "dgt-high-priest", "an-un-man", "an-reanimated", "an-yothan",
        "ts-tomb-herd", "ts-tendril", "fb-desiccated", "fb-revenant", "fb-ghatanothoa", "fb-crater",
        "ds-larva-thesis", "ds-larva-antithesis", "ds-larva-synthesis", "ds-avatar-antithesis",
        "tt-proto-shoggoth", "tt-ubbo-sathla", "dc-mindless-husk", "dc-fallen-prophet", "bb-earth-cat",
        "bb-cat-from-mars", "bb-cat-from-saturn", "bb-cat-from-uranus", "bb-bastet", "an-cathedral",
        "ti-lords-shadow", "n-asteroid-cat", "n-cat-from-mercury", "n-cat-from-venus", "n-cat-from-neptune",
        "n-hagarg-ryonis", "n-lavinia-whateley-dunwich", "n-wilbur-whateley", "n-wizard-whateley",
        "n-junior-whateley", "n-dire-yog-sothoth", "custodian-icon", "librarian-icon", "yuggoth-watcher",
        "n-bhole", "n-zoog", "tb-tentacle", "tb-chthonian", "tb-shudde-mell-head", "tb-shudde-mell-segment",
        "ti-larvae", "ti-gryllus", "ti-fiend", "ti-baphomet", "dgt-conquest", "dgt-pestilence", "dgt-war",
        "dgt-famine", "dgt-death", "sw-hybrid-mummy", "sw-pharoah-kephren", "sw-queen-nitokris",
        "sw-black-sphinx"
    )

    private val outlineCache = scala.collection.mutable.Map[(String, Int, Int, Int, Boolean), html.Canvas]()

    // The white outline of a sprite drawn at w x h, r thick, with a margin of r + 1 around it, at
    // twice the size so it stays sharp. hollow leaves out the inside, for see-through units.
    def getOutline(k : String, w : Int, h : Int, r : Int, hollow : Boolean) : html.Canvas = {
        def build() = {
            val z = 2
            val m = r + 1
            val sil = getWhiteSilhouette(k)
            val result = new Bitmap((w + m * 2) * z, (h + m * 2) * z)
            $((r, 0), (-r, 0), (0, r), (0, -r), (r, r), (r, -r), (-r, r), (-r, -r)).foreach { case (ox, oy) =>
                result.context.drawImage(sil, (m + ox) * z, (m + oy) * z, w * z, h * z)
            }
            if (hollow) {
                result.context.globalCompositeOperation = "destination-out"
                result.context.drawImage(sil, m * z, m * z, w * z, h * z)
            }
            result.canvas
        }

        val source = getAsset(k)
        // Not loaded yet: don't keep the empty outline
        if (source == null || source.naturalWidth == 0)
            build()
        else
            outlineCache.getOrElseUpdate((k, w, h, r, hollow), build())
    }

    def drawOutline(g : dom.CanvasRenderingContext2D, k : String, x : Double, y : Double, w : Int, h : Int, r : Int, hollow : Boolean) {
        if (w > 0 && h > 0) {
            val m = r + 1
            g.drawImage(getOutline(k, w, h, r, hollow), x - m, y - m, w + m * 2, h + m * 2)
        }
    }

    def newDiv(cl : String, content : String, click : () => Unit = null) = {
        val p = dom.document.createElement("div").asInstanceOf[html.Div]
        p.className = cl
        p.innerHTML = content
        if (click != null)
            p.onclick = (e) => {
                val t = e.target
                val tClass = if (t != null) t.asInstanceOf[html.Element].className else ""
                if (tClass == null || !tClass.contains("explain"))
                    click()
            }
        p
    }

    def clear(e : dom.Element) {
        while (e.hasChildNodes())
            e.removeChild(e.lastChild)
    }

    def hide(e : html.Element) {
        e.style.display = "none"
    }

    def show(e : html.Element) {
        e.style.display = ""
    }

    def fail(url : String) {
        println("fail " + url)
    }

    def post(url : String, data : String)(then : String => Unit) {
        var xhr = new dom.XMLHttpRequest()
        xhr.onerror = (e : dom.ProgressEvent) => fail(url)
        xhr.onload = (e : dom.Event) => then(xhr.response.asInstanceOf[String])
        xhr.open("POST", url, true)
        xhr.responseType = "text"
        xhr.send(data)
    }

    def postF(url : String, data : String)(then : => Unit) {
        var xhr = new dom.XMLHttpRequest()
        xhr.onerror = (e : dom.ProgressEvent) => then
        xhr.onload = (e : dom.Event) => then
        xhr.open("POST", url, true)
        xhr.responseType = "text"
        xhr.send(data)
    }

    def get(url : String)(then : String => Unit) {
        var xhr = new dom.XMLHttpRequest()
        xhr.onerror = (e : dom.ProgressEvent) => fail(url)
        xhr.onload = (e : dom.Event) => then(xhr.response.asInstanceOf[String])
        xhr.open("GET", url, true)
        xhr.responseType = "text"
        xhr.send(null)
    }

    def getF(url : String)(then : String => Unit) {
        var xhr = new dom.XMLHttpRequest()
        xhr.onerror = (e : dom.ProgressEvent) => then("")
        xhr.onload = (e : dom.Event) => then(xhr.response.asInstanceOf[String])
        xhr.open("GET", url, true)
        xhr.responseType = "text"
        xhr.send(null)
    }

    def clipboard(text : String) : Boolean = {
        println(text)

        val cb = getElem("clipboard").asInstanceOf[html.TextArea]
        cb.value = text
        cb.focus()
        cb.select()
        try {
            dom.document.execCommand("copy")
        } catch {
            case e : Throwable => false
        }
    }

    val DottedLine = "............................................................................................................................................................................................................................................"
    val DoubleLine = "======================================================================================================================="

    def setupUI() {
        // Load live value overrides for designer factions (CS, DGT, FBE, FM, PRM, XSS, TRB)
        // This allows Simple Updates to work WITHOUT requiring rebuild/redeploy
        LiveValues.loadAll()

        val (hash, quick) = dom.window.location.hash.drop(1) @@ {
            case "quick" => ("", true)
            case h if h != "" => (h, false)
            case _ =>
                val path = dom.window.location.pathname

                if (path.startsWith("/play/quick") || path.startsWith("/mnu/play/quick") || path.startsWith("/TchoTcho/play/quick") || path.startsWith("/BB/play/quick") || path.startsWith("/HB/play/quick"))
                    ("", true)
                else
                if (path.startsWith("/play/"))
                    (path.drop("/play/".length), false)
                else
                if (path.startsWith("/mnu/play/"))
                    (path.drop("/mnu/play/".length), false)
                else
                if (path.startsWith("/TchoTcho/play/"))
                    (path.drop("/TchoTcho/play/".length), false)
                else
                if (path.startsWith("/BB/play/"))
                    (path.drop("/BB/play/".length), false)
                else
                if (path.startsWith("/HB/play/"))
                    (path.drop("/HB/play/".length), false)
                else
                    ("", false)
        }

        val origin = dom.window.location.origin + "/"
        val cwsOptions = Option(getElem("cws-options"))
        val delay = cwsOptions./~(_.getAttribute("data-delay").?)./~(_.toIntOption).|(30)
        val menu = cwsOptions./~(_.getAttribute("data-menu").?)./~(_.toIntOption).|(6)
        // val menu = cwsOptions./~(_.getAttribute("data-menu").?)./~(_.toIntOption).|(6) // Temp for test (comment out before deploying)
        val scroll = cwsOptions./~(_.getAttribute("data-scroll").?)./(_ == "true").|(false)
        // Round 8: if data-server isn't set (local dev), fall back to origin (the URL the
        // page is loaded from) instead of the literal "###SERVER-URL###" placeholder. This
        // makes online game API calls go to the local server during local testing.
        val rawServer = cwsOptions./~(_.getAttribute("data-server").?).|("###SERVER-URL###")
        val server = if (rawServer == "###SERVER-URL###") origin else rawServer
        // Round 8: forced to false for local online testing — when redirect=false the
        // "Online game" button runs the local logic (post to `server + "create"` etc.)
        // instead of opening a hyperlink to the production server.
        // Original line: val redirect = origin != server
        val redirect = false
        val localReplay = false

        // Set once this page holds something a reload would lose: a local game, or the
        // player links of an online game that was just created.
        var keepPage = false

        // ── Auto-reload on new deploy (2026-08-02) ───────────────────────────
        // Every open browser keeps running whatever main.js it first loaded, so a
        // deploy doesn't reach players who already have the game open (desktop +
        // mobile, all seats). Fix: read the version this page loaded (the
        // <script id=script> ?v= tag the deploy stamps into index.html), then every
        // 10s re-fetch THIS PAGE'S OWN URL (cache-busted) and read the live ?v= from
        // its script tag. Re-fetching the current URL is used rather than a fixed
        // cache-bust.txt path because the served path differs per build (HB/BB/TT/MNU
        // sit under /XX/, Library sits at root) — the page's own URL is always
        // reachable. If the live version differs from the loaded one, hard-reload.
        {
            def versionFromHtml(s : String) : String =
                if (s.contains("main.js?v=")) {
                    val after = s.substring(s.indexOf("main.js?v=") + 10)
                    after.takeWhile(c => c != '"' && c != '\'' && c != '&' && c != '>' && c != ' ')
                } else ""
            val loadedVersion : String = Option(getElem("script"))
                ./~(e => Option(e.getAttribute("src")))
                ./(src => if (src.contains("?v=")) src.substring(src.indexOf("?v=") + 3) else "")
                .|("")
            def checkVersion() : Unit = {
                val base = dom.window.location.href.splt("?")(0).splt("#")(0)
                getF(base + "?_=" + System.currentTimeMillis()) { html =>
                    val liveVersion = versionFromHtml(html)
                    if (loadedVersion != "" && liveVersion != "" && liveVersion != loadedVersion) {
                        dom.console.log("[auto-reload] loaded=" + loadedVersion + " live=" + liveVersion + " — reloading")
                        dom.window.location.reload()
                    }
                    else
                        setTimeout(10000) { checkVersion() }
                }
            }
            // Every 10 minutes, and on return to a page left for longer than that (phones stop
            // timers in the background), ask the server for the live version and reload if it
            // is newer (owner request 2026-12-29). Never while keepPage; a player busy in a
            // menu gets another minute.
            {
                val period = 10 * 60 * 1000.0
                var lastCheck = System.currentTimeMillis().toDouble
                var lastTouch = 0.0
                def now = System.currentTimeMillis().toDouble
                def check(returned : Boolean) : Unit = {
                    if (loadedVersion != "" && keepPage.not && (returned || now - lastTouch > 60 * 1000.0)) {
                        lastCheck = now
                        val base = dom.window.location.href.splt("?")(0).splt("#")(0)
                        getF(base + "?_=" + System.currentTimeMillis()) { html =>
                            val liveVersion = versionFromHtml(html)
                            if (keepPage.not && liveVersion != "" && liveVersion != loadedVersion) {
                                dom.console.log("[version-check] loaded=" + loadedVersion + " live=" + liveVersion + " — reloading")
                                dom.window.location.reload()
                            }
                        }
                    }
                }
                def due = now - lastCheck >= period
                $("pointerdown", "keydown").foreach(e => dom.window.addEventListener(e, (_ : dom.Event) => lastTouch = now, true))
                dom.window.setInterval(() => if (due) check(false), 60 * 1000.0)
                dom.document.addEventListener("visibilitychange", (_ : dom.Event) => if (dom.document.visibilityState.toString == "visible" && due) check(true))
                dom.window.addEventListener("pageshow", (_ : dom.Event) => if (due) check(true))
            }

            // Arm the 10-second deploy-version auto-reload ONLY inside a started ONLINE game — i.e. a page
            // loaded via a /play/<slug> (or #hash) faction link, which is the only way `hash` is
            // non-empty. Menus use the 10-minute check above; a running local or quick game
            // must NEVER auto-reload out from under the player.
            if (loadedVersion != "" && hash != "")
                setTimeout(10000) { checkVersion() }
        }

        val logDiv = getElem("log")

        def log(s : String, onClick : () => Unit = () => {}) = {
            val nd = logDiv
            val isScrolledToBottom = nd.scrollHeight - nd.clientHeight <= nd.scrollTop + 1

            val p = newDiv("p", s, onClick)

            logDiv.appendChild(p)

            if (isScrolledToBottom || scroll)
                nd.scrollTop = nd.scrollHeight - nd.clientHeight
        }

        val msday = 24 * 60 * 60 * 1000
        val diff = (System.currentTimeMillis - BuildInfo.time) % msday / 1000
        val secs = diff % 60
        val mins = diff / 60

        val version = "Cthulhu Wars HRF " + BuildInfo.version

        log(version)

        val actionDiv = getElem("action")
        val undoDiv = getElem("undo")

        def ask(question : String, options : $[String], onResult : Int => Unit, style : Option[String] = None) : None.type = {
            clear(actionDiv)

            actionDiv.appendChild(newDiv("", question))

            options.zipWithIndex.foreach { case(o, n) =>
                actionDiv.appendChild(newDiv("option" + style./(" " + _).|(""), o, () => if (o.contains("<a ").not) { clear(actionDiv); onResult(n) }))
            }

            None
        }

        var scrollTop = 0.0

        def askTop() {
            actionDiv.scrollTop = 0
        }

        def askM(headers : $[String], qos : $[(String, String)], onResult : Int => Unit, style : |[String] = None, extra : Int => |[String] = _ => None) : None.type = {
            clear(actionDiv)

            headers.foreach(h => actionDiv.appendChild(newDiv("", h)))

            var prev : |[String] = None

            qos.zipWithIndex.foreach { case((qq, oo), n) =>
                val q = |(qq).but("")
                val o = |(oo).but("")

                if (q.any && q != prev) {
                    if (prev.any)
                        actionDiv.appendChild(newDiv("", "&nbsp;"))

                    actionDiv.appendChild(newDiv("", q.get))

                    prev = q
                }

                if (o.any)
                    actionDiv.appendChild(newDiv("option" + style./(" " + _).|("") + extra(n)./(" " + _).|(""), o.get, () => {
                        if (extra(n).none) {
                            scrollTop = actionDiv.scrollTop
                            clear(actionDiv)
                            onResult(n)
                        }
                    }))
            }

            actionDiv.scrollTop = scrollTop

            None
        }

        var lastScrollTop : |[Double] = None

        case class AskLine(group : String, option : String, styles : $[String], clear : Boolean, onClick : () => Unit = () => ())

        def waitingText(factions : $[Faction], actions : $[Action])(implicit game : Game) : String =
            actions.starting./(_.unwrap) match {
                case Some(a : GameOverAction) => a.question + "<br/><br/>"
                case _ => "Waiting for " + MenuText.waitingFor(factions) + "<br/>" + MenuText.waiting(factions, actions).some./("“" + _ + "”").|("") + "<br/><br/>"
            }

        def askN(headers : $[String], lines : $[AskLine]) : None.type = {
            clear(actionDiv)

            headers.foreach(h => actionDiv.appendChild(newDiv("", h)))

            var prev : |[String] = None

            lines.foreach { line =>
                val same = prev.exists(p => line.option != null && MenuText.sameTitle(p, |(line.group).|(""), line.option))
                val q = same.?(prev).|(|(line.group).but(""))
                val o = |(line.option).but("")./(o => MenuText.option(q.|(""), o))

                if (q.any && q != prev) {
                    if (prev.any)
                        actionDiv.appendChild(newDiv("", "&nbsp;"))

                    actionDiv.appendChild(newDiv("", q.get))

                    prev = q
                }

                if (o.any)
                    actionDiv.appendChild(newDiv("option" + line.styles./(" " + _).join(""), o.get, () => {
                        if (line.onClick != null) {
                            scrollTop = actionDiv.scrollTop

                            if (line.clear) {
                                clear(actionDiv)
                                lastScrollTop = None
                            }
                            else {
                                lastScrollTop = |(actionDiv.scrollTop)
                            }

                            line.onClick()
                        }
                    }))
            }

            actionDiv.scrollTop = lastScrollTop.|(0.0)

            None
        }

        var statuses = $(getElem("status-1"), getElem("status-2"), getElem("status-3"), getElem("status-4"), getElem("status-5"))

        val mapWest = getElem("map-west")
        val mapEast = getElem("map-east")

        val cw = getElem("to-cw")
        val ccw = getElem("to-ccw")

        val mapSmall = getElem("map-small")
        val mapBig = getElem("map-big")

        hide(mapBig.parentElement.parentElement)
        hide(cw)
        hide(ccw)

        def processStatus(strings : $[String], ps : String) = strings
            ./(_.replace("------", "<br/>"))
            ./(s =>
                (if (s.startsWith("    "))
                    ("<div class='indent1'>" + s.drop(4))
                else
                    ("<div class='" + ps + "'>" + s))
                + "</div>")
           .mkString("\n")

        def onlineGameName = {
            val n = $(
                "Power",
                "Doom",
                "Glory",
                "Destiny",
                "Might",
                "Fight",
                "Betrayal",
                "Fate",
                "Eternity",
                "Existence",
                "Time",
                "Space",
                "Agony",
                "Pain",
                "Torment",
                "Anything",
                "Sacrifice",
                "Death",
                "Despair",
                "Rage",
                "Curse",
                "Fear",
                "Undefined",
                "Shift",
                "Colour",
                "Gate",
                "Break",
                "Desperation",
                "Ritual",
                "Dread",
                "Discord",
                "Slaughter",
                "Horror",
                "Omen",
                "Insanity",
                "Rupture",
                "Decay",
                "Blindness",
                "Continuum",
                "Catastrophe",
                "Disaster",
                "Hazard",
                "Devastation",
                "Failure",
                "Tentacles",
                "Maw",
                "Void",
                "Blood",
                "Oblivion",
                "Nothingness",
                "Lunacy",
            ).sortBy(_ => math.random())
            val c = $("for", "against", "versus", "through", "and", "of", "in", "as").sortBy(_ => math.random())
            n.head + " " + c.head + " " + n.last
        }

        def startOnlineGame(setup : Setup, recorded : $[String] = $) {
            keepPage = true

            val roles = setup.seating.%(f => setup.difficulty(f) == Human).map(_.short).mkString(" ")
            val stp = (setup.seating.%(f => setup.difficulty(f) != Off)./(f => f.short + ":" + setup.difficulty(f)).mkString("/") + " " + setup.options./(_.toString).mkString(" "))
            val name = onlineGameName

            val urlV = (dom.window.location.search + "&version=").splt("version=")(1).splt("&")(0)
            val v = (urlV != "").??("?version=" + urlV)

            // Renamed players from the alt picker are recorded straight after the start
            // of the game (StartAction first, exactly as the first player would record it).
            val names = setup.seating.%(setup.playerNames.contains)./(f => "SetPlayerNameAction(" + f.short + ", \"" + setup.playerNames(f) + "\")")
            val initial = names.any.??($("StartAction") ++ names)

            post(server + "create", ($(roles, version, name, stp) ++ initial).mkString("\n")) { master =>
                get(server + "roles/" + master) { ras =>
                    val rs = ras.split("\n").toList.map(_.split(" ")).map(s => s(0) -> s(1)).filter(_._1 != "$")
                    var ca = "Copy all"
                    def linkMenu() {
                        val op = ca +: rs.map {
                            case ("#", s) => "<a target=\"_blank\" rel=\"noopener\" href=\"" + server + "play/" + s + v + "\"><div>" + "Spectator".hl + "</div></a>"
                            case (f, s) => "<a target=\"_blank\" rel=\"noopener\" href=\"" + server + "play/" + s + v + "\"><div>" + "Play as".hl + " " + Serialize.parseFaction(f).get + "</div></a>"
                        }
                        ask(name.hl, op, { n =>
                            if (n == 0)
                                ca = clipboard(name + "\n" + rs.map {
                                    case ("#", s) => "Spectate " + server + "play/" + s + v
                                    case (f, s) => Serialize.parseFaction(f).get.short + " " + server + "play/" + s + v
                                }.mkString("\n")).?("Copied links to clipboard").|("Error copying to clipboard").hl

                            linkMenu()
                        })
                    }

                    linkMenu()
                }
            }
        }

        def startGame(setup : Setup, recorded : $[String] = $, self : |[Faction] = None) {
            // An online game (hash) is reloaded from the server; a local one would be lost
            if (hash == "")
                keepPage = true

            // Clear the map preview from setup menu
            getElem("map-small").innerHTML = ""

            setup.options = GameOptions.all.intersect(setup.options)
            val seating = setup.seating.%(f => setup.difficulty(f) != Off)

            if (seating.num == 5)
                statuses = statuses.take(3) ++ statuses.drop(4).take(1) ++ statuses.drop(3).take(1)

            statuses.take(seating.num)./(_.parentElement.parentElement).foreach(show)
            statuses.drop(seating.num)./(_.parentElement.parentElement).foreach(hide)

            if (seating.num <= 4) {
                hide(getElem("to-cw6"))
                hide(getElem("to-ccw6"))
            }
            else {
                hide(getElem("to-cw4"))
                hide(getElem("to-ccw4"))
            }

            statuses.lazyZip(setup.seating).foreach { (s, f) =>
                val bgUrl = Overlays.imageSource("info:" + f.style + "-background")
                s.as[html.Element].get.style.backgroundImage = "url(" + bgUrl + ")"
                s.as[html.Element].get.style.backgroundSize = "cover"
            }

            val board = setup.options.of[MapOption].starting match {
                case Some(MapEarth33) => EarthMap3
                case Some(MapEarth35) | None => EarthMap4v35
                case Some(MapEarth53) => EarthMap4v53
                case Some(MapEarth55) => EarthMap5
                case Some(MapLibrary55) => LibraryCelaeno55
                case Some(MapLibrary33) => LibraryCelaeno33
                case Some(MapLibrary35) => LibraryCelaeno35
                case Some(MapLibrary53) => LibraryCelaeno53
                case Some(MapYuggoth3) => Yuggoth3
                case Some(MapYuggoth35) => Yuggoth4a
                case Some(MapYuggoth53) => Yuggoth4b
                case Some(MapYuggoth5) => Yuggoth5
                case Some(MapPrim33) => PrimEarth33
                case Some(MapPrim35) => PrimEarth35
                case Some(MapPrim53) => PrimEarth53
                case Some(MapPrim55) => PrimEarth55
                case Some(MapShaggai33) => Shaggai33
                case Some(MapShaggai35) => Shaggai35
                case Some(MapShaggai53) => Shaggai53
                case Some(MapShaggai55) => Shaggai55
                case Some(MapDreamlands33) => Dreamlands33
                case Some(MapDreamlands35) => Dreamlands35
                case Some(MapDreamlands53) => Dreamlands53
                case Some(MapDreamlands55) => Dreamlands55
            }

            val track = seating.num @@ {
                // Two-faction playtests use the three-player ritual track.
                case 2 => RitualTrack.for3
                case 3 => RitualTrack.for3
                case 4 => RitualTrack.for4
                case 5 => RitualTrack.for5
            }

            // Factions the UI drives with a bot. StartAction uses this to give
            // them the "Cling to the gates" Gate Diplomacy command (see
            // Game.botFactions). Derived from Setup.difficulty, which is also
            // parsed from the game header on replay, so every client agrees.
            def botFactions : $[Faction] =
                setup.difficulty.collect { case (f, d) if d == Easy || d == Normal || d == AllVsHuman => f }.toList

            var game = new Game(board, track, seating, true, setup.options)
            game.botFactions = botFactions
            // Local games have no creation log, so apply the picker's names directly.
            if (hash == "") game.playerNames = setup.playerNames
            var overrideGame : |[Game] = None
            def displayGame = overrideGame.|(game)

            var actions : $[Action] = $
            var queue : $[UIAction] = $
            var paused = recorded.any && hash == ""
            var lastTurnBoundaryIndex = -1
            var undoableFromWait = false

            val serializer = new Serialize(game)

            def askFaction(c : Continue)(implicit game : Game) : UIAction = {
                def dontAttack(factions : $[Faction])(a : Action) = factions.map(f => Explode.isOffense(f)(a)(game).not).reduce(_ && _)

                def filterAttack(actions : $[Action], factions : $[Faction]) = actions.%(dontAttack(factions)).some.|(actions)

                val gameActions = actions
                c match {
                    case Force(action) =>
                        throw new Error("force escaped " + action)

                    case Then(action) =>
                        UIPerform(game, action)

                    case DelayedContinue(_, continue) =>
                        askFaction(continue)

                    case RollD6(question, roll) if setup.dice && recorded.any && recorded.num > actions.num && localReplay.not =>
                        try { UIPerform(game, serializer.parseAction(recorded(actions.num).replace("&gt;", ">"))) }
                        catch { case _ : Throwable => UIPerform(game, roll((1::2::3::4::5::6).maxBy(_ => random()))) }
                    case RollD6(question, roll) if setup.dice =>
                        UIPerform(game, roll((1::2::3::4::5::6).maxBy(_ => random())))

                    case RollD6(question, roll) =>
                        UIRollD6(game, question, roll)

                    case RollAgony(question, roll) if setup.dice && recorded.any && recorded.num > actions.num && localReplay.not =>
                        try { UIPerform(game, serializer.parseAction(recorded(actions.num).replace("&gt;", ">"))) }
                        catch { case _ : Throwable => UIPerform(game, roll(AgonyDie.roll())) }
                    case RollAgony(question, roll) if setup.dice =>
                        UIPerform(game, roll(AgonyDie.roll()))

                    case RollAgony(question, roll) =>
                        UIRollAgony(game, question, roll)

                    case RollBattle(_, 0, roll) =>
                        UIPerform(game, roll($))

                    case RollBattle(_, n, roll) if setup.dice && recorded.any && recorded.num > actions.num && localReplay.not =>
                        try { UIPerform(game, serializer.parseAction(recorded(actions.num).replace("&gt;", ">"))) }
                        catch { case _ : Throwable => UIPerform(game, roll(List.fill(n)(BattleRoll.roll()))) }
                    case RollBattle(_, n, roll) if setup.dice =>
                        UIPerform(game, roll(List.fill(n)(BattleRoll.roll())))

                    case RollBattle(question, n, roll) =>
                        UIRollBattle(game, question, n, roll)

                    case DrawES(_, 0, 0, 0, draw) =>
                        UIPerform(game, draw(0, true))

                    case DrawES(_, es1, es2, es3, draw) if setup.es && recorded.any && recorded.num > actions.num && localReplay.not =>
                        try { UIPerform(game, serializer.parseAction(recorded(actions.num).replace("&gt;", ">"))) }
                        catch { case _ : Throwable => UIPerform(game, draw((List.fill(es1)(1) ++ List.fill(es2)(2) ++ List.fill(es3)(3)).maxBy(_ => random()), false)) }
                    case DrawES(_, es1, es2, es3, draw) if setup.es =>
                        UIPerform(game, draw((List.fill(es1)(1) ++ List.fill(es2)(2) ++ List.fill(es3)(3)).maxBy(_ => random()), false))

                    case DrawES(question, es1, es2, es3, draw) =>
                        UIDrawES(game, question, es1, es2, es3, draw)

                    case GameOver(winners) =>
                        UIQuestion(self.||(winners.starting).|(game.setup.first), game, GameOverAction(winners, "Hooray!") :: GameOverAction(winners, "Meh...") :: GameOverAction(winners, "Save replay"))

                    case MultiAsk(asks) =>
                        val a = asks.sortBy(ask =>
                            if (self.has(ask.faction))
                                0
                            // Neutral map factions (The Watcher, etc.) aren't in setup.seating, so
                            // setup.difficulty has no entry for them — guard before the lookup below
                            // rather than crashing (see the Ask(faction, actions) neutral case further
                            // down for the full explanation).
                            else if (ask.faction.is[NeutralFaction])
                                50 + random(10)
                            else
                                setup.difficulty(ask.faction) match {
                                    case Debug => 100 + random(10)
                                    case Human | Recorded => 200 + random(10)
                                    case Easy => 300 + random(10)
                                    case Normal => 400 + random(10)
                                    case AllVsHuman => 500 + random(10)
                                }
                        ).first

                        askFaction(a) match {
                            case q : UIQuestion => q.copy(waiting = asks./(_.faction))
                            case ui => ui
                        }

                    // Neutral map factions (The Watcher, Library's Custodian/Librarian,
                    // NeutralAbhoth, etc.) have no human seat and no strategic bot — Host.scala's
                    // headless sim driver already encodes this convention ("when asked, just pick
                    // the first action"). setup.difficulty is keyed only by setup.seating (the real
                    // player factions chosen at setup), so it has no entry for any NeutralFaction.
                    // Before Yuggoth Phase 2, no neutral faction ever became a live Battle
                    // participant that could itself be the subject of an Ask (Library's Custodian/
                    // Librarian and NeutralAbhoth are never actually asked anything), so this gap
                    // was latent. The Watcher is a real Battle attacker/defender (see MapExpansion's
                    // WatcherBattleStartAction), so once a Battle involving it reaches a point where
                    // IT must decide something (casualty assignment, retreat, etc.), the engine
                    // produces Ask(TheWatcherFaction, ...) and the generic case below used to call
                    // setup.difficulty(faction) unconditionally, throwing NoSuchElementException.
                    // Match this case first and reuse the same "pick the first action" convention —
                    // this is not a skip: the Battle still fully proceeds and resolves normally: the
                    // Watcher only ever holds its own single unit, so every one of its own decision
                    // points is trivial/single-option in practice, exactly like a mindless construct.
                    case Ask(faction, actions) if faction.is[NeutralFaction] =>
                        UIPerform(game, actions.head)

                    case Ask(faction, actions) =>
                        if (actions(0).isInstanceOf[PlayDirectionAction] || actions(0).isInstanceOf[StartingRegionAction]) {
                            hide(cw)
                            hide(ccw)
                        }
                        else {
                            if ((game.factions ++ game.factions).containsSlice(game.setup)) {
                                show(cw)
                                hide(ccw)
                            }
                            else {
                                hide(cw)
                                show(ccw)
                            }
                        }

                        // The Watcher's forced-Attack move is always shown to its controller even
                        // when there is only one legal destination, so every player can see the
                        // Watcher's move happen instead of it silently resolving (owner request).
                        val confirm = (setup.confirm && setup.difficulty(faction) == Human) || actions.exists(_.isInstanceOf[WatcherMoveAction])

                        if (recorded.any && recorded.num > gameActions.num && localReplay.not && setup.difficulty(faction) != Human && setup.difficulty(faction) != Recorded) {
                            try { UIPerform(game, serializer.parseAction(recorded(gameActions.num).replace("&gt;", ">"))) }
                            catch { case _ : Throwable =>
                                if (confirm.not && actions.num == 1)
                                    UIPerform(game, actions(0))
                                else
                                if (confirm.not && actions.%!(_.isInfo).num == 1 && actions.has(NeedOk).not)
                                    UIPerform(game, actions.%!(_.isInfo).only)
                                else
                                    UIPerform(game, actions(0))
                            }
                        }
                        else
                        if (confirm.not && actions.num == 1)
                            UIPerform(game, actions(0))
                        else
                        if (confirm.not && actions.%!(_.isInfo).num == 1 && actions.has(NeedOk).not)
                            UIPerform(game, actions.%!(_.isInfo).only)
                        else
                        if (confirm.not && actions.%!(_.isInfo).num == 1 && actions.%!(_.isInfo)(0).isInstanceOf[SpellbookAction])
                            UIPerform(game, actions.%!(_.isInfo)(0))
                        else {
                            setup.difficulty(faction) match {
                                case Human | Recorded =>
                                    UIQuestion(faction, game, actions)
                                case Debug =>
                                    UIQuestionDebug(faction, game, actions)
                                case Easy =>
                                    UIPerform(game, faction match {
                                        case GC => Bot3(GC).ask(actions, 0.5)(game)
                                        case CC => Bot3(CC).ask(actions, 0.2)(game)
                                        case BG => Bot3(BG).ask(actions, 0.6)(game)
                                        case YS => Bot3(YS).ask(actions, 0.3)(game)
                                        case SL => BotSL   .ask(actions, 0.2)(game)
                                        case WW => BotWW   .ask(actions, 0.2)(game)
                                        case OW => BotOW   .ask(actions, 0.2)(game)
                                        case AN => BotAN   .ask(actions, 0.2)(game)
                                        // Tombstalker (TS): AI bot decision-making at Easy difficulty
                                        case TS => BotTS   .ask(actions, 0.2)(game)
                                        // Firstborn (FB): AI bot decision-making at Easy difficulty.
                                        // Lowered error 0.2→0.0 because randomization was causing
                                        // bot to pick lower-scored alternatives (e.g. CoF over CG)
                                        // ~14% of the time, which broke the SB priority order.
                                        case FB => BotFB   .ask(actions, 0.0)(game)
                                        // Daemon Sultan (DS): AI bot decision-making at Easy difficulty
                                        case DS => BotDS   .ask(actions, 0.3)(game)
                                        // Tcho-Tcho (TT): AI bot decision-making at Easy difficulty
                                        case TT => BotTT   .ask(actions, 0.2)(game)
                                        case BB => BotBB   .ask(actions, 0.2)(game)
                                        // Defilers Court (DC): bot dispatch (Easy)
                                        case DC => BotDC   .ask(actions, 0.2)(game)
                                        // Faceless Blight (FBE): bot dispatch (Easy)
                                        case FBE => BotFBE  .ask(actions, 0.2)(game)
                                        // Fleshmason (FM): bot dispatch (Easy)
                                        case FM => BotFM   .ask(actions, 0.2)(game)
                                        // Sphinx Worshippers (SW): bot dispatch (Easy)
                                        case SW => BotSW   .ask(actions, 0.2)(game)
                                        // Permeation (PRM): bot dispatch (Easy)
                                        case PRM => BotPRM  .ask(actions, 0.2)(game)
                                        // Xyrious Storm (XSS): bot dispatch (Easy)
                                        case XSS => BotXSS  .ask(actions, 0.2)(game)
                                        // Tribulation (DGT): bot dispatch (Easy)
                                        case DGT => BotDGT  .ask(actions, 0.2)(game)
                                        // The Burrowers Beneath (TB): bot dispatch (Easy)
                                        case TB => BotTB    .ask(actions, 0.2)(game)
                                        // Colour Out of Space (CS): bot dispatch (Easy)
                                        case CS => BotCS    .ask(actions, 0.2)(game)
                                        // The Invasion (TI): bot dispatch (Easy)
                                        case TI => BotTI    .ask(actions, 0.2)(game)
                                        case TRB => BotTRB  .ask(actions, 0.2)(game)
                                    })
                                case Normal =>
                                    UIPerform(game, faction match {
                                        case GC => BotGC   .ask(actions, 0.03)(game)
                                        case CC => BotCC   .ask(actions, 0.03)(game)
                                        case BG => Bot3(BG).ask(actions, 0.03)(game)
                                        case YS => BotYS   .ask(actions, 0.03)(game)
                                        case SL => BotSL   .ask(actions, 0.03)(game)
                                        case WW => BotWW   .ask(actions, 0.03)(game)
                                        case OW => BotOW   .ask(actions, 0.03)(game)
                                        case AN => BotAN   .ask(actions, 0.03)(game)
                                        // Tombstalker (TS): AI bot decision-making at Normal difficulty
                                        case TS => BotTS   .ask(actions, 0.03)(game)
                                        // Firstborn (FB): AI bot decision-making at Normal difficulty
                                        case FB => BotFB   .ask(actions, 0.03)(game)
                                        // Daemon Sultan (DS): AI bot decision-making at Normal difficulty
                                        case DS => BotDS   .ask(actions, 0.03)(game)
                                        // Tcho-Tcho (TT): AI bot decision-making at Normal difficulty
                                        case TT => BotTT   .ask(actions, 0.03)(game)
                                        case BB => BotBB   .ask(actions, 0.03)(game)
                                        // Defilers Court (DC): bot dispatch (Normal)
                                        case DC => BotDC   .ask(actions, 0.03)(game)
                                        // Faceless Blight (FBE): bot dispatch (Normal)
                                        case FBE => BotFBE  .ask(actions, 0.03)(game)
                                        // Fleshmason (FM): bot dispatch (Normal)
                                        case FM => BotFM   .ask(actions, 0.03)(game)
                                        // Sphinx Worshippers (SW): bot dispatch (Normal)
                                        case SW => BotSW   .ask(actions, 0.03)(game)
                                        // Permeation (PRM): bot dispatch (Normal)
                                        case PRM => BotPRM  .ask(actions, 0.03)(game)
                                        // Xyrious Storm (XSS): bot dispatch (Normal)
                                        case XSS => BotXSS  .ask(actions, 0.03)(game)
                                        // Tribulation (DGT): bot dispatch (Normal)
                                        case DGT => BotDGT  .ask(actions, 0.03)(game)
                                        // The Burrowers Beneath (TB): bot dispatch (Normal)
                                        case TB => BotTB    .ask(actions, 0.03)(game)
                                        // Colour Out of Space (CS): bot dispatch (Normal)
                                        case CS => BotCS    .ask(actions, 0.03)(game)
                                        // The Invasion (TI): bot dispatch (Normal)
                                        case TI => BotTI    .ask(actions, 0.03)(game)
                                        case TRB => BotTRB  .ask(actions, 0.03)(game)
                                    })
                                case AllVsHuman =>
                                    val aa = Explode.explode(game, actions)
                                    val fr = setup.seating.but(faction).filter(f => setup.difficulty(f) == AllVsHuman)
                                    val as = filterAttack(aa, fr)
                                    UIPerform(game, faction match {
                                        case GC => BotGC   .ask(as, 0.03)(game)
                                        case CC => BotCC   .ask(as, 0.03)(game)
                                        case BG => Bot3(BG).ask(as, 0.03)(game)
                                        case YS => BotYS   .ask(as, 0.03)(game)
                                        case SL => BotSL   .ask(as, 0.03)(game)
                                        case WW => BotWW   .ask(as, 0.03)(game)
                                        case OW => BotOW   .ask(as, 0.03)(game)
                                        case AN => BotAN   .ask(as, 0.03)(game)
                                        // Tombstalker (TS): AI bot decision-making at AllVsHuman difficulty
                                        case TS => BotTS   .ask(as, 0.03)(game)
                                        // Firstborn (FB): AI bot decision-making at AllVsHuman difficulty
                                        case FB => BotFB   .ask(as, 0.03)(game)
                                        // Daemon Sultan (DS): AI bot decision-making at AllVsHuman difficulty
                                        case DS => BotDS   .ask(as, 0.03)(game)
                                        // Tcho-Tcho (TT): AI bot decision-making at AllVsHuman difficulty
                                        case TT => BotTT   .ask(as, 0.03)(game)
                                        // Bubastis (BB): placeholder until BotBB is implemented (Task 3.16.1)
                                        case BB => Bot3(BB).ask(as, 0.03)(game)
                                        // Defilers Court (DC): bot dispatch (AllVsHuman)
                                        case DC => BotDC   .ask(as, 0.03)(game)
                                        // Faceless Blight (FBE): bot dispatch (AllVsHuman)
                                        case FBE => BotFBE  .ask(as, 0.03)(game)
                                        // Fleshmason (FM): bot dispatch (AllVsHuman)
                                        case FM => BotFM   .ask(as, 0.03)(game)
                                        // Sphinx Worshippers (SW): bot dispatch (AllVsHuman)
                                        case SW => BotSW   .ask(as, 0.03)(game)
                                        // Permeation (PRM): bot dispatch (AllVsHuman)
                                        case PRM => BotPRM  .ask(as, 0.03)(game)
                                        // Xyrious Storm (XSS): bot dispatch (AllVsHuman)
                                        case XSS => BotXSS  .ask(as, 0.03)(game)
                                        // Tribulation (DGT): bot dispatch (AllVsHuman)
                                        case DGT => BotDGT  .ask(as, 0.03)(game)
                                        // The Burrowers Beneath (TB): bot dispatch (AllVsHuman)
                                        case TB => BotTB    .ask(as, 0.03)(game)
                                        // Colour Out of Space (CS): bot dispatch (AllVsHuman)
                                        case CS => BotCS    .ask(as, 0.03)(game)
                                        // The Invasion (TI): bot dispatch (AllVsHuman)
                                        case TI => BotTI    .ask(as, 0.03)(game)
                                        case TRB => BotTRB  .ask(as, 0.03)(game)
                                    })


                                case d => throw new Error("Unknown difficulty " + d)
                            }

                        }
                }
            }

            val mapBitmapSmall = new CachedBitmap(mapSmall)
            val mapBitmapBig = new CachedBitmap(mapBig)
            var map = mapBitmapSmall

            // Round 8 Bug 53: shared GlyphPlacement engine. Used by findAnother (random
            // valid placement for unit layout) and findStaticGlyphPos (deterministic
            // position for dynamic-start faction glyphs — FB, TS, etc.).
            // Library and Dreamlands: separate placement bitmaps for vertical and horizontal orientations.
            // Create both up front; activeGlyphPlacer switches based on orientation in drawMap.
            val glyphPlacerV = new GlyphPlacement(board.id, board.isJoinedMap, board.tunnelMarks(false))
            val glyphPlacerH = if (board.isJoinedMap) new GlyphPlacement(board.id + "-h", true, board.tunnelMarks(true)) else glyphPlacerV
            var activeGlyphPlacer = glyphPlacerV
            def place = activeGlyphPlacer.place
            val findAnother = (x : Int, y : Int) => activeGlyphPlacer.findAnother(x, y)
            // Cache glyph positions: glyphs are static (same position every render).
            // Without caching, findStaticGlyphPos scans the entire placement bitmap
            // on every map redraw — consuming 85% of all CPU time.
            val glyphPosCache = scala.collection.mutable.Map[(Int, Int), (Int, Int)]()
            var glyphPosCacheHorizontal : Boolean = false
            def findStaticGlyphPos(gx : Int, gy : Int, explicitRegionColor : Int = -1) : (Int, Int) =
                glyphPosCache.getOrElseUpdate((gx, gy), activeGlyphPlacer.findStaticGlyphPos(gx, gy, halfGlyph = (33 * board.unitScale).toInt, halfGate = (38 * board.unitScale).toInt, maxRadius = (200 * board.unitScale).toInt, explicitRegionColor = explicitRegionColor))

            case object DesecrationToken extends FactionUnitClass(YS, "Desecration", Token, 0)
            case object WebToken extends UnitClass("Web Token", Token, 0)
            case object IceAgeToken extends FactionUnitClass(WW, "Ice Age", Token, 0)
            case object Cathedral extends FactionUnitClass(AN, "Cathedral", Token, 0)
            // Firstborn (FB): Crater rendered as Token (same pattern as Cathedral) so rank() doesn't crash
            case object Crater extends FactionUnitClass(FB, "Crater", Token, 0)
            // Daemon Sultan (DS): Chaos Gate rendered as Token
            case object ChaosGate extends FactionUnitClass(DS, "Chaos Gate", Token, 0)
            // The Invasion (TI): Lord's Shadow — a Gate-like object with no Controlling
            // Unit by default — rendered as a distinctly-tinted Gate token so it reads
            // differently from an ordinary Gate on the map.
            case object LordsShadowGate extends FactionUnitClass(TI, "Lord's Shadow", Token, 3)
            // Colour Out of Space (CS): PrismaticWell (the corrupted-Gate render Token) now lives at
            // top level in FactionCS.scala so the faction overlay card can list it; still referenced
            // here for the map render.
            case object Gate extends UnitClass("Gate", Token, 3)
            case object FactionGlyph extends UnitClass("Faction Glyph", Token, 0)
            // Round 8 Bug 53: separate UnitClass for the on-map dynamic-start glyph render.
            // Used by FB and TS to draw their starting glyph on the map at 66x66 (smaller than
            // the 100x100 used in faction status panels). The DrawRect for StartingGlyph
            // dispatches to fb-glyph or ts-glyph based on the faction passed to DrawItem.
            case object StartingGlyph extends UnitClass("Starting Glyph", Token, 0)
            // Primeval: the Glacier token on a glaciated Area (over the Gate when there is one)
            case object GlacierToken extends UnitClass("Glacier", Token, 0)
            // Shaggai: a Worm of Ghroth, and the marker on an Eradicated Area
            case object WormToken extends UnitClass("Worm of Ghroth", Token, 0)
            case object EradicationToken extends UnitClass("Eradication Marker", Token, 0)

            // Per-render cache: per-unit-class shrink ratio applied during placement
            // and rendering on library maps. Populated at the start of drawMap. Sprites
            // without an entry (or with entry == 1.0) render at full size.
            // Class-global: any region forcing shrink shrinks every instance of that
            // class on the map for visual consistency.
            val classShrink = scala.collection.mutable.Map[UnitClass, Double]()
            // Per-game cache: bounding box geometry for each region in placement-bitmap
            // coords (regionWidth, availableHeightAboveGate). Built from one full scan
            // of the placement bitmap on first library-map render.
            val regionGeom = scala.collection.mutable.Map[Region, (Int, Int)]()
            val regionArea = scala.collection.mutable.Map[Region, Int]()
            // Pixel centroid (mean of all region pixels) per region. Used to auto-center
            // the gate icon for non-tome library regions where the hand-coded XY is in
            // Map.scala (and may be off-kilter for some bitmaps — e.g. Lake of Hali
            // Overlook in library3-place.webp where the region shape differs from
            // library5-place.webp despite the same hand-coded XY).
            val regionCentroid = scala.collection.mutable.Map[Region, (Int, Int)]()
            // Uniform shrink applied to EVERY object (units, gates, tokens, etc.) in
            // regions that meet the "small region" criterion (library maps only,
            // bbox area ≤ Gloomloft 5U). Factor 0.852 is the midpoint of the average
            // shrinkage needed to bring large units down to 1.30× cultist height —
            // computed one-off across all unit protos (see Region Geometry analysis).
            val regionUniformShrink = scala.collection.mutable.Map[Region, Double]()
            var regionGeomComputed = false
            // Maps where Units are sized and placed to stay inside their Areas. The Library measures its
            // rooms as boxes; the others measure the Areas themselves.
            val fitAreas = board.isShaggaiMap || board.isPrimevalMap || board.isDreamlandsMap || board.isYuggothMap
            val smallAreas = board.isLibraryMap || fitAreas
            // fitAreas: which way round the Area sizes were measured, and what each Area was last laid out for
            var geomHorizontal = true
            var areaLaidOut : Map[Region, String] = Map()
            val shaggaiCentre = scala.collection.mutable.Map[Region, (Int, Int)]()
            val shaggaiWormSpots = scala.collection.mutable.Map[(Region, Boolean, Int), (Int, Int)]()
            // Constants tied to the resize redesign (computed one-off from bitmaps).
            //   SmallRegionAreaCutoff = Gloomloft 5U bbox area in placement-bitmap pixels.
            //   SmallRegionUniformShrink = 1 − (avg(% needed to bring proto.maxDim > 1.3×cultist
            //                                       down to 1.3× cultist) / 2)  =  0.852.
            //   LargeUnitTriggerMaxDim = 1.60 × cultist height = 96 (only applies to non-small regions).
            val SmallRegionAreaCutoff = 154128
            val SmallRegionUniformShrink = 0.852
            val LargeUnitTriggerMaxDim = 96

            // L/T-region balanced placement table. Same data as the Library at Celaeno
            // mirror; see that file (and Region Geometry/lt-partitions.json) for derivation.
            // v3 (2026-05-21) — partition cuts revised per user feedback. Mirror of
            // Library at Celaeno table; see that file for derivation.
            val lt5U : List[(String, List[(Int, Int, Int, Int, Double)])] = List(
                "Yr and the Nhhngr" -> List(
                    (120,  627,  165,  913,   6.4),
                    (166,  627,  429,  927,  57.6),
                    (430,  627,  503,  920,  13.4),
                    (187,  928,  429, 1067,  22.5)
                ),
                "Guardian under the Lake" -> List(
                    (1115, 627, 1273,  925, 19.7),
                    (1274, 627, 1533,  925, 36.0),
                    (1534, 627, 1676,  925, 19.7),
                    (1274, 926, 1533, 1139, 24.6)
                ),
                "Gloomloft" -> List(
                    (580, 1106,  768, 1230, 19.6),
                    (769,  897, 1036, 1235, 80.4)
                ),
                "Larvae of the Outer Gods" -> List(
                    (1102, 1169, 1335, 1462, 24.3),
                    (1336, 1178, 1694, 1768, 75.7)
                )
            )
            val lt5L : List[(String, List[(Int, Int, Int, Int, Double)])] = List(
                "Red Hall" -> List(
                    (1504, 2242, 1653, 2374, 11.2),
                    (1384, 2375, 1651, 2589, 88.8)
                ),
                // v5: Black Hall top cut at Red Hall's top line (y=2242).
                "Black Hall" -> List(
                    (1183, 2031, 1290, 2241,  9.0),
                    (1175, 2242, 1349, 2629, 46.2),
                    (1181, 2630, 1442, 2862, 44.8)
                ),
                // v4: Charnel vertical moved 1380 → 1350.
                "Charnel Hall" -> List(
                    (1215, 2905, 1349, 3425, 62.4),
                    (1350, 2905, 1520, 3391, 37.6)
                ),
                "The Crawling Ones" -> List(
                    (1384, 2989, 1553, 3442, 39.3),
                    (1554, 2913, 1653, 3442, 60.7)
                )
            )
            val LtPartitions : Map[(String, String), List[(Int, Int, Int, Int, Double)]] = (
                lt5U.map { case (n, parts) => ("library5",  n) -> parts } ++
                lt5L.map { case (n, parts) => ("library5",  n) -> parts } ++
                lt5U.map { case (n, parts) => ("library35", n) -> parts } ++
                List(("library3", "Fountain") -> List(
                    // v5: Fountain lower cut 905 → 920.
                    ( 560,  649, 1086,  770, 55.6),
                    ( 828,  771, 1037,  919, 33.6),
                    ( 832,  920, 1037, 1015, 10.8)
                ))
            ).toMap

            def findWeighted(ox : Int, oy : Int, r : Region) : (Int, Int) = {
                LtPartitions.get((board.id, r.name)) match {
                    case Some(parts) =>
                        val totalPct = parts.map(_._5).sum
                        var pick = scala.math.random() * totalPct
                        var chosen = parts.head
                        var i = 0
                        while (i < parts.size) {
                            pick -= parts(i)._5
                            if (pick <= 0) { chosen = parts(i); i = parts.size }
                            else i += 1
                        }
                        val (x1, y1, x2, y2, _) = chosen
                        activeGlyphPlacer.findAnotherInBox(ox, oy, x1, y1, x2, y2)
                    case None => activeGlyphPlacer.findAnother(ox, oy)
                }
            }

            case class DrawRect(key : String, tint : |[Processing], x : Int, y : Int, width : Int, height : Int, cx : Int = 0, cy : Int = 0, alpha : Double = 1.0, rotation : Double = 0.0, splitTint : |[Processing] = None, cropBottomFrac : Double = 0.0, outline : Boolean = false)

            case class DrawItem(region : Region, faction : Faction, unit : UnitClass, health : UnitHealth, tags : $[UnitState], x : Int, y : Int, parasiteOrig : |[(Faction, UnitClass)] = None, cropBottomFrac : Double = 0.0) {
                val defaultProcessing = Processing(None, None, None)

                val tint = faction @@ {
                    case GC => Processing(|("#77a055"), |("#222222"), None)
                    case CC => Processing(|("#4977b3"), |("#111111"), None)
                    case BG => Processing(|("#cd3233"), None, |("#555555"))
                    case YS => Processing(|("#ffd000"), |("#663344"), None)
                    case WW => Processing(|("#88a9be"), |("#5577aa"), None)
                    case SL => Processing(|("#db6a33"), |("#4a1a1a"), None)
                    case OW => Processing(|("#6c4296"), None, |("#4c4c4c"))
                    case AN => Processing(|("#47a5bc"), |("#333333"), None)
                    // Tombstalker (TS): faction color (pale green #BDE0BC) for unit rendering
                    case TS => Processing(|("#BDE0BC"), |("#333333"), None)
                    // Firstborn (FB): faction color (magenta/pink #CB307E) for unit rendering
                    case FB => Processing(|("#CB307E"), |("#333333"), None)
                    // Daemon Sultan (DS): faction color
                    case DS => Processing(|("#3A2825"), None, |("#120E0C"))
                    // Tcho-Tcho (TT): dominant pink from faction glyph
                    case TT => Processing(|("#fc9ca0"), |("#333333"), None)
                    // Bubastis (BB): gold tone (placeholder until final art, Task 3.9.1)
                    case BB => Processing(|("#c8a84b"), |("#333333"), None)
                    // Defilers Court (DC): gold tone per glyph
                    case DC => Processing(|("#F0EDA8"), |("#333333"), None)
                    // Faceless Blight (FBE): deep mossy green #3d5f1c — multiply-only
                    // (source sprites are white silhouettes; multiply alone = exact color)
                    case FBE => Processing(None, None, None, |("#3d5f1c"))
                    // Fleshmason (FM): pale pink #f3c8c8
                    case FM => Processing(|("#f3c8c8"), None, None)
                    // Permeation (PRM): deep red #9d1b0c — multiply-only
                    case PRM => Processing(None, None, None, |("#9d1b0c"))
                    // Xyrious Storm (XSS): stormy blue-grey #4a6b7a
                    case XSS => Processing(|("#4a6b7a"), None, None)
                    // Colour Out of Space (CS): placeholder with no tint
                    case CS => Processing(None, None, None)
                    // The Invasion (TI): faction red #94382b
                    case TI => Processing(|("#94382b"), |("#333333"), None)
                    // The Burrowers Beneath (TB): earthy brown #8b6914
                    case TB => Processing(|("#8b6914"), |("#333333"), None)
                    // Sphinx Worshippers (SW): light lavender #b8abd5
                    case SW => Processing(|("#b8abd5"), |("#333333"), None)
                    // Library map units: no tint (use original icon images)
                    case LibraryFaction => defaultProcessing
                    // Yuggoth Phase 2: The Watcher — grey tint (no bespoke art yet; see
                    // the on-map draw site comment). Matches the guide's own description
                    // of its physical token as a grey piece with a white outline.
                    case TheWatcherFaction => Processing(|("#888888"), |("#333333"), None)
                    case _  => defaultProcessing
                }

                val neutralTint = faction @@ {
                    case GC => Processing(|("#77a055"), |("#222222"), None)
                    case CC => Processing(|("#4977b3"), |("#111111"), None)
                    case BG => Processing(|("#cd3233"), None, |("#555555"))
                    case YS => Processing(|("#ffd000"), |("#663344"), None)
                    case WW => Processing(|("#88a9be"), |("#5577aa"), None)
                    case SL => Processing(|("#db6a33"), |("#4a1a1a"), None)
                    case OW => Processing(|("#6c4296"), None, |("#4c4c4c"))
                    case AN => Processing(|("#47a5bc"), |("#333333"), None)
                    case TS => Processing(|("#BDE0BC"), |("#333333"), None)
                    case FB => Processing(|("#CB307E"), |("#333333"), None)
                    case DS => Processing(|("#3A2825"), None, |("#120E0C"))
                    case TT => Processing(|("#fc9ca0"), |("#333333"), None)
                    case BB => Processing(|("#c8a84b"), |("#333333"), None)
                    case DC => Processing(|("#F0EDA8"), |("#333333"), None)
                    case FBE => Processing(None, None, None, |("#3d5f1c"))
                    case PRM => Processing(None, None, None, |("#9d1b0c"))
                    case XSS => Processing(|("#4a6b7a"), None, None)
                    case DGT => Processing(|("#808080"), |("#333333"), None)
                    case TRB => Processing(|("#5b4a6b"), |("#333333"), None)
                    case TB => Processing(|("#8b6914"), |("#333333"), None)
                    case CS => Processing(None, None, None)
                    case TI => Processing(|("#94382b"), |("#333333"), None)
                    case SW => Processing(|("#b8abd5"), |("#333333"), None)
                    case TheWatcherFaction => Processing(|("#888888"), |("#333333"), None)
                    case _  => defaultProcessing
                }

                // Sphinx Worshippers (SW) own units: same single "color" pass the designer
                // preview uses (sections.js unitArt), so in-game colours match the preview.
                val swTint = Processing(|("#b8abd5"), None, None)

                def proto : DrawRect = unit match {
                    case Gate => DrawRect("gate", None, x - 38, y - 38, 76, 76)
                    case GlacierToken => DrawRect("prim-glacier", None, x - (42 * board.unitScale).toInt, y - (42 * board.unitScale).toInt, (84 * board.unitScale).toInt, (84 * board.unitScale).toInt)

                    case WormToken => DrawRect("shaggai-worm", None, x - (36 * board.unitScale).toInt, y - (36 * board.unitScale).toInt, (72 * board.unitScale).toInt, (72 * board.unitScale).toInt)
                    case EradicationToken => DrawRect("shaggai-eradication", None, x - (56 * board.unitScale).toInt, y - (56 * board.unitScale).toInt, (112 * board.unitScale).toInt, (112 * board.unitScale).toInt)

                    case Acolyte => faction match {
                        case BG => DrawRect("bg-acolyte", None, x - 17, y - 54, 39, 60)
                        case CC => DrawRect("cc-acolyte", None, x - 17, y - 54, 38, 60)
                        case GC => DrawRect("gc-acolyte", None, x - 17, y - 54, 40, 59)
                        case YS => DrawRect("ys-acolyte", None, x - 17, y - 54, 39, 61)
                        case SL => DrawRect("sl-acolyte", None, x - 17, y - 54, 38, 60)
                        case WW => DrawRect("ww-acolyte", None, x - 17, y - 52, 40, 58)
                        case OW => DrawRect("ow-acolyte", None, x - 17, y - 54, 38, 60)
                        case AN => DrawRect("an-acolyte", None, x - 17, y - 54, 39, 60)
                        // Tombstalker (TS): acolyte unit sprite
                        case TS => DrawRect("ts-acolyte", |(tint), x - 17, y - 54, 39, 60)
                        case TT => DrawRect("tt-acolyte", |(tint), x - 17, y - 54, 39, 60)
                        // Firstborn (FB): acolyte unit sprite
                        case FB => DrawRect("fb-acolyte", |(tint), x - 17, y - 54, 39, 60)
                        // Daemon Sultan (DS): acolyte unit sprite
                        case DS => DrawRect("ds-acolyte", None, x - 17, y - 54, 38, 60)
                        // Bubastis (BB): acolyte unit sprite (placeholder until Task 3.9.1)
                        case BB => DrawRect("bb-acolyte", |(tint), x - 17, y - 54, 39, 60)
                        // Defilers Court (DC): acolyte unit sprite
                        case DC => DrawRect("dc-acolyte", |(tint), x - 17, y - 54, 39, 60)
                        // Faceless Blight (FBE): DC acolyte sprite tinted FBE-green (the correct
                        // Cultist colour comes from the #3d5f1c multiply — do NOT recolor the art),
                        // plus a thin crisp white keyline (outline=true) so it reads like every unit.
                        case FBE => DrawRect("dc-acolyte", |(tint), x - 17, y - 54, 39, 60, outline = true)
                        // Fleshmason (FM): DC acolyte sprite tinted FM-pink, white keyline
                        case FM => DrawRect("dc-acolyte", |(tint), x - 17, y - 54, 39, 60, outline = true)
                        // Permeation (PRM): use PRM unit silhouette
                        case PRM => DrawRect("prm-acolyte", |(tint), x - 17, y - 54, 39, 60, outline = true)
                        // Xyrious Storm (XSS): placeholder acolyte sprite (reuse dc-acolyte tinted)
                        case XSS => DrawRect("dc-acolyte", |(tint), x - 17, y - 54, 39, 60)
                        // Tribulation (DGT): acolyte sprite
                        case DGT => DrawRect("dgt-acolyte", None, x - 17, y - 54, 39, 60)
                        // Tribulation v16 (TRB): acolyte sprite (unrelated designer faction from DGT above)
                        case TRB => DrawRect("trb-acolyte", None, x - 17, y - 54, 39, 60)
                        case TB => DrawRect("tb-cadavolyte", None, x - 17, y - 54, 39, 60)
                        // Colour Out of Space (CS): acolyte unit sprite
                        case CS => DrawRect("cs-acolyte", None, x - 17, y - 54, 34, 60)
                        // Sphinx Worshippers (SW): exactly what the designer preview shows for a
                        // Cultist with no uploaded map image: gc-acolyte tinted with the faction
                        // colour (swTint). sw-acolyte.webp is a pre-coloured PINK sprite; do NOT use it.
                        case SW => DrawRect("gc-acolyte", |(swTint), x - 17, y - 54, 40, 59)
                        case _ => null
                    }

                    // Yuggoth Phase 4: Brain Cylinder. Pre-colored per-faction art from Fandom wiki
                    // exists for base game factions; homebrews use recolored neutral grey versions.
                    // Each faction has its own brain-cylinder.webp matching its color scheme.
                    case BrainCylinderCultist => faction match {
                        case GC => DrawRect("gc-brain-cylinder", None, x - 25, y - 25, 50, 50)
                        case CC => DrawRect("cc-brain-cylinder", None, x - 25, y - 25, 50, 50)
                        case BG => DrawRect("bg-brain-cylinder", None, x - 25, y - 25, 50, 50)
                        case YS => DrawRect("ys-brain-cylinder", None, x - 25, y - 25, 50, 50)
                        case WW => DrawRect("ww-brain-cylinder", None, x - 25, y - 25, 50, 50)
                        case SL => DrawRect("sl-brain-cylinder", None, x - 25, y - 25, 50, 50)
                        case OW => DrawRect("ow-brain-cylinder", None, x - 25, y - 25, 50, 50)
                        case AN => DrawRect("an-brain-cylinder", None, x - 25, y - 25, 50, 50)  // Recoloured from the DS figure (wiki has only an AN token)
                        case DS => DrawRect("ds-brain-cylinder", None, x - 25, y - 25, 50, 50)
                        case TT => DrawRect("tt-brain-cylinder", None, x - 25, y - 25, 50, 50)
                        case BB => DrawRect("bb-brain-cylinder", None, x - 25, y - 25, 50, 50)
                        case TS => DrawRect("ts-brain-cylinder", None, x - 25, y - 25, 50, 50)
                        case FB => DrawRect("fb-brain-cylinder", None, x - 25, y - 25, 50, 50)
                        case DC => DrawRect("dc-brain-cylinder", None, x - 25, y - 25, 50, 50)
                        case FBE => DrawRect("fbe-brain-cylinder", None, x - 25, y - 25, 50, 50)
                        case FM => DrawRect("fm-brain-cylinder", None, x - 25, y - 25, 50, 50)
                        case PRM => DrawRect("prm-brain-cylinder", None, x - 25, y - 25, 50, 50)
                        case XSS => DrawRect("xss-brain-cylinder", None, x - 25, y - 25, 50, 50)
                        case CS => DrawRect("cs-brain-cylinder", None, x - 25, y - 25, 50, 50)
                        case TI => DrawRect("ti-brain-cylinder", None, x - 25, y - 25, 50, 50)
                        case TB => DrawRect("tb-brain-cylinder", None, x - 25, y - 25, 50, 50)
                        case SW => DrawRect("sw-brain-cylinder", None, x - 25, y - 25, 50, 50)
                        case DGT => DrawRect("dgt-brain-cylinder", None, x - 25, y - 25, 50, 50)
                        case TRB => DrawRect("trb-brain-cylinder", None, x - 25, y - 25, 50, 50)
                        case _ => DrawRect("ds-brain-cylinder", None, x - 25, y - 25, 50, 50)  // Fallback to DS
                    }

                    // Mind Parasite: split color — left half THIS cultist's original
                    // faction, right half insect owner. parasiteOrig is resolved per
                    // individual figure at construction (see the factionlike loop);
                    // must NOT fall back to a region-wide lookup, or two parasitized
                    // cultists of different original factions in the same area would
                    // both take the first one's color.
                    // Draws the figure's OWN original sprite (faction Acolyte, Earth Cat, ...) at its
                    // normal size, split with the insect owner's colour. Old saves without a tracked
                    // original class fall back to that faction's Acolyte.
                    case MindParasiteCultist =>
                        val (of, ouc) = parasiteOrig.|((faction, Acolyte))
                        val base = DrawItem(null, of, ouc, Alive, $, x, y).proto
                        if (base != null) base.copy(splitTint = |(tint))
                        else DrawRect("ts-acolyte", |(DrawItem(null, of, Acolyte, Alive, $, 0, 0).tint), x - 17, y - 54, 39, 60, splitTint = |(tint))

                    case HighPriest => faction match {
                        case BG => DrawRect("bg-high-priest", None, x - 35, y - 60, 70, 68)
                        case CC => DrawRect("cc-high-priest", None, x - 35, y - 60, 70, 69)
                        case GC => DrawRect("gc-high-priest", None, x - 35, y - 60, 70, 67)
                        case YS => DrawRect("ys-high-priest", None, x - 35, y - 60, 70, 66)
                        case SL => DrawRect("sl-high-priest", None, x - 35, y - 60, 70, 69)
                        case WW => DrawRect("ww-high-priest", None, x - 35, y - 60, 70, 67)
                        case OW => DrawRect("ow-high-priest", None, x - 35, y - 60, 70, 66) // Left to do
                        case AN => DrawRect("an-high-priest", None, x - 35, y - 60, 70, 66) // Left to do
                        // Firstborn (FB): high priest unit sprite (FB cannot recruit HP, but sprite is defined)
                        case FB => DrawRect("fb-high-priest", |(tint), x - 35, y - 60, 70, 66)
                        // Daemon Sultan (DS): high priest unit sprite
                        case DS => DrawRect("ds-high-priest", None, x - 35, y - 60, 70, 66)
                        // Tombstalker (TS): high priest unit sprite
                        case TS => DrawRect("ts-high-priest", |(tint), x - 35, y - 60, 70, 66)
                        case TT => DrawRect("tt-high-priest", |(tint), x - 35, y - 60, 70, 68)
                        case TB => DrawRect("tb-high-priest", None, x - 35, y - 60, 70, 67)
                        // Colour Out of Space (CS): high priest unit sprite
                        case CS => DrawRect("cs-high-priest", None, x - 34, y - 60, 69, 66)
                        // Tribulation (DGT): high priest unit sprite
                        case DGT => DrawRect("dgt-high-priest", None, x - 35, y - 60, 70, 66)
                        case _ => DrawRect("gc-high-priest", |(tint), x - 35, y - 60, 70, 66)
                    }

                    case FactionGlyph => faction match {
                        case BG => DrawRect("bg-glyph", None, x - 50, y - 50, 100, 100)
                        case CC => DrawRect("cc-glyph", None, x - 50, y - 50, 100, 100)
                        case GC => DrawRect("gc-glyph", None, x - 50, y - 50, 100, 100)
                        case YS => DrawRect("ys-glyph", None, x - 51, y - 50, 102, 100)
                        case SL => DrawRect("sl-glyph", None, x - 50, y - 50, 100, 102)
                        case WW => DrawRect("ww-glyph", None, x - 50, y - 50, 100, 100)
                        case OW => DrawRect("ow-glyph", None, x - 50, y - 50, 100, 100)
                        case AN => DrawRect("an-glyph", None, x - 50, y - 50, 100, 101)
                        // Tombstalker (TS): faction glyph sprite (100x100, matches all other factions).
                        // Used by the faction status panel. On-map dynamic-start render uses StartingGlyph instead.
                        case TS => DrawRect("ts-glyph", None, x - 50, y - 50, 100, 100)
                        // Firstborn (FB): faction glyph sprite (100x100, matches all other factions).
                        // Used by the faction status panel. On-map dynamic-start render uses StartingGlyph instead.
                        case FB => DrawRect("fb-glyph", None, x - 50, y - 50, 100, 100)
                        // Daemon Sultan (DS): faction glyph sprite
                        case DS => DrawRect("ds-glyph", None, x - 50, y - 50, 100, 100)
                        // Tcho-Tcho (TT): faction glyph sprite (placeholder: n-star-vampire)
                        case TT => DrawRect("tt-glyph", |(tint), x - 50, y - 50, 100, 100)
                        // Bubastis (BB): faction glyph sprite (placeholder until Task 3.9.3).
                        // BB Implementation Guide ¶217: bb-glyph-hb is ONLY FOR THE FACTION PICKER,
                        // NOT FOR THE GAME ITSELF. In-game rendering always uses the standard
                        // bb-glyph regardless of the BBAlternateSpellbooks option.
                        case BB => DrawRect("bb-glyph", |(tint), x - 50, y - 50, 100, 100)
                        // Defilers Court (DC): faction glyph sprite
                        case DC => DrawRect("dc-glyph", |(tint), x - 50, y - 50, 100, 100)
                        case FBE => DrawRect("fbe-glyph", None, x - 50, y - 50, 100, 100)
                        case FM => DrawRect("fm-glyph", None, x - 50, y - 50, 100, 100)
                        case PRM => DrawRect("prm-glyph", None, x - 50, y - 50, 100, 100)
                        case XSS => DrawRect("xss-glyph", None, x - 50, y - 50, 100, 100)
                        case DGT => DrawRect("dgt-glyph", None, x - 50, y - 50, 100, 100)
                        // Tribulation v16 (TRB): faction glyph sprite (unrelated designer faction from DGT above)
                        case TRB => DrawRect("trb-glyph", None, x - 50, y - 50, 100, 100)
                        case TB => DrawRect("tb-glyph", None, x - 50, y - 50, 100, 100)
                        // Colour Out of Space (CS): faction glyph sprite
                        case CS => DrawRect("cs-glyph", None, x - 50, y - 50, 100, 100)
                        // The Invasion (TI): faction glyph sprite
                        case TI => DrawRect("ti-glyph", |(tint), x - 50, y - 50, 100, 100)
                        // Sphinx Worshippers (SW): faction glyph sprite
                        case SW => DrawRect("sw-glyph", None, x - 50, y - 50, 100, 100)
                        // FCG #1 / §3.18.1: non-null fallback so unknown factions still render a safe placeholder
                        // instead of crashing the canvas pipeline. GC glyph is the conventional default.
                        case _ => DrawRect("gc-glyph", |(tint), x - 50, y - 50, 100, 100)
                    }

                        case Ghoul         => DrawRect("bg-ghoul", None, x - 20, y - 40, 39, 47)
                        case Fungi         => DrawRect("bg-fungi", None, x - 40, y - 73, 72, 80)
                        case DarkYoung     => DrawRect("bg-dark-young", None, x - 53, y - 122, 83, 131)
                        case ShubNiggurath => DrawRect("bg-shub", None, x - 69, y - 173, 132, 185, 0, 10)

                        case Nightgaunt    => DrawRect("cc-nightgaunt", None, x - 36, y - 82, 69, 90, -1, 0)
                        case FlyingPolyp   => DrawRect("cc-flying-polyp", None, x - 36, y - 81, 73, 90, 10, 0)
                        case HuntingHorror => DrawRect("cc-hunting-horror", None, x - 86, y - 70, 166, 77)
                        case Nyarlathotep  => DrawRect("cc-nyarly", None, x - 50, y - 155, 106, 163)

                        case DeepOne       => DrawRect("gc-deep-one", None, x - 16, y - 25, 36, 31, 0, -5)
                        case Shoggoth      => DrawRect("gc-shoggoth", None, x - 31, y - 62, 63, 69)
                        case Starspawn     => DrawRect("gc-starspawn", None, x - 35, y - 63, 69, 70)
                        case Cthulhu       => DrawRect("gc-cthulhu", None, x - 65, y - 209, 117, 225, 0, 50)

                        case Undead        => DrawRect("ys-undead", None, x - 27, y - 49, 44, 54, -5, 0)
                        case Byakhee       => DrawRect("ys-byakhee", None, x - 32, y - 64, 57, 70)
                        case KingInYellow  => DrawRect("ys-king-in-yellow", None, x - 44, y - 111, 85, 116)
                        case Hastur        => DrawRect("ys-hastur", None, x - 87, y - 163, 150, 170)

                        case Wizard        => DrawRect("sl-wizard", None, x - 23, y - 33, 45, 41)
                        case SerpentMan    => DrawRect("sl-serpent-man", None, x - 34, y - 76, 70, 85, 3, 0)
                        case FormlessSpawn => DrawRect("sl-formless-spawn", None, x - 38, y - 85, 78, 94)
                        case Tsathoggua    => DrawRect("sl-tsathoggua", None, x - 75, y - 133, 152, 146)

                        case Wendigo       => DrawRect("ww-wendigo", None, x - 26, y - 62, 56, 68)
                        case GnophKeh      => DrawRect("ww-gnoph-keh", None, x - 30, y - 88, 61, 95)
                        case RhanTegoth    => DrawRect("ww-rhan-tegoth", None, x - 74, y - 128, 153, 135)
                        case Ithaqua       => DrawRect("ww-ithaqua", None, x - 112, y - 192, 164, 202)

                        case Mutant        => DrawRect("ow-mutant", None, x - 20, y - 52, 40, 58)
                        case Abomination   => DrawRect("ow-abomination", None, x - 30, y - 76, 62, 82)
                        case SpawnOW       => DrawRect("ow-spawn-of-yog-sothoth", None, x - 49, y - 94, 91, 100, 3, 3)
                        case YogSothoth    => DrawRect("ow-yog-sothoth", None, x - 82, y - 162, 132, 174)

                        case UnMan         => DrawRect("an-un-man", None, x - 24, y - 60, 48, 65)
                        case Reanimated    => DrawRect("an-reanimated", None, x - 28, y - 62, 57, 65)
                        case Yothan        => DrawRect("an-yothan", None, x - 61, y - 85, 122, 90)

                    // Tombstalker (TS): monster and GOO unit sprites (TombHerd, DeepTendril, Gla'aki)
                    case TombHerd      => DrawRect("ts-tomb-herd", |(tint), x - 30, y - 70, 60, 80)
                    case DeepTendril   => DrawRect("ts-tendril",    |(tint), x - 30, y - 75, 60, 85)
                    case Glaaki        => DrawRect("ts-glaaki",     |(tint), x - 45, y - 120, 90, 130)

                    // Firstborn (FB): monster, GOO, and building unit sprites
                    case Desiccated      => DrawRect("fb-desiccated",   |(tint), x - 30, y - 72, 60, 78)
                    case RevenantOfKnaa  => DrawRect("fb-revenant",     |(tint), x - 45, y - 98, 90, 105)
                    // Firstborn (FB): Ghatanothoa GOO — large unit
                    case Ghatanothoa     => DrawRect("fb-ghatanothoa",  |(tint), x - 48, y - 160, 96, 176)
                    case Crater          => DrawRect("fb-crater",       |(tint), x - 36, y - 36, 72, 72)

                    // Daemon Sultan (DS): larva, avatar, and chaos gate unit sprites
                    case LarvaThesis      => DrawRect("ds-larva-thesis", None, x - 37, y - 46, 73, 52)
                    case LarvaAntithesis  => DrawRect("ds-larva-antithesis", None, x - 46, y - 61, 92, 68)
                    case LarvaSynthesis   => DrawRect("ds-larva-synthesis", None, x - 39, y - 87, 78, 95, rotation = 5.0)
                    case AvatarThesis     => DrawRect("ds-avatar-thesis", None, x - 67, y - 74, 133, 87)
                    case AvatarAntithesis => DrawRect("ds-avatar-antithesis", None, x - 70, y - 89, 139, 104)
                    case AvatarSynthesis  => DrawRect("ds-avatar-synthesis", None, x - 70, y - 170, 141, 187, rotation = 10.0)

                    // Tcho-Tcho (TT): unit sprites (placeholder: n-star-vampire for all)
                    case ProtoShoggoth   => DrawRect("tt-proto-shoggoth", |(tint), x - 30, y - 108, 60, 108)
                    case UbboSathla      => DrawRect("tt-ubbo-sathla",    |(tint), x - 48, y - 107, 96, 107)

                    // Bubastis (BB): unit sprites (task 3.9.1)
                    // Sizing calibrated against GC reference sprites (Cultist 60h, DeepOne 31h, Shoggoth 69h,
                    // StarSpawn 70h, Cthulhu 225h) and Tsathoggua (146h). Real-world figure heights inform but
                    // do not dictate exact pixel sizes — the goal is correct relative-scale on the game map.
                    // Fix 32 (v2.4.4): bumped all BB sprites taller — Earth Cat must read as taller than
                    // Cultist on the map. Aspect ratios preserved from prior pass.
                    // EarthCat (real 35mm): strictly taller than Cultist (60) — h=70.
                    // CatFromMars (real 70mm): well above StarSpawn (70) / Shoggoth (69) — h=118.
                    // CatFromSaturn (real 70mm): slightly larger than Mars per art proportions — h=135.
                    // CatFromUranus (real 80mm): just below Tsathoggua (146) — h=142.
                    // Bastet (real 110mm): strictly larger than Tsathoggua (146), still below Cthulhu (225) — h=210.
                    // Defilers Court (DC): unit sprites
                    // MindlessHusk and FallenProphet reuse their custom dc-* webp; Y'Golonac
                    // REUSES the iGOO n-ygolonac.webp at 1.75× scale per guide §2.11.
                    // Husk/Prophet heights interpolated between Cultist (60) and Y'Golonac (175)
                    // per Bubastis scale pattern: husk = 60 + (175-60)/3 = 98; prophet = 60 + (175-60)*2/3 = 136.
                    // Widths scaled proportionally from prior pass aspect ratios (60w@80h → 74w@98h;
                    // 80w@115h → 95w@136h) to preserve sprite shape.
                    case MindlessHusk  => DrawRect("dc-mindless-husk",  |(tint), x - 37, y - 98,  74,  98)
                    case FallenProphet => DrawRect("dc-fallen-prophet", |(tint), x - 47, y - 136, 95, 136)
                    case YgolonacDC    => DrawRect("n-ygolonac",        |(tint), x - 66, y - 158, 131, 175)

                    // Bubastis (BB): unit sprites — strength-readable scaling (matches BB v2.4.32).
                    // Formula: x = Bastet - EarthCat (140); y = EarthCat (70).
                    // Mars = y + 0.25x = 105; Saturn = y + 0.5x = 140; Uranus = y + 0.75x = 175.
                    // Bastet (210) and EarthCat (70) anchor the scale; widths scale with height to preserve aspect.
                    case EarthCat      => DrawRect("bb-earth-cat",      |(tint), x - 33, y - 70,  65,  70)
                    case CatFromMars   => DrawRect("bb-cat-from-mars",  |(tint), x - 41, y - 105, 82, 105)
                    case CatFromSaturn => DrawRect("bb-cat-from-saturn",|(tint), x - 53, y - 140, 105, 140)
                    case CatFromUranus => DrawRect("bb-cat-from-uranus",|(tint), x - 71, y - 175, 142, 175)
                    case Bastet        => DrawRect("bb-bastet",         |(tint), x - 64, y - 210, 128, 210)

                    case DesecrationToken => DrawRect("ys-desecration", None, x - 20, y - 20, 41, 40)
                    case WebToken         => DrawRect("web-token", |(neutralTint), x - 31, y - 30, 62, 60)
                    case IceAgeToken      => DrawRect("ww-ice-age", None, x - 44, y - 67, 91, 75)
                    case Cathedral        => DrawRect("an-cathedral", None, x - 39, y - 90, 78, 110)
                    case ChaosGate        => DrawRect("gate", |(Processing(|("#3C2E18"), None, |("#130E08"))), x - 38, y - 38, 76, 76)
                    // The Invasion (TI): Lord's Shadow — dedicated round-token art extracted
                    // from the implementation guide docx (image1). Already TI-red, so tint is
                    // None (no re-tint). Square render (417x417, aspect 1.0). Sized to match
                    // Baphomet's height (TI's own Great Old One, 107h below) per owner request
                    // to make the Lord's Shadow read as GOO-sized rather than Gate-sized (76).
                    // Grounded like a Unit (feet at the area anchor, y), not centered like a
                    // Gate — the top can overlap into an adjacent area, same as a tall unit.
                    case LordsShadowGate  => DrawRect("ti-lords-shadow", None, x - 53, y - 107, 107, 107)
                    // Colour Out of Space (CS): the well sprite is a pre-colored multi-hue asset
                    // (no tint Processing, but a baked white outline like other units). The source
                    // art is portrait (400x535); drawn at 105x140 so the grey base circle (~73% of
                    // art width) renders ~76px wide — about a Gate's width. Positioned so the swirls
                    // rise above the gate anchor (top y-110) and the front rim of the opening lands
                    // ~18px above the anchor, so the keeper Cultist (drawn on top, cropped 40% at
                    // the bottom) appears to stand down inside the opening. See the well render
                    // selection and z-order sort below.
                    case PrismaticWell    => DrawRect("cs-prismatic-well", None, x - 52, y - 110, 105, 140)

                    // Colour Out of Space (CS): unit sprites (scaled relative to Cultist 60h baseline)
                    // Meteorite (cost 1, small): 40h, width scaled proportionally
                    case Meteorite        => DrawRect("cs-meteorite", None, x - 39, y - 52, 78, 52)
                    // Effervescent Excrescence (cost 2, medium): 75h, width scaled. Tinted with the
                    // passed-in faction's color (None for CS itself, per its own placeholder tint
                    // above) so a Well-controlled Excrescence (Chromatic Perversion) shows the
                    // controller's color, same tint mechanism every cross-faction unit already uses.
                    case EffervescentExcrescence => DrawRect("cs-effervescent-excrescence", |(tint), x - 28, y - 75, 56, 75)
                    // Luminous Globule (cost 4, terror-sized): new art with a baked white outline,
                    // canvas 674x578 (blob 606x510 + margin for the outline). Drawn so the blob core
                    // renders ~44px wide (~30% larger than the prior 33x34), bottom-anchored so it
                    // grows upward from the same ground point.
                    case LuminousGlobule  => DrawRect("cs-luminous-globule", None, x - 24, y - 40, 49, 42)
                    // Tulzscha GOO (faction unique). Art is a tall narrow figure (canvas 278x548
                    // incl. baked white outline); box aspect (72/142 = 0.507) matches the art so it
                    // renders un-stretched, bottom-anchored on the gate point. Height 142 = iGOO
                    // Tulzscha's on-map height (137) scaled by the same factor TS Glaaki (130h) is
                    // larger than iGOO Glaaki (125h): 137 * 130/125 = 142.
                    case CSTulzscha       => DrawRect("cs-tulzscha", None, x - 36, y - 142, 72, 142)

                    case Ghast         => DrawRect("n-ghast", |(neutralTint), x - 17, y - 53, 35, 59)
                    case Gug           => DrawRect("n-gug", |(neutralTint), x - 36, y - 78, 73, 90)
                    case Shantak       => DrawRect("n-shantak", |(neutralTint), x - 39, y - 89, 79, 100)
                    case StarVampire   => DrawRect("n-star-vampire", |(neutralTint), x - 35, y - 75, 70, 85)
                    case Voonith       => if (region != null) DrawRect("n-voonith", |(neutralTint), x - 35, y - 75, 70, 85)
                                          else DrawRect("n-voonith", |(neutralTint), x - 22, y - 52, 45, 57)
                    case DimensionalShamblerUnit => if (region != null) DrawRect("n-dimensional-shambler", |(neutralTint), x - 35, y - 75, 70, 85)
                                                    else DrawRect("n-dimensional-shambler", |(neutralTint), x - 29, y - 60, 58, 70)
                    case Gnorri            => if (region != null) DrawRect("n-gnorri", |(neutralTint), x - 50, y - 90, 100, 100)
                                              else DrawRect("n-gnorri", |(neutralTint), x - 30, y - 54, 60, 60)
                    case Ygolonac      => DrawRect("n-ygolonac", |(neutralTint), x - 37, y - 90, 75, 100)
                    case Byatis        => DrawRect("n-byatis", |(neutralTint), x - 47, y - 90, 95, 90)
                    case Abhoth        => DrawRect("n-abhoth", |(neutralTint), x - 47, y - 110, 95, 120)
                    case Filth         => DrawRect("n-filth", |(neutralTint), x - 20, y - 20, 40, 40)
                    case Daoloth       => DrawRect("n-daoloth", |(neutralTint), x - 59, y - 91, 118, 99)
                    case Nyogtha       => DrawRect("n-nyogtha", |(neutralTint), x - 40, y - 69, 81, 80)
                    case Tulzscha         => if (region != null) DrawRect("n-tulzscha", |(neutralTint), x - 69, y - 127, 137, 137)
                                             else DrawRect("n-tulzscha", |(neutralTint), x - 50, y - 90, 100, 100)

                    // New Terrors
                    // Terrors (sized relative to cultist from docx thumbnails)
                    case Dhole             => DrawRect("n-dhole", |(neutralTint), x - 50, y - 112, 100, 122)
                    case GreatRaceOfYith   => DrawRect("n-great-race-of-yith", |(neutralTint), x - 64, y - 146, 128, 156)
                    case QuachilUttaus     => DrawRect("n-quachil-uttaus", |(neutralTint), x - 65, y - 150, 131, 160)
                    case ShadowPharaoh     => DrawRect("n-the-shadow-pharaoh", |(neutralTint), x - 63, y - 175, 126, 185)
                    case HoundOfTindalos   => DrawRect("n-hound-of-tindalos", |(neutralTint), x - 48, y - 109, 95, 116)
                    case BrownJenkin       => DrawRect("n-brown-jenkin", |(neutralTint), x - 43, y - 117, 86, 127)
                    case ElderShoggoth     => DrawRect("n-elder-shoggoth", |(neutralTint), x - 50, y - 112, 100, 122)
                    // Monsters (sized relative to cultist from docx thumbnails)
                    case MoonbeastUnit     => DrawRect("n-moonbeast", |(neutralTint), x - 38, y - 76, 77, 86)
                    case AlbinoPenguins    => DrawRect("n-giant-blind-albino-penguins", |(neutralTint), x - 49, y - 130, 99, 140)
                    case ElderThing        => DrawRect("n-elder-thing", |(neutralTint), x - 50, y - 103, 101, 113)
                    case LengSpiderUnit    => DrawRect("n-leng-spider", |(neutralTint), x - 47, y - 95, 94, 105)
                    case Satyr             => DrawRect("n-satyr", |(neutralTint), x - 44, y - 88, 88, 98)
                    case InsectsFromShaggai => DrawRect("n-insects-from-shaggai", |(neutralTint), x - 38, y - 97, 76, 107)
                    case ServitorUnit      => DrawRect("n-servitor-of-the-outer-gods", |(neutralTint), x - 35, y - 75, 70, 85)
                    // Something About Cats — Monsters
                    case AsteroidCat       => DrawRect("n-asteroid-cat", |(neutralTint), x - 35, y - 50, 71, 60)
                    case CatFromMercury    => DrawRect("n-cat-from-mercury", |(neutralTint), x - 27, y - 54, 55, 64)
                    case CatFromVenus      => DrawRect("n-cat-from-venus", |(neutralTint), x - 36, y - 46, 72, 56)
                    // Something About Cats — Terror
                    case CatFromNeptune    => DrawRect("n-cat-from-neptune", |(neutralTint), x - 42, y - 52, 84, 62)
                    // IGOOs (sized relative to cultist from docx thumbnails)
                    case AzathothIGOO      => DrawRect("n-azathoth", |(neutralTint), x - 59, y - 128, 119, 138)
                    case Cthugha           => DrawRect("n-cthugha", |(neutralTint), x - 52, y - 112, 105, 122)
                    case MotherHydra       => DrawRect("n-mother-hydra", |(neutralTint), x - 62, y - 97, 124, 107)
                    case Yig               => DrawRect("n-yig", |(neutralTint), x - 52, y - 112, 105, 122)
                    case FatherDagon       => DrawRect("n-father-dagon", |(neutralTint), x - 60, y - 95, 121, 105)
                    case GhatanotoaIGOO    => DrawRect("n-ghatanothoa", |(neutralTint), x - 62, y - 135, 125, 145)
                    case BloatedWoman      => DrawRect("n-the-bloated-woman", |(neutralTint), x - 68, y - 147, 136, 157)
                    case AtlachNacha       => DrawRect("n-atlach-nacha", |(neutralTint), x - 62, y - 110, 125, 110)
                    case Bokrug            => DrawRect("n-bokrug", |(neutralTint), x - 55, y - 115, 110, 125)
                    case GlaakiIGOO        => DrawRect("n-glaaki-igoo", |(neutralTint), x - 55, y - 115, 110, 125)
                    // Something About Cats — Hagarg Ryonis
                    case HagargRyonis      => DrawRect("n-hagarg-ryonis", |(neutralTint), x - 41, y - 110, 83, 120)

                    // Dunwich Horror — Whateley Clan + Dire Yog-Sothoth
                    case LaviniaWhateley   => DrawRect("n-lavinia-whateley-dunwich", |(neutralTint), x - 13, y - 53, 26, 60)
                    case WilburWhateley    => DrawRect("n-wilbur-whateley", |(neutralTint), x - 16, y - 57, 32, 64)
                    case WizardWhateley    => DrawRect("n-wizard-whateley", |(neutralTint), x - 29, y - 49, 59, 55)
                    case JuniorWhateley    => DrawRect("n-junior-whateley", |(neutralTint), x - 48, y - 100, 97, 112)
                    case DireYogSothoth    => DrawRect("n-dire-yog-sothoth", |(neutralTint), x - 66, y - 138, 132, 150)

                    case GhastIcon        => DrawRect("ghast-icon", None, x - 17, y - 55, 50, 50)
                    case GugIcon          => DrawRect("gug-icon", None, x - 17, y - 55, 50, 50)
                    case ShantakIcon      => DrawRect("shantak-icon", None, x - 17, y - 55, 50, 50)
                    case StarVampireIcon  => DrawRect("star-vampire-icon", None, x - 17, y - 55, 50, 50)
                    case VoonithIcon      => DrawRect("voonith-icon", None, x - 17, y - 55, 50, 50)
                    case DimensionalShamblerIcon => DrawRect("dimensional-shambler-icon", None, x - 17, y - 55, 50, 50)
                    case GnorriIcon        => DrawRect("gnorri-icon", None, x - 17, y - 55, 50, 50)
                    case YgolonacIcon      => DrawRect("ygolonac-icon", None, x - 17, y - 55, 50, 50)
                    case ByatisIcon       => DrawRect("byatis-icon", None, x - 17, y - 55, 50, 50)
                    case AbhothIcon       => DrawRect("abhoth-icon", None, x - 17, y - 55, 50, 50)
                    case DaolothIcon      => DrawRect("daoloth-icon", None, x - 17, y - 55, 50, 50)
                    case NyogthaIcon      => DrawRect("nyogtha-icon", None, x - 17, y - 55, 50, 50)
                    case TulzschaIcon     => DrawRect("tulzscha-icon", None, x - 17, y - 55, 50, 50)
                    case HighPriestIcon   => DrawRect("high-priest-icon", None, x - 17, y - 55, 50, 50)
                    // New Terror icons
                    case DholeIcon              => DrawRect("dhole-icon", None, x - 17, y - 55, 50, 50)
                    case GreatRaceOfYithIcon     => DrawRect("great-race-of-yith-icon", None, x - 17, y - 55, 50, 50)
                    case QuachilUttausIcon       => DrawRect("quachil-uttaus-icon", None, x - 17, y - 55, 50, 50)
                    case ShadowPharaohIcon       => DrawRect("the-shadow-pharaoh-icon", None, x - 17, y - 55, 50, 50)
                    case HoundOfTindalosIcon     => DrawRect("hound-of-tindalos-icon", None, x - 17, y - 55, 50, 50)
                    case BrownJenkinIcon         => DrawRect("brown-jenkin-icon", None, x - 17, y - 55, 50, 50)
                    case ElderShoggothIcon       => DrawRect("elder-shoggoth-icon", None, x - 17, y - 55, 50, 50)
                    // New Monster icons
                    case MoonbeastIcon           => DrawRect("moonbeast-icon", None, x - 17, y - 55, 50, 50)
                    case AlbinoPenguinsIcon      => DrawRect("giant-blind-albino-penguins-icon", None, x - 17, y - 55, 50, 50)
                    case ElderThingIcon          => DrawRect("elder-thing-icon", None, x - 17, y - 55, 50, 50)
                    case LengSpiderIcon          => DrawRect("leng-spider-icon", None, x - 17, y - 55, 50, 50)
                    case SatyrIcon               => DrawRect("satyr-icon", None, x - 17, y - 55, 50, 50)
                    case InsectsFromShaggaiIcon  => DrawRect("insects-from-shaggai-icon", None, x - 17, y - 55, 50, 50)
                    case ServitorIcon            => DrawRect("servitor-of-the-outer-gods-icon", None, x - 17, y - 55, 50, 50)
                    // Something About Cats — Monster icons
                    case AsteroidCatIcon         => DrawRect("asteroid-cat-icon", None, x - 17, y - 55, 50, 50)
                    case CatFromMercuryIcon      => DrawRect("cat-from-mercury-icon", None, x - 17, y - 55, 50, 50)
                    case CatFromVenusIcon        => DrawRect("cat-from-venus-icon", None, x - 17, y - 55, 50, 50)
                    // Something About Cats — Terror icon
                    case CatFromNeptuneIcon      => DrawRect("cat-from-neptune-icon", None, x - 17, y - 55, 50, 50)
                    // New IGOO icons
                    case AzathothIGOOIcon        => DrawRect("azathoth-icon", None, x - 17, y - 55, 50, 50)
                    case CthughaIcon             => DrawRect("cthugha-icon", None, x - 17, y - 55, 50, 50)
                    case MotherHydraIcon         => DrawRect("mother-hydra-icon", None, x - 17, y - 55, 50, 50)
                    case YigIcon                 => DrawRect("yig-icon", None, x - 17, y - 55, 50, 50)
                    case FatherDagonIcon         => DrawRect("father-dagon-icon", None, x - 17, y - 55, 50, 50)
                    case GhatanotoaIGOOIcon      => DrawRect("ghatanothoa-igoo-icon", None, x - 17, y - 55, 50, 50)
                    case BloatedWomanIcon        => DrawRect("the-bloated-woman-icon", None, x - 17, y - 55, 50, 50)
                    case AtlachNachaIcon         => DrawRect("atlach-nacha-icon", None, x - 17, y - 55, 50, 50)
                    case BokrugIcon              => DrawRect("bokrug-icon", None, x - 17, y - 55, 50, 50)
                    case GlaakiIGOOIcon          => DrawRect("glaaki-igoo-icon", None, x - 17, y - 55, 50, 50)
                    // Something About Cats — Hagarg Ryonis icon
                    case HagargRyonisIcon        => DrawRect("hagarg-ryonis-icon", None, x - 17, y - 55, 50, 50)
                    // Dunwich Horror icons
                    case LaviniaWhateleyIcon     => DrawRect("lavinia-whateley-icon", None, x - 17, y - 55, 50, 50)
                    case WilburWhateleyIcon      => DrawRect("wilbur-whateley-icon", None, x - 17, y - 55, 50, 50)
                    case WizardWhateleyIcon      => DrawRect("wizard-whateley-icon", None, x - 17, y - 55, 50, 50)
                    case JuniorWhateleyIcon      => DrawRect("junior-whateley-icon", None, x - 17, y - 55, 50, 50)
                    case DireYogSothothIcon      => DrawRect("dire-yog-sothoth-icon", None, x - 17, y - 55, 50, 50)

                    // Round 8 Bug 53: dedicated 66x66 render for the on-map starting glyph of
                    // dynamic-start factions (FB, TS). Dispatches by faction. Smaller than the
                    // 100x100 FactionGlyph used in faction status panels.
                    // Round 9: AN and OW also use dynamic glyph placement via findStaticGlyphPos.
                    case StartingGlyph if faction == FB => DrawRect("fb-glyph", None, x - 33, y - 33, 66, 66)
                    case StartingGlyph if faction == TS => DrawRect("ts-glyph", None, x - 33, y - 33, 66, 66)
                    case StartingGlyph if faction == AN => DrawRect("an-glyph", None, x - 33, y - 33, 66, 66)
                    case StartingGlyph if faction == OW => DrawRect("ow-glyph", None, x - 33, y - 33, 66, 66, alpha = 0.55)
                    case StartingGlyph if faction == TT => DrawRect("tt-glyph", None, x - 33, y - 33, 66, 66)
                    // HB Fix 88 (2026-06-07): DC glyph rendered on Y'Golonac's first-awaken
                    // region (dynamic Start Area). Same dispatch pattern as FB/TS/AN — DC has
                    // no fixed printed glyph; the start area is set in FactionDC.scala on the
                    // AwakenedAction(YgolonacDC) handler.
                    case StartingGlyph if faction == DC => DrawRect("dc-glyph", None, x - 33, y - 33, 66, 66)
                    case StartingGlyph if faction == FBE => DrawRect("fbe-glyph", None, x - 33, y - 33, 66, 66)
                    case StartingGlyph if faction == PRM => DrawRect("prm-card", None, x - 33, y - 33, 66, 66)
                    case StartingGlyph if faction == TI => DrawRect("ti-glyph", None, x - 33, y - 33, 66, 66)
                    case StartingGlyph if faction == XSS => DrawRect("xss-glyph", None, x - 33, y - 33, 66, 66)

                    // Library map units — larger than monsters, smaller than GOOs
                    case TheCustodian => DrawRect("custodian-icon", |(Processing(None, |("rgba(255,255,255,0.2)"), None)), x - 52, y - 104, 104, 104)
                    case TheLibrarian => DrawRect("librarian-icon", |(Processing(None, |("rgba(255,255,255,0.2)"), None)), x - 47, y - 146, 94, 146)

                    // Yuggoth Phase 2: The Watcher — real bespoke art (the same yuggoth-watcher
                    // image already shown in its own rules popup), GOO-scale, box aspect matching
                    // the asset's own 349x475 canvas. A prior pass removed the old gc-cthulhu
                    // placeholder case here but never added a replacement, so the Watcher briefly
                    // rendered with no sprite at all on the map; this restores it with real art.
                    case TheWatcherUnit => DrawRect("yuggoth-watcher", None, x - 64, y - 175, 129, 175)

                    // Dreamlands neutral Units (DreamlandsExpansion.scala; the Zoogs are drawn 50% larger than their true scale to be readable)
                    case BholeUnit => DrawRect("n-bhole", None, x - 41, y - 122, 82, 130)
                    case ZoogUnit  => DrawRect("n-zoog", None, x - 32, y - 75, 64, 84)

                    // Yuggoth Phase 3: Slime Mold — Monster-scale unit using sculpt art from guide.
                    // Bug fix: this used a fixed grey screen overlay regardless of owner, so a
                    // called/captured Slime Mold never showed as recolored to its controlling
                    // faction. Uses the same per-owner tint as other neutral-sculpt placeholder
                    // units (n-gnorri, n-shantak, etc.) — falls back to no tint automatically
                    // when uncontrolled (faction == SlimeMoldFaction has no entry in the tint map).
                    // Bug r_vDzfWkcJ: add the thin crisp white keyline (outline=true) every other
                    // unit has, so the Slime Mold reads cleanly on the map against dark regions.
                    case SlimeMoldMonster => DrawRect("n-slime-mold", |(tint), x - 30, y - 60, 60, 70, outline = true)

                    // Faceless Blight (FBE): Fungal Thrall and Byagoona use their real sculpt art,
                    // stored light/desaturated so the SAME FBE-green #3d5f1c multiply tint produces
                    // the correct Cultist-matched green (do NOT recolor the art). A thin crisp white
                    // keyline (outline=true) gives them the same edge as every other unit.
                    case FungalThrall => DrawRect("fbe-fungal-thrall", |(tint), x - 35, y - 75, 70, 85, outline = true)
                    case Byagoona     => DrawRect("fbe-byagoona", |(tint), x - 70, y - 150, 140, 156, outline = true)

                    // Fleshmason (FM): designer faction units
                    case BoneSculptor   => DrawRect("fm-bone-sculptor", |(tint), x - 30, y - 60, 60, 70, outline = true)
                    case MuscleStitcher => DrawRect("fm-muscle-stitcher", |(tint), x - 35, y - 70, 70, 80, outline = true)
                    case BodyArchitect  => DrawRect("fm-body-architect", |(tint), x - 40, y - 80, 80, 90, outline = true)
                    case ScreamingWall  => DrawRect("fm-screaming-wall", |(tint), x - 35, y - 70, 70, 80, outline = true)
                    // Permeation (PRM): unit sprites from designer with PRM-red multiply tint
                    case AstralEgg          => DrawRect("prm-astral-egg", |(tint), x - 30, y - 60, 60, 60, outline = true)
                    case CelestialFledgling => DrawRect("prm-celestial-fledgling", |(tint), x - 35, y - 75, 70, 85, outline = true)
                    case Ycgnagnnisssz      => DrawRect("prm-ycgnagnnisssz", |(tint), x - 70, y - 150, 140, 156, outline = true)

                    // Xyrious Storm (XSS): designer v19 map art (r_TvxVYlzJ), stored grayscale so the
                    // XSS multiply tint colours it. Boxes keep each image's cropped aspect ratio;
                    // heights follow the designer mapScale.
                    case AmphibianCrawler => DrawRect("xss-amphibian-crawler", |(tint), x - 30, y - 48, 59, 50, outline = true)
                    case Twister          => DrawRect("xss-twister", |(tint), x - 27, y - 59, 53, 62, outline = true)
                    case EyeOfTheStorm    => DrawRect("xss-eye-of-the-storm", |(tint), x - 52, y - 79, 103, 82, outline = true)
                    case Petrichor        => DrawRect("xss-petrichor", |(tint), x - 72, y - 144, 144, 150, outline = true)

                    case Cadavolyte        => DrawRect("tb-cadavolyte", None, x - 17, y - 54, 39, 60)
                    case Tentacle          => DrawRect("tb-tentacle", None, x - 17, y - 54, 39, 60)
                    case Chthonian         => DrawRect("tb-chthonian", None, x - 30, y - 60, 60, 63)
                    case ShuddeMellHead    => DrawRect("tb-shudde-mell-head", None, x - 66, y - 158, 131, 158)
                    case ShuddeMellSegment => DrawRect("tb-shudde-mell-segment", None, x - 45, y - 40, 90, 40)

                    // The Invasion (TI): REAL unit sprites extracted from the
                    // implementation guide docx. The renders are already TI-red, so
                    // tint is None (no re-tint). DrawRect boxes are sized to each
                    // render's true cropped aspect ratio so the art does not stretch:
                    //   Demon Larvae 0.604, Gryllus 0.739, Fiend 0.762, Baphomet 1.399.
                    case DemonLarvae => DrawRect("ti-larvae",   None, x - 18, y - 54, 36, 60)
                    case Gryllus     => DrawRect("ti-gryllus",  None, x - 31, y - 74, 62, 83)
                    case Fiend       => DrawRect("ti-fiend",    None, x - 34, y - 78, 69, 90)
                    case Baphomet    => DrawRect("ti-baphomet", None, x - 75, y - 90, 150, 107)

                    // Tribulation (DGT): Four Horsemen units
                    case Conquest    => DrawRect("dgt-conquest", None, x - 17, y - 54, 39, 60)
                    case Pestilence  => DrawRect("dgt-pestilence", None, x - 35, y - 75, 70, 85)
                    case War         => DrawRect("dgt-war", None, x - 35, y - 75, 70, 85)
                    case Famine      => DrawRect("dgt-famine", None, x - 35, y - 75, 70, 85)
                    case Death       => DrawRect("dgt-death", None, x - 35, y - 75, 70, 85)

                    // Tribulation v16 (TRB): Four Horsemen units — unrelated designer faction from
                    // DGT above (different designer/fid); own unit classes (TRBConquest etc.), own art.
                    case TRBConquest    => DrawRect("trb-conquest", None, x - 17, y - 54, 39, 60)
                    case TRBPestilence  => DrawRect("trb-pestilence", None, x - 35, y - 75, 70, 85)
                    case TRBWar         => DrawRect("trb-war", None, x - 35, y - 75, 70, 85)
                    case TRBFamine      => DrawRect("trb-famine", None, x - 35, y - 75, 70, 85)
                    case TRBDeath       => DrawRect("trb-death", None, x - 35, y - 75, 70, 85)

                    // Sphinx Worshippers (SW): match the designer "Map image" preview EXACTLY.
                    // Preview = art tinted with ONE "color" pass of #b8abd5 (swTint, no screen),
                    // scaled from its own real canvas size by mapScale, centred, standing on the
                    // box bottom. Box dims below = canvas size x mapScale (box aspect must equal
                    // the asset's own canvas aspect, since drawImage stretches to exact w/h).
                    //  - Mummy    Monster box 123x123, mapScale 1.4845, art 537x537 (real art;
                    //    previously had no sw-hybrid-mummy asset and used the Monster default
                    //    n-dimensional-shambler sprite instead)
                    //  - Kephren  Monster box 115x139, mapScale 1.6386, art 453x550
                    //  - Nitokris Terror  box 145x145, mapScale 1.5216, art 800x800
                    //  - Sphinx   ElderGod box 172x172, mapScale 1.3449, art 800x800
                    case HybridMummy    => DrawRect("sw-hybrid-mummy", |(swTint), x - 61, y - 123, 123, 123)
                    case PharoahKephren => DrawRect("sw-pharoah-kephren", |(swTint), x - 57, y - 123, 115, 139)
                    case QueenNitokris  => DrawRect("sw-queen-nitokris",  |(swTint), x - 73, y - 134, 145, 145)
                    case BlackSphinx    => DrawRect("sw-black-sphinx",    |(swTint), x - 86, y - 172, 172, 172)

                    case _ => null
                }

                // Library maps: scale up unit sprites to match Earth-map visual size.
                // Library maps are 2-floor joined images (~2x larger per dimension).
                // Only scale on-map units (region != null), not faction card glyphs.
                def scaledProto : DrawRect = {
                    val p = proto
                    if (p == null) return null
                    val baseScale = if (region != null) board.unitScale else 1.0
                    // Two shrink factors for on-map units on library maps:
                    //   classK   — class-global per-region shrink for "large" units (proto maxDim > 1.6×cultist)
                    //              in non-small regions where they'd otherwise pack too tight.
                    //   uniformK — flat per-region shrink that applies to EVERY object (units, gates, tokens)
                    //              in regions ≤ Gloomloft 5U bbox area. classK is suppressed there.
                    val classK   = if (region != null && smallAreas) classShrink.getOrElse(unit, 1.0) else 1.0
                    val uniformK = if (region != null && smallAreas) regionUniformShrink.getOrElse(region, 1.0) else 1.0
                    val shrinkK  = classK * uniformK
                    val s = baseScale * shrinkK
                    if (math.abs(s - 1.0) > 0.01) p.copy(
                        x = (x + (p.x - x) * s).toInt,
                        y = (y + (p.y - y) * s).toInt,
                        width = (p.width * s).toInt,
                        height = (p.height * s).toInt,
                        cx = (p.cx * s).toInt,
                        cy = (p.cy * s).toInt
                    ) else p
                }

                def rect = scaledProto
                    .useIf(tags.has(Hidden))(_.copy(alpha = 0.5))
                    .useIf(tags.has(Absorbed)) { r =>
                        val k = math.sqrt(1 + tags.count(Absorbed))
                        r.copy(x = r.x + (r.width * 0.5 + r.cx) * (1 - k) ~, y = r.y + (r.height * 0.5 + r.cy) * (1 - k) ~, width = r.width * k ~, height = r.height * k ~, cx = r.cx * k ~, cy = r.cy * k ~)
                    }
                    .useIf(tags.has(Mummified))(_.copy(rotation = 90.0))
                    .useIf(cropBottomFrac > 0.0)(_.copy(cropBottomFrac = cropBottomFrac))

                def icon = {
                    // Guard: some units have no sprite prototype (proto == null, e.g. the
                    // AN Cathedral building, which is drawn on the map via a separate token
                    // render). Such units can still be assigned kills, so they may appear
                    // here as Killed/Pained. With no rectangle to anchor to, there is nothing
                    // to overlay a kill/pain marker on — skip it rather than dereferencing a
                    // null rect (which froze a game on load during a Cthugha battle).
                    if (scaledProto == null) None
                    else {
                    val hs = (30 * board.unitScale).toInt
                    val is = (60 * board.unitScale).toInt
                    if (health == Killed)
                        |(DrawRect("kill", None, x + rect.cx - hs, (rect.y + y) / 2 + rect.cy - hs, is, is))
                    else
                    if (health == Pained)
                        |(DrawRect("pain", None, x - hs + 1 + rect.cx, (rect.y + y) / 2 + rect.cy - hs, is, is))
                    else
                        None
                    }
                }
            }

            var oldPositions : $[DrawItem] = $
            var oldGates : $[Region] = $
            // Tracks per-tome "on map" state; re-placement triggers when a tome is picked
            // up so units can flow into the formerly-occupied space.
            var oldTomeOnMap : Map[LibraryTome, Boolean] = Map.empty
            var horizontal = true

            var cachedMapWidth : Double = 0
            var cachedMapHeight : Double = 0
            var cachedDPR : Double = 0

            def invalidateMapSize() {
                cachedMapWidth = 0
                cachedMapHeight = 0
            }

            def drawMap(implicit game : Game) {
                val upscale = 2

                // Fix HB-77 (2026-06-06): expose live game to Overlays so the
                // Y'Golonac unit row can show a dynamic awaken-cost (DC spellbook
                // count + " Power") instead of "?".
                Overlays.currentGame = Some(game)

                val dpr = dom.window.devicePixelRatio
                if (cachedMapWidth == 0 || cachedDPR != dpr) {
                    cachedMapWidth = map.node.clientWidth * dpr
                    cachedMapHeight = map.node.clientHeight * dpr
                    cachedDPR = dpr
                }
                val width = cachedMapWidth
                val height = cachedMapHeight

                val bitmap = map.get(width.~ * upscale, height.~ * upscale)

                bitmap.canvas.style.width = "100%"
                bitmap.canvas.style.height = "100%"

                if (bitmap.height <= bitmap.width != horizontal) {
                    horizontal = !horizontal
                    oldPositions = $
                    oldGates = $
                }

                // Library and Dreamlands: switch placement bitmap based on orientation
                if (board.isJoinedMap) {
                    val target = if (horizontal) glyphPlacerH else glyphPlacerV
                    if (activeGlyphPlacer ne target) {
                        activeGlyphPlacer = target
                        glyphPosCache.clear()
                    }
                }

                var mp = if (board.isJoinedMap && horizontal)
                    getAsset(board.id + "-h")
                else
                    getAsset(board.id)

                val gateXYO : Region => (Int, Int) =
                    if (board.isJoinedMap && horizontal) board.gateXYOHorizontal
                    else board.gateXYO

                def gateXY(r : Region) =
                    if (horizontal && !board.isJoinedMap)
                        gateXYO(r)
                    else if (board.isJoinedMap) {
                        // Library and Dreamlands: both orientations use pre-joined images, no coord rotation
                        val (x, y) = gateXYO(r)
                        (x, y)
                    }
                    else {
                        val (x, y) = gateXYO(r)
                        (mp.height - y, x)
                    }

                // Area colour under a point of the map as drawn (the upright view turns the picture, not the bitmap)
                def placeAt(x : Int, y : Int) : Int = {
                    val (ox, oy) = if (horizontal || board.isJoinedMap) (x, y) else (y, mp.height - x)
                    place(ox.min(place.length - 1).max(0))(oy.min(place(0).length - 1).max(0))
                }

                // Shaggai: the Worm stands clear of the Gate's place, as far inside the Area as it can
                def shaggaiWormXY(r : Region) : (Int, Int) = {
                    val k = regionUniformShrink.getOrElse(r, 1.0)
                    shaggaiWormSpots.getOrElseUpdate((r, horizontal, (k * 1000).toInt), {
                        val (gx, gy) = gateXY(r)
                        val color = placeAt(gx, gy)
                        val half = 36 * k
                        val gate = 38 * k
                        var best = (gx, gy)
                        var bestScore = Double.MaxValue
                        for (dx <- -150 to 150 by 5; dy <- -150 to 150 by 5) {
                            val x = gx + dx
                            val y = gy + dy
                            var out = 0
                            for (i <- -3 to 3; j <- -3 to 3)
                                if (placeAt(x + (half * i / 3).toInt, y + (half * j / 3).toInt) != color)
                                    out += 1
                            val w = (half + gate - dx.abs).max(0.0).min(half * 2)
                            val h = (half + gate - dy.abs).max(0.0).min(half * 2)
                            val covered = w * h / (half * half * 4)
                            val score = out * 20.0 + covered * 300.0 + math.sqrt(dx * dx + dy * dy) * 0.2 + (dx > 0).??(2) + (dy > 0).??(2)
                            if (score < bestScore) {
                                bestScore = score
                                best = (x, y)
                            }
                        }
                        best
                    })
                }

                def find(ox : Int, oy : Int) =
                    if (horizontal)
                        findAnother(ox, oy)
                    else if (board.isJoinedMap)
                        findAnother(ox, oy)
                    else {
                        val (x, y) = findAnother(oy, mp.height - ox)
                        (mp.height - y, x)
                    }

                val g = bitmap.context

                g.setTransform(1, 0, 0, 1, 0, 0)

                g.clearRect(0, 0, bitmap.width, bitmap.height)

                if (horizontal)
                {
                    val dw = 12
                    val dh = 12
                    if ((dw + mp.width + dw) * bitmap.height < bitmap.width * (dh + mp.height + dh)) {
                        g.translate((bitmap.width - (dw + mp.width + dw) * bitmap.height / (dh + mp.height + dh)) / 2, 0)
                        g.scale(1.0 * bitmap.height / (dh + mp.height + dh), 1.0 * bitmap.height / (dh + mp.height + dh))
                    }
                    else {
                        g.translate(0, (bitmap.height - (dh + mp.height + dh) * bitmap.width / (dw + mp.width + dw)) / 2)
                        g.scale(1.0 * bitmap.width / (dw + mp.width + dw), 1.0 * bitmap.width / (dw + mp.width + dw))
                    }
                    g.translate(dw, dh)
                    g.drawImage(mp, 0, 0)
                }
                else if (board.isJoinedMap) {
                    // Library and Dreamlands: vertical image is pre-joined (Library Upper / Dreamlands Surface on top)
                    // No rotation needed — draw directly, fitting to canvas
                    val dw = 12
                    val dh = 12
                    if ((dw + mp.width + dw) * bitmap.height < bitmap.width * (dh + mp.height + dh)) {
                        g.translate((bitmap.width - (dw + mp.width + dw) * bitmap.height / (dh + mp.height + dh)) / 2, 0)
                        g.scale(1.0 * bitmap.height / (dh + mp.height + dh), 1.0 * bitmap.height / (dh + mp.height + dh))
                    }
                    else {
                        g.translate(0, (bitmap.height - (dh + mp.height + dh) * bitmap.width / (dw + mp.width + dw)) / 2)
                        g.scale(1.0 * bitmap.width / (dw + mp.width + dw), 1.0 * bitmap.width / (dw + mp.width + dw))
                    }
                    g.translate(dw, dh)
                    g.drawImage(mp, 0, 0)
                }
                else {
                    g.translate(bitmap.width, 0)
                    g.rotate(math.Pi / 2)

                    val dw = 12
                    val dh = 12
                    if ((dw + mp.width + dw) * bitmap.width < bitmap.height * (dh + mp.height + dh)) {
                        g.translate((bitmap.height - (dw + mp.width + dw) * bitmap.width / (dh + mp.height + dh)) / 2, 0)
                        g.scale(1.0 * bitmap.width / (dh + mp.height + dh), 1.0 * bitmap.width / (dh + mp.height + dh))
                    }
                    else {
                        g.translate(0, (bitmap.width - (dh + mp.height + dh) * bitmap.height / (dw + mp.width + dw)) / 2)
                        g.scale(1.0 * bitmap.height / (dw + mp.width + dw), 1.0 * bitmap.height / (dw + mp.width + dw))
                    }
                    g.translate(dw, dh)
                    g.drawImage(mp, 0, 0)
                    g.rotate(-math.Pi / 2)
                    g.translate(-mp.width/2, 0)
                }

                var saved = oldPositions
                oldPositions = $

                var draws : $[DrawItem] = $

                //
                // §10 Library-map per-class shrink pre-pass
                //
                // Shrink target:
                //   the smallest k such that the shrunk sprite satisfies the PRIMARY
                //   caps (bottom 0%, top ≤30%, sides ≤10%), with a floor at 0.455
                //   (bumped from 0.35 — minimum was visually too small for large units).
                //
                // Class-global: classShrink(uc) = min(k_per_region) across all regions
                // where the class has an instance. So a single tight region forces
                // every instance of the class on the map to render at the same size.
                classShrink.clear()
                if (board.isLibraryMap && place.nonEmpty) {
                    if (!regionGeomComputed) {
                        val pw = place.length
                        val ph = if (pw > 0) place(0).length else 0
                        val bounds = scala.collection.mutable.Map[Int, (Int, Int, Int, Int)]()
                        // sum_x, sum_y, count per region color for centroid computation.
                        val centroidSums = scala.collection.mutable.Map[Int, (Long, Long, Int)]()
                        var py0 = 0
                        while (py0 < ph) {
                            var px0 = 0
                            while (px0 < pw) {
                                val c = place(px0)(py0)
                                val r0 = (c >> 16) & 0xFF
                                val g0 = (c >> 8) & 0xFF
                                val b0 = c & 0xFF
                                val isWhite = r0 > 240 && g0 > 240 && b0 > 240
                                if (c != 0 && !isWhite) {
                                    bounds.get(c) match {
                                        case Some((mnX, mxX, mnY, mxY)) =>
                                            bounds(c) = (math.min(mnX, px0), math.max(mxX, px0), math.min(mnY, py0), math.max(mxY, py0))
                                        case None =>
                                            bounds(c) = (px0, px0, py0, py0)
                                    }
                                    centroidSums.get(c) match {
                                        case Some((sx, sy, n)) =>
                                            centroidSums(c) = (sx + px0, sy + py0, n + 1)
                                        case None =>
                                            centroidSums(c) = (px0.toLong, py0.toLong, 1)
                                    }
                                }
                                px0 += 1
                            }
                            py0 += 1
                        }
                        board.regions.foreach { rg =>
                            // 2026-05-22: identify region pixels by PALETTE color, not by
                            // sampling the hand-coded gateXY (which mis-identified regions on
                            // 3U/3L bitmaps). See Library mirror for full context.
                            val (gx0, gy0) = gateXY(rg)
                            val color = RegionPalette.getOrElse(rg, place(gx0.min(pw - 1).max(0))(gy0.min(ph - 1).max(0)))
                            bounds.get(color).foreach { case (mnX, mxX, mnY, mxY) =>
                                val regionWidth = mxX - mnX
                                val gateTopY = gy0 - (38 * board.unitScale).toInt
                                val availAbove = (gateTopY - mnY).max(0)
                                regionGeom(rg) = (regionWidth, availAbove)
                                regionArea(rg) = (mxX - mnX) * (mxY - mnY)
                            }
                            centroidSums.get(color).foreach { case (sx, sy, n) =>
                                if (n > 0) regionCentroid(rg) = ((sx / n).toInt, (sy / n).toInt)
                            }
                        }
                        regionGeomComputed = true
                    }

                    // 2026-08-11 (Task #133): ONE continuous coverage-based uniform shrink,
                    // reusing the Moon's consistent-percentage algorithm (BBMoonSizing.shrinkFactor).
                    // For each region we sum every sprite's on-screen box area (scaled proto
                    // width*height) as a fraction of the region's bbox area. If that coverage
                    // exceeds the safe budget, EVERY object in the region is shrunk by one
                    // uniform factor sqrt(LibrarySafeCoverage / coverage). Because sprite area
                    // scales with the SQUARE of the linear factor, this one pass lands the
                    // post-shrink coverage exactly at the budget — identical math to the Moon.
                    //
                    // This deliberately REPLACES the three old fixed-0.852 triggers
                    // (small-area ≤ Gloomloft-5U, large-unit maxDim > 96, and the
                    // placement-loop overlap-redo): the single coverage sum subsumes all of
                    // them — a big unit inflates the numerator, many units inflate the
                    // numerator, and a small room shrinks the denominator. The factor is
                    // applied UNIFORMLY to every unit in the room (all classes shrink by the
                    // same percentage), so the piece SIZE RANGE is preserved just like the
                    // Moon. Floored so units never vanish. The budget is the Library map's own
                    // tuned value (0.42, tighter than the Moon's 0.60 because a room's
                    // bounding box overstates its true painted area).
                    val LibrarySafeCoverage = 0.42
                    val LibraryUniformShrinkFloor = 0.455
                    regionUniformShrink.clear()
                    val regionSpriteArea = scala.collection.mutable.Map[Region, Double]().withDefaultValue(0.0)
                    def tallySprite(rg : Region, protoR : DrawRect) : Unit = {
                        if (protoR != null) {
                            val w = protoR.width * board.unitScale
                            val h = protoR.height * board.unitScale
                            regionSpriteArea(rg) = regionSpriteArea(rg) + w * h
                        }
                    }
                    factions.foreach { f =>
                        f.allInPlay.foreach { u =>
                            if (u.region != null && regionGeom.contains(u.region))
                                tallySprite(u.region, DrawItem(u.region, f, u.uclass, u.health, u.state, 0, 0).proto)
                        }
                    }
                    // Custodian + Librarian belong to LibraryFaction (not in `factions`);
                    // count their sprites toward crowding too so a room with a big library
                    // unit shrinks consistently.
                    $((TheCustodian, game.custodianRegion), (TheLibrarian, game.librarianRegion)).foreach { case (uc, regionOpt) =>
                        regionOpt.foreach { r =>
                            if (regionGeom.contains(r))
                                tallySprite(r, DrawItem(r, LibraryFaction, uc, Alive, $, 0, 0).proto)
                        }
                    }
                    regionSpriteArea.foreach { case (rg, spriteArea) =>
                        regionArea.get(rg).foreach { area =>
                            if (area > 0) {
                                val coverage = spriteArea / area.toDouble
                                val k = if (coverage > LibrarySafeCoverage) math.sqrt(LibrarySafeCoverage / coverage).max(LibraryUniformShrinkFloor) else 1.0
                                if (k < 0.999) regionUniformShrink(rg) = k
                            }
                        }
                    }

                    // classRegions stays effectively empty after the loop above marks
                    // every large-unit region for uniform shrink. Kept as a defensive
                    // no-op so the downstream classShrink loop iterates nothing.
                    val classRegions = scala.collection.mutable.Map[UnitClass, scala.collection.mutable.Set[Region]]()
                    factions.foreach { f =>
                        f.allInPlay.foreach { u =>
                            if (u.region != null && regionGeom.contains(u.region) && !regionUniformShrink.contains(u.region)) {
                                val sample = DrawItem(u.region, f, u.uclass, u.health, u.state, 0, 0)
                                val protoR = sample.proto
                                if (protoR != null) {
                                    val maxDim = math.max(protoR.width, protoR.height)
                                    if (maxDim > LargeUnitTriggerMaxDim) {
                                        val set = classRegions.getOrElseUpdate(u.uclass, scala.collection.mutable.Set.empty)
                                        set += u.region
                                    }
                                }
                            }
                        }
                    }
                    // [2026-05-23] Custodian + Librarian belong to LibraryFaction, which
                    // isn't in `factions` (real players only). Without this they bypass
                    // classShrink entirely and render full-size everywhere. Treat them
                    // as a synthetic "library faction" iteration so they're eligible
                    // for the same per-region shrink as other large units. The
                    // uniformK in small regions already applied (it's region-based,
                    // not faction-based); this is the missing classK path.
                    $((TheCustodian, game.custodianRegion), (TheLibrarian, game.librarianRegion)).foreach { case (uc, regionOpt) =>
                        regionOpt.foreach { r =>
                            if (regionGeom.contains(r) && !regionUniformShrink.contains(r)) {
                                val sample = DrawItem(r, LibraryFaction, uc, Alive, $, 0, 0)
                                val protoR = sample.proto
                                if (protoR != null) {
                                    val maxDim = math.max(protoR.width, protoR.height)
                                    if (maxDim > LargeUnitTriggerMaxDim) {
                                        val set = classRegions.getOrElseUpdate(uc, scala.collection.mutable.Set.empty)
                                        set += r
                                    }
                                }
                            }
                        }
                    }

                    classRegions.foreach { case (uc, regs) =>
                        val sampleAny = DrawItem(regs.head, null, uc, Alive, $, 0, 0)
                        val protoR = sampleAny.proto
                        if (protoR != null) {
                            val swScaled = (protoR.width * board.unitScale).toDouble
                            val shScaled = (protoR.height * board.unitScale).toDouble
                            val ks = regs.toList.flatMap { rg =>
                                regionGeom.get(rg).map { case (regionW, availAbove) =>
                                    // F2 fit check at full size: top ≤60% (40% must fit
                                    // above gate), sides ≤30% (40% must fit width-wise).
                                    val vertK_F2 = if (shScaled > 0) (availAbove / 0.4) / shScaled else 1.0
                                    val horK_F2  = if (swScaled > 0) (regionW / 0.4)  / swScaled else 1.0
                                    val f2Fits = vertK_F2 >= 1.0 && horK_F2 >= 1.0
                                    if (f2Fits) 1.0
                                    else {
                                        // F2 fails — shrink to fit primary caps.
                                        // Primary: top ≤30% (70% above gate), sides ≤10% (80% in region).
                                        val vertK = if (shScaled > 0) (availAbove / 0.7) / shScaled else 1.0
                                        val horK  = if (swScaled > 0) (regionW / 0.8)  / swScaled else 1.0
                                        math.min(math.min(vertK, horK), 1.0).max(0.455)
                                    }
                                }
                            }
                            val effectiveK = if (ks.isEmpty) 1.0 else ks.min
                            if (effectiveK < 0.999) classShrink(uc) = effectiveK
                        }
                    }

                    // §23: enforce a per-GOO floor so GOOs always render
                    // larger than the largest cultist sprite. Without this, the
                    // 0.455 hard floor + library-map tight regions could shrink
                    // a GOO below an un-shrunk Acolyte/HP, which is wrong.
                    // Cultists never shrink via classShrink (maxDim < 1.6×cultist eligibility check).
                    val cultistDims = factions.flatMap { f =>
                        f.allInPlay.%(_.uclass.utype == Cultist).flatMap { u =>
                            val sample = DrawItem(u.region, f, u.uclass, u.health, u.state, 0, 0)
                            Option(sample.proto).map(p => math.max(p.width, p.height))
                        }
                    }
                    val maxCultistDim = if (cultistDims.nonEmpty) cultistDims.max else 0
                    if (maxCultistDim > 0) {
                        // Per-non-cultist floor: any unit whose proto is naturally larger than
                        // the largest cultist must render at least 1.30× cultist max dim.
                        // Units whose proto is <= cultist size (e.g. Ghouls) are intentionally
                        // small and are skipped — they shrink as before.
                        val nonCultistMinDim = maxCultistDim * 1.30
                        classShrink.toList.foreach { case (uc, k) =>
                            if (uc.utype != Cultist) {
                                val instance = factions.iterator.flatMap(_.allInPlay.iterator)
                                    .find(u => u.uclass == uc && u.region != null)
                                instance.foreach { u =>
                                    val sample = DrawItem(u.region, u.faction, u.uclass, u.health, u.state, 0, 0)
                                    val protoR = sample.proto
                                    if (protoR != null) {
                                        val unitMaxDim = math.max(protoR.width, protoR.height).toDouble
                                        if (unitMaxDim > nonCultistMinDim) {  // eligibility: naturally bigger than the floor target
                                            val effective = unitMaxDim * k
                                            if (effective < nonCultistMinDim) {
                                                val raisedK = math.min(1.0, nonCultistMinDim / unitMaxDim)
                                                classShrink(uc) = raisedK
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }

                // fitAreas: the Library's sizing, measured on the Areas themselves and in the current view.
                if (fitAreas && place.nonEmpty) {
                    if (regionGeomComputed.not || geomHorizontal != horizontal) {
                        val seen = scala.collection.mutable.Map[Int, (Int, Int, Int, Int, Int)]()
                        for (x <- 0 until place.length; y <- 0 until place(0).length) {
                            val c = place(x)(y)
                            if (c != 0) {
                                val (x0, x1, y0, y1, n) = seen.getOrElse(c, (x, x, y, y, 0))
                                seen(c) = (math.min(x0, x), math.max(x1, x), math.min(y0, y), math.max(y1, y), n + 1)
                            }
                        }
                        board.regions.foreach { rg =>
                            val (gx, gy) = gateXY(rg)
                            seen.get(placeAt(gx, gy)).foreach { case (x0, x1, y0, y1, n) =>
                                regionGeom(rg) = if (horizontal) (x1 - x0 + 1, y1 - y0 + 1) else (y1 - y0 + 1, x1 - x0 + 1)
                                regionArea(rg) = n
                                val (cx, cy) = ((x0 + x1) / 2, (y0 + y1) / 2)
                                shaggaiCentre(rg) = if (horizontal || board.isJoinedMap) (cx, cy) else (mp.height - cy, cx)
                            }
                        }
                        geomHorizontal = horizontal
                        regionGeomComputed = true
                    }

                    val here : List[(UnitFigure, DrawRect)] = (for {
                        f <- factionlike.toList
                        u <- f.allInPlay.toList
                        if regionGeom.contains(u.region)
                        p = DrawItem(u.region, f, u.uclass, u.health, u.state, 0, 0).proto
                        if p != null
                    } yield (u, p))

                    // Large Units: one size for the whole map, set by the tightest Area holding one. Never
                    // smaller than 1.3 of the largest Cultist.
                    val cultist = here.filter(_._1.uclass.utype == Cultist).map(x => math.max(x._2.width, x._2.height)).maxOption.getOrElse(60)
                    here.groupBy(_._1.uclass).foreach { case (uc, l) =>
                        val p = l.head._2
                        val dim = math.max(p.width, p.height).toDouble
                        if (uc.utype != Cultist && dim > LargeUnitTriggerMaxDim) {
                            val k = l.map { case (u, _) =>
                                val (w, h) = regionGeom(u.region)
                                math.min(w * 0.8 / p.width, h * 0.8 / p.height)
                            }.min.min(1.0)
                            classShrink(uc) = k.max(cultist * 1.3 / dim).max(0.455).min(1.0)
                        }
                    }

                    // Then everything in a crowded Area by one factor, counting the Gate, Glacier and Worm too.
                    val SafeCoverage = 0.50
                    regionUniformShrink.clear()
                    board.regions.foreach { rg =>
                        regionArea.get(rg).foreach { area =>
                            val units = here.filter(_._1.region == rg).map { case (u, p) => val k = classShrink.getOrElse(u.uclass, 1.0); p.width * k * p.height * k }.sum
                            val gate = if (game.glaciated(rg)) 84 * 84 else (game.gates.has(rg) || game.tiLordsShadowRegions.has(rg)).??(76 * 76)
                            val worm = game.shaggaiWorms.values.exists(_ == rg).??(72 * 72)
                            val coverage = (units + gate + worm) / area.toDouble
                            // Yuggoth's pyramid slopes are triangles, with less usable room than their size says
                            val safe = if (board.greenPyramidRegions.has(rg)) SafeCoverage * 0.65 else SafeCoverage
                            if (coverage > safe)
                                regionUniformShrink(rg) = math.sqrt(safe / coverage).max(0.455)
                        }
                    }
                }

                (if (board.isShaggaiMap) board.regions else areas).foreach { r =>
                    val (rawPx, rawPy) = gateXY(r)
                    val gated = game.gates.has(r)

                    // Auto-center the gate at the region's pixel centroid for library
                    // regions that DON'T host a tome on the map. See Library at Celaeno
                    // mirror for rationale.
                    val isTomeRegion = board.isLibraryMap && TomePlacement.positions.exists(_._1.region == r)
                    val (centeredPx, centeredPy) =
                        if (board.isLibraryMap && !isTomeRegion && regionCentroid.contains(r))
                            regionCentroid(r)
                        else
                            (rawPx, rawPy)

                    // Library: check if an unclaimed tome is in this region
                    val tomeInRegion = if (board.isLibraryMap) TomePlacement.positions.find { case (tome, _, _, _, _) =>
                        tome.region == r && !game.tomeHolders.getOrElse(tome, None).isDefined
                    } else None

                    // Gate position: offset away from tome when tome is present.
                    val (gatePx, gatePy) = tomeInRegion match {
                        case Some((_, _, _, _, th)) if gated => (centeredPx, centeredPy + (th * 0.7).toInt)
                        case _ => (centeredPx, centeredPy)
                    }
                    // Unit anchor: when tome present WITHOUT gate, offset units around tome.
                    // Tome-present branch keeps the hand-coded XY base because that base
                    // was chosen to position units relative to the tome graphic.
                    val (pxRaw, pyRaw) = tomeInRegion match {
                        case Some((_, _, _, _, th)) if !gated => (rawPx, rawPy + (th * 0.7).toInt)
                        case _ => (gatePx, gatePy)
                    }

                    // 2026-05-21: clamp the tome-offset anchor back into the region if the
                    // fixed 0.7×tome-height shift overshoots the bottom edge (happens when
                    // a region is shorter in 3U than in 5U — e.g. Guardian Under the Lake
                    // in library3-place.webp). See Library at Celaeno mirror for details.
                    val (px, py) = if (board.isLibraryMap && place.nonEmpty) {
                        val ax = pxRaw.min(place.length - 1).max(0)
                        val ay0 = pyRaw.min(place(0).length - 1).max(0)
                        val targetY = gatePy.min(place(0).length - 1).max(0)
                        def isWhite(c : Int) =
                            (c >> 16 & 0xFF) > 240 && (c >> 8 & 0xFF) > 240 && (c & 0xFF) > 240
                        if (isWhite(place(ax)(ay0))) {
                            var ny = ay0
                            val step = if (ay0 > targetY) -1 else 1
                            var tries = 0
                            while (ny != targetY && isWhite(place(ax)(ny)) && tries < 400) {
                                ny += step; tries += 1
                            }
                            if (isWhite(place(ax)(ny))) (gatePx, gatePy) else (ax, ny)
                        } else (ax, ay0)
                    } else (pxRaw, pyRaw)

                    // Library maps: validate gate fits inside region, nudge if needed.
                    // Sample regionColor at the (possibly auto-centered) gatePx/gatePy
                    // rather than the hand-coded rawPx/rawPy, so the nudge loop is
                    // anchored to the centroid for non-tome regions.
                    val (adjGatePx, adjGatePy) = if (board.isLibraryMap && place.nonEmpty) {
                        val halfGate = (38 * board.unitScale).toInt
                        val gpx = gatePx.min(place.length - 1).max(0)
                        val gpy = gatePy.min(place(0).length - 1).max(0)
                        var regionColor = place(gpx)(gpy)
                        // If center lands on white boundary, search nearby for the real region color
                        val isWhite = (regionColor >> 16 & 0xFF) > 240 && (regionColor >> 8 & 0xFF) > 240 && (regionColor & 0xFF) > 240
                        if (isWhite) {
                            val searchOffsets = $(10, 20, 30, 40, 50)
                            val dirs = $(0 -> 1, 1 -> 0, 0 -> -1, -1 -> 0, 1 -> 1, -1 -> -1)
                            var found = false
                            searchOffsets.foreach { d => if (!found) dirs.foreach { case (dx, dy) => if (!found) {
                                val sx = (gpx + dx * d).min(place.length - 1).max(0)
                                val sy = (gpy + dy * d).min(place(0).length - 1).max(0)
                                val c = place(sx)(sy)
                                val cw = (c >> 16 & 0xFF) > 240 && (c >> 8 & 0xFF) > 240 && (c & 0xFF) > 240
                                if (!cw && c != 0) { regionColor = c; found = true }
                            }}}
                        }
                        var gx = gatePx; var gy = gatePy
                        // Check corners of gate box; if any are outside region, nudge inward
                        var nudged = false
                        for (attempt <- 0 until 15 if !nudged) {
                            val offsets = $(-halfGate, halfGate)
                            var outsideCount = 0
                            var nudgeDx = 0; var nudgeDy = 0
                            offsets.foreach { ox => offsets.foreach { oy =>
                                val cx = (gx + ox).min(place.length - 1).max(0)
                                val cy = (gy + oy).min(place(0).length - 1).max(0)
                                if (place(cx)(cy) != regionColor) {
                                    outsideCount += 1
                                    // Push away from the failing corner
                                    nudgeDx -= ox.sign * 8
                                    nudgeDy -= oy.sign * 8
                                }
                            }}
                            if (outsideCount == 0) nudged = true
                            else {
                                gx += nudgeDx
                                gy += nudgeDy
                            }
                        }
                        (gx, gy)
                    } else (gatePx, gatePy)

                    val controler = game.setup.%(_.gates.has(r)).single
                    val keeper = controler./~(_.at(r).%(_.onGate).%(_.health == Alive).starting)

                    var fixed : $[DrawItem] = $
                    var all : $[DrawItem] = $
                    var sticking : $[DrawItem] = $
                    var free : $[DrawItem] = $

                    // Colour Out of Space (CS): a Gate corrupted into a Prismatic Well
                    // (display-only, keyed off csPrismaticWellRegions) renders as the well sprite
                    // in place of the normal Gate — the keeper Cultist below still draws on top so
                    // it appears standing inside the well's body.
                    val csWell = game.csPrismaticWellRegions.has(r)

                    // The Invasion (TI): a Lord's Shadow Area renders its own distinct
                    // token (see LordsShadowGate below). Per guide §1.2 rule 3, a Controlled
                    // Gate sharing a Shadow's Area takes the Shadow over as an additional gate
                    // for that controller — the Shadow does NOT disappear mechanically, it's
                    // still there, just no longer the controlled object. So when both a real
                    // Gate and a Shadow occupy the same Area, both tokens must render, offset
                    // apart so neither fully hides the other. (v2.586 tried hiding the Shadow
                    // behind a `gated.not` guard whenever a Gate was also present, which fixed
                    // the original "gate disappeared" report but caused a new one — the Shadow
                    // itself then vanished instead, e.g. Sleeper's Beyond One relocating a Gate
                    // into a Shadow's Area, game Power and Colour, 2026-11-12/13.)
                    val tiShadow = game.tiLordsShadowRegions.has(r)
                    val tiShadowSideBySide = tiShadow && gated
                    val sideOffset = (28 * board.unitScale).toInt
                    val gateDrawPx = if (tiShadowSideBySide) adjGatePx - sideOffset else adjGatePx
                    val shadowDrawPx = if (tiShadowSideBySide) adjGatePx + sideOffset else adjGatePx

                    if (gated && game.chaosGateRegions.has(r).not && csWell.not)
                        fixed +:= DrawItem(r, null, Gate, Alive, $, gateDrawPx, adjGatePy)

                    if (gated && game.chaosGateRegions.has(r).not && csWell)
                        fixed +:= DrawItem(r, CS, PrismaticWell, Alive, $, gateDrawPx, adjGatePy)

                    if (game.chaosGateRegions.has(r))
                        fixed +:= DrawItem(r, DS, ChaosGate, Alive, $, adjGatePx, adjGatePy)

                    if (tiShadow)
                        fixed +:= DrawItem(r, TI, LordsShadowGate, Alive, $, shadowDrawPx, adjGatePy)

                    // Primeval: drawn above the Gate and below units (see the draw order sort)
                    if (game.glaciated(r))
                        fixed +:= DrawItem(r, null, GlacierToken, Alive, $, gateDrawPx, adjGatePy)

                    if (game.glaciated(r) && tiShadowSideBySide)
                        fixed +:= DrawItem(r, null, GlacierToken, Alive, $, shadowDrawPx, adjGatePy)

                    // Shaggai: the Eradication marker covers its place
                    if (game.shaggaiEradicated.has(r)) {
                        val (ex, ey) = shaggaiCentre.getOrElse(r, (adjGatePx, adjGatePy))
                        fixed +:= DrawItem(r, null, EradicationToken, Alive, $, ex, ey)
                    }

                    if (game.shaggaiWorms.values.exists(_ == r)) {
                        val (wx, wy) = shaggaiWormXY(r)
                        fixed +:= DrawItem(r, null, WormToken, Alive, $, wx, wy)
                    }

                    keeper match {
                        case Some(u) =>
                            val tags = u.state ++ game.mummifiedCultists.has(u.ref).$(Mummified)
                            // Colour Out of Space (CS): a Cultist keeping a Prismatic Well is
                            // cropped 40% at the bottom so its base is hidden behind the well's
                            // front rim — it appears to stand down inside the opening. The crop is
                            // a fraction of the Cultist's own drawn height, so it stays aligned
                            // with the well's rim under library-map scaling. Any faction's Cultist.
                            val wellCrop = (csWell && u.uclass.utype == Cultist).?(0.40).|(0.0)
                            fixed +:= DrawItem(r, u.faction, u.uclass, u.health, tags, gateDrawPx, adjGatePy, cropBottomFrac = wellCrop)
                        case _ =>
                    }

                    factionlike.foreach { f =>
                        f.at(r).diff(keeper.$).foreach { u =>
                            val tags = u.state ++ game.mummifiedCultists.has(u.ref).$(Mummified)
                            // Faceless Blight Shapestealing (§1.10 SB3): a successfully
                            // stolen enemy Monster fights for FBE for the current Combat.
                            // Render it in FBE's color while control is active so the
                            // player can actually see the steal on the map — control (and
                            // this override) revert automatically at battle-end. Without
                            // this the unit kept its original owner's color and the steal
                            // looked like it "vanished" (esp. after a page refresh).
                            val drawFaction =
                                if (game.fbeShapestolen.contains(u.ref)) FBE
                                // Colour Out of Space Chromatic Perversion (Section 1.5): an
                                // Excrescence sitting in a Well controlled by another faction is
                                // rendered in that faction's color, same shared control-derivation
                                // used to decide who actually owns it.
                                else if (u.uclass == EffervescentExcrescence) CSExpansion.excrescenceOwner(u)
                                else f
                            // Per-figure Mind Parasite original faction, so each
                            // parasitized cultist splits with its OWN true color
                            // (refreshed every render from the live mapping).
                            val pOrig = if (u.uclass == MindParasiteCultist) game.mindParasiteOriginalFaction.get(u.ref)./(of => (of, game.mindParasiteOriginalUClass.get(u.ref).|(Acolyte))) else None
                            all +:= DrawItem(r, drawFaction, u.uclass, u.health, tags, 0, 0, pOrig)
                        }
                    }

                    // Library at Celaeno: Custodian and Librarian on map as proper units
                    if (board.isLibraryMap) {
                        if (game.custodianRegion.has(r))
                            all +:= DrawItem(r, LibraryFaction, TheCustodian, Alive, $, 0, 0)
                        if (game.librarianRegion.has(r))
                            all +:= DrawItem(r, LibraryFaction, TheLibrarian, Alive, $, 0, 0)
                    }

                    // Yuggoth Phase 2: The Watcher is a neutral faction in `factionlike`
                    // (via neutrals.keys, see Game.scala), so the factionlike loop above
                    // already draws its on-map figure whenever its UnitFigure.region is
                    // set (Awake) and skips it whenever region is null (Asleep/off-map,
                    // see MapExpansion's WatcherAwakenAction/decay-to-0 handling). An
                    // explicit second draw here used to duplicate that same figure in
                    // its Area — removed.

                    if (game.desecrated.has(r))
                        all +:= DrawItem(r, null, DesecrationToken, Alive, $, 0, 0)

                    if (game.webTokens.has(r)) {
                        // Atlach-Nacha: tint web token with owner's faction color
                        val anOwner = game.factions.find(f => f.units.exists(_.uclass == AtlachNacha))
                        all +:= DrawItem(r, anOwner.|(null), WebToken, Alive, $, 0, 0)
                    }

                    if (game.cathedrals.has(r))
                        all +:= DrawItem(r, null, Cathedral, Alive, $, 0, 0)

                    // Firstborn (FB): draw Crater token on map exactly where the gate was
                    // (placed as fixed so the layout engine doesn't offset it like other tokens)
                    if (game.factions.has(FB) && game.fbCraters.has(r))
                        fixed +:= DrawItem(r, FB, Crater, Alive, $, px, py)

                    // Firstborn (FB): draw FB faction glyph at starting region if FB is in the game
                    // (dynamic-start factions don't have permanent board glyphs — render explicitly).
                    // Round 8 Bug 44: use findStaticGlyphPos which scans the placement map to find
                    // the position farthest from the gate where the 60x60 glyph box fits fully
                    // within the region. Guarantees the glyph never overlaps another region
                    // (highest priority) and minimizes gate overlap (placed in the largest empty
                    // space). Glyph is static — same position every render.
                    // Round 8 Bug 52: use `game.setup` (the full faction list set at game creation)
                    // instead of `game.factions` (the play order, set only after PlayDirectionAction).
                    // Otherwise the glyph wouldn't render until after play order was decided.
                    // Faction starting glyphs — placed offset from gate to avoid overlap
                    // Library maps: use fixed offset (findStaticGlyphPos fails on large scaled regions)
                    // Earth maps: use findStaticGlyphPos for smart placement
                    def placeGlyph(f : Faction) {
                        if (game.setup.has(f) && game.starting.get(f).contains(r)) {
                            val (glyphX, glyphY) = if (board.isLibraryMap) {
                                // Search for a position where 80%+ of the glyph is inside the region
                                // Use validated gate position (adjGatePx/Py) as search center
                                var regionColor = place(adjGatePx.min(place.length - 1).max(0))(adjGatePy.min(place(0).length - 1).max(0))
                                // If center is white boundary, search nearby for real region color
                                val rcWhite = (regionColor >> 16 & 0xFF) > 240 && (regionColor >> 8 & 0xFF) > 240 && (regionColor & 0xFF) > 240
                                if (rcWhite) {
                                    val sOffsets = $(10, 20, 30, 40, 50)
                                    val sDirs = $(0 -> 1, 1 -> 0, 0 -> -1, -1 -> 0, 1 -> 1, -1 -> -1)
                                    var rcFound = false
                                    sOffsets.foreach { d => if (!rcFound) sDirs.foreach { case (ddx, ddy) => if (!rcFound) {
                                        val sx2 = (adjGatePx + ddx * d).min(place.length - 1).max(0)
                                        val sy2 = (adjGatePy + ddy * d).min(place(0).length - 1).max(0)
                                        val c2 = place(sx2)(sy2)
                                        val c2w = (c2 >> 16 & 0xFF) > 240 && (c2 >> 8 & 0xFF) > 240 && (c2 & 0xFF) > 240
                                        if (!c2w && c2 != 0) { regionColor = c2; rcFound = true }
                                    }}}
                                }
                                val halfG = (33 * board.unitScale).toInt
                                val halfGate = (38 * board.unitScale).toInt
                                val searchRadius = (150 * board.unitScale).toInt

                                // Try offsets in a spiral pattern around the validated gate position
                                val searchCx = adjGatePx
                                val searchCy = adjGatePy
                                var bestX = searchCx
                                var bestY = searchCy
                                var bestScore = -1
                                val step = 10
                                var dy = -searchRadius
                                while (dy <= searchRadius) {
                                    var dx = -searchRadius
                                    while (dx <= searchRadius) {
                                        val cx = searchCx + dx
                                        val cy = searchCy + dy
                                        if (cx >= halfG && cx < place.length - halfG && cy >= halfG && cy < place(0).length - halfG) {
                                            // Count region pixels in glyph box
                                            var inRegion = 0
                                            var total = 0
                                            var sy = -halfG
                                            while (sy <= halfG) {
                                                var sx = -halfG
                                                while (sx <= halfG) {
                                                    total += 1
                                                    if (place(cx + sx)(cy + sy) == regionColor) inRegion += 1
                                                    sx += 4
                                                }
                                                sy += 4
                                            }
                                                            // Must have 80%+ inside region AND not overlap gate
                                            val pct = inRegion * 100 / total
                                            val gateOverlap = scala.math.abs(cx - searchCx) < halfGate + halfG && scala.math.abs(cy - searchCy) < halfGate + halfG
                                            // Prefer below-gate placement (higher cy = lower on screen)
                                            val belowBonus = if (cy > searchCy) 500 else 0
                                            val score = if (pct >= 80 && !gateOverlap) pct * 1000 + belowBonus + (searchRadius - scala.math.abs(dx) - scala.math.abs(dy))
                                                else if (pct >= 80) pct
                                                else -1
                                            if (score > bestScore) {
                                                bestScore = score
                                                bestX = cx
                                                bestY = cy
                                            }
                                        }
                                        dx += step
                                    }
                                    dy += step
                                }
                                (bestX, bestY)
                            } else if (!horizontal && !board.isJoinedMap) {
                                // Portrait/mobile: rotate coords to original space, find glyph, rotate back.
                                // [2026-05-23] Pass the canonical EarthRegionPalette color so
                                // findStaticGlyphPos doesn't sample the bitmap at the rotated
                                // gate XY (which can land on a GAP pixel and cause the
                                // algorithm to operate on the wrong region — the Australia bug).
                                val (ox, oy) = (rawPy, mp.height - rawPx)
                                val rc = EarthRegionPalette.get(board.id, r).getOrElse(-1)
                                val (fx, fy) = findStaticGlyphPos(ox, oy, rc)
                                (mp.height - fy, fx)
                            } else {
                                // Landscape Earth path. Same palette hardening — the bitmap
                                // sample CAN be wrong even in landscape on certain mobile
                                // viewers / cached asset states. Belt-and-braces.
                                val rc = if (!board.isLibraryMap) EarthRegionPalette.get(board.id, r).getOrElse(-1) else -1
                                findStaticGlyphPos(rawPx, rawPy, rc)
                            }
                            fixed +:= DrawItem(r, f, StartingGlyph, Alive, $, glyphX, glyphY)
                        }
                    }
                    placeGlyph(FB)
                    placeGlyph(TS)
                    placeGlyph(AN)
                    placeGlyph(OW)
                    // HB Fix 88 (2026-06-07): DC glyph rendered on Y'Golonac's first-awaken
                    // region. game.starting(DC) is updated by AwakenedAction(YgolonacDC) in
                    // FactionDC.scala — before first awaken it points to the reserve sentinel
                    // (no map region match), after first awaken it points to the real region.
                    placeGlyph(DC)
                    // Faceless Blight (FBE): dynamic-start faction (picks any empty,
                    // non-adjacent area at setup, §1.6 / Task 3.11.4). Draw its glyph
                    // at runtime keyed on game.starting(FBE) so it appears the instant
                    // FBE picks its start area and never shifts as units stack.
                    placeGlyph(FBE)
                    // Xyrious Storm (XSS): dynamic Sea start area chosen at setup.
                    placeGlyph(XSS)

                    if (game.setup.%(_.iceAge.?(_ == r)).any)
                        all +:= DrawItem(r, null, IceAgeToken, Alive, $, 0, 0)

                    // When a figure keeps its spot between two frames we reuse last
                    // frame's drawing so it doesn't jump around. But the split-colour
                    // marker (parasiteOrig) is NOT part of the match key below, so a
                    // reused figure would keep last frame's colour and never update
                    // when a NEW faction gets mind-parasited. Always copy the fresh
                    // parasiteOrig onto the reused figure so the split colour refreshes.
                    all.foreach { d =>
                        saved.find(o => d.region == o.region && d.faction == o.faction && d.unit == o.unit && d.tags == o.tags && d.health == o.health) match {
                            case Some(o) =>
                                sticking +:= o.copy(parasiteOrig = d.parasiteOrig)
                                saved :-= o
                            case None =>
                                saved.find(o => d.region == o.region && d.faction == o.faction && d.unit == o.unit && d.tags == o.tags) match {
                                    case Some(o) =>
                                        sticking +:= o.copy(health = d.health, parasiteOrig = d.parasiteOrig)
                                        saved :-= o
                                    case None =>
                                        saved.find(o => d.region == o.region && d.faction == o.faction && d.unit == o.unit) match {
                                            case Some(o) =>
                                                sticking +:= o.copy(tags = d.tags, health = d.health, parasiteOrig = d.parasiteOrig)
                                                saved :-= o
                                            case None =>
                                                free +:= d
                                        }
                                }
                        }
                    }

                    // Tome state change in this region (picked up or replaced) → force
                    // re-placement of sticky units so they fill / vacate the tome's space.
                    val tomeStateChangedHere = board.isLibraryMap && TomePlacement.positions.exists { case (tome, _, _, _, _) =>
                        tome.region == r && {
                            val isOnMapNow = !game.tomeHolders.getOrElse(tome, None).isDefined
                            val wasOnMap   = oldTomeOnMap.getOrElse(tome, isOnMapNow)
                            wasOnMap != isOnMapNow
                        }
                    }

                    // fitAreas: lay the Area out again when its sizes or its Worm changed
                    val areaFit = fitAreas.??("" + regionUniformShrink.get(r) + all./(_.unit).distinct./~(classShrink.get).sorted + game.shaggaiWorms.values.exists(_ == r) + horizontal)
                    val areaRefit = fitAreas && areaLaidOut.get(r).has(areaFit).not
                    if (areaRefit)
                        areaLaidOut += r -> areaFit

                    if (free.num > sticking.num * 0 + 3 || free.%(_.unit.isGOO).any || (oldGates.has(r).not && game.gates.has(r)) || tomeStateChangedHere || areaRefit) {
                        free = free ++ sticking
                        sticking = $
                    }

                    def rank(d : DrawItem) = d.unit.utype match {
                        case Token => 0
                        case MapUnit => 0
                        case Building => 0
                        case Cultist => 1
                        case Monster => 2
                        case Terror => 3
                        case GOO => 4
                        case ElderGod => 4
                    }

                    // Library maps: perspective-aware placement. Sprites are bottom-
                    // anchored (the bottom row at y is the unit's "footprint" on the
                    // board, like a real game piece). Apply directional spill caps
                    // matching a perspective view: bottom must be in region, but the
                    // top of the sprite (further from the viewer) may extend into a
                    // neighboring region, and left/right may extend slightly.
                    //
                    // Primary caps (D-perspective):
                    //   bottom 0%, top ≤ 30%, left ≤ 10%, right ≤ 10%
                    // Fallback caps when nothing qualifies (F2):
                    //   bottom 0%, top ≤ 60%, left ≤ 30%, right ≤ 30%
                    //
                    // Within qualifying candidates: minimize unit-on-unit overlap
                    // (the gate sits in `fixed`, so its overlap penalty avoids
                    // placing units on the gate). Earth maps fall through to base
                    // overlap-only behavior unchanged.
                    val unitRegionColor = if (fitAreas && place.nonEmpty)
                        placeAt(px, py)
                    else if (board.isLibraryMap && place.nonEmpty)
                        place(px.min(place.length - 1).max(0))(py.min(place(0).length - 1).max(0))
                    else 0

                    // Share of the oval inside a sprite's box that lies outside the Area
                    def ovalOutside(rect : DrawRect) : Double = {
                        if (rect == null) return 0.0
                        var out = 0
                        var n = 0
                        for (i <- -5 to 5; j <- -5 to 5)
                            if (i * i + j * j <= 27) {
                                n += 1
                                if (placeAt(rect.x + rect.width / 2 + rect.width * i / 11, rect.y + rect.height / 2 + rect.height * j / 11) != unitRegionColor)
                                    out += 1
                            }
                        out.toDouble / n
                    }

                    // For a given rect, compute (bottomOut, topOut, leftOut, rightOut)
                    // as fractions in [0, 1] of the sprite's height/width respectively
                    // that fall outside the region color.
                    def directionalSpill(rect : DrawRect) : (Double, Double, Double, Double) = {
                        if (rect == null || !smallAreas || place.isEmpty) return (0.0, 0.0, 0.0, 0.0)
                        val turned = horizontal.not && board.isJoinedMap.not
                        val pw = if (turned) place(0).length else place.length
                        val ph = if (turned) place.length else place(0).length
                        // Sample the bottom row (1px tall): count out-of-region samples horizontally.
                        var bottomBad = 0; var bottomTotal = 0
                        var sx = rect.x
                        while (sx < rect.x + rect.width) {
                            val cx = sx.min(pw - 1).max(0)
                            val cy = (rect.y + rect.height - 1).min(ph - 1).max(0)
                            if (placeAt(cx, cy) != unitRegionColor) bottomBad += 1
                            bottomTotal += 1
                            sx += 4
                        }
                        // Sample top row (just the very top of the sprite).
                        // Per-DIRECTION top spill: how many TOP rows are entirely out of region,
                        // measured as fraction of sprite height.
                        var topRowsOut = 0
                        var sy = rect.y
                        var topRowsScanned = 0
                        var topDone = false
                        while (sy < rect.y + rect.height && !topDone) {
                            var allOut = true
                            var rx = rect.x
                            while (rx < rect.x + rect.width && allOut) {
                                val cx = rx.min(pw - 1).max(0)
                                val cy = sy.min(ph - 1).max(0)
                                if (placeAt(cx, cy) == unitRegionColor) allOut = false
                                rx += 4
                            }
                            if (allOut) topRowsOut += 1 else topDone = true
                            sy += 1
                            topRowsScanned += 1
                            if (topRowsScanned > rect.height) topDone = true
                        }
                        // Per-direction left/right: leftmost contiguous columns where the entire
                        // column is out of region, as fraction of width. (Likewise on the right.)
                        var leftColsOut = 0
                        var lx = rect.x
                        var leftDone = false
                        while (lx < rect.x + rect.width && !leftDone) {
                            var allOut = true
                            var ly = rect.y
                            while (ly < rect.y + rect.height && allOut) {
                                val cx = lx.min(pw - 1).max(0)
                                val cy = ly.min(ph - 1).max(0)
                                if (placeAt(cx, cy) == unitRegionColor) allOut = false
                                ly += 4
                            }
                            if (allOut) leftColsOut += 1 else leftDone = true
                            lx += 1
                        }
                        var rightColsOut = 0
                        var rx2 = rect.x + rect.width - 1
                        var rightDone = false
                        while (rx2 >= rect.x && !rightDone) {
                            var allOut = true
                            var ry2 = rect.y
                            while (ry2 < rect.y + rect.height && allOut) {
                                val cx = rx2.min(pw - 1).max(0)
                                val cy = ry2.min(ph - 1).max(0)
                                if (placeAt(cx, cy) == unitRegionColor) allOut = false
                                ry2 += 4
                            }
                            if (allOut) rightColsOut += 1 else rightDone = true
                            rx2 -= 1
                        }
                        val bottomFrac = if (bottomTotal > 0) bottomBad.toDouble / bottomTotal else 0.0
                        val topFrac = topRowsOut.toDouble / rect.height.max(1)
                        val leftFrac = leftColsOut.toDouble / rect.width.max(1)
                        val rightFrac = rightColsOut.toDouble / rect.width.max(1)
                        (bottomFrac, topFrac, leftFrac, rightFrac)
                    }

                    def passesCaps(spill : (Double, Double, Double, Double),
                                   bottomCap : Double, topCap : Double,
                                   leftCap : Double, rightCap : Double) : Boolean = {
                        val (b, t, l, r) = spill
                        b <= bottomCap && t <= topCap && l <= leftCap && r <= rightCap
                    }

                    // [2026-05-23] Library tomes that are still on the map (not held
                    // by a faction) are visual fixtures the same way gates are. Without
                    // adding them to the overlap calculation, units (faction or neutral
                    // including iGOOs like Father Dagon) would happily place over the
                    // tome image. Treat tome overlap with the same 25× weight + 500
                    // flat-penalty cliff as gates so candidates that touch a tome are
                    // strongly avoided.
                    val onMapTomes : $[(Int, Int, Int, Int)] = if (board.isLibraryMap)
                        TomePlacement.positions.collect {
                            case (tome, tcx, tcy, tw, th)
                                if tome.region == r && !game.tomeHolders.getOrElse(tome, None).isDefined =>
                                (tcx - tw/2, tcy - th/2, tw, th)
                        }
                    else $

                    def overlapOf(dd : DrawItem) : Double = (draws ++ fixed ++ sticking).map { oo =>
                        val d = dd.rect
                        val o = oo.rect
                        if (d == null || o == null) 0.0
                        else {
                            val w = min(o.x + o.width, d.x + d.width) - max(o.x, d.x)
                            val h = min(o.y + o.height, d.y + d.height) - max(o.y, d.y)
                            val s = (w > 0 && h > 0).?(w * h).|(0)
                            val base = s * (1.0 / (o.width * o.height) + 1.0 / (d.width * d.height))
                            val isGate = oo.unit == Gate || oo.unit == ChaosGate || oo.unit == LordsShadowGate
                            val gateWeight = if (isGate) 25.0 else 1.0
                            // Hard cliff: ANY non-zero overlap with the gate adds a 500.0
                            // flat penalty. Typical unit-on-unit overlap scores are < 5, so any
                            // candidate that touches the gate is dwarfed by any candidate that
                            // doesn't. The 25× weight remains as a tie-breaker WITHIN the
                            // gate-overlapping set when no clear position exists.
                            val gateFlatPenalty = if (isGate && s > 0) 500.0 else 0.0
                            base * gateWeight + gateFlatPenalty
                        }
                    }.sum + onMapTomes.map { case (ox, oy, ow, oh) =>
                        val d = dd.rect
                        if (d == null) 0.0
                        else {
                            val w = min(ox + ow, d.x + d.width) - max(ox, d.x)
                            val h = min(oy + oh, d.y + d.height) - max(oy, d.y)
                            val s = (w > 0 && h > 0).?(w * h).|(0)
                            val base = s * (1.0 / (ow * oh) + 1.0 / (d.width * d.height))
                            val tomeFlatPenalty = if (s > 0) 500.0 else 0.0
                            base * 25.0 + tomeFlatPenalty
                        }
                    }.sum

                    // Conditional enhanced candidate generation: 200 random samples instead of 40,
                    // applied only when a large unit (>= 80% of Ghatanothoa's proto max-dim) is
                    // being placed in a region whose bbox area is no more than 10% larger than
                    // Black Hall's. Black Hall is the canonical "cramped" region where the gate
                    // pile-on happens; any region that size or smaller gets the extra search budget.
                    // Outside this case, 40 candidates is plenty and faster.
                    val ghatoLikeThreshold = (176 * 0.80).toInt   // 80% of Ghatanothoa proto maxDim (96x176)
                    val blackHallAreaOpt = board.regions.find(_.name == "Black Hall").flatMap(regionArea.get)
                    val tightRegionThreshold = blackHallAreaOpt.map(a => (a * 1.10).toInt)

                    // Library-map overlap detection: compute the max fraction of a
                    // candidate's area that overlaps with any single already-placed unit.
                    // Gates and tomes are excluded (handled by the weighted overlapOf penalty).
                    def maxUnitOverlapFrac(dd : DrawItem) : Double = {
                        val d = dd.rect
                        if (d == null || d.width <= 0 || d.height <= 0) return 0.0
                        val dArea = d.width * d.height
                        var maxFrac = 0.0
                        (sticking ++ fixed).foreach { oo =>
                            if (oo.unit != Gate && oo.unit != ChaosGate && oo.unit != LordsShadowGate) {
                                val o = oo.rect
                                if (o != null && o.width > 0 && o.height > 0) {
                                    val w = min(o.x + o.width, d.x + d.width) - max(o.x, d.x)
                                    val h = min(o.y + o.height, d.y + d.height) - max(o.y, d.y)
                                    if (w > 0 && h > 0) {
                                        val inter = w * h
                                        val frac = inter.toDouble / dArea
                                        if (frac > maxFrac) maxFrac = frac
                                    }
                                }
                            }
                        }
                        maxFrac
                    }

                    val OverlapThreshold = 0.30
                    // Dreamlands: no part of a Unit may cover a printed tunnel mark, in this Area or a neighbouring one
                    def coversMark(d : DrawItem) : Boolean = {
                        val q = d.rect
                        q != null && activeGlyphPlacer.coversMark(q.x, q.y, q.x + q.width, q.y + q.height)
                    }

                    def placeUnits(units : $[DrawItem]) : Unit = {
                        units.sortBy(d => -rank(d)).foreach { d =>
                            val protoR = d.proto
                            val isLargeUnit = d.unit.utype != Cultist && protoR != null &&
                                              math.max(protoR.width, protoR.height) >= ghatoLikeThreshold
                            val isTightRegion = tightRegionThreshold.exists(t => regionArea.get(r).exists(_ <= t))
                            val candidateCount = if (fitAreas) (d.unit.utype == Cultist).?(120).|(500) else if (board.isLibraryMap && isLargeUnit && isTightRegion) 200 else 40

                            val partitioned = board.isLibraryMap && LtPartitions.contains((board.id, r.name))

                            def generateCandidates(count : Int) = Array.tabulate(count)(n =>
                                if (partitioned) findWeighted(px, py, r) else find(px, py)
                            ).sortBy { case (x, y) => ((x - px).abs * 5 + (y - py).abs) }
                                .map { case (x, y) => DrawItem(d.region, d.faction, d.unit, d.health, d.tags, x, y, d.parasiteOrig) }

                            // Candidates that leave the tunnel marks visible. More are tried when none does.
                            def generateClear(count : Int) : Array[DrawItem] = {
                                val l = generateCandidates(count)
                                if (activeGlyphPlacer.marks.none)
                                    l
                                else
                                    $(() => l, () => generateCandidates(400), () => generateCandidates(2000)).iterator.map(_().filterNot(coversMark)).find(_.nonEmpty).getOrElse(l)
                            }

                            def pickBest(candidates : Array[DrawItem]) : DrawItem = if (fitAreas && place.nonEmpty) {
                                // As on the Library, with a first try that keeps the whole Unit inside
                                val withSpill = candidates.toSeq.map(c => (c, directionalSpill(c.rect)))
                                val pools = $((0.05, 0.05), (0.15, 0.10), (0.30, 0.20))./{ case (top, side) => withSpill.filter { case (_, s) => passesCaps(s, 0.0, top, side, side) } }
                                val pool = pools.find(_.nonEmpty).getOrElse(withSpill)
                                pool.minBy { case (c, (b, t, l, r)) => overlapOf(c) + (b + t + l + r) * 20 + board.isShaggaiMap.not.?(ovalOutside(c.rect) * 20).|(0.0) }._1
                            } else if (board.isLibraryMap && place.nonEmpty) {
                                val withSpill = candidates.toSeq.map(c => (c, directionalSpill(c.rect)))
                                val primary = withSpill.filter { case (_, s) => passesCaps(s, 0.0, 0.30, 0.10, 0.10) }
                                val pool = if (primary.nonEmpty) primary
                                           else withSpill.filter { case (_, s) => passesCaps(s, 0.0, 0.60, 0.30, 0.30) }
                                if (pool.nonEmpty) pool.minBy { case (c, _) => overlapOf(c) }._1
                                else candidates.minBy(overlapOf)
                            } else candidates.minBy(overlapOf)

                            val candidatesForArcticTrace = generateClear(candidateCount)
                            var chosen = pickBest(candidatesForArcticTrace)

                            // Master ticker row 2 (2026-08-21): Arctic Ocean units bunch to one
                            // end of the region in rotated/portrait view only. Log-only trace,
                            // no behavior change — scoped tight (portrait + non-library + this
                            // one region) so it can't spam any other game.
                            if (!horizontal && !board.isLibraryMap && r.name == "Arctic Ocean")
                                println(s"[ARCTIC-PLACE-TRACE] unit=${d.unit} anchor=(${px},${py}) candidates=${candidatesForArcticTrace.map(c => s"(${c.x},${c.y})").mkString(",")} chosen=(${chosen.x},${chosen.y}) mpH=${mp.height} mpW=${mp.width}")

                            // Library-map overlap check: if chosen overlaps >30% onto
                            // another unit, retry once with an extended candidate pool.
                            // (No shrink-redo — the up-front coverage shrink already sized
                            // the room, so residual overlap is minimal.)
                            if (smallAreas && maxUnitOverlapFrac(chosen) > OverlapThreshold)
                                chosen = pickBest(generateClear(500))

                            sticking +:= chosen
                        }
                    }

                    placeUnits(free)

                    draws ++= fixed
                    draws ++= sticking
                    oldPositions ++= sticking
                }

                oldGates = game.gates
                if (board.isLibraryMap)
                    oldTomeOnMap = TomePlacement.positions.map { case (tome, _, _, _, _) =>
                        tome -> !game.tomeHolders.getOrElse(tome, None).isDefined
                    }.toMap

                // DS starting region glyph (DS isn't in the DrawItem loop above because
                // it only shows when cultists are present, unlike FB/TS/AN/OW which show always)
                game.starting.get(DS).filter(_ => DS.cultists.any).foreach { r =>
                    val size = (60 * board.unitScale).toInt
                    val (sx, sy) = if (!horizontal && !board.isJoinedMap) {
                        // Parallel-guide Fix 24 partial: portrait Earth — pass canonical
                        // EarthRegionPalette color so findStaticGlyphPos doesn't sample the
                        // bitmap at the rotated gate XY (gap-pixel risk → wrong region).
                        val (ox, oy) = gateXYO(r)
                        val rc = EarthRegionPalette.get(board.id, r).getOrElse(-1)
                        val (fx, fy) = findStaticGlyphPos(ox, oy, rc)
                        (mp.height - fy, fx)
                    } else {
                        val (gx, gy) = gateXY(r)
                        findStaticGlyphPos(gx, gy)
                    }
                    g.drawImage(getAsset("ds-glyph"), sx - size / 2, sy - size / 2, size, size)
                }

                // Library at Celaeno: draw tomes on the map for unclaimed tomes
                if (board.isLibraryMap) {
                    val tomeImg = getAsset("library-tome")
                    TomePlacement.positions.foreach { case (tome, tcx, tcy, tw, th) =>
                        val held = game.tomeHolders.getOrElse(tome, None).isDefined
                        if (!held) {
                            val (sx, sy) = if (horizontal) {
                                if (tcy < 1792) (tcx + 1791, tcy) else (tcx, tcy - 1792)
                            } else (tcx, tcy)
                            g.drawImage(tomeImg, sx - tw/2, sy - th/2, tw, th)
                        }
                    }

                    // Draw Custodian and Librarian in starting circles when off-map
                    val has5L = board.regions.exists(_.name == "Scorched Chamber")
                    val (libX, libY) = if (has5L) LibraryUnitPlacement.librarianPos5L else LibraryUnitPlacement.librarianPos3L
                    val (cusX, cusY) = if (has5L) LibraryUnitPlacement.custodianPos5L else LibraryUnitPlacement.custodianPos3L

                    def toScreen(vx : Int, vy : Int) = if (horizontal) {
                        if (vy < 1792) (vx + 1791, vy) else (vx, vy - 1792)
                    } else (vx, vy)

                    val us = LibraryUnitPlacement.unitSize
                    if (game.librarianRegion.isEmpty) {
                        val (sx, sy) = toScreen(libX, libY)
                        g.drawImage(getAsset("librarian-icon"), sx - us/2, sy - us/2, us, us)
                    }
                    if (game.custodianRegion.isEmpty) {
                        val (sx, sy) = toScreen(cusX, cusY)
                        g.drawImage(getAsset("custodian-icon"), sx - us/2, sy - us/2, us, us)
                    }
                }

                draws.sortBy(d => d.y + (d.unit == Gate || d.unit == ChaosGate || d.unit == LordsShadowGate || d.unit == PrismaticWell).?(-2000).|(0) + (d.unit == GlacierToken).?(-1500).|(0) + (d.unit == WormToken || d.unit == EradicationToken).?(-1900).|(0) + (d.unit == DesecrationToken || d.unit == WebToken).?(-1000).|(0))./(_.rect).%(r => r != null).foreach { d =>
                    g.globalAlpha = d.alpha
                    val outlined = d.outline || outlinedAssets.contains(d.key)
                    val outlineR = board.unitScale.round.toInt.max(1)
                    def outline(x : Double, y : Double) = if (outlined) drawOutline(g, d.key, x, y, d.width, d.height, outlineR, d.alpha < 1.0)
                    if (d.splitTint.any) {
                        outline(d.x, d.y)
                        val leftImg = d.tint./(t => getTintedAsset(d.key, t)).|(getAsset(d.key))
                        val rightImg = getTintedAsset(d.key, d.splitTint.get)
                        val halfW = d.width / 2
                        g.save()
                        g.beginPath()
                        g.rect(d.x, d.y, halfW, d.height)
                        g.clip()
                        g.drawImage(leftImg, d.x, d.y, d.width, d.height)
                        g.restore()
                        g.save()
                        g.beginPath()
                        g.rect(d.x + halfW, d.y, d.width - halfW, d.height)
                        g.clip()
                        g.drawImage(rightImg, d.x, d.y, d.width, d.height)
                        g.restore()
                        // Thin black divider down the seam so two similar half-colors
                        // stay distinguishable. Drawn as a BLACK-tinted copy of the same
                        // sprite clipped to a narrow center band, so the line only lands
                        // on the figure silhouette (never in the transparent corners).
                        val blackImg = getBlackSilhouette(d.key)
                        val bandW = math.max(2, d.width / 24)
                        g.save()
                        g.beginPath()
                        g.rect(d.x + halfW - bandW / 2, d.y, bandW, d.height)
                        g.clip()
                        g.drawImage(blackImg, d.x, d.y, d.width, d.height)
                        g.restore()
                    } else if (d.rotation != 0.0) {
                        g.save()
                        g.translate(d.x + d.width / 2.0, d.y + d.height / 2.0)
                        g.rotate(d.rotation * math.Pi / 180.0)
                        outline(-d.width / 2, -d.height / 2)
                        g.drawImage(d.tint./(t => getTintedAsset(d.key, t)).|(getAsset(d.key)), -d.width / 2, -d.height / 2, d.width, d.height)
                        g.restore()
                    } else if (d.cropBottomFrac > 0.0) {
                        // Colour Out of Space (CS): a Cultist standing in a Prismatic Well is
                        // clipped so its bottom fraction is hidden behind the well's front rim.
                        g.save()
                        g.beginPath()
                        g.rect(d.x, d.y, d.width, (d.height * (1.0 - d.cropBottomFrac)).toInt)
                        g.clip()
                        outline(d.x, d.y)
                        g.drawImage(d.tint./(t => getTintedAsset(d.key, t)).|(getAsset(d.key)), d.x, d.y, d.width, d.height)
                        g.restore()
                    } else {
                        outline(d.x, d.y)
                        g.drawImage(d.tint./(t => getTintedAsset(d.key, t)).|(getAsset(d.key)), d.x, d.y, d.width, d.height)
                    }
                    g.globalAlpha = 1.0
                }


                draws.sortBy(d => d.y + (d.unit == Gate || d.unit == ChaosGate || d.unit == LordsShadowGate || d.unit == PrismaticWell).?(-2000).|(0) + (d.unit == GlacierToken).?(-1500).|(0) + (d.unit == WormToken || d.unit == EradicationToken).?(-1900).|(0) + (d.unit == DesecrationToken || d.unit == WebToken).?(-1000).|(0)).foreach { d =>
                    if (d.icon.any)
                        g.drawImage(getAsset(d.icon.get.key), d.icon.get.x, d.icon.get.y)
                }

                // Library: draw hint card, tome info, and white Custodian/Librarian silhouettes
                // Horizontal: top-right corner (left-to-right: hint, tome, custodian/librarian stacked)
                // Vertical: top-left side (top-to-bottom: hint, tome, custodian, librarian, below ritual tracker)
                if (board.isLibraryMap) {
                    if (horizontal) {
                        // Horizontal: top-right corner, left-to-right (image space)
                        val silSize = 100
                        val tomeInfoW = 80
                        val tomeInfoH = 112
                        val hintW = 100
                        val hintH = 140
                        val silX = mp.width - 120
                        val tomeInfoX = silX - tomeInfoW - 10
                        val hintX = tomeInfoX - hintW - 10
                        g.globalAlpha = 0.85
                        g.drawImage(getAsset("library-hint-card"), hintX, 10, hintW, hintH)
                        g.drawImage(getAsset("library-tome-card"), tomeInfoX, 10, tomeInfoW, tomeInfoH)
                        g.globalAlpha = 0.8
                        g.drawImage(getAsset("custodian-silhouette"), silX, 10, silSize, silSize)
                        g.drawImage(getAsset("librarian-silhouette"), silX, 120, silSize, silSize)
                        g.globalAlpha = 1.0
                    } else {
                        // Vertical: stacked top-to-bottom just below the ritual circle and
                        // horizontally centered on it. The circle is a viewport-fixed HTML
                        // element, so draw the icons in backing-store pixels (identity
                        // transform) anchored to the circle's live on-screen rect. imgScale
                        // matches the map fit-scale so the icons keep a consistent size.
                        val dwv = 12
                        val dhv = 12
                        val fitWv = (dwv + mp.width + dwv) * bitmap.height < bitmap.width * (dhv + mp.height + dhv)
                        val imgScale = if (fitWv) 1.0 * bitmap.height / (dhv + mp.height + dhv) else 1.0 * bitmap.width / (dwv + mp.width + dwv)
                        val silSize = 100 * imgScale
                        val tomeInfoW = 80 * imgScale
                        val tomeInfoH = 112 * imgScale
                        val hintW = 100 * imgScale
                        val hintH = 140 * imgScale
                        val gap = 10 * imgScale
                        val (colCX, stackTopY) = libraryVerticalAnchor(bitmap.canvas, bitmap.width, bitmap.height, imgScale)
                        val hintX = colCX - hintW / 2
                        val hintY = stackTopY
                        val tomeInfoX = colCX - tomeInfoW / 2
                        val tomeY = hintY + hintH + gap
                        val silX = colCX - silSize / 2
                        val silY1 = tomeY + tomeInfoH + gap
                        val silY2 = silY1 + silSize + gap
                        g.save()
                        g.setTransform(1, 0, 0, 1, 0, 0)
                        g.globalAlpha = 0.85
                        g.drawImage(getAsset("library-hint-card"), hintX, hintY, hintW, hintH)
                        g.drawImage(getAsset("library-tome-card"), tomeInfoX, tomeY, tomeInfoW, tomeInfoH)
                        g.globalAlpha = 0.8
                        g.drawImage(getAsset("custodian-silhouette"), silX, silY1, silSize, silSize)
                        g.drawImage(getAsset("librarian-silhouette"), silX, silY2, silSize, silSize)
                        g.globalAlpha = 1.0
                        g.restore()
                    }
                }

                // Map rules icons (Yuggoth, Primeval, Shaggai, Dreamlands), stacked vertically like Library icons in portrait
                if (MapRuleIcons.keys(board).any) {
                    g.save()
                    g.setTransform(1, 0, 0, 1, 0, 0)
                    mapRuleIconBoxes(bitmap.canvas).foreach { case (overlayKey, assetId, x, y, size) =>
                        g.globalAlpha = 0.85
                        g.shadowColor = "white"
                        g.shadowBlur = 8
                        g.drawImage(getAsset(assetId), x, y, size, size)
                        g.shadowColor = "transparent"
                        g.shadowBlur = 0
                        // Watcher icon: add status (A/S) and decay number in red
                        if (overlayKey == "YuggothWatcher") {
                            g.globalAlpha = 1.0
                            g.font = "bold " + (size * 0.36).toInt + "px sans-serif"
                            g.textAlign = "center"
                            g.textBaseline = "middle"
                            g.fillStyle = "red"
                            g.strokeStyle = "black"
                            g.lineWidth = 2.0
                            val status = if (game.watcherAsleep) "S" else "A"
                            g.strokeText(status, x + size * 0.32, y + size * 0.6)
                            g.fillText(status, x + size * 0.32, y + size * 0.6)
                            g.strokeText(game.watcherPosition.toString, x + size * 0.68, y + size * 0.6)
                            g.fillText(game.watcherPosition.toString, x + size * 0.68, y + size * 0.6)
                        }
                    }
                    g.globalAlpha = 1.0
                    g.restore()
                }

                // Shaggai: the number on each Worm
                if (board.isShaggaiMap) {
                    g.font = "bold " + (34 * board.unitScale).toInt + "px sans-serif"
                    g.textAlign = "center"
                    g.textBaseline = "middle"
                    g.lineWidth = 4.0
                    g.strokeStyle = "white"
                    g.fillStyle = "#d00000"
                    game.shaggaiWorms.foreach { case (n, r) =>
                        val (nx, ny) = shaggaiWormXY(r)
                        g.font = "bold " + (34 * regionUniformShrink.getOrElse(r, 1.0)).toInt + "px sans-serif"
                        g.strokeText(n.toString, nx, ny)
                        g.fillText(n.toString, nx, ny)
                    }
                }

                // TB Mantle: draw "to mantle" text on areas adjacent to the Mantle
                if (setup.seating.has(TB) && game.tbMantleInPlay && game.tbMantleAreas.any) {
                    g.font = "bold " + (18 * board.unitScale).toInt + "px sans-serif"
                    g.textAlign = "center"
                    g.textBaseline = "middle"
                    g.lineWidth = 3.0
                    g.strokeStyle = "rgba(0,0,0,0.8)"
                    g.fillStyle = "white"
                    val mantleImg = getAsset("tb-mantle")
                    val imgSize = (48 * board.unitScale).toInt
                    game.tbMantleAreas.foreach { r =>
                        val (gx, gy) = gateXY(r)
                        val imgY = gy + (45 * board.unitScale).toInt
                        g.drawImage(mantleImg, gx - imgSize / 2, imgY, imgSize, imgSize)
                        val textY = imgY + imgSize / 2
                        g.strokeText("to Mantle", gx, textY)
                        g.fillText("to Mantle", gx, textY)
                    }
                }

                // The Invasion (TI): a small numbered badge on every Area holding 1+
                // Portents, offset below the Area's gate anchor so it never sits on top
                // of a Gate/Lord's Shadow render (Portents can never share an Area with one).
                if (setup.seating.has(TI) && game.tiPortents.nonEmpty) {
                    val badgeR = (16 * board.unitScale).toInt
                    g.font = "bold " + (20 * board.unitScale).toInt + "px sans-serif"
                    g.textAlign = "center"
                    g.textBaseline = "middle"
                    game.tiPortents.foreach { case (r, count) =>
                        if (count > 0) {
                            val (gx, gy) = gateXY(r)
                            val by = gy + (45 * board.unitScale).toInt
                            g.beginPath()
                            g.arc(gx, by, badgeR, 0, 2 * math.Pi)
                            g.fillStyle = "#94382b"
                            g.fill()
                            g.lineWidth = 2.0
                            g.strokeStyle = "white"
                            g.stroke()
                            g.fillStyle = "white"
                            g.fillText(count.toString, gx, by)
                        }
                    }
                }

            }

            // Library (vertical only): the ritual-circle HUD marker is a viewport-fixed
            // HTML element, but the overlay icons are painted on the map canvas. To keep
            // the icon stack directly below the circle and centered on it at every screen
            // size, read the circle's live on-screen rect and convert it into the canvas
            // backing-store pixel space. Returns (columnCenterX, stackTopY) in backing px.
            // Scale of a board drawn turned a quarter (portrait view, every non-Library map), as in drawMap
            def turnedBoardScale(mw : Int, mh : Int, cw : Int, ch : Int) : Double =
                min(1.0 * cw / (12 + mh + 12), 1.0 * ch / (12 + mw + 12))

            def libraryVerticalAnchor(cv : dom.html.Canvas, bw : Int, bh : Int, imgScale : Double) : (Double, Double) = {
                val bRect = cv.getBoundingClientRect()
                val vpx = if (bRect.width > 0) bw / bRect.width else 1.0
                val vpy = if (bRect.height > 0) bh / bRect.height else 1.0
                val roaNum = dom.document.getElementById("roa-cost-num")
                if (roaNum != null && roaNum.parentNode != null) {
                    val circle = roaNum.parentNode.asInstanceOf[dom.Element]
                    // Find the IMG element inside the circle span to measure the actual image bottom
                    val imgOpt = circle.querySelector("img")
                    val measureFrom = if (imgOpt != null) imgOpt.asInstanceOf[dom.Element] else circle
                    val cr = measureFrom.getBoundingClientRect()
                    // Horizontal center from the ritual circle's center (use circle, not img)
                    val circleRect = circle.getBoundingClientRect()
                    // (kept far enough right that a 100-pixel icon is not cut off by the map's left edge)
                    val cx = max((circleRect.left + circleRect.width / 2 - bRect.left) * vpx, 54.0 * imgScale)
                    // Vertical: start just below the bottom edge of the IMAGE
                    val bottom = (cr.bottom - bRect.top) * vpy
                    // Row3 @@@ 2026-07-26: library hint card top positioned just below ritual circle bottom,
                    // horizontally centered on ritual circle center, forming straight vertical stack down left side.
                    // Gap is 5px (reduced from an earlier 30px) per owner feedback that the icons
                    // were still way too high. Matches all five builds; do not "restore" 30px.
                    (cx, bottom + 5.0 * vpy)
                } else {
                    // Fallback if the circle element is not present yet
                    (75.0 * imgScale, 180.0 * imgScale)
                }
            }

            // Map rules icons in canvas pixels: (overlay key, asset, x, y, size). Used by the drawing and
            // by the click check, so an icon always opens where it is shown.
            def mapRuleIconBoxes(cv : dom.html.Canvas) : $[(String, String, Double, Double, Double)] = {
                // "-h" exists only for joined maps (Library, Dreamlands); other maps are turned when vertical
                val mp = if (board.isJoinedMap && horizontal) getAsset(board.id + "-h") else getAsset(board.id)
                val turned = !horizontal && !board.isJoinedMap
                val w = 12 + turned.?(mp.height).|(mp.width) + 12
                val h = 12 + turned.?(mp.width).|(mp.height) + 12
                val scale = min(1.0 * cv.width / w, 1.0 * cv.height / h)
                val size = MapRuleIcons.size(board, horizontal) * scale

                if (MapRuleIcons.isColumn(board, horizontal)) {
                    val (cx, top) = libraryVerticalAnchor(cv, cv.width, cv.height, scale)
                    MapRuleIcons.keys(board).zipWithIndex./{ case ((key, asset), i) =>
                        (key, asset, cx - size / 2, top + i * (size + MapRuleIcons.gap * scale), size)
                    }
                }
                else
                    MapRuleIcons.keys(board).zipWithIndex./{ case ((key, asset), i) =>
                        val (x, y) = MapRuleIcons.position(board, mp.width, i)
                        (key, asset, (cv.width - w * scale) / 2 + (12 + x) * scale, (cv.height - h * scale) / 2 + (12 + y) * scale, size)
                    }
            }

            // Library: check if click hits a tome or silhouette on the map
            def checkLibraryClick(e : dom.MouseEvent, mapElem : html.Element) : Boolean = {
                if (!board.isLibraryMap) return false
                implicit val g = displayGame
                val canvas = map.canvas
                val rect = canvas.getBoundingClientRect()
                val clickX = e.clientX - rect.left
                val clickY = e.clientY - rect.top
                val scaleX = canvas.width.toDouble / rect.width
                val scaleY = canvas.height.toDouble / rect.height
                val cx = (clickX * scaleX).toInt
                val cy = (clickY * scaleY).toInt

                val mp = if (horizontal) getAsset(board.id + "-h") else getAsset(board.id)
                val dw = 12
                val dh = 12
                val fitW = (dw + mp.width + dw) * canvas.height < canvas.width * (dh + mp.height + dh)
                val imgScale = if (fitW) 1.0 * canvas.height / (dh + mp.height + dh) else 1.0 * canvas.width / (dw + mp.width + dw)
                val offsetX = if (fitW) (canvas.width - (dw + mp.width + dw) * imgScale) / 2.0 else 0.0
                val offsetY = if (fitW) 0.0 else (canvas.height - (dh + mp.height + dh) * imgScale) / 2.0

                def imgToCanvas(ix : Int, iy : Int) = (offsetX + (dw + ix) * imgScale, offsetY + (dh + iy) * imgScale)

                // Check tomes
                TomePlacement.positions.foreach { case (tome, tcx, tcy, tw, th) =>
                    val held = g.tomeHolders.getOrElse(tome, None).isDefined
                    if (!held) {
                        val (sx, sy) = if (horizontal) {
                            if (tcy < 1792) (tcx + 1791, tcy) else (tcx, tcy - 1792)
                        } else (tcx, tcy)
                        val (ccx, ccy) = imgToCanvas(sx, sy)
                        val hw = (tw * imgScale / 2).toInt
                        val hh = (th * imgScale / 2).toInt
                        if (cx >= ccx - hw && cx <= ccx + hw && cy >= ccy - hh && cy <= ccy + hh) {
                            Overlays.onExternalClick(tome.name, true)
                            return true
                        }
                    }
                }

                // Check tome info card, hint card, custodian/librarian silhouettes
                // Positions match the drawing code above (conditional on horizontal/vertical)
                val silSize = 100 * imgScale
                val tomeInfoW = 80 * imgScale
                val tomeInfoH = 112 * imgScale
                val hintW = 100 * imgScale
                val hintH = 140 * imgScale
                val (hintCX, hintCY, tomeInfoCX, tomeInfoCY, silX, silY1, silY2) = if (horizontal) {
                    // Horizontal: top-right corner
                    val (silX, silY1) = imgToCanvas(mp.width - 120, 10)
                    val (tomeInfoCX, tomeInfoCY) = imgToCanvas(mp.width - 120 - 80 - 10, 10)
                    val (hintCX, hintCY) = imgToCanvas(mp.width - 120 - 80 - 10 - 100 - 10, 10)
                    val (_, silY2) = imgToCanvas(mp.width - 120, 120)
                    (hintCX, hintCY, tomeInfoCX, tomeInfoCY, silX, silY1, silY2)
                } else {
                    // Vertical: stacked below the ritual circle, centered on it — matches
                    // the draw code, which anchors to the circle's live on-screen rect in
                    // backing-store pixels (cx/cy above are already in backing px).
                    val (colCX, stackTopY) = libraryVerticalAnchor(canvas, canvas.width, canvas.height, imgScale)
                    val gap = 10 * imgScale
                    val hintCX = colCX - hintW / 2
                    val hintCY = stackTopY
                    val tomeInfoCX = colCX - tomeInfoW / 2
                    val tomeInfoCY = stackTopY + hintH + gap
                    val silX = colCX - silSize / 2
                    val silY1 = tomeInfoCY + tomeInfoH + gap
                    val silY2 = silY1 + silSize + gap
                    (hintCX, hintCY, tomeInfoCX, tomeInfoCY, silX, silY1, silY2)
                }
                if (cx >= tomeInfoCX && cx <= tomeInfoCX + tomeInfoW && cy >= tomeInfoCY && cy <= tomeInfoCY + tomeInfoH) {
                    Overlays.onExternalClick("LibraryTomeInfo", true)
                    return true
                }
                if (cx >= hintCX && cx <= hintCX + hintW && cy >= hintCY && cy <= hintCY + hintH) {
                    Overlays.onExternalClick("LibraryHintCard", true)
                    return true
                }
                if (cx >= silX && cx <= silX + silSize && cy >= silY1 && cy <= silY1 + silSize) {
                    Overlays.onExternalClick("Custodian", true)
                    return true
                }
                if (cx >= silX && cx <= silX + silSize && cy >= silY2 && cy <= silY2 + silSize) {
                    Overlays.onExternalClick("Librarian", true)
                    return true
                }

                false
            }

            // Map rules icons: check a click against the icons drawn above
            def checkMapRuleIconClick(e : dom.MouseEvent) : Boolean = {
                val canvas = map.canvas
                val rect = canvas.getBoundingClientRect()
                val cx = (e.clientX - rect.left) * canvas.width / rect.width
                val cy = (e.clientY - rect.top) * canvas.height / rect.height

                if (MapRuleIcons.keys(board).none) return false

                val hit = mapRuleIconBoxes(canvas).find { case (_, _, x, y, size) => cx >= x && cx <= x + size && cy >= y && cy <= y + size }
                hit.foreach { case (key, _, _, _, _) => Overlays.onExternalClick(key, true) }
                hit.any
            }

            mapSmall.onclick = (e) => {
                if (!checkLibraryClick(e, mapSmall) && !checkMapRuleIconClick(e)) {
                    hide(mapSmall.parentElement.parentElement)
                    show(mapBig.parentElement.parentElement)

                    map = mapBitmapBig
                    invalidateMapSize()
                    drawMap(displayGame)
                }
            }

            mapBig.onclick = (e) => {
                if (!checkLibraryClick(e, mapBig) && !checkMapRuleIconClick(e)) {
                    hide(mapBig.parentElement.parentElement)
                    show(mapSmall.parentElement.parentElement)

                    map = mapBitmapSmall
                    invalidateMapSize()
                    drawMap(displayGame)
                }
            }

            drawMap(displayGame)

            val statusBitmaps = statuses.take(seating.num)./(s => new CachedBitmap(s))

            def factionStatus(f : Faction, b : CachedBitmap)(implicit game : Game) {
                if (!game.setup.has(f))
                    return
                // Debug logging removed — was firing on every UI cycle for every faction, causing severe slowdown

                def div(styles : String*)(content : String) = if (styles.none) "<div>" + content + "</div>" else "<div class=\"" + styles.mkString(" ") + "\">" + content + "</div>"
                def r(content : String) = div("right")(content)

                val current = game.factions.starting.has(f)

                // Library at Celaeno: silence token icon next to faction name
                val stCount = if (board.isLibraryMap) game.silenceTokens.getOrElse(f, 0) else 0
                val silenceTokenIcon = if (stCount > 0)
                    s""" <span onclick='event.stopPropagation(); onExternalClick("SilenceToken", true)' onpointerover='event.stopPropagation(); onExternalOver("SilenceToken", true)' onpointerout='event.stopPropagation(); onExternalOut("SilenceToken", true)' style='cursor:pointer'><img src='${Overlays.imageSource("silence-token")}' style='height:1.2em; vertical-align:middle;'/></span>"""
                else ""
                // CS's rainbow name uses a background-clip:text gradient (.cs in index.html),
                // which fails to paint here specifically: this compact card name sits next to
                // a sibling <canvas> (the faction glyph) in the same stacking context, and the
                // existing translateZ(0) layer-promotion hack on .cs still doesn't make Chromium
                // paint the clipped text in that layout (confirmed blank via direct element
                // screenshot, even though the DOM/computed styles are all correct). Solid-color
                // spans always paint, so build CS's rainbow text out of those instead of the
                // fragile clip trick — this must cover any length of text (the short "CS" case
                // was already patched this way, but the full "Colour Out of Space" name shares
                // the exact same bug and was still falling through to the broken gradient).
                def csRainbowSpan(text : String) : String = {
                    val stops = Seq((0.00, 0xd0, 0x70, 0xd0), (0.14, 0xb4, 0x5c, 0xff), (0.30, 0x6a, 0x7b, 0xff),
                                     (0.46, 0x3f, 0xc8, 0xd0), (0.60, 0x4f, 0xd0, 0x6b), (0.74, 0xff, 0xd2, 0x3f),
                                     (0.88, 0xff, 0x8c, 0x42), (1.00, 0xff, 0x5f, 0xa2))
                    def colorAt(t : Double) : String = {
                        val (lo, hi) = stops.zip(stops.drop(1)).find { case ((p0, _, _, _), (p1, _, _, _)) => t >= p0 && t <= p1 }.getOrElse((stops.head, stops.head))
                        val (p0, r0, g0, b0) = lo
                        val (p1, r1, g1, b1) = hi
                        val span = if (p1 > p0) (t - p0) / (p1 - p0) else 0.0
                        def mix(a : Int, b : Int) = math.round(a + (b - a) * span).toInt
                        "#%02x%02x%02x".format(mix(r0, r1), mix(g0, g1), mix(b0, b1))
                    }
                    val n = text.length
                    text.zipWithIndex.map { case (ch, i) =>
                        val t = if (n <= 1) 0.0 else i.toDouble / (n - 1)
                        s"""<span style="color:${colorAt(t)}">$ch</span>"""
                    }.mkString("")
                }
                val nameStyled = if (f == CS) s"""<span class="inline-block">${csRainbowSpan(f.name)}</span>""" else "" + f
                // Player name (only when renamed from the default): first 5 letters next to the
                // full faction name, first letter next to the acronym. Same white, normal-weight
                // font as the power line below (the name div is 120% bold, so scale back to 100%).
                def playerTag(n : String) = s"""<span class="power" style="font-size:83%; font-weight:normal; margin-left:0.4em;">${n}</span>"""
                val pName = game.playerNames.get(f)
                val name = div("name")(nameStyled + pName./(n => playerTag(n.take(5))).|("") + silenceTokenIcon)
                val shortNameStyled = if (f == CS) csRainbowSpan(f.short) else f.short.styled(f)
                val nameS = div("name")(shortNameStyled + pName./(n => playerTag(n.take(1))).|("") + silenceTokenIcon)
                // Tombstalker (TS): append Death's Head count to faction status panel
                val dhStr = (f == TS).?(" | " + (game.deathsHead.toString + " Death's Head").styled(TS)).|("")
                // Firstborn (FB): Round 8 Bug 75 — append Infernal Pact discount count
                // to faction status panel, mirroring the TS Death's Head display. Shows
                // a grey pipe "|" separator followed by "N IP Disc" in FB color. Only
                // renders when discount > 0 (i.e. during an active IP session).
                val fbIPDiscStr = (f == FB && game.fbInfernalPactDiscount > 0).?(" | " + (game.fbInfernalPactDiscount.toString + " IP Disc").styled(FB)).|("")
                val fbIPDiscSStr = (f == FB && game.fbInfernalPactDiscount > 0).?(" " + (game.fbInfernalPactDiscount.toString + "IP").styled(FB)).|("")
                // Tcho-Tcho (TT): append Growth counter to faction status panel
                val ttGrowthStr  = (f == TT).?(" | " + ("Growth " + game.ubboGrowth.toString).styled(TT)).|("")
                val ttGrowthMStr = (f == TT).?(" | " + ("G" + game.ubboGrowth.toString).styled(TT)).|("")
                val ttGrowthSStr = (f == TT).?(" " + ("G" + game.ubboGrowth.toString).styled(TT)).|("")
                // Defilers Court (DC): append Sin counter to faction status panel — DH pattern.
                // HB Fix 97.D (2026-06-07): per user "use the compact version for
                // small form factors" — added dcSinMStr medium variant ("| NS") to
                // match the TT growth M-variant pattern. Medium-size HUD now uses
                // the compact "NS" instead of the full "| N Sin" word.
                // HB Fix 99 (2026-06-08): user reported (verbatim, swearing
                // preserved) "HB DC you overwrote this task TWICE. SIN IS BEINT
                // CAPPED AT 0. IT SHOUKD NEVER BE FUCKING CAPPED AT 0. The
                // ritual marker STARTS THE GAME AT 5. And goes to 10- that's
                // game end. It is NEVER FUCKING ZERO. FIX IT." — Fix 96 + Fix
                // 98 both updated the underlying clamp formula but neither
                // surfaced the cap NUMBER in the HUD, so the user was reading
                // the bare "0 Sin" counter as "cap = 0". The actual clamp at
                // game start is 10 (= 2 × 5, where 5 = ritualTrack(0) = the
                // displayed Ritual Marker). Display now reads "N / cap Sin"
                // so the cap is visible at all times. Apologies for the
                // third-strike delay on a one-line display fix.
                val dcSinStr  = (f == DC).?(" | " + (game.dcSin.toString + " / " + game.dcSinCap.toString + " Sin").styled(DC)).|("")
                val dcSinMStr = (f == DC).?(" | " + (game.dcSin.toString + "/" + game.dcSinCap.toString + "S").styled(DC)).|("")
                val dcSinSStr = (f == DC).?(" " + (game.dcSin.toString + "/" + game.dcSinCap.toString + "S").styled(DC)).|("")
                // Sphinx Worshippers (SW): append Hunger Track counter to faction status panel — DH/DC pattern.
                val swHungerStr  = (f == SW).?(" | " + (game.swHunger.toString + " Hunger").styled(SW)).|("")
                val swHungerMStr = (f == SW).?(" | " + (game.swHunger.toString + "H").styled(SW)).|("")
                val swHungerSStr = (f == SW).?(" " + (game.swHunger.toString + "H").styled(SW)).|("")
                // SL Ancient Sorcery Sin counter: once SL permanently copies a DC Sin
                // power (Depravity = accrue, Tenebrosum = spend) via Ancient Sorcery it
                // maintains its OWN Sin pool (game.slSin, accrued in the Doom Phase at
                // Game.scala Depravity accrual). SL slSin has NO cap (unlike dcSinCap),
                // so display the bare count. Appears immediately when the power is
                // copied so the player has a visible tracker, mirroring DC's counter.
                val slHasSinPower = f == SL && (game.slPermanentBorrowed.contains(Depravity) || game.slPermanentBorrowed.contains(Tenebrosum))
                val slSinStr  = slHasSinPower.?(" | " + (game.slSin.toString + " Sin").styled(DC)).|("")
                val slSinMStr = slHasSinPower.?(" | " + (game.slSin.toString + "S").styled(DC)).|("")
                val slSinSStr = slHasSinPower.?(" " + (game.slSin.toString + "S").styled(DC)).|("")
                // Faceless Blight (FBE): Faction-Card dice-pool strip + Byagoona awaken-selector
                // (Tasks 3.11.1 / 3.11.6 / 3.11.9; §4.0.4 / §4.0.7). The dice pool is FBE's
                // pseudo-currency — render a clickable strip of face icons (Kill crimson / Pain
                // orange / Miss dim grey) under the Power/Doom line, mirroring the DC Sin counter.
                // The strip opens the dice-pool detail overlay onExternalClick("FBE","FactionCard").
                // While Byagoona is OFF the map AND FBE controls >= 1 Monster, his GOO slot shows a
                // clickable "?" (live cost preview) that opens the awaken-selector overlay; once he
                // is on the map the "?" is replaced by his live combat readout [K+P] in crimson.
                // The strip appears as soon as any dice source is acquired (shows "0"); hidden
                // entirely before then (FCG #9).
                val fbeDiceStr = if (f == FBE) {
                    val dice = game.fbeCardDice
                    val srcAcquired = dice.any || f.can(ChangelingAdherents) || f.all(Byagoona).%(_.region.onMap).any
                    if (!srcAcquired) ""
                    else {
                        val faces = dice.sortBy(x => x)./{ pip =>
                            if (pip >= 6) "K".styled("str")
                            else if (pip >= 4) "P".styled("pain")
                            else "-".styled("halfhigh")   // Miss = dim grey per §4.0.7 / §4 KEY
                        }.mkString("")
                        val facesShown = if (dice.any) faces else "0".styled(FBE)
                        " | " + s"""<span onclick='event.stopPropagation(); onExternalClick("FBE","FactionCard")' onpointerover='event.stopPropagation(); onExternalOver("FBE","FactionCard")' onpointerout='event.stopPropagation(); onExternalOut("FBE","FactionCard")' style='cursor:pointer'>""" +
                            "Card ".styled(FBE) + facesShown + "</span>"
                    }
                } else ""
                // Byagoona awaken-selector "?" / live combat readout (§4.0.4).
                val fbeByagoonaStr = if (f == FBE) {
                    val byagoonaUp = f.all(Byagoona).%(_.region.onMap).any
                    if (byagoonaUp) {
                        val combat = game.fbeCardDice.count(_ >= 4)
                        " | " + ("[" + combat + "]").styled("str")
                    } else {
                        val monsterCount = f.units.%(u => u.region.onMap && u.uclass.utype == Monster).num
                        if (monsterCount >= 1)
                            // §4.0.4: "?" in FBE green with a small white sub-label
                            // showing the live Power-cost preview (max(0, 10 − ΣCost)).
                            " | " + s"""<span onclick='event.stopPropagation(); onExternalClick("FBE","ByagoonaAwaken")' onpointerover='event.stopPropagation(); onExternalOver("FBE","ByagoonaAwaken")' onpointerout='event.stopPropagation(); onExternalOut("FBE","ByagoonaAwaken")' style='cursor:pointer'>""" +
                                Byagoona.name.styled(FBE) + " " + "?".styled(FBE) + " " +
                                "Power needed: max(0, 10 − ΣCost)".styled("power") + "</span>"
                        else ""
                    }
                } else ""
                // The Invasion (TI): Baphomet's Fury is a transferable two-sided card —
                // show which player currently holds it on their status panel (§1.8).
                val tiFuryHolder = game.factions.has(TI) && game.tiFuryOwnerF == f
                val tiFuryActiveTag = game.tiFuryActive.?(" (Active)").|(" (Inactive)")
                val furyStr  = tiFuryHolder.?(" | " + "Baphomet's Fury".styled(TI) + tiFuryActiveTag).|("")
                val furyMStr = tiFuryHolder.?(" | " + "Fury".styled(TI) + tiFuryActiveTag).|("")
                val furySStr = tiFuryHolder.?(" " + "Fury".styled(TI) + tiFuryActiveTag).|("")
                val power  = div()(f.hibernating.?(("" + f.power + " Power").styled("hibernate")).|((f.power > 0).?(f.power.power).|("0 Power")) + dhStr + fbIPDiscStr + ttGrowthStr + dcSinStr + slSinStr + swHungerStr + fbeDiceStr + fbeByagoonaStr + furyStr)
                val powerM = div()(f.hibernating.?(("" + f.power + " Power").styled("hibernate")).|((f.power > 0).?(f.power.power).|("0 Power")) + dhStr + fbIPDiscStr + ttGrowthMStr + dcSinMStr + slSinMStr + swHungerMStr + fbeDiceStr + fbeByagoonaStr + furyMStr)
                val powerS = div()(f.hibernating.?(("" + f.power + "P").styled("hibernate")).|((f.power > 0).?(("" + f.power + "P").styled("power")).|("0P")) + (f == TS).?(" " + (game.deathsHead.toString + " DH").styled(TS)).|("") + fbIPDiscSStr + ttGrowthSStr + dcSinSStr + slSinSStr + (f == SW).?(" " + (game.swHunger.toString + "H").styled(SW)).|("") + fbeDiceStr + fbeByagoonaStr + furySStr)
                // Firstborn (FB): read Infernal Pact discount and stored Augury kills for the faction panel display
                val fbIPDiscount = if (f == FB) game.fbInfernalPactDiscount else 0
                val fbAugury = if (f == FB) game.fbAuguryKills else 0
                // Tombstalker (TS) Cursed Tomes: display face-down tome count badge and clickable overlay for each faction
                val faceDownTomes = game.cursedTomesOwned.get(f).|(Nil).count { case (_, fd) => fd }
                val totalTomes = game.cursedTomesOwned.get(f).|(Nil).num
                val fStyle = f.style
                val tomeImgSrc = Overlays.imageSource("ts-cursed-tome")
                // [2026-05-23] Per user: face-down tome count is centered ON the
                // tome image (was: count text to the LEFT of the image, with a
                // small total-count badge in the top-right corner). Both old
                // numbers are replaced by a single centered face-down count.
                val tomeBadge = s"""<span style="position:absolute;top:50%;left:50%;transform:translate(-50%,-50%);font-size:90%;font-weight:bold;line-height:1;text-shadow:0 0 3px black,0 0 3px black,0 0 3px black;" class="ts">$faceDownTomes</span>"""
                val tomeImgSpan = s"""<span style="position:relative;display:inline-block;vertical-align:middle;"><img src="$tomeImgSrc" style="height:1.4em;display:block;"/>$tomeBadge</span>"""
                val tomeStr = (totalTomes > 0).?(" " + "- ".styled(TS) + s"""<span onclick='event.stopPropagation(); onExternalClick("cursed-tomes", "$fStyle")' onpointerover='event.stopPropagation(); onExternalOver("cursed-tomes", "$fStyle")' onpointerout='event.stopPropagation(); onExternalOut("cursed-tomes", "$fStyle")' style='cursor:pointer'>""" + tomeImgSpan + "</span>").|("")
                val tomeSStr = (totalTomes > 0).?(" " + "-".styled(TS) + faceDownTomes.toString.styled(TS) + "T".styled(TS)).|("")
                // Tombstalker (TS): show next available tome from the stack (tsTomesOnCard = # already given away)
                val tsNextTome = game.tsTomesOnCard + 1
                val tsStack = (f == TS && game.tsTomesOnCard < 11).?(
                    s"""<span onclick='event.stopPropagation(); onExternalClick("cursed-tomes", "$fStyle")' onpointerover='event.stopPropagation(); onExternalOver("cursed-tomes", "$fStyle")' onpointerout='event.stopPropagation(); onExternalOut("cursed-tomes", "$fStyle")' style='cursor:pointer; float:right; margin-left:0.5em;'>${tomeNumToRoman(tsNextTome).styled(TS)}<img src='${Overlays.imageSource("ts-cursed-tome")}' style='height:1.2em; vertical-align:middle;'/></span>"""
                ).|("")

                // Library at Celaeno: show held Library Tomes on faction card
                // Face-up: use specific tome image. Face-down (flipped after use): use generic back.
                val tomeBackSrc = if (board.isLibraryMap) Overlays.imageSource("library-tome-card") else ""
                def tomeAssetId(t : LibraryTome) = t match {
                    case TomeBarrier => "tome-barrier"
                    case TomeGuardian => "tome-guardian"
                    case TomeLarvae => "tome-larvae"
                    case TomeYr => "tome-yr"
                }
                val libraryTomeStr = if (board.isLibraryMap) {
                    val heldTomes = $(TomeBarrier, TomeGuardian, TomeLarvae, TomeYr).%(t =>
                        game.tomeHolders.getOrElse(t, None).has(f))
                    heldTomes./{ t =>
                        val overdue = game.tomeOverdue.getOrElse(t, false)
                        val faceUp = game.tomeFaceUp.getOrElse(t, true)
                        val tn = t.name.replace("\\", "\\\\").replace("'", "&#39")
                        val overdueMarker = overdue.??("<span style='position:absolute;top:50%;left:50%;transform:translate(-50%,-50%);font-weight:bold;font-size:1em;color:red;text-shadow:0 0 2px black;'>O</span>")
                        // Barrier never flips, always face-up. Others: face-up image when up, generic back when down.
                        val imgSrc = if (faceUp || t == TomeBarrier) Overlays.imageSource(tomeAssetId(t)) else tomeBackSrc
                        s""" <span onclick='event.stopPropagation(); onExternalClick("${tn}", ${faceUp})' onpointerover='event.stopPropagation(); onExternalOver("${tn}", ${faceUp})' onpointerout='event.stopPropagation(); onExternalOut("${tn}", ${faceUp})' style='cursor:pointer;position:relative;display:inline-block;vertical-align:middle;'><img src='${imgSrc}' style='height:1.4em;display:block;'/>${overdueMarker}</span>"""
                    }.mkString("")
                } else ""

                val doom = div()(tsStack + ("" + f.doom + " Doom").styled("doom") + f.es.any.?(" + " + (f.es.num == 1).?("ES").|("" + f.es.num + " ES").styled("es")).|("") + libraryTomeStr + tomeStr)
                val doomL = div()(tsStack + ("" + f.doom + " Doom").styled("doom") + f.es.any.?(" + " + (f.es.num == 1).?("Elder Sign").|("" + f.es.num + " Elder Signs").styled("es")).|("") + libraryTomeStr + tomeStr)
                val doomS = div()(tsStack + ("" + f.doom + "D").styled("doom") + f.es.any.?("+" + ("" + f.es.num + "ES").styled("es")).|("") + libraryTomeStr + tomeStr)

                val sb = f.spellbooks./{ sb =>
                    // Firstborn (FB): append augury skull image and stored kill count next to the Augury spellbook entry
                    // Bug fix Round 4: drop the `fbAugury > 0` guard so the skull (and "0") shows
                    // as soon as FB acquires the Augury spellbook, not only after the first kill is stored.
                    // Counter displays should appear at the moment the source ability is acquired.
                    // Firstborn (FB): augury skull and kill count shown to the LEFT of the spellbook text
                    val auguryPrefix =
                        if (f == FB && sb == Augury)
                            "<img src='" + getAsset("fb-augury-skull").src + "' style='height: 1em; vertical-align: middle;'/> " + fbAugury.toString.styled(FB) + " "
                        else ""
                    // Moonbeast: check if this spellbook is blocked by a Moonbeast
                    val moonbeastOnThis = displayGame.moonbeastOnSpellbook.values.find(t => t._1 == f && t._2 == sb)
                    val moonbeastImg = moonbeastOnThis./(t => {
                        val mbOwner = displayGame.moonbeastOnSpellbook.find(_._2 == t)./(e => displayGame.unit(e._1).faction).|(f)
                        // Use faction-tinted image (same tint as map units)
                        val tint = DrawItem(null, mbOwner, MoonbeastUnit, Alive, $, 0, 0).neutralTint
                        val tintedSrc = getTintedAsset("n-moonbeast", tint).toDataURL("image/png")
                        s"<img src='${tintedSrc}' style='height:1.4em;vertical-align:middle;opacity:0.9;margin-right:0.3em;' />"
                    }).|("")
                    // Fix HB-89 (2026-06-07): Defilers Court reserved-Acolyte
                    // marker on EARNED spellbook slots. After DC earns a library
                    // SB, the matching reserved Acolyte is still pending until
                    // placed via the conditional-unlimited Place action. Show
                    // the icon on the earned SB slot so visually one icon (and
                    // only one) disappears at placement time — the icon for the
                    // SB whose Acolyte was just placed. Keyed by SB membership
                    // in dcReservedSpellbookAcolytes (not by slot index), so
                    // placing one Acolyte never visually removes another slot's
                    // icon by accident.
                    val dcReservedEarnedImg = if (f == DC && displayGame.dcReservedSpellbookAcolytes.has(sb)) {
                        val tint = DrawItem(null, DC, Acolyte, Alive, $, 0, 0).tint
                        val tintedSrc = getTintedAsset("dc-acolyte", tint).toDataURL("image/png")
                        s"<img src='${tintedSrc}' style='height:1.4em;vertical-align:middle;opacity:0.95;margin-right:0.3em;' />"
                    } else ""
                    // HB Fix 95 (2026-06-07): Defilers Court Dark Bargain card
                    // visually flips face-down after use (per rules: "when Dark
                    // Bargain is used, FLIP IT FACE DOWN. And it stays face down
                    // until gather power, when it is flipped face up"). The
                    // dcDarkBargainFacedown flag is set in the Dark Bargain
                    // handler and cleared on PowerGatherAction (see FactionDC
                    // line ~892).
                    // HB Fix 100.B (2026-06-08): per user — face-down spellbooks
                    // should render exactly like any other "flip face down" SB:
                    // KEEP the original SB name text and just apply the standard
                    // .styled("used") strike-through. No "?" substitution, no
                    // "(face down)" suffix on the faction-card text. The Fix 95
                    // label substitution above was wrong and is reverted here.
                    val isDCDarkBargainFacedown =
                        f == DC && sb == DarkBargain && displayGame.dcDarkBargainFacedown
                    val full = auguryPrefix + moonbeastImg + dcReservedEarnedImg + sb.elem
                    val s = sb.name.replace("\\", "\\\\").replace("'", "&#39") // "
                    // Pass option state for conditional overlay text
                    val sbExtra = (f, sb) match {
                        case (SL, EnergyNexus) if game.options.has(SleeperEnergyNexusPreBattle) => ", true"
                        case (OW, DreadCurse) if game.options.has(OpenerYogCurseDie) => ", true"
                        case _ => ""
                    }
                    val d = s"""<div class='spellbook'
                        onclick='event.stopPropagation(); onExternalClick("${f.short}", "${s}"${sbExtra})'
                        onpointerover='event.stopPropagation(); onExternalOver("${f.short}", "${s}")'
                        onpointerout='event.stopPropagation(); onExternalOut("${f.short}", "${s}")'
                        >${full}</div>"""
                    if (isDCDarkBargainFacedown) d.styled("used")
                    else f.can(sb).?(d).|(d.styled("used"))
                }.mkString("") +
                { val effectiveLib = f.library.map { sb => (f, sb) match {
                    case (DS, Traitors) if game.options.has(DSAlternateSpellbooks) => Omnipotence
                    case (DS, FiendishGrowth) if game.options.has(DSAlternateSpellbooks) => FiendishSpawn
                    case (DS, UndirectedEnergy) if game.options.has(DSAlternateSpellbooks) => DirectedEnergy
                    case (SL, EnergyNexus) if game.options.has(SleeperEnergyNexusPreBattle) => EnergyNexusPB
                    case (BB, Catabolism)   if game.options.has(BBAlternateSpellbooks) => Syzygy
                    case (BB, Ailurophobia) if game.options.has(BBAlternateSpellbooks) => Carnivore
                    case (AN, UnholyGround)    if game.options.has(ANAlternateSpellbooks) => HolyGround
                    case (AN, Consecration)    if game.options.has(ANAlternateSpellbooks) => Sanguinessence
                    case (AN, WorshipServices) if game.options.has(ANAlternateSpellbooks) => Crusade
                    case _ => sb
                }}
                (1.to(f.library.num - f.spellbooks.%(effectiveLib.has).num - f.unfulfilled.num)./(x => "?".styled(f)))./(div("spellbook", f.style + "-background")).mkString("") } +
                f.unfulfilled./{ r =>
                    // Check if any Moonbeast is on an SBR that maps to this requirement's spellbook
                    val reqSpellbooks = f.library.%(sb => !f.spellbooks.has(sb))
                    val moonbeastOnReq = reqSpellbooks.exists(sb => displayGame.moonbeastOnSpellbook.values.exists(t => t._1 == f && t._2 == sb))
                    val mbImg = if (moonbeastOnReq) {
                        // Find the moonbeast owner for tinting
                        val mbEntry = displayGame.moonbeastOnSpellbook.find { case (_, (target, sb)) => target == f && reqSpellbooks.contains(sb) }
                        val mbOwner = mbEntry./(e => displayGame.unit(e._1).faction).|(f)
                        val tint = DrawItem(null, mbOwner, MoonbeastUnit, Alive, $, 0, 0).neutralTint
                        val tintedSrc = getTintedAsset("n-moonbeast", tint).toDataURL("image/png")
                        s"<img src='${tintedSrc}' style='height:1.4em;vertical-align:middle;opacity:0.9;margin-right:0.3em;' />"
                    } else ""
                    // Asteroid Cat: check if a cat is on this requirement
                    val asteroidCatOnReq = displayGame.asteroidCatOnSpellbook.values.exists(t => t._1 == f && t._2 == r)
                    val acImg = if (asteroidCatOnReq) {
                        // Find the cat owner for tinting
                        val acEntry = displayGame.asteroidCatOnSpellbook.find { case (_, (target, req)) => target == f && req == r }
                        val acOwner = acEntry./(e => displayGame.unit(e._1).faction).|(f)
                        val tint = DrawItem(null, acOwner, AsteroidCat, Alive, $, 0, 0).neutralTint
                        val tintedSrc = getTintedAsset("n-asteroid-cat", tint).toDataURL("image/png")
                        s"<img src='${tintedSrc}' style='height:1.4em;vertical-align:middle;opacity:0.9;margin-right:0.3em;' />"
                    } else ""
                    // Fix HB-77 (2026-06-06): Defilers Court reserved-Acolyte
                    // marker. Each SBR slot holding a reserved Acolyte gets a
                    // small DC-tinted acolyte icon next to it (per user spec —
                    // follow Moonbeast SBR visual formatting). The reserved
                    // list is maintained on the live game; requirements map
                    // 1-to-1 with library entries by index.
                    val dcReservedImg = if (f == DC) {
                        val tint = DrawItem(null, DC, Acolyte, Alive, $, 0, 0).tint
                        val tintedSrc = getTintedAsset("dc-acolyte", tint).toDataURL("image/png")
                        s"<img src='${tintedSrc}' style='height:1.4em;vertical-align:middle;opacity:0.95;margin-right:0.3em;' />"
                    } else ""
                    // Sleeper easier SBR: show alternate requirement text on faction card
                    val displayText = if (f == SL && game.options.has(SleeperEasierSBR)) r match {
                        case Pay3SomeoneGains3 => "Pay your last power"
                        case Pay3EverybodyGains1 => "Pay your last 2 power"
                        case Pay3EverybodyLoses1 => "Pay your last 3 power"
                        case _ => r.text
                    }
                    // OW variant (OpenerCheapMutants, MNU+): UnitsAtEnemyGates SBR threshold
                    // raises from 2 to 3. Defer to Requirement.displayText which subclasses
                    // override (see FactionOW.scala UnitsAtEnemyGates.displayText). Send the
                    // dynamic text through the overlay click handler too so the popup matches.
                    else if (f == OW) r.displayText(game)
                    else r.text
                    val s = displayText.replace("\\", "\\\\").replace("'", "&#39;") // "
                    val d = s"""<div class='spellbook'
                        onclick='event.stopPropagation(); onExternalClick("${f.short}", "${s}")'
                        onpointerover='event.stopPropagation(); onExternalOver("${f.short}", "${s}")'
                        onpointerout='event.stopPropagation(); onExternalOut("${f.short}", "${s}")'
                        >${mbImg}${acImg}${dcReservedImg}${PanelText.requirement(r, displayText)}</div>"""
                    d
                }.mkString("")

                // Xyrious Storm: designer v18 SBR multi-requirement note. The two
                // starred SBR boxes (Sea Gates / Land Gates) can also be met by
                // Controlling 3 Gates in Areas with Faction Glyphs. The popups repeat
                // this line, but the card carries the reminder next to the asterisks.
                val sbrFootnote =
                    if (f == XSS)
                        "<div class='panel-note' style='font-size:80%;line-height:1.15;padding:0 0.3vh;margin-top:0.2vh;'>*These Spellbooks may also be fulfilled by Controlling 3 Gates in Areas with Faction Glyphs</div>"
                    else ""

                val iconSpacing = 30
                val baseRightOffset = 3

                val lcis = f.loyaltyCards.reverse.indexed./ { (lc, i) =>
                    val spellbook = lc match {
                        case ByatisCard => |(f.upgrades.has(GodOfForgetfulness))
                        case AbhothCard => |(f.upgrades.has(TheBrood))
                        case DaolothCard => |(f.upgrades.has(Interdimensional))
                        case NyogthaCard => |(f.upgrades.has(NightmareWeb))
                        case TulzschaCard => |(f.upgrades.has(CeremonyOfAnnihilation))
                        case YgolonacCard => |(f.upgrades.has(TheRevelations))
                        case YigCard => |(f.upgrades.has(MessengerOfYig))
                        case MotherHydraCard => |(f.upgrades.has(TheZygote))
                        case FatherDagonCard => |(f.upgrades.has(TheInnsmouthLook))
                        case CthughaCard => |(f.upgrades.has(Firestorm))
                        case GhatanotoaIGOOCard => |(f.upgrades.has(ExecrationOfMu))
                        case BloatedWomanCard => |(f.upgrades.has(DisasterLooms))
                        case AtlachNachaCard => |(f.upgrades.has(CosmicWeb))
                        case AzathothIGOOCard => |(f.upgrades.has(NuclearChaos))
                        case BokrugCard => |(f.upgrades.has(DoomThatCameToSarnath))
                        case GlaakiIGOOCard => |(f.upgrades.has(GlaakiGreenDecay))
                        case HagargRyonisCard => |(f.upgrades.has(Laziness))
                        case _ => None
                    }

                    // Round 8 Bug 40: check if the IGOO spellbook is facedown via Infernal Pact.
                    // Facedown spellbooks are in f.oncePerGame. Only relevant for FB.
                    val isFacedown = spellbook.has(true) && (lc match {
                        case ByatisCard => f.oncePerGame.has(GodOfForgetfulness)
                        case AbhothCard => f.oncePerGame.has(TheBrood)
                        case DaolothCard => f.oncePerGame.has(Interdimensional)
                        case NyogthaCard => f.oncePerGame.has(NightmareWeb)
                        case TulzschaCard => f.oncePerGame.has(CeremonyOfAnnihilation)
                        case YgolonacCard => f.oncePerGame.has(TheRevelations)
                        case YigCard => f.oncePerGame.has(MessengerOfYig)
                        case MotherHydraCard => f.oncePerGame.has(TheZygote)
                        case FatherDagonCard => f.oncePerGame.has(TheInnsmouthLook)
                        case CthughaCard => f.oncePerGame.has(Firestorm)
                        case GhatanotoaIGOOCard => f.oncePerGame.has(ExecrationOfMu)
                        case BloatedWomanCard => f.oncePerGame.has(DisasterLooms)
                        case AtlachNachaCard => f.oncePerGame.has(CosmicWeb)
                        case AzathothIGOOCard => f.oncePerGame.has(NuclearChaos)
                        case BokrugCard => f.oncePerGame.has(DoomThatCameToSarnath)
                        case GlaakiIGOOCard => f.oncePerGame.has(GlaakiGreenDecay)
                        case HagargRyonisCard => f.oncePerGame.has(Laziness)
                        case _ => false
                    })

                    // Extra overlay params for specific iGOOs
                    val extraParams = if (lc == AzathothIGOOCard) ", " + game.azathothGlyphPosition
                        else if (lc == BloatedWomanCard) {
                            val held = factions./~(ff => ff.at(VelvetFanHold(f)))
                            val captured = held./(u => u.uclass.name + " (" + u.faction.short + ")")
                            // Packed sprite list for the overlay: "assetId|display|tint:screen:overlay",
                            // ;-separated. assetId + tint come from the unit's own map DrawItem so the
                            // overlay replays the exact map tint with no per-build faction table.
                            def safeS(s : String) = s.replace("\"", "").replace("'", "").replace(";", "").replace("|", "")
                            val sprites = held./(u => {
                                val di = DrawItem(null, u.faction, u.uclass, Alive, $, 0, 0)
                                val p = di.proto
                                if (p == null) "" else {
                                    val t = di.tint
                                    val tintStr = t.tint.|("") + ":" + t.screen.|("") + ":" + t.overlay.|("")
                                    safeS(p.key) + "|" + safeS(u.uclass.name) + " (" + safeS(u.faction.short) + ")|" + tintStr
                                }
                            }).filter(_.nonEmpty).mkString(";")
                            ", " + captured.num + ", \"" + captured.mkString(", ").replace("\"", "") + "\", \"" + sprites + "\""
                        }
                        else ""
                    val sb = spellbook @@ {
                        case Some(true) => ", true" + (if (isFacedown) ", true" else ", false") + extraParams
                        case Some(false) => ", false, false" + extraParams
                        case None => ""
                    }

                    val d = DrawItem(null, f, lc.icon, Alive, $, 0, 0)
                    val unitName = lc.name.replace("\\", "\\\\").replace("\"", "&quot;").replace("'", "&#39;")
                    val factionShort = f.short.replace("\"", "&quot;")

                    val right = baseRightOffset + i * iconSpacing

                    val img = s"""<img class='loyalty-card-icon'
                        src='${Overlays.imageSource("info:" + "n-" + lc.name.toLowerCase.replace("'", "").replace(" ", "-"))}'
                        style='right:${right/12.0}vh; right:${right/12.0}dvh;'
                        onclick='event.stopPropagation(); onExternalClick("${unitName}"${sb})'
                        onpointerover='event.stopPropagation(); onExternalOver("${unitName}"${sb})'
                        onpointerout='event.stopPropagation(); onExternalOut("${unitName}"${sb})' />"""

                    // Azathoth iGOO: overlay glyph position number on the silhouette icon
                    if (lc == AzathothIGOOCard && game.azathothGlyphPosition > 0)
                        img + s"""<span style='position:absolute;bottom:0.25vh;bottom:0.25dvh;right:${right/12.0}vh;right:${right/12.0}dvh;height:5vh;height:5dvh;width:5vh;width:5dvh;display:flex;align-items:center;justify-content:center;transform:scale(0.8);transform-origin:bottom right;font:bold 3.6vh "Bohemian Typewriter",monospace;color:#ff3333;text-shadow:-1px -1px 0 #000,1px -1px 0 #000,-1px 1px 0 #000,1px 1px 0 #000;pointer-events:none;'>${game.azathothGlyphPosition}</span>"""
                    // Atlach-Nacha iGOO: overlay web token count on the silhouette icon
                    else if (lc == AtlachNachaCard && game.webTokens.num > 0)
                        img + s"""<span style='position:absolute;bottom:0.25vh;bottom:0.25dvh;right:${right/12.0}vh;right:${right/12.0}dvh;height:5vh;height:5dvh;width:5vh;width:5dvh;display:flex;align-items:center;justify-content:center;transform:scale(0.8);transform-origin:bottom right;font:bold 3.6vh "Bohemian Typewriter",monospace;color:#ff3333;text-shadow:-1px -1px 0 #000,1px -1px 0 #000,-1px 1px 0 #000,1px 1px 0 #000;pointer-events:none;'>${game.webTokens.num}</span>"""
                    // Bloated Woman iGOO: overlay count of units held on the Velvet Fan
                    else if (lc == BloatedWomanCard && factions./~(ff => ff.at(VelvetFanHold(f))).num > 0)
                        img + s"""<span style='position:absolute;bottom:0.25vh;bottom:0.25dvh;right:${right/12.0}vh;right:${right/12.0}dvh;height:5vh;height:5dvh;width:5vh;width:5dvh;display:flex;align-items:center;justify-content:center;transform:scale(0.8);transform-origin:bottom right;font:bold 3.6vh "Bohemian Typewriter",monospace;color:#ff3333;text-shadow:-1px -1px 0 #000,1px -1px 0 #000,-1px 1px 0 #000,1px 1px 0 #000;pointer-events:none;'>${factions./~(ff => ff.at(VelvetFanHold(f))).num}</span>"""
                    // Wilbur Whateley: overlay stored-Gate count (Yr and Nhnngr) on the silhouette icon
                    else if (lc == WilburWhateleyCard && game.wilburStoredGates > 0)
                        img + s"""<span style='position:absolute;bottom:0.25vh;bottom:0.25dvh;right:${right/12.0}vh;right:${right/12.0}dvh;height:5vh;height:5dvh;width:5vh;width:5dvh;display:flex;align-items:center;justify-content:center;transform:scale(0.8);transform-origin:bottom right;font:bold 3.6vh "Bohemian Typewriter",monospace;color:#ff3333;text-shadow:-1px -1px 0 #000,1px -1px 0 #000,-1px 1px 0 #000,1px 1px 0 #000;pointer-events:none;'>${game.wilburStoredGates}</span>"""
                    // Junior Whateley: overlay growth-token count on the silhouette icon
                    else if (lc == JuniorWhateleyCard && game.juniorTokens > 0)
                        img + s"""<span style='position:absolute;bottom:0.25vh;bottom:0.25dvh;right:${right/12.0}vh;right:${right/12.0}dvh;height:5vh;height:5dvh;width:5vh;width:5dvh;display:flex;align-items:center;justify-content:center;transform:scale(0.8);transform-origin:bottom right;font:bold 3.6vh "Bohemian Typewriter",monospace;color:#ff3333;text-shadow:-1px -1px 0 #000,1px -1px 0 #000,-1px 1px 0 #000,1px 1px 0 #000;pointer-events:none;'>${game.juniorTokens}</span>"""
                    else
                        img
                }.mkString("")

                val h = 450
                val scale = b.node.clientHeight / h.toDouble
                val w = (b.node.clientWidth / scale).round.toInt

                val s =
                if (w > 580)
                    name + power + doomL
                else
                if (w > 420)
                    name + powerM + doom
                else
                if (w > 300)
                    nameS + powerS + doomS
                else
                    r(nameS) + r(powerS) + r(doomS)

                val fClickArgs = f match {
                    case OW => s""""${f.short}", ${game.options.has(OpenerCheapMutants)}, ${game.options.has(OpenerYogCurseDie)}"""
                    case SL => s""""${f.short}", ${game.options.has(SleeperEasierSBR)}, ${game.options.has(SleeperEnergyNexusPreBattle)}"""
                    case DS => s""""${f.short}", ${game.options.has(DSAlternateSpellbooks)}"""
                    case BB => s""""${f.short}", ${game.options.has(BBAlternateSpellbooks)}"""
                    case AN => s""""${f.short}", ${game.options.has(ANAlternateSpellbooks)}"""
                    case _ => s""""${f.short}""""
                }
                // §3.11.1: BB Moon HUD trigger lives in the top-right MAP HUD now (sibling of the
                // RoA button in the localTitle block), not in the faction status panel. Faction-panel
                // moon button/tile retired so the Moon disc + cat list only opens via the map HUD.

                b.node.innerHTML = s"""<div class='full-height'
                    onclick='event.stopPropagation(); onExternalClick($fClickArgs)'
                    onpointerover='event.stopPropagation(); onExternalOver("${f.short}")'
                    onpointerout='event.stopPropagation(); onExternalOut("${f.short}")'
                    style='position:relative; z-index:2;'
                    >${div("top")(s) + sb + sbrFootnote + lcis}</div>"""

                // Requirements too long for their line show the short text (see PanelText.scala)
                PanelText.fit(b.node.asInstanceOf[dom.html.Element])

                val bitmap = b.get(w, h)

                bitmap.canvas.style.pointerEvents = "none"
                bitmap.canvas.style.position = "absolute"
                bitmap.canvas.style.top = "0"
                bitmap.canvas.style.left = "0"
                // Faction-card unit sprites share this single canvas with the glyph,
                // Cursed Slumber gate/cultist, Ancient Sorcery serpent men, etc. It sits
                // BEHIND the text div (z-index 2) so faction power / acronym / dice-count
                // text is never covered — matches cwo.im (HRF) and the other builds.
                bitmap.canvas.style.zIndex = "1"
                bitmap.canvas.style.width = "" + b.node.clientWidth + "px"
                bitmap.canvas.style.height = "" + b.node.clientHeight + "px"

                val g = bitmap.context
                g.setTransform(1, 0, 0, 1, 0, 0)
                g.clearRect(0, 0, bitmap.width, bitmap.height)

                def dd(d : DrawRect) = {
                    if (d.outline || outlinedAssets.contains(d.key))
                        drawOutline(g, d.key, d.x, d.y, d.width, d.height, 1, false)

                    if (d.splitTint.any) {
                        // Split color: left half = tint, right half = splitTint
                        val leftImg = d.tint./(t => getTintedAsset(d.key, t)).|(getAsset(d.key))
                        val rightImg = getTintedAsset(d.key, d.splitTint.get)
                        val halfW = d.width / 2
                        g.save()
                        g.beginPath()
                        g.rect(d.x, d.y, halfW, d.height)
                        g.clip()
                        g.drawImage(leftImg, d.x, d.y, d.width, d.height)
                        g.restore()
                        g.save()
                        g.beginPath()
                        g.rect(d.x + halfW, d.y, d.width - halfW, d.height)
                        g.clip()
                        g.drawImage(rightImg, d.x, d.y, d.width, d.height)
                        g.restore()
                    } else {
                        val img = d.tint./(t => getTintedAsset(d.key, t)).|(getAsset(d.key))
                        g.drawImage(img, d.x, d.y, d.width, d.height)
                    }
                }

                dd(DrawItem(null, f, FactionGlyph, Alive, $, 55, 55).rect.copy(tint = |(Processing(None, game.factions.starting.has(f).?("#444444"), None))))

                if (f == SL && game.gates.has(SL.slumber)) {
                    dd(DrawItem(null, f, Gate, Alive, $, w - 46, 56).rect)
                    val cultistOrHP = f.at(SL.slumber, Cultist) ++ f.at(SL.slumber, HighPriest)
                    if (cultistOrHP.any) {
                        val unit = cultistOrHP.head
                        dd(DrawItem(null, unit.faction, unit.uclass, Alive, $, w - 46, 56).rect)
                    }
                }

                // §3.11.1: BB Moon disc + stacked Earth Cats now render in the top-right MAP HUD
                // (see localTitle block in startGame), not in this faction status panel.

                var smx = 0
                f.abilities.headOption.foreach { ab =>
                    game.setup.but(f).foreach { e =>
                        if (e.borrowed.has(ab)) {
                            dd(DrawItem(null, e, SerpentMan, Alive, $, w - 46 + smx, 86).rect)
                            smx -= 20
                        }
                    }
                }

                // DC (Defiler's Court): SL copies DC's uniques permanently via Ancient
                // Sorcery, sending a Serpentman to DC's card for each (they never return).
                // Show a SINGLE SL Serpentman with a count badge ("2" when both copied)
                // rather than stacking two sprites.
                if (f == DC) {
                    val dcSerpents = SL.at(DC.reserve, SerpentMan).num
                    if (dcSerpents > 0) {
                        dd(DrawItem(null, SL, SerpentMan, Alive, $, w - 46, 86).rect)
                        if (dcSerpents > 1) {
                            g.font = "bold 22px \"Bohemian Typewriter\", monospace"
                            g.textAlign = "center"
                            g.textBaseline = "middle"
                            g.lineWidth = 4.0
                            g.strokeStyle = "rgba(0,0,0,0.85)"
                            g.strokeText(dcSerpents.toString, w - 46, 70)
                            g.fillStyle = "white"
                            g.fillText(dcSerpents.toString, w - 46, 70)
                        }
                    }
                }

                if (f == DS && DS.unfulfilled.has(AwakenAvatarThesis).not) {
                    val track = game.azathothTrack.toString
                    g.font = "bold 31px \"Bohemian Typewriter\", monospace"
                    g.textAlign = "center"
                    g.textBaseline = "middle"
                    g.lineWidth = 5.0
                    g.strokeStyle = "rgba(0,0,0,0.85)"
                    g.strokeText(track, 55, 28)
                    g.fillStyle = "white"
                    g.fillText(track, 55, 28)
                }


                val deep = (f == GC && f.at(GC.deep).any).?? {
                    var draws = $(DrawItem(null, f, Cthulhu, Alive, $, 64, h - 12 - 6))

                    val sortedDeep = displayGame.factionlike./~(_.at(GC.deep)).filterNot(_.uclass == Cthulhu).sortBy(_.uclass @@ {
                        case Cthulhu =>      0
                        case Abhoth =>       1
                        case Daoloth =>      2
                        case Nyogtha =>      3
                        case Tulzscha =>     4
                        case Starspawn =>    4
                        case Ygolonac =>     5
                        case Shoggoth =>     6
                        case DeepOne =>      7
                        case Acolyte =>      8
                        case HighPriest =>   9
                        case Ghast =>       10
                        case Gug =>         11
                        case Shantak =>     12
                        case StarVampire => 13
                        case Voonith =>     14
                        case DimensionalShamblerUnit => 15
                        case Gnorri =>      16
                        case ServitorUnit => 17
                        case Filth =>       18
                        case AtlachNacha => 19
                        case Bokrug =>      20
                        case GlaakiIGOO =>  21
                        case _ =>           22
                    })

                    while (draws.num - 1 < sortedDeep.num) {
                        val last = draws.last
                        val next = sortedDeep(draws.num - 1).uclass
                        draws :+= ((last.unit, next) match {
                            case (Cthulhu, Abhoth) => DrawItem(null, f, Abhoth, Alive, $, 90 + last.x, 6 + last.y)

                            case (Cthulhu, Daoloth) => DrawItem(null, f, Daoloth, Alive, $, 92 + last.x, 6 + last.y)
                            case (Abhoth, Daoloth) => DrawItem(null, f, Daoloth, Alive, $, 88 + last.x, last.y)

                            case (Cthulhu, Nyogtha) => DrawItem(null, f, Nyogtha, Alive, $, 86 + last.x, 6 + last.y)
                            case (Abhoth, Nyogtha) => DrawItem(null, f, Nyogtha, Alive, $, 81 + last.x, last.y)
                            case (Daoloth, Nyogtha) => DrawItem(null, f, Nyogtha, Alive, $, 86 + last.x, last.y)
                            case (Nyogtha, Nyogtha) => DrawItem(null, f, Nyogtha, Alive, $, 80 + last.x, last.y)
                            case (Tulzscha, Nyogtha) => DrawItem(null, f, Nyogtha, Alive, $, 47 + last.x, last.y)
                            case (Cthulhu, Tulzscha) => DrawItem(null, f, Tulzscha, Alive, $, 63 + last.x, 6 + last.y)
                            case (Abhoth, Tulzscha) => DrawItem(null, f, Tulzscha, Alive, $, 58 + last.x, last.y)
                            case (Daoloth, Tulzscha) => DrawItem(null, f, Tulzscha, Alive, $, 63 + last.x, last.y)
                            case (Nyogtha, Tulzscha) => DrawItem(null, f, Tulzscha, Alive, $, 57 + last.x, last.y)
                            case (Starspawn, Tulzscha) => DrawItem(null, f, Tulzscha, Alive, $, 62 + last.x, last.y)
                            case (Tulzscha, Tulzscha) => DrawItem(null, f, Tulzscha, Alive, $, 32 + last.x, last.y)
                            case (Tulzscha, Starspawn) => DrawItem(null, f, Starspawn, Alive, $, 52 + last.x, last.y)
                            case (Tulzscha, Shoggoth) => DrawItem(null, f, Shoggoth, Alive, $, 48 + last.x, last.y)
                            case (Tulzscha, DeepOne) => DrawItem(null, f, DeepOne, Alive, $, 35 + last.x, last.y)
                            case (Tulzscha, Acolyte) => DrawItem(null, f, Acolyte, Alive, $, 37 + last.x, last.y)
                            case (Tulzscha, HighPriest) => DrawItem(null, f, HighPriest, Alive, $, 52 + last.x, last.y)
                            case (Tulzscha, Ghast) => DrawItem(null, f, Ghast, Alive, $, 34 + last.x, last.y)
                            case (Tulzscha, Gug) => DrawItem(null, f, Gug, Alive, $, 53 + last.x, last.y)
                            case (Tulzscha, Shantak) => DrawItem(null, f, Shantak, Alive, $, 56 + last.x, last.y)
                            case (Tulzscha, StarVampire) => DrawItem(null, f, StarVampire, Alive, $, 52 + last.x, last.y)
                            case (Tulzscha, Voonith) => DrawItem(null, f, Voonith, Alive, $, 33 + last.x, last.y)
                            case (Tulzscha, DimensionalShamblerUnit) => DrawItem(null, f, DimensionalShamblerUnit, Alive, $, 52 + last.x, last.y)
                            case (Tulzscha, Ygolonac) => DrawItem(null, f, Ygolonac, Alive, $, 55 + last.x, last.y)
                            case (Tulzscha, Gnorri) => DrawItem(null, f, Gnorri, Alive, $, 43 + last.x, last.y)
                            case (Tulzscha, Filth) => DrawItem(null, f, Filth, Alive, $, 37 + last.x, last.y - 15)

                            case (Cthulhu, Starspawn) => DrawItem(null, f, Starspawn, Alive, $, 75 + last.x, 6 + last.y)
                            case (Abhoth, Starspawn) => DrawItem(null, f, Starspawn, Alive, $, 70 + last.x, last.y)
                            case (Daoloth, Starspawn) => DrawItem(null, f, Starspawn, Alive, $, 82 + last.x, last.y)
                            case (Nyogtha, Starspawn) => DrawItem(null, f, Starspawn, Alive, $, 77 + last.x, last.y)
                            case (Starspawn, Starspawn) => DrawItem(null, f, Starspawn, Alive, $, 70 + last.x, last.y)
                            case (Starspawn, Ygolonac) => DrawItem(null, f, Ygolonac, Alive, $, 62 + last.x, last.y)

                            case (Cthulhu, Ygolonac) => DrawItem(null, f, Ygolonac, Alive, $, 75 + last.x, 6 + last.y)
                            case (Abhoth, Ygolonac) => DrawItem(null, f, Ygolonac, Alive, $, 63 + last.x, last.y)
                            case (Daoloth, Ygolonac) => DrawItem(null, f, Ygolonac, Alive, $, 75 + last.x, last.y)
                            case (Nyogtha, Ygolonac) => DrawItem(null, f, Ygolonac, Alive, $, 67 + last.x, last.y)
                            case (Ygolonac, Ygolonac) => DrawItem(null, f, Ygolonac, Alive, $, 65 + last.x, last.y)
                            case (Ygolonac, Shoggoth) => DrawItem(null, f, Shoggoth, Alive, $, 63 + last.x, last.y)
                            case (Ygolonac, DeepOne) => DrawItem(null, f, DeepOne, Alive, $, 52 + last.x, last.y)
                            case (Ygolonac, Acolyte) => DrawItem(null, f, Acolyte, Alive, $, 50 + last.x, last.y)
                            case (Ygolonac, HighPriest) => DrawItem(null, f, HighPriest, Alive, $, 62 + last.x, last.y)
                            case (Ygolonac, Ghast) => DrawItem(null, f, Ghast, Alive, $, 52 + last.x, last.y)
                            case (Ygolonac, Gug) => DrawItem(null, f, Gug, Alive, $, 66 + last.x, last.y)
                            case (Ygolonac, Shantak) => DrawItem(null, f, Shantak, Alive, $, 62 + last.x, last.y)
                            case (Ygolonac, StarVampire) => DrawItem(null, f, StarVampire, Alive, $, 62 + last.x, last.y)
                            case (Ygolonac, Voonith) => DrawItem(null, f, Voonith, Alive, $, 43 + last.x, last.y)
                            case (Ygolonac, DimensionalShamblerUnit) => DrawItem(null, f, DimensionalShamblerUnit, Alive, $, 62 + last.x, last.y)
                            case (Ygolonac, Gnorri) => DrawItem(null, f, Gnorri, Alive, $, 55 + last.x, last.y)
                            case (Ygolonac, Filth) => DrawItem(null, f, Filth, Alive, $, 42 + last.x, last.y - 15)

                            case (Cthulhu, Shoggoth) => DrawItem(null, f, Shoggoth, Alive, $, 76 + last.x, 6 + last.y)
                            case (Abhoth, Shoggoth) => DrawItem(null, f, Shoggoth, Alive, $, 65 + last.x, last.y)
                            case (Daoloth, Shoggoth) => DrawItem(null, f, Shoggoth, Alive, $, 79 + last.x, last.y)
                            case (Nyogtha, Shoggoth) => DrawItem(null, f, Shoggoth, Alive, $, 73 + last.x, last.y)
                            case (Starspawn, Shoggoth) => DrawItem(null, f, Shoggoth, Alive, $, 66 + last.x, last.y)
                            case (Shoggoth, Shoggoth) => DrawItem(null, f, Shoggoth, Alive, $, 62 + last.x, last.y)

                            case (Cthulhu, DeepOne) => DrawItem(null, f, DeepOne, Alive, $, 64 + last.x, 6 + last.y)
                            case (Abhoth, DeepOne) => DrawItem(null, f, DeepOne, Alive, $, 60 + last.x, last.y)
                            case (Daoloth, DeepOne) => DrawItem(null, f, DeepOne, Alive, $, 74 + last.x, last.y)
                            case (Nyogtha, DeepOne) => DrawItem(null, f, DeepOne, Alive, $, 62 + last.x, last.y)
                            case (Starspawn, DeepOne) => DrawItem(null, f, DeepOne, Alive, $, 51 + last.x, last.y)
                            case (Shoggoth, DeepOne) => DrawItem(null, f, DeepOne, Alive, $, 48 + last.x, last.y)
                            case (DeepOne, DeepOne) => DrawItem(null, f, DeepOne, Alive, $, 35 + last.x, last.y)

                            case (Cthulhu, Acolyte) => DrawItem(null, f, Acolyte, Alive, $, 57 + last.x, 6 + last.y)
                            case (Abhoth, Acolyte) => DrawItem(null, f, Acolyte, Alive, $, 54 + last.x, last.y)
                            case (Daoloth, Acolyte) => DrawItem(null, f, Acolyte, Alive, $, 68 + last.x, last.y)
                            case (Nyogtha, Acolyte) => DrawItem(null, f, Acolyte, Alive, $, 60 + last.x, last.y)
                            case (Starspawn, Acolyte) => DrawItem(null, f, Acolyte, Alive, $, 52 + last.x, last.y)
                            case (Shoggoth, Acolyte) => DrawItem(null, f, Acolyte, Alive, $, 48 + last.x, last.y)
                            case (DeepOne, Acolyte) => DrawItem(null, f, Acolyte, Alive, $, 36 + last.x, last.y)
                            case (Acolyte, Acolyte) => DrawItem(null, f, Acolyte, Alive, $, 35 + last.x, last.y)

                            case (Cthulhu, HighPriest) => DrawItem(null, f, HighPriest, Alive, $, 75 + last.x, 6 + last.y)
                            case (Abhoth, HighPriest) => DrawItem(null, f, HighPriest, Alive, $, 68 + last.x, last.y)
                            case (Daoloth, HighPriest) => DrawItem(null, f, HighPriest, Alive, $, 82 + last.x, last.y)
                            case (Nyogtha, HighPriest) => DrawItem(null, f, HighPriest, Alive, $, 77 + last.x, last.y)
                            case (Starspawn, HighPriest) => DrawItem(null, f, HighPriest, Alive, $, 70 + last.x, last.y)
                            case (Shoggoth, HighPriest) => DrawItem(null, f, HighPriest, Alive, $, 66 + last.x, last.y)
                            case (DeepOne, HighPriest) => DrawItem(null, f, HighPriest, Alive, $, 54 + last.x, last.y)
                            case (Acolyte, HighPriest) => DrawItem(null, f, HighPriest, Alive, $, 53 + last.x, last.y)

                            case (Cthulhu, Ghast) => DrawItem(null, f, Ghast, Alive, $, 62 + last.x, 6 + last.y)
                            case (Abhoth, Ghast) => DrawItem(null, f, Ghast, Alive, $, 53 + last.x, last.y)
                            case (Daoloth, Ghast) => DrawItem(null, f, Ghast, Alive, $, 67 + last.x, last.y)
                            case (Nyogtha, Ghast) => DrawItem(null, f, Ghast, Alive, $, 61 + last.x, last.y)
                            case (Starspawn, Ghast) => DrawItem(null, f, Ghast, Alive, $, 54 + last.x, last.y)
                            case (Shoggoth, Ghast) => DrawItem(null, f, Ghast, Alive, $, 52 + last.x, last.y)
                            case (DeepOne, Ghast) if last.health == Alive => DrawItem(null, f, Ghast, Alive, $, 39 + last.x, last.y)
                            case (DeepOne, Ghast) if last.health == Pained => DrawItem(null, f, Ghast, Alive, $, 39 + last.x, last.y + 31)
                            case (Acolyte, Ghast) => DrawItem(null, f, Ghast, Alive, $, 37 + last.x, last.y)
                            case (HighPriest, Ghast) => DrawItem(null, f, Ghast, Alive, $, 52 + last.x, last.y)
                            case (Ghast, Ghast) => DrawItem(null, f, Ghast, Alive, $, 35 + last.x, last.y)

                            case (Cthulhu, Gug) => DrawItem(null, f, Gug, Alive, $, 78 + last.x, 6 + last.y)
                            case (Abhoth, Gug) => DrawItem(null, f, Gug, Alive, $, 70 + last.x, last.y)
                            case (Daoloth, Gug) => DrawItem(null, f, Gug, Alive, $, 87 + last.x, last.y)
                            case (Nyogtha, Gug) => DrawItem(null, f, Gug, Alive, $, 77 + last.x, last.y)
                            case (Starspawn, Gug) => DrawItem(null, f, Gug, Alive, $, 70 + last.x, last.y)
                            case (Shoggoth, Gug) => DrawItem(null, f, Gug, Alive, $, 66 + last.x, last.y)
                            case (DeepOne, Gug) if last.health == Alive => DrawItem(null, f, Gug, Alive, $, 56 + last.x, last.y)
                            case (DeepOne, Gug) if last.health == Pained => DrawItem(null, f, Gug, Alive, $, 56 + last.x, last.y + 31)
                            case (Acolyte, Gug) => DrawItem(null, f, Gug, Alive, $, 54 + last.x, last.y)
                            case (HighPriest, Gug) => DrawItem(null, f, Gug, Alive, $, 68 + last.x, last.y)
                            case (Ghast, Gug) => DrawItem(null, f, Gug, Alive, $, 55 + last.x, last.y)
                            case (Gug, Gug) => DrawItem(null, f, Gug, Alive, $, 72 + last.x, last.y)

                            case (Cthulhu, Shantak) => DrawItem(null, f, Shantak, Alive, $, 83 + last.x, 6 + last.y)
                            case (Abhoth, Shantak) => DrawItem(null, f, Shantak, Alive, $, 64 + last.x, last.y)
                            case (Daoloth, Shantak) => DrawItem(null, f, Shantak, Alive, $, 90 + last.x, last.y)
                            case (Nyogtha, Shantak) => DrawItem(null, f, Shantak, Alive, $, 70 + last.x, last.y)
                            case (Starspawn, Shantak) => DrawItem(null, f, Shantak, Alive, $, 66 + last.x, last.y)
                            case (Shoggoth, Shantak) => DrawItem(null, f, Shantak, Alive, $, 66 + last.x, last.y)
                            case (DeepOne, Shantak) if last.health == Alive => DrawItem(null, f, Shantak, Alive, $, 49 + last.x, last.y)
                            case (DeepOne, Shantak) if last.health == Pained => DrawItem(null, f, Shantak, Alive, $, 49 + last.x, last.y + 31)
                            case (Acolyte, Shantak) => DrawItem(null, f, Shantak, Alive, $, 50 + last.x, last.y)
                            case (HighPriest, Shantak) => DrawItem(null, f, Shantak, Alive, $, 61 + last.x, last.y)
                            case (Ghast, Shantak) => DrawItem(null, f, Shantak, Alive, $, 48 + last.x, last.y)
                            case (Gug, Shantak) => DrawItem(null, f, Shantak, Alive, $, 63 + last.x, last.y)
                            case (Shantak, Shantak) => DrawItem(null, f, Shantak, Alive, $, 74 + last.x, last.y)

                            case (Cthulhu, StarVampire) => DrawItem(null, f, StarVampire, Alive, $, 79 + last.x, 6 + last.y)
                            case (Abhoth, StarVampire) => DrawItem(null, f, StarVampire, Alive, $, 63 + last.x, last.y)
                            case (Daoloth, StarVampire) => DrawItem(null, f, StarVampire, Alive, $, 77 + last.x, last.y)
                            case (Nyogtha, StarVampire) => DrawItem(null, f, StarVampire, Alive, $, 69 + last.x, last.y)
                            case (Starspawn, StarVampire) => DrawItem(null, f, StarVampire, Alive, $, 61 + last.x, last.y)
                            case (Shoggoth, StarVampire) => DrawItem(null, f, StarVampire, Alive, $, 60 + last.x, last.y)
                            case (DeepOne, StarVampire) if last.health == Alive => DrawItem(null, f, StarVampire, Alive, $, 50 + last.x, last.y)
                            case (DeepOne, StarVampire) if last.health == Pained => DrawItem(null, f, StarVampire, Alive, $, 50 + last.x, last.y + 31)
                            case (Acolyte, StarVampire) => DrawItem(null, f, StarVampire, Alive, $, 52 + last.x, last.y)
                            case (HighPriest, StarVampire) => DrawItem(null, f, StarVampire, Alive, $, 59 + last.x, last.y)
                            case (Ghast, StarVampire) => DrawItem(null, f, StarVampire, Alive, $, 53 + last.x, last.y)
                            case (Gug, StarVampire) => DrawItem(null, f, StarVampire, Alive, $, 64 + last.x, last.y)
                            case (Shantak, StarVampire) => DrawItem(null, f, StarVampire, Alive, $, 70 + last.x, last.y)
                            case (StarVampire, StarVampire) => DrawItem(null, f, StarVampire, Alive, $, 65 + last.x, last.y)

                            case (Cthulhu, Voonith) => DrawItem(null, f, Voonith, Alive, $, 50 + last.x, 6 + last.y)
                            case (Abhoth, Voonith) => DrawItem(null, f, Voonith, Alive, $, 40 + last.x, last.y)
                            case (Daoloth, Voonith) => DrawItem(null, f, Voonith, Alive, $, 49 + last.x, last.y)
                            case (Nyogtha, Voonith) => DrawItem(null, f, Voonith, Alive, $, 44 + last.x, last.y)
                            case (Starspawn, Voonith) => DrawItem(null, f, Voonith, Alive, $, 39 + last.x, last.y)
                            case (Shoggoth, Voonith) => DrawItem(null, f, Voonith, Alive, $, 38 + last.x, last.y)
                            case (DeepOne, Voonith) if last.health == Alive => DrawItem(null, f, Voonith, Alive, $, 32 + last.x, last.y)
                            case (DeepOne, Voonith) if last.health == Pained => DrawItem(null, f, Voonith, Alive, $, 32 + last.x, last.y + 31)
                            case (Acolyte, Voonith) => DrawItem(null, f, Voonith, Alive, $, 33 + last.x, last.y)
                            case (HighPriest, Voonith) => DrawItem(null, f, Voonith, Alive, $, 38 + last.x, last.y)
                            case (Ghast, Voonith) => DrawItem(null, f, Voonith, Alive, $, 34 + last.x, last.y)
                            case (Gug, Voonith) => DrawItem(null, f, Voonith, Alive, $, 41 + last.x, last.y)
                            case (Shantak, Voonith) => DrawItem(null, f, Voonith, Alive, $, 45 + last.x, last.y)
                            case (StarVampire, Voonith) => DrawItem(null, f, Voonith, Alive, $, 42 + last.x, last.y)
                            case (Voonith, Voonith) => DrawItem(null, f, Voonith, Alive, $, 42 + last.x, last.y)
                            case (Voonith, Gnorri) => DrawItem(null, f, Gnorri, Alive, $, 46 + last.x, last.y)

case (Cthulhu, DimensionalShamblerUnit) => DrawItem(null, f, DimensionalShamblerUnit, Alive, $, 79 + last.x, 6 + last.y)
case (Abhoth, DimensionalShamblerUnit) => DrawItem(null, f, DimensionalShamblerUnit, Alive, $, 63 + last.x, last.y)
case (Daoloth, DimensionalShamblerUnit) => DrawItem(null, f, DimensionalShamblerUnit, Alive, $, 77 + last.x, last.y)
case (Nyogtha, DimensionalShamblerUnit) => DrawItem(null, f, DimensionalShamblerUnit, Alive, $, 69 + last.x, last.y)
case (Starspawn, DimensionalShamblerUnit) => DrawItem(null, f, DimensionalShamblerUnit, Alive, $, 61 + last.x, last.y)
case (Shoggoth, DimensionalShamblerUnit) => DrawItem(null, f, DimensionalShamblerUnit, Alive, $, 60 + last.x, last.y)
case (DeepOne, DimensionalShamblerUnit) if last.health == Alive => DrawItem(null, f, DimensionalShamblerUnit, Alive, $, 50 + last.x, last.y)
case (DeepOne, DimensionalShamblerUnit) if last.health == Pained => DrawItem(null, f, DimensionalShamblerUnit, Alive, $, 50 + last.x, last.y + 31)
case (Acolyte, DimensionalShamblerUnit) => DrawItem(null, f, DimensionalShamblerUnit, Alive, $, 52 + last.x, last.y)
case (HighPriest, DimensionalShamblerUnit) => DrawItem(null, f, DimensionalShamblerUnit, Alive, $, 59 + last.x, last.y)
case (Ghast, DimensionalShamblerUnit) => DrawItem(null, f, DimensionalShamblerUnit, Alive, $, 53 + last.x, last.y)
case (Gug, DimensionalShamblerUnit) => DrawItem(null, f, DimensionalShamblerUnit, Alive, $, 64 + last.x, last.y)
case (Shantak, DimensionalShamblerUnit) => DrawItem(null, f, DimensionalShamblerUnit, Alive, $, 70 + last.x, last.y)
case (StarVampire, DimensionalShamblerUnit) => DrawItem(null, f, DimensionalShamblerUnit, Alive, $, 65 + last.x, last.y)
case (Voonith, DimensionalShamblerUnit) => DrawItem(null, f, DimensionalShamblerUnit, Alive, $, 42 + last.x, last.y)
case (DimensionalShamblerUnit, DimensionalShamblerUnit) => DrawItem(null, f, DimensionalShamblerUnit, Alive, $, 65 + last.x, last.y)
                            case (Cthulhu, Gnorri) => DrawItem(null, f, Gnorri, Alive, $, 64 + last.x, 6 + last.y)
                            case (Abhoth, Gnorri) => DrawItem(null, f, Gnorri, Alive, $, 52 + last.x, last.y)
                            case (Daoloth, Gnorri) => DrawItem(null, f, Gnorri, Alive, $, 63 + last.x, last.y)
                            case (Nyogtha, Gnorri) => DrawItem(null, f, Gnorri, Alive, $, 56 + last.x, last.y)
                            case (Starspawn, Gnorri) => DrawItem(null, f, Gnorri, Alive, $, 50 + last.x, last.y)
                            case (Shoggoth, Gnorri) => DrawItem(null, f, Gnorri, Alive, $, 48 + last.x, last.y)
                            case (DeepOne, Gnorri) if last.health == Alive => DrawItem(null, f, Gnorri, Alive, $, 41 + last.x, last.y)
                            case (DeepOne, Gnorri) if last.health == Pained => DrawItem(null, f, Gnorri, Alive, $, 41 + last.x, last.y + 31)
                            case (Acolyte, Gnorri) => DrawItem(null, f, Gnorri, Alive, $, 42 + last.x, last.y)
                            case (HighPriest, Gnorri) => DrawItem(null, f, Gnorri, Alive, $, 48 + last.x, last.y)
                            case (Ghast, Gnorri) => DrawItem(null, f, Gnorri, Alive, $, 43 + last.x, last.y)
                            case (Gug, Gnorri) => DrawItem(null, f, Gnorri, Alive, $, 52 + last.x, last.y)
                            case (Shantak, Gnorri) => DrawItem(null, f, Gnorri, Alive, $, 57 + last.x, last.y)
                            case (StarVampire, Gnorri) => DrawItem(null, f, Gnorri, Alive, $, 53 + last.x, last.y)
                            case (DimensionalShamblerUnit, Gnorri) => DrawItem(null, f, Gnorri, Alive, $, 53 + last.x, last.y)
                            case (Gnorri, Gnorri) => DrawItem(null, f, Gnorri, Alive, $, 58 + last.x, last.y)
                            case (Gnorri, Filth) => DrawItem(null, f, Filth, Alive, $, 37 + last.x, last.y - 15)
                            case (Cthulhu, Filth) => DrawItem(null, f, Filth, Alive, $, 62 + last.x, last.y - 10)
                            case (Abhoth, Filth) => DrawItem(null, f, Filth, Alive, $, 50 + last.x, last.y - 15)
                            case (Daoloth, Filth) => DrawItem(null, f, Filth, Alive, $, 70 + last.x, last.y - 15)
                            case (Nyogtha, Filth) => DrawItem(null, f, Filth, Alive, $, 65 + last.x, last.y - 15)
                            case (Starspawn, Filth) => DrawItem(null, f, Filth, Alive, $, 53 + last.x, last.y - 15)
                            case (Shoggoth, Filth) => DrawItem(null, f, Filth, Alive, $, 52 + last.x, last.y - 15)
                            case (DeepOne, Filth) if last.health == Alive => DrawItem(null, f, Filth, Alive, $, 42 + last.x, last.y - 15)
                            case (DeepOne, Filth) if last.health == Pained => DrawItem(null, f, Filth, Alive, $, 42 + last.x, last.y + 16)
                            case (Acolyte, Filth) => DrawItem(null, f, Filth, Alive, $, 38 + last.x, last.y - 15)
                            case (HighPriest, Filth) => DrawItem(null, f, Filth, Alive, $, 53 + last.x, last.y - 15)
                            case (Ghast, Filth) => DrawItem(null, f, Filth, Alive, $, 40 + last.x, last.y - 15)
                            case (Gug, Filth) => DrawItem(null, f, Filth, Alive, $, 57 + last.x, last.y - 15)
                            case (Shantak, Filth) => DrawItem(null, f, Filth, Alive, $, 53 + last.x, last.y - 15)
                            case (StarVampire, Filth) => DrawItem(null, f, Filth, Alive, $, 53 + last.x, last.y - 15)
                            case (Voonith, Filth) => DrawItem(null, f, Filth, Alive, $, 34 + last.x, last.y - 15)
case (DimensionalShamblerUnit, Filth) => DrawItem(null, f, Filth, Alive, $, 53 + last.x, last.y - 15)
                            case (Filth, Filth) => DrawItem(null, f, Filth, Alive, $, 40 + last.x, last.y)

                            // Generic fallback for neutral monsters/iGOOs/new units in deep
                            case (_, next) => DrawItem(null, f, next, Alive, $, 60 + last.x, last.y)
                        })
                    }

                    draws./(_.rect)
                }

                val shamblers : $[DrawRect] = $

                val captured = {
                    var draws : $[DrawItem] = $

                    // HB Fix 109 (2026-06-10): render OWN captured cultists too.
                    // Per user — "If DC captures its own cultists with satiate,
                    // those need to be shown on the faction card the same as
                    // other factions captured cultists." DC's Satiate self-
                    // captures route a DC Acolyte into DC.prison, but the prior
                    // filter game.setup.but(f) excluded the prison-owner's OWN
                    // units, so self-captures were invisible. Use game.setup
                    // (no .but(f)) so each captured unit renders in its OWNING
                    // faction's color regardless of who holds the prison. Safe
                    // for all factions: only DC self-captures into its own
                    // prison, so non-DC prisons gain no new entries.
                    game.setup./~(_.at(f.prison)).foreach { u =>
                        val (prisonXOffset, prisonYOffset) = u.uclass match {
                            case Filth        => (8, -15)
                            case _            => (0, 0)
                        }

                        val x = draws./(_.rect.width).sum - 0 + prisonXOffset
                        val y = h - 12 + prisonYOffset

                        draws :+= DrawItem(null, u.faction, u.uclass, Alive, $, x, y)
                    }

                    draws./(_.rect)
                }

                val dw = deep.any.?(deep./(r => r.x + r.width).max - deep./(_.x).min).|(0)
                val cw = captured.any.?(captured./(r => r.x + r.width).max - captured./(_.x).min).|(0)
                val sw = 0
                val draws =
                    if (dw + cw + sw > w - 20)
                        (deep ++ shamblers./(r => r.copy(x = r.x + dw)) ++ captured./(r => r.copy(x = r.x + dw + sw)))./(r => r.copy(x = r.x * (w - 20) / (dw + cw + sw)))
                    else
                    if (dw > 0 && sw > 0)
                        deep ++ shamblers./(r => r.copy(x = r.x + dw)) ++ captured./(r => r.copy(x = r.x + w - cw - 20))
                    else
                    if (dw > 0)
                        deep ++ captured./(r => r.copy(x = r.x + w - cw - 20))
                    else if (sw > 0 && cw > 0)
                        shamblers./(r => r.copy(x = r.x + 35)) ++ captured./(r => r.copy(x = r.x + w - cw - 20))
                    else if (sw > 0)
                        shamblers./(r => r.copy(x = r.x + 35))
                    else
                        captured./(r => r.copy(x = r.x + (w - cw) / 2))

                draws.reverse.foreach(dd)

                val iconsWidth = f.loyaltyCards.num * 30 + 60
                f.at(ShamblerHold(f)).reverse.zipWithIndex.foreach { case (u, i) =>
                    val x = w - iconsWidth - 40 - i * 40
                    val y = h - 85 - 12
                        dd(DrawItem(null, f, DimensionalShamblerUnit, Alive, $, x + 35, y + 75).rect)
                }

                // Bokrug: once killed, he sits in his controller's own off-map hold (f.pool),
                // not the shared pool, and his loyalty card stays on that faction's card.
                // Draw his actual unit figure on the card (in addition to the silhouette
                // loyalty-card icon above) the same way DimensionalShamblerUnit-held figures
                // are shown, positioned just left of any Shambler-held figures.
                if (f.loyaltyCards.has(BokrugCard) && f.pool(Bokrug).any) {
                    val bx = w - iconsWidth - 40 - f.at(ShamblerHold(f)).num * 40 - 70
                    val by = h - 125 - 12
                    dd(DrawItem(null, f, Bokrug, Alive, $, bx + 55, by + 115).rect)
                }

                // Bloated Woman Velvet Fan: units held on the Velvet Fan are NOT drawn on the
                // faction card. They are shown on the Bloated Woman overlay (loyalty-card popup)
                // instead, with a red count badge on her silhouette icon. See the BloatedWomanCard
                // branches in the loyalty-card-icon block above and the overlay dispatch.
            }

            // BB Fix 31 (v2.4.8): the small clickable Moon HUD button kept "going
            // missing" between sessions because it was only appended once at game
            // start. Any DOM clear of map-small (canvas resize, view toggle, etc.)
            // could orphan it with no recovery path. Wrap the whole HUD localTitle
            // render in a function and call it from both the once-at-start setup
            // AND the per-tick refresh — if the bb-moon-hud-btn element is gone
            // for any reason, the next refresh tick re-creates it.
            def renderMapHud() {
                val bbMoonHudButton = if (setup.seating.has(BB)) s"""
                    <span id="bb-moon-hud-btn"
                        style="
                            margin-left: auto;
                            pointer-events: auto;
                            cursor: pointer;
                            display: inline-flex;
                            align-items: center;
                            position: relative;
                            vertical-align: middle;
                            flex-shrink: 0;
                        "
                        onclick="event.stopPropagation(); onExternalClick('BB','Moon',0,'')"
                        onpointerover="event.stopPropagation(); onExternalOver('BB','Moon',0,'')"
                        onpointerout="event.stopPropagation(); onExternalOut('BB','Moon',0,'')">
                        <img src="${Overlays.imageSource("bb-moon-tile")}"
                             style="height: max(2.5em, 7vmin); width: auto; display: block;" />
                        <span id="bb-moon-hud-count"
                              style="
                                  position: absolute;
                                  top: 50%;
                                  left: 50%;
                                  transform: translate(-50%, -50%);
                                  color: white;
                                  font-size: max(1.1em, 3vmin);
                                  font-weight: bold;
                                  line-height: 1;
                                  text-shadow: 0 0 3px black, 0 0 3px black, 0 0 3px black;
                                  pointer-events: none;
                              ">0</span>
                    </span>"""
                else ""
                val tbMantleHudButton = if (setup.seating.has(TB)) s"""
                    <span id="tb-mantle-hud-btn"
                        style="
                            pointer-events: auto;
                            cursor: pointer;
                            display: none;
                            align-items: center;
                            position: relative;
                            vertical-align: middle;
                            flex-shrink: 0;
                        "
                        onclick="event.stopPropagation(); onExternalClick('TB','Mantle',0,'')"
                        onpointerover="event.stopPropagation(); onExternalOver('TB','Mantle',0,'')"
                        onpointerout="event.stopPropagation(); onExternalOut('TB','Mantle',0,'')">
                        <img src="${Overlays.imageSource("tb-mantle")}"
                             style="height: max(2.5em, 7vmin); width: auto; display: block;" />
                        <span id="tb-mantle-hud-count"
                              style="
                                  position: absolute;
                                  top: 50%;
                                  left: 50%;
                                  transform: translate(-50%, -50%);
                                  color: white;
                                  font-size: max(1.1em, 3vmin);
                                  font-weight: bold;
                                  line-height: 1;
                                  text-shadow: 0 0 3px black, 0 0 3px black, 0 0 3px black;
                                  pointer-events: none;
                              ">0</span>
                    </span>"""
                else ""
                val localTitle = dom.document.createElement("div")
                localTitle.innerHTML = s"""
                    <div style="
                        position: absolute;
                        left: 0%;
                        top: 0%;
                        width: 100%;
                        height: 100%;
                        z-index: 10;
                        pointer-events: none;
                    ">
                        <div style="
                            color: rgb(255, 255, 255);
                            font-size: 100%;
                            font-weight: bold;
                            filter: drop-shadow(rgb(0, 0, 0) 0px 0px 6px) drop-shadow(rgb(0, 0, 0) 0px 0px 6px) drop-shadow(rgb(0, 0, 0) 0px 0px 6px);
                            text-align: left;
                            display: flex;
                            align-items: center;
                            flex-wrap: nowrap;
                            width: 100%;
                        ">
                            <span id="map-roa-btn"
                                style="
                                    pointer-events: auto;
                                    cursor: pointer;
                                    display: inline-flex;
                                    align-items: center;
                                    position: relative;
                                    vertical-align: middle;
                                    flex-shrink: 0;
                                "
                                onclick="event.stopPropagation(); onExternalClick('RoA')"
                                onpointerover="event.stopPropagation(); onExternalOver('RoA')"
                                onpointerout="event.stopPropagation(); onExternalOut('RoA')">
                                <img src="${Overlays.imageSource("roa-icon")}"
                                     style="height: max(2.5em, 7vmin); width: auto; display: block;" />
                                <span id="roa-cost-num"
                                      style="
                                          position: absolute;
                                          top: 50%;
                                          left: 50%;
                                          transform: translate(-50%, -50%);
                                          color: white;
                                          font-size: max(1.1em, 3vmin);
                                          font-weight: bold;
                                          line-height: 1;
                                          text-shadow: 0 0 3px black, 0 0 3px black, 0 0 3px black;
                                          pointer-events: none;
                                      ">5</span>
                            </span>
                        </div>
                        <div id="bb-moon-hud-row" style="
                            position: absolute;
                            top: max(2.5em, 8vmin);
                            right: 0;
                            display: flex;
                            align-items: center;
                            pointer-events: none;
                            filter: drop-shadow(rgb(0, 0, 0) 0px 0px 6px) drop-shadow(rgb(0, 0, 0) 0px 0px 6px) drop-shadow(rgb(0, 0, 0) 0px 0px 6px);
                        ">
                            ${bbMoonHudButton}
                        </div>
                        <div style="
                            position: absolute;
                            bottom: 0;
                            right: 0;
                            display: flex;
                            align-items: center;
                            pointer-events: none;
                        ">
                            ${tbMantleHudButton}
                        </div>
                    </div>"""
                mapSmall.appendChild(localTitle)
            }

            def updateStatus() {
                0.until(seating.num).foreach { n =>
                    factionStatus(displayGame.setup(n), statusBitmaps(n))(displayGame)
                }

                val prevHistLen = RitualTrackOverlay.ritualHistory.length
                val prevMarker = RitualTrackOverlay.markerIndex
                val prevPureDH = RitualTrackOverlay.tsPureDHMarkerIndices.length // Tombstalker (TS): track pure DH marker changes for overlay refresh
                RitualTrackOverlay.numPlayers = seating.num
                RitualTrackOverlay.markerIndex = displayGame.ritualMarker
                RitualTrackOverlay.trackLength = displayGame.ritualTrack.length
                RitualTrackOverlay.ritualHistory = displayGame.ritualHistory./(_.style)
                RitualTrackOverlay.ritualHistoryCeremony = displayGame.ritualHistoryCeremony
                // Tombstalker (TS): sync pure Death's Head hecatomb ritual markers for RoA track overlay
                RitualTrackOverlay.tsPureDHMarkerIndices = displayGame.pureDHMarkerIndices
                // [2026-04-03] Auto-refresh overlay when ritual data changes
                if (RitualTrackOverlay.ritualHistory.length != prevHistLen ||
                    RitualTrackOverlay.markerIndex != prevMarker ||
                    RitualTrackOverlay.tsPureDHMarkerIndices.length != prevPureDH)
                    Overlays.refreshIfShowing()

                // Tombstalker (TS): populate Cursed Tomes overlay with per-faction tome ownership and stack state
                TSCursedTomesOverlay.factionTomes = displayGame.cursedTomesOwned.map { case (f, tomes) => f.style -> tomes }
                TSCursedTomesOverlay.tomesOnCard = displayGame.tsTomesOnCard

                // Faceless Blight (FBE): populate the Faction-Card dice-pool overlay state
                // (Task 3.11.9 / §4.0.7) from the live game each tick, mirroring the TS
                // Cursed-Tomes dynamic-overlay pattern above. FBE's dice are stored as pip
                // values 1-6 on displayGame.fbeCardDice. The "source acquired" flag drives the
                // show-"0"-rather-than-hide rule (FCG #9): a dice source exists once FBE has
                // played any dice OR acquired Changeling Adherents OR awakened Byagoona.
                FBEFactionCardOverlay.inGame = displayGame.setup.has(FBE)
                if (FBEFactionCardOverlay.inGame) {
                    implicit val fbeG : Game = displayGame
                    FBEFactionCardOverlay.dice = displayGame.fbeCardDice
                    val byagoonaUp = FBE.units.%(u => u.uclass == Byagoona && u.region.onMap).any
                    FBEFactionCardOverlay.sourceAcquired =
                        displayGame.fbeCardDice.any || FBE.can(ChangelingAdherents) || byagoonaUp
                } else {
                    FBEFactionCardOverlay.dice = $
                    FBEFactionCardOverlay.sourceAcquired = false
                }

                // Both ritual circles (the map's and the game title's) share this id, so update every copy.
                val roaNums = dom.document.querySelectorAll("[id=roa-cost-num]")
                0.until(roaNums.length).foreach(i => roaNums(i).asInstanceOf[html.Element].innerHTML = displayGame.ritualCost.toString)

                // §3.11.1: Bubastis Moon HUD — refresh top-right map HUD button each tick so
                // the displayed count and the click-overlay's unit list stay current.
                //
                // The big-Moon overlay renders each unit on the Moon as the SAME map sprite
                // image used elsewhere on the board (per user spec: unit IMAGES, not text).
                // We compute the map sprite asset id here (where DrawRect-equivalent context
                // is available) and pass a packed list to the overlay handler. Each entry is
                // assetId|displayName, separated by `;`.
                if (setup.seating.has(BB)) {
                    implicit val g : Game = displayGame
                    // Map a Moon-resident unit to the same image asset id its map sprite uses.
                    // This mirrors the DrawRect mapping above for the unit classes that can
                    // realistically appear on the Moon (BB's own Cats + Bastet, plus enemy
                    // units pulled there via Catnapping / Yog-Sothoth Catnapping).
                    def moonSpriteAssetId(u : UnitFigure) : String = {
                        val f = u.faction
                        u.uclass match {
                            case EarthCat      => "bb-earth-cat"
                            case CatFromMars   => "bb-cat-from-mars"
                            case CatFromSaturn => "bb-cat-from-saturn"
                            case CatFromUranus => "bb-cat-from-uranus"
                            case Bastet        => "bb-bastet"
                            // Faceless Blight (FBE): Acolyte reuses the DC acolyte placeholder
                            // sprite (no bespoke FBE cultist art). HighPriest stays on gc placeholder.
                            case Acolyte if f == FBE    => "dc-acolyte"
                            case HighPriest if f == FBE => "gc-high-priest"
                            case Acolyte       => f.short.toLowerCase + "-acolyte"
                            case HighPriest    => f.short.toLowerCase + "-high-priest"
                            case Ghoul         => "bg-ghoul"
                            case Fungi         => "bg-fungi"
                            case DarkYoung     => "bg-dark-young"
                            case ShubNiggurath => "bg-shub"
                            case Nightgaunt    => "cc-nightgaunt"
                            case FlyingPolyp   => "cc-flying-polyp"
                            case HuntingHorror => "cc-hunting-horror"
                            case Nyarlathotep  => "cc-nyarly"
                            case DeepOne       => "gc-deep-one"
                            case Shoggoth      => "gc-shoggoth"
                            case Starspawn     => "gc-starspawn"
                            case Cthulhu       => "gc-cthulhu"
                            case Undead        => "ys-undead"
                            case Byakhee       => "ys-byakhee"
                            case KingInYellow  => "ys-king-in-yellow"
                            case Hastur        => "ys-hastur"
                            case Wizard        => "sl-wizard"
                            case SerpentMan    => "sl-serpent-man"
                            case FormlessSpawn => "sl-formless-spawn"
                            case Tsathoggua    => "sl-tsathoggua"
                            case Wendigo       => "ww-wendigo"
                            case GnophKeh      => "ww-gnoph-keh"
                            case RhanTegoth    => "ww-rhan-tegoth"
                            case Ithaqua       => "ww-ithaqua"
                            case Mutant        => "ow-mutant"
                            case Abomination   => "ow-abomination"
                            case SpawnOW       => "ow-spawn-of-yog-sothoth"
                            case YogSothoth    => "ow-yog-sothoth"
                            case UnMan         => "an-un-man"
                            case Reanimated    => "an-reanimated"
                            case Yothan        => "an-yothan"
                            case TombHerd      => "ts-tomb-herd"
                            case DeepTendril   => "ts-tendril"
                            case Glaaki        => "ts-glaaki"
                            case Desiccated    => "fb-desiccated"
                            case RevenantOfKnaa=> "fb-revenant"
                            case Ghatanothoa   => "fb-ghatanothoa"
                            // Faceless Blight (FBE): Fungal Thrall reuses the Dimensional Shambler
                            // placeholder; Byagoona uses its real sculpt art (fbe-byagoona), matching
                            // the Earth map.
                            case FungalThrall  => "n-dimensional-shambler"
                            case Byagoona      => "fbe-byagoona"
                            case BoneSculptor   => "fm-bone-sculptor"
                            case MuscleStitcher => "fm-muscle-stitcher"
                            case BodyArchitect  => "fm-body-architect"
                            case ScreamingWall  => "fm-screaming-wall"
                            case ProtoShoggoth => "tt-proto-shoggoth"
                            case UbboSathla    => "tt-ubbo-sathla"
                            case Ghast              => "n-ghast"
                            case Gug                => "n-gug"
                            case Shantak            => "n-shantak"
                            case StarVampire        => "n-star-vampire"
                            case Voonith            => "n-voonith"
                            case DimensionalShamblerUnit => "n-dimensional-shambler"
                            case Gnorri             => "n-gnorri"
                            case Ygolonac           => "n-ygolonac"
                            case Byatis             => "n-byatis"
                            case Abhoth             => "n-abhoth"
                            case Filth              => "n-filth"
                            case Daoloth            => "n-daoloth"
                            case Nyogtha            => "n-nyogtha"
                            case Tulzscha           => "n-tulzscha"
                            case Dhole              => "n-dhole"
                            case GreatRaceOfYith    => "n-great-race-of-yith"
                            case QuachilUttaus      => "n-quachil-uttaus"
                            case ShadowPharaoh      => "n-the-shadow-pharaoh"
                            case HoundOfTindalos    => "n-hound-of-tindalos"
                            case BrownJenkin        => "n-brown-jenkin"
                            case ElderShoggoth      => "n-elder-shoggoth"
                            case MoonbeastUnit      => "n-moonbeast"
                            case AlbinoPenguins     => "n-giant-blind-albino-penguins"
                            case ElderThing         => "n-elder-thing"
                            case LengSpiderUnit     => "n-leng-spider"
                            case Satyr              => "n-satyr"
                            case InsectsFromShaggai => "n-insects-from-shaggai"
                            case ServitorUnit       => "n-servitor-of-the-outer-gods"
                            case AzathothIGOO       => "n-azathoth"
                            case Cthugha            => "n-cthugha"
                            case MotherHydra        => "n-mother-hydra"
                            case Yig                => "n-yig"
                            case FatherDagon        => "n-father-dagon"
                            case GhatanotoaIGOO     => "n-ghatanothoa"
                            case BloatedWoman       => "n-the-bloated-woman"
                            case AtlachNacha        => "n-atlach-nacha"
                            case Bokrug             => "n-bokrug"
                            case GlaakiIGOO         => "n-glaaki-igoo"
                            case AsteroidCat        => "n-asteroid-cat"
                            case CatFromMercury     => "n-cat-from-mercury"
                            case CatFromVenus       => "n-cat-from-venus"
                            case CatFromNeptune     => "n-cat-from-neptune"
                            case HagargRyonis       => "n-hagarg-ryonis"
                            // Parasitized figure: show its OWN original sprite (Earth Cat, faction Acolyte, ...).
                            case MindParasiteCultist =>
                                val of = displayGame.mindParasiteOriginalFaction.get(u.ref).|(f)
                                val ouc = displayGame.mindParasiteOriginalUClass.get(u.ref).|(Acolyte)
                                moonSpriteAssetId(new UnitFigure(of, ouc, 0, u.region))
                            case other              => f.short.toLowerCase + "-" + other.name.toLowerCase.replace(" ", "-").replace("'", "")
                        }
                    }
                    val moonFigs = displayGame.factions./~(ff => ff.at(BB.moon))
                    val librarianOnMoon = displayGame.librarianRegion.has(BB.moon)
                    val moonCount = moonFigs.num + (if (librarianOnMoon) 1 else 0)
                    def safe(s : String) : String = s.replace("\"", "").replace("'", "").replace(";", "").replace("|", "")
                    def hpTag(u : UnitFigure) : String = u.health match {
                        case Killed                          => "killed"
                        case DoubleHP(Killed, Killed)        => "killed"
                        case DoubleHP(Killed, _)             => "killed"
                        case DoubleHP(_, Killed)             => "killed"
                        case Pained                          => "pained"
                        case DoubleHP(Pained, _)             => "pained"
                        case DoubleHP(_, Pained)             => "pained"
                        case _                               => "alive"
                    }
                    val moonList = (moonFigs./(u => {
                        val asset   = safe(moonSpriteAssetId(u))
                        val display = safe(u.uclass.name) + " (" + safe(u.faction.short) + ")"
                        val hp      = hpTag(u)
                        val onMapH  = {
                            val ph = DrawItem(BB.moon, u.faction, u.uclass, u.health, u.state, 0, 0).proto
                            if (ph != null) ph.height else 70
                        }
                        val fShort  = safe(u.faction.short)
                        asset + "|" + display + "|" + hp + "|" + onMapH + "|" + fShort
                    }) ++ (if (librarianOnMoon) $("librarian-icon|The Librarian|alive|146|LB") else $[String]())).mkString(";")
                    // BB Fix 31 (v2.4.8): if the HUD button is missing for any
                    // reason (orphaned by a map-small clear), recreate it now so
                    // the user always has a clickable Moon entry-point.
                    if (dom.document.getElementById("bb-moon-hud-btn") == null)
                        renderMapHud()
                    dom.document.getElementById("bb-moon-hud-count").?.foreach(_.innerHTML = moonCount.toString)
                    dom.document.getElementById("bb-moon-hud-btn").?.foreach { el =>
                        val s = s"""onExternalClick("BB","Moon",$moonCount,"$moonList")"""
                        el.setAttribute("onclick", "event.stopPropagation(); " + s)
                        el.setAttribute("onpointerover", "event.stopPropagation(); " + s.replace("Click","Over"))
                        el.setAttribute("onpointerout",  "event.stopPropagation(); " + s.replace("Click","Out"))
                    }
                }

                if (setup.seating.has(TB)) {
                    implicit val g : Game = displayGame
                    val mantleInPlay = displayGame.tbMantleInPlay
                    val mantleFigs : $[UnitFigure] = if (mantleInPlay) displayGame.factions./~(ff => ff.at(TB.mantle)) else $
                    val mantleGatePresent = displayGame.gates.has(TB.mantle)
                    val mantleDesecrated = displayGame.desecrated.has(TB.mantle)
                    val mantleCount = mantleFigs.num + (if (mantleGatePresent) 1 else 0) + (if (mantleDesecrated) 1 else 0)
                    def mantleSpriteAssetId(u : UnitFigure) : String = {
                        val f = u.faction
                        u.uclass match {
                            case Cadavolyte        => "tb-cadavolyte"
                            case Tentacle          => "tb-tentacle"
                            case Chthonian         => "tb-chthonian"
                            case ShuddeMellHead    => "tb-shudde-mell-head"
                            case ShuddeMellSegment => "tb-shudde-mell-segment"
                            case Nyarlathotep      => "cc-nyarly"
                            case Cthulhu           => "gc-cthulhu"
                            case ShubNiggurath     => "bg-shub"
                            case Hastur            => "ys-hastur"
                            case KingInYellow      => "ys-king-in-yellow"
                            case Tsathoggua        => "sl-tsathoggua"
                            case Ithaqua           => "ww-ithaqua"
                            case RhanTegoth        => "ww-rhan-tegoth"
                            case YogSothoth        => "ow-yog-sothoth"
                            case Bastet            => "bb-bastet"
                            case Glaaki            => "ts-glaaki"
                            case Ghatanothoa       => "fb-ghatanothoa"
                            case UbboSathla        => "tt-ubbo-sathla"
                            case other             => f.short.toLowerCase + "-" + other.name.toLowerCase.replace(" ", "-").replace("'", "")
                        }
                    }
                    def safe(s : String) : String = s.replace("\"", "").replace("'", "").replace(";", "").replace("|", "")
                    // 2026-11-09 fix (game "Sacrifice against Space"): this checked
                    // uclass == Cadavolyte, assuming only TB's own Cadavolyte could ever
                    // control the Mantle Gate. Any faction's controlling unit (e.g. CC's
                    // Acolyte) can hold the Mantle Gate, and the engine already tracks
                    // that accurately via UnitFigure.onGate -- use that instead of
                    // hardcoding TB's own unit class.
                    val mantleGateControlled = mantleGatePresent && mantleFigs.exists(_.onGate)
                    val gateEntry = if (mantleGatePresent) $(if (mantleGateControlled) "gate|Gate (controlled)|76" else "gate|Gate (abandoned)|76") else $[String]()
                    val unitEntries = mantleFigs./(u => {
                        val asset   = safe(mantleSpriteAssetId(u))
                        val display = safe(u.uclass.name) + " (" + safe(u.faction.short) + ")"
                        val onMapH  = {
                            val ph = DrawItem(TB.mantle, u.faction, u.uclass, u.health, u.state, 0, 0).proto
                            if (ph != null) ph.height else 60
                        }
                        asset + "|" + display + "|" + onMapH
                    })
                    val desecrationEntry = if (mantleDesecrated) $("ys-desecration|Desecration Token|41") else $[String]()
                    val mantleList = (gateEntry ++ desecrationEntry ++ unitEntries).mkString(";")
                    if (dom.document.getElementById("tb-mantle-hud-btn") == null)
                        renderMapHud()
                    dom.document.getElementById("tb-mantle-hud-btn").?.foreach { el =>
                        el.asInstanceOf[html.Element].style.display = if (mantleInPlay) "inline-flex" else "none"
                    }
                    dom.document.getElementById("tb-mantle-hud-count").?.foreach(_.innerHTML = mantleCount.toString)
                    dom.document.getElementById("tb-mantle-hud-btn").?.foreach { el =>
                        val mantleAdjStr = safe(displayGame.tbMantleAreas./(_.name).mkString(", "))
                        val s = s"""onExternalClick("TB","Mantle",$mantleCount,"$mantleList","$mantleAdjStr")"""
                        el.setAttribute("onclick", "event.stopPropagation(); " + s)
                        el.setAttribute("onpointerover", "event.stopPropagation(); " + s.replace("Click","Over"))
                        el.setAttribute("onpointerout",  "event.stopPropagation(); " + s.replace("Click","Out"))
                    }
                }

                mapWest.innerHTML = (board.west :+ GC.deep)./(r => processStatus(displayGame.regionStatus(r), "p8")).mkString("")
                mapEast.innerHTML = board.east./(r => processStatus(displayGame.regionStatus(r), "p8")).mkString("")

                drawMap(displayGame)
            }

            dom.window.onresize = e => { invalidateMapSize(); updateStatus() }

            if (hash == "") {
                // BB Fix 31 (v2.4.8): HUD render extracted to renderMapHud() above
                // so it can be re-called from updateStatus refresh tick if the
                // button ever goes missing.
                renderMapHud()
            }

            var token : Double = 0.0

            var savedUIAction : |[(Faction, $[Action])] = None
            var savedContinue : |[Continue] = None

            // LOG-GAP OFFSET (2026-10-22, game "Existence through Decay"). The server stores
            // each action under an explicit row index and /read/ returns VALUES ONLY (index >= from).
            // If the stored log has a hole (that game is missing row 131), every client counts one
            // row fewer than the real top index, so read/(actions.num+3) re-serves the last action and
            // write/(actions.num+3) collides with an occupied row → Conflict → the client re-applied
            // the stale row and redrew the previous menu: "every click has to be made twice".
            // logGapOffset = number of missing rows below our frontier; all read/write positions add it.
            // It is only increased after the server's real row count proves no new row exists.
            var logGapOffset : Int = 0

            def isPureReserve(fwd : $[String]) : Boolean =
                fwd.any && fwd.num <= actions.num &&
                fwd.indexed./((line, i) => line.replace("&gt;", ">") == serializer.write(actions(fwd.num - 1 - i)).replace("&gt;", ">")).but(true).none

            // Confirm a suspected gap: the full log's row COUNT equals what we have applied, so the
            // re-served rows cannot be new actions. Then shift our positions past them.
            def confirmLogGap(fwd : $[String])(onConfirmed : () => Unit)(onNot : () => Unit) {
                val expected = actions.num
                getF(server + "read/" + hash + "/0") { all =>
                    val count = all.splt("\n").but("").num
                    if (actions.num == expected && count == expected + 3 && isPureReserve(fwd)) {
                        logGapOffset += fwd.num
                        dom.console.log("[log-gap] server log has " + fwd.num + " missing row(s); write/read offset now " + logGapOffset)
                        onConfirmed()
                    }
                    else
                        onNot()
                }
            }

            class BackgroundCheckToken(random : Double)

            var backgroundCheckThread : |[BackgroundCheckToken] = None

            def startBackgroundCheck() {
                if (backgroundCheckThread.none) {
                    val t = new BackgroundCheckToken(math.random())
                    backgroundCheckThread = |(t)
                    executeBackgroundCheck(t)
                }
            }

            def executeBackgroundCheck(token : BackgroundCheckToken) {
                if (backgroundCheckThread.has(token)) {
                    setTimeout(500) {
                        if (backgroundCheckThread.has(token)) {
                            getF(server + "read/" + hash + "/" + (actions.num + 3 + logGapOffset)) { ll =>
                                if (backgroundCheckThread.has(token)) {
                                    val fwd = ll.splt("\n").but("")
                                    // STALE RE-SERVE GUARD (game 454 "Existence and Colour" Directed-Energy
                                    // crash). On a position-skewed / rolled-back stream the forward read
                                    // read/hash/(actions.num+3) can return actions we have ALREADY applied
                                    // (the server re-serves the tail). Treating that as a new move fires
                                    // UpdateAction, re-performs the duplicate tail, advances the game past a
                                    // pending human Ask (DS's Directed Energy) and writes a phantom
                                    // BattleProceedAction — which crashes replay on the next load. Detect the
                                    // pure re-serve (every returned line duplicates our applied tail, in
                                    // order) and keep waiting instead of acting on it, so the human's prompt
                                    // stays live and only their real choice gets recorded.
                                    val staleReserve = isPureReserve(fwd)
                                    if (fwd.any && !staleReserve) {
                                        backgroundCheckThread = None

                                        // ask("Waiting for update >" + ll + "<", $, n => {})
                                        ask("Waiting for update", $, n => {})

                                        perform(UpdateAction)
                                    }
                                    else if (staleReserve) {
                                        // Nothing genuinely new — poll again later without disturbing the
                                        // pending prompt already on screen (the human can still answer it).
                                        // If the re-serve is caused by a hole in the server log, learn the
                                        // offset now so the human's next click writes to the right row.
                                        confirmLogGap(fwd) { () =>
                                            executeBackgroundCheck(token)
                                        } { () =>
                                            executeBackgroundCheck(token)
                                        }
                                    }
                                    else if (actions.num > 0) {
                                        // Rollback detection (2026-08-02): the forward read is empty on a
                                        // normal wait (nothing new). But an admin rollback SHORTENS the log,
                                        // and the forward read is ALSO empty then — stranding the client on a
                                        // stale prompt forever. Discriminate by reading the client's OWN last
                                        // action position: if even that no longer exists on the server, the
                                        // log was rolled back below us — reload to resync to the true state.
                                        getF(server + "read/" + hash + "/" + (actions.num + 2 + logGapOffset)) { own =>
                                            if (backgroundCheckThread.has(token)) {
                                                if (own.splt("\n").but("").none) {
                                                    dom.console.log("[rollback-resync] server log is shorter than local (actions.num=" + actions.num + ") — reloading")
                                                    backgroundCheckThread = None
                                                    dom.window.location.reload()
                                                }
                                                else
                                                    executeBackgroundCheck(token)
                                            }
                                        }
                                    }
                                    else {
                                        executeBackgroundCheck(token)
                                    }
                                }
                            }
                        }
                    }
                }
            }

            def stopBackgroundCheck() {
                backgroundCheckThread = None
            }

            def perform(action : Action) {
                queue :+= UIPerform(game, action)

                if (!paused)
                    startUI()
            }

            def finishUI() {
                updateUI() match {
                    case Some(_) => finishUI()
                    case None =>
                }
            }

            def startUI() {
                token = math.random()

                processUI(token)
            }

            def processUI(t : Double) {
                if (t == token) {
                    updateUI() match {
                        case Some((s, n)) =>
                            if (s) {
                                updateStatus()
                                if (recorded.any && hash == "")
                                    replayMenu()
                            }

                            setTimeout(n * delay) { processUI(t) }
                        case None =>
                    }
                }
            }

            def cancelUndo() {
                clear(undoDiv)
                hide(undoDiv.parentElement.parentElement)

                if (overrideGame.any) {
                    overrideGame = None
                    updateStatus()
                }
            }

            def isRollAction(a : Action) : Boolean = a.unwrap match {
                case _ : BattleRollAction => true
                case _ : DesecrateRollAction => true
                case _ : GhrothRollAction => true
                case _ : DreadCurseRollAction => true
                case _ : ThousandFormsRollAction => true
                case _ : AzathothCombatDieRollAction => true
                case _ : AzathothSynthesisRollAction => true
                case _ : AzathothDaemonSultanKillRollAction => true
                case _ : FBWritheRollResultAction => true
                case _ : CustodianAgonyRolledAction => true
                case _ : LibrarianAgonyRolledAction => true
                case _ : NuclearChaosRollAction => true
                // Colour Out of Space (CS): Tulzscha's awaken kill-roll — undo cannot rewind past it.
                case _ : CSTulzschaAwakenRollAction => true
                case _ : CSSpectralCollapseRollAction => true
                case _ => false
            }

            def showUndo(n : Int) : () => Unit = () => {
                show(undoDiv.parentElement.parentElement)

                clear(undoDiv)

                undoDiv.appendChild(newDiv("", "Game state after " + n + " actions"))

                val style = None

                val hasRollAfter = hash != "" && actions.reverse.drop(n).exists(isRollAction)

                if (hasRollAfter)
                    undoDiv.appendChild(newDiv("", "Cannot undo past a dice roll"))
                else if (hash != "")
                    undoDiv.appendChild(newDiv("option" + style./(" " + _).|(""), "Undo to here".hl, () => { clear(undoDiv); performUndoOnline(n) }))
                else
                    undoDiv.appendChild(newDiv("option" + style./(" " + _).|(""), "Undo to here".hl, () => { clear(undoDiv); performUndoLocal(n) }))

                undoDiv.appendChild(newDiv("option" + style./(" " + _).|(""), "Cancel", () => { cancelUndo() }))

                val g = new Game(board, track, seating, true, setup.options)
                g.botFactions = botFactions
                if (hash == "") g.playerNames = setup.playerNames

                val redo = actions.reverse.take(n)
                redo.zipWithIndex.foreach { case (a, i) =>
                    if (a.isVoid.not) {
                        // SBR checkpoint: let the action before a recorded marker emit it, as it did live
                        g.sbrNextIsMarker = redo.drop(i + 1).%!(_.isVoid).headOption.exists(_.unwrap.isInstanceOf[SBRTimingV2Action])
                        g.replayNext = () => redo.drop(i + 1).find(a => a.isVoid.not && a.isOutOfTurn.not)./(_.unwrap)
                        g.perform(a.unwrap)
                        g.sbrNextIsMarker = false
                        g.replayNext = () => None
                    }
                }

                overrideGame = |(g)

                updateStatus()

                ()
            }

            def performUndoLocal(n : Int) : Unit = {
                actions = actions.takeLast(n)

                clear(logDiv)

                log(version)

                var cc : Continue = StartContinue

                val g = new Game(board, track, seating, true, setup.options)
                g.botFactions = botFactions
                if (hash == "") g.playerNames = setup.playerNames

                val redo = actions.reverse
                redo.indexed./ { (a, i) =>
                    if (a.isVoid.not) {
                        // SBR checkpoint: let the action before a recorded marker emit it, as it did live
                        g.sbrNextIsMarker = redo.drop(i + 1).%!(_.isVoid).headOption.exists(_.unwrap.isInstanceOf[SBRTimingV2Action])
                        g.replayNext = () => redo.drop(i + 1).find(a => a.isVoid.not && a.isOutOfTurn.not)./(_.unwrap)
                        val (l, c) = g.perform(a.unwrap)
                        g.sbrNextIsMarker = false
                        g.replayNext = () => None

                        l.foreach(s => log(s, showUndo(i + 1)))

                        if (a.isOutOfTurn.not)
                            cc = c
                    }
                }

                game = g
                overrideGame = None

                queue = $(askFaction(cc)(game))

                startUI()
            }

            def performUndoOnline(n : Int) : Unit = {
                hrf.web.postF(server + "rollback-v2/" + hash + "/" + (n + 3), "") { _ =>
                    dom.document.location.assign(dom.document.location.href)
                } {
                    log("Failed to undo, reloading...")

                    setTimeout(3000) {
                        dom.document.location.assign(dom.document.location.href)
                    }
                }
            }


            def updateUI() : Option[(Boolean, Int)] = {
                queue.@@ {
                    case head :: rest =>
                        queue = rest
                        // println(head)
                        head match {
                            case UILog(l) => {
                                log(l, showUndo(actions.num))

                                Some((false, (l == DottedLine).?(16).|(5)))
                            }
                            case UIPerform(g, a : GameOverAction) if a.msg == "Save replay" => {
                                val ir = hrf.html.ImageResources(Map(), Map(), hrf.HRF.imageCache)
                                val resources = hrf.html.Resources(ir, () => Map())
                                val title = "Cthulhu Wars " + BuildInfo.version + " Replay"
                                val filename = "cthulhu-wars-" + BuildInfo.version + "-replay-" + hrf.HRF.startAt.toISOString().take(16).replace("T", "-")

                                hrf.quine.Quine.save(title, g.setup, g.options, resources, actions.reverse, new Serialize(g), filename, true, "", {
                                    val winners = a.winners
                                    queue :+= UIQuestion(null, game, GameOverAction(winners, "Hooray!") :: GameOverAction(winners, "Meh...") :: GameOverAction(winners, "Save replay"))
                                })

                                Some((false, 10))
                            }
                            case UIPerform(g, UpdateAction) => {
                                queue :+= UIRead(g)

                                Some((false, 0))
                            }
                            case UIPerform(g, OutOfTurnReturn) => {
                                savedUIAction match {
                                    case Some((f, l)) =>
                                        if (l.of[OutOfTurnRefresh].any)
                                            queue = UIPerform(g, l.of[OutOfTurnRefresh].only.action) +: queue
                                        else
                                            queue = UIQuestion(f, g, l) +: queue
                                        savedUIAction = None
                                    case None =>
                                        // Reload/replay: the client-side saved menu is gone. The
                                        // game kept the pre-out-of-turn menu (outOfTurnReturn), so
                                        // performing the return restores it deterministically. This
                                        // is what stops a recorded out-of-turn action (WW Anytime
                                        // Spellbook mid-battle) from wedging with an empty menu.
                                        val (_, c) = g.perform(OutOfTurnReturn)
                                        c match {
                                            case StartContinue => // nothing saved: leave the menu as-is
                                            case c => queue = askFaction(c)(g) +: queue
                                        }
                                }
                                Some((false, 0))
                            }
                            case UIPerform(g, OutOfTurnRepeat(f, action)) => {
                                val (l, c) = g.perform(action.unwrap)

                                val cc = c match {
                                    case Ask(f, l) => Ask(f, l./(a => a.useIf(_.unwrap == CancelAction)(_ => OutOfTurnDone.as("Done")(" "))))
                                    case c => c
                                 }

                                queue :+= askFaction(cc)(game)

                                Some((false, 0))
                            }
                            case UIPerform(g, a) if hash != "" && self == None && localReplay.not => {
                                queue :+= UIRead(g)

                                Some((false, 30))
                            }
                            case UIPerform(g, a) if hash != "" && a.isRecorded && localReplay.not => {
                                val position = actions.num
                                var n = 0

                                def retry() {
                                    n += 1

                                    if (n < 12) {
                                        if (n > 1)
                                            askN($(n.times(".").mkString("")), $)

                                        setTimeout(n * 100) { post() }
                                    }
                                    else {
                                        hrf.web.getF(server + "alive") { s =>
                                            if (s == "1")
                                                askN($("Synchronization Error"), $(AskLine("", "Reload", $, false, () => dom.document.location.assign(dom.document.location.href))))
                                            else
                                                askN($("Server Error"), $(AskLine("", "Reload", $, false, () => dom.document.location.assign(dom.document.location.href))))
                                        } {
                                            askN($("Server Down"), $(AskLine("", "Please Reload Later", $("thin"), false)))
                                        }
                                    }
                                }

                                def post() {
                                    if (position == actions.num) {
                                        hrf.web.postF(server + "write/" + hash + "/" + (position + 3 + logGapOffset), serializer.write(a.unwrap)) { _ =>
                                            stopBackgroundCheck()

                                            queue :+= UIRead(g)

                                            startUI()
                                        } {
                                            if (position == actions.num) {
                                                hrf.web.getF(server + "read/" + hash + "/" + (position + 3 + logGapOffset)) { ll =>
                                                    val fwd = ll.splt("\n").but("")
                                                    def resync() {
                                                        stopBackgroundCheck()

                                                        queue :+= UIRead(g)

                                                        startUI()
                                                    }
                                                    // Conflict only because the server log has a hole (the "row" we
                                                    // tried is an already-applied action re-served): shift past the
                                                    // hole and write the SAME click again, instead of re-applying the
                                                    // stale row and dropping the click (the "click twice" bug).
                                                    if (isPureReserve(fwd))
                                                        confirmLogGap(fwd) { () => post() } { () => resync() }
                                                    else
                                                    if (fwd.any)
                                                        resync()
                                                    else
                                                        retry()
                                                } {
                                                    retry()
                                                }
                                            }
                                        }
                                    }
                                }

                                post()

                                None
                            }
                            case UIRead(g) => {
                                getF(server + "read/" + hash + "/" + (actions.num + 3 + logGapOffset)) { ll =>
                                    queue :+= UIProcess(g, ll.splt("\n").but("")./(serializer.parseAction))

                                    startUI()
                                }

                                None
                            }
                            case UIProcess(g, recorded) if recorded.none => {
                                queue :+= UIRead(g)

                                Some((false, 30))
                            }
                            case UIProcess(g, recorded) => {
                                savedUIAction = None

                                var cc : |[Continue] = savedContinue

                                val initial = actions.none

                                recorded.indexed./ { (a, n) =>
                                    actions +:= a

                                    a.unwrap match {
                                        case PreMainAction(f) if self.has(f) =>
                                            lastTurnBoundaryIndex = actions.num - 1
                                            undoableFromWait = false
                                        case PreMainAction(f) if self.any && self.has(f).not && lastTurnBoundaryIndex >= 0 =>
                                            undoableFromWait = true
                                        case _ if a.isVoid.not && undoableFromWait =>
                                            undoableFromWait = false
                                        case _ =>
                                    }

                                    if (a.is[ReloadAction.type] && initial.not) {
                                        println("reloading...")
                                        dom.document.location.assign(dom.document.location.href)
                                        return None
                                    }

                                    if (a.isVoid.not) {
                                        game.nextReplayActionHint = if (n + 1 < recorded.num) Some(serializer.write(recorded(n + 1))) else None
                                        // SBR checkpoint: the newest journal line is live play (see Game.sbrCheckpoint)
                                        // (void lines such as chat comments are skipped: they are never performed)
                                        val sbrRest = recorded.drop(n + 1).find(_.isVoid.not)
                                        game.sbrLiveTail = sbrRest.isEmpty
                                        game.sbrNextIsMarker = sbrRest.exists(_.unwrap.isInstanceOf[SBRTimingV2Action])
                                        game.replayNext = () => recorded.drop(n + 1).find(a => a.isVoid.not && a.isOutOfTurn.not)./(_.unwrap)
                                        if (n % 50 == 0 || n > recorded.num - 5) println(s"[REPLAY] action ${n}/${recorded.num}: ${serializer.write(a.unwrap).take(60)}")
                                        try {
                                        val (l, c) = game.perform(a.unwrap)
                                        game.nextReplayActionHint = None
                                        game.sbrLiveTail = false
                                        game.sbrNextIsMarker = false
                                        game.replayNext = () => None

                                        l.foreach(s => log(s, showUndo(actions.num)))

                                        if (a.isOutOfTurn.not)
                                            cc = |(c)
                                        else
                                            c @@ {
                                                case Then(OutOfTurnRepeat(f, action)) if self.has(f) => cc = |(c)
                                                case Then(OutOfTurnRepeat(f, action)) if self.has(f).not =>
                                                case c => cc = |(c)
                                            }
                                        } catch { case e : Throwable =>
                                            game.nextReplayActionHint = None
                                            game.sbrLiveTail = false
                                            game.sbrNextIsMarker = false
                                            game.replayNext = () => None
                                            val msg = "REPLAY CRASH at action " + actions.num + "/" + recorded.num + ": " + e.getMessage + " | Action: " + serializer.write(a.unwrap)
                                            println(msg)
                                            println("TRACE class=" + e.getClass.getName)
                                            e.getStackTrace.take(25).foreach(st => println("TRACE at " + st))
                                            dom.document.title = "CRASH: " + msg.take(80)
                                            throw new Error(msg)
                                        }
                                    }
                                }

                                savedContinue = cc

                                queue :+= askFaction(cc.get)(game)

                                Some((true, 0))
                            }

                            case UIPerform(g, action) if action.isVoid =>
                                if (action.isRecorded || recorded.any)
                                    actions +:= action

                                if (recorded.any && hash == "" && localReplay.not) {
                                    if (recorded.num > actions.num && paused.not)
                                        queue :+= UIPerform(game, serializer.parseAction(recorded(actions.num).replace("&gt;", ">")))
                                }

                                Some((true, 0))

                            case UIPerform(g, action) => {
                                val a = action match {
                                    case esa : ElderSignAction if recorded.any => esa.copy(public = true)
                                    case a => a
                                }

                                if (a.isRecorded) {
                                    actions +:= a
                                    a.unwrap match {
                                        case PreMainAction(f) if self.has(f) =>
                                            lastTurnBoundaryIndex = actions.num - 1
                                            undoableFromWait = false
                                        case PreMainAction(f) if self.any && self.has(f).not && lastTurnBoundaryIndex >= 0 =>
                                            undoableFromWait = true
                                        case _ if a.isVoid.not && undoableFromWait =>
                                            undoableFromWait = false
                                        case _ =>
                                    }
                                }

                                game.nextReplayActionHint = if (recorded.any && hash == "" && localReplay.not && recorded.num > actions.num) Some(recorded(actions.num).replace("&gt;", ">")) else None
                                // SBR checkpoint: a recorded action performed here with nothing recorded after it is live play
                                g.sbrLiveTail = a.isRecorded && game.nextReplayActionHint.isEmpty
                                val restFrom = actions.num
                                g.replayNext = () => recorded.drop(restFrom).iterator.map(s => serializer.parseAction(s.replace("&gt;", ">"))).find(a => a.isVoid.not && a.isOutOfTurn.not)./(_.unwrap)
                                try {
                                val (l, c) = g.perform(a.unwrap)
                                game.nextReplayActionHint = None
                                g.sbrLiveTail = false
                                g.replayNext = () => None

                                l.foreach { s =>
                                    queue :+= UILog(s)
                                }

                                val t = c match {
                                    // Neutral map factions (The Watcher, etc.) aren't in setup.seating,
                                    // so setup.difficulty has no entry for them — guard before the
                                    // lookup below rather than crashing (see askFaction's matching
                                    // Ask(faction, actions) if faction.is[NeutralFaction] case for the
                                    // full explanation). Auto-resolved immediately, same as Then(_).
                                    case Ask(f, _) if f.is[NeutralFaction] => 0
                                    case Ask(f, _) if setup.difficulty(f) == Human => 2
                                    case Ask(_, actions) if actions.distinct.num <= 2 => 4
                                    case DelayedContinue(n, _) => n
                                    case Then(_) => 0
                                    case _ => 30
                                 }

                                if (recorded.any && hash == "" && localReplay.not) {
                                    if (recorded.num > actions.num && !paused)
                                        queue :+= UIPerform(game, serializer.parseAction(recorded(actions.num).replace("&gt;", ">")))
                                }
                                else
                                    queue :+= askFaction(c)(game)

                                Some((true, t))
                                } catch { case e : Throwable =>
                                    g.sbrLiveTail = false
                                g.replayNext = () => None
                                    val msg = "CRASH at action " + actions.num + ": " + e.getClass.getName + ": " + e.getMessage + "\nAction: " + serializer.write(a.unwrap)
                                    println(msg)
                                    if (hash != "")
                                        hrf.web.postF(server + "error/" + hash, msg) { _ => () } { () }
                                    val err = dom.document.createElement("div")
                                    err.asInstanceOf[html.Element].setAttribute("style",
                                        "position:fixed; top:20px; left:20px; right:20px; padding:20px; " +
                                        "background:#2a1f1f; border:2px solid #cc5555; color:#ffd6d6; " +
                                        "font-family:monospace; font-size:11pt; z-index:9999; max-width:800px;")
                                    err.innerHTML = "<b>Game crashed during replay.</b><br/>" + msg.replace("\n", "<br/>")
                                    dom.document.body.appendChild(err)
                                    None
                                }
                            }
                            case UIRollD6(g, q, roll) => {
                                ask(q(g), (1::2::3::4::5::6)./("[" + _.styled("power") + "]"), x => perform(roll(x)))
                            }
                            case UIRollAgony(g, q, roll) => {
                                ask(q(g), AgonyDie.faces.distinct.sorted./("[" + _.styled("power") + "]"), x => perform(roll(x)))
                            }
                            case UIRollBattle(g, q, n, roll) if n <= 3 => {
                                def apr(br : BattleRoll) = 0.to(n)./(_.times(br))
                                val results = apr(Kill)./~(k => apr(Pain)./~(p => apr(Miss)./(m => k ++ p ++ m))).%(_.num == n)
                                val os = results./(roll)
                                ask(q(g), results./(_.mkString(" ")), v => perform(roll(results(v))))
                            }
                            case UIRollBattle(g, q, n, roll) => {
                                val osK = 0.to(n)./(_.times(Kill))./(x => x.any.?(x.mkString(" ")).|("None"))
                                ask(q(g) + "<br/>" + "Number of " + "Kills".styled("kill"), osK, kills => {
                                    if (kills == n) {
                                        perform(roll(kills.times(Kill)))
                                    }
                                    else {
                                        val osP = 0.to(n - kills)./(_.times(Pain))./(x => x.any.?(x.mkString(" ")).|("None"))
                                        ask(q(g) + "<br/>" + "Number of " + "Pains".styled("pain"), osP, pains => {
                                            perform(roll(kills.times(Kill) ++ pains.times(Pain) ++ (n - kills - pains).times(Miss)))
                                        })
                                    }
                                })
                            }
                            case UIDrawES(g, q, es1, es2, es3, draw) =>
                                val options = ((1 -> es1) :: (2 -> es2) :: (3 -> es3)).%>(_ > 0)
                                ask(q(g), options./((e, q) => "[" + e.styled("es") + "]" + " of " + q), n => perform(draw(options(n)._1, true)))

                            // Commands -> Change Name: an editable name field with Save / Clear / Cancel
                            // instead of the usual buttons. Save and Clear record SetPlayerNameAction.
                            case UIQuestion(f, game, actions, _) if f != null && actions.exists(_.unwrap.is[PlayerNameEditAction]) => {
                                cancelUndo()
                                stopBackgroundCheck()
                                clear(actionDiv)

                                actionDiv.className = "inner action unselectable"

                                actionDiv.appendChild(newDiv("", "Player Name"))

                                val nameIn = dom.document.createElement("input").asInstanceOf[html.Input]
                                nameIn.`type` = "text"
                                nameIn.maxLength = 24
                                nameIn.placeholder = "Player name"
                                nameIn.value = game.playerNames.get(f).|("")
                                nameIn.style.cssText = "box-sizing:border-box;width:100%;margin:0.5ex 0 1ex 0;padding:5px 8px;background:#0d1117;border:1px solid #30363d;border-radius:5px;color:#e6edf3;font-family:inherit;font-size:inherit;user-select:text;-webkit-user-select:text;"
                                actionDiv.appendChild(nameIn)

                                def done(a : Action) {
                                    clear(actionDiv)
                                    perform(a)
                                }

                                def save() = done(SetPlayerNameAction(f, PlayerNames.clean(nameIn.value)))

                                nameIn.onkeydown = (e : dom.KeyboardEvent) => {
                                    e.stopPropagation()
                                    if (e.key == "Enter")
                                        save()
                                }

                                actionDiv.appendChild(newDiv("option " + f.style + "-border", "Save".hl, () => save()))
                                actionDiv.appendChild(newDiv("option " + f.style + "-border", "Clear", () => done(SetPlayerNameAction(f, ""))))
                                actionDiv.appendChild(newDiv("option " + f.style + "-border", "Cancel", () => done(CancelAction)))

                                nameIn.focus()

                                None
                            }
                            case UIQuestion(e, game, actions, waiting) if hash != "" && e != null && self.none && localReplay.not => {
                                startBackgroundCheck()

                                scrollTop = 0

                                askN($(waitingText(waiting.some.|($(e)), actions)(game)), $)
                            }
                            case UIQuestion(e, game, actions, waiting) if hash != "" && e != null && self.any && self.has(e).not && localReplay.not => {
                                val extra = self./~(f => game.extraActions(f, true, actions.has(SacrificeHighPriestAllowedAction)))
                                val f = self.get

                                startBackgroundCheck()

                                scrollTop = 0

                                askN($(waitingText(waiting.some.|($(e)), actions)(game)),
                                    extra./(a => AskLine(a.question(game), a.option(game), false.$(f.style + "-border") ++ a.isInfo.$("thin"), a.isNoClear.not, a.isInfo.not.??(() => {
                                        stopBackgroundCheck()

                                        savedUIAction = |((e, actions))

                                        perform(a)
                                    })))
                                )

                                if (undoableFromWait && lastTurnBoundaryIndex >= 0) {
                                    actionDiv.appendChild(newDiv("", "&nbsp;"))
                                    actionDiv.appendChild(newDiv("option", "Undo Turn".hl, () => {
                                        stopBackgroundCheck()
                                        clear(actionDiv)
                                        actionDiv.appendChild(newDiv("", "Undoing turn..."))
                                        hrf.web.postF(server + "undo-turn/" + hash + "/" + (lastTurnBoundaryIndex + 3), "") { response =>
                                            dom.document.location.assign(dom.document.location.href)
                                        } {
                                            clear(actionDiv)
                                            actionDiv.appendChild(newDiv("", "Undo failed (may have been blocked by game rules)"))
                                            setTimeout(3000) {
                                                dom.document.location.assign(dom.document.location.href)
                                            }
                                        }
                                    }))
                                }

                                None
                            }
                            case UIQuestion(f, game, actions, waiting) => {
                                cancelUndo()

                                if (hash != "")
                                    startBackgroundCheck()

                                val extra = actions.unwrap.use(l => game.extraActions(f, false, actions.has(SacrificeHighPriestAllowedAction)).%{
                                    case _ if l.has(CancelAction) => false
                                    case _ if l.has(OutOfTurnDone) => false
                                    case _ : DragonAscendingOutOfTurnAction if l.of[DragonAscendingPromptAction].any => false
                                    case _ : SacrificeHighPriestOutOfTurnMainAction if l.of[SacrificeHighPriestPromptAction].any => false
                                    case _ : SacrificeHighPriestOutOfTurnMainAction if l.of[SacrificeHighPriestMainAction].any => false
                                    case _ : SacrificeHighPriestOutOfTurnMainAction if l.of[SacrificeHighPriestDoomAction].any => false
                                    case _ : TIEclipseOutOfTurnAction if l.of[TIEclipseMainAction].any => false
                                    case _ : AnytimeGainElderSignsOutOfTurnAction if l.of[AnytimeGainElderSignsMainAction].any => false
                                    case _ : AnytimeGainElderSignsOutOfTurnAction if l.of[AnytimeGainElderSignsDoomAction].any => false
                                    case _ => true
                                })

                                scrollTop = 0

                                val aa = actions.useIf(game.options.has(AsyncActions))(_
                                    .%!(_.unwrap.is[RevealESMainAction])
                                    .%!(_.unwrap.is[SacrificeHighPriestDoomAction])
                                    .%!(_.unwrap.is[SacrificeHighPriestMainAction])
                                    .%!(_.unwrap.is[DragonAscendingMainAction])
                                    .%!(_.unwrap.is[DragonAscendingDoomAction])
                                )

                                actionDiv.className = "inner action unselectable"

                                askN($,
                                    aa./(a => AskLine(a.question(game), a.option(game), $(f.style + "-border") ++ a.isInfo.$("thin"), a.isNoClear.not, a.isInfo.not.??(() => {
                                        stopBackgroundCheck()

                                        perform(a)
                                    }))) ++
                                    extra./(a => AskLine(a.question(game), a.option(game), false.$(f.style + "-border") ++ a.isInfo.$("thin"), a.isNoClear.not, a.isInfo.not.??(() => {
                                        stopBackgroundCheck()

                                        savedUIAction = |((f, actions))

                                        perform(a)
                                    })))
                                )

                                None
                            }
                            case UIQuestionDebug(f, g, actions) => {
                                cancelUndo()

                                val aa = Explode.explode(g, actions)

                                // Tombstalker (TS), BG, and BB: use Bot3 evaluation for debug action sorting
                                // NOTE: only fires in Debug difficulty mode, not during normal bot play
                                val sorted = if (f == BG || f == TS || f == BB)
                                    Bot3(f).eval(aa)(g).sortBy(-_.evaluations.map(_.weight).sum)
                                else
                                if (f == null) {
                                    (BotYS.eval(g, aa).sortWith(BotYS.compare).take(1) ++ BotYSOld.eval(g, aa).sortWith(BotYSOld.compare).take(1))./(ae => ae.copy(evaluations = ae.evaluations.%(_.desc != "random"))).distinct
                                }
                                else {
                                    val bot = (f match {
                                        case GC => BotGC
                                        case CC => BotCC
                                        case YS => BotYS
                                        case SL => BotSL
                                        case WW => BotWW
                                        case OW => BotOW
                                        case AN => BotAN
                                        // Round 8 (FB): added FB case so the debug action-sort menu works for
                                        // FB games. Without this, opening the debug menu for an FB action
                                        // would throw a MatchError at runtime.
                                        case FB => BotFB
                                        // Faceless Blight (FBE): debug action-sort dispatch (Bug 65a
                                        // pattern, §2.9/§3.13). Without this the debug menu throws a
                                        // MatchError for FBE games.
                                        case FBE => BotFBE
                                        case XSS => BotXSS
                                        case DGT => BotDGT
                                        case TB => BotTB
                                        case CS => BotCS
                                        // The Invasion (TI): debug action-sort dispatch, mirrors CS/TB.
                                        case TI => BotTI
                                        case TRB => BotTRB
                                    })
                                    bot.eval(g, aa).sortWith(bot.compare)
                                }

                                askM($, sorted./(wa => wa.action.question(g).some.|(" ") -> (wa.action.option(g) + " " + wa.action.toString + " (" + wa.evaluations.starting./(_.weight)./(v => v.styled((v > 0).?("power").|("doom"))).|("0") + ")" + "<br/>" +
                                    wa.evaluations./(e =>
                                        ("(" + e.weight.styled((e.weight > 0).?("power").|("doom")) + " -> " + e.desc + ")").styled("expl")
                                    ).mkString("<br/>"))),
                                    n => {
                                        println((sorted(n).action.question(g) + " -> " + sorted(n).action.option(g)).replaceAll("<[^>]*>", ""))
                                        sorted(n).evaluations.foreach { e =>
                                            println("  (" + e.weight + " -> " + e.desc + ")")
                                        }
                                        perform(sorted(n).action)
                                    }
                                )
                            }
                        }
                    case Nil =>
                        None
                }
            }

            def replayMenu() {
                def action = recorded.lift(actions.num).map(_.replace("&gt;", ">")).map(serializer.parseAction)
                ask("Replay (" + actions.num + " / " + recorded.num + ")", $(paused.?("Play").|("Pause"), "Start", "End", "Next"), {
                    case 0 =>
                        if (paused) {
                            paused = false
                            if (queue.none)
                                action.map(perform)
                        }
                        else {
                            paused = true
                        }
                        replayMenu()
                    case 1 =>
                        paused = true
                        val restartBots = game.botFactions
                        game = new Game(game.board, game.ritualTrack, game.factions, game.logging, $)
                        game.botFactions = restartBots
                        actions = $
                        clear(logDiv)
                        updateStatus()
                        replayMenu()
                    case 2 =>
                        if (paused) {
                            paused = false
                            action.map(perform)
                        }
                        finishUI()
                        updateStatus()
                        paused = true
                        replayMenu()
                    case 3 =>
                        paused = true
                        if (queue.none) {
                            action.map(perform)
                            startUI()
                        }
                        replayMenu()
                })
            }

            if (hash != "") {
                if (recorded.any || self == None) {
                    queue :+= UIProcess(game, recorded./(serializer.parseAction))

                    startUI()
                }
                else
                    perform(StartAction)
            }
            else {
                if (recorded.any)
                    replayMenu()
                else
                    perform(StartAction)
            }
        }

        def smaller(s : String) = "<span class=\"smaller\">" + s + "</span>"

        def allSeatings(factions : $[Faction]) = factions.permutations.toList.%(s => s.has(GC).?(s(0) == GC).|(s(0) != WW))
        def randomSeating(factions : $[Faction]) = allSeatings(factions).sortBy(s => random()).head

        def useWith(setup : Setup, lc : LoyaltyCard, opt : GameOption, cond : Boolean) : $[(String, String)] = {
            if (!cond) $ else {
                val qm = Overlays.imageSource("question-mark")
                val nm = lc.name.replace("\\", "\\\\").replace("'", "&#39;")
                val p = s""""${nm}"""".replace('"'.toString, "&quot;")
                val yesNo = setup.get(opt).?("yes").|("no").hl
                val text = "<div class=sbdiv>Use " + lc.short + " (" + yesNo + ")" +
                    s"""<img class=explain src="${qm}" onclick="event.stopPropagation(); onExternalClick(${p})" onpointerover="onExternalOver(${p})" onpointerout="onExternalOut(${p})" />""" +
                    "</div>"
                $("Variants" -> text)
            }
        }

        def currentMap(setup : Setup) : MapFamily = setup.options.of[MapOption].lastOption./(MapChoice.family).|(MapChoice.Earth)

        def setMap(setup : Setup, o : MapOption) {
            setup.options = setup.options.notOf[MapOption] :+ o

            if (currentMap(setup) != MapChoice.Primeval)
                setup.options = setup.options.but(PrimevalNoGlaciers)
        }

        // One row under the Map heading: the map, then its board configuration.
        def mapMenuRows(setup : Setup) : $[(String, String)] = {
            val f = currentMap(setup)
            val c = setup.options.of[MapOption].lastOption./(MapChoice.config).|(0)

            def select(id : String, l : $[String], n : Int) =
                "<select id='" + id + "' class='map-select' onclick='event.stopPropagation()'>" + l.zipWithIndex./{ case (t, i) => "<option value='" + i + "'" + (i == n).??(" selected") + ">" + t + "</option>" }.mkString("") + "</select>"

            $("Map" -> (select("map-family", MapChoice.families./(_.name), MapChoice.families.indexOf(f)) + select("map-config", MapChoice.labels, c)))
        }

        // Call after askM has put the rows on the page.
        def wireMapMenu(setup : Setup, refresh : () => Unit) {
            def wire(id : String)(pick : Int => MapOption) {
                val e = dom.document.getElementById(id).asInstanceOf[html.Select]

                if (e != null)
                    e.onchange = _ => {
                        setMap(setup, pick(e.selectedIndex))
                        scrollTop = actionDiv.scrollTop
                        refresh()
                    }
            }

            wire("map-family")(i => MapChoice.default(MapChoice.families(i), setup.seating))
            wire("map-config")(i => currentMap(setup).options(i))
        }

        def showMapPreview(setup : Setup) {
            val mapDiv = getElem("map-small")
            setup.options.of[MapOption].lastOption.foreach { opt =>
                val isHorizontal = dom.window.innerWidth > dom.window.innerHeight
                val assetId = MapChoice.asset(opt) + (MapChoice.family(opt).flat && isHorizontal).??("-h")
                val img = getAsset(assetId)
                mapDiv.innerHTML = ""
                val canvas = dom.document.createElement("canvas").asInstanceOf[html.Canvas]
                canvas.style.width = "100%"
                canvas.style.height = "100%"
                mapDiv.appendChild(canvas)
                val w = mapDiv.clientWidth
                val h = mapDiv.clientHeight
                if (w > 0 && h > 0) {
                    canvas.width = w
                    canvas.height = h
                    val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
                    val scaleX = w.toDouble / img.width
                    val scaleY = h.toDouble / img.height
                    val scale = math.min(scaleX, scaleY)
                    val dw = (img.width * scale).toInt
                    val dh = (img.height * scale).toInt
                    val dx = (w - dw) / 2
                    val dy = (h - dh) / 2
                    g.drawImage(img, dx, dy, dw, dh)
                }
            }
        }

        def startOnlineSetup(factions : $[Faction], bbAlt : Boolean = false, anAlt : Boolean = false) {
            val all = allSeatings(factions)

            val seatings = all.%(s => all.indexOf(s) <= all.indexOf(s.take(1) ++ s.drop(1).reverse))

            val setup = new Setup(seatings(0), Human)
            setMap(setup, MapChoice.default(MapChoice.Earth, factions))

            // 2026-05-21: online-only option defaults — GateDiplomacy + AsyncActions
            // always on; Opener4P10Gates on when OW is in a 4-player game;
            // DemandTsathoggua on when SL is in the game. User can toggle off below.
            setup.options ++= $(GateDiplomacy, AsyncActions)
            if (factions.has(OW) && factions.num == 4)
                setup.options :+= Opener4P10Gates
            if (factions.has(SL))
                setup.options :+= DemandTsathoggua
            // [2026-06-02] §3.13.3: alt-faction picker can pre-select the BB
            // homebrew variant. When that picker entry was chosen, plumb the
            // flag through so BBAlternateSpellbooks is on from the start.
            // The user can still toggle it from the Variants row if they want.
            if (bbAlt && factions.has(BB))
                setup.options :+= BBAlternateSpellbooks
            if (anAlt && factions.has(AN))
                setup.options :+= ANAlternateSpellbooks

            // [2026-05-31] Apply any pending Random Neutrals selection from the
            // alt faction picker, then clear so it doesn't leak to a later setup.
            pendingRandomNeutrals.foreach(_(setup))
            pendingRandomNeutrals = None

            def setupQuestions() {
                showMapPreview(setup)

                askM($,
                    factions.map(f => "Factions" -> ("" + f + " (" + setup.difficulty(f).elem + ")")) ++
                    seatings.map(ff => ("Seating" + factions.has(GC).not.??(" and first player")) -> ((ff == setup.seating).?(ff.map(_.ss)).|(ff.map(_.short)).mkString(" -> "))) ++
                    $("Gameplay" -> ("Gate Diplomacy (" + setup.get(GateDiplomacy).?("yes").|("no").hl + ")")) ++
                    $("Gameplay" -> ("Async Options (" + setup.get(AsyncActions).?("yes").|("no").hl + ")")) ++
                    $("Variants" -> ("High Priests (" + setup.get(HighPriests).?("yes").|("no").hl + ")")) ++
                    $("Variants" -> ("Neutral".styled("neutral") + " spellbooks (" + setup.get(NeutralSpellbooks).?("yes").|("no").hl + ")")) ++
                    $("Variants" -> ("Neutral".styled("neutral") + " monsters (" + setup.get(NeutralMonsters).?("yes").|("no").hl + ")")) ++
                    // Monsters (alphabetical)
                    useWith(setup, DimensionalShamblerCard, UseDimensionalShamblers, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, ElderThingCard, UseElderThing, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, GhastCard, UseGhast, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, AlbinoPenguinsCard, UseAlbinoPenguins, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, AsteroidCatCard, UseAsteroidCat, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, CatFromMercuryCard, UseCatFromMercury, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, CatFromVenusCard, UseCatFromVenus, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, GnorriCard, UseGnorri, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, GugCard, UseGug, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, InsectsFromShaggaiCard, UseInsectsFromShaggai, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, LengSpiderCard, UseLengSpider, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, MoonbeastCard, UseMoonbeast, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, SatyrCard, UseSatyr, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, ServitorCard, UseServitor, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, ShantakCard, UseShantak, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, StarVampireCard, UseStarVampire, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, VoonithCard, UseVoonith, setup.options.has(NeutralMonsters)) ++
                    // Terrors (alphabetical)
                    $("Variants" -> ("Neutral".styled("neutral") + " terrors (" + setup.get(NeutralTerrors).?("yes").|("no").hl + ")")) ++
                    useWith(setup, BrownJenkinCard, UseBrownJenkin, setup.options.has(NeutralTerrors)) ++
                    useWith(setup, CatFromNeptuneCard, UseCatFromNeptune, setup.options.has(NeutralTerrors)) ++
                    useWith(setup, DholeCard, UseDhole, setup.options.has(NeutralTerrors)) ++
                    useWith(setup, ElderShoggothCard, UseElderShoggoth, setup.options.has(NeutralTerrors)) ++
                    useWith(setup, GreatRaceOfYithCard, UseGreatRaceOfYith, setup.options.has(NeutralTerrors)) ++
                    useWith(setup, HoundOfTindalosCard, UseHoundOfTindalos, setup.options.has(NeutralTerrors)) ++
                    useWith(setup, JuniorWhateleyCard, UseJuniorWhateley, setup.options.has(NeutralTerrors)) ++
                    useWith(setup, QuachilUttausCard, UseQuachilUttaus, setup.options.has(NeutralTerrors)) ++
                    useWith(setup, ShadowPharaohCard, UseShadowPharaoh, setup.options.has(NeutralTerrors)) ++
                    // iGOOs (alphabetical)
                    $("Variants" -> ("Independent Great Old Ones (" + setup.get(IGOOs).?("yes").|("no").hl + ")")) ++
                    useWith(setup, AbhothCard, UseAbhoth, setup.options.has(IGOOs)) ++
                    useWith(setup, AtlachNachaCard, UseAtlachNacha, setup.options.has(IGOOs)) ++
                    useWith(setup, AzathothIGOOCard, UseAzathothIGOO, setup.options.has(IGOOs)) ++
                    useWith(setup, BokrugCard, UseBokrug, setup.options.has(IGOOs)) ++
                    useWith(setup, ByatisCard, UseByatis, setup.options.has(IGOOs)) ++
                    useWith(setup, CthughaCard, UseCthugha, setup.options.has(IGOOs)) ++
                    useWith(setup, DaolothCard, UseDaoloth, setup.options.has(IGOOs)) ++
                    useWith(setup, DireYogSothothCard, UseDireYogSothoth, setup.options.has(IGOOs)) ++
                    useWith(setup, FatherDagonCard, UseFatherDagon, setup.options.has(IGOOs)) ++
                    useWith(setup, GhatanotoaIGOOCard, UseGhatanotoaIGOO, setup.options.has(IGOOs)) ++
                    useWith(setup, GlaakiIGOOCard, UseGlaakiIGOO, setup.options.has(IGOOs)) ++
                    useWith(setup, HagargRyonisCard, UseHagargRyonis, setup.options.has(IGOOs)) ++
                    useWith(setup, MotherHydraCard, UseMotherHydra, setup.options.has(IGOOs)) ++
                    useWith(setup, NyogthaCard, UseNyogtha, setup.options.has(IGOOs)) ++
                    useWith(setup, BloatedWomanCard, UseBloatedWoman, setup.options.has(IGOOs)) ++
                    useWith(setup, TulzschaCard, UseTulzscha, setup.options.has(IGOOs)) ++
                    useWith(setup, YgolonacCard, UseYgolonac, setup.options.has(IGOOs)) ++
                    useWith(setup, YigCard, UseYig, setup.options.has(IGOOs)) ++
                    // Dunwich Horror — Neutral Cultists (Whateley Clan), alphabetical
                    $("Variants" -> ("Neutral".styled("neutral") + " Cultists (" + setup.get(WhateleyClan).?("yes").|("no").hl + ")")) ++
                    useWith(setup, LaviniaWhateleyCard, UseLaviniaWhateley, setup.options.has(WhateleyClan)) ++
                    useWith(setup, WilburWhateleyCard, UseWilburWhateley, setup.options.has(WhateleyClan)) ++
                    useWith(setup, WizardWhateleyCard, UseWizardWhateley, setup.options.has(WhateleyClan)) ++
                    (setup.options.of[LoyaltyCardGameOption].exists(_.lc.is[WhateleyLoyaltyCard]))
                        .$("Variants" -> ("Whateley Clan theft limiting (1 theft per Doom Phase) <span class='pointer' onclick='event.stopPropagation(); onExternalClick(\"WhateleyTheftLimiting\")'>?</span>")) ++
                    (factions.has(SL) && factions.has(WW))
                        .$("Variants" -> ("" + IceAge + " affects " + Lethargy + " (" + setup.get(IceAgeAffectsLethargy).?("yes").|("no").hl + ")")) ++
                    (factions.has(OW) && factions.num == 4)
                        .$("Variants" -> ("" + OW + " needs 10 Gates in 4-Player (" + setup.get(Opener4P10Gates).?("yes").|("no").hl + ")")) ++
                    (factions.has(OW))
                        .$("Variants" -> ("" + OW + " Cheap Mutants + Harder SBR (" + setup.get(OpenerCheapMutants).?("yes").|("no").hl + ") <span class='pointer' onclick='event.stopPropagation(); onExternalClick(\"OpenerCheapMutants\")'>?</span>")) ++
                    (factions.has(OW))
                        .$("Variants" -> ("" + OW + " Yog Curse Die + DC GOO ES (" + setup.get(OpenerYogCurseDie).?("yes").|("no").hl + ") <span class='pointer' onclick='event.stopPropagation(); onExternalClick(\"OpenerYogCurseDie\")'>?</span>")) ++
                    (factions.has(SL))
                        .$("Variants" -> ("" + DemandSacrifice + " requires " + Tsathoggua + " (" + setup.get(DemandTsathoggua).?("yes").|("no").hl + ")")) ++
                    (factions.has(SL))
                        .$("Variants" -> ("" + SL + " Different Spellbook Requirements (" + setup.get(SleeperEasierSBR).?("yes").|("no").hl + ") <span class='pointer' onclick='event.stopPropagation(); onExternalClick(\"SleeperEasierSBR\")'>?</span>")) ++
                    (factions.has(SL))
                        .$("Variants" -> ("" + SL + " Energy Nexus - Pre Battle (" + setup.get(SleeperEnergyNexusPreBattle).?("yes").|("no").hl + ") <span class='pointer' onclick='event.stopPropagation(); onExternalClick(\"SleeperEnergyNexusPreBattle\")'>?</span>")) ++
                    (factions.has(DS))
                        .$("Variants" -> ("" + DS + " Alternate Spellbooks (" + setup.get(DSAlternateSpellbooks).?("yes").|("no").hl + ") <span class='pointer' onclick='event.stopPropagation(); onExternalClick(\"DSAlternateSpellbooks\")'>?</span>")) ++
                    (factions.has(BB))
                        .$("Variants" -> ("" + BB + " Alternate Spellbooks (" + setup.get(BBAlternateSpellbooks).?("yes").|("no").hl + ") <span class='pointer' onclick='event.stopPropagation(); onExternalClick(\"BBAlternateSpellbooks\")'>?</span>")) ++
                    (factions.has(AN))
                        .$("Variants" -> ("" + AN + " Alternate Spellbooks (" + setup.get(ANAlternateSpellbooks).?("yes").|("no").hl + ") <span class='pointer' onclick='event.stopPropagation(); onExternalClick(\"ANAlternateSpellbooks\")'>?</span>")) ++
                    (factions.has(TI))
                        .$("Variants" -> ("" + TI + " No Fiend at Setup without High Priests (" + setup.get(TINoFiendWithoutHighPriests).?("yes").|("no").hl + ") <span class='pointer' onclick='event.stopPropagation(); onExternalClick(\"TINoFiendWithoutHighPriests\")'>?</span>")) ++
                    ((currentMap(setup) == MapChoice.Primeval))
                        .$("Variants" -> ("Glaciers (" + setup.get(PrimevalNoGlaciers).?("no").|("yes").hl + ")")) ++
                    mapMenuRows(setup) ++
                    $("Done" -> "Start game".styled("power")),
                    nn => {
                        var n = nn
                        if (n >= 0 && n < factions.num) {
                            setup.difficulty += factions(n) -> $(Human, Easy, Normal, Human).dropWhile(_ != setup.difficulty(factions(n))).drop(1).head
                            setupQuestions()
                        }
                        n -= factions.num
                        if (n >= 0 && n < seatings.num) {
                            setup.seating = seatings(n)
                            setupQuestions()
                        }
                        n -= seatings.num
                        if (n == 0) {
                            setup.toggle(GateDiplomacy)
                            setupQuestions()
                        }
                        n -= 1
                        if (n == 0) {
                            setup.toggle(AsyncActions)
                            setupQuestions()
                        }
                        n -= 1
                        if (n == 0) {
                            setup.toggle(HighPriests)
                            setupQuestions()
                        }
                        n -= 1
                        if (n == 0) {
                            setup.toggle(NeutralSpellbooks)
                            setupQuestions()
                        }
                        n -= 1
                        if (n == 0) {
                            setup.toggle(NeutralMonsters)

                            if (setup.options.has(NeutralMonsters))
                                setup.options ++= $(UseDimensionalShamblers, UseElderThing, UseGhast, UseAlbinoPenguins, UseGnorri, UseGug, UseInsectsFromShaggai, UseLengSpider, UseMoonbeast, UseSatyr, UseServitor, UseShantak, UseStarVampire, UseVoonith)
                            else
                                setup.options = setup.options.notOf[NeutralMonsterOption]

                            setupQuestions()
                        }
                        if (setup.options.has(NeutralMonsters)) {
                            // Monsters (alphabetical): DimensionalShambler, ElderThing, Ghast, AlbinoPenguins, AsteroidCat, CatFromMercury, CatFromVenus, Gnorri, Gug, InsectsFromShaggai, LengSpider, Moonbeast, Satyr, Servitor, Shantak, StarVampire, Voonith
                            n -= 1; if (n == 0) { setup.toggle(UseDimensionalShamblers); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseElderThing); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseGhast); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseAlbinoPenguins); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseAsteroidCat); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseCatFromMercury); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseCatFromVenus); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseGnorri); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseGug); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseInsectsFromShaggai); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseLengSpider); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseMoonbeast); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseSatyr); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseServitor); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseShantak); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseStarVampire); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseVoonith); setupQuestions() }
                        }
                        n -= 1
                        if (n == 0) {
                            setup.toggle(NeutralTerrors)
                            if (setup.options.has(NeutralTerrors))
                                setup.options ++= $(UseBrownJenkin, UseCatFromNeptune, UseDhole, UseElderShoggoth, UseGreatRaceOfYith, UseHoundOfTindalos, UseJuniorWhateley, UseQuachilUttaus, UseShadowPharaoh)
                            else
                                setup.options = setup.options.notOf[NeutralTerrorOption]
                            setupQuestions()
                        }
                        if (setup.options.has(NeutralTerrors)) {
                            // Terrors (alphabetical): BrownJenkin, CatFromNeptune, Dhole, ElderShoggoth, GreatRaceOfYith, HoundOfTindalos, QuachilUttaus, ShadowPharaoh
                            n -= 1; if (n == 0) { setup.toggle(UseBrownJenkin); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseCatFromNeptune); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseDhole); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseElderShoggoth); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseGreatRaceOfYith); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseHoundOfTindalos); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseJuniorWhateley); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseQuachilUttaus); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseShadowPharaoh); setupQuestions() }
                        }
                        n -= 1
                        if (n == 0) {
                            setup.toggle(IGOOs)

                            if (setup.options.has(IGOOs))
                                setup.options ++= $(UseAbhoth, UseAtlachNacha, UseAzathothIGOO, UseBokrug, UseByatis, UseCthugha, UseDaoloth, UseDireYogSothoth, UseFatherDagon, UseGhatanotoaIGOO, UseGlaakiIGOO, UseHagargRyonis, UseMotherHydra, UseNyogtha, UseBloatedWoman, UseTulzscha, UseYgolonac, UseYig)
                            else
                                setup.options = setup.options.notOf[IGOOOption]

                            setupQuestions()
                        }
                        if (setup.options.has(IGOOs)) {
                            // iGOOs (alphabetical): Abhoth, Atlach-Nacha, Azathoth, Bokrug, Byatis, Cthugha, Daoloth, Father Dagon, Ghatanothoa, Gla'aki, Hagarg Ryonis, Mother Hydra, Nyogtha, The Bloated Woman, Tulzscha, Y'Golonac, Yig
                            n -= 1; if (n == 0) { setup.toggle(UseAbhoth); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseAtlachNacha); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseAzathothIGOO); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseBokrug); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseByatis); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseCthugha); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseDaoloth); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseDireYogSothoth); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseFatherDagon); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseGhatanotoaIGOO); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseGlaakiIGOO); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseHagargRyonis); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseMotherHydra); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseNyogtha); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseBloatedWoman); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseTulzscha); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseYgolonac); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseYig); setupQuestions() }
                        }
                        n -= 1
                        if (n == 0) {
                            setup.toggle(WhateleyClan)
                            if (setup.options.has(WhateleyClan))
                                setup.options ++= $(UseLaviniaWhateley, UseWilburWhateley, UseWizardWhateley)
                            else
                                setup.options = setup.options.notOf[WhateleyClanOption]
                            setupQuestions()
                        }
                        if (setup.options.has(WhateleyClan)) {
                            // Whateley Clan (alphabetical): Junior, Lavinia, Wilbur, Wizard
                            n -= 1; if (n == 0) { setup.toggle(UseLaviniaWhateley); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseWilburWhateley); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseWizardWhateley); setupQuestions() }
                        }
                        if (factions.has(SL) && factions.has(WW)) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(IceAgeAffectsLethargy)
                                setupQuestions()
                            }
                        }
                        if (factions.has(OW) && factions.num == 4) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(Opener4P10Gates)
                                setupQuestions()
                            }
                        }
                        if (factions.has(OW)) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(OpenerCheapMutants)
                                setupQuestions()
                            }
                        }
                        if (factions.has(OW)) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(OpenerYogCurseDie)
                                setupQuestions()
                            }
                        }
                        if (factions.has(SL)) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(DemandTsathoggua)
                                setupQuestions()
                            }
                        }
                        if (factions.has(SL)) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(SleeperEasierSBR)
                                setupQuestions()
                            }
                        }
                        if (factions.has(SL)) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(SleeperEnergyNexusPreBattle)
                                setupQuestions()
                            }
                        }
                        if (factions.has(DS)) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(DSAlternateSpellbooks)
                                setupQuestions()
                            }
                        }
                        if (factions.has(BB)) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(BBAlternateSpellbooks)
                                setupQuestions()
                            }
                        }
                        if (factions.has(AN)) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(ANAlternateSpellbooks)
                                setupQuestions()
                            }
                        }
                        if (factions.has(TI)) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(TINoFiendWithoutHighPriests)
                                setupQuestions()
                            }
                        }
                        if ((currentMap(setup) == MapChoice.Primeval)) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(PrimevalNoGlaciers)
                                setupQuestions()
                            }
                        }
                        n -= 1
                        if (n == 0) {
                            // Map row (the drop-downs are wired in wireMapMenu)
                            setupQuestions()
                        }
                        n -= 1
                        if (n == 0) {
                            // §1.1 / §2.0a / §3.1.1: BB cannot be played 2-player vs CC.
                            // CC's capture-from-BB Spellbook requirement is unsatisfiable in that matchup,
                            // so the matchup is barred outright. Gate sits before any game state init.
                            if (factions.num == 2 && factions.has(BB) && factions.has(CC)) {
                                log(BB.full + " cannot be played 2-player vs " + CC.full)
                                setupQuestions()
                            }
                            else {
                                val hasHuman = setup.seating.exists(f => setup.difficulty(f) == Human)
                                if (hasHuman)
                                    startOnlineGame(setup)
                                else {
                                    log("Online games must have at least one human player")
                                    setupQuestions()
                                }
                            }
                        }
                    }
                )

                wireMapMenu(setup, () => setupQuestions())
            }

            setupQuestions()
            askTop()
        }

        def startSetup(factions : $[Faction], bbAlt : Boolean = false, anAlt : Boolean = false) {
            val all = allSeatings(factions)

            val seatings = all.%(s => all.indexOf(s) <= all.indexOf(s.take(1) ++ s.drop(1).reverse))

            val setup = new Setup(seatings(0), Human)
            setMap(setup, MapChoice.default(MapChoice.Earth, factions))
            // [2026-06-02] §3.13.3: alt-faction picker can pre-select the BB
            // homebrew variant. When that picker entry was chosen, the option
            // is auto-set on the new setup. The user can still toggle it later
            // via the Variants row in the setup screen.
            if (bbAlt && factions.has(BB))
                setup.options :+= BBAlternateSpellbooks
            if (anAlt && factions.has(AN))
                setup.options :+= ANAlternateSpellbooks

            // [2026-05-31] Apply any pending Random Neutrals selection from the
            // alt faction picker, then clear so it doesn't leak to a later setup.
            pendingRandomNeutrals.foreach(_(setup))
            pendingRandomNeutrals = None

            def setupQuestions() {
                showMapPreview(setup)

                askM($,
                    factions.map(f => "Factions" -> ("" + f + " (" + setup.difficulty(f).elem + ")")) ++
                    seatings.map(ff => ("Seating" + factions.has(GC).not.??(" and first player")) -> ((ff == setup.seating).?(ff.map(_.ss)).|(ff.map(_.short)).mkString(" -> "))) ++
                    $("Gameplay" -> ("Gate Diplomacy (" + setup.get(GateDiplomacy).?("yes").|("no").hl + ")")) ++
                    $("Gameplay" -> ("Async Options (" + setup.get(AsyncActions).?("yes").|("no").hl + ")")) ++
                    $("Variants" -> ("High Priests (" + setup.get(HighPriests).?("yes").|("no").hl + ")")) ++
                    $("Variants" -> ("Neutral".styled("neutral") + " spellbooks (" + setup.get(NeutralSpellbooks).?("yes").|("no").hl + ")")) ++
                    $("Variants" -> ("Neutral".styled("neutral") + " monsters (" + setup.get(NeutralMonsters).?("yes").|("no").hl + ")")) ++
                    // Monsters (alphabetical)
                    useWith(setup, DimensionalShamblerCard, UseDimensionalShamblers, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, ElderThingCard, UseElderThing, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, GhastCard, UseGhast, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, AlbinoPenguinsCard, UseAlbinoPenguins, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, AsteroidCatCard, UseAsteroidCat, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, CatFromMercuryCard, UseCatFromMercury, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, CatFromVenusCard, UseCatFromVenus, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, GnorriCard, UseGnorri, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, GugCard, UseGug, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, InsectsFromShaggaiCard, UseInsectsFromShaggai, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, LengSpiderCard, UseLengSpider, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, MoonbeastCard, UseMoonbeast, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, SatyrCard, UseSatyr, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, ServitorCard, UseServitor, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, ShantakCard, UseShantak, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, StarVampireCard, UseStarVampire, setup.options.has(NeutralMonsters)) ++
                    useWith(setup, VoonithCard, UseVoonith, setup.options.has(NeutralMonsters)) ++
                    // Terrors (alphabetical)
                    $("Variants" -> ("Neutral".styled("neutral") + " terrors (" + setup.get(NeutralTerrors).?("yes").|("no").hl + ")")) ++
                    useWith(setup, BrownJenkinCard, UseBrownJenkin, setup.options.has(NeutralTerrors)) ++
                    useWith(setup, CatFromNeptuneCard, UseCatFromNeptune, setup.options.has(NeutralTerrors)) ++
                    useWith(setup, DholeCard, UseDhole, setup.options.has(NeutralTerrors)) ++
                    useWith(setup, ElderShoggothCard, UseElderShoggoth, setup.options.has(NeutralTerrors)) ++
                    useWith(setup, GreatRaceOfYithCard, UseGreatRaceOfYith, setup.options.has(NeutralTerrors)) ++
                    useWith(setup, HoundOfTindalosCard, UseHoundOfTindalos, setup.options.has(NeutralTerrors)) ++
                    useWith(setup, JuniorWhateleyCard, UseJuniorWhateley, setup.options.has(NeutralTerrors)) ++
                    useWith(setup, QuachilUttausCard, UseQuachilUttaus, setup.options.has(NeutralTerrors)) ++
                    useWith(setup, ShadowPharaohCard, UseShadowPharaoh, setup.options.has(NeutralTerrors)) ++
                    // iGOOs (alphabetical)
                    $("Variants" -> ("Independent Great Old Ones (" + setup.get(IGOOs).?("yes").|("no").hl + ")")) ++
                    useWith(setup, AbhothCard, UseAbhoth, setup.options.has(IGOOs)) ++
                    useWith(setup, AtlachNachaCard, UseAtlachNacha, setup.options.has(IGOOs)) ++
                    useWith(setup, AzathothIGOOCard, UseAzathothIGOO, setup.options.has(IGOOs)) ++
                    useWith(setup, BokrugCard, UseBokrug, setup.options.has(IGOOs)) ++
                    useWith(setup, ByatisCard, UseByatis, setup.options.has(IGOOs)) ++
                    useWith(setup, CthughaCard, UseCthugha, setup.options.has(IGOOs)) ++
                    useWith(setup, DaolothCard, UseDaoloth, setup.options.has(IGOOs)) ++
                    useWith(setup, DireYogSothothCard, UseDireYogSothoth, setup.options.has(IGOOs)) ++
                    useWith(setup, FatherDagonCard, UseFatherDagon, setup.options.has(IGOOs)) ++
                    useWith(setup, GhatanotoaIGOOCard, UseGhatanotoaIGOO, setup.options.has(IGOOs)) ++
                    useWith(setup, GlaakiIGOOCard, UseGlaakiIGOO, setup.options.has(IGOOs)) ++
                    useWith(setup, HagargRyonisCard, UseHagargRyonis, setup.options.has(IGOOs)) ++
                    useWith(setup, MotherHydraCard, UseMotherHydra, setup.options.has(IGOOs)) ++
                    useWith(setup, NyogthaCard, UseNyogtha, setup.options.has(IGOOs)) ++
                    useWith(setup, BloatedWomanCard, UseBloatedWoman, setup.options.has(IGOOs)) ++
                    useWith(setup, TulzschaCard, UseTulzscha, setup.options.has(IGOOs)) ++
                    useWith(setup, YgolonacCard, UseYgolonac, setup.options.has(IGOOs)) ++
                    useWith(setup, YigCard, UseYig, setup.options.has(IGOOs)) ++
                    // Dunwich Horror — Neutral Cultists (Whateley Clan), alphabetical
                    $("Variants" -> ("Neutral".styled("neutral") + " Cultists (" + setup.get(WhateleyClan).?("yes").|("no").hl + ")")) ++
                    useWith(setup, LaviniaWhateleyCard, UseLaviniaWhateley, setup.options.has(WhateleyClan)) ++
                    useWith(setup, WilburWhateleyCard, UseWilburWhateley, setup.options.has(WhateleyClan)) ++
                    useWith(setup, WizardWhateleyCard, UseWizardWhateley, setup.options.has(WhateleyClan)) ++
                    (setup.options.of[LoyaltyCardGameOption].exists(_.lc.is[WhateleyLoyaltyCard]))
                        .$("Variants" -> ("Whateley Clan theft limiting (1 theft per Doom Phase) <span class='pointer' onclick='event.stopPropagation(); onExternalClick(\"WhateleyTheftLimiting\")'>?</span>")) ++
                    (factions.has(SL) && factions.has(WW))
                        .$("Variants" -> ("" + IceAge + " affects " + Lethargy + " (" + setup.get(IceAgeAffectsLethargy).?("yes").|("no").hl + ")")) ++
                    (factions.has(OW) && factions.num == 4)
                        .$("Variants" -> ("" + OW + " needs 10 Gates in 4-Player (" + setup.get(Opener4P10Gates).?("yes").|("no").hl + ")")) ++
                    (factions.has(OW))
                        .$("Variants" -> ("" + OW + " Cheap Mutants + Harder SBR (" + setup.get(OpenerCheapMutants).?("yes").|("no").hl + ") <span class='pointer' onclick='event.stopPropagation(); onExternalClick(\"OpenerCheapMutants\")'>?</span>")) ++
                    (factions.has(OW))
                        .$("Variants" -> ("" + OW + " Yog Curse Die + DC GOO ES (" + setup.get(OpenerYogCurseDie).?("yes").|("no").hl + ") <span class='pointer' onclick='event.stopPropagation(); onExternalClick(\"OpenerYogCurseDie\")'>?</span>")) ++
                    (factions.has(SL))
                        .$("Variants" -> ("" + DemandSacrifice + " requires " + Tsathoggua + " (" + setup.get(DemandTsathoggua).?("yes").|("no").hl + ")")) ++
                    (factions.has(SL))
                        .$("Variants" -> ("" + SL + " Different Spellbook Requirements (" + setup.get(SleeperEasierSBR).?("yes").|("no").hl + ") <span class='pointer' onclick='event.stopPropagation(); onExternalClick(\"SleeperEasierSBR\")'>?</span>")) ++
                    (factions.has(SL))
                        .$("Variants" -> ("" + SL + " Energy Nexus - Pre Battle (" + setup.get(SleeperEnergyNexusPreBattle).?("yes").|("no").hl + ") <span class='pointer' onclick='event.stopPropagation(); onExternalClick(\"SleeperEnergyNexusPreBattle\")'>?</span>")) ++
                    (factions.has(DS))
                        .$("Variants" -> ("" + DS + " Alternate Spellbooks (" + setup.get(DSAlternateSpellbooks).?("yes").|("no").hl + ") <span class='pointer' onclick='event.stopPropagation(); onExternalClick(\"DSAlternateSpellbooks\")'>?</span>")) ++
                    (factions.has(BB))
                        .$("Variants" -> ("" + BB + " Alternate Spellbooks (" + setup.get(BBAlternateSpellbooks).?("yes").|("no").hl + ") <span class='pointer' onclick='event.stopPropagation(); onExternalClick(\"BBAlternateSpellbooks\")'>?</span>")) ++
                    (factions.has(AN))
                        .$("Variants" -> ("" + AN + " Alternate Spellbooks (" + setup.get(ANAlternateSpellbooks).?("yes").|("no").hl + ") <span class='pointer' onclick='event.stopPropagation(); onExternalClick(\"ANAlternateSpellbooks\")'>?</span>")) ++
                    (factions.has(TI))
                        .$("Variants" -> ("" + TI + " No Fiend at Setup without High Priests (" + setup.get(TINoFiendWithoutHighPriests).?("yes").|("no").hl + ") <span class='pointer' onclick='event.stopPropagation(); onExternalClick(\"TINoFiendWithoutHighPriests\")'>?</span>")) ++
                    ((currentMap(setup) == MapChoice.Primeval))
                        .$("Variants" -> ("Glaciers (" + setup.get(PrimevalNoGlaciers).?("no").|("yes").hl + ")")) ++
                    mapMenuRows(setup) ++
                    $("Options" -> ("Dice rolls (" + setup.dice.?("auto").|("manual").hl + ")")) ++
                    $("Options" -> ("Elder Signs (" + setup.es.?("auto").|("manual").hl + ")")) ++
                    $("Options" -> ("Forced moves (" + setup.confirm.?("confirm").|("perform").hl + ")")) ++
                    $("Done" -> "Start game".styled("power")),
                    nn => {
                        var n = nn
                        if (n >= 0 && n < factions.num) {
                            setup.difficulty += factions(n) -> $(Human, Easy, Normal, Human).dropWhile(_ != setup.difficulty(factions(n))).drop(1).head
                            setupQuestions()
                        }
                        n -= factions.num
                        if (n >= 0 && n < seatings.num) {
                            setup.seating = seatings(n)
                            setupQuestions()
                        }
                        n -= seatings.num
                        if (n == 0) {
                            setup.toggle(GateDiplomacy)
                            setupQuestions()
                        }
                        n -= 1
                        if (n == 0) {
                            setup.toggle(AsyncActions)
                            setupQuestions()
                        }
                        n -= 1
                        if (n == 0) {
                            setup.toggle(HighPriests)
                            setupQuestions()
                        }
                        n -= 1
                        if (n == 0) {
                            setup.toggle(NeutralSpellbooks)
                            setupQuestions()
                        }
                        n -= 1
                        if (n == 0) {
                            setup.toggle(NeutralMonsters)

                            if (setup.options.has(NeutralMonsters))
                                setup.options ++= $(UseDimensionalShamblers, UseElderThing, UseGhast, UseAlbinoPenguins, UseGnorri, UseGug, UseInsectsFromShaggai, UseLengSpider, UseMoonbeast, UseSatyr, UseServitor, UseShantak, UseStarVampire, UseVoonith)
                            else
                                setup.options = setup.options.notOf[NeutralMonsterOption]

                            setupQuestions()
                        }
                        if (setup.options.has(NeutralMonsters)) {
                            // Monsters (alphabetical): DimensionalShambler, ElderThing, Ghast, AlbinoPenguins, AsteroidCat, CatFromMercury, CatFromVenus, Gnorri, Gug, InsectsFromShaggai, LengSpider, Moonbeast, Satyr, Servitor, Shantak, StarVampire, Voonith
                            n -= 1; if (n == 0) { setup.toggle(UseDimensionalShamblers); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseElderThing); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseGhast); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseAlbinoPenguins); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseAsteroidCat); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseCatFromMercury); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseCatFromVenus); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseGnorri); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseGug); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseInsectsFromShaggai); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseLengSpider); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseMoonbeast); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseSatyr); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseServitor); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseShantak); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseStarVampire); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseVoonith); setupQuestions() }
                        }
                        n -= 1
                        if (n == 0) {
                            setup.toggle(NeutralTerrors)
                            if (setup.options.has(NeutralTerrors))
                                setup.options ++= $(UseBrownJenkin, UseCatFromNeptune, UseDhole, UseElderShoggoth, UseGreatRaceOfYith, UseHoundOfTindalos, UseJuniorWhateley, UseQuachilUttaus, UseShadowPharaoh)
                            else
                                setup.options = setup.options.notOf[NeutralTerrorOption]
                            setupQuestions()
                        }
                        if (setup.options.has(NeutralTerrors)) {
                            // Terrors (alphabetical): BrownJenkin, CatFromNeptune, Dhole, ElderShoggoth, GreatRaceOfYith, HoundOfTindalos, QuachilUttaus, ShadowPharaoh
                            n -= 1; if (n == 0) { setup.toggle(UseBrownJenkin); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseCatFromNeptune); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseDhole); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseElderShoggoth); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseGreatRaceOfYith); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseHoundOfTindalos); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseJuniorWhateley); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseQuachilUttaus); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseShadowPharaoh); setupQuestions() }
                        }
                        n -= 1
                        if (n == 0) {
                            setup.toggle(IGOOs)

                            if (setup.options.has(IGOOs))
                                setup.options ++= $(UseAbhoth, UseAtlachNacha, UseAzathothIGOO, UseBokrug, UseByatis, UseCthugha, UseDaoloth, UseDireYogSothoth, UseFatherDagon, UseGhatanotoaIGOO, UseGlaakiIGOO, UseHagargRyonis, UseMotherHydra, UseNyogtha, UseBloatedWoman, UseTulzscha, UseYgolonac, UseYig)
                            else
                                setup.options = setup.options.notOf[IGOOOption]

                            setupQuestions()
                        }
                        if (setup.options.has(IGOOs)) {
                            // iGOOs (alphabetical): Abhoth, Atlach-Nacha, Azathoth, Bokrug, Byatis, Cthugha, Daoloth, Father Dagon, Ghatanothoa, Gla'aki, Hagarg Ryonis, Mother Hydra, Nyogtha, The Bloated Woman, Tulzscha, Y'Golonac, Yig
                            n -= 1; if (n == 0) { setup.toggle(UseAbhoth); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseAtlachNacha); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseAzathothIGOO); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseBokrug); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseByatis); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseCthugha); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseDaoloth); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseDireYogSothoth); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseFatherDagon); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseGhatanotoaIGOO); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseGlaakiIGOO); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseHagargRyonis); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseMotherHydra); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseNyogtha); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseBloatedWoman); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseTulzscha); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseYgolonac); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseYig); setupQuestions() }
                        }
                        n -= 1
                        if (n == 0) {
                            setup.toggle(WhateleyClan)
                            if (setup.options.has(WhateleyClan))
                                setup.options ++= $(UseLaviniaWhateley, UseWilburWhateley, UseWizardWhateley)
                            else
                                setup.options = setup.options.notOf[WhateleyClanOption]
                            setupQuestions()
                        }
                        if (setup.options.has(WhateleyClan)) {
                            // Whateley Clan (alphabetical): Junior, Lavinia, Wilbur, Wizard
                            n -= 1; if (n == 0) { setup.toggle(UseLaviniaWhateley); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseWilburWhateley); setupQuestions() }
                            n -= 1; if (n == 0) { setup.toggle(UseWizardWhateley); setupQuestions() }
                        }
                        if (factions.has(SL) && factions.has(WW)) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(IceAgeAffectsLethargy)
                                setupQuestions()
                            }
                        }
                        if (factions.has(OW) && factions.num == 4) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(Opener4P10Gates)
                                setupQuestions()
                            }
                        }
                        if (factions.has(OW)) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(OpenerCheapMutants)
                                setupQuestions()
                            }
                        }
                        if (factions.has(OW)) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(OpenerYogCurseDie)
                                setupQuestions()
                            }
                        }
                        if (factions.has(SL)) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(DemandTsathoggua)
                                setupQuestions()
                            }
                        }
                        if (factions.has(SL)) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(SleeperEasierSBR)
                                setupQuestions()
                            }
                        }
                        if (factions.has(SL)) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(SleeperEnergyNexusPreBattle)
                                setupQuestions()
                            }
                        }
                        if (factions.has(DS)) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(DSAlternateSpellbooks)
                                setupQuestions()
                            }
                        }
                        if (factions.has(BB)) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(BBAlternateSpellbooks)
                                setupQuestions()
                            }
                        }
                        if (factions.has(AN)) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(ANAlternateSpellbooks)
                                setupQuestions()
                            }
                        }
                        if (factions.has(TI)) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(TINoFiendWithoutHighPriests)
                                setupQuestions()
                            }
                        }
                        if ((currentMap(setup) == MapChoice.Primeval)) {
                            n -= 1
                            if (n == 0) {
                                setup.toggle(PrimevalNoGlaciers)
                                setupQuestions()
                            }
                        }
                        n -= 1
                        if (n == 0) {
                            // Map row (the drop-downs are wired in wireMapMenu)
                            setupQuestions()
                        }
                        n -= 1
                        if (n == 0) {
                            setup.dice = !setup.dice
                            setupQuestions()
                        }
                        n -= 1
                        if (n == 0) {
                            setup.es = !setup.es
                            setupQuestions()
                        }
                        n -= 1
                        if (n == 0) {
                            setup.confirm = !setup.confirm
                            setupQuestions()
                        }
                        n -= 1
                        if (n == 0) {
                            // §1.1 / §2.0a / §3.1.1: BB cannot be played 2-player vs CC.
                            // CC's capture-from-BB Spellbook requirement is unsatisfiable in that matchup,
                            // so the matchup is barred outright. Gate sits before any game state init.
                            if (factions.num == 2 && factions.has(BB) && factions.has(CC)) {
                                log(BB.full + " cannot be played 2-player vs " + CC.full)
                                setupQuestions()
                            }
                            else
                                startGame(setup)
                        }
                    }
                )

                wireMapMenu(setup, () => setupQuestions())
            }

            setupQuestions()
            askTop()
        }

        // Master faction list — drives existing faction picker, replay parsing, and expansion dispatch order.
        // Order: GC, CC, BG, YS, SL, WW, OW, TT, AN, DS, TS, FB, BB
        // Faceless Blight (FBE): Homebrew faction appended (§3.13.1)
        // Xyrious Storm (XSS): Homebrew faction appended
        // Fleshmason (FM), Permeation (PRM), Tribulation (DGT): Designer factions appended
        val allFactions = $(GC, CC, BG, YS, SL, WW, OW, TT, AN, DS, TS, FB, BB, DC, FBE, XSS, TB, CS, TI, FM, PRM, DGT, SW, TRB)

        // Alt picker display order (may differ from allFactions).
        // Full canonical order: GC, CC, BG, YS, OW, SL, WW, TT, AN, DS, BB, BB-alt, TS, FB, DC.
        //
        // [2026-06-02] §3.13.3: a SECOND BB entry sits at picker position 12,
        // immediately after standard BB. Picking it auto-toggles
        // BBAlternateSpellbooks (Catabolism→Syzygy, Ailurophobia→Carnivore) on
        // the resulting setup. Standard BB and BB-alt resolve to the same
        // Faction (BB), so picking either one blocks both for every other
        // player — you cannot have both BB and the BB variant in the same
        // game. Picker entries are modelled as (Faction, alt : Boolean) so the
        // BB-alt entry can show the homebrew glyph (bb-glyph-hb) while still
        // building setup.factions as a plain $[Faction].
        case class PickerEntry(faction : Faction, alt : Boolean) {
            def short : String = if (alt) faction.short + "-alt" else faction.short
            def label : String = if (alt) faction.full + " (alt SBs)" else faction.full
        }
        // [2026-06-06] DC (Defilers Court) appended to the END of the alt
        // picker. Click handler / selection flow are reused as-is via the
        // standard PickerEntry pipeline — glyphSrc resolves to dc-glyph.webp
        // from DC.short.toLowerCase, matching every other faction.
        // Faceless Blight (FBE): Homebrew faction appended to the alt picker (§3.13.1)
        // The Invasion (TI): appended to the alt picker per Implementation Guide §2.9/§3
        // Fleshmason (FM), Permeation (PRM), Tribulation (DGT): Designer factions appended
        val altPickerFactions = $(GC, CC, BG, YS, OW, SL, WW, TT, AN, DS, BB, TS, FB, DC, FBE, XSS, TB, CS, TI, FM, PRM, DGT, SW, TRB)
        // [2026-07-23] §3.13.5: OW / SL / DS each get a SECOND ("alt") entry
        // immediately after their standard entry, matching the AN and BB alt
        // entries added earlier. Picking an alt entry auto-flips that
        // faction's variant option bundle on the resulting setup (see the
        // per-faction blocks in startSetup / startOnlineSetup). Standard and
        // alt collapse to the same Faction for the locking/matching logic, so
        // picking either form blocks BOTH for every other player.
        val altPickerEntries : $[PickerEntry] =
            altPickerFactions./(f => PickerEntry(f, false)).flatMap {
                // Insert the alt entry immediately after each faction that has one.
                case e if e.faction == OW => $(e, PickerEntry(OW, true))
                case e if e.faction == SL => $(e, PickerEntry(SL, true))
                case e if e.faction == AN => $(e, PickerEntry(AN, true))
                case e if e.faction == DS => $(e, PickerEntry(DS, true))
                case e if e.faction == BB => $(e, PickerEntry(BB, true))
                case e                    => $(e)
            }

        // [2026-10-12] Built-in stability map for faction filtering in the alt picker.
        // Factions in the main build = stable; designer factions = alpha; homebrew-only = beta.
        // This map is merged with the live designer endpoint on page load.
        val builtInStability : Map[String, String] = Map(
            // Main build factions (stable)
            "GC" -> "stable", "CC" -> "stable", "BG" -> "stable", "YS" -> "stable",
            "OW" -> "stable", "SL" -> "stable", "WW" -> "stable", "TT" -> "stable",
            "AN" -> "stable", "DS" -> "stable", "BB" -> "stable", "TS" -> "stable", "FB" -> "stable",
            // Homebrew factions with explicit stability levels
            "TI" -> "alpha",   // The Invasion
            "CS" -> "beta",    // Colour Out of Space
            "TB" -> "stable",  // The Burrowers Beneath (owner: has a functional bot, 2026-11-19)
            "FBE" -> "beta",   // Faceless Blight
            // Designer factions (alpha)
            "FM" -> "alpha",   // Fleshmason
            "PRM" -> "alpha",  // Permeation
            "DGT" -> "alpha",  // Tribulation
            "TRB" -> "alpha",  // Tribulation v16 (unrelated designer faction)
            "XSS" -> "alpha",  // Xothic Starspawn
            "SW" -> "alpha",   // Sphinx Worshippers
            // Homebrew-only factions (beta pending owner confirmation)
            "DC" -> "stable"   // Defilers Court
        )

        // [2026-10-19] Bot-functionality tag, independent of (but derived from)
        // stability: only stable factions have a working bot. Among the stable
        // factions, TT (Tcho-Tcho), BB (Bubastis, standard and alt), and DC
        // (Defilers Court) still have no working bot. Exposed as a plain
        // Set + helper (not nested inside altFactionPicker) so it can be reused
        // by Quick Game's bot-opponent filter, and the same tag is mirrored in
        // the Main build (which only ships stable factions, so the stability
        // half of the check is a no-op there).
        val nonFunctionalBotFactions : Set[String] = Set("TT", "BB", "DC")
        def hasWorkingBot(short : String) : Boolean =
            builtInStability.getOrElse(short, "stable") == "stable" && !nonFunctionalBotFactions.contains(short)

        // [2026-05-23] MNU alt faction picker. Replaces the combinations dropdown
        // for users who want to: (a) lock specific factions onto specific player
        // slots and/or limit which factions are eligible per slot before
        // randomizing, (b) name the players, (c) randomize seating order.
        // After Generate → Continue, the resulting `factions` list (already in
        // the desired seating order) is fed to startSetup, which builds the
        // standard Setup object and proceeds to the normal player-order +
        // game-flags + start flow.
        def altFactionPicker(pn : Int, onContinue : ($[Faction], Boolean, Boolean) => Unit = (fs, bbAlt, anAlt) => startSetup(fs, bbAlt, anAlt)) {
            clear(actionDiv)
            // Inject the alt-picker stylesheet once per page load — keyed by id
            // so subsequent picker entries don't duplicate it.
            if (dom.document.getElementById("alt-picker-style") == null) {
                val style = dom.document.createElement("style").asInstanceOf[html.Style]
                style.id = "alt-picker-style"
                style.innerHTML = """
                    @media (max-width: 720px) {
                        .alt-picker-cb-wrap { flex-basis: 100% !important; }
                    }
                """
                dom.document.head.appendChild(style)
            }
            val playerNames = scala.collection.mutable.ArrayBuffer.fill(pn)("")
            for (i <- 0 until pn) playerNames(i) = "Player " + (i + 1)

            // [2026-10-12] Stability filter state: which levels are currently enabled.
            // By default stable + alpha + beta are checked (so designer and tested-beta factions show).
            var enabledStability = scala.collection.mutable.Set[String]("stable", "alpha", "beta")

            // [2026-10-12] Category filter state: Official, Variants, Homebrews.
            // By default all three are enabled.
            var enabledCategory = scala.collection.mutable.Set[String]("official", "variants", "homebrews")

            // [2026-10-19] Bot-status filter state: Has working bot / Non functional bot.
            // By default both are enabled.
            var enabledBotStatus = scala.collection.mutable.Set[String]("working", "nonworking")

            // [2026-10-12] Merged stability map: built-in + designer endpoint.
            // Start with the built-in map; will be merged with designer API on fetch.
            val stabilityMap = scala.collection.mutable.Map[String, String]() ++ builtInStability

            // [2026-10-12] Designer-built factions: populated from fetched endpoint.
            // Separate from stabilityMap so getCategory can distinguish designer factions
            // from built-in official ones.
            val designerAcronyms = scala.collection.mutable.Set[String]()
            val fallbackDesignerAcronyms = Set("FM", "PRM", "DGT", "XSS", "SW", "TRB")

            // [2026-10-12] Rerender callback: set once render() exists, called after XHR loads.
            var rerender : () => Unit = () => ()

            // [2026-10-12] Fetch designer stability endpoint and merge into stabilityMap.
            // Timeout after 3s; on failure or timeout use only the built-in map.
            // Must not block or break the UI — fetch runs async, render proceeds immediately.
            val xhr = new org.scalajs.dom.XMLHttpRequest()
            xhr.open("GET", "/designer/api/public/stability", true)
            xhr.timeout = 3000  // 3-second timeout
            xhr.onload = (_) => {
                if (xhr.status == 200) {
                    try {
                        // Parse JSON response: {"<ACRONYM>": "alpha"|"beta"|"stable", ...}
                        val json = scala.scalajs.js.JSON.parse(xhr.responseText).asInstanceOf[scala.scalajs.js.Dictionary[String]]
                        json.foreach { case (k, v) =>
                            stabilityMap(k) = v
                            designerAcronyms += k
                        }
                        rerender()  // Redraw picker if still on screen
                    } catch {
                        case _ : Throwable => // Ignore parse errors, use built-in map
                    }
                }
            }
            xhr.onerror = (_) => { /* Ignore fetch errors, use built-in map */ }
            xhr.ontimeout = (_) => { /* Ignore timeout, use built-in map */ }
            xhr.send()
            // [2026-06-02] §3.13.3: per-player checkbox state is now keyed on
            // PickerEntry, not Faction. Two entries (BB and BB-alt) collapse
            // to the same Faction (BB) for the matching constraint, so picking
            // either form blocks both for every other player.
            val enabledEntries = scala.collection.mutable.ArrayBuffer.fill(pn)(scala.collection.mutable.Set[PickerEntry]())
            for (i <- 0 until pn) altPickerEntries.foreach(e => enabledEntries(i) += e)
            // Helper: which Factions does this player still consider eligible
            // (BB-standard and BB-alt both contribute Faction = BB).
            def enabledFactionsFor(i : Int) : Set[Faction] = enabledEntries(i).iterator.map(_.faction).toSet
            var randomizeOrder = false

            // [2026-05-31] Random Neutrals: optional random subset of Monsters /
            // Terrors / iGOOs to include in the game. Each category has an
            // enable checkbox and a count; on Continue we shuffle that
            // category's Use* option list, take the first N, add the umbrella
            // option (NeutralMonsters / NeutralTerrors / IGOOs) + the picked
            // Use* options to setup.options.
            val randMonsterPool : $[GameOption] = $(
                UseDimensionalShamblers, UseElderThing, UseGhast, UseAlbinoPenguins,
                UseGnorri, UseGug, UseInsectsFromShaggai, UseLengSpider, UseMoonbeast,
                UseSatyr, UseServitor, UseShantak, UseStarVampire, UseVoonith
            )
            val randTerrorPool : $[GameOption] = $(
                UseBrownJenkin, UseDhole, UseElderShoggoth, UseGreatRaceOfYith,
                UseHoundOfTindalos, UseJuniorWhateley, UseQuachilUttaus, UseShadowPharaoh
            )
            val randIGOOPool : $[GameOption] = $(
                UseAbhoth, UseAtlachNacha, UseAzathothIGOO, UseBokrug, UseByatis,
                UseCthugha, UseDaoloth, UseDireYogSothoth, UseFatherDagon, UseGhatanotoaIGOO,
                UseGlaakiIGOO, UseMotherHydra, UseNyogtha, UseBloatedWoman,
                UseTulzscha, UseYgolonac, UseYig
            )
            // Dunwich Horror — Neutral Cultists (Whateley Clan), alphabetical.
            // Something About Cats task — Junior Whateley (a Terror) now lives in the Terror pool above.
            val randWhateleyPool : $[GameOption] = $(
                UseLaviniaWhateley, UseWilburWhateley, UseWizardWhateley
            )
            var randMonsters = false
            var randTerrors = false
            var randIGOOs = false
            var randWhateleys = false
            // [2026-06-03] Auto-populate count fields based on player count
            // (pn). Previously hard-coded as 4/2/4 regardless of pn, which the
            // user noticed for pn=3 (got 4/4/2 — first two categories at 4,
            // third at 2 from the iGOO default the user remembered backwards).
            // [2026-06-07] Terrors default updated from max(1, pn-1) to pn so
            // all three categories match the player count (per user spec).
            // New formula:
            //   Monsters: pn       (one fresh monster per player)
            //   Terrors:  pn       (one fresh terror per player)
            //   iGOOs:    pn       (one fresh iGOO per player)
            // Floor at 1 so a 1-player setup still has a runnable default;
            // pool-cap clamping happens at Generate time, not here.
            var randMonsterCount = math.max(1, pn)
            var randTerrorCount = math.max(1, pn)
            var randIGOOCount = math.max(1, pn)
            var randWhateleyCount = math.max(1, pn)

            // [2026-05-23] Per user: HIDE the other screen sections (map halves,
            // faction status panels, game log) for the duration of the alt
            // picker flow. Save their display values + the action panel's
            // outer container so they can be restored when the picker exits
            // (cancel / continue / back).
            val sectionsToHide = $("map-west", "map-east", "log", "status-1", "status-2", "status-3", "status-4", "status-5")
            val savedDisplays = scala.collection.mutable.Map[String, String]()
            val actionOuter = actionDiv.parentNode.parentNode.asInstanceOf[html.Element]
            val savedActionOuter = actionOuter.style.cssText
            def hideOtherSections() {
                sectionsToHide.foreach { id =>
                    val el = dom.document.getElementById(id)
                    if (el != null) {
                        val outer = el.parentNode.parentNode.asInstanceOf[html.Element]
                        savedDisplays(id) = outer.style.display
                        outer.style.display = "none"
                    }
                }
                // Expand action panel to fill the screen for the picker UI.
                actionOuter.style.cssText =
                    "position:absolute; left:0; top:0; width:100vw; height:100vh; " +
                    "left:0dvw; top:0dvh; width:100dvw; height:100dvh; background:#0d1117; z-index:100;"
            }
            def restoreOtherSections() {
                sectionsToHide.foreach { id =>
                    val el = dom.document.getElementById(id)
                    if (el != null) {
                        val outer = el.parentNode.parentNode.asInstanceOf[html.Element]
                        outer.style.display = savedDisplays.getOrElse(id, "")
                    }
                }
                actionOuter.style.cssText = savedActionOuter
            }
            hideOtherSections()

            val root = dom.document.createElement("div").asInstanceOf[html.Div]
            root.style.cssText =
                "padding:14px 16px; max-width:100%; box-sizing:border-box; height:100%; overflow-y:auto;" +
                "font-family:-apple-system,BlinkMacSystemFont,'Helvetica Neue',Arial,sans-serif;" +
                "color:#e6edf3;"

            // ── Lock logic + feasibility ─────────────────────────────────────
            // A faction is "locked-to" a player iff that player has exactly one
            // checked faction. Locked factions are forcibly disabled in every
            // OTHER player's row (greyed-out, can't be checked even if the user
            // tries). Cascade: when greying-out reduces another player's set
            // to size 1, THAT becomes a lock too. We recompute the lock map on
            // every render so the UI always reflects the current cascade.
            def computeLocks() : Map[Faction, Int] = {
                // Repeat until stable.
                val effective = scala.collection.mutable.ArrayBuffer[scala.collection.mutable.Set[Faction]]()
                for (i <- 0 until pn) effective += scala.collection.mutable.Set[Faction]() ++ enabledFactionsFor(i)
                var locked : Map[Faction, Int] = Map()
                var changed = true
                while (changed) {
                    changed = false
                    for (i <- 0 until pn) {
                        val pool = effective(i) -- locked.keySet
                        if (pool.size == 1 && !locked.values.toSet.contains(i)) {
                            val f = pool.head
                            if (!locked.contains(f)) {
                                locked = locked + (f -> i)
                                changed = true
                            }
                        }
                    }
                }
                locked
            }

            // Hall's theorem via brute-force bipartite matching: does any
            // complete assignment of distinct factions to all players exist
            // under the current enabled sets? Players × factions are small.
            def isFeasible() : Boolean = {
                def search(remaining : List[Int], used : Set[Faction]) : Boolean = remaining match {
                    case Nil => true
                    case _ =>
                        // Pick the most-constrained player first for efficiency.
                        val p = remaining.minBy(i => (enabledFactionsFor(i) -- used).size)
                        val pool = (enabledFactionsFor(p) -- used).toList
                        if (pool.isEmpty) false
                        else pool.exists(f => search(remaining.filterNot(_ == p), used + f))
                }
                search((0 until pn).toList, Set.empty)
            }

            // For Generate: assign factions, processing players with FEWEST
            // eligible factions first (per user direction).
            def generateAssignment() : |[$[Faction]] = {
                val locked = computeLocks()
                // Players whose faction is forced by lock get it immediately.
                val assignment = scala.collection.mutable.Map[Int, Faction]()
                locked.foreach { case (f, i) => assignment(i) = f }

                val remaining = (0 until pn).toList.filterNot(assignment.contains)
                val usedFactions = scala.collection.mutable.Set[Faction]() ++ assignment.values

                // Backtrack to find ANY valid completion; randomize at each
                // branch so different runs produce different lineups.
                def backtrack(rem : List[Int]) : Boolean = rem match {
                    case Nil => true
                    case _ =>
                        val p = rem.minBy(i => (enabledFactionsFor(i) -- usedFactions -- locked.keySet).size)
                        val pool = (enabledFactionsFor(p).toList.diff(locked.keySet.toList).diff(usedFactions.toList))
                        if (pool.isEmpty) false
                        else {
                            val shuffled = scala.util.Random.shuffle(pool)
                            shuffled.find { f =>
                                usedFactions += f
                                assignment(p) = f
                                val ok = backtrack(rem.filterNot(_ == p))
                                if (!ok) { usedFactions -= f; assignment -= p }
                                ok
                            }.isDefined
                        }
                }
                if (!backtrack(remaining)) None
                else |((0 until pn).toList.map(assignment))
            }

            // [2026-06-02] §3.13.3: figure out whether the resulting setup
            // should have BBAlternateSpellbooks pre-toggled. If the player who
            // ended up with BB had their BB-alt entry checked AND not their
            // standard BB entry, they specifically picked the homebrew
            // variant — set the flag. If both forms were checked we default
            // to standard BB (the unambiguous case wins).
            def bbAltForAssignment(picked : $[Faction]) : Boolean = {
                val bbIdx = picked.indexOf(BB)
                if (bbIdx < 0) false
                else {
                    val player = bbIdx
                    val wantsAlt      = enabledEntries(player).exists(e => e.faction == BB && e.alt)
                    val wantsStandard = enabledEntries(player).exists(e => e.faction == BB && !e.alt)
                    wantsAlt && !wantsStandard
                }
            }

            def anAltForAssignment(picked : $[Faction]) : Boolean = {
                val anIdx = picked.indexOf(AN)
                if (anIdx < 0) false
                else {
                    val player = anIdx
                    val wantsAlt      = enabledEntries(player).exists(e => e.faction == AN && e.alt)
                    val wantsStandard = enabledEntries(player).exists(e => e.faction == AN && !e.alt)
                    wantsAlt && !wantsStandard
                }
            }

            // [2026-07-23] §3.13.5: generalized alt-detection for the three
            // NEW alt entries (OW / SL / DS). Same rule as bbAlt/anAlt above:
            // the player who ended up with the faction chose the alt form iff
            // their alt entry was checked and their standard entry was NOT.
            // Returns the set of factions whose variant bundle should be
            // pre-toggled on the resulting setup.
            def altSetForAssignment(picked : $[Faction]) : Set[Faction] = {
                $(OW, SL, DS).toList.filter { f =>
                    val idx = picked.indexOf(f)
                    idx >= 0 &&
                    enabledEntries(idx).exists(e => e.faction == f && e.alt) &&
                    !enabledEntries(idx).exists(e => e.faction == f && !e.alt)
                }.toSet
            }

            def glyphSrc(f : Faction) : String =
                "webp/images/" + f.short.toLowerCase + "-glyph.webp"
            // [2026-06-02] §3.13.3 / §3.13.4: BB-alt picker entry uses the
            // homebrew glyph (bb-glyph-hb) so users can tell the two BB rows
            // apart at a glance. Standard BB keeps the regular glyph. Other
            // entries fall through to the by-Faction glyph.
            // [2026-07-23] §3.13.5: every alt picker entry shows the whited-out
            // "-glyph-hb" version so users can tell the two rows for a faction
            // apart at a glance. These whited glyphs are ONLY used in the
            // picker; once the game starts the normal colored glyph is used.
            def entryGlyphSrc(e : PickerEntry) : String =
                if (e.alt && (e.faction == OW || e.faction == SL || e.faction == AN || e.faction == DS || e.faction == BB || e.faction == CS))
                    "webp/images/" + e.faction.short.toLowerCase + "-glyph-hb.webp"
                else glyphSrc(e.faction)

            // [2026-10-12] Get stability level for a picker entry (defaults to "stable" if unknown).
            def getStability(e : PickerEntry) : String =
                stabilityMap.getOrElse(e.faction.short, "stable")

            // [2026-10-12] Categorize a picker entry as "official", "variants", or "homebrews".
            // Base factions (GC/CC/BG/YS) are "official" unless it's an alt entry.
            // Designer-built factions (from designerAcronyms + fallback, not GC/CC/BG/YS)
            // plus TS/FB/DC/CS/FBE/TB are "homebrews" (user 2026-10-12: TB is homebrew-only).
            // Alt entries where the base faction is NOT a homebrew are "variants".
            // Alt entries where the base faction IS a homebrew are "homebrews".
            // Official factions (per owner) are all of the rest (includes TI).
            def getCategory(e : PickerEntry) : String = {
                val baseFactions = Set("GC", "CC", "BG", "YS")
                val homebrewOnlyFactions = Set("TS", "FB", "DC", "CS", "FBE", "TB", "FM", "PRM", "DGT", "SW", "TRB")
                val designerBuilt = (designerAcronyms.toSet ++ fallbackDesignerAcronyms) -- baseFactions
                val allHomebrews = homebrewOnlyFactions ++ designerBuilt
                val isHomebrew = allHomebrews.contains(e.faction.short)
                if (e.alt) {
                    if (isHomebrew) "homebrews" else "variants"
                } else {
                    if (isHomebrew) "homebrews" else "official"
                }
            }

            // [2026-10-19] Tag a picker entry by bot functionality: "working" or
            // "nonworking". Uses live getStability (merges the designer endpoint)
            // rather than only the static nonFunctionalBotFactions check, so a
            // faction promoted/demoted via the designer stability endpoint picks
            // up the right bot tag too.
            def getBotStatus(e : PickerEntry) : String =
                if (getStability(e) == "stable" && !nonFunctionalBotFactions.contains(e.faction.short)) "working" else "nonworking"

            // [2026-10-12] Filter picker entries by enabled stability levels and categories.
            // [2026-10-19] Also filter by enabled bot-status.
            def visibleEntries() : $[PickerEntry] =
                altPickerEntries.filter(e =>
                    enabledStability.contains(getStability(e)) &&
                    enabledCategory.contains(getCategory(e)) &&
                    enabledBotStatus.contains(getBotStatus(e))
                )

            // [2026-10-12] Shared helper for filter toggle: remove hidden entries,
            // add newly visible ones (respecting locks).
            def updateEnabledEntries(newChecked : Boolean) {
                val visible = visibleEntries().toSet
                val locked = computeLocks()
                for (i <- 0 until pn) {
                    // Remove entries that are now hidden.
                    enabledEntries(i) --= enabledEntries(i).filterNot(visible.contains)
                    // Add newly visible entries (respecting locks).
                    if (newChecked) {
                        visible.foreach { e =>
                            if (!locked.contains(e.faction) || locked(e.faction) == i) {
                                enabledEntries(i) += e
                            }
                        }
                    }
                }
            }

            def render() {
                clear(root)
                val title = dom.document.createElement("div").asInstanceOf[html.Div]
                title.style.cssText = "font-size:14pt;font-weight:600;margin-bottom:8px;color:#fff;"
                title.innerHTML = "Choose factions included for random selection"
                root.appendChild(title)

                // [2026-10-12] Stability filter checkboxes: Stable, Beta, Alpha.
                // By default only Stable is checked. Unchecking a level hides those factions.
                val stabilityRow = dom.document.createElement("div").asInstanceOf[html.Div]
                stabilityRow.style.cssText = "display:flex;gap:16px;align-items:center;margin-bottom:12px;padding:6px 8px;background:#161b22;border:1px solid #30363d;border-radius:6px;"
                val stabilityLabel = dom.document.createElement("span").asInstanceOf[html.Span]
                stabilityLabel.style.cssText = "font-size:10.5pt;color:#8c95a0;font-weight:600;"
                stabilityLabel.innerHTML = "Stability:"
                stabilityRow.appendChild(stabilityLabel)

                def makeStabilityCb(level : String, label : String) {
                    val lbl = dom.document.createElement("label").asInstanceOf[html.Label]
                    lbl.style.cssText = "display:inline-flex;align-items:center;gap:4px;font-size:10pt;color:#e6edf3;cursor:pointer;"
                    val cb = dom.document.createElement("input").asInstanceOf[html.Input]
                    cb.`type` = "checkbox"
                    cb.checked = enabledStability.contains(level)
                    cb.style.cssText = "margin:0;cursor:pointer;"
                    lbl.onclick = (e : dom.MouseEvent) => {
                        e.preventDefault()
                        e.stopPropagation()
                        // [2026-10-12] Compute from state, not DOM (clicking the box itself
                        // toggles cb.checked before the bubbled label onclick runs).
                        val newChecked = !enabledStability.contains(level)
                        cb.checked = newChecked
                        if (newChecked) enabledStability += level else enabledStability -= level
                        updateEnabledEntries(newChecked)
                        render()
                    }
                    val text = dom.document.createElement("span").asInstanceOf[html.Span]
                    text.innerHTML = label
                    lbl.appendChild(cb)
                    lbl.appendChild(text)
                    stabilityRow.appendChild(lbl)
                }
                makeStabilityCb("stable", "Stable")
                makeStabilityCb("beta", "Tested / Beta")
                makeStabilityCb("alpha", "Untested / Alpha")
                root.appendChild(stabilityRow)

                // [2026-10-12] Category filter checkboxes: Official, Variants, Homebrews.
                // By default all three are checked. Unchecking a category hides those factions.
                val categoryRow = dom.document.createElement("div").asInstanceOf[html.Div]
                categoryRow.style.cssText = "display:flex;gap:16px;align-items:center;margin-bottom:12px;padding:6px 8px;background:#161b22;border:1px solid #30363d;border-radius:6px;"
                val categoryLabel = dom.document.createElement("span").asInstanceOf[html.Span]
                categoryLabel.style.cssText = "font-size:10.5pt;color:#8c95a0;font-weight:600;"
                categoryLabel.innerHTML = "Category:"
                categoryRow.appendChild(categoryLabel)

                def makeCategoryCb(category : String, label : String) {
                    val lbl = dom.document.createElement("label").asInstanceOf[html.Label]
                    lbl.style.cssText = "display:inline-flex;align-items:center;gap:4px;font-size:10pt;color:#e6edf3;cursor:pointer;"
                    val cb = dom.document.createElement("input").asInstanceOf[html.Input]
                    cb.`type` = "checkbox"
                    cb.checked = enabledCategory.contains(category)
                    cb.style.cssText = "margin:0;cursor:pointer;"
                    lbl.onclick = (e : dom.MouseEvent) => {
                        e.preventDefault()
                        e.stopPropagation()
                        // [2026-10-12] Compute from state, not DOM (clicking the box itself
                        // toggles cb.checked before the bubbled label onclick runs).
                        val newChecked = !enabledCategory.contains(category)
                        cb.checked = newChecked
                        if (newChecked) enabledCategory += category else enabledCategory -= category
                        updateEnabledEntries(newChecked)
                        render()
                    }
                    val text = dom.document.createElement("span").asInstanceOf[html.Span]
                    text.innerHTML = label
                    lbl.appendChild(cb)
                    lbl.appendChild(text)
                    categoryRow.appendChild(lbl)
                }
                makeCategoryCb("official", "Official")
                makeCategoryCb("variants", "Official Variants")
                makeCategoryCb("homebrews", "Homebrews")
                root.appendChild(categoryRow)

                // [2026-10-19] Bot-status filter checkboxes: Has working bot / Non functional bot.
                // By default both are checked. Unchecking one hides those factions.
                val botStatusRow = dom.document.createElement("div").asInstanceOf[html.Div]
                botStatusRow.style.cssText = "display:flex;gap:16px;align-items:center;margin-bottom:12px;padding:6px 8px;background:#161b22;border:1px solid #30363d;border-radius:6px;"
                val botStatusLabel = dom.document.createElement("span").asInstanceOf[html.Span]
                botStatusLabel.style.cssText = "font-size:10.5pt;color:#8c95a0;font-weight:600;"
                botStatusLabel.innerHTML = "Bot:"
                botStatusRow.appendChild(botStatusLabel)

                def makeBotStatusCb(status : String, label : String) {
                    val lbl = dom.document.createElement("label").asInstanceOf[html.Label]
                    lbl.style.cssText = "display:inline-flex;align-items:center;gap:4px;font-size:10pt;color:#e6edf3;cursor:pointer;"
                    val cb = dom.document.createElement("input").asInstanceOf[html.Input]
                    cb.`type` = "checkbox"
                    cb.checked = enabledBotStatus.contains(status)
                    cb.style.cssText = "margin:0;cursor:pointer;"
                    lbl.onclick = (e : dom.MouseEvent) => {
                        e.preventDefault()
                        e.stopPropagation()
                        // [2026-10-19] Compute from state, not DOM (clicking the box itself
                        // toggles cb.checked before the bubbled label onclick runs).
                        val newChecked = !enabledBotStatus.contains(status)
                        cb.checked = newChecked
                        if (newChecked) enabledBotStatus += status else enabledBotStatus -= status
                        updateEnabledEntries(newChecked)
                        render()
                    }
                    val text = dom.document.createElement("span").asInstanceOf[html.Span]
                    text.innerHTML = label
                    lbl.appendChild(cb)
                    lbl.appendChild(text)
                    botStatusRow.appendChild(lbl)
                }
                makeBotStatusCb("working", "Has working bot")
                makeBotStatusCb("nonworking", "Non functional bot")
                root.appendChild(botStatusRow)

                val help = dom.document.createElement("div").asInstanceOf[html.Div]
                help.style.cssText = "font-size:9.5pt;color:#8c95a0;margin-bottom:16px;"
                help.innerHTML = "Type each player's name. Uncheck factions you don't want that player to be eligible for. When a player has only ONE faction checked, that faction is reserved for them — it's auto-greyed-out in every other player's row."
                root.appendChild(help)

                val locked = computeLocks()
                val lockedFactions = locked.keySet
                val visible = visibleEntries()

                for (i <- 0 until pn) {
                    val row = dom.document.createElement("div").asInstanceOf[html.Div]
                    row.style.cssText =
                        "display:flex;flex-wrap:wrap;align-items:center;gap:6px 10px;" +
                        "padding:8px 6px;border-bottom:1px solid #2a2e36;margin-bottom:6px;"

                    val nameIn = dom.document.createElement("input").asInstanceOf[html.Input]
                    nameIn.`type` = "text"
                    nameIn.value = playerNames(i)
                    nameIn.style.cssText = "flex:0 0 140px;padding:5px 8px;background:#0d1117;border:1px solid #30363d;border-radius:5px;color:#e6edf3;font-family:inherit;font-size:10.5pt;"
                    nameIn.oninput = (_) => { playerNames(i) = nameIn.value }
                    row.appendChild(nameIn)

                    // [2026-05-23] Layout: the checkbox container has internal
                    // flex-wrap so individual checkboxes flow into multiple
                    // sub-rows when the container isn't wide enough. A media
                    // query on the .alt-picker-cb-wrap class (injected once via
                    // <style> below) forces flex-basis:100% at viewport widths
                    // < 720px, which drops the whole container beneath the name
                    // on narrow screens. On wider screens the container flows
                    // inline with the name and partial-wraps as needed.
                    val cbWrap = dom.document.createElement("div").asInstanceOf[html.Div]
                    cbWrap.className = "alt-picker-cb-wrap"
                    cbWrap.style.cssText = "display:flex;flex-wrap:wrap;align-items:center;gap:6px 10px;flex:1 1 auto;"

                    // "All" toggle for this row
                    val allLbl = dom.document.createElement("label").asInstanceOf[html.Label]
                    allLbl.style.cssText = "display:inline-flex;flex-direction:column;align-items:center;gap:2px;font-size:8.5pt;color:#8c95a0;"
                    val allCb = dom.document.createElement("input").asInstanceOf[html.Input]
                    allCb.`type` = "checkbox"
                    // [2026-10-12] "All" button checks only VISIBLE factions (those passing the stability filter).
                    // "Locked elsewhere" is a Faction-level concept (BB and BB-alt
                    // share Faction = BB; if BB is locked to another player, BOTH
                    // BB entries are blocked here).
                    val unlockableForThisPlayer = visible.filter(e => !lockedFactions.contains(e.faction) || locked(e.faction) == i)
                    allCb.checked = unlockableForThisPlayer.forall(enabledEntries(i).contains)
                    allCb.style.cssText = "margin:0;cursor:pointer;"
                    allLbl.appendChild(newDiv("", "All"))
                    allLbl.appendChild(allCb)
                    cbWrap.appendChild(allLbl)

                    val entryCbs = scala.collection.mutable.ArrayBuffer[(PickerEntry, html.Input)]()
                    visible.foreach { e =>
                        val lockedElsewhere = lockedFactions.contains(e.faction) && locked(e.faction) != i
                        val lbl = dom.document.createElement("label").asInstanceOf[html.Label]
                        lbl.style.cssText =
                            "display:inline-flex;flex-direction:column;align-items:center;gap:2px;font-size:8.5pt;color:#8c95a0;" +
                            (if (lockedElsewhere) "opacity:0.35;cursor:not-allowed;" else "")

                        // Glyph image instead of acronym text.
                        val glyph = dom.document.createElement("img").asInstanceOf[html.Image]
                        glyph.src = entryGlyphSrc(e)
                        glyph.alt = e.short
                        glyph.style.cssText = "width:32px;height:32px;object-fit:contain;"
                        glyph.title = e.label

                        val cb = dom.document.createElement("input").asInstanceOf[html.Input]
                        cb.`type` = "checkbox"
                        cb.checked = enabledEntries(i).contains(e) && !lockedElsewhere
                        cb.disabled = lockedElsewhere
                        cb.style.cssText = "margin:0;cursor:" + (if (lockedElsewhere) "not-allowed" else "pointer") + ";"
                        cb.onchange = (_) => {
                            if (cb.checked) enabledEntries(i) += e else enabledEntries(i) -= e
                            render()  // re-cascade
                        }
                        lbl.appendChild(glyph)
                        lbl.appendChild(cb)
                        cbWrap.appendChild(lbl)
                        entryCbs += ((e, cb))
                    }
                    allCb.onchange = (_) => {
                        // [2026-05-23] All-toggle has clean semantics now:
                        //   ON  → enabledEntries(i) = visible entries (passing stability filter)
                        //         minus those whose Faction is locked to OTHER players.
                        //   OFF → enabledEntries(i) = empty.
                        // [2026-10-12] Updated to check only visible entries.
                        // Never touches any other player's set.
                        enabledEntries(i).clear()
                        if (allCb.checked) {
                            visible.foreach { e =>
                                if (!lockedFactions.contains(e.faction) || locked(e.faction) == i)
                                    enabledEntries(i) += e
                            }
                        }
                        render()
                    }

                    row.appendChild(cbWrap)
                    root.appendChild(row)
                }

                // [2026-05-31] Random Neutrals section. Three checkbox+count
                // rows under a small heading, one each for Monsters / Terrors /
                // iGOOs. Validation per row:
                //   count <= 0        → forcibly un-check that category
                //   count >  pool     → red "all units picked, will not be random"
                //   count >= pool     → red "Only X units available, choose less"
                //                         + disable Continue (rnHardBlock)
                var rnHardBlock = false
                val rnHeading = dom.document.createElement("div").asInstanceOf[html.Div]
                rnHeading.style.cssText = "margin-top:14px;font-size:12pt;font-weight:600;color:#fff;border-top:1px solid #2a2e36;padding-top:10px;"
                rnHeading.innerHTML = "Random Neutrals"
                root.appendChild(rnHeading)

                def renderRandRow(
                    label : String,
                    poolSize : Int,
                    getEnabled : () => Boolean,
                    setEnabled : Boolean => Unit,
                    getCount : () => Int,
                    setCount : Int => Unit
                ) {
                    val r = dom.document.createElement("div").asInstanceOf[html.Div]
                    r.style.cssText = "padding:6px 6px;display:flex;align-items:center;gap:8px;flex-wrap:wrap;"
                    val cb = dom.document.createElement("input").asInstanceOf[html.Input]
                    cb.`type` = "checkbox"
                    cb.checked = getEnabled()
                    cb.style.cssText = "margin:0;cursor:pointer;"
                    val lbl = dom.document.createElement("label").asInstanceOf[html.Label]
                    lbl.style.cssText = "color:#e6edf3;font-size:10.5pt;cursor:pointer;"
                    lbl.innerHTML = label + " (from " + poolSize + " total)"
                    lbl.onclick = (_) => { cb.checked = !cb.checked; setEnabled(cb.checked); render() }
                    cb.onchange = (_) => { setEnabled(cb.checked); render() }

                    // [2026-06-03] Stepper control replaces the previous
                    // free-text number input. Why: a free-text <input
                    // type="number"> here triggered render() on every
                    // keystroke (oninput), which clears `root` and rebuilds
                    // it — so the input lost focus after every digit. The
                    // user perceived this as "the page steals focus back to
                    // the canvas." Switching to explicit ▼ / ▲ buttons
                    // eliminates the typing path entirely: clicks don't
                    // need the input to retain focus, and there is no
                    // canvas-vs-input focus race. The value readout in the
                    // middle is a non-interactive <span>, not an editable
                    // input, so there's nothing left to steal focus from.
                    val stepWrap = dom.document.createElement("div").asInstanceOf[html.Div]
                    stepWrap.style.cssText = "display:inline-flex;align-items:center;gap:0;border:1px solid #30363d;border-radius:5px;background:#0d1117;overflow:hidden;"

                    val btnStyle =
                        "padding:4px 10px;background:#161b22;color:#e6edf3;border:none;" +
                        "cursor:pointer;font-family:inherit;font-size:11pt;font-weight:600;" +
                        "user-select:none;line-height:1;"

                    val downBtn = dom.document.createElement("button").asInstanceOf[html.Button]
                    downBtn.`type` = "button"
                    downBtn.innerHTML = "&#9660;"  // ▼
                    downBtn.style.cssText = btnStyle
                    downBtn.title = "Decrease"
                    downBtn.onclick = (_) => {
                        val n = math.max(0, getCount() - 1)
                        setCount(n)
                        if (n <= 0) setEnabled(false)
                        render()
                    }

                    val valSpan = dom.document.createElement("span").asInstanceOf[html.Span]
                    valSpan.style.cssText = "min-width:32px;padding:4px 8px;text-align:center;color:#e6edf3;font-family:inherit;font-size:10.5pt;background:#0d1117;border-left:1px solid #30363d;border-right:1px solid #30363d;"
                    valSpan.innerHTML = getCount().toString

                    val upBtn = dom.document.createElement("button").asInstanceOf[html.Button]
                    upBtn.`type` = "button"
                    upBtn.innerHTML = "&#9650;"  // ▲
                    upBtn.style.cssText = btnStyle
                    upBtn.title = "Increase"
                    upBtn.onclick = (_) => {
                        // Cap at poolSize — going over only produces a red
                        // warning, never useful values, so block at the
                        // ceiling for cleaner UX. Validation messages below
                        // still cover the legacy out-of-range cases (in case
                        // pn-derived defaults exceed the pool for very small
                        // pools).
                        val n = math.min(poolSize, getCount() + 1)
                        setCount(n)
                        render()
                    }

                    stepWrap.appendChild(downBtn)
                    stepWrap.appendChild(valSpan)
                    stepWrap.appendChild(upBtn)

                    r.appendChild(cb)
                    r.appendChild(lbl)
                    r.appendChild(stepWrap)
                    if (getEnabled()) {
                        val n = getCount()
                        if (n >= poolSize) {
                            val warn = dom.document.createElement("span").asInstanceOf[html.Span]
                            warn.style.cssText = "color:#f85149;font-size:10pt;font-weight:600;"
                            warn.innerHTML = "Only " + poolSize + " units available, choose a number less than " + poolSize
                            r.appendChild(warn)
                            rnHardBlock = true
                        }
                        else if (n > poolSize) {
                            val warn = dom.document.createElement("span").asInstanceOf[html.Span]
                            warn.style.cssText = "color:#f85149;font-size:10pt;font-weight:600;"
                            warn.innerHTML = "all units picked, will not be random"
                            r.appendChild(warn)
                        }
                    }
                    root.appendChild(r)
                }

                renderRandRow("Monsters", randMonsterPool.num,
                    () => randMonsters, v => randMonsters = v,
                    () => randMonsterCount, v => randMonsterCount = v)
                renderRandRow("Terrors", randTerrorPool.num,
                    () => randTerrors, v => randTerrors = v,
                    () => randTerrorCount, v => randTerrorCount = v)
                renderRandRow("iGOOs", randIGOOPool.num,
                    () => randIGOOs, v => randIGOOs = v,
                    () => randIGOOCount, v => randIGOOCount = v)
                renderRandRow("Neutral Cultists", randWhateleyPool.num,
                    () => randWhateleys, v => randWhateleys = v,
                    () => randWhateleyCount, v => randWhateleyCount = v)

                // Randomize-order row
                val rndRow = dom.document.createElement("div").asInstanceOf[html.Div]
                rndRow.style.cssText = "padding:10px 6px;display:flex;align-items:center;gap:8px;margin-top:6px;"
                val rndCb = dom.document.createElement("input").asInstanceOf[html.Input]
                rndCb.`type` = "checkbox"
                rndCb.checked = randomizeOrder
                rndCb.style.cssText = "margin:0;cursor:pointer;"
                rndCb.onchange = (_) => { randomizeOrder = rndCb.checked }
                val rndLbl = dom.document.createElement("label").asInstanceOf[html.Label]
                rndLbl.style.cssText = "color:#e6edf3;font-size:10.5pt;cursor:pointer;"
                rndLbl.innerHTML = "Randomize player order"
                rndLbl.onclick = (_) => { rndCb.checked = !rndCb.checked; randomizeOrder = rndCb.checked }
                rndRow.appendChild(rndCb)
                rndRow.appendChild(rndLbl)
                root.appendChild(rndRow)

                // Feasibility warning + button row
                val feasible = isFeasible() && !rnHardBlock
                if (!feasible) {
                    val warn = dom.document.createElement("div").asInstanceOf[html.Div]
                    warn.style.cssText = "color:#f85149;font-weight:600;font-size:11pt;margin-top:10px;"
                    warn.innerHTML = "Not enough factions selected — some players will have no eligible faction. Widen the checkboxes."
                    root.appendChild(warn)
                }

                val btnRow = dom.document.createElement("div").asInstanceOf[html.Div]
                btnRow.style.cssText = "display:flex;gap:10px;margin-top:14px;flex-wrap:wrap;"
                val genBtn = dom.document.createElement("button").asInstanceOf[html.Button]
                genBtn.innerHTML = "Generate"
                genBtn.disabled = !feasible
                genBtn.style.cssText =
                    "padding:8px 18px;border:none;border-radius:6px;font-weight:600;font-size:11pt;" +
                    (if (feasible) "background:#2f81f7;color:#fff;cursor:pointer;"
                     else "background:#30363d;color:#7d8590;cursor:not-allowed;")
                genBtn.onclick = (_) => if (feasible) attemptGenerate()
                val backBtn = dom.document.createElement("button").asInstanceOf[html.Button]
                backBtn.innerHTML = "Back"
                backBtn.style.cssText = "padding:8px 18px;background:#21262d;color:#e6edf3;border:1px solid #30363d;border-radius:6px;cursor:pointer;font-size:11pt;"
                backBtn.onclick = (_) => { restoreOtherSections(); clear(actionDiv); dom.window.location.reload() }
                btnRow.appendChild(genBtn)
                btnRow.appendChild(backBtn)
                root.appendChild(btnRow)

                // [2026-10-12] Set rerender callback so XHR onload can redraw if picker is still on screen.
                // If picker is cleared (root removed), this becomes a no-op.
                rerender = () => { if (root.parentNode != null) render() }
            }

            def attemptGenerate() {
                generateAssignment() match {
                    case None =>
                        // Should be unreachable now that the button is disabled
                        // when infeasible, but keep the alert as belt-and-braces.
                        dom.window.alert("No valid assignment exists. Widen at least one player's faction set.")
                    case Some(picked) =>
                        // [2026-05-23] Keep (name, faction) paired through the
                        // shuffle. Previously the faction list was reshuffled
                        // independently while playerNames stayed at fixed
                        // indices — so the confirmation screen mixed up which
                        // name belonged to which faction. Build paired tuples
                        // first, then if randomizeOrder is on pick a valid
                        // seating and reorder the PAIRS so the factions match
                        // it (carrying each player name with its faction).
                        val bbAlt = bbAltForAssignment(picked)
                        val anAlt = anAltForAssignment(picked)
                        val altSet = altSetForAssignment(picked)
                        val pairs : $[(String, Faction)] =
                            picked.zipWithIndex.map { case (f, idx) => (playerNames(idx), f) }
                        val orderedPairs : $[(String, Faction)] =
                            if (randomizeOrder) {
                                val seatings = allSeatings(picked.toList)
                                if (seatings.nonEmpty) {
                                    val chosen = seatings(scala.util.Random.nextInt(seatings.size))
                                    // Reorder pairs to match the chosen seating's faction order.
                                    chosen.map(f => pairs.find(_._2 == f).get)
                                } else pairs
                            } else pairs
                        showConfirmation(orderedPairs, bbAlt, anAlt, altSet)
                }
            }

            def showConfirmation(ordered : $[(String, Faction)], bbAlt : Boolean, anAlt : Boolean = false, altSet : Set[Faction] = Set.empty) {
                clear(actionDiv)
                val box = dom.document.createElement("div").asInstanceOf[html.Div]
                // [2026-05-23] Per user: each player is centered, name above
                // glyph, tight enough that the whole lineup + buttons fit on
                // one mobile screen. No indent, no border rows.
                box.style.cssText = "padding:10px 12px;color:#e6edf3;font-family:-apple-system,sans-serif;height:100%;display:flex;flex-direction:column;align-items:center;justify-content:flex-start;text-align:center;box-sizing:border-box;overflow-y:auto;"
                val ttl = dom.document.createElement("div").asInstanceOf[html.Div]
                ttl.style.cssText = "font-size:13pt;font-weight:600;margin-bottom:8px;color:#fff;text-align:center;"
                ttl.innerHTML = "Player seating order"
                box.appendChild(ttl)
                ordered.foreach { case (name, f) =>
                    val block = dom.document.createElement("div").asInstanceOf[html.Div]
                    block.style.cssText = "display:flex;flex-direction:column;align-items:center;justify-content:center;gap:4px;margin:6px 0;text-align:center;"
                    val nm = dom.document.createElement("div").asInstanceOf[html.Div]
                    nm.style.cssText = "font-size:15pt;font-weight:700;color:#fff;line-height:1.1;"
                    nm.innerHTML = name
                    block.appendChild(nm)
                    val gImg = dom.document.createElement("img").asInstanceOf[html.Image]
                    // [2026-06-02] §3.13.3: confirmation screen mirrors the
                    // picker glyph — when BB-alt or AN-alt was the chosen entry, show
                    // the homebrew glyph here too.
                    // [2026-07-23] §3.13.5: confirmation mirrors the picker glyph.
                    // BB/AN alt keep their existing flags; OW/SL/DS alt come
                    // from altSet. Any alt selection shows the whited glyph +
                    // an "(alt)" label so the seating screen matches the picker.
                    val isAlt = (f == BB && bbAlt) || (f == AN && anAlt) || altSet.contains(f)
                    gImg.src = if (isAlt) "webp/images/" + f.short.toLowerCase + "-glyph-hb.webp" else glyphSrc(f)
                    val labelTxt = if (isAlt) f.full + " (alt)" else f.full
                    gImg.alt = labelTxt
                    gImg.title = labelTxt
                    gImg.style.cssText = "width:64px;height:64px;object-fit:contain;"
                    block.appendChild(gImg)
                    box.appendChild(block)
                }

                val br = dom.document.createElement("div").asInstanceOf[html.Div]
                br.style.cssText = "display:flex;gap:10px;margin-top:10px;flex-wrap:wrap;justify-content:center;"
                val cont = dom.document.createElement("button").asInstanceOf[html.Button]
                cont.innerHTML = "Continue"
                cont.style.cssText = "padding:8px 18px;background:#3fb950;color:#0d1117;border:none;border-radius:6px;font-weight:600;cursor:pointer;font-size:11pt;"
                cont.onclick = (_) => {
                    restoreOtherSections()
                    clear(actionDiv)
                    // [2026-05-31] Arm Random Neutrals closure (consumed by
                    // startSetup / startOnlineSetup right after they create
                    // their local Setup). For each enabled category, shuffle
                    // the pool, take the requested count, add umbrella +
                    // picks to setup.options.
                    pendingRandomNeutrals = Some({ setup =>
                        // Carry renamed players (not the default "Player N") into the game.
                        setup.playerNames = ordered.%{ case (n, _) => PlayerNames.isDefault(n).not }./{ case (n, f) => f -> PlayerNames.clean(n) }.toMap
                        if (randMonsters && randMonsterCount > 0) {
                            val picks = scala.util.Random.shuffle(randMonsterPool.toList).take(randMonsterCount)
                            setup.options = (setup.options.notOf[NeutralMonsterOption]).but(NeutralMonsters)
                            setup.options ++= (NeutralMonsters +: picks)
                        }
                        if (randTerrors && randTerrorCount > 0) {
                            val picks = scala.util.Random.shuffle(randTerrorPool.toList).take(randTerrorCount)
                            setup.options = (setup.options.notOf[NeutralTerrorOption]).but(NeutralTerrors)
                            setup.options ++= (NeutralTerrors +: picks)
                        }
                        if (randIGOOs && randIGOOCount > 0) {
                            val picks = scala.util.Random.shuffle(randIGOOPool.toList).take(randIGOOCount)
                            setup.options = (setup.options.notOf[IGOOOption]).but(IGOOs)
                            setup.options ++= (IGOOs +: picks)
                        }
                        if (randWhateleys && randWhateleyCount > 0) {
                            val picks = scala.util.Random.shuffle(randWhateleyPool.toList).take(randWhateleyCount)
                            setup.options = (setup.options.notOf[WhateleyClanOption]).but(WhateleyClan)
                            setup.options ++= (WhateleyClan +: picks)
                        }
                        // [2026-07-23] §3.13.5: apply the OW / SL / DS alt-entry
                        // option bundles. BB/AN alts are handled by their own
                        // bbAlt/anAlt flags in startSetup/startOnlineSetup; the
                        // three new alts flip their variant options here. Each
                        // bundle is only applied when its faction is actually in
                        // the game (altSet was derived from the picked lineup).
                        // OW alt: Cheap Mutants + Harder SBR, Yog Curse Die + DC
                        //         GOO ES, and (in 4-player games) OW needs 10
                        //         gates. SL alt: Demand Tsathoggua, easier SBR,
                        //         Energy Nexus pre-battle. DS alt: alt spellbooks.
                        // Options are a set-like list; guard against duplicates
                        // so re-applying an auto-default (e.g. DemandTsathoggua)
                        // doesn't add it twice.
                        def addOpt(o : GameOption) { if (!setup.options.has(o)) setup.options :+= o }
                        if (altSet.contains(OW)) {
                            addOpt(OpenerCheapMutants)
                            addOpt(OpenerYogCurseDie)
                            if (ordered.num == 4) addOpt(Opener4P10Gates)
                        }
                        if (altSet.contains(SL)) {
                            addOpt(DemandTsathoggua)
                            addOpt(SleeperEasierSBR)
                            addOpt(SleeperEnergyNexusPreBattle)
                        }
                        if (altSet.contains(DS)) {
                            addOpt(DSAlternateSpellbooks)
                        }
                    })
                    onContinue(ordered.map(_._2), bbAlt, anAlt)
                }
                val backBtn = dom.document.createElement("button").asInstanceOf[html.Button]
                backBtn.innerHTML = "Back to picker"
                backBtn.style.cssText = "padding:8px 18px;background:#21262d;color:#e6edf3;border:1px solid #30363d;border-radius:6px;cursor:pointer;font-size:11pt;"
                backBtn.onclick = (_) => { clear(actionDiv); render(); actionDiv.appendChild(root) }
                br.appendChild(cont)
                br.appendChild(backBtn)
                box.appendChild(br)

                actionDiv.appendChild(box)
            }

            render()
            actionDiv.appendChild(root)
        }

        val replay = getElem("replay").?./(_.innerHTML).|("")

        if (replay.trim != "") {
            val entries = replay.split("\n").toList./(_.trim).%(_ != "")
            val nf = entries(0)
            val of = entries(1)
            val factions = of.split(" ")(0).split("-").toList./(Serialize.parseFaction)./(_.get)
            val options = of.split(" ").toList.drop(1)./(Serialize.parseGameOption)./(_.get)
            val setup = new Setup(factions, Recorded)
            setup.options = options
            log(nf)
            startGame(setup, entries.drop(2))
        }
        else
        if (hash != "") {
            get(server + "role/" + hash) { role =>
                val self = Serialize.parseFaction(role)

                self match {
                    case Some(f) => getElem("icon").asInstanceOf[html.Link].href = getAsset(f.style + "-glyph").src
                    case None =>
                }

                // [2026-05-24] Preserve the /mnu/ prefix when rewriting the URL.
                // Previously this always pushed /play/<hash>, which on refresh would
                // serve the root (Library) build — the user would then crash on any
                // MNU-specific action because Library's main.js doesn't know MNU units.
                {
                    val curPath = dom.window.location.pathname
                    val targetPath =
                        if (curPath.startsWith("/mnu/play/")) "/mnu/play/" + hash
                        else if (curPath.startsWith("/mnu/")) "/mnu/play/" + hash
                        else if (curPath.startsWith("/TchoTcho/play/")) "/TchoTcho/play/" + hash
                        else if (curPath.startsWith("/TchoTcho/")) "/TchoTcho/play/" + hash
                        else if (curPath.startsWith("/BB/play/")) "/BB/play/" + hash
                        else if (curPath.startsWith("/BB/")) "/BB/play/" + hash
                        else if (curPath.startsWith("/HB/play/")) "/HB/play/" + hash
                        else if (curPath.startsWith("/HB/")) "/HB/play/" + hash
                        else "/play/" + hash
                    val needsRewrite =
                        !curPath.startsWith("/play/") &&
                        !curPath.startsWith("/mnu/play/") &&
                        !curPath.startsWith("/TchoTcho/play/") &&
                        !curPath.startsWith("/BB/play/") &&
                        !curPath.startsWith("/HB/play/")
                    if (needsRewrite)
                        dom.window.history.pushState("initilaize", "", targetPath)
                }

                // Master role "$" loads the game as a spectator (self = None).
                // The downstream startGame path already supports a None self
                // ("Spectating" log line); the previous early-return for "$"
                // left the screen blank.
                {
                    get(server + "read/" + hash + "/0") { read =>
                        val logs = read.split("\n").toList

                        val oldVersion = logs(0)
                        if (oldVersion != version)
                            // Purely informational — game's recorded build version doesn't match the
                            // current build because a new version shipped while the game was in flight.
                            // NOT an error. The `oldVersion @@ {...}` block below handles migration.
                            log("Game version updated mid-game (was " + oldVersion.hl + ")")

                        oldVersion @@ {
                            case "Cthulhu Wars Solo HRF 1.8"
                               | "Cthulhu Wars Solo HRF 1.9"
                               | "Cthulhu Wars Solo HRF 1.10"
                               | "Cthulhu Wars Solo HRF 1.11"
                               | "Cthulhu Wars Solo HRF 1.12"
                               | "Cthulhu Wars Solo HRF 1.13"
                               | "Cthulhu Wars Solo HRF 1.14"
                               | "Cthulhu Wars Solo HRF 1.15"
                               | "Cthulhu Wars Solo HRF 1.16"
                               | "Cthulhu Wars Solo HRF 1.17"
                            =>
                                val l = dom.document.location
                                val search = ("version=" + "retro") +: l.search.drop(1).split('&').$.%(_.startsWith("version").not).but("")
                                val url = l.origin + l.pathname + "?" + search.join("&") + l.hash
                                log("Reload: " + url)
                                dom.document.location.assign(url)
                                return

                            case _ =>
                        }

                        // Defensive guard: a normal game log has at least 3 header lines
                        // (version, name, factions/options). If a /create call lost the
                        // body mid-write the persisted log can have only 2 lines, and the
                        // logs(2) read further down will throw IndexOutOfBoundsException.
                        // Show a clear page-level error instead of an uncaught throw so the
                        // owner can act (recreate the game).
                        if (logs.size < 3) {
                            val err = dom.document.createElement("div")
                            err.asInstanceOf[html.Element].setAttribute("style",
                                "position:fixed; top:20px; left:20px; right:20px; padding:20px; " +
                                "background:#2a1f1f; border:2px solid #cc5555; color:#ffd6d6; " +
                                "font-family:monospace; font-size:11pt; z-index:9999; max-width:800px;")
                            // 2026-12-09: this fires almost every time the server restarts - the
                            // client asks for the log while the JVM is still booting, gets a short
                            // or empty answer, and lands here. A plain refresh fixes it every time.
                            // The old wording ("unrecoverable... must be recreated") made a routine
                            // restart look like data loss, so it now just says what to do.
                            err.innerHTML =
                                "<b>The game hasn't finished loading.</b><br/>" +
                                "The server did not return the full game log. This almost always " +
                                "means it is restarting or briefly busy - it is not a problem with " +
                                "your game.<br/><br/>" +
                                "<b>Just refresh the page</b> to reconnect. Your game is safe.<br/><br/>" +
                                "<a href=\"\" style=\"color:#8fd3ff;\">Refresh now</a>"
                            dom.document.body.appendChild(err)
                            return
                        }

                        val title = dom.document.createElement("div")
                        title.innerHTML = s"""
                            <div id="game-title" style="
                                position: fixed;
                                left: 0;
                                top: 0;
                                z-index: 9999;
                                pointer-events: none;
                                padding: 0.4vmin 0.8vmin;
                                color: rgb(255, 255, 255);
                                font-size: 100%;
                                font-weight: bold;
                                filter: drop-shadow(0 0 6px black) drop-shadow(0 0 6px black) drop-shadow(0 0 6px black);
                                display: flex;
                                align-items: center;
                                flex-wrap: nowrap;
                                max-width: 95vw;
                            ">
                                    <span
                                        style="
                                            pointer-events: auto;
                                            cursor: pointer;
                                            display: inline-flex;
                                            align-items: center;
                                            position: relative;
                                            vertical-align: middle;
                                            flex-shrink: 0;
                                        "
                                        onclick="event.stopPropagation(); onExternalClick('RoA')"
                                        onpointerover="event.stopPropagation(); onExternalOver('RoA')"
                                        onpointerout="event.stopPropagation(); onExternalOut('RoA')">
                                        <img src="${Overlays.imageSource("roa-icon")}"
                                             style="height: max(2em, 5.3vmin); width: auto; display: block;"
                                             alt="RoA" />
                                        <span id="roa-cost-num"
                                              style="
                                                  position: absolute;
                                                  top: 50%;
                                                  left: 50%;
                                                  transform: translate(-50%, -50%);
                                                  color: white;
                                                  font-size: max(0.9em, 2.4vmin);
                                                  font-weight: bold;
                                                  line-height: 1;
                                                  text-shadow: 0 0 3px black, 0 0 3px black, 0 0 3px black;
                                                  pointer-events: none;
                                              ">5</span>
                                    </span>
                                    <span data-elem="text" style="white-space: nowrap; margin-left: 0.5em; overflow: hidden; text-overflow: ellipsis; min-width: 0;">
                                        ${logs(1)}
                                    </span>
                            </div>"""

                        dom.document.body.appendChild(title)

                        // Small screens (phones): the title covers part of the map, so tapping
                        // its text moves it to the bottom of the map, and tapping again moves it
                        // back to the top. On bigger screens the text stays click-through.
                        {
                            val box = dom.document.getElementById("game-title").asInstanceOf[html.Element]
                            val text = box.querySelector("[data-elem=text]").asInstanceOf[html.Element]
                            var atBottom = false

                            def smallScreen = dom.window.matchMedia("(max-width: 600px), (max-height: 600px)").matches

                            def mapBottom : Double = $("map-small", "map-big")./(dom.document.getElementById)
                                .%(e => e != null && e.asInstanceOf[html.Element].offsetHeight > 0)./(_.getBoundingClientRect().bottom)
                                .starting.|(dom.window.innerHeight.toDouble)

                            def place() {
                                if (smallScreen.not)
                                    atBottom = false

                                text.style.pointerEvents = smallScreen.?("auto").|("")
                                text.style.cursor = smallScreen.?("pointer").|("")
                                box.style.top = atBottom.?("" + (mapBottom - box.offsetHeight).max(0) + "px").|("0")

                                // The map has its own ritual circle under the title's one; hide it while the
                                // title (with its circle) sits at the bottom so there is no duplicate on top.
                                dom.document.getElementById("map-roa-btn").?.foreach(_.asInstanceOf[html.Element].style.visibility = atBottom.?("hidden").|(""))
                            }

                            text.onclick = (e : dom.MouseEvent) => {
                                if (smallScreen) {
                                    e.stopPropagation()
                                    atBottom = atBottom.not
                                    place()
                                }
                            }

                            dom.window.addEventListener("resize", (_ : dom.Event) => place())

                            place()
                        }

                        dom.document.title = logs(1) + " - Cthulhu Wars HRF"

                        def parseDifficulty(s : String) : |[Difficulty] = Serialize.parseSymbol(s)./~(_.as[Difficulty])

                        val factions = logs(2).split(" ")(0).split("/").toList./(_.split(":"))./(s => Serialize.parseFaction(s(0)).get -> parseDifficulty(s(1)).get)
                        val options = logs(2).split(" ").toList.drop(1)./(Serialize.parseGameOption)./(_.get)

                        log(logs(1).styled("nt"))
                        log(self./("Playing as " + _).|("Spectating"))

                        val setup = new Setup(factions.lefts, Recorded)
                        factions.foreach { case (f, d) => setup.difficulty += f -> d }
                        setup.options = options

                        startGame(setup, logs.drop(3), self)
                    }
                }
            }
        }
        else {
            def topMenu() {
                // Round 8: replaced hardcoded cwo.im URL with the page's own origin so the
                // "Online game" link goes to localhost when running locally. For production
                // (data-server set to a real backend URL), the link still goes to that URL.
                // Custom Editor (faction designer): always the last item (after the data-menu cut); opens the designer site in a new tab
                val topItems = $("Quick Game".hl, "Local Game".hl, redirect.?("<a href='" + origin + "' target='_blank'><div>" + "Online game".hl + "</div></a>").|("Online Game".hl), "<a href='/' target='_blank'><div>Main</div></a>", "<a href='https://cwo.im/' target='_blank'><div>OG CWO.IM</div></a>", "<a href='https://discord.gg/a6MFjAQ4Uh' target='_blank'><div>Join live games on discord</div></a>", "Extra", "About", "Test").take(menu + 1) // + 1: the Discord link
                ask("Cthulhu Wars", topItems :+ "<a href='/designer/' target='_blank'><div>Custom Editor</div></a>", {
                    case n if n == topItems.num => topMenu()
                    case 998_0 =>
                        val setup = new Setup(randomSeating($(GC, BG, WW, OW)), Normal)
                        setup.difficulty += OW -> Debug
                        setup.options = $(MapEarth35, GateDiplomacy)
                        startGame(setup)
                    case 999_0 =>
                        val n = 1
                        val pn = n + 3
                        ask("Play as", allFactions./(_.full) :+ "Back", nf => {
                            if (nf < allFactions.num) {
                                val faction = allFactions(nf)
                                val combinations = allFactions.but(faction).combinations(pn - 1).toList
                                ask("Choose opponents", combinations./(_.mkString(", ")) :+ "Back", no => {
                                    if (no < combinations.num) {
                                        val opponents = combinations(no)
                                        val setup = new Setup(randomSeating(faction +: opponents), Normal)
                                        setup.difficulty += faction -> Human
                                        setup.options ++= $(QuickGame, MapEarth35)
                                        startGame(setup)
                                    }
                                    else
                                        topMenu()
                                })
                            }
                            else
                                topMenu()
                        })
                    case 0 =>
                        // [2026-10-19] Quick Game: human may only be a stable faction;
                        // bot opponents may only be factions tagged with a working bot.
                        val stableFactions = allFactions.filter(f => builtInStability.getOrElse(f.short, "stable") == "stable")
                        val botFactions = allFactions.filter(f => hasWorkingBot(f.short))
                        val faction = stableFactions.shuffle.first
                        val combinations = botFactions.but(faction).combinations(3).$
                        val opponents = combinations.shuffle.first
                        val setup = new Setup(randomSeating(faction +: opponents), Normal)
                        setup.difficulty += faction -> Human
                        setup.options ++= $(QuickGame) ++ $(MapEarth35, MapEarth53).shuffle.take(1)
                        startGame(setup)
                    case 1 =>
                        ask("Players", ("3 Players".hl :: "4 Players".hl :: "5 Players".hl) :+ "Back", n => {
                            if (n < 3) {
                                val pn = n + 3
                                // [2026-10-11] New intermediate menu for faction selection style
                                ask("Faction selection style", $("Original faction selection".hl, "Alternate faction selection".hl, "Back"), styleChoice => {
                                    styleChoice match {
                                        case 0 =>
                                            val combinations = allFactions.combinations(pn).toList
                                            val opts = combinations./(_.mkString(", "))./(smaller).toList :+ "Back"
                                            ask("Choose factions", opts, n2 => {
                                                if (n2 < combinations.num)
                                                    startSetup(combinations(n2))
                                                else
                                                    topMenu()
                                            })
                                        case 1 =>
                                            altFactionPicker(pn)
                                        case 2 =>
                                            topMenu()
                                    }
                                })
                            }
                            else
                                topMenu()
                        })
                    case 2 =>
                        ask("Players", ("3 Players".hl :: "4 Players".hl :: "5 Players".hl) :+ "Back", n => {
                            if (n < 3) {
                                val pn = n + 3
                                // [2026-10-11] New intermediate menu for faction selection style
                                ask("Faction selection style", $("Original faction selection".hl, "Alternate faction selection".hl, "Back"), styleChoice => {
                                    styleChoice match {
                                        case 0 =>
                                            val combinations = allFactions.combinations(pn).toList
                                            val opts = combinations./(_.mkString(", "))./(smaller).toList :+ "Back"
                                            ask("Choose factions", opts, n2 => {
                                                if (n2 < combinations.num)
                                                    startOnlineSetup(combinations(n2))
                                                else
                                                    topMenu()
                                            })
                                        case 1 =>
                                            altFactionPicker(pn, (fs, bbAlt, anAlt) => startOnlineSetup(fs, bbAlt, anAlt))
                                        case 2 =>
                                            topMenu()
                                    }
                                })
                            }
                            else
                                topMenu()
                        })
                    case 6 => ask("Cthulhu Wars Extra", $("Survival mode".styled("kill"), "Download Offline Version".hl, "<a href='https://necronomicon.app/' target='_blank'><div>Necronomicon</div></a>", "<a href='https://cthulhuwars.fandom.com/' target='_blank'><div>Cthulhu Wars Strategy Wiki</div></a>", "Back"), {
                        case 0 =>
                            val base = allFactions.take(4)
                            ask("Choose faction", base./(f => f.full) :+ "Back", nf => {
                                if (nf < base.num) {
                                    val setup = new Setup(randomSeating(base), AllVsHuman)
                                    setup.difficulty += base(nf) -> Human
                                    startGame(setup)
                                }
                                else
                                    topMenu()
                            })
                        case 1 =>
                            val ir = hrf.html.ImageResources(Map(), Map(), hrf.HRF.imageCache)
                            val resources = hrf.html.Resources(ir, () => Map())
                            var game = new Game(EarthMap3, RitualTrack.for3, $(GC, CC, BG), true, $)

                            hrf.quine.Quine.save("cthulhu-wars-solo-" + BuildInfo.version, $, $, resources, $, new Serialize(game), "cthulhu-wars-solo-" + BuildInfo.version, false, "", topMenu())
                        case 2 | 3 | 4 =>
                            topMenu()
                    })
                    case 7 =>
                        ask("Cthulhu Wars Solo", $(
                            "<a href='https://boardgamegeek.com/filepage/152635/cthulhu-wars-solo-hrf-19' target='_blank'><div>Project Homepage</div></a>",
                            "Developed by " + "Haunt Roll Fail".hl,
                            "Additional AI programming by " + "ricedwlit".hl,
                            "Ancients, High Priests, first Neutral Monsters (Ghast, Gug, Shanktak, and Star Vampires) and first Independent Great Old Ones (Aboth, Byatis, Daoloth, Nyogtha) developed by " + "Legrasse81".hl,
                            "Daemon Sultan developed by " + "KillahGraham".hl,
                            "Bubastis, TchoTcho, Firstborn, TombStalker, Defiler's Court, Library Map, remainder of Neutral Monsters, Terrors, and Independent Great Old Ones developed by " + "CavySupreme".hl,
                            "Faceless Blight, Xyrious Storm developed by " + "Zehknaerun".hl,
                            "The Burrowers Beneath, Yuggoth Map developed by " + "iikpickle".hl,
                            "Board game by " + "Peterson Games".hl,
                            "All graphics in the app belong to Petersen Games.<br>Used with permission.",
                            "Back"
                        ), { _ => topMenu() })
                    case 3 => topMenu()
                    case 4 => topMenu()
                    case 5 => topMenu()
                    case 8 =>
                        val setup = new Setup(randomSeating($(GC, BG, WW)), Normal)
                        setup.difficulty += GC -> Human
                        setup.difficulty += BG -> Normal
                        setup.difficulty += WW -> Debug
                        // setup.options = $(MapEarth53)
                        // setup.options = $(NeutralMonsters, UseGhast, UseGug, UseShantak, UseStarVampire)
                        setup.options = $(IGOOs, UseAbhoth, UseDaoloth, UseNyogtha)
                        //setup.options = $(HighPriests)
                        startGame(setup)
                    case 666 =>
                        val base = allFactions.take(4)
                        ask("Choose faction", base./(f => f.full) :+ "Back", nf => {
                            if (nf < base.num) {
                                val setup = new Setup(randomSeating(base), AllVsHuman)
                                setup.difficulty += base(nf) -> Human
                                startGame(setup)
                            }
                            else
                                topMenu()
                        })
                    case 777 =>
                        val setup = new Setup(randomSeating($(YS, GC, BG, AN)), Normal)
                        startGame(setup)
                    case 888 =>
                        val setup = new Setup(randomSeating($(GC, CC, YS, OW)), Normal)
                        setup.difficulty += OW -> Debug
                        startGame(setup)
                })
            }

            topMenu()

            if (quick) {
                // [2026-10-19] Quick Game: human may only be a stable faction;
                // bot opponents may only be factions tagged with a working bot.
                val stableFactions = allFactions.filter(f => builtInStability.getOrElse(f.short, "stable") == "stable")
                val botFactions = allFactions.filter(f => hasWorkingBot(f.short))
                val faction = stableFactions.shuffle.first
                val combinations = botFactions.but(faction).combinations(3).$
                val opponents = combinations.shuffle.first
                val setup = new Setup(randomSeating(faction +: opponents), Normal)
                setup.difficulty += faction -> Human
                startGame(setup)
            }

        }
    }
}
